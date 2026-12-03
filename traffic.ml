open Avions
(*type traffic*)
(*avions = tableau d'avions, max_avions = nombre maximum d'avions, rayon = rayon du secteur (NM)*)
(*lambda = taux pour la génération des avions (processus de Poisson)*)
(*nb_avions = nombre actuel d'avions dans le secteur*)
(*id_counter = compteur pour attribuer des identifiants uniques aux avions*)

type traffic = {
  mutable avions : avion array;
  max_avions : int;
  rayon : float;
  lambda : float;
  mutable nb_avions : int;
  mutable id_counter : int;
  mutable rayon_collision : float;
  mutable nb_conflits : int;
  conflits_actifs : (int * int, unit) Hashtbl.t;
  mutable temps_total_vol : float;
  mutable nb_avions_sortis : int;
}

(* Création d'une instance de traffic *)
(* id = -1  équivalent à un avion non initialisé *)
let create_traffic ?(r_collision = !rayon_collision) max_avions rayon lambda = {
  avions = Array.init max_avions (fun _ -> avion_vide);
  max_avions;
  rayon;
  lambda;
  nb_avions = 0;
  id_counter = 0;
  rayon_collision = r_collision;
  nb_conflits = 0;
  conflits_actifs = Hashtbl.create 64;
  temps_total_vol = 0.;
  nb_avions_sortis = 0;
}

let set_traffic_collision_radius (t : traffic) r =
  t.rayon_collision <- Float.max 0.1 r

let temps_moyen_secteur (t : traffic) =
  if t.nb_avions_sortis = 0 then 0.
  else t.temps_total_vol /. float t.nb_avions_sortis

let find_avion_opt (t : traffic) id =
  let n = Array.length t.avions in
  let rec aux i =
    if i >= n then None
    else if t.avions.(i).id = id then Some t.avions.(i)
    else aux (i + 1)
  in
  aux 0

(*génération du trafic suivant le processus de Poisson*)

let knuth_poisson lambda = (* renvoie le nombre de naissances dans un intervalle de temps donné *)
  let l = exp (-.lambda) in
  let rec loop k p =
    let u = Random.float 1. in (*variable aléatoire uniforme U(0,1)*)
    let p' = p *. u in
    if p' <= l then k
    else loop (k + 1) p'
  in
  loop 0 1.

let emplacement_libre (t : traffic) =
  let rec aux i =
    if i >= t.max_avions then None
    else if t.avions.(i).id = -1 then Some i
    else aux (i + 1)
  in
  aux 0

let point_entree_valide (t : traffic) p =
  let min_d = 2. *. t.rayon_collision in
  let ok = ref true in
  Array.iter (fun a ->
    if a.id <> -1 && dist a.pos p < min_d then ok := false) t.avions;
  !ok

let generate_plane_at (t : traffic) now =
  match emplacement_libre t with
  | None -> ()  (* Pas d'emplacement libre *)
  | Some index ->
      let id = t.id_counter in
      let speed = Random.float 200. +. 100. in
      let rec choisir_entree essais =
        let ang = Random.float (2. *. pi) in
        let p = polaire t.rayon ang in
        if essais <= 0 || point_entree_valide t p then (ang, p)
        else choisir_entree (essais - 1)
      in
      let (angleinit, pos) = choisir_entree 20 in
      (* cible de sortie sur l'autre partie du cercle (au moins 60 deg d'ecart) *)
      let anglefinal = angleinit +. (pi /. 3.) +. Random.float (4. *. pi /. 3.) in
      let target = polaire t.rayon anglefinal in
      let cap = angle (target -| pos) in
      let new_plane = { id; speed; cap; target; pos; t_entree = now } in
      t.avions.(index) <- new_plane;
      t.nb_avions <- t.nb_avions + 1;
      t.id_counter <- t.id_counter + 1

let generate_plane (t : traffic) = generate_plane_at t 0.

let generate_traffic_at (t : traffic) dt now = (*génération du trafic suivant le processus de Poisson*)
  let n = knuth_poisson (t.lambda *. dt) in
  for _ = 1 to n do
    generate_plane_at t now
  done

let generate_traffic (t : traffic) dt = generate_traffic_at t dt 0.

(* maintient exactement [t.max_avions] avions dans le secteur (utile pour les benchmarks) *)
let fill_traffic_at (t : traffic) now =
  while t.nb_avions < t.max_avions do
    generate_plane_at t now
  done

let a_quitte_secteur (t : traffic) a =
  dist a.pos a.target <= tolerance_sortie
  || (norme a.pos >= t.rayon && dot a.pos (polaire 1. a.cap) > 0.)

(* Met a jour les conflits realises (distance < t.rayon_collision).
   Retourne la liste des nouveaux couples (id1, id2) qui viennent d'entrer en conflit. *)
let maj_collisions (t : traffic) =
  let vivants = Hashtbl.create 64 in
  Array.iter (fun a -> if a.id <> -1 then Hashtbl.replace vivants a.id a) t.avions;
  (* purge des couples qui ne sont plus actifs ou qui se sont separes *)
  let a_supprimer =
    Hashtbl.fold (fun (i, j) () acc ->
      match (Hashtbl.find_opt vivants i, Hashtbl.find_opt vivants j) with
      | Some ai, Some aj when dist ai.pos aj.pos < t.rayon_collision -> acc
      | _ -> (i, j) :: acc) t.conflits_actifs [] in
  List.iter (Hashtbl.remove t.conflits_actifs) a_supprimer;
  (* detection des nouveaux episodes de conflit *)
  let nouveaux = ref [] in
  let n = Array.length t.avions in
  for i = 0 to n - 2 do
    let ai = t.avions.(i) in
    if ai.id <> -1 then
      for j = i + 1 to n - 1 do
        let aj = t.avions.(j) in
        if aj.id <> -1 && dist ai.pos aj.pos < t.rayon_collision then begin
          let k = if ai.id < aj.id then (ai.id, aj.id) else (aj.id, ai.id) in
          if not (Hashtbl.mem t.conflits_actifs k) then begin
            Hashtbl.add t.conflits_actifs k ();
            t.nb_conflits <- t.nb_conflits + 1;
            nouveaux := k :: !nouveaux
          end
        end
      done
  done;
  !nouveaux

let purge_collisions_avion (t : traffic) id =
  let a_supprimer =
    Hashtbl.fold (fun (i, j) () acc ->
      if i = id || j = id then (i, j) :: acc else acc) t.conflits_actifs [] in
  List.iter (Hashtbl.remove t.conflits_actifs) a_supprimer

(* Avance tous les avions, detecte les conflits realises, retire ceux qui sortent,
   puis genere de nouveaux avions. Retourne la liste des nouveaux conflits. *)
let step_traffic_at ?(constant_n = false) (t : traffic) dt now =
  Array.iter (fun a -> if a.id <> -1 then advance a dt) t.avions;
  let nouveaux_conflits = maj_collisions t in
  let t_sortie = now +. dt in
  Array.iteri (fun i a ->
    if a.id <> -1 && a_quitte_secteur t a then begin
      t.temps_total_vol <- t.temps_total_vol +. (t_sortie -. a.t_entree);
      t.nb_avions_sortis <- t.nb_avions_sortis + 1;
      purge_collisions_avion t a.id;
      t.avions.(i) <- avion_vide;
      t.nb_avions <- t.nb_avions - 1
    end) t.avions;
  if constant_n then fill_traffic_at t t_sortie
  else generate_traffic_at t dt t_sortie;
  nouveaux_conflits

let step_traffic (t : traffic) dt =
  ignore (step_traffic_at t dt 0.)

(* Etape baseline : chaque avion suit simplement sa cible sans tenir compte des autres *)
let step_baseline ?(constant_n = false) (t : traffic) dt now =
  Array.iter (fun a -> if a.id <> -1 then steer_to_target a dt) t.avions;
  step_traffic_at ~constant_n t dt now
 
(*algorithme détection de conflits*)

(* Détection de conflits incrémentale (avions en ligne droite).
   Tant qu'un avion ne change ni de cap ni de vitesse, sa trajectoire est une droite
   (un "tronçon") : pos(t) = p0 + (t - t0) * vel. Pour deux tronçons, la distance entre
   les avions est solution d'un trinôme du second degré en t, d'où la fenêtre exacte
   [debut, fin] pendant laquelle ils sont à moins de [separation] NM.
   Quand un avion change de cap ou de vitesse, seuls les couples qui le contiennent
   changent : on oublie ses conflits et on les recalcule. Les autres couples restent tels quels.
   Temps en s (temps de simulation absolu), positions en NM, vitesses en NM/s. *)

(* tronçon rectiligne d'un avion *)
type troncon = {
  vit_ref : float;     (* vitesse (kt) et cap (rad) qui ont servi à construire le tronçon : *)
  cap_ref : float;     (* si l'un des deux change, le tronçon est périmé *)
  t0 : float;          (* instant de début du tronçon *)
  p0 : vec;            (* position à t0 *)
  vel : vec;           (* vitesse en NM/s *)
  t_sortie : float;    (* instant de sortie du secteur si l'avion ne change rien *)
}

(* fenêtre de perte de séparation, en instants absolus *)
type fenetre = { debut : float; fin : float }

type detecteur = {
  troncons : (int, troncon) Hashtbl.t;          (* id avion -> tronçon courant *)
  fenetres : (int * int, fenetre) Hashtbl.t;    (* (id_min, id_max) -> fenêtre *)
  voisins : (int, int list) Hashtbl.t;          (* id avion -> avions avec qui il est en conflit *)
}

let creer_detecteur () =
  { troncons = Hashtbl.create 64; fenetres = Hashtbl.create 64; voisins = Hashtbl.create 64 }

let position tr t = tr.p0 +| ((t -. tr.t0) *| tr.vel)

(* durée avant de sortir du disque de rayon r en partant de p avec la vitesse v :
   plus grande racine de |p + v t| = r (0 si déjà sorti) *)
let duree_sortie r p v =
  let a = dot v v in
  if a < 1e-12 then infinity
  else begin
    let b = 2. *. dot p v and c = dot p p -. r *. r in
    let disc = b *. b -. 4. *. a *. c in
    if disc < 0. then 0.
    else Float.max 0. ((-. b +. sqrt disc) /. (2. *. a))
  end

let nouveau_troncon r (a : avion) now =
  let vel = polaire (kt *. a.speed) a.cap in
  { vit_ref = a.speed; cap_ref = a.cap; t0 = now; p0 = a.pos; vel;
    t_sortie = now +. duree_sortie r a.pos vel }

(* test exact d'un couple : fenêtre pendant laquelle la distance est < sep, tant que
   les deux avions sont encore dans le secteur, ou None *)
let fenetre_paire sep now t1 t2 =
  let tmax = Float.min t1.t_sortie t2.t_sortie -. now in
  if tmax <= 0. then None
  else begin
    let p = position t2 now -| position t1 now in   (* position relative *)
    let v = t2.vel -| t1.vel in                     (* vitesse relative *)
    let a = dot v v and b = 2. *. dot p v and c = dot p p -. sep *. sep in
    let bornes =
      if a < 1e-12 then (if c < 0. then Some (0., tmax) else None)   (* routes parallèles *)
      else begin
        let disc = b *. b -. 4. *. a *. c in
        if disc <= 0. then None
        else begin
          let s = sqrt disc in
          Some ((-. b -. s) /. (2. *. a), (-. b +. s) /. (2. *. a))
        end
      end in
    match bornes with
    | None -> None
    | Some (d, f) ->
      let d = Float.max d 0. and f = Float.min f tmax in
      if d < f then Some { debut = now +. d; fin = now +. f } else None
  end

let cle i j = if i < j then (i, j) else (j, i)

let voisins_de d i = try Hashtbl.find d.voisins i with Not_found -> []

(* oublie tous les conflits de l'avion i *)
let invalide d i =
  List.iter (fun j ->
      Hashtbl.remove d.fenetres (cle i j);
      Hashtbl.replace d.voisins j (List.filter (fun k -> k <> i) (voisins_de d j)))
    (voisins_de d i);
  Hashtbl.remove d.voisins i

let ajoute d i j w =
  Hashtbl.replace d.fenetres (cle i j) w;
  Hashtbl.replace d.voisins i (j :: voisins_de d i);
  Hashtbl.replace d.voisins j (i :: voisins_de d j)

(* A appeler à chaque pas, après l'avancement des avions et après tout changement de
   cap/vitesse (stratégie de résolution). [now] = temps de simulation courant (s).
   Peut être rappelée autant de fois que voulu : seuls les avions nouveaux, disparus
   ou dont le cap/la vitesse a changé déclenchent du travail. *)
let maj_conflits d (t : traffic) now =
  (* 1. avions présents *)
  let vivants = Hashtbl.create 64 in
  Array.iter (fun a -> if a.id <> -1 then Hashtbl.replace vivants a.id a) t.avions;
  (* 2. avions disparus (sortis du secteur) *)
  let disparus =
    Hashtbl.fold (fun id _ acc -> if Hashtbl.mem vivants id then acc else id :: acc)
      d.troncons [] in
  List.iter (fun id -> invalide d id; Hashtbl.remove d.troncons id) disparus;
  (* 3. avions nouveaux, ou dont le cap/la vitesse ont changé depuis leur tronçon *)
  let changes =
    Hashtbl.fold (fun id (a : avion) acc ->
        match Hashtbl.find_opt d.troncons id with
        | Some tr when tr.vit_ref = a.speed && tr.cap_ref = a.cap -> acc
        | _ -> a :: acc) vivants [] in
  (* 4. on oublie leurs conflits et on démarre un nouveau tronçon pour chacun *)
  List.iter (fun (a : avion) ->
      invalide d a.id;
      Hashtbl.replace d.troncons a.id (nouveau_troncon t.rayon a now)) changes;
  (* 5. chaque avion changé est testé contre tous les autres ; un couple dont les deux
        avions ont changé n'est testé qu'une fois.
        (si le nombre d'avions devient grand : remplacer ce parcours par une requête
        dans un index spatial) *)
  let est_change = Hashtbl.create 16 in
  List.iter (fun (a : avion) -> Hashtbl.replace est_change a.id ()) changes;
  List.iter (fun (a : avion) ->
      let ta = Hashtbl.find d.troncons a.id in
      Hashtbl.iter (fun id tb ->
          if id <> a.id && (a.id < id || not (Hashtbl.mem est_change id)) then
            match fenetre_paire separation now ta tb with
            | Some w -> ajoute d a.id id w
            | None -> ())
        d.troncons)
    changes

(* conflits (id1, id2, debut, fin) qui commencent dans les [horizon] prochaines
   secondes (120 s par défaut) et ne sont pas terminés, triés par date de début *)
let conflits_prevus ?(horizon = 120.) d now =
  Hashtbl.fold (fun (i, j) w acc ->
      if w.fin > now && w.debut <= now +. horizon then (i, j, w.debut, w.fin) :: acc
      else acc) d.fenetres []
  |> List.sort (fun (_, _, d1, _) (_, _, d2, _) -> compare d1 d2)

(* conflits d'un avion donné : (autre avion, debut, fin) *)
let conflits_de ?(horizon = 120.) d id now =
  List.filter_map (fun j ->
      match Hashtbl.find_opt d.fenetres (cle id j) with
      | Some w when w.fin > now && w.debut <= now +. horizon -> Some (j, w.debut, w.fin)
      | _ -> None) (voisins_de d id)

(*Algorithme d'évitement de collision*)
(* liste d'algorithmes a developper *)




(*boucle de simulation*)

