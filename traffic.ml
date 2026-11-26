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
}

(* Création d'une instance de traffic *)
(* id = -1  équivalent à un avion non initialisé *)
let create_traffic max_avions rayon lambda = {
  avions = Array.init max_avions (fun _ -> avion_vide);
  max_avions;
  rayon;
  lambda;
  nb_avions = 0;
  id_counter = 0;
}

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

let generate_plane (t : traffic) =
  match emplacement_libre t with
  | None -> ()  (* Pas d'emplacement libre *)
  | Some index ->
      let id = t.id_counter in
      let speed = Random.float 200. +. 100. in 
      let cap = Random.float (2. *. pi) -. pi in       
      let angleinit = Random.float (2. *. pi) in
      let anglefinal = Random.float (2. *. pi) in
      let pos = polaire t.rayon angleinit in
      let target = polaire t.rayon anglefinal in
      let new_plane = { id; speed; cap; target; pos } in
      t.avions.(index) <- new_plane;
      t.nb_avions <- t.nb_avions + 1;
      t.id_counter <- t.id_counter + 1


let generate_traffic (t :traffic) dt = (*génération du trafic suivant le processus de Poisson*)
  let n = knuth_poisson (t.lambda *. dt) in
  for _ = 1 to n do
    generate_plane t
  done


let a_quitte_secteur (t : traffic) a =
  norme a.pos >= t.rayon && dot a.pos (polaire 1. a.cap) > 0.

let step_traffic (t : traffic) dt =
  Array.iter (fun a -> if a.id <> -1 then advance a dt) t.avions;
  Array.iteri (fun i a ->
    if a.id <> -1 && a_quitte_secteur t a then begin
      t.avions.(i) <- avion_vide;
      t.nb_avions <- t.nb_avions - 1
    end) t.avions;
  generate_traffic t dt
 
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

