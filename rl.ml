open Avions
open Traffic

(* Agent RL partage (Double DQN en OCaml pur) controlant les virages gauche/tout droit/droite
   des avions lorsqu'un conflit est detecte par [Traffic.conflits_de]. *)

let state_dim = 10
let hidden1 = 32
let hidden2 = 32
let num_actions = 3
let horizon_detection = 120.

(* Actions : 0 = gauche (+taux_virage), 1 = tout droit (0), 2 = droite (-taux_virage) *)
let apply_action (a : avion) dt action =
  match action with
  | 0 -> turn a dt (a.cap +. taux_virage *. dt)
  | 1 -> ()
  | _ -> turn a dt (a.cap -. taux_virage *. dt)

(* Etat d'entree (10 variables normalisees) :
   [my.x/r; my.y/r; my.speed/300; cos my.cap; sin my.cap;
    other.x/r; other.y/r; other.speed/300; cos other.cap; sin other.cap] *)
let encode_state rayon (me : avion) (other : avion) =
  [|
    me.pos.x /. rayon;
    me.pos.y /. rayon;
    me.speed /. 300.;
    cos me.cap;
    sin me.cap;
    other.pos.x /. rayon;
    other.pos.y /. rayon;
    other.speed /. 300.;
    cos other.cap;
    sin other.cap;
  |]

(***********************************)
(* Reseau de neurones (MLP + Adam) *)
(***********************************)

type layer = {
  in_d : int;
  out_d : int;
  w : float array array;
  b : float array;
  mw : float array array;
  vw : float array array;
  mb : float array;
  vb : float array;
}

type mlp = {
  l1 : layer;
  l2 : layer;
  l3 : layer;
  mutable adam_t : int;
}

let create_layer in_d out_d =
  let scale = sqrt (6. /. float (in_d + out_d)) in
  let w = Array.init out_d (fun _ ->
    Array.init in_d (fun _ -> (Random.float 2. -. 1.) *. scale)) in
  {
    in_d; out_d; w;
    b = Array.make out_d 0.;
    mw = Array.init out_d (fun _ -> Array.make in_d 0.);
    vw = Array.init out_d (fun _ -> Array.make in_d 0.);
    mb = Array.make out_d 0.;
    vb = Array.make out_d 0.;
  }

let copy_layer src =
  let copy_mat m = Array.map Array.copy m in
  {
    in_d = src.in_d;
    out_d = src.out_d;
    w = copy_mat src.w;
    b = Array.copy src.b;
    mw = copy_mat src.mw;
    vw = copy_mat src.vw;
    mb = Array.copy src.mb;
    vb = Array.copy src.vb;
  }

let create_mlp () = {
  l1 = create_layer state_dim hidden1;
  l2 = create_layer hidden1 hidden2;
  l3 = create_layer hidden2 num_actions;
  adam_t = 0;
}

let copy_mlp net = {
  l1 = copy_layer net.l1;
  l2 = copy_layer net.l2;
  l3 = copy_layer net.l3;
  adam_t = net.adam_t;
}

let sync_layer_weights dst src =
  for j = 0 to dst.out_d - 1 do
    dst.b.(j) <- src.b.(j);
    for i = 0 to dst.in_d - 1 do
      dst.w.(j).(i) <- src.w.(j).(i)
    done
  done

let sync_target target online =
  sync_layer_weights target.l1 online.l1;
  sync_layer_weights target.l2 online.l2;
  sync_layer_weights target.l3 online.l3

let forward_layer (l : layer) (x : float array) ~use_tanh =
  let y = Array.make l.out_d 0. in
  for j = 0 to l.out_d - 1 do
    let s = ref l.b.(j) in
    let wj = l.w.(j) in
    for i = 0 to l.in_d - 1 do
      s := !s +. wj.(i) *. x.(i)
    done;
    y.(j) <- if use_tanh then tanh !s else !s
  done;
  y

let forward_mlp net x =
  let h1 = forward_layer net.l1 x ~use_tanh:true in
  let h2 = forward_layer net.l2 h1 ~use_tanh:true in
  let out = forward_layer net.l3 h2 ~use_tanh:false in
  (h1, h2, out)

let predict_q net x =
  let (_, _, out) = forward_mlp net x in
  out

let argmax (a : float array) =
  let best = ref 0 in
  for i = 1 to Array.length a - 1 do
    if a.(i) > a.(!best) then best := i
  done;
  !best

let clip_grad g = Float.max (-1.) (Float.min 1. g)

type layer_grad = {
  gw : float array array;
  gb : float array;
}

let create_layer_grad l = {
  gw = Array.init l.out_d (fun _ -> Array.make l.in_d 0.);
  gb = Array.make l.out_d 0.;
}

let zero_layer_grad g =
  Array.fill g.gb 0 (Array.length g.gb) 0.;
  Array.iter (fun row -> Array.fill row 0 (Array.length row) 0.) g.gw

let accum_layer_grad (l : layer) (g : layer_grad) x (delta : float array) =
  for j = 0 to l.out_d - 1 do
    let d = delta.(j) in
    g.gb.(j) <- g.gb.(j) +. d;
    let gwj = g.gw.(j) in
    for i = 0 to l.in_d - 1 do
      gwj.(i) <- gwj.(i) +. d *. x.(i)
    done
  done

let backprop_tanh (l : layer) (h_prev : float array) (delta_next : float array) =
  let delta = Array.make l.in_d 0. in
  for i = 0 to l.in_d - 1 do
    let s = ref 0. in
    for j = 0 to l.out_d - 1 do
      s := !s +. l.w.(j).(i) *. delta_next.(j)
    done;
    let h = h_prev.(i) in
    delta.(i) <- !s *. (1. -. h *. h)
  done;
  delta

let adam_step_layer l g ~lr ~inv_batch ~b1_corr ~b2_corr =
  let beta1 = 0.9 and beta2 = 0.999 and eps = 1e-8 in
  for j = 0 to l.out_d - 1 do
    let gb = clip_grad (g.gb.(j) *. inv_batch) in
    l.mb.(j) <- beta1 *. l.mb.(j) +. (1. -. beta1) *. gb;
    l.vb.(j) <- beta2 *. l.vb.(j) +. (1. -. beta2) *. gb *. gb;
    let mhat = l.mb.(j) /. b1_corr and vhat = l.vb.(j) /. b2_corr in
    l.b.(j) <- l.b.(j) -. lr *. mhat /. (sqrt vhat +. eps);
    let gwj = g.gw.(j) and wj = l.w.(j)
    and mwj = l.mw.(j) and vwj = l.vw.(j) in
    for i = 0 to l.in_d - 1 do
      let gw = clip_grad (gwj.(i) *. inv_batch) in
      mwj.(i) <- beta1 *. mwj.(i) +. (1. -. beta1) *. gw;
      vwj.(i) <- beta2 *. vwj.(i) +. (1. -. beta2) *. gw *. gw;
      let mhat = mwj.(i) /. b1_corr and vhat = vwj.(i) /. b2_corr in
      wj.(i) <- wj.(i) -. lr *. mhat /. (sqrt vhat +. eps)
    done
  done

(*******************************)
(* Sauvegarde / Chargement     *)
(*******************************)

let save_layer oc l =
  Printf.fprintf oc "%d %d\n" l.in_d l.out_d;
  for j = 0 to l.out_d - 1 do
    Printf.fprintf oc "%.17g\n" l.b.(j);
    for i = 0 to l.in_d - 1 do
      Printf.fprintf oc "%.17g\n" l.w.(j).(i)
    done
  done

let load_layer ic =
  let line = String.trim (input_line ic) in
  let (in_d, out_d) = Scanf.sscanf line "%d %d" (fun a b -> (a, b)) in
  let l = create_layer in_d out_d in
  for j = 0 to out_d - 1 do
    l.b.(j) <- float_of_string (String.trim (input_line ic));
    for i = 0 to in_d - 1 do
      l.w.(j).(i) <- float_of_string (String.trim (input_line ic))
    done
  done;
  l

let save_weights path net =
  let oc = open_out path in
  save_layer oc net.l1;
  save_layer oc net.l2;
  save_layer oc net.l3;
  close_out oc

let load_weights path =
  let ic = open_in path in
  let l1 = load_layer ic in
  let l2 = load_layer ic in
  let l3 = load_layer ic in
  close_in ic;
  { l1; l2; l3; adam_t = 0 }

(*******************************)
(* Replay Buffer & Double DQN  *)
(*******************************)

type transition = {
  s : float array;
  a : int;
  r : float;
  s_next : float array;
  done_flag : bool;
}

type replay_buffer = {
  cap : int;
  buf : transition option array;
  mutable pos : int;
  mutable size : int;
}

let create_replay cap = {
  cap;
  buf = Array.make cap None;
  pos = 0;
  size = 0;
}

let push_transition rb tr =
  rb.buf.(rb.pos) <- Some tr;
  rb.pos <- (rb.pos + 1) mod rb.cap;
  if rb.size < rb.cap then rb.size <- rb.size + 1

type agent = {
  online : mlp;
  target : mlp;
  replay : replay_buffer;
  g1 : layer_grad;
  g2 : layer_grad;
  g3 : layer_grad;
  gamma : float;
  lr : float;
  mutable train_steps : int;
}

let create_agent ?(replay_cap = 20000) ?(gamma = 0.99) ?(lr = 1e-3) () =
  let online = create_mlp () in
  let target = copy_mlp online in
  {
    online; target;
    replay = create_replay replay_cap;
    g1 = create_layer_grad online.l1;
    g2 = create_layer_grad online.l2;
    g3 = create_layer_grad online.l3;
    gamma; lr;
    train_steps = 0;
  }

let agent_of_weights path =
  let online = load_weights path in
  let target = copy_mlp online in
  {
    online; target;
    replay = create_replay 1;
    g1 = create_layer_grad online.l1;
    g2 = create_layer_grad online.l2;
    g3 = create_layer_grad online.l3;
    gamma = 0.99; lr = 1e-3;
    train_steps = 0;
  }

let select_action net state ~eps =
  if eps > 0. && Random.float 1. < eps then Random.int num_actions
  else argmax (predict_q net state)

let train_batch ag ~batch_size =
  if ag.replay.size < batch_size then 0.
  else begin
    zero_layer_grad ag.g1;
    zero_layer_grad ag.g2;
    zero_layer_grad ag.g3;
    let total_loss = ref 0. in
    for _ = 1 to batch_size do
      let idx = Random.int ag.replay.size in
      match ag.replay.buf.(idx) with
      | None -> ()
      | Some tr ->
          let target_q =
            if tr.done_flag then tr.r
            else begin
              let best_a = argmax (predict_q ag.online tr.s_next) in
              let q_next = predict_q ag.target tr.s_next in
              tr.r +. ag.gamma *. q_next.(best_a)
            end in
          let (h1, h2, q_pred) = forward_mlp ag.online tr.s in
          let err = q_pred.(tr.a) -. target_q in
          let abs_e = abs_float err in
          let loss = if abs_e <= 1. then 0.5 *. err *. err else abs_e -. 0.5 in
          total_loss := !total_loss +. loss;
          let d_out = Array.make num_actions 0. in
          d_out.(tr.a) <-
            (if abs_e <= 1. then err else if err > 0. then 1. else -1.);
          accum_layer_grad ag.online.l3 ag.g3 h2 d_out;
          let d_h2 = backprop_tanh ag.online.l3 h2 d_out in
          accum_layer_grad ag.online.l2 ag.g2 h1 d_h2;
          let d_h1 = backprop_tanh ag.online.l2 h1 d_h2 in
          accum_layer_grad ag.online.l1 ag.g1 tr.s d_h1
    done;
    ag.online.adam_t <- ag.online.adam_t + 1;
    let t_f = float ag.online.adam_t in
    let b1_corr = 1. -. (0.9 ** t_f) in
    let b2_corr = 1. -. (0.999 ** t_f) in
    let inv_batch = 1. /. float batch_size in
    adam_step_layer ag.online.l1 ag.g1 ~lr:ag.lr ~inv_batch ~b1_corr ~b2_corr;
    adam_step_layer ag.online.l2 ag.g2 ~lr:ag.lr ~inv_batch ~b1_corr ~b2_corr;
    adam_step_layer ag.online.l3 ag.g3 ~lr:ag.lr ~inv_batch ~b1_corr ~b2_corr;
    ag.train_steps <- ag.train_steps + 1;
    if ag.train_steps mod 100 = 0 then sync_target ag.target ag.online;
    !total_loss *. inv_batch
  end

(*****************************************)
(* Boucle de controle RL & Evaluation    *)
(*****************************************)

let zeros_state () = Array.make state_dim 0.

(* Un pas de simulation controle par l'agent RL :
   - seuls les avions ayant un conflit detecte par [conflits_de] sont pilotes par le modele ;
   - les autres suivent leur cible via [steer_to_target] ;
   - chaque nouvel episode de conflit (< rayon_collision) inflige (-1/nb_avions - 0.05) aux avions impliques. *)
let step_rl ?(constant_n = false) ?(training = false) ?(eps = 0.)
    (ag : agent) (det : detecteur) (t : traffic) dt now =
  maj_conflits det t now;
  let nb_avions_now = max 1 t.nb_avions in
  let acted = ref [] in
  Array.iter (fun a ->
    if a.id <> -1 then begin
      match conflits_de ~horizon:horizon_detection det a.id now with
      | (other_id, _, _) :: _ ->
          (match find_avion_opt t other_id with
           | Some other ->
               let s = encode_state t.rayon a other in
               let act = select_action ag.online s ~eps in
               apply_action a dt act;
               if training then acted := (a.id, s, act) :: !acted
           | None -> steer_to_target a dt)
      | [] -> steer_to_target a dt
    end) t.avions;
  let nouveaux = step_traffic_at ~constant_n t dt now in
  if training && !acted <> [] then begin
    let t_next = now +. dt in
    maj_conflits det t t_next;
    let penalties = Hashtbl.create 16 in
    let add_pen id p =
      let prev = match Hashtbl.find_opt penalties id with Some v -> v | None -> 0. in
      Hashtbl.replace penalties id (prev +. p)
    in
    let pen = (-1. /. float nb_avions_now) -. 0.05 in
    List.iter (fun (id1, id2) ->
      add_pen id1 pen;
      add_pen id2 pen) nouveaux;
    List.iter (fun (id, s, act) ->
      let r = match Hashtbl.find_opt penalties id with Some v -> v | None -> 0. in
      match find_avion_opt t id with
      | None ->
          push_transition ag.replay { s; a = act; r; s_next = zeros_state (); done_flag = true }
      | Some a_next ->
          (match conflits_de ~horizon:horizon_detection det id t_next with
           | (other_id, _, _) :: _ ->
               (match find_avion_opt t other_id with
                | Some other_next ->
                    let s_next = encode_state t.rayon a_next other_next in
                    push_transition ag.replay { s; a = act; r; s_next; done_flag = false }
                | None ->
                    push_transition ag.replay { s; a = act; r; s_next = zeros_state (); done_flag = true })
           | [] ->
               push_transition ag.replay { s; a = act; r; s_next = zeros_state (); done_flag = true }))
      !acted
  end

(* Entrainement leger (CPU) sur plusieurs densites d'avions *)
let train_agent ?(episodes = 100) ?(episode_duration = 800.) ?(dt = 2.)
    ?(radius = 50.) ?(r_collision = 3.) ?(weights_path = "weights.dat") () =
  let ag = create_agent () in
  let densities = [|5; 10; 15; 20; 25; 30; 40|] in
  let total_steps = ref 0 in
  for ep = 1 to episodes do
    let n_planes = densities.(Random.int (Array.length densities)) in
    let frac = float (ep - 1) /. float (max 1 (episodes - 1)) in
    let eps = Float.max 0.05 (1.0 -. 0.95 *. (frac /. 0.7)) in
    let t = create_traffic ~r_collision n_planes radius 0. in
    let det = creer_detecteur () in
    fill_traffic_at t 0.;
    let now = ref 0. in
    let loss_sum = ref 0. and loss_cnt = ref 0 in
    let n_steps = int_of_float (episode_duration /. dt) in
    for _ = 1 to n_steps do
      step_rl ~constant_n:true ~training:true ~eps ag det t dt !now;
      now := !now +. dt;
      incr total_steps;
      if !total_steps mod 8 = 0 && ag.replay.size >= 256 then begin
        let l = train_batch ag ~batch_size:32 in
        loss_sum := !loss_sum +. l;
        incr loss_cnt
      end
    done;
    if ep mod 10 = 0 || ep = 1 || ep = episodes then begin
      let avg_loss = if !loss_cnt = 0 then 0. else !loss_sum /. float !loss_cnt in
      Printf.printf "Ep %3d/%d | N=%2d | eps=%.2f | conflits=%3d | t_moy=%.1fs | loss=%.4f\n%!"
        ep episodes n_planes eps t.nb_conflits (temps_moyen_secteur t) avg_loss
    end
  done;
  save_weights weights_path ag.online;
  Printf.printf "Poids sauvegardes dans %s\n%!" weights_path;
  ag

(* Mesure des performances (nb de conflits et temps moyen dans le cercle)
   pour un nombre donne d'avions maintenu constant dans le secteur. *)
let run_eval_episode ~use_rl ?ag ~n_planes ~radius ~r_collision ~warmup ~duration ~dt () =
  let t = create_traffic ~r_collision n_planes radius 0. in
  let det = creer_detecteur () in
  fill_traffic_at t 0.;
  let now = ref 0. in
  let step_fn () =
    if use_rl then
      match ag with
      | Some a -> step_rl ~constant_n:true ~training:false ~eps:0. a det t dt !now
      | None -> ignore (step_baseline ~constant_n:true t dt !now)
    else
      ignore (step_baseline ~constant_n:true t dt !now)
  in
  let w_steps = int_of_float (warmup /. dt) in
  for _ = 1 to w_steps do
    step_fn ();
    now := !now +. dt
  done;
  (* reinitialisation des compteurs apres echauffement *)
  t.nb_conflits <- 0;
  t.temps_total_vol <- 0.;
  t.nb_avions_sortis <- 0;
  let d_steps = int_of_float (duration /. dt) in
  for _ = 1 to d_steps do
    step_fn ();
    now := !now +. dt
  done;
  (t.nb_conflits, temps_moyen_secteur t, t.nb_avions_sortis)

let evaluate_suite ?(seeds = 3) ?(warmup = 200.) ?(duration = 1000.) ?(dt = 2.)
    ?(radius = 50.) ?(r_collision = 3.) ?(weights_path = "weights.dat")
    ?(csv_path = "results.csv") () =
  let ag =
    if Sys.file_exists weights_path then begin
      Printf.printf "Chargement du modele RL depuis %s\n%!" weights_path;
      agent_of_weights weights_path
    end else begin
      Printf.printf "Attention : %s introuvable, utilisation d'un modele non entraine.\n%!" weights_path;
      create_agent ()
    end in
  let oc = open_out csv_path in
  Printf.fprintf oc "n_planes,mode,avg_conflicts,avg_time_in_circle,avg_exits\n";
  Printf.printf "\n%-8s | %-10s | %-14s | %-18s | %-10s\n"
    "N_avions" "Mode" "Conflits_moy" "Temps_moy_cercle(s)" "Sorties_moy";
  Printf.printf "%s\n" (String.make 72 '-');
  let densities = [|5; 10; 15; 20; 25; 30; 40; 50|] in
  Array.iter (fun n_planes ->
    List.iter (fun (label, use_rl) ->
      let sum_c = ref 0. and sum_t = ref 0. and sum_e = ref 0. in
      for s = 1 to seeds do
        Random.init (1000 * n_planes + s);
        let (c, tm, ex) =
          run_eval_episode ~use_rl ~ag ~n_planes ~radius ~r_collision ~warmup ~duration ~dt () in
        sum_c := !sum_c +. float c;
        sum_t := !sum_t +. tm;
        sum_e := !sum_e +. float ex
      done;
      let fs = float seeds in
      let mc = !sum_c /. fs and mt = !sum_t /. fs and me = !sum_e /. fs in
      Printf.fprintf oc "%d,%s,%.4f,%.4f,%.4f\n" n_planes label mc mt me;
      Printf.printf "%-8d | %-10s | %-14.2f | %-18.2f | %-10.1f\n%!"
        n_planes label mc mt me)
      [("baseline", false); ("rl", true)])
    densities;
  close_out oc;
  Printf.printf "\nResultats enregistres dans %s\n%!" csv_path
