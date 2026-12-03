open Io

(*dt base 1 sec*)
let dt = 1.
let steps_per_frame = 5      (* acceleration : 5 s simulees par image *)
let lambda = 1. /. 20.       (* arrivees par seconde : 1 avion / 20 s en moyenne *)
let weights_file = "weights.dat"

let run_gui () =
  open_window ();
  let s = settings_screen () in
  Avions.set_rayon_collision s.collision_radius;
  let t = Traffic.create_traffic ~r_collision:s.collision_radius s.max_planes s.radius lambda in
  let det = Traffic.creer_detecteur () in
  let ag =
    if s.use_rl && Sys.file_exists weights_file then
      Some (Rl.agent_of_weights weights_file)
    else if s.use_rl then begin
      Printf.printf "Info : %s introuvable, agent RL non entraine utilise.\n%!" weights_file;
      Some (Rl.create_agent ())
    end else None in
  let fin = ref false and temps = ref 0. in
  while not !fin do
    for _ = 1 to steps_per_frame do
      (match ag with
       | Some a -> Rl.step_rl ~training:false ~eps:0. a det t dt !temps
       | None -> ignore (Traffic.step_baseline t dt !temps));
      temps := !temps +. dt
    done;
    display_traffic s t.Traffic.avions t.Traffic.nb_avions !temps
      t.Traffic.nb_conflits (Traffic.temps_moyen_secteur t);
    if quit_requested () then fin := true;
    Unix.sleepf 0.03
  done;
  Graphics.close_graph ()

let () =
  Random.self_init ();
  let argc = Array.length Sys.argv in
  if argc > 1 then
    match Sys.argv.(1) with
    | "--train" ->
        let episodes = if argc > 2 then int_of_string Sys.argv.(2) else 100 in
        let r_col = if argc > 3 then float_of_string Sys.argv.(3) else 3. in
        ignore (Rl.train_agent ~episodes ~r_collision:r_col ~weights_path:weights_file ())
    | "--eval" ->
        let r_col = if argc > 2 then float_of_string Sys.argv.(2) else 3. in
        Rl.evaluate_suite ~r_collision:r_col ~weights_path:weights_file ()
    | "--all" ->
        let episodes = if argc > 2 then int_of_string Sys.argv.(2) else 100 in
        let r_col = if argc > 3 then float_of_string Sys.argv.(3) else 3. in
        ignore (Rl.train_agent ~episodes ~r_collision:r_col ~weights_path:weights_file ());
        Rl.evaluate_suite ~r_collision:r_col ~weights_path:weights_file ()
    | _ ->
        Printf.printf "Usage:\n  %s              (mode graphique)\n  %s --train [episodes] [r_collision]\n  %s --eval [r_collision]\n  %s --all [episodes] [r_collision]\n%!"
          Sys.argv.(0) Sys.argv.(0) Sys.argv.(0) Sys.argv.(0)
  else
    run_gui ()
