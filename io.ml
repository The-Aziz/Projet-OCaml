open Graphics
open Avions

(* Compilation : ocamlfind ocamlopt -package graphics,unix -linkpkg avions.ml io.ml traffic.ml main.ml -o simu *)

(*********)
(* Types *)
(*********)

type settings = {
  max_planes : int;
  radius : float;
  collision_radius : float;
  use_rl : bool;
}

type slider = {
  label : string;
  sl_x : int; sl_y : int; sl_w : int;
  vmin : int; vmax : int;
  mutable value : int;
}

(**************)
(* Constantes *)
(**************)
let win_w = 1000
let win_h = 700
let cx = 350                (* centre du secteur, en pixels *)
let cy = 350
let r_px = 320              (* rayon du secteur affiche, en pixels *)
let max_radius = 100        (* rayon max reglable, en NM *)

let grey = rgb 215 215 215

let open_window () =
  open_graph (Printf.sprintf " %dx%d" win_w win_h);
  set_window_title "Resolution de conflits - methodes reactives";
  auto_synchronize false

(************************)
(* Curseurs et bouton   *)
(************************)

let slider_px s = s.sl_x + (s.value - s.vmin) * s.sl_w / (s.vmax - s.vmin)

let draw_slider s =
  set_color black;
  moveto s.sl_x s.sl_y; lineto (s.sl_x + s.sl_w) s.sl_y;
  moveto s.sl_x (s.sl_y + 25);
  draw_string (Printf.sprintf "%s : %d" s.label s.value);
  set_color blue;
  fill_circle (slider_px s) s.sl_y 8;
  set_color black;
  draw_circle (slider_px s) s.sl_y 8

let on_slider s (x, y) =
  abs (y - s.sl_y) <= 14 && s.sl_x - 10 <= x && x <= s.sl_x + s.sl_w + 10

let set_slider s x =
  let x = max s.sl_x (min (s.sl_x + s.sl_w) x) in
  let range = s.vmax - s.vmin in
  s.value <- s.vmin + ((x - s.sl_x) * range + s.sl_w / 2) / s.sl_w

let btn_x = 700 and btn_y = 180 and btn_w = 250 and btn_h = 50
let mode_x = 700 and mode_y = 265 and mode_w = 250 and mode_h = 40

let on_button (x, y) =
  btn_x <= x && x <= btn_x + btn_w && btn_y <= y && y <= btn_y + btn_h

let on_mode_button (x, y) =
  mode_x <= x && x <= mode_x + mode_w && mode_y <= y && y <= mode_y + mode_h

let draw_button () =
  set_color green; fill_rect btn_x btn_y btn_w btn_h;
  set_color black; draw_rect btn_x btn_y btn_w btn_h;
  moveto (btn_x + btn_w / 2 - 25) (btn_y + btn_h / 2 - 5);
  draw_string "Lancer"

let draw_mode_button use_rl =
  set_color (if use_rl then cyan else yellow);
  fill_rect mode_x mode_y mode_w mode_h;
  set_color black; draw_rect mode_x mode_y mode_w mode_h;
  moveto (mode_x + 25) (mode_y + mode_h / 2 - 5);
  draw_string (if use_rl then "Mode : Agent RL (cliquer)" else "Mode : Baseline (cliquer)")

(*********************)
(* Ecran de reglages *)
(*********************)

(* Apercu : uniquement le secteur a la taille choisie *)
let draw_preview (radius : int) (n : int) (r_col : int) =
  let pr = r_px * radius / max_radius in
  set_color grey; fill_circle cx cy pr;
  set_color black; draw_circle cx cy pr;
  moveto (cx - 140) (cy + pr + 8);
  draw_string (Printf.sprintf "Secteur : rayon %d NM, %d avions max, collision %d NM" radius n r_col)

(* Retourne les reglages choisis *)
let settings_screen () : settings =
  let s_n = { label = "Nombre max d'avions"; sl_x = 700; sl_y = 540; sl_w = 250;
              vmin = 1; vmax = 50; value = 10 } in
  let s_r = { label = "Rayon du secteur (NM)"; sl_x = 700; sl_y = 450; sl_w = 250;
              vmin = 10; vmax = max_radius; value = 50 } in
  let s_c = { label = "Rayon de collision (NM)"; sl_x = 700; sl_y = 360; sl_w = 250;
              vmin = 1; vmax = 15; value = 3 } in
  let use_rl = ref true in
  let dragging : slider option ref = ref None in
  let was_down = ref false in
  let fin = ref false in
  let redraw () =
    clear_graph ();
    draw_preview s_r.value s_n.value s_c.value;
    draw_slider s_n; draw_slider s_r; draw_slider s_c;
    draw_mode_button !use_rl;
    draw_button ();
    synchronize ()
  in
  redraw ();
  while not !fin do
    let st = wait_next_event [Button_down; Button_up; Mouse_motion] in
    let p = (st.mouse_x, st.mouse_y) in
    if st.button then begin
      match !dragging with
      | Some s -> set_slider s st.mouse_x
      | None ->
        if on_slider s_n p then (dragging := Some s_n; set_slider s_n st.mouse_x)
        else if on_slider s_r p then (dragging := Some s_r; set_slider s_r st.mouse_x)
        else if on_slider s_c p then (dragging := Some s_c; set_slider s_c st.mouse_x)
        else if not !was_down && on_mode_button p then use_rl := not !use_rl
        else if on_button p then fin := true
    end else dragging := None;
    was_down := st.button;
    redraw ()
  done;
  { max_planes = s_n.value;
    radius = float s_r.value;
    collision_radius = float s_c.value;
    use_rl = !use_rl }

(*********************************)
(* Affichage du secteur (vide)   *)
(*********************************)

(* Dessine le secteur sans synchroniser : les avions sont dessines par-dessus *)
let draw_sector (s : settings) : unit =
  clear_graph ();
  set_color grey; fill_circle cx cy r_px;
  set_color black; draw_circle cx cy r_px;
  moveto 700 620; draw_string (Printf.sprintf "Rayon du secteur : %.0f NM" s.radius);
  moveto 700 595; draw_string (Printf.sprintf "Avions max : %d" s.max_planes);
  moveto 700 570; draw_string (Printf.sprintf "Rayon collision : %.1f NM" s.collision_radius);
  moveto 700 545; draw_string (Printf.sprintf "Mode : %s" (if s.use_rl then "Agent RL" else "Baseline"));
  moveto 700 100; draw_string "Touche q : quitter"

let display_sector (s : settings) : unit =
  draw_sector s;
  synchronize ()




(* true si l'utilisateur a appuye sur 'q' *)
let quit_requested () : bool =
  let q = ref false in
  while key_pressed () do
    if read_key () = 'q' then q := true
  done;
  !q


(*********************************)
(* Affichage avion               *)
(*********************************)

(* NM (repere centre sur le secteur) -> pixels *)
let px_of_nm (s : settings) (v : vec) : int * int =
  let k = float r_px /. s.radius in
  (cx + int_of_float (Float.round (v.x *. k)),
   cy + int_of_float (Float.round (v.y *. k)))

(* Un avion : un point rouge, un trait dans le sens du cap, son numero *)
let draw_plane (s : settings) (a : avion) : unit =
  if a.id <> -1 then begin
    let (px, py) = px_of_nm s a.pos in
    set_color red;
    fill_circle px py 3;
    moveto px py;
    lineto (px + int_of_float (12. *. cos a.cap))
           (py + int_of_float (12. *. sin a.cap));
    set_color black;
    moveto (px + 5) (py + 5);
    draw_string (string_of_int a.id)
  end

(* Secteur + tous les avions + statistiques, puis synchronize *)
let display_traffic (s : settings) (avions : avion array) (nb : int) (t : float)
    (nb_conflits : int) (temps_moy : float) : unit =
  draw_sector s;
  Array.iter (draw_plane s) avions;
  set_color black;
  moveto 700 505;
  draw_string (Printf.sprintf "t = %.0f s   avions presents : %d" t nb);
  moveto 700 480;
  draw_string (Printf.sprintf "Conflits detectes : %d" nb_conflits);
  moveto 700 455;
  draw_string (Printf.sprintf "Temps moyen cercle : %.1f s" temps_moy);
  synchronize ()