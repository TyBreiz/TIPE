open Dist;;
open Boids;;
let w = ref 1000;;
let h = ref 1000;;
let width = ref 11500;;
let height = ref 11500;;
let n = 0;;
let m = 0;;
let size = 75;;
let obs_size = ref 0;;
let acc_max = ref 0.5;;
let speed_max = 1.5;;
let time = 0.03;;
let a = ref 10.;;
let c = ref 1.;;
let s = ref 100.;;
let rad = ref 10.;;

(*let default_dog = ref {
    pos = (900.989973952, 412.856638189);
    speed = (3.4048106351, 0.555912513332);
    accel = (0.481325662495, 0.135372104304);
    r = 19.4401110761;
    radius = 410.889813696;
    max_speed = 3.44989480758;
    k = 13;
    c = (25.8340985799, (55.8196468221, 33.0899463714));
    a = (47.6886737399, (25.3648947663, 119.910028239));
    s = (109196.911471, (116.848824713, 9.47640502285));
    ra = (22.2188246486, (57.2217140444, 207.420432276));
  };;*)
let default_dog = ref {
    pos = (500., 500.);
    speed = (-6.16939268118, -0.323438965944);
    accel = (-0.461219812609, -0.193070672183);
    r = 138.362163838;
    radius = 1296.48657768;
    max_speed = 6.17786523156;
    k = 8;
    c = (103.602518221, (18.8323117096, 302.618361551));
    a = (60.7490120571, (75.4994544951, 371.831811967));
    s = (51883.3509114, (122.847247862, 12.5795521892));
    ra = (26.6226890525, (42.0621351447, 228.214059842));
  };;
(*let default_dog  = ref  {
    pos = (251.268477926, 249.199401966);
    speed = (0.845973378459, -0.533222066876);
    accel = (0.42346883118, -0.265846100252);
    r = 122.033552015;
    radius = 484.561854985;
    max_speed = 2.55860524129;
    k = 7;
    c = (73.0361656843, (23.8387393544, 340.02244599));
    a = (18.9037736447, (88.4746289416, 57.5304337912));
    s = (124033.874396, (146.400008694, 12.6860859292));
    ra = (42.2510848843, (27.4666741932, 288.957149967));
  };;*)

(*let default_dog  = ref  {
    pos = (500., 500.);
    speed = (0., 0.);
    accel = (0., 0.);
    r = 60.;
    radius = 500.;
    max_speed = 2.5;
    k = 7;
    c = (5., (1., 500.));
    a = (10., (1., 250.));
    s = (100., (1., 30.));
    ra = (10., (1., 100.));
  };;*)

let rec display dog (flock : boid array) acc_max size obs_size obstacles width height time rad =
  (*let (x, y) = Graphics.mouse_pos () in
  obstacles.(0) <- {pos = (500./.2., 500./.2.);
                    radius = 100.; force = 10.};*)
  (*Graphics.remember_mode false;
  Graphics.set_color Graphics.green;
  Graphics.fill_circle
    (int_of_float (fst flock.(0).pos))
    (int_of_float (snd flock.(0).pos)) 200;
  Graphics.set_color Graphics.blue;
  Graphics.fill_circle
    (int_of_float (fst flock.(0).pos))
    (int_of_float (snd flock.(0).pos)) 100;
  Graphics.set_color Graphics.red;
  Graphics.fill_circle
    (int_of_float (fst flock.(0).pos))
    (int_of_float (snd flock.(0).pos)) 15;*)
    (*if (Graphics.key_pressed ()) then (
    let key = (Graphics.read_key ()) in
    if key = 'a' then
      rad := (!rad +. 10.)
    else if key = 'z' then
      rad := (!rad -. 10.)
  );*)
  next_flock !dog flock acc_max size 7 obstacles obs_size width height !a !c !s;
  eval dog flock 0.5 size obstacles obs_size width height;
  Graphics.synchronize ();
  (*Graphics.clear_graph ();*)
  chien !dog;
  (*Graphics.remember_mode true;
  Graphics.fill_circle (fst !dog.pos |> int_of_float) (snd !dog.pos |> int_of_float) 1;
  Graphics.remember_mode false:*)
  (*boid flock.(0) (Graphics.red);*)
  for i=0 to size-1 do
    boid flock.(i) (Graphics.blue);
    (*Graphics.remember_mode true;
    Graphics.fill_circle (fst flock.(i).pos |> int_of_float) (snd flock.(i).pos |> int_of_float) 1;
    Graphics.remember_mode false;*)
  done;

  (*obstacle obstacles.(0) false;*)
  for i=0 to obs_size-1 do
    obstacle obstacles.(i) true;
  done;
  (*let map = vector_map flock size mapping (int_of_float width) (int_of_float height) 10 in
  show_map map (int_of_float width) (int_of_float height) 10;*)
  Unix.sleepf time;
  display dog flock acc_max size obs_size obstacles width height time rad;
;;

(*let rec display_one flock acc_max size obs_size obstacles width height time=
  next_flock flock acc_max size 5 obstacles obs_size width height !a !c !s;
  Graphics.synchronize ();
  eval flock size width height;
  for i=0 to size-1 do
    boid flock.(i);
  done;
for i=0 to obs_size-1 do
    obstacle obstacles.(i);
  done;
  Unix.sleepf time;
  Graphics.clear_graph ();
  display flock acc_max size obs_size obstacles width height time;
;;*)




if Array.length (Sys.argv) = 3 then (width := (int_of_string Sys.argv.(1)); height := (int_of_string Sys.argv.(2)));;
if Array.length (Sys.argv) = 6 then (
  acc_max := (float_of_string Sys.argv.(1));
  obs_size := (int_of_string Sys.argv.(2));
  a := (float_of_string Sys.argv.(3));
  c := (float_of_string Sys.argv.(4));
  s := (float_of_string Sys.argv.(5)));;

Graphics.open_graph (" "^(string_of_int !w)^"x"^(string_of_int !h));;
Random.self_init ();;
Graphics.set_line_width 2;;

let flock = new_flock (float_of_int !w) (float_of_int !h) 0. speed_max 0. !acc_max size;;
(*let obstacles  = ref (Array.init !obs_size (fun _ ->  {pos = (Random.float (float_of_int !width), Random.float (float_of_int !height));
                                          radius = Random.float 50.; force = 10.}));;*)

let obs = Array.make (2*(m+n)) {pos = (0., 0.); radius = float_of_int (30); force = 10.};;
for i = 0 to m-1 do
  obs.(i) <- {pos = (1., float_of_int ((i*(!w))/m)); radius = float_of_int (30); force = 10.};
done;
for i = m to 2*m-1 do
  obs.(i) <- {pos = (float_of_int (!h), float_of_int (((i-m)*(!w))/m)); radius = float_of_int (30); force = 10.};
done;
for i = 2*m to n+2*m-1 do
  obs.(i) <- {pos = (float_of_int (((i-2*m)*(!h))/n)), 1.; radius = float_of_int (30); force = 10.};
done;
for i = 2*m+n to 2*n+2*m-1 do
  obs.(i) <- {pos = (float_of_int (((i-2*m-n)*(!h))/n)), float_of_int (!w); radius = float_of_int (30); force = 10.};
done;
obs_size := 2*(n+m);;

(*let on_click l (x, y) b =
  obstacles := Array.of_list ({pos = (float_of_int x, float_of_int y);
                               radius = !rad; force = 10.}::(Array.to_list l));
  if b then (obstacle (!obstacles.(0)) b); (*Le b sert a savoir si l'obstacle est persistant ou pas, vis a vis de graphics*)
  obs_size := !obs_size + 1;;

*)
let main (s : Graphics.status) =
  (*if s.button then on_click !obstacles (s.mouse_x, s.mouse_y) true
  else
    on_click !obstacles (s.mouse_x, s.mouse_y) false;*)
    display default_dog flock !acc_max size 1  [|{pos = (500., 500.); radius = 500.; force = 10.}|] (float_of_int !width) (float_of_int !height) time rad;;

Graphics.loop_at_exit [Graphics.Button_down; Graphics.Key_pressed] (main);;

(*let generation_fun (t : Graphics.status) =
  let seed = new_seed 1 100. 2000. 5. 20 100. 100. 500. 100. 100. 500. 100. 100. 500. 100. 100. 500. in
  default_dog := !(generation seed 1 flock size 20 (float_of_int !width) (float_of_int !height) [|{pos = (500., 500.); radius = 500.; force = 10.}|] 1 !a !c !s 0);
  print_endline "genéré !";
  print_dog !(default_dog);
  display default_dog flock !acc_max size 1 [|{pos = (500., 500.); radius = 500.; force = 10.}|] (float_of_int !width) (float_of_int !height) time rad
;;

Graphics.loop_at_exit [Graphics.Button_down; Graphics.Key_pressed] (generation_fun);;*)


(*let generation_fun (t : Graphics.status) =
  let seed = new_seed 30 100. 800. 5. 20 100. 100. 500. 100. 100. 500. 100. 100. 500. 100. 100. 500. in
  default_dog := !(generation seed 30 flock size 2000 (float_of_int !width) (float_of_int !height) [||] 0 !a !c !s 3);
  print_endline "genéré !";
  print_dog !(default_dog);
  display default_dog flock !acc_max size 0 [||] (float_of_int !width) (float_of_int !height) time rad
;;

Graphics.loop_at_exit [Graphics.Button_down; Graphics.Key_pressed] (generation_fun);;*)

