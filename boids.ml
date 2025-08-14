open Dist;;
let s = 4.;;


type boid = {
  pos : vect;
  speed : vect;
  accel : vect;
  radius : float;
  force : float;
  max_speed : float;
};;

type obstacle = {
  pos : vect;
  radius : float;
  force : float;
};;

type chien = {
  pos : vect;
  speed : vect;
  accel : vect;
  r : float;
  radius : float;
  max_speed : float;
  k : int;
  c : float * vect;
  a : float * vect;
  s : float * vect;
  ra : float * vect
};;

let print_vect (v : (float * float)) =
  match v with | (a, b) -> print_string "("; print_float a; print_string ", "; print_float b; print_string ")";;

let print_spe (v : float * (float * float)) = match v with
  | (a, (b, c)) -> print_string "("; print_float a; print_string ", ("; print_float b; print_string ", "; print_float c; print_string "))";;

let print_dog (d : chien) =
  print_string "pos = ";print_vect d.pos; print_endline ";";
  print_string "speed = ";print_vect d.speed; print_endline ";";
  print_string "accel = ";print_vect d.accel; print_endline ";";
  print_string "r = ";print_float d.r; print_endline ";";
  print_string "radius = ";print_float d.radius; print_endline ";";
  print_string "max_speed = ";print_float d.max_speed; print_endline ";";
  print_string "k = ";print_int d.k; print_endline ";";
  print_string "c = ";print_spe d.c; print_endline ";";
  print_string "a = ";print_spe d.a; print_endline ";";
  print_string "s = ";print_spe d.s; print_endline ";";
  print_string "ra = ";print_spe d.ra; print_endline ";";;

let set_boid (pos : vect) (speed : vect) (accel : vect) (radius : float) (force : float) (max_speed : float) : boid =
  let new_boid = {
    pos = pos;
    speed = speed;
    accel = accel;
    radius = radius*.s;
    force = force;
    max_speed = max_speed;
  } in
  new_boid;;

let new_flock (x_max : float) (y_max : float) (speed_min : float) (speed_max : float) (accel_min : float) (accel_max : float) (size : int) =
  let flock = Array.init size (fun _ ->
      let t_speed = Random.float (2.*.Float.pi) in
      let t_accel = Random.float (2.*.Float.pi) in
      let speed = Random.float (speed_max -. speed_min) +. speed_min in
      let accel = Random.float (accel_max -. accel_min) +. accel_min in
      {
        pos = (*(x_max/.2., y_max/.2.);)*)(x_max/.4. +. Random.float (x_max/.2.), y_max/.4. +. Random.float (y_max/.2.));
        speed = (speed *. Float.cos t_speed, speed *. Float.sin t_speed);
        accel = (accel *. Float.cos t_accel, accel *. Float.sin t_accel);
        radius = 50.*.s;
        force = 1.;
        max_speed = speed_max;
      }) in
  flock;;

let copie_flock (flock : boid array) (size : int) =
  Array.init size (fun i -> flock.(i))
;;

let eval_flock (flock : boid array) (size : int) (width : float) (heigth : float) =
  let acc = ref 0. in
  for i=0 to size-2 do
    for j=i+1 to size-1 do
      acc := !acc +. (fst (dist_mod flock.(i).pos flock.(j).pos width heigth));
    done;
  done;
  !acc;;

let find_neighbor (flock : boid array) (size : int) (k : int) (i : int) (width : float) (height : float) = (*k représente le nombre de voisin pris en compte*)
  let tab = Array.make (k+1) ((0., 0.), (0, -.1.)) in (*indice du mouton, distance par rapport a i*)
  for j=0 to size-1 do
    (*let t1 = angle (flock.(i).speed) in*)
    if j<>i then (
      let (d, v) = dist_mod (flock.(i).pos) (flock.(j).pos) width height in
      (*let t2 = angle (fst v -. fst flock.(i).pos, snd v -. snd flock.(i).pos) in*)
      (*let diff = angle_diff t1 t2 in*)
      if d < flock.(i).radius (*&& diff <= 1.*.(Float.pi/.8.)*) then (
        tab.(k) <- (v, (j, d));
        let rec aux (tmp : int) =
          if tmp > 0 &&
             ((snd (snd tab.(tmp))) < (snd (snd tab.(tmp-1))) || snd (snd (tab.(tmp-1))) = -.1.)
          then (
            let memo = tab.(tmp-1) in
            tab.(tmp-1) <- tab.(tmp);
            tab.(tmp) <- memo;
            aux (tmp - 1););
        in aux k))
  done;
  let rec aux count =
    if count = k then k
    else (
      if (snd (snd tab.(count))) = -.1. then count
      else aux (count + 1))
  in let k_ = aux 0 in
  let new_tab = Array.init k_ (fun x -> tab.(x)) in
  (new_tab, k_);;

let align (boid : boid) (neighbor : (vect * (int * float)) array) (flock : boid array) (k : int) =
  let acc = float_of_int (k) in
  let rec aux tmp x y =
    if tmp <= -1 then (x/.acc, y/.acc)
    else (
      let v = (snd (snd (neighbor.(tmp))) |> sep_align) in
      aux (tmp-1)
        (x+.v*.(fst (flock.(fst (snd (neighbor.(tmp)))).speed)))
        (y+.v*.(snd (flock.(fst (snd (neighbor.(tmp)))).speed))))
  in aux (k-1) (0.) (0.);;
(*
  if k <> 0 then
    let (x_m, y_m) = aux (k-1) 0. 0. in
    normalize ((x_m -. (fst boid.speed)), (y_m -. (snd boid.speed)))
  else (0., 0.);;*)

let cohesion (boid : boid) (neighbor : (vect * (int * float)) array) (flock : boid array) (k : int) (width : float) (height : float) =
  if k <> 0 then (
  let relative a b modulo =
    let dist = b-.a in
    if dist > (modulo/.2.) then dist -. modulo
    else if dist < -. (modulo/.2.) then dist +. modulo
    else dist
  in
  let relative_pos = Array.map (fun (pos, (i, d)) -> let v = (sep_cohesion d) in
                                 ((v *. (relative (fst boid.pos) (fst pos) width)), (v*.(relative (snd boid.pos) (snd pos) height)))) neighbor in
  let (x_m, y_m) = Array.fold_left (fun (acc_x, acc_y) (x, y) -> (acc_x +. x, acc_y +. y)) (0., 0.) relative_pos in
  (*normalize*) (x_m, y_m))
  else (0., 0.)
;;

let separation (boid : boid) (neighbor : (vect * (int * float)) array) (flock : boid array) (k : int) (width : float) (height : float) =
  if k <> 0 then (
  let relative a b modulo =
    let dist = a-.b in
    if dist > (modulo/.2.) then (dist -. modulo)
    else if dist < -. (modulo/.2.) then (dist +. modulo)
    else dist
  in
  let relative_pos = Array.map (fun (pos, (i, d)) -> let v = sep_boid d in
      (v *. (relative (fst boid.pos) (fst pos) width), v *. (relative (snd boid.pos) (snd pos) height))) neighbor in
  let (x_m, y_m) = Array.fold_left (fun (acc_x, acc_y) (x, y) -> (acc_x +. x, acc_y +. y)) (0., 0.) relative_pos in
  (*normalize *)(x_m, y_m))
  else (0., 0.)
;;

let find_obstacle (dog : chien) (obstacles : obstacle array) (obs_size : int) (boid : boid) (width : float) (height : float) = (*k représente le nombre de voisin pris en compte*)
  let relative a b modulo d i =
    let dist = b-.a in
    if dist > (modulo/.2.) then (dist -. modulo) *. (i)
    else if dist < -. (modulo/.2.) then (dist +. modulo) *. (i)
    else dist *. (i)
  in
  let rec aux tmp (x, y) =
    if tmp = obs_size then (x, y)
    else
      let (d, _) = dist_mod obstacles.(tmp).pos boid.pos width height in
      if d < boid.radius +. obstacles.(tmp).radius then
        aux (tmp+1) (x +. obstacles.(tmp).force *. (relative (fst obstacles.(tmp).pos) (fst boid.pos) width d (sep_obstacle d obstacles.(tmp).radius)),
                     y +. obstacles.(tmp).force *. (relative (snd obstacles.(tmp).pos) (snd boid.pos) height d (sep_obstacle d obstacles.(tmp).radius))) (*faire les sigmoide par rapport a chaque coordonnées*)
      else aux (tmp+1) (x, y)
  in
  let (d', _) = dist_mod dog.pos boid.pos width height in
  if d' < boid.radius then
    let (a, b) =  ((relative (fst dog.pos) (fst boid.pos) width d' (sep_obstacle_d d' dog.r)), (relative (snd dog.pos) (snd boid.pos) height d' (sep_obstacle_d d' dog.r))) in
    aux 0 (a, b)
  else aux 0 (0., 0.)
;;

let find_obstacle_dog (dog : chien) (obstacles : obstacle array) (obs_size : int) (width : float) (height : float) =
  let relative a b modulo d i =
    let dist = b-.a in
    if dist > (modulo/.2.) then (dist -. modulo) *. (i)
    else if dist < -. (modulo/.2.) then (dist +. modulo) *. (i)
    else dist *. (i)
  in
  let rec aux tmp (x, y) =
    if tmp = obs_size then (x, y)
    else
      let (d, _) = dist_mod obstacles.(tmp).pos dog.pos width height in
      if d < dog.radius +. obstacles.(tmp).radius then
        aux (tmp+1) (x +. obstacles.(tmp).force *. (relative (fst obstacles.(tmp).pos) (fst dog.pos) width d (sep_obstacle d obstacles.(tmp).radius)),
                     y +. obstacles.(tmp).force *. (relative (snd obstacles.(tmp).pos) (snd dog.pos) height d (sep_obstacle d obstacles.(tmp).radius))) (*faire les sigmoide par rapport a chaque coordonnées*)
      else aux (tmp+1) (x, y)
  in aux 0 (0., 0.)
;;


let next_flock (dog : chien) (flock : boid array) (acc_max : float) (size : int) (k : int) (obstacles : obstacle array) (obs_size : int) (width :float) (height : float) (a : float) (c : float) (s : float) =
  for i=0 to size-1 do
    let (neighb, k_) = find_neighbor flock size k i width height in
    (*if i=0 then (
      Graphics.remember_mode false;
      Graphics.set_color Graphics.black;
      Array.iter (fun (_,(x, _)) -> Graphics.draw_circle (int_of_float (fst flock.(x).pos)) (int_of_float (snd flock.(x).pos)) 15) neighb;
      Graphics.draw_circle (int_of_float (fst flock.(0).pos)) (int_of_float (snd flock.(0).pos)) 15;
    );*)
    let (align_x, align_y) = align flock.(i) neighb flock k_ in
    let (cohesion_x, cohesion_y) = cohesion flock.(i) neighb flock k_ width height in
    let (separation_x, separation_y) = separation flock.(i) neighb flock k_ width height in
    let (obs_x, obs_y) = find_obstacle dog obstacles obs_size flock.(i) width height in
    let a = ref (flock.(i).force *. (a*.align_x +. c*.cohesion_x +. s*.separation_x +. obs_x)/.1.(*(a +. c +. s)*),
                 flock.(i).force *. (a*.align_y +. c*.cohesion_y +. s*.separation_y +. obs_y)/.1.(*(a +. c +. s)*)) in
    let n = norme !a in
    if n > acc_max then a := normalize !a; a:= (acc_max *. (fst !a), acc_max *. (snd !a));
    flock.(i) <- {
      pos = flock.(i).pos;
      speed = flock.(i).speed;
      accel = !a;
      radius = flock.(i).radius;
      force = flock.(i).force;
      max_speed = flock.(i).max_speed;}
  done;;

let eval_boid (b : boid) (width : float) (height : float) =
  let new_speed = ref (0.5 *. fst (b.speed) +. (fst (b.accel)), 0.5 *. snd (b.speed) +. (snd (b.accel))) in
  let n = norme !new_speed in
  if n >= b.max_speed then new_speed := (((fst !new_speed)/.n)*.b.max_speed, ((snd !new_speed)/.n)*.b.max_speed);
  let new_pos = (Float.rem (width +. fst (b.pos) +. fst (!new_speed)) width, Float.rem (height +. snd (b.pos) +. snd (!new_speed)) height) in
  {pos = new_pos; speed = !new_speed; accel = (0., 0.); radius = b.radius; force = b.force; max_speed = b.max_speed;};;

let boid (b : boid) c =
  Graphics.remember_mode false;
  Graphics.moveto (int_of_float (fst b.pos)) (int_of_float (snd b.pos));
  Graphics.set_color c;
  Graphics.lineto (int_of_float (fst b.pos +. s*.5.*.fst b.speed)) (int_of_float (snd b.pos +. s*.5.*.snd b.speed));
  Graphics.fill_circle (int_of_float (fst b.pos)) (int_of_float (snd b.pos)) ((int_of_float s)*1);
  (*for k=0 to 4 do
    Graphics.fill_circle
      (int_of_float (fst b.pos) + int_of_float (20.*.(Float.cos (((2.*.3.1415)*.(float_of_int k)))/.5.)))
      (int_of_float (snd b.pos) + int_of_float (20.*.(Float.sin (((2.*.3.1415)*.(float_of_int k)))/.5.))) ((int_of_float 1.)*5)
  done;*)
  (*Graphics.draw_circle (int_of_float (fst b.pos)) (int_of_float (snd b.pos)) (int_of_float b.radius)*)
;;

let chien (dog : chien) =
  Graphics.remember_mode false;
  Graphics.moveto (int_of_float (fst dog.pos)) (int_of_float (snd dog.pos));
  Graphics.set_color Graphics.black;
  Graphics.lineto (int_of_float (fst dog.pos +. s*.5.*.fst dog.speed)) (int_of_float (snd dog.pos +. s*.5.*.snd dog.speed));
  Graphics.fill_circle (int_of_float (fst dog.pos)) (int_of_float (snd dog.pos)) ((int_of_float s)*2);;

let obstacle (o : obstacle) (b: bool) =
  if b then Graphics.remember_mode true;
  Graphics.set_color Graphics.red;
  Graphics.draw_circle (int_of_float (fst o.pos)) (int_of_float (snd o.pos)) (int_of_float (o.radius));
  Graphics.remember_mode false;
;;

(*Préparation du chien*)

let vector_map (flock : boid array) (size : int) (f : float -> float) (size_x : int) (size_y : int) (k : int) =
  let map = Array.init (size_y/k) (fun x -> Array.init (size_x/k) (fun _ ->(0., 0.))) in
  let moy = ref 0. in
  for y = 0 to (size_y/k)-1 do
    for x = 0 to (size_x/k)-1 do
      for i=0 to size-1 do
        let (d, _) = dist_mod (float_of_int (k*x), float_of_int (k*y)) (flock.(i).pos) (float_of_int size_x) (float_of_int size_y) in
        let (a, b) = map.(y).(x) in
        let (v_a, v_b) = flock.(i).speed in
        let v = f d in
        map.(y).(x) <- (a +. v*.v_a, b +. v*.v_b);
      done;
      moy := !moy +. (norme (map.(y).(x)));
    done;
  done;
  moy := !moy/.(float_of_int ((size_y/k)*(size_x/k)));
  if !moy <> 0. then
    (
      for y=0 to (size_y/k)-1 do
        for x=0 to (size_x/k)-1 do
          let (a, b) = map.(y).(x) in
          map.(y).(x) <- (10.*.a/.(!moy), 10.*.b/.(!moy));
        done;
      done;
    );
  map;;

let show_map map (size_x : int) (size_y : int) (k : int) =
  for y=0 to (size_y/k)-1 do
    for x=0 to (size_x/k)-1 do
      let (a, b) = map.(y).(x) in
      Graphics.set_color Graphics.black;
      Graphics.fill_circle (k*x) (k*y) 2;
      Graphics.moveto (k*x) (k*y);
      Graphics.lineto (k*x + (int_of_float a)) (k*y + (int_of_float b));
    done;
  done;;

let dog_neighbor (flock : boid array) (size : int) (k : int) (dog : chien) (width : float) (height : float) = (*k représente le nombre de voisin pris en compte*)
  let tab = Array.make (k+1) ((0., 0.), (0, -.1.)) in (*indice du mouton, distance par rapport a i*)
  for j=0 to size-1 do
    let (d, v) = dist_mod (dog.pos) (flock.(j).pos) width height in
    if d < dog.radius then (
      tab.(k) <- (v, (j, d));
      let rec aux (tmp : int) =
        if tmp > 0 &&
           ((snd (snd tab.(tmp))) < (snd (snd tab.(tmp-1))) || snd (snd (tab.(tmp-1))) = -.1.)
        then (
          let memo = tab.(tmp-1) in
          tab.(tmp-1) <- tab.(tmp);
          tab.(tmp) <- memo;
          aux (tmp - 1););
      in aux k)
done;
  let rec aux count =
    if count = k then k
    else (
      if (snd (snd tab.(count))) = -.1. then count
      else (
        (*Graphics.remember_mode true;
        Graphics.set_color Graphics.black;
        Graphics.draw_circle (int_of_float (fst (flock.(fst (snd tab.(count))).pos))) (int_of_float (snd (flock.(fst (snd tab.(count))).pos))) 1;*)
        aux (count + 1))
    )
  in let k_ = aux 0 in
  let new_tab = Array.init k_ (fun x -> tab.(x)) in
  (new_tab, k_);;

let dog_cohesion (dog : chien) (neighbor : (vect * (int * float)) array) (flock : boid array) (k : int) (width : float) (height : float) =
  if k <> 0 then (
  let relative a b modulo =
    let dist = b-.a in
    if dist > (modulo/.2.) then dist -. modulo
    else if dist < -. (modulo/.2.) then dist +. modulo
    else dist
  in
  let relative_pos = Array.map (fun (pos, (i, d)) -> let v = (dog_fun (fst dog.c) (fst (snd dog.c)) (snd (snd dog.c)) d) in
                                 ((v *. (relative (fst dog.pos) (fst pos) width)), (v*.(relative (snd dog.pos) (snd pos) height)))) neighbor in
  let (x_m, y_m) = Array.fold_left (fun (acc_x, acc_y) (x, y) -> (acc_x +. x, acc_y +. y)) (0., 0.) relative_pos in
  (*normalize*) (x_m, y_m))
  else (0., 0.)
;;

let dog_align (dog : chien) (neighbor : (vect * (int * float)) array) (flock : boid array) (k : int) =
  let acc = float_of_int (k) in
  let rec aux tmp x y =
    if tmp <= -1 then (x, y)
    else (
      let v = (snd (snd (neighbor.(tmp))) |> (dog_fun (fst dog.a) (fst (snd dog.a)) (snd (snd dog.a)))) in
      aux (tmp-1)
        (x+.v*.(fst (flock.(fst (snd (neighbor.(tmp)))).speed)))
        (y+.v*.(snd (flock.(fst (snd (neighbor.(tmp)))).speed))))
  in aux (k-1) (0.) (0.);;

let dog_sep (dog : chien) (neighbor : (vect * (int * float)) array) (flock : boid array) (k : int) (width : float) (height : float) =
  if k <> 0 then (
  let relative a b modulo =
    let dist = a-.b in
    if dist > (modulo/.2.) then (dist -. modulo)
    else if dist < -. (modulo/.2.) then (dist +. modulo)
    else dist
  in
  let relative_pos = Array.map (fun (pos, (i, d)) -> let v = dog_fun (fst dog.s) (fst (snd dog.s)) (snd (snd dog.s)) d in
      (v *. (relative (fst dog.pos) (fst pos) width), v *. (relative (snd dog.pos) (snd pos) height))) neighbor in
  let (x_m, y_m) = Array.fold_left (fun (acc_x, acc_y) (x, y) -> (acc_x +. x, acc_y +. y)) (0., 0.) relative_pos in
  (*normalize *)(x_m, y_m))
  else (0., 0.)
;;

(*let dog_magn (dog : chien) (neighbor : (vect * (int * float)) array) (flock : boid array) =
  let accel i =
    let intensite = norme flock.(i).speed in (*Intensité du courant*)
    let (v_x, v_y) = flock.(i).speed in
    let (x, y) = flock.(i).pos in
    let (a, b) = dog.pos in
    let t = (v_x*.(a-.x)+.v_y*.(b-.y))/.(v_x*.v_x+.v_y*.v_y) in
    let h = (v_x*.t+.x-.a, v_y*.t+.y-.b) in
    let d = (norme h) in
    let b = intensite/.d in(*Champs magnétique*)
    (dog.m*.(snd (dog.speed) *. b), dog.m *. (-. fst (dog.speed) *. b))
  in
  let (x_m, y_m) = Array.fold_left (fun (acc_x, acc_y) (_, (k,d)) -> let (a_x, a_y) = accel k in (acc_x +. a_x, acc_y +. a_y)) (0., 0.) neighbor in
  (x_m, y_m);;*)

let dog_rad (dog : chien) (neighbor : (vect * (int * float)) array) (flock : boid array) =
  let accel i =
    let (x, y) = flock.(i).pos in
    let (a, b) = dog.pos in
    let (a_x, a_y) = (y-.b, a-.x) in
    (a_x, a_y) in
  let (a, (b, c)) = dog.ra in
  let (x_m, y_m) = Array.fold_left (fun (acc_x, acc_y) (_, (k,d)) -> let (a_x, a_y) = accel k in
                                     let res = dog_fun a b c d in
                                     (acc_x +. res*.a_x, acc_y +. res*.a_y)) (0., 0.) neighbor in
  (x_m, y_m);;;;

let eval_dog (dog : chien) (flock : boid array) (acc_max : float) (size : int) (k : int) (obstacles : obstacle array) (obs_size : int) (width :float) (height : float) =
  let (neighb, k_) = dog_neighbor flock size k dog width height in
  let (align_x, align_y) = dog_align dog neighb flock k_ in
  let (cohesion_x, cohesion_y) = dog_cohesion dog neighb flock k_ width height in
  let (separation_x, separation_y) = dog_sep dog neighb flock k_ width height in
  let (magn_x, magn_y) = dog_rad dog neighb flock in
  let (obs_x, obs_y) = find_obstacle_dog dog obstacles obs_size width height in
  let a = ref ((align_x +. cohesion_x +. separation_x +.10.*. magn_x +. obs_x),
               align_y +. cohesion_y +. separation_y +. 10.*.magn_y +.obs_y) in
  let n = norme !a in
  if n > acc_max then a := normalize !a; a:= (acc_max *. (fst !a), acc_max *. (snd !a));
  !a;;

let eval dog (flock : boid array) (acc_max : float) (size : int) (obstacles : obstacle array) (obs_size : int) (width : float) (height : float) =
  let (x, y) = eval_dog !dog flock acc_max size !dog.k obstacles obs_size width height in
  let new_speed = ref (1. *. fst (!dog.speed) +. x, 1. *. snd (!dog.speed) +. y) in
  let n = norme !new_speed in
  if n >= !dog.max_speed then new_speed := (((fst !new_speed)/.n)*.(!dog.max_speed), ((snd !new_speed)/.n)*.(!dog.max_speed));
  let new_pos = (Float.rem (width +. fst (!dog.pos) +. fst (!new_speed)) width, Float.rem (height +. snd (!dog.pos) +. snd (!new_speed)) height) in
  dog := {pos = new_pos; speed = !new_speed; accel = (x,y); r = !dog.r; radius = !dog.radius; max_speed = !dog.max_speed; k = !dog.k; c = !dog.c; a = !dog.a; s = !dog.s; ra = !dog.ra};
  for i=0 to size-1 do
    flock.(i) <- eval_boid flock.(i) width height;
  done;;

let eval_dogo dog flock_ size deep width heigth obstacles obs_size a c s =
  let res = ref 0. in
  let flock = copie_flock flock_ size in
  for i = 0 to deep do
    next_flock !dog flock 0.5 size 7 obstacles obs_size width heigth a c s;
    eval dog flock 0.5 size obstacles obs_size width heigth;
    if i mod 200 = 0 then (
      res := !res +. (eval_flock flock size width heigth))
  done;
  !res;;

let rec geo p k =
  if k = 1 then 0
  else (
    if (Random.float 1.) > p then (geo p (k-1))+1
    else 0);;

let mix_aux x y p = match x, y with
  | (a_x, (b_x, c_x)), (a_y, (b_y, c_y)) ->
    let i = ref (Random.float 1.) in
    let a = ((1. -. !i)*.a_x +. !i*.a_y)*.(1. -. (p/.2.) +. Random.float p) in
    i := Random.float 1.;
    let b = ((1. -. !i)*.b_x +. !i*.b_y)*.(1. -. (p/.2.) +. Random.float p) in
    i := Random.float 1.;
    let c = ((1. -. !i)*.c_x +. !i*.c_y)*.(1. -. (p/.2.) +. Random.float p) in
    (a, (b, c));;

let mix (dog1 : chien) (dog2 : chien) (p : float) : chien =
  let i = ref (Random.float 1.) in
  let r = ((1. -. !i)*.dog1.r +. !i*.dog2.r)*.(1. -. (p/.2.) +. Random.float p) in
  i := Random.float 1.;
  let radius = ((1. -. !i)*.dog1.radius +. !i*.dog2.radius)*.(1. -. (p/.2.) +. Random.float p) in
  i := Random.float 1.;
  let max_speed = ((1. -. !i)*.dog1.max_speed +. !i*.dog2.max_speed)*.(1. -. (p/.2.) +. Random.float p) in
  let k = ((dog1.k + dog2.k)/2)+(Random.int 3) - 1 in
  let c = mix_aux dog1.c dog2.c p in
  let a = mix_aux dog1.a dog2.a p in
  let s = mix_aux dog1.s dog2.s p in
  let ra = mix_aux dog1.ra dog2.ra p in
  {pos = (250., 250.);
   speed = (0., 0.);
   accel = (0., 0.);
   r = r;
   radius = radius;
   max_speed = max_speed;
   k = k;
   a = a;
   c = c;
   s = s;
   ra = ra;};;


let next_gen gen (k : int) flock size deep width heigth obstacles obs_size a c s =
  let gen_res = Array.init k (fun i -> print_string "Dog n°";print_int i; print_endline "";(gen.(i), eval_dogo gen.(i) flock size deep width heigth obstacles obs_size a c s)) in
  Array.sort (fun (_, x) (_, y) -> compare x y) gen_res;
  print_dog !(fst gen_res.(0));
  Array.init k (fun _ -> ref (mix !(fst (gen_res.(geo (1./.2.) k))) !(fst (gen_res.(geo (1./.2.) k))) (1./.2.)));;

let rec generation seed k flock size deep width heigth obstacles obs_size a c s i =
  print_string "Gen :"; print_int i;print_newline ();
  if i = 0 then (
    print_endline "Sorting ...";
    let gen_res = Array.init k (fun x -> (seed.(x), eval_dogo seed.(x) flock size deep width heigth obstacles obs_size a c s)) in
    Array.sort (fun (_, x) (_, y) -> compare x y) gen_res;
    fst (gen_res.(0)))
  else generation (next_gen seed k flock size deep width heigth obstacles obs_size a c s) k flock size deep width heigth obstacles obs_size a c s (i-1);;

let rand_dog r radius max_speed k c_a c_b c_c a_a a_b a_c s_a s_b s_c ra_a ra_b ra_c =
  {
    pos = (250., 250.);
    speed = (0., 0.);
    accel = (0., 0.);
    r = Random.float r;
    radius = Random.float radius;
    max_speed = Random.float max_speed;
    k = Random.int k;
    c = (Random.float c_a, (Random.float c_b, Random.float c_c));
    a = (Random.float a_a, (Random.float a_b, Random.float a_c));
    s = (100000., (100., 10.));
    ra = (Random.float ra_a, (Random.float ra_b, Random.float ra_c));
  };;

let new_seed i r radius max_speed k c_a c_b c_c a_a a_b a_c s_a s_b s_c ra_a ra_b ra_c =
  Array.init i (fun _ -> ref (rand_dog r radius max_speed k c_a c_b c_c a_a a_b a_c s_a s_b s_c ra_a ra_b ra_c));;
