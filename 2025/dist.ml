type vect = float * float;;

let s = 4.;;

let norme ((x, y) : vect) : float = Float.sqrt (x*.x +. y*.y);;

let normalize ((x, y) : vect) : vect =
  let n = norme (x, y) in
  if n <> 0. then (x/.n, y/.n) else (0., 0.);;

let dist ((x1, y1) : vect) ((x2, y2) : vect) : float =
  norme (x1-.x2, y1-.y2);;

let min_spe (d1, v1) (d2, v2) = if d1 <= d2 then (d1, v1) else (d2, v2);;

let dist_mod ((x1, y1) : vect) ((x2, y2) : vect) (width : float) (height : float): float * vect =
  let d1 = (dist (x1, y1) (x2, y2), (x2, y2)) in
  let d2 = (dist (x1, y1) (x2 +. width, y2), (x2 +. width, y2)) in
  let d3 = (dist (x1, y1) (x2 -. width, y2), (x2 -. width, y2)) in
  let d4 = (dist (x1, y1) (x2, y2 +. height), (x2, y2 +. height)) in
  let d5 = (dist (x1, y1) (x2, y2 -. height), (x2, y2 -. height)) in
  let d6 = (dist (x1, y1) (x2 +. width, y2 +. height), (x2 +. width, y2 +. height)) in
  let d7 = (dist (x1, y1) (x2 +. width, y2 -. height), (x2 +. width, y2 -. height)) in
  let d8 = (dist (x1, y1) (x2 -. width, y2 +. height), (x2 -. width, y2 +. height)) in
  let d9 = (dist (x1, y1) (x2 -. width, y2 -. height), (x2 -. width, y2 -. height)) in
  min_spe (min_spe (min_spe (min_spe d1 d2) (min_spe d3 d4)) (min_spe (min_spe d5 d6) (min_spe d7 d8))) d9;;

let angle ((x_rel, y_rel) : vect) =
  if x_rel = 0. then (if y_rel >= 0. then Float.pi /. 2. else (3.*.Float.pi)/.2.)
  else if x_rel > 0. then
    begin
      if y_rel >= 0. then
        Float.atan(y_rel/.x_rel)
      else
        2.*.Float.pi +. Float.atan(y_rel/.x_rel)
    end
  else
    Float.pi +. Float.atan(y_rel/.x_rel);;
;;

let angle_diff t1 t2 =
  min (Float.abs (t2 -. t1)) (Float.abs (t1 +. t2 -. 2.*.Float.pi))
;;

let test n = List.iter (fun x -> print_float (((angle x)*.n)/.(2.*.Float.pi)); print_string "\n")
    (*print_float x; print_string " "; print_float y; print_string "\n";)*)
    (List.init (int_of_float n) (fun x_ -> let x = float_of_int x_ in (cos((x/.n)*.2.*.Float.pi), sin((x/.n)*.2.*.Float.pi))));;

let sigmoide x = 1./.(1.+.(exp (x)));;

let sep_boid x = 1. *. sigmoide (10.*.(x-.4.*.s));;

let sep_align x = sigmoide (1.*.(x-.s*.25.)) (*-. sigmoide (0.6*.(x-.s*.4.))*);;

let sep_cohesion x = sigmoide (1.*.(x-.s*.50.)) (*-. sigmoide (0.2*.(x-.s*.25.))*);;

let sep_obstacle_d x r = 10.*.(sigmoide ((x-.r)));;

let sep_obstacle x r = 100000000.*.(sigmoide (0.98*.(x-.r)) -. sigmoide (0.99*.(x-.r)));;

let mapping x = 20.*.(sigmoide (0.02*.x));;

let dog_fun a b c d = a*.(sigmoide (-.b*.(d-.c)))*.(1. -. (d/.c));;
