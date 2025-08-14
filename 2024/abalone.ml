Graphics.open_graph "";;

type statut = B | W | N;;
type case = S | O | P of statut;;
let size = 10;;

let enemy = function
  | B -> W
  | W -> B
  | _ -> N;;

let get_team (c : case) = match c with
  | S | O -> N
  | P (n) -> n;;

let copy_tab (b : case array array) =
  let n_tab =  Array.init (size + 1) (fun x -> Array.copy b.(x)) in
  n_tab;;



let point_ = [|Float.neg_infinity; Float.neg_infinity; Float.neg_infinity;
               Float.neg_infinity; Float.neg_infinity; Float.neg_infinity;
               Float.neg_infinity; 10.; 20.; 30.; 40.; 50.; 60.; 70.; 80.;
               90.; 100.; 110.|];;

let point_board : int array array = [|
  [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
  [| 0; 0; 0; 0; 0; 1; 1; 1; 1; 1; 0 |];
  [| 0; 0; 0; 0; 1; 2; 2; 2; 2; 1; 0 |];
  [| 0; 0; 0; 1; 2; 3; 3; 3; 2; 1; 0 |];
  [| 0; 0; 1; 2; 3; 4; 4; 3; 2; 1; 0 |];
  [| 0; 1; 2; 3; 4; 5; 4; 3; 2; 1; 0 |];
  [| 0; 1; 2; 3; 4; 4; 3; 2; 1; 0; 0 |];
  [| 0; 1; 2; 3; 3; 3; 2; 1; 0; 0; 0 |];
  [| 0; 1; 2; 2; 2; 2; 1; 0; 0; 0; 0 |];
  [| 0; 1; 1; 1; 1; 1; 0; 0; 0; 0; 0 |];
  [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
|];;

let default_board : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(B); P (B); P (B); P (B); P (B); S |];
  [| O; O; O; S; P (B); P (B); P (B); P (B); P (B); P (B); S |];
  [| O; O; S; P (N); P (N); P (B); P (B); P (B); P (N); P (N); S |];
  [| O; S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S; O |];
  [| S; P (N); P (N); P (W); P (W); P (W); P (N); P (N); S; O; O |];
  [| S; P (W); P (W); P (W); P (W); P (W); P (W); S; O; O; O |];
  [| S; P (W); P (W); P (W); P (W); P (W); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let marguerite_belge : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(W); P (W); P (N); P (B); P (B); S |];
  [| O; O; O; S; P (W); P (W); P (W); P (B); P (B); P (B); S |];
  [| O; O; S; P (N); P (W); P (W); P (N); P (B); P (B); P (N); S |];
  [| O; S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S; O |];
  [| S; P (N); P (B); P (B); P (N); P (W); P (W); P (N); S; O; O |];
  [| S; P (B); P (B); P (B); P (W); P (W); P (W); S; O; O; O |];
  [| S; P (B); P (B); P (N); P (W); P (W); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let marguerite_allemande : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(N); P (N); P (N); P (N); P (N); S |];
  [| O; O; O; S; P (W); P (W); P (N); P (N); P (B); P (B); S |];
  [| O; O; S; P (W); P (W); P (W); P (N); P (B); P (B); P (B); S |];
  [| O; S; P (N); P (W); P (W); P (N); P (N); P (B); P (B); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (B); P (B); P (N); P (N); P (W); P (W); P (N); S; O |];
  [| S; P (B); P (B); P (B); P (N); P (W); P (W); P (W); S; O; O |];
  [| S; P (B); P (B); P (N); P (N); P (W); P (W); S; O; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let marguerite_hollandaise : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(W); P (W); P (N); P (B); P (B); S |];
  [| O; O; O; S; P (W); P (B); P (W); P (B); P (W); P (B); S |];
  [| O; O; S; P (N); P (W); P (W); P (N); P (B); P (B); P (N); S |];
  [| O; S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S; O |];
  [| S; P (N); P (B); P (B); P (N); P (W); P (W); P (N); S; O; O |];
  [| S; P (B); P (W); P (B); P (W); P (B); P (W); S; O; O; O |];
  [| S; P (B); P (B); P (N); P (W); P (W); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let marguerite_suisse : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(N); P (N); P (N); P (N); P (N); S |];
  [| O; O; O; S; P (W); P (W); P (N); P (N); P (B); P (B); S |];
  [| O; O; S; P (W); P (B); P (W); P (N); P (B); P (W); P (B); S |];
  [| O; S; P (N); P (W); P (W); P (N); P (N); P (B); P (B); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (B); P (B); P (N); P (N); P (W); P (W); P (N); S; O |];
  [| S; P (B); P (W); P (B); P (N); P (W); P (B); P (W); S; O; O |];
  [| S; P (B); P (B); P (N); P (N); P (W); P (W); S; O; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let alien : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(B); P (N); P (B); P (N); P (B); S |];
  [| O; O; O; S; P (N); P (B); P (W); P (W); P (B); P (N); S |];
  [| O; O; S; P (N); P (B); P (W); P (B); P (W); P (B); P (N); S |];
  [| O; S; P (N); P (N); P (N); P (B); P (B); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (W); P (W); P (N); P (N); P (N); S; O |];
  [| S; P (N); P (W); P (B); P (W); P (B); P (W); P (N); S; O; O |];
  [| S; P (N); P (W); P (B); P (B); P (W); P (N); S; O; O; O |];
  [| S; P (W); P (N); P (W); P (N); P (W); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let domination : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(N); P (N); P (N); P (N); P (N); S |];
  [| O; O; O; S; P (W); P (N); P (N); P (N); P (N); P (B); S |];
  [| O; O; S; P (W); P (W); P (N); P (N); P (N); P (B); P (B); S |];
  [| O; S; P (W); P (W); P (W); P (W); P (N); P (B); P (B); P (B); S |];
  [| S; P (N); P (N); P (N); P (B); P (N); P (B); P (N); P (N); P (N); S |];
  [| S; P (B); P (B); P (B); P (N); P (W); P (W); P (W); P (W); S; O |];
  [| S; P (B); P (B); P (N); P (N); P (N); P (W); P (W); S; O; O |];
  [| S; P (B); P (N); P (N); P (N); P (N); P (W); S; O; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let infiltration : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(N); P (B); P (W); P (B); P (N); S |];
  [| O; O; O; S; P (N); P (B); P (B); P (B); P (B); P (N); S |];
  [| O; O; S; P (N); P (B); P (W); P (B); P (W); P (B); P (N); S |];
  [| O; S; P (N); P (B); P (N); P (N); P (N); P (N); P (B); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (W); P (N); P (N); P (N); P (N); P (W); P (N); S; O |];
  [| S; P (N); P (W); P (B); P (W); P (B); P (W); P (N); S; O; O |];
  [| S; P (N); P (W); P (W); P (W); P (W); P (N); S; O; O; O |];
  [| S; P (N); P (W); P (B); P (W); P (N); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let the_wall : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(N); P (N); P (W); P (N); P (N); S |];
  [| O; O; O; S; P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| O; O; S; P (N); P (W); P (W); P (W); P (W); P (W); P (N); S |];
  [| O; S; P (W); P (W); P (W); P (W); P (W); P (W); P (W); P (W); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (B); P (B); P (B); P (B); P (B); P (B); P (B); P (B); S; O |];
  [| S; P (N); P (B); P (B); P (B); P (B); P (B); P (N); S; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); S; O; O; O |];
  [| S; P (N); P (N); P (B); P (N); P (N); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let fujiyama : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(W); P (W); P (W); P (W); P (W); S |];
  [| O; O; O; S; P (N); P (W); P (B); P (B); P (W); P (N); S |];
  [| O; O; S; P (N); P (N); P (W); P (B); P (W); P (N); P (N); S |];
  [| O; S; P (N); P (N); P (N); P (W); P (W); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (B); P (B); P (N); P (N); P (N); S; O |];
  [| S; P (N); P (N); P (B); P (W); P (B); P (N); P (N); S; O; O |];
  [| S; P (N); P (B); P (W); P (W); P (B); P (N); S; O; O; O |];
  [| S; P (B); P (B); P (B); P (B); P (B); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let snakes : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(B); P (B); P (B); P (B); P (B); S |];
  [| O; O; O; S; P (B); P (N); P (N); P (N); P (N); P (N); S |];
  [| O; O; S; P (B); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| O; S; P (B); P (N); P (N); P (B); P (B); P (W); P (W); P (N); S |];
  [| S; P (N); P (B); P (N); P (B); P (N); P (W); P (N); P (W); P (N); S |];
  [| S; P (N); P (B); P (B); P (W); P (W); P (N); P (N); P (W); S; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (W); S; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (W); S; O; O; O |];
  [| S; P (W); P (W); P (W); P (W); P (W); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let snakes_variante : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(B); P (B); P (B); P (B); P (B); S |];
  [| O; O; O; S; P (B); P (N); P (N); P (N); P (N); P (N); S |];
  [| O; O; S; P (B); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| O; S; P (B); P (N); P (W); P (W); P (W); P (W); P (W); P (N); S |];
  [| S; P (N); P (B); P (N); P (N); P (N); P (N); P (N); P (W); P (N); S |];
  [| S; P (N); P (B); P (B); P (B); P (B); P (B); P (N); P (W); S; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (W); S; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (W); S; O; O; O |];
  [| S; P (W); P (W); P (W); P (W); P (W); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let face_a_face : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(N); P (N); P (N); P (N); P (N); S |];
  [| O; O; O; S; P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| O; O; S; P (W); P (W); P (N); P (N); P (N); P (B); P (B); S |];
  [| O; S; P (W); P (W); P (W); P (N); P (N); P (B); P (B); P (B); S |];
  [| S; P (W); P (W); P (W); P (W); P (N); P (B); P (B); P (B); P (B); S |];
  [| S; P (W); P (W); P (W); P (N); P (N); P (B); P (B); P (B); S; O |];
  [| S; P (W); P (W); P (N); P (N); P (N); P (B); P (B); S; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); S; O; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let pyramide : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P (W); P (N); P (N); P (N); P (N); S |];
  [| O; O; O; S; P (W); P (W); P (N); P (N); P (N); P (N); S |];
  [| O; O; S; P (W); P (W); P (W); P (N); P (N); P (N); P (N); S |];
  [| O; S; P (W); P (W); P (W); P (W); P (N); P (N); P (N); P (N); S |];
  [| S; P (W); P (W); P (W); P (W); P (N); P (B); P (B); P (B); P (B); S |];
  [| S; P (N); P (N); P (N); P (N); P (B); P (B); P (B); P (B); S; O |];
  [| S; P (N); P (N); P (N); P (N); P (B); P (B); P (B); S; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (B); P (B); S; O; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (B); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let damier : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P (N); P (N); P (N); P (N); P (N); S |];
  [| O; O; O; S; P (B); P (W); P (B); P (W); P (B); P (W); S |];
  [| O; O; S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| O; S; P (W); P (B); P (W); P (B); P (W); P (B); P (W); P (B); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (B); P (W); P (B); P (W); P (B); P (W); P (B); P (W); S; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); S; O; O |];
  [| S; P (W); P (B); P (W); P (B); P (W); P (B); S; O; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let sibe : case array array = [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(W); P (W); P (W); P (B); P (B); S |];
  [| O; O; O; S; P (W); P (N); P (N); P (N); P (N); P (B); S |];
  [| O; O; S; P (W); P (N); P (N); P (N); P (N); P (N); P (B); S |];
  [| O; S; P (W); P (N); P (N); P (B); P (W); P (N); P (N); P (B); S |];
  [| S; P (W); P (N); P (N); P (B); P (N); P (W); P (N); P (N); P (B); S |];
  [| S; P (W); P (N); P (N); P (B); P (W); P (N); P (N); P (B); S; O |];
  [| S; P (W); P (N); P (N); P (N); P (N); P (N); P (B); S; O; O |];
  [| S; P (W); P (N); P (N); P (N); P (N); P (B); S; O; O; O |];
  [| S; P (W); P (W); P (B); P (B); P (B); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

(*Variante non symétrique*)

let the_arrow : case array array= [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(B); P (B); P (W); P (W); P (N); S |];
  [| O; O; O; S; P (B); P (B); P (N); P (N); P (N); P (N); S |];
  [| O; O; S; P (W); P (N); P (B); P (W); P (W); P (N); P (N); S |];
  [| O; S; P (W); P (N); P (W); P (B); P (B); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (W); P (B); P (W); P (W); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (W); P (B); P (N); P (N); P (N); S; O |];
  [| S; P (N); P (N); P (N); P (N); P (B); P (W); P (N); S; O; O |];
  [| S; P (N); P (N); P (N); P (W); P (B); P (B); S; O; O; O |];
  [| S; P (N); P (N); P (N); P (B); P (B); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let marguerite : case array array= [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(W); P (W); P (N); P (N); P (N); S |];
  [| O; O; O; S; P (W); P (W); P (W); P (N); P (W); P (W); S |];
  [| O; O; S; P (N); P (W); P (W); P (N); P (W); P (W); P (W); S |];
  [| O; S; P (N); P (N); P (N); P (B); P (N); P (W); P (W); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (B); P (B); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (B); P (N); P (N); P (N); S; O |];
  [| S; P (B); P (N); P (N); P (B); P (N); P (N); P (N); S; O; O |];
  [| S; P (B); P (N); P (B); P (N); P (N); P (B); S; O; O; O |];
  [| S; P (B); P (B); P (B); P (B); P (B); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let none : case array array= [|
  [| O; O; O; O; O; S; S; S; S; S; S |];
  [| O; O; O; O; S; P(N); P (W); P (N); P (N); P (N); S |];
  [| O; O; O; S; P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| O; O; S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| O; S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); P (N); S; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); P (N); S; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); P (N); S; O; O; O |];
  [| S; P (N); P (N); P (N); P (N); P (N); S; O; O; O; O |];
  [| S; S; S; S; S; S; O; O; O; O; O |];
|];;

let pos_tab = [|default_board; marguerite_belge; marguerite_allemande;
                marguerite_hollandaise; marguerite_suisse; alien;
                domination; infiltration; the_wall;
                fujiyama; snakes; snakes_variante; face_a_face; pyramide;
                damier; sibe; the_arrow; marguerite|];;

let case_size () : int = min ((Graphics.size_x ())/size) ((Graphics.size_y ())/size);;
let x_start (cs : int) = ((Graphics.size_x ()) - 15*cs)/2;;
let y_start (cs : int) = ((Graphics.size_y ()) - 10*cs)/2;;

let draw_board (board : case array array) (cs : int) (x_s : int) (y_s : int) : unit =
  for j=0 to size  do
    for i=0 to size do
      match board.(j).(i) with
      | O ->
        Graphics.set_color Graphics.green;
        Graphics.fill_circle (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs) (cs/2);
        Graphics.set_color Graphics.black;
        Graphics.draw_circle (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs) (cs/2);
        Graphics.set_color Graphics.white;
        Graphics.moveto (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs);
        Graphics.draw_string (string_of_int point_board.(j).(i))
      | S ->
        Graphics.set_color Graphics.yellow;
        Graphics.fill_circle (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs) (cs/2);
        Graphics.set_color Graphics.black;
        Graphics.draw_circle (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs) (cs/2);
        Graphics.set_color Graphics.white;
        Graphics.moveto (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs);
        Graphics.draw_string (string_of_int point_board.(j).(i))
      | P(B) ->
        Graphics.set_color Graphics.blue;
        Graphics.fill_circle (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs) (cs/2);
        Graphics.set_color Graphics.black;
        Graphics.draw_circle (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs) (cs/2);
        Graphics.set_color Graphics.white;
        Graphics.moveto (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs);
        Graphics.draw_string (string_of_int point_board.(j).(i))
      | P(W) ->
        Graphics.set_color Graphics.red;
        Graphics.fill_circle (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs) (cs/2);
        Graphics.set_color Graphics.black;
        Graphics.draw_circle (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs) (cs/2);
        Graphics.set_color Graphics.white;
        Graphics.moveto (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs);
        Graphics.draw_string (string_of_int point_board.(j).(i))
      | P(N) ->
        Graphics.set_color (Graphics.rgb (0) (0) (0));
        Graphics.fill_circle (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs) (cs/2);
        Graphics.set_color Graphics.black;
        Graphics.draw_circle (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs) (cs/2);
        Graphics.set_color Graphics.white;
        Graphics.moveto (x_s + ((4*i+2*j) * cs) / 4) (y_s + ((size-j))*cs);
        Graphics.draw_string (string_of_int point_board.(j).(i))
    done
  done;;

let dist ((x1, y1) : int * int) ((x2, y2) : int * int) =
  if (x1-x2)*(y1-y2) > 0 then
    float_of_int ((abs (x1-x2)) + (abs (y1-y2)) - min (abs (x1-x2)) (abs (y1-y2)))
  else
    float_of_int (abs (x1-x2) + abs (y1-y2));;

let case_score g x_max y_max x y t =
  float_of_int point_board.(x).(y);;

let score (grid : case array array) (xmax : int) (ymax : int) : float =
  let s_b = ref 0. in
  let s_w = ref 0. in
  let n_b = ref 0 in
  let n_w = ref 0 in
  for x=0 to xmax do
    for y=0 to ymax do
      match grid.(x).(y) with
      | S | O -> ()
      | P (n) ->
        begin
          match n with
          | N -> ()
          | B -> begin
              s_b := !s_b +. (case_score grid xmax ymax x y B);
              n_b := !n_b + 1
            end
          | W -> begin
              s_w := !s_w +. (case_score grid xmax ymax x y W);
              n_w := !n_w + 1
            end
        end
    done;
  done;
  !s_b -. !s_w +. 3. *. (point_.(!n_b-1) -. point_.(!n_w - 1));;

let next_move (b : case array array) ((i, j) : int * int) ((x, y) : int * int) =
  let pow = ref 1 in
  let rpow = ref 0 in
  while !pow < 4 && get_team (b.(i + x * (!pow)).(j + y * (!pow))) = (get_team (b.(i).(j))) do
    pow := !pow + 1;
  done;
  if !pow = 4 then (default_board, -1, (0, 0))
  else
    begin
      while !rpow < !pow && (get_team b.(i + x * (!pow + !rpow)).(j + y * (!pow + !rpow))) = enemy (get_team (b.(i).(j))) do
        rpow := !rpow + 1
      done;
      if !rpow = !pow  || (get_team b.(i + x * (!pow + !rpow)).(j + y * (!pow + !rpow))) = (get_team b.(i).(j)) then (default_board, -1, (0, 0))
      else
        let cp = copy_tab b in
        begin
          match cp.(i + x*(!pow + !rpow)).(j + y*(!pow + !rpow)) with
          | O | S -> ()
          | P _ -> cp.(i + x*(!pow + !rpow)).(j + y*(!pow + !rpow)) <- P(get_team b.(i + x * (!pow + !rpow - 1)).(j + y * (!pow + !rpow - 1)));
        end;
        begin
          match cp.(i + x * !pow).(j + y * !pow) with
          | O | S -> ()
          | P _ -> cp.(i + x * !pow).(j + y * !pow) <- P(get_team b.(i + x * (!pow - 1)).(j + y * (!pow - 1)));
        end;
        cp.(i).(j) <- P (N);
        (cp, !pow, (x, y))
    end;;

let next_all_move (b : case array array) (p : statut) =
  let rec path (i : int) (j : int)
      (l_pow1 : ((case array array) * int * (int * int) * (int * int)) list)
      (l_pow2 : ((case array array) * int * (int * int) * (int * int)) list)
      (l_pow3 : ((case array array) * int * (int * int) * (int * int)) list)
      (l_pow4 : ((case array array) * int * (int * int) * (int * int)) list)
      (l_pow5 : ((case array array) * int * (int * int) * (int * int)) list)
      (l_pow6 : ((case array array) * int * (int * int) * (int * int)) list)
      (l_pow : ((case array array) * int * (int * int) * (int * int)) list) =
    if j = size then path (i + 1) 0 l_pow1 l_pow2 l_pow3 l_pow4 l_pow5 l_pow6 l_pow
    else if i = size then [|l_pow1; l_pow2; l_pow3; l_pow4; l_pow5; l_pow6; l_pow|]
    else match b.(i).(j) with
      | P n when n = p ->
        let rec path_vect (v_l : (int * int) list)
            (pow1_l : ((case array array) * int * (int * int) * (int * int)) list)
            (pow2_l : ((case array array) * int * (int * int) * (int * int)) list)
            (pow3_l : ((case array array) * int * (int * int) * (int * int)) list)
            (pow4_l : ((case array array) * int * (int * int) * (int * int)) list)
            (pow5_l : ((case array array) * int * (int * int) * (int * int)) list)
            (pow6_l : ((case array array) * int * (int * int) * (int * int)) list)
            (pow_l : ((case array array) * int * (int * int) * (int * int)) list) =
          match v_l with
          | [] -> path i (j + 1) pow1_l pow2_l pow3_l pow4_l pow5_l pow6_l pow_l
          | t::q -> let (cp, pow, cord) = next_move b (i, j) t in
            if pow = 1 then
              begin
                if t = (-1, 0) then
                  path_vect q ((cp, pow, cord, (i, j))::pow1_l) pow2_l pow3_l pow4_l pow5_l pow6_l pow_l
                else if t = (-1, 1) then
                  path_vect q pow1_l ((cp, pow, cord, (i, j))::pow2_l) pow3_l pow4_l pow5_l pow6_l pow_l
                else if t = (0, 1) then
                  path_vect q pow1_l pow2_l ((cp, pow, cord, (i, j))::pow3_l) pow4_l pow5_l pow6_l pow_l
                else if t = (1, 0) then
                  path_vect q pow1_l pow2_l pow3_l ((cp, pow, cord, (i, j))::pow4_l) pow5_l pow6_l pow_l
                else if t = (1, -1) then
                  path_vect q pow1_l pow2_l pow3_l pow4_l ((cp, pow, cord, (i, j))::pow5_l) pow6_l pow_l
                else if t = (0, -1) then
                  path_vect q pow1_l pow2_l pow3_l pow4_l pow5_l ((cp, pow, cord, (i, j))::pow6_l) pow_l
                else
                  raise Division_by_zero
              end
            else if pow = -1 then path_vect q pow1_l pow2_l pow3_l pow4_l pow5_l pow6_l pow_l
            else path_vect q pow1_l pow2_l pow3_l pow4_l pow5_l pow6_l ((cp, pow, cord, (i, j))::pow_l)
        in path_vect [(-1, 0);(-1, 1);(0, 1);(1, 0);(1, -1);(0, -1)] l_pow1 l_pow2 l_pow3 l_pow4 l_pow5 l_pow6 l_pow
      | _ -> path i (j + 1) l_pow1 l_pow2 l_pow3 l_pow4 l_pow5 l_pow6 l_pow
  in path 0 0 [] [] [] [] [] [] [];;

let cle (t : case array array) =
  let tmp = ref 0 in
  for j=0 to 10 do
    for i=0 to 10 do
      match t.(j).(i) with
      | O | S -> tmp := !tmp * 10
      | P n -> if n = W then tmp := !tmp * 10 + 1
        else if n = B then tmp := !tmp * 10 + 2
        else tmp := !tmp * 10
    done;
  done;
  !tmp;;

let adj ((x, y) : (int * int)) ((a, b) : (int * int)) : (int * int)  =
  if (x-1 = a) && (y = b) then (-1, 0)
  else if (x-1 = a) && (y+1 = b) then (-1, 1)
  else if (x = a) && (y+1 = b) then (0, 1)
  else if (x+1 = a) && (y = b) then (1, 0)
  else if (x+1 = a) && (y-1 = b) then (1, -1)
  else if (x = a) && (y-1 = b) then (0, -1)
  else (0, 0);;

let is_eq t1 t2 =
  let rec aux tmp1 tmp2 =
    if tmp2 = 10 then
      aux (tmp1 + 1) 0
    else if tmp1 = 10 then true
    else if t1.(tmp1).(tmp2) = t2.(tmp1).(tmp2) then aux tmp1 (tmp2+1)
    else false
  in aux 0 0;;

let in_ht (tab : case array array) ht =
  let rec find = function
    | [] -> false
    | t::q -> (is_eq t tab) ||  find q
  in find (Hashtbl.find_all ht (cle tab));;

let next_bloc_move (move_list : ((case array array) * int * (int * int) * (int * int)) list) ((v_x, v_y) : (int * int)) (p : statut) ht =
  let rec path_list = function
    | [] -> []
    | (board, _, _, (x, y))::q ->
      let rec find_adj = function
        | [] -> []
        | (nb, _, _, (a, b))::s -> let (i, j) = adj (x, y) (a, b) in
          if (i, j) <> (0, 0) then
            let tab = Array.copy board in
            tab.(a+v_x).(b+v_y) <- nb.(a+v_x).(b+v_y);
            tab.(a).(b) <- nb.(a).(b);
            let rec find_third = function
              | [] -> []
              | (bt, _, _, (c, d))::f ->
                if (a + i = c) && (b + j = d) then
                  let tab_bis = Array.copy tab in
                  tab_bis.(c+v_x).(d+v_y) <- bt.(c+v_x).(d+v_y);
                  tab_bis.(c).(d) <- bt.(c).(d);
                  if not(in_ht tab_bis ht) then
                    begin
                      Hashtbl.add ht (cle tab_bis) tab_bis;
                      tab_bis::(find_third f)
                    end
                  else
                    find_third f
                else find_third f
            in
            if not(in_ht tab ht) then
              begin
                Hashtbl.add ht (cle tab) tab;
                tab::(find_third s)
              end
            else
              (find_third s)
          else find_adj s;
      in
      if not(in_ht board ht) then
        begin
          Hashtbl.add ht (cle board) board;
          board::(find_adj q)@(path_list q)
        end
      else
        (find_adj q)@(path_list q)
  in path_list move_list;;

let rec move_to_list = function
  | [] -> []
  | (t,_,_,_)::q -> t::(move_to_list q)

let move_list (b : case array array) (p : statut) =
  let move = next_all_move b p in
  let ht = Hashtbl.create 30 in
  let rec make_move_list (tmp : int) (acc : case array array list) = function
    | [] -> acc
    | t::q -> make_move_list (tmp + 1) ((move_to_list move.(tmp))@((next_bloc_move move.(tmp) t p ht)@acc)) q
  in (make_move_list 0 (move_to_list move.(6)) [(-1, 0);(-1, 1);(0, 1);(1, 0);(1, -1);(0, -1)]);;

let single_mov (l : case array array list) (prev_l : case array array list)=
  let ht = Hashtbl.create 10 in
  let rec path = function
    | [] -> []
    | t::q ->
      if in_ht t ht || (List.fold_left (fun acc x -> acc || is_eq x t) false prev_l) then
        path q
      else
        begin
        Hashtbl.add ht (cle t) t;
        t::(path q)
      end
  in path l;;

let max_t (x, tab1) (y, tab2) = if x > y then (x, tab1) else (y, tab2);;
let min_t (x, tab1) (y, tab2) = if x < y then (x, tab1) else (y, tab2);;

let next_rot l t = match l with
  | []-> []
  | h::q ->
    let rec aux l = match l with
      | [] -> [t]
      | h::q -> h::(aux q)
    in aux q;;

let rec alpha_beta p d alpha beta s prev_l =
  if d=0 then (score s 10 10)
  else
    begin
      let nm = single_mov (move_list s p) prev_l in
      let rec aux v l = match l with
        | [] -> v
        | t::q ->
          if p = B then
            let v' = Float.max v (alpha_beta W (d-1) v beta t (next_rot prev_l t)) in
            if v' >= beta then beta
            else aux v' q
          else
            let v' = Float.min v (alpha_beta B (d-1) alpha v t (next_rot prev_l t)) in
            if v' <= alpha then alpha
            else aux v' q
      in aux (if p = B then (Float.neg_infinity) else Float.infinity) nm
    end;;

let alphabeta p d s l = match single_mov (move_list s p) l with
  | [] -> raise Not_found
  | t::q -> let (sco, board) =
              List.fold_left (if p = B then max_t else min_t) (alpha_beta (enemy p) (d-1) (Float.neg_infinity) (Float.infinity) t (next_rot l t), t)
                (List.map (fun x -> ((alpha_beta (enemy p) (d-1) (Float.neg_infinity) (Float.infinity) x (next_rot l x)), x)) q)
  in (sco, board);;

let select_rand (l : 'a list) (rand : int) =
  let m = List.length l in
  if m > rand then
    let rec aux n acc = function
      | [] -> []
      | t::q ->
        if acc = rand then []
        else if m-n = rand - acc then t::q
        else
          let x = Random.int m in
          if x = rand then
            t::(aux (n+1) (acc+1) q)
          else
            (aux (n+1) (acc) q)
    in aux 0 0 l
  else l;;

let rec random_alpha_beta p d alpha beta s prev_l rand =
  if d=0 then (score s 10 10)
  else
    begin
      let nm_bis = single_mov (move_list s p) prev_l in
      let nm = select_rand nm_bis rand in
      let rec aux v l = match l with
        | [] -> v
        | t::q ->
          if p = B then
            let v' = Float.max v (alpha_beta W (d-1) v beta t (next_rot prev_l t)) in
            if v' >= beta then beta
            else aux v' q
          else
            let v' = Float.min v (alpha_beta B (d-1) alpha v t (next_rot prev_l t)) in
            if v' <= alpha then alpha
            else aux v' q
      in aux (if p = B then (Float.neg_infinity) else Float.infinity) nm
    end

let random_alphabeta p d s l rand = match select_rand (single_mov (move_list s p) l) rand with
  | [] -> raise Not_found
  | t::q -> let (sco, board) =
              List.fold_left (if p = B then max_t else min_t) (random_alpha_beta (enemy p) (d-1) (Float.neg_infinity) (Float.infinity) t (next_rot l t) rand, t)
                (List.map (fun x -> ((random_alpha_beta (enemy p) (d-1) (Float.neg_infinity) (Float.infinity) x (next_rot l x) rand), x)) q)
  in (sco, board);;

let f = function
  | t, _, _ -> t;;
let g = function
  | _, t-> t;;
let h = function
  | t, _ -> t;;

(*Mise en place de l'élo*)
let create_tab (disp : int) =
  let p = Array.init 5 (fun _ -> Random.int disp) in
  [|
    [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
    [| 0; 0; 0; 0; 0; p.(0); p.(0); p.(0); p.(0); p.(0); 0 |];
    [| 0; 0; 0; 0; p.(0); p.(1); p.(1); p.(1); p.(1); p.(0); 0 |];
    [| 0; 0; 0; p.(0); p.(1); p.(2); p.(2); p.(2); p.(1); p.(0); 0 |];
    [| 0; 0; p.(0); p.(1); p.(2); p.(3); p.(3); p.(2); p.(1); p.(0); 0 |];
    [| 0; p.(0); p.(1); p.(2); p.(3); p.(4); p.(3); p.(2); p.(1); p.(0); 0 |];
    [| 0; p.(0); p.(1); p.(2); p.(3); p.(3); p.(2); p.(1); p.(0); 0; 0 |];
    [| 0; p.(0); p.(1); p.(2); p.(2); p.(2); p.(1); p.(0); 0; 0; 0 |];
    [| 0; p.(0); p.(1); p.(1); p.(1); p.(1); p.(0); 0; 0; 0; 0 |];
    [| 0; p.(0); p.(0); p.(0); p.(0); p.(0); 0; 0; 0; 0; 0 |];
    [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0 |];
  |];;

let create_array (disp : int) =
  let p = Array.init 9 (fun _ -> float_of_int  (Random.int disp)) in
  [|Float.neg_infinity; Float.neg_infinity; Float.neg_infinity;
    Float.neg_infinity; Float.neg_infinity; Float.neg_infinity;
    Float.neg_infinity; p.(0); p.(1); p.(2); p.(3); p.(4); p.(5);
    p.(6); p.(7); p.(8)|];;

let new_elo w elo_A elo_B = elo_A +. 10.*.(w-.(1./.(1.+.10.**((elo_B-.elo_A)/.400.))));;

let score_s (grid : case array array) (xmax : int) (ymax : int) k : float =
  let s_b = ref 0. in
  let s_w = ref 0. in
  let n_b = ref 0 in
  let n_w = ref 0 in
  for x=0 to xmax do
    for y=0 to ymax do
      match grid.(x).(y) with
      | S | O -> ()
      | P (n) ->
        begin
          match n with
          | N -> ()
          | B -> begin
              s_b := !s_b +. (case_score grid xmax ymax x y B);
              n_b := !n_b + 1
            end
          | W -> begin
              s_w := !s_w +. (case_score grid xmax ymax x y W);
              n_w := !n_w + 1
            end
        end
    done;
  done;
  100. *.(!s_b -. !s_w) +. k *. (point_.(!n_b-1) -. point_.(!n_w - 1));;

let rec alpha_beta_s p d alpha beta s prev_l k=
  if d=0 then (score_s s 10 10 k)
  else
    begin
      let nm = single_mov (move_list s p) prev_l in
      let rec aux v l = match l with
        | [] -> v
        | t::q ->
          if p = B then
            let v' = Float.max v (alpha_beta_s W (d-1) v beta t (next_rot prev_l t) k) in
            if v' >= beta then beta
            else aux v' q
          else
            let v' = Float.min v (alpha_beta_s B (d-1) alpha v t (next_rot prev_l t) k) in
            if v' <= alpha then alpha
            else aux v' q
      in aux (if p = B then (Float.neg_infinity) else Float.infinity) nm
    end;;


let alphabeta_s p d s l k = match single_mov (move_list s p) l with
  | [] -> raise Not_found
  | t::q -> let (sco, board) =
              List.fold_left (if p = B then max_t else min_t) (alpha_beta_s (enemy p) (d-1) (Float.neg_infinity) (Float.infinity) t (next_rot l t) k, t)
                (List.map (fun x -> ((alpha_beta_s (enemy p) (d-1) (Float.neg_infinity) (Float.infinity) x (next_rot l x)) k, x)) q)
  in (sco, board);;

let play (_, k1) (_, k2) (max : int) (round : int) =
  (*let cs = case_size () in
  let x_s = x_start cs in
  let y_s = y_start cs in*)
  let tmp = ref 0 in
  let b = ref default_board in
  let memory = ref (List.init 100 (fun _ -> default_board)) in
  Graphics.clear_graph ();
  Graphics.moveto 10 10;
  Graphics.set_color Graphics.black;
  Graphics.draw_string ("Round ="^(string_of_int round));
  while (score !b 10 10 <> Float.neg_infinity) && (score !b 10 10 <> Float.infinity) && !tmp <> max do
    let (_, board) = alphabeta_s W 2 !b !memory k1 in
    b := board;
    (*draw_board (!b) cs x_s y_s;*)
    memory := next_rot !memory !b;
    let (_, board) = alphabeta_s B 2 !b !memory k2 in
    b := board;
    (*draw_board (!b) cs x_s y_s;*)
    memory := next_rot !memory !b;
    tmp := !tmp + 1;
  done;
  if score !b 10 10 = Float.neg_infinity then
    1
  else if score !b 10 10 = Float.infinity then
    -1
  else 0;;

let championchips (n_player : int) (round : int) (max : int)=
  Random.self_init ();
  let a = ref 0 in
  let b = ref 0 in
  let acc = ref 0 in
  let player_array = Array.init n_player (fun x -> (ref 1000,  10. *. (float_of_int x))) in
  for i=0 to round do
    acc := 0;
    a := Random.int n_player;
    b := Random.int n_player;
    while !a = !b do
      b := Random.int n_player
    done;
    acc := !acc + (play player_array.(!a) player_array.(!b) max i);
    acc := !acc - (play player_array.(!b) player_array.(!a) max i);
    if !acc = 0 then
      let n_a = new_elo 0.5 (float_of_int !(h (player_array.(!a)))) (float_of_int !(h (player_array.(!b)))) in
      let n_b = new_elo 0.5 (float_of_int !(h (player_array.(!b)))) (float_of_int !(h (player_array.(!a)))) in
      h (player_array.(!a)) := int_of_float n_a;
      h (player_array.(!b)) := int_of_float n_b;
    else if !acc = 2 then
      let n_a = new_elo 1. (float_of_int !(h (player_array.(!a)))) (float_of_int !(h (player_array.(!b)))) in
      let n_b = new_elo 0. (float_of_int !(h (player_array.(!b)))) (float_of_int !(h (player_array.(!a)))) in
      h (player_array.(!a)) := int_of_float n_a;
      h (player_array.(!b)) := int_of_float n_b;
    else if !acc = -2 then
      let n_a = new_elo 1. (float_of_int !(h (player_array.(!a)))) (float_of_int !(h (player_array.(!b)))) in
      let n_b = new_elo 0. (float_of_int !(h (player_array.(!b)))) (float_of_int !(h (player_array.(!a)))) in
      h (player_array.(!a)) := int_of_float n_a;
      h (player_array.(!b)) := int_of_float n_b;
  done;
  Array.iter (fun x -> print_int !(h x); print_char ';';
               print_float (g x); print_char ';';
               print_string "\n") player_array;;


let tmp_b = ref default_board;;

let pos_to_tab (x : int) (y : int) (x_s : int) (y_s : int) (cs : int) =
  let i = size - ((y - y_s + cs/2)/cs) in
  let j = (((x - x_s + cs/2)*4)/cs - 2*i)/4 in
  i,j;;

let mem = ref (List.init 15 (fun _ -> default_board));;
let i = ref 0;;
let deep = ref 2;;

let coord (status : Graphics.status) : unit =
  let cs = case_size () in
  let x_s = x_start cs in
  let y_s = y_start cs in
  let(x, y) = (status.mouse_x, status.mouse_y) in
  let (i, j) = pos_to_tab x y x_s y_s cs in
  Graphics.set_color Graphics.black;
  (*Graphics.set_font ("-*-fixed-medium-r-semicondensed--30-*-*-*-*-*-iso8859-1");*)
  Graphics.moveto 10 50;
  Graphics.draw_string ("Deep ="^(string_of_int !deep));
  if status.key = 'w' then
    begin
      let (a, b) = alphabeta W !deep !tmp_b !mem in
      tmp_b := b;
      mem := next_rot !mem b;
      Graphics.clear_graph ();
      Graphics.set_color Graphics.black;
      Graphics.moveto 10 50;
      Graphics.draw_string ("Deep ="^(string_of_int !deep));
      Graphics.moveto 10 10;
      Graphics.draw_string ("Score ="^(string_of_float a));
      draw_board (!tmp_b) cs x_s y_s
    end
  else if status.key = 'b' then
    begin
      let (a, b) = alphabeta B !deep !tmp_b !mem in
      tmp_b := b;
      mem := next_rot !mem b;
      Graphics.clear_graph ();
      Graphics.set_color Graphics.black;
      Graphics.moveto 10 10;
      Graphics.draw_string ("Score ="^(string_of_float a));
      Graphics.moveto 10 50;
      Graphics.draw_string ("Deep ="^(string_of_int !deep));
      draw_board (!tmp_b) cs x_s y_s
    end
  else if status.key = 'a' then
    begin
      deep := !deep - 1;
      Graphics.clear_graph ();
      Graphics.set_color Graphics.black;
      Graphics.moveto 10 50;
      Graphics.draw_string ("Deep ="^(string_of_int !deep));
      draw_board (!tmp_b) cs x_s y_s
    end
  else if status.key = 'z' then
    begin
      deep := !deep + 1;
      Graphics.clear_graph ();
      Graphics.set_color Graphics.black;
      Graphics.moveto 10 50;
      Graphics.draw_string ("Deep ="^(string_of_int !deep));
      draw_board (!tmp_b) cs x_s y_s
    end
  else if status.key = 'e' then
    begin
      tmp_b := f (next_move !tmp_b (i, j) (-1, 0));
      Graphics.clear_graph ();
      Graphics.set_color Graphics.black;
      Graphics.moveto 10 50;
      Graphics.draw_string ("Deep ="^(string_of_int !deep));
      draw_board (!tmp_b) cs x_s y_s;
      Graphics.moveto 10 10;
      Graphics.draw_string ("Score ="^(string_of_float (score !tmp_b 10 10)));
    end
  else if status.key = 'r' then
    begin
      tmp_b := f (next_move !tmp_b (i, j) (-1, 1));
      Graphics.clear_graph ();
      Graphics.set_color Graphics.black;
      Graphics.moveto 10 50;
      Graphics.draw_string ("Deep ="^(string_of_int !deep));
      draw_board (!tmp_b) cs x_s y_s;
      Graphics.moveto 10 10;
      Graphics.draw_string ("Score ="^(string_of_float (score !tmp_b 10 10)));
    end
  else if status.key = 'f' then
    begin
      tmp_b := f (next_move !tmp_b (i, j) (0, 1));
      Graphics.clear_graph ();
      Graphics.set_color Graphics.black;
      Graphics.moveto 10 50;
      Graphics.draw_string ("Deep ="^(string_of_int !deep));
      draw_board (!tmp_b) cs x_s y_s;
      Graphics.moveto 10 10;
      Graphics.draw_string ("Score ="^(string_of_float (score !tmp_b 10 10)));
    end
  else if status.key = 'c' then
    begin
      tmp_b := f (next_move !tmp_b (i, j) (1, 0));
      Graphics.clear_graph ();
      Graphics.set_color Graphics.black;
      Graphics.moveto 10 50;
      Graphics.draw_string ("Deep ="^(string_of_int !deep));
      draw_board (!tmp_b) cs x_s y_s;
      Graphics.moveto 10 10;
      Graphics.draw_string ("Score ="^(string_of_float (score !tmp_b 10 10)));
    end
  else if status.key = 'x' then
    begin
      tmp_b := f (next_move !tmp_b (i, j) (1, -1));
      Graphics.clear_graph ();
      Graphics.set_color Graphics.black;
      Graphics.moveto 10 50;
      Graphics.draw_string ("Deep ="^(string_of_int !deep));
      draw_board (!tmp_b) cs x_s y_s;
      Graphics.moveto 10 10;
      Graphics.draw_string ("Score ="^(string_of_float (score !tmp_b 10 10)));
    end
  else if status.key = 's' then
    begin
      tmp_b := f (next_move !tmp_b (i, j) (0, -1));
      Graphics.clear_graph ();
      Graphics.set_color Graphics.black;
      Graphics.moveto 10 50;
      Graphics.draw_string ("Deep ="^(string_of_int !deep));
      draw_board (!tmp_b) cs x_s y_s;
      Graphics.moveto 10 10;
      Graphics.draw_string ("Score ="^(string_of_float (score !tmp_b 10 10)));
    end
  else ();;

let display (status : Graphics.status) : unit =
  let cs = case_size () in
  let x_s = x_start cs in
  let y_s = y_start cs in
  if status.key = 'z' then
    i := !i + 1
  else if status.key ='a' then
    i := !i - 1;
  Graphics.clear_graph ();
  draw_board default_board cs x_s y_s;;

let start () =
  let cs = case_size () in
  let x_s = x_start cs in
  let y_s = y_start cs in
  Graphics.set_color Graphics.black;
  Graphics.moveto 10 10;
  Graphics.draw_string ("Score ="^(string_of_float (score default_board 10 10)));
  draw_board !tmp_b cs x_s y_s;;

let eval_score (start_pos : case array array) (cycle : int) (d_w : int) (d_b : int) (proof : int) =
  let b = ref start_pos in
  let score_array = Array.make (proof*2+2) 0. in
  let memory = ref (List.init cycle (fun _ -> default_board)) in
  try
    for i=0 to proof do
      let (a , board) = alphabeta W d_w !b !memory in
      score_array.(2*i) <- a;
      b := board;
      memory := next_rot !memory !b;
      let (a , board) = alphabeta B d_b !b !memory in
      score_array.(2*i+1) <- a;
      b := board;
      memory := next_rot !memory !b;
    done; score_array
  with Invalid_argument s when s = "index out of bounds" -> score_array
;;

let eval (start_pos : case array array) (cycle : int) (d_w : int) (d_b : int) =
  let cs = case_size () in
  let x_s = x_start cs in
  let y_s = y_start cs in
  let b = ref start_pos in
  let memory = ref (List.init cycle (fun _ -> default_board)) in
  while (score !b 10 10 <> Float.neg_infinity) && (score !b 10 10 <> Float.infinity) do
      let (_, board) = alphabeta_s W d_w !b !memory 0. in
      b := board;
      memory := next_rot !memory !b;
      Graphics.clear_graph ();
      draw_board (!b) cs x_s y_s;
      let (_, board) = alphabeta_s B d_b !b !memory 0. in
      b := board;
      memory := next_rot !memory !b;
      Graphics.clear_graph ();
      draw_board (!b) cs x_s y_s
  done;;

let eval_random (start_pos : case array array) (cycle : int) (d_w : int) (d_b : int) (rand : int) =
  let cs = case_size () in
  let x_s = x_start cs in
  let y_s = y_start cs in
  let b = ref default_board in
  let memory = ref (List.init cycle (fun _ -> default_board)) in
  while (score !b 10 10 <> Float.neg_infinity) && (score !b 10 10 <> Float.infinity) do
    let (_, board) = alphabeta W d_w !b !memory in
    b := board;
    memory := next_rot !memory !b;
    Graphics.clear_graph ();
    draw_board (!b) cs x_s y_s;
    let (_, board) = random_alphabeta B d_b !b !memory rand in
    b := board;
    memory := next_rot !memory !b;
    Graphics.clear_graph ();
    draw_board (!b) cs x_s y_s
  done;; (* jeu *)

let find_starter (cycle : int) k1 k2 max =
  let tmp = ref 0 in
  for i=0 to 9 do
    tmp := 0;
    let b = ref pos_tab.(i) in
    let memory = ref (List.init 100 (fun _ -> pos_tab.(i))) in
    while (score !b 10 10 <> Float.neg_infinity) && (score !b 10 10 <> Float.infinity) && !tmp <> max && (score !b 10 10 <> nan) do
      let (_, board) = alphabeta_s W 2 !b !memory k1 in
      b := board;
      memory := next_rot !memory !b;
      let (_, board) = alphabeta_s B 2 !b !memory k2 in
      b := board;
      memory := next_rot !memory !b;
      tmp := !tmp + 1;
    done;
  if score !b 10 10 = Float.neg_infinity then
    print_endline ("k1 first : -inf : "^string_of_int !tmp)
  else if score !b 10 10 = Float.infinity then
    print_endline ("k1 first : inf : "^string_of_int !tmp)
  else
    print_endline ("k1
 first :"^(string_of_float (score !b 10 10)))
  done;
  for i=0 to 17 do
    tmp := 0;
    let b = ref pos_tab.(i) in
    let memory = ref (List.init 100 (fun _ -> pos_tab.(i))) in
    while (score !b 10 10 <> Float.neg_infinity) && (score !b 10 10 <> Float.infinity) && !tmp <> max do
      let (_, board) = alphabeta_s W 2 !b !memory k2 in
      b := board;
      memory := next_rot !memory !b;
      let (_, board) = alphabeta_s B 2 !b !memory k1 in
      b := board;
      memory := next_rot !memory !b;
      tmp := !tmp + 1;
    done;
  if score !b 10 10 = Float.neg_infinity then
    print_endline ("k2 first : -inf : "^string_of_int !tmp)
  else if score !b 10 10 = Float.infinity then
    print_endline ("k2 first : inf : "^string_of_int !tmp)
  else
      print_endline ("k2 first :"^(string_of_float (score !b 10 10)));
  done;;

if Sys.argv.(1) = "0" then
  begin
    tmp_b := pos_tab.(int_of_string Sys.argv.(2));
    start ();
    Graphics.loop_at_exit [Graphics.Key_pressed] coord
  end
else if Sys.argv.(1) = "5" then
    find_starter 100 (float_of_string (Sys.argv.(2))) (float_of_string (Sys.argv.(3))) 2000
else if Sys.argv.(1) = "1" then
  let start_pos = pos_tab.(int_of_string Sys.argv.(5)) in
  eval start_pos (int_of_string Sys.argv.(2)) (int_of_string Sys.argv.(3)) (int_of_string Sys.argv.(4))
else if Sys.argv.(1) = "2" then
  let start_pos = pos_tab.(int_of_string Sys.argv.(6)) in
  let tab = eval_score start_pos (int_of_string Sys.argv.(2)) (int_of_string Sys.argv.(3)) (int_of_string Sys.argv.(4)) (int_of_string Sys.argv.(5)) in
  Array.iter (fun x -> print_float x; print_string " ; ") tab;
  print_string "\n"
else if Sys.argv.(1) = "champ" then
  begin
    championchips (int_of_string Sys.argv.(2)) (int_of_string Sys.argv.(3)) (int_of_string Sys.argv.(4));
    print_string "\n"
  end
else if Sys.argv.(1) = "-h" then
  print_string "champ nb_player rounds disp_t disp_a max\n"
;;
