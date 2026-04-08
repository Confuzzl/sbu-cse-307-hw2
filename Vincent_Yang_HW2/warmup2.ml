(* 1.2.a *)
let rec remove_dup_impl list out =
  let rec contains list x =
    match list with
    | [] -> false 
    | head :: tail -> head = x || contains tail x
  in
  
  match list with
  | [] -> out
  | head :: tail ->
      if contains out head then
        remove_dup_impl tail out
      else
        remove_dup_impl tail (out @ [head])
;;
let remove_dup list = remove_dup_impl list [];;
(* remove_dup [1;2;3;4;4;5;4] *)

(* 1.2.b *)
let rec lookup key env =
  match env with
  | [] -> None
  | (k, v) :: tail ->
      if k = key then
        Some v
      else
        lookup key tail
;; 
(* lookup "baz" [("foo", 1);("bar", 3)] ;; *)

let rec extend key value env = 
  let comp pair = let (k, _) = pair in k <> key in 
  let pair = (key, value) in
  match lookup key env with
  | None -> pair :: env
  | Some v -> pair :: (List.filter comp env)
;; 
(* extend "bar" 2 [("foo", 1);("bar", 3)] ;; *)

(* 1.2.c *)
type arith_expr =
  | Const of int
  | Add of arith_expr * arith_expr
  | Mul of arith_expr * arith_expr
;; 
let rec eval expr =
  match expr with
  | Const i -> i
  | Add (l, r) -> (eval l) + (eval r)
  | Mul (l, r) -> (eval l) * (eval r)
;; 
(* eval (Mul (Const 2, Const 3)) *)