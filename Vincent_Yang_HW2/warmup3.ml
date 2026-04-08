(* 1.3.a *)
let make_counter () =
  let start = ref 0 in
  fun () -> (start := !start + 1; !start)
;;

(* let c = make_counter ();;
c ();;
c ();;
c ();;

let d = make_counter ();;
d ();;
d ();; *)

(* 1.3.b *)
let compose bc ab = fun a -> bc (ab a);;
let transform = compose (fun i -> i - 1) (fun i -> 2 * i);; 
Printf.printf "transform 4 = %d\n" (transform 4);
Printf.printf "transform 5 = %d\n" (transform 5);
Printf.printf "transform 10 = %d\n" (transform 10);;

(* 1.3.c *)
let curry f = fun a b -> f (a, b);;

let foo params = let (a, b) = params in a + b;;
foo (1, 2);;
let bar = curry foo;;
bar 1 2;;

let uncurry f = fun params -> let (a, b) = params in f a b;;
let baz = uncurry bar;;
baz (1, 2);;

(* 1.3.d *)
(* 
type is (a' -> a') -> a' -> a'
(a' -> a') represents the type of f, which is a function that takes a' and must return a' as well because f has to be applied twice
the next a' represents the type of x
the last a' represents the return type
*)
let apply_twice f x = f (f x);; 
(* apply_twice (fun x -> 2 * x) 2;; *)