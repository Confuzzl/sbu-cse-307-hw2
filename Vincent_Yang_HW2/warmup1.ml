(* 1.1.a *)
let x = 1 in
let f = fun () -> x in
let x = 2 in
f ();;
(* 
the final line 'f ()' evaluates to 1
f is defined as a function that returns x, but which x?
at the definition of f, the first x = 1 is bound
the second x is unused
*)

(* 1.1.b *)
let x = 10 in
let g =
    let x = 20 in
    fun () -> x
in
let x = 30 in
g ();;
(* 
the final line 'g ()' evaluates to 20
g is defined as a function that returns x, but which x?
at the definition of g, there are 2 xs defined; x = 10 and x = 20
x = 20 shadows x = 10 because it is in a deeper binding, therefore g returns 20
the third x is unused
*)

(* 1.1.c *)
let make_discount rate = fun price -> price *. (1.0 -. rate);;
let discount = make_discount 0.1;;
let rate = 0.05;;
let final_price = discount 100.0;;
(* 
USING STATIC SCOPING:
make_discount is a closure over rate
discount binds 0.1 to rate in make_discount
final_price then evaluates to 100 * (1 - 0.1) = 90
the second rate = 0.05 is unused

USING DYNAMIC SCOPING:
discount binds 0.1 to rate in make_discount
rate = 0.05 now becomes a viable candidate when make_discount is called
when final_price is called the most recently defined rate is 0.05
final_price then evalutes to 100 * (1 - 0.05) = 95
*)

(* 1.1.d *)
let x = 5;;
let f x = x * 2;;
let g y = f y + x;;
(*
'let x = 5' binds 5 to a global variable named x

'let f x = x * 2' binds a function that takes 1 parameter named x to a global variable named f
in the definition x binds to the parameter x

'let g y = f y + x' binds a function that takes 1 parameter named y to a global variable named g
in the definition f binds to the global variable f, y binds to the parameter x of f, and x binds  to the global variable x

g 3 would evaluate to 3 * 2 + 5 = 11
*)