type expr =
  | Var of string
  | Int of int
  | Bool of bool
  | Add of expr * expr
  | If of expr * expr * expr
  | Let of string * expr * expr (* let x = e1 in e2 *)
  | Fun of string * expr (* fun x -> e *)
  | App of expr * expr (* e1 e2 *)
;;
exception UnboundVariable of string;;

(* 3.1 *)
let rec check_scope (env : string list) (expr : expr) =
  match expr with
  | Var name -> if not (List.mem name env) then raise (UnboundVariable name)
  | Int i -> ()
  | Bool b -> ()
  | Add (l, r) -> check_scope env l; check_scope env r
  | If (cond, yes, no) -> check_scope env cond; check_scope env yes; check_scope env no
  | Let (name, def, into) -> check_scope env def; check_scope (name :: env) into
  | Fun (param, def) -> check_scope (param :: env) def
  | App (name, arg) -> check_scope env name; check_scope env arg
;;

(* 3.2 *)
type typ =
  | TInt
  | TBool
  | TVar of string
  | TArrow of typ * typ (* T1 -> T2 *)
;;
type 'a env = (string * 'a) list;;

let make_next_type_var (prefix : string) =
  let start = ref 0 in
  fun () -> start := !start + 1; TVar (prefix ^ (string_of_int !start))
;;
let next_if_type_var = make_next_type_var "'if_";;
let next_let_type_var = make_next_type_var "'let_";;
let next_param_type_var = make_next_type_var "'param_";;
let next_app_type_var = make_next_type_var "'app_";;

let rec gen_equations (env : typ env) (expr : expr) : (typ * ((typ * typ) list)) =
  match expr with
  | Var name -> (List.assoc name env, [])
  | Int i -> (TInt, [])
  | Bool b -> (TBool, [])
  | Add (l, r) ->
      let (l_type, l_cons) = gen_equations env l in
      let (r_type, r_cons) = gen_equations env r in
      (TInt, l_cons @ r_cons @ [(l_type, TInt);(r_type, TInt)])
  | If (cond, yes, no) ->
      let if_var = next_if_type_var () in
      let (cond_type, cond_cons) = gen_equations env cond in
      let (yes_type, yes_cons) = gen_equations env yes in
      let (no_type, no_cons) = gen_equations env no in
      (if_var, (cond_type, TBool) :: (if_var, yes_type):: (if_var, no_type) :: cond_cons @ yes_cons @ no_cons)
  | Let (name, def, into) ->
      let let_var = next_let_type_var () in
      let (def_type, def_cons) = gen_equations env def in
      let (into_type, into_cons) = gen_equations ((name, def_type) :: env) into in
      (into_type, (let_var, into_type) :: def_cons @ into_cons)
  | Fun (param, def) ->  
      let param_var = next_param_type_var () in
      let (return_type, constraints) = gen_equations ((param, param_var) :: env) def in
      (TArrow (param_var, return_type), constraints)
  | App (name, arg) ->
      let app_var = next_app_type_var () in
      let (func_type, func_cons) = gen_equations env name in
      let (arg_type, arg_cons) = gen_equations env arg in
      (app_var, (func_type, TArrow (arg_type, app_var)) :: func_cons @ arg_cons)
;;


exception TypeError;;

let rec unify (constraints : (typ * typ) list) : (string * typ) list = 
  let rec sub_list (constraints : (typ * typ) list) (find : string) (replace : typ) =
    let rec sub (t : typ) (find : string) (replace : typ) =
      match t with
      | TInt -> t
      | TBool -> t
      | TVar (name) -> if name = find then replace else t 
      | TArrow (a, b) -> TArrow (sub a find replace, sub b find replace)
    in
    match constraints with
    | [] -> []
    | (lhs, rhs) :: tail -> (sub lhs find replace, sub rhs find replace) :: (sub_list tail find replace)
  in
  
  let rec typ_has_var (t : typ) (find : string) : bool =
    match t with
    | TInt -> false
    | TBool -> false
    | TVar (name) -> name = find
    | TArrow (a, b) -> (typ_has_var a find) && (typ_has_var b find)
  in
  
  match constraints with
  | [] -> []
  | (lhs, rhs) :: tail ->
      if lhs = rhs then unify tail
      else
        match (lhs, rhs) with
        | (TVar name, _) when not (typ_has_var rhs name) -> (name, rhs) :: unify (sub_list tail name rhs)
        | (TArrow (a, b), TArrow (c, d)) -> unify ((a, c) :: (b, d) :: tail) 
        | (TInt, TBool) | (TArrow _, TInt) | (TArrow _, TBool) -> raise TypeError
        | _ -> unify ((rhs, lhs) :: tail)
;;

(* let (_, constraints) = gen_equations [("x", TInt)] (Add (Var "x", Bool true));; *)
(* let (_, constraints) = gen_equations [("f", TArrow (TInt, TInt))] (App (Var "f", Int 5));; *)
(* let (_, constraints) = gen_equations [] (Let ("x", Int 5, If (Bool true, Bool false, Int 0)));; *)

(* sub_list [(TVar "a", TInt);(TVar "a", TInt)] "a" TInt *)
(* unify [(TArrow (TInt, TInt), TArrow (TInt, TVar "foo"))];; *)
(* unify [(TVar "a", TVar "b");(TVar "a", TInt)] *) 
(* unify constraints *)