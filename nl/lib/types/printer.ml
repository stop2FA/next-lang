(* Counterexample printers (05 §2): how a failing property argument of a given type is rendered.
   Precedence per user type: T-to-sexp, then show-T, else <opaque:T>; a candidate counts only when
   its type is a printer's for T. Pure over [Env.t]/[Ty.t]; the
   emitter turns a [t] into OCaml. *)

type t =
  | Int | Float | String | Char | Bool | Unit
  | List of t | Option of t | Result of t * t | Tuple of t list
  | Sexp of string list * string * t list
  | Show of string list * string * t list
  | Identity
  | Opaque of string

let rec has_opaque = function
  | Opaque _ -> true
  | Int | Float | String | Char | Bool | Unit | Identity -> false
  | List p | Option p -> has_opaque p
  | Result (a, b) -> has_opaque a || has_opaque b
  | Tuple ps | Sexp (_, _, ps) | Show (_, _, ps) -> List.exists has_opaque ps

let lookup env modpath name =
  let id = { Ast.name; mark = None; loc = Loc.dummy; ipath = [] } in
  Env.lookup_value env id modpath

(* ---- the type a candidate printer must have ---- *)

let rec uncurry t = match Ty.repr t with Ty.TArrow (_, a, b) -> let xs, r = uncurry b in (a :: xs, r) | r -> ([], r)
let is_con mp n t = match Ty.repr t with Ty.TCon ({ modpath; name }, []) -> modpath = mp && name = n | _ -> false
let is_sexp = is_con [ "Sexp" ] "t"
let is_fmt = is_con [ "Format" ] "formatter"
let is_unit t = match Ty.repr t with Ty.TTuple [] -> true | t -> is_con [] "unit" t
let same_var a v = match (Ty.repr a, v) with Ty.TVar r1, Ty.TVar r2 -> r1 == r2 | _ -> false

(* [scheme] is [(-> p_1 .. p_n mid.. (T a_1 .. a_n) r)] with distinct variables a_i, [param_ok p_i a_i],
   [mid] checked by [mids] and [result_ok r]: the shape a derived printer has, so that the emitted
   application type-checks whatever the property's element types. *)
let fits (self : Ty.path) ~param_ok ~mids ~result_ok (vi : Env.value_info) =
  let args, r = uncurry vi.scheme.body in
  let n_mid = List.length mids in
  match List.rev args with
  | last :: rev_rest -> (
      match Ty.repr last with
      | Ty.TCon (p, targs) when p = self && List.length rev_rest = List.length targs + n_mid ->
          let vars = List.map Ty.repr targs in
          let rec distinct = function
            | [] -> true
            | (Ty.TVar _ as v) :: rest -> (not (List.exists (same_var v) rest)) && distinct rest
            | _ -> false
          in
          let rest = List.rev rev_rest in
          let ps = List.filteri (fun i _ -> i < List.length targs) rest in
          let ms = List.filteri (fun i _ -> i >= List.length targs) rest in
          distinct vars && List.for_all2 param_ok ps vars && List.for_all2 (fun f m -> f m) mids ms && result_ok r
      | _ -> false)
  | [] -> false

(* T-to-sexp : (-> (-> a Sexp.t) .. (T a ..) Sexp.t) *)
let sexp_fits self =
  fits self ~mids:[] ~result_ok:is_sexp ~param_ok:(fun p v ->
      match Ty.repr p with Ty.TArrow (_, a, b) -> same_var a v && is_sexp b | _ -> false)

let pp_param_ok p v =
  match Ty.repr p with
  | Ty.TArrow (_, f, b) -> ( is_fmt f && match Ty.repr b with Ty.TArrow (_, a, u) -> same_var a v && is_unit u | _ -> false)
  | _ -> false

(* show-T : (-> pp-a .. (T a ..) string); pp-T : (-> pp-a .. Format.formatter (T a ..) unit) *)
let show_fits self = fits self ~mids:[] ~result_ok:(is_con [] "string") ~param_ok:pp_param_ok
let pp_fits self = fits self ~mids:[ is_fmt ] ~result_ok:is_unit ~param_ok:pp_param_ok

let candidate env modpath name ok = match lookup env modpath name with Some vi -> ok vi | None -> false

let rec of_ty env (ty : Ty.t) : t =
  let opaque () = Opaque (Ty.to_string ty) in
  match Ty.repr ty with
  | TTuple ts -> Tuple (List.map (of_ty env) ts)
  | TCon ({ modpath = []; name }, args) -> (
      match (name, args) with
      | "int", [] -> Int
      | "float", [] -> Float
      | "string", [] -> String
      | "char", [] -> Char
      | "bool", [] -> Bool
      | "unit", [] -> Unit
      | "list", [ a ] -> List (of_ty env a)
      | "option", [ a ] -> Option (of_ty env a)
      | "result", [ a; e ] -> Result (of_ty env a, (match Ty.repr e with TRow _ -> Opaque "row" | _ -> of_ty env e))
      | _ when List.mem name Env.builtin_types -> opaque ()
      | _ -> user env ty [] name args)
  | TCon ({ modpath = [ "Sexp" ]; name = "t" }, []) -> Identity
  | TCon (p, args) -> user env ty p.modpath p.name args
  | TVar _ | TArrow _ | TRow _ -> opaque ()

(* A candidate is taken only when its type fits (a hand-written same-named function of another type
   is skipped). A Show argument of a Show printer is printed by its pp-T (Emit.pp_text), so a show-T
   whose pp-T does not fit is not used there. *)
and user ?(in_pp = false) env ty modpath name args =
  let self : Ty.path = { modpath; name } in
  if candidate env modpath (name ^ "-to-sexp") (sexp_fits self) then Sexp (modpath, name, List.map (of_ty env) args)
  else if
    candidate env modpath ("show-" ^ name) (show_fits self)
    && ((not in_pp) || candidate env modpath ("pp-" ^ name) (pp_fits self))
  then Show (modpath, name, List.map (of_ty_pp env) args)
  else Opaque (Ty.to_string ty)

(* a printer for an argument of a Show printer *)
and of_ty_pp env ty =
  match Ty.repr ty with
  | TCon ({ modpath = []; name }, args) when not (List.mem name Env.builtin_types) -> user ~in_pp:true env ty [] name args
  | TCon ({ modpath = [ "Sexp" ]; name = "t" }, []) -> of_ty env ty
  | TCon (p, args) when p.modpath <> [] -> user ~in_pp:true env ty p.modpath p.name args
  | _ -> of_ty env ty

(* The first user-declared type (not builtin, not a prelude module's) whose printer is opaque: the
   type to name in the "derive sexp or show for T" hint. *)
let rec first_user_opaque env (ty : Ty.t) : string option =
  let is_user (p : Ty.path) =
    match p.modpath with
    | [] -> not (List.mem p.name Env.builtin_types)
    | m :: _ -> not (Hashtbl.mem env.Env.prelude_env.modules m)
  in
  match Ty.repr ty with
  | TCon (p, args) -> (
      match of_ty env ty with
      | Opaque _ when is_user p -> Some (Ty.to_string ty)
      | _ -> List.find_map (first_user_opaque env) args)
  | TTuple ts -> List.find_map (first_user_opaque env) ts
  | _ -> None
