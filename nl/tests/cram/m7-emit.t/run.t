GADT emission: a GADT is an OCaml GADT with anonymous parameters, a
GADT-matching fn takes the locally abstract form `let f : type a. T = fun (p : t) -> ..` whether
recursive or not, and a match on a GADT scrutinee is annotated with its type. The match on the
tuple in `zip` is not a GADT scrutinee: only its scrutinee carries its type, as every scrutinee of
a GADT-matching fn does. ANF lets stay inside their arm.

  $ nl emit --format text expr-vec.nl
  type _ expr =
    | Int : int -> int expr
    | Bool : bool -> bool expr
    | If : bool expr * 'a expr * 'a expr -> 'a expr
    | Add : int expr * int expr -> int expr
    | Eq : int expr * int expr -> bool expr
  
  let rec eval : type a. a expr -> a =
   fun (e : a expr) ->
    (match (e : a expr) with
     | Int n -> n
     | Bool b -> b
     | If (c, t, f) -> if eval c then eval t else eval f
     | Add (l, r) ->
         let t1 : int = eval l in
         let t2 : int = eval r in
         t1 + t2
     | Eq (l, r) ->
         let t3 : int = eval l in
         let t4 : int = eval r in
         t3 = t4
      : a)
  
  type z = Z
  type 'n s = S of 'n
  
  type (_, _) vec =
    | Nil : (z, 'a) vec
    | Cons : 'a * ('n, 'a) vec -> ('n s, 'a) vec
  
  let head : type n a. (n s, a) vec -> a =
   fun (v : (n s, a) vec) ->
    (match (v : (n s, a) vec) with Cons (x, _) -> x : a)
  
  let rec map : type a b n. (a -> b) -> (n, a) vec -> (n, b) vec =
   fun (f : a -> b) (v : (n, a) vec) ->
    (match (v : (n, a) vec) with
     | Nil -> Nil
     | Cons (x, xs) ->
         let t1 : b = f x in
         let t2 : (_, b) vec = map f xs in
         Cons (t1, t2)
      : (n, b) vec)
  
  let rec zip : type n a b. (n, a) vec -> (n, b) vec -> (n, a * b) vec =
   fun (u : (n, a) vec) (v : (n, b) vec) ->
    match ((u, v) : (n, a) vec * (n, b) vec) with
    | Nil, Nil -> Nil
    | Cons (x, xs), Cons (y, ys) ->
        let t1 : a * b = (x, y) in
        let t2 : (_, a * b) vec = zip xs ys in
        Cons (t1, t2)

OCaml accepts it:

  $ nl emit --format text --out out --build expr-vec.nl

A GADT in an (and ..) group with a variant is one OCaml declaration; in a fn group
only the GADT-matching member takes the `type a.` form.

  $ nl emit --format text group.nl
  type _ expr = Lit : int -> int expr | Box : tree -> tree expr
  and tree = Leaf | Node of int expr
  
  let rec ev : type a. a expr -> int =
   fun (e : a expr) ->
    (match (e : a expr) with Lit n -> n | Box t -> sum t : int)
  
  and sum (t : tree) : int = match t with Leaf -> 0 | Node e -> ev e

  $ nl emit --format text --out out2 --build group.nl

A constructor variable is quoted as the checker resolved it: `q` in `box` is the constructor's own
variable although module K declares a type `q`.

  $ nl emit --format text shadow.nl
  module K = struct
    type q = Q
    type a = KA
  end
  
  type _ box = C : 'q -> 'q box | D : int -> int box
  type _ expr = Int : int -> int expr | Bool : bool -> bool expr
  
  let ev : type a1. a1 expr -> a1 =
   fun (e : a1 expr) -> (match (e : a1 expr) with Int n -> n | Bool b -> b : a1)
  
  let idf (x : 'a1) : 'a1 = x

  $ nl emit --format text --out out3 --build shadow.nl

The quoted names are the checker's own record of each constructor variable's written name, so a
variable written only under an alias that changes shape (`(p b)` is `(tuple b b)`) is still
quoted.

  $ nl emit --format text alias.nl
  type 'a p = 'a * 'a
  type _ box = C : 'b p -> 'b p box | D : int -> int box
  
  let unb : type c. c box -> int =
   fun (v : c box) -> (match (v : c box) with C _ -> 0 | D n -> n : int)
  
  let w : (int * int) box = C (1, 2)

  $ nl emit --format text --out out4 --build alias.nl

GADTs across signatures: a transparent GADT in a sig prints `type _ expr = ..` on both
sides, and a client matches through the sealed module with refinement; an abstract GADT in a sig
keeps `type 'a expr`, which OCaml accepts for the `type _ expr = ..` body (it needs only the
parameter count).

  $ nl emit --format text sig.nl
  module E : sig
    type _ expr = Int : int -> int expr | Neg : int expr -> int expr
  
    val run : int expr -> int
  end = struct
    type _ expr = Int : int -> int expr | Neg : int expr -> int expr
  
    let rec run : type a. a expr -> a =
     fun (e : a expr) ->
      (match (e : a expr) with Int n -> n | Neg e -> 0 - run e : a)
  end
  
  let client : type a. a E.expr -> a =
   fun (e : a E.expr) ->
    (match (e : a E.expr) with Int n -> n + 1 | Neg x -> E.run x : a)
  
  let v : int = client (E.Neg (E.Int 3))
  
  module A : sig
    type 'a expr
  
    val int : int -> int expr
    val run : int expr -> int
  end = struct
    type _ expr = Int : int -> int expr | Neg : int expr -> int expr
  
    let int (n : int) : int expr = Int n
  
    let rec run : type a. a expr -> a =
     fun (e : a expr) ->
      (match (e : a expr) with Int n -> n | Neg e -> 0 - run e : a)
  end
  
  let w : int = A.run (A.int 3)

  $ nl emit --format text --out out5 --build sig.nl

A functor parameter's transparent GADT is known in the functor body, so `X.Int`
refines there (and `only` needs no `X.Bool` arm); the functor applied to a matching module builds.

  $ nl emit --format text functor.nl
  module F (X : sig
    type _ expr = Int : int -> int expr | Bool : bool -> bool expr
  
    val zero : int expr
  end) =
  struct
    let ev : type a. a X.expr -> a =
     fun (e : a X.expr) ->
      (match (e : a X.expr) with Int n -> n | Bool b -> b : a)
  
    let only (e : int X.expr) : int =
      (match (e : int X.expr) with Int n -> n : int)
  
    let z (u : int) : int =
      let t1 = ev X.zero in
      let t2 = only X.zero in
      t1 + t2
  end
  
  module Y = struct
    type _ expr = Int : int -> int expr | Bool : bool -> bool expr
  
    let zero : int expr = Int 0
  end
  
  module Z = F (Y)
  
  let r : int = Z.z 1

  $ nl emit --format text --out out6 --build functor.nl

Outside a sealed module a constructor takes its signature's types, with the
signature's opaque types kept opaque (`C : u -> u t`), as the emitted OCaml signature says; `g`'s
scrutinee index `M.u` is abstract, so it cannot refine to `bool` and `D` falls to the wildcard.

  $ nl emit --format text seal.nl
  module M : sig
    type u
    type _ t = C : u -> u t | D : bool -> bool t
  
    val mk : int -> u
  end = struct
    type u = int
    type _ t = C : u -> u t | D : bool -> bool t
  
    let mk (n : int) : int = n
  end
  
  let f : type a. a M.t -> int =
   fun (e : a M.t) -> (match (e : a M.t) with C _ -> 1 | D _ -> 2 : int)
  
  let g (e : M.u M.t) : int = (match (e : M.u M.t) with C _ -> 1 | _ -> 2 : int)
  
  let v : int =
    let t1 =
      let t2 = f (M.C (M.mk 1)) in
      let t3 = f (M.D true) in
      t2 + t3
    in
    let t4 = g (M.C (M.mk 2)) in
    t1 + t4

  $ nl emit --format text --out out7 --build seal.nl

The match annotation follows the scrutinee, so a match on a functor parameter's GADT
is annotated too (`ev`'s match under a `let` needs it).

  $ nl emit --format text functor-let.nl
  module F (X : sig
    type _ expr = Int : int -> int expr | Bool : bool -> bool expr
  
    val zero : int expr
  end) =
  struct
    let ev : type a. a X.expr -> a =
     fun (e : a X.expr) ->
      let r : a = (match (e : a X.expr) with Int n -> n | Bool b -> b : a) in
      r
  
    let wild (e : 'a X.expr) : int = (match (e : 'a X.expr) with _ -> 0 : int)
  
    let z (u : int) : int =
      let t1 = ev X.zero in
      let t2 = wild X.zero in
      t1 + t2
  end
  
  module Y = struct
    type _ expr = Int : int -> int expr | Bool : bool -> bool expr
  
    let zero : int expr = Int 0
  end
  
  module Z = F (Y)
  
  let r : int = Z.z 1

  $ nl emit --format text --out out8 --build functor-let.nl

The examples: the interpreter's `expr` and its recursive `eval`, the vector's
two-parameter `vec` and its non-recursive `head`.

  $ nl emit --format text gadt-interp.nl
  type _ expr =
    | Int : int -> int expr
    | Bool : bool -> bool expr
    | If : bool expr * 'a expr * 'a expr -> 'a expr
    | Add : int expr * int expr -> int expr
    | Eq : int expr * int expr -> bool expr
  
  let rec eval : type a. a expr -> a =
   fun (e : a expr) ->
    (match (e : a expr) with
     | Int n -> n
     | Bool b -> b
     | If (c, t, f) -> if eval c then eval t else eval f
     | Add (l, r) ->
         let t1 : int = eval l in
         let t2 : int = eval r in
         t1 + t2
     | Eq (l, r) ->
         let t3 : int = eval l in
         let t4 : int = eval r in
         t3 = t4
      : a)
  
  let rec size : type a. a expr -> int =
   fun (e : a expr) ->
    (match (e : a expr) with
     | Int n -> 1
     | Bool b -> 1
     | If (c, t, f) ->
         1
         +
         let t1 : int = size c in
         let t2 : int =
           let t3 : int = size t in
           let t4 : int = size f in
           t3 + t4
         in
         t1 + t2
     | Add (l, r) ->
         1
         +
         let t5 : int = size l in
         let t6 : int = size r in
         t5 + t6
     | Eq (l, r) ->
         1
         +
         let t7 : int = size l in
         let t8 : int = size r in
         t7 + t8
      : int)
  
  let rec eval_int (e : int expr) : int =
    (match (e : int expr) with
     | Int n -> n
     | If (c, t, f) -> if eval c then eval_int t else eval_int f
     | Add (l, r) ->
         let t1 = eval_int l in
         let t2 = eval_int r in
         t1 + t2
      : int)
  
  let () = Nl_rt.Test.add_unit "add" (fun () -> eval (Add (Int 2, Int 3)) = 5)
  
  let () =
    Nl_rt.Test.add_unit "if on eq" (fun () ->
        eval (If (Eq (Int 1, Int 1), Int 7, Int 0)) = 7)
  
  let () = Nl_rt.Test.add_unit "eq" (fun () -> eval (Eq (Int 2, Int 2)))
  let () = Nl_rt.Test.add_unit "size" (fun () -> size (Add (Int 2, Int 3)) = 3)
  
  let () =
    Nl_rt.Test.add_unit "eval-int" (fun () -> eval_int (Add (Int 2, Int 3)) = 5)
  
  let main (env : Eio_unix.Stdenv.base) : unit =
    let t1 =
      String.concat "\n"
        (let t2 = Int.to_string (eval (Add (Int 2, Int 3))) in
         let t3 = Int.to_string (eval (If (Eq (Int 1, Int 1), Int 7, Int 0))) in
         let t4 = Bool.to_string (eval (Eq (Int 2, Int 2))) in
         [ t2; t3; t4; "" ])
    in
    let t5 = Nl_rt_eio.stdout env in
    Nl_rt_eio.copy_string t1 t5

  $ nl emit --format text gadt-vec.nl
  type z = Z
  type 'n s = S of 'n
  
  type (_, _) vec =
    | Nil : (z, 'a) vec
    | Cons : 'a * ('n, 'a) vec -> ('n s, 'a) vec
  
  let head : type n a. (n s, a) vec -> a =
   fun (v : (n s, a) vec) ->
    (match (v : (n s, a) vec) with Cons (x, xs) -> x : a)
  
  let tail : type n a. (n s, a) vec -> (n, a) vec =
   fun (v : (n s, a) vec) ->
    (match (v : (n s, a) vec) with Cons (x, xs) -> xs : (n, a) vec)
  
  let rec map : type a b n. (a -> b) -> (n, a) vec -> (n, b) vec =
   fun (f : a -> b) (v : (n, a) vec) ->
    (match (v : (n, a) vec) with
     | Nil -> Nil
     | Cons (x, xs) ->
         let t1 : b = f x in
         let t2 : (_, b) vec = map f xs in
         Cons (t1, t2)
      : (n, b) vec)
  
  let rec zip : type n a b. (n, a) vec -> (n, b) vec -> (n, a * b) vec =
   fun (u : (n, a) vec) (v : (n, b) vec) ->
    match ((u, v) : (n, a) vec * (n, b) vec) with
    | Nil, Nil -> Nil
    | Cons (x, xs), Cons (y, ys) ->
        let t1 : a * b = (x, y) in
        let t2 : (_, a * b) vec = zip xs ys in
        Cons (t1, t2)
  
  let rec to_list : type n a. (n, a) vec -> a list =
   fun (v : (n, a) vec) ->
    (match (v : (n, a) vec) with Nil -> [] | Cons (x, xs) -> x :: to_list xs
      : a list)
  
  let three (u : unit) : (z s s s, int) vec = Cons (1, Cons (2, Cons (3, Nil)))
  let () = Nl_rt.Test.add_unit "head" (fun () -> head (three ()) = 1)
  
  let () =
    Nl_rt.Test.add_unit "tail" (fun () ->
        let t1 = to_list (tail (three ())) in
        let t2 = [ 2; 3 ] in
        t1 = t2)
  
  let () =
    Nl_rt.Test.add_unit "to-list" (fun () ->
        let t1 = to_list (three ()) in
        let t2 = [ 1; 2; 3 ] in
        t1 = t2)
  
  let () =
    Nl_rt.Test.add_unit "map" (fun () ->
        let t1 = to_list (map (fun x -> x * 10) (three ())) in
        let t2 = [ 10; 20; 30 ] in
        t1 = t2)
  
  let () =
    Nl_rt.Test.add_unit "zip" (fun () ->
        let t1 =
          to_list
            (let t2 = three () in
             let t3 = map (fun x -> x + 1) (three ()) in
             zip t2 t3)
        in
        let t4 = [ (1, 2); (2, 3); (3, 4) ] in
        t1 = t4)
  
  let main (env : Eio_unix.Stdenv.base) : unit =
    let t1 =
      String.concat "\n"
        (let t2 =
           String.concat " "
             (List.map
                (fun p -> match p with a, b -> Int.to_string (a + b))
                (to_list
                   (let t3 = three () in
                    let t4 = map (fun x -> x * x) (three ()) in
                    zip t3 t4)))
         in
         let t5 = Int.to_string (head (three ())) in
         [ t2; t5; "" ])
    in
    let t6 = Nl_rt_eio.stdout env in
    Nl_rt_eio.copy_string t1 t6

A match whose scrutinee is a GADT annotates the scrutinee with its type as well as
the match with its result, so a letrec's, a lambda's or a mapped lambda's parameter annotated with
the fn's abstract type is matched at that type (OCaml does not see the parameter's annotation).
`ev2` (a lambda calling a GADT-matching fn) is the built twin of test_gadt's body-annotation case.

  $ nl emit --format text scrutinee.nl
  type _ expr =
    | Int : int -> int expr
    | Bool : bool -> bool expr
    | Pair : 'a expr * 'b expr -> ('a * 'b) expr
  
  let f : type a. a expr -> int =
   fun (e : a expr) ->
    let rec go (x : a expr) : int =
      (match (x : a expr) with Int n -> n | Bool _ -> 0 | Pair (_, _) -> 1
        : int)
    in
    go e
  
  let g : type a. a expr -> int =
   fun (e : a expr) ->
    let h : a expr -> int =
     fun x ->
      (match (x : a expr) with Int n -> n | Bool _ -> 0 | Pair (_, _) -> 1
        : int)
    in
    h e
  
  let m : type a. a expr list -> int list =
   fun (es : a expr list) ->
    List.map
      (fun x ->
        (match (x : a expr) with Int n -> n | Bool _ -> 0 | Pair (_, _) -> 1
          : int))
      es
  
  let ev : type a. a expr -> int =
   fun (e : a expr) ->
    (match (e : a expr) with Int n -> n | Bool _ -> 0 | Pair (_, _) -> 2 : int)
  
  let ev2 (e : 'a expr) : int =
    let k = fun x -> ev x in
    k e

  $ nl emit --format text --out out9 --build scrutinee.nl

An unguarded or-pattern whose alternatives share an equation (I1 and I2 both give
a = int) is emitted as one arm per alternative, body duplicated, since OCaml keeps no equation of
an or-pattern. A guarded or-pattern keeps no equations and is not split (`g`);
`h`'s alternatives share none and `k`'s are not GADT patterns: all three are emitted as written.

  $ nl emit --format text or-split.nl
  type _ expr =
    | Int : int -> int expr
    | Bool : bool -> bool expr
    | Pair : 'a expr * 'b expr -> ('a * 'b) expr
  
  type _ e2 = I1 : int -> int e2 | I2 : int -> int e2 | S : string -> string e2
  
  let f : type a. a e2 -> a -> int =
   fun (e : a e2) (x : a) ->
    (match (e : a e2) with I1 _ -> x + 1 | I2 _ -> x + 1 | S _ -> 0 : int)
  
  let g : type a. a e2 -> a -> int =
   fun (e : a e2) (x : a) ->
    (match (e : a e2) with (I1 n | I2 n) when n > 0 -> 1 + n | _ -> 0 : int)
  
  let h : type a. a expr -> int =
   fun (e : a expr) ->
    (match (e : a expr) with Bool _ | Pair (_, _) -> 0 | Int n -> n : int)
  
  let k (xs : int list) : int = match xs with [] | [ _ ] -> 0 | _ -> 1

  $ nl emit --format text --out out10 --build or-split.nl

In a GADT-matching fn every let, let? and letrec variable binder carries its final
type, so a binder bound outside an arm and fixed inside it is not ambiguous to OCaml.

  $ nl emit --format text let-ref.nl
  type _ expr =
    | Int : int -> int expr
    | Bool : bool -> bool expr
    | Pair : 'a expr * 'b expr -> ('a * 'b) expr
  
  let f : type a. a expr -> a -> int =
   fun (e : a expr) (x : a) ->
    let r : int list ref = ref [] in
    begin
      begin
        (match (e : a expr) with
         | Int n -> begin
             r := [ n ];
             r := [ x ];
             ()
           end
         | _ -> ()
          : unit)
      end;
      match (!r : int list) with [] -> 0 | h :: _ -> h
    end

  $ nl emit --format text --out out11 --build let-ref.nl

  $ nl emit --format text --out out12 --build let-ref2.nl

A constructor variable written only under a phantom alias (`(ph b)` = int) is
still the constructor's own variable and is quoted.

  $ nl emit --format text phantom.nl
  type 'x ph = int
  type _ t = P : int -> 'b ph t
  
  let f : type a. a t -> int =
   fun (e : a t) -> (match (e : a t) with P n -> n : int)
  
  let v : int = f (P 3)

  $ nl emit --format text --out out13 --build phantom.nl

The built twins of test_gadt's type-level acceptance cases (a lambda annotated
with the abstract type calling a GADT-matching fn; a refining or-pattern of Int and Add).

  $ nl emit --format text unit-twins.nl
  type _ expr =
    | Int : int -> int expr
    | Bool : bool -> bool expr
    | If : bool expr * 'a expr * 'a expr -> 'a expr
    | Add : int expr * int expr -> int expr
    | Eq : int expr * int expr -> bool expr
  
  let rec eval : type a. a expr -> a =
   fun (e : a expr) ->
    (match (e : a expr) with
     | Int n -> n
     | Bool b -> b
     | If (c, t, f) -> if eval c then eval t else eval f
     | Add (l, r) ->
         let t1 : int = eval l in
         let t2 : int = eval r in
         t1 + t2
     | Eq (l, r) ->
         let t3 : int = eval l in
         let t4 : int = eval r in
         t3 = t4
      : a)
  
  let ev2 (e : 'a expr) : 'a =
    let g = fun x -> eval x in
    g e
  
  let rec f : type a. a expr -> a =
   fun (e : a expr) ->
    (match (e : a expr) with
     | Int _ -> 0
     | Add (_, _) -> 0
     | Bool b -> b
     | If (_, t, _) -> f t
     | Eq (_, _) -> true
      : a)

  $ nl emit --format text --out out14 --build unit-twins.nl

A guarded or-pattern keeps no equations and is never split, so a failing guard on
the first matching alternative goes to the next clause (nl's and OCaml's or-pattern semantics).

  $ nl emit --format text guarded-or.nl
  type _ e2 = I1 : int -> int e2 | I2 : int -> int e2 | S : string -> string e2
  
  let f : type a. a e2 * a e2 -> a -> int =
   fun (p : a e2 * a e2) (x : a) ->
    match (p : a e2 * a e2) with
    | (I1 n, _ | _, I1 n) when n > 0 -> 1 + n
    | _ -> 0
  
  let () =
    Nl_rt.Test.add_unit
      "or semantics: on (I1 -5, I1 7) the first alternative binds -5, the guard \
       fails, the next clause runs" (fun () -> f (I1 (-5), I1 7) 1 = 0)
  
  let () = Nl_rt.Test.add_unit "or first" (fun () -> f (I1 5, I1 7) 1 = 6)

  $ nl test --format json --seed 42 --deterministic guarded-or.nl
  {"test":"or semantics: on (I1 -5, I1 7) the first alternative binds -5, the guard fails, the next clause runs","status":"pass"}
  {"test":"or first","status":"pass"}
  {"summary":{"tests":2,"passed":2,"failed":0,"timeouts":0,"seed":42,"ok":true}}

In a GADT-matching fn a let pattern binder is annotated as a whole and every match
scrutinee carries its type, so a ref bound by a tuple pattern or a match arm is not ambiguous.

  $ nl emit --format text let-tuple.nl
  type _ expr =
    | Int : int -> int expr
    | Bool : bool -> bool expr
    | Pair : 'a expr * 'b expr -> ('a * 'b) expr
  
  let f : type a. a expr -> a -> int =
   fun (e : a expr) (x : a) ->
    let ((r, k) : int list ref * int) = (ref [], 0) in
    begin
      begin
        (match (e : a expr) with
         | Int n -> begin
             r := [ n ];
             r := [ x ];
             ()
           end
         | _ -> ()
          : unit)
      end;
      k
    end

  $ nl emit --format text --out out15 --build let-tuple.nl

  $ nl emit --format text match-ref.nl
  type _ expr =
    | Int : int -> int expr
    | Bool : bool -> bool expr
    | Pair : 'a expr * 'b expr -> ('a * 'b) expr
  
  let f : type a. a expr -> a -> int =
   fun (e : a expr) (x : a) ->
    match (ref [] : int list ref) with
    | r -> begin
        begin
          (match (e : a expr) with
           | Int n -> begin
               r := [ n ];
               r := [ x ];
               ()
             end
           | _ -> ()
            : unit)
        end;
        0
      end

  $ nl emit --format text --out out16 --build match-ref.nl

Module mode (interop, 11 §5): `--module FILE --into DIR` writes DIR/<mod>.ml, and DIR/<mod>.mli
for a file with a sig, and nothing else. Test forms are dropped, and the Stdlib-only runtime
helpers the module references are inlined as a local `module Nl_rt` that the .mli does not
mention. Text mode prints each written path.

  $ mkdir into && nl emit --format text --module half.nl --into into && ls into && cat into/half.ml into/half.mli
  into/half.ml
  into/half.mli
  half.ml
  half.mli
  module Nl_rt = struct
    exception Aborted of string
  
    let in_test_child = ref false
    let last_abort = ref None
    let serving = ref (fun () -> false)
  
    let abort msg =
      if !in_test_child then (
        last_abort := Some msg;
        raise (Aborted msg))
      else if !serving () then raise (Aborted msg)
      else (
        prerr_endline msg;
        exit 2)
  
    let div a b = if b = 0 then abort "nl: division by zero" else a / b
  end
  
  let half (n : int) : int = Nl_rt.div n 2
  val half : int -> int

An inlined runtime definition cannot cross the sig: the .mli could not name
the module's own `Nl_rt_eio.kind`, so `Eio.Path.kind` in an exported signature is refused, with
or without --allow-runtime, and nothing is written.

  $ mkdir into2 && nl emit --format text --module kind-sig.nl --into into2; echo "exit $?"; ls into2
  kind-sig.nl:2:8 error emit/runtime-needed: `Eio.Path.kind` cannot appear in the signature of an emitted module; match it inside the module
    fix: match it inside the module and export a type of the module instead
  1 errors, 0 warnings
  exit 1
  $ nl emit --format text --module kind-sig.nl --into into2 --allow-runtime > kind-sig.out 2>&1; echo "exit $?"; head -1 kind-sig.out; ls into2
  exit 1
  kind-sig.nl:2:8 error emit/runtime-needed: `Eio.Path.kind` cannot appear in the signature of an emitted module; match it inside the module

  $ nl emit --help=plain | grep -E -- '--(module|into|allow-runtime)'
         --allow-runtime
             With --module: reference the nl runtime instead of inlining it,
         --into=DIR
             With --module: the existing directory to write into.
         --module
             beside existing OCaml, and nothing else; needs --into.

  $ nl --version
  nl 0.0
