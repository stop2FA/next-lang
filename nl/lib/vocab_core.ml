(* nl vocab --core: the one-page summary, spec 02 section 7, verbatim. *)
let text = {vocab|nl in one page. S-expressions. () forms  [] lists  {} records/refinements. No comments: say it as a type, contract or test
(fn name ((x : T) (y : U)) : R body)            top-level fn, recursive, curried
(fn f ((n : int)) : int (decreases n) body)     recursion: structural, or decreases e [each recursive call: 0 <= e' < e], or partial "reason"
(val name : T expr)                           top-level value
(type t (| A (B int string) C))               variant, constructors Capitalised
(type (t a) (| Leaf (Node (t a) a (t a))))    parametric
(type p (record (x : int) (y : int)) (derive show eq))
(module M (sig (type t) (val f : (-> t int))) (type t int) (fn f ((v : t)) : int v))
sigs:   first form (sig Name ..) = the FILE sig (.mli), else sig inline in a module, later (sig Name ..) = a named sig
(sig NAME (type t) (val zero : t))            named signature, used as X : NAME
(functor F ((X : NAME)) (sig (val z : X.t)) (val z : X.t X.zero))   functor over a signature
(module N (F Arg))                            apply a functor
(import M (ocaml "f.nli"))                    bind an OCaml module through its interface file
types:  int float string char bool unit a (list T) (option T) (result T E) (tuple T U) (array T) (-> A B R) {x : int | (<= 0 x)}
expr:   (f a b)  (+ a b)  (and a b)  (or a b)  (not a)  [1 2 3]  (:: x xs)  (@ xs ys)  (tuple a b)  {x 1 y 2}  {r with x 3}  (. r x)
        (lambda ((x : T)) body)  (let ((x e) (y e2)) body)  (if c a b)  (do e1 e2)     no && || infix: prefix only
        (match e (pat body) (pat (when c) body) ...)
        (let? ((x (may_fail)) (y (also_may_fail))) (Ok (+ x y)))     first Error returns
        (Some v) None (Ok v) (Error e)   "str" 'c' 42 3.0 true ()   a ";" outside a string is parse/comment
pat:    _ x 42 "s" (Some x) None (Ok x) (Error e) (B n s) C [] [a b] (:: h t) (tuple a b) {x y} (as p n) (or p q)
errors: (result T (| NotFound (Invalid string)))    closed error row: a match on (Error NotFound) must be exhaustive
test:   (test "name" (= (f 1) 2))  (example (= (f 1) 2))  (property "rev" ((xs (Gen.list Gen.int))) (= (List.rev (List.rev xs)) xs))
refine: {i : int | (< i (alen a))}  (fn f (..) : R (requires p) (ensures (> result 0)) body)  (measure m ((x : T)) : int (match x (pat e) ..))
        len alen slen: measures, predicates only ({..| (< i (len l))}, requires, ensures, assert), in code: List.length Array.length String.length
        (/ a b) (mod a b) need (<> b 0) proven, else (div? a b) : (option int)   (assert p)  (unreachable) for an arm the refinement rules out
        business ints: bound them {c : int | (and (<= 0 c) (<= c 1000000))} so + and * stay exact, (* a b) allowed in ensures/measures
        nl check --strict: warns on 2+ bools in a record/fn (use a variant) and unbounded ints named qty/price/count/...
par:    (Par.with_pool env n (lambda ((pool : Par.pool)) body))  (Par.map pool f l)  (parallel pool (a e1) (b e2) body)
stdlib: (List.map f l) (List.stable_sort compare l) (String.length s) (Int.to_string n) (Option.map f o) ...  partial fns return option/result
names:  f? returns option/result (List.hd? l) (Char.chr? n), f! needs its proof (Array.get! a i needs 0 <= i < (alen a))
string: (^ a b)  (String.concat sep l)  (String.map f s)  (String.to_list s)  (String.of_list l)
array:  (Array.of_list [1 2]) (Array.make n x) (Array.get? a i) (Array.length a)
quant:  (forall ((x : line)) (. o lines) (<= (. x qty) (. o cap)))  (exists ((x : T)) l p)  (sum ((x : T)) l e)     over lists, in contracts
lemma:  (lemma name ((l : (list T))) (requires p) (ensures q) body)     proved once, call (name l) as a non-last do element, erased
fold:   proofs do not see through List.fold_left: write structural recursion with an ensures, or a measure
|vocab}
