Emitted OCaml (11): the formatted .ml, then the .mli when the file has a signature.
Gotchas of 11 §8 (g01-g14 except g13, the parallel edge cases), the 11 §9 examples (a) emit-shape.nl,
(b) e9b-parse-port.nl and (c) e9c-squares.nl (without main and Par), the ten basics tasks (basics-*.nl),
and let? chains, functors, file sigs, todo and requires.

  $ nl emit --format text docs.nl
  type point = { x : float; y : float }
  
  let origin : point = { x = 0.0; y = 0.0 }
  let norm (p : point) : float = Float.sqrt ((p.x *. p.x) +. (p.y *. p.y))
  $ nl emit --format text emit-shape.nl
  type shape = Circle of float | Rect of float * float | Empty
  
  let area (s : shape) : float =
    match s with
    | Circle r -> 3.14159 *. (r *. r)
    | Rect (w, h) -> w *. h
    | Empty -> 0.0
  $ nl emit --format text e9b-parse-port.nl
  let parse_int (s : string) : (int, [ `BadInt of string ]) result =
    match int_of_string_opt s with Some n -> Ok n | None -> Error (`BadInt s)
  
  let check_range (n : int) : (int, [ `OutOfRange of int ]) result =
    if n >= 1 && n <= 65535 then Ok n else Error (`OutOfRange n)
  
  let parse_port (s : string) :
      (int, [ `BadInt of string | `OutOfRange of int ]) result =
    Result.bind
      (parse_int s :> (_, [ `BadInt of string | `OutOfRange of int ]) result)
      (fun n ->
        Result.bind
          (check_range n
            :> (_, [ `BadInt of string | `OutOfRange of int ]) result)
          (fun p -> Ok (p + 1)))
  $ nl emit --format text e9c-squares.nl
  let square (x : int) : int = x * x
  
  let squares () : string =
    String.concat "," (List.map Int.to_string (List.map square [ 1; 2; 3; 4 ]))
  $ nl emit --format text file-sig.nl
  type t = { n : int }
  
  let make (n : int) : t = { n }
  let get (c : t) : int = c.n
  let hidden (c : t) : int = c.n + 1
  --- .mli ---
  type t
  
  val make : int -> t
  val get : t -> int
  $ nl emit --format text functor.nl
  module IntOrd = struct
    type t = int
  
    let compare (a : int) (b : int) : int = a - b
  end
  
  module type ORD = sig
    type t
  
    val compare : t -> t -> int
  end
  
  module Max (O : ORD) = struct
    let max (a : O.t) (b : O.t) : O.t = if O.compare a b > 0 then a else b
  end
  
  module IntMax = Max (IntOrd)
  
  let m : int = IntMax.max 3 4
  $ nl emit --format text g01-nested-match.nl
  type t = P of int | Q of int
  
  let f (a : t) (b : int option) : int =
    match a with
    | P n -> begin match b with Some m -> n + m | None -> n end
    | Q n -> -n
  $ nl emit --format text g02-seq-if.nl
  let f (c : bool) (r : int ref) : int =
    if c then begin
      r := 1;
      !r
    end
    else 0
  $ nl emit --format text g03-neg-arg.nl
  let dec (x : int) : int = x - 1
  let y : int = dec (-1)
  $ nl emit --format text g04-prelude-shadow.nl
  let length (xs : int list) : int = 0
  let int_of_string_opt_ (s : string) : int = 0
  
  let total (xs : int list) : int =
    let compare = 1 in
    let t1 = List.length xs in
    let t2 =
      let t3 = length xs in
      let t4 = compare + int_of_string_opt_ "x" in
      t3 + t4
    in
    t1 + t2
  
  let parsed : int option = int_of_string_opt "7"
  $ nl emit --format text g05-comparison.nl
  let same (a : int) (b : int) : bool = a = b
  let order (a : string) (b : string) : bool = a <= b
  $ nl emit --format text g06-float-int.nl
  let avg (a : int) (b : int) : float = (Float.of_int a +. Float.of_int b) /. 2.0
  let sum (a : int) (b : int) : int = a + b
  $ nl emit --format text g07-strings.nl
  let greet (name : string) : string = "hello, " ^ name ^ "!"
  let size (s : string) : int = String.length s
  $ nl emit --format text g08-phys-eq.nl
  g08-phys-eq.nl:1:54 error type/unbound: unbound name ==
    fix: use =
  1 errors, 0 warnings
  [1]
  $ nl emit --format text g09-stdlib-only.nl
  let double_all (xs : int list) : int list = List.map (fun x -> 2 * x) xs
  let first (xs : int list) : int option = Nl_rt.List.hd_opt xs
  $ nl emit --format text g10-mutable-field.nl
  type counter = { mutable count : int }
  
  let bump (r : counter) : int =
    r.count <- r.count + 1;
    r.count
  
  let both (r : counter) : int * int =
    let t1 = bump r in
    let t2 = r.count in
    (t1, t2)
  $ nl emit --format text g11-row-widen.nl
  let fa (n : int) : (int, [ `A ]) result = if n > 0 then Ok n else Error `A
  let fb (n : int) : (int, [ `B ]) result = if n > 1 then Ok n else Error `B
  
  let both (n : int) : (int, [ `A | `B ]) result =
    Result.bind
      (fa n :> (_, [ `A | `B ]) result)
      (fun x ->
        Result.bind (fb x :> (_, [ `A | `B ]) result) (fun y -> Ok (x + y)))
  
  let only_b (n : int) : (int, [ `B ]) result =
    match both n with
    | Ok v -> Ok v
    | Error `A -> Ok 0
    | Error (`B as e) -> Error e
  $ nl emit --format text g12-cons-value.nl
  let rebuild (xs : int list) : int list =
    List.fold_right (fun a b -> a :: b) xs []
  
  let negs (xs : int list) : int list = List.map ( ~- ) xs
  $ nl emit --format text g14-min-int-div.nl
  let min_int : int = -4611686018427387903 - 1
  let wrap (a : int) : int = Nl_rt.div a (-1)
  let m : int = wrap min_int
  $ nl emit --format text letq-chain.nl
  let parse (s : string) : (int, string) result =
    match int_of_string_opt s with Some n -> Ok n | None -> Error s
  
  let add3 (a : string) (b : string) (c : string) : (int, string) result =
    Result.bind (parse a) (fun x ->
        Result.bind (parse b) (fun y ->
            Result.bind (parse c) (fun z -> Ok (x + (y + z)))))
  $ nl emit --format text requires.nl
  let pos_sub (a : int) (b : int) : int = a - b
  $ nl emit --format text basics-length.nl
  let rec length : type a. a list -> int =
   fun (l : a list) -> match l with [] -> 0 | _ :: t -> 1 + length t
  $ nl emit --format text basics-safe-div.nl
  let safe_div (a : int) (b : int) : (int, string) result =
    if b = 0 then Error "div by zero" else Ok (Nl_rt.div a b)
  $ nl emit --format text basics-tree.nl
  type tree = Leaf | Node of tree * int * tree
  
  let rec insert (x : int) (t : tree) : tree =
    match t with
    | Leaf -> Node (Leaf, x, Leaf)
    | Node (l, v, r) ->
        if x < v then Node (insert x l, v, r)
        else if x > v then Node (l, v, insert x r)
        else t
  
  let rec member (x : int) (t : tree) : bool =
    match t with
    | Leaf -> false
    | Node (l, v, r) ->
        if x = v then true else if x < v then member x l else member x r
  $ nl emit --format text basics-parse-kv.nl
  let parse_seg (seg : string) : (string * string, string) result =
    match String.split_on_char '=' seg with
    | [ k; v ] -> Ok (k, v)
    | _ -> Error seg
  
  let rec parse_all (segs : string list) : ((string * string) list, string) result
      =
    match segs with
    | [] -> Ok []
    | h :: t ->
        Result.bind (parse_seg h) (fun p ->
            Result.bind (parse_all t) (fun rest -> Ok (p :: rest)))
  
  let parse_kv (s : string) : ((string * string) list, string) result =
    if String.length s = 0 then Ok [] else parse_all (String.split_on_char ';' s)
  $ nl emit --format text basics-rle.nl
  let rec rle (l : char list) : (char * int) list =
    match l with
    | [] -> []
    | c :: rest -> begin
        match rle rest with
        | [] -> [ (c, 1) ]
        | (c2, n) :: tl when c = c2 -> (c, n + 1) :: tl
        | r -> (c, 1) :: r
      end
  $ nl emit --format text basics-stack-machine.nl
  type instr = Push of int | Add | Mul | Dup | Pop
  
  let rec exec (is : instr list) (st : int list) : (int list, string) result =
    match is with
    | [] -> Ok st
    | i :: rest -> begin
        match i with
        | Push n -> exec rest (n :: st)
        | Add -> begin
            match st with
            | a :: b :: t -> exec rest ((a + b) :: t)
            | _ -> Error "underflow"
          end
        | Mul -> begin
            match st with
            | a :: b :: t -> exec rest ((a * b) :: t)
            | _ -> Error "underflow"
          end
        | Dup -> begin
            match st with
            | a :: t -> exec rest (a :: a :: t)
            | _ -> Error "underflow"
          end
        | Pop -> begin
            match st with _ :: t -> exec rest t | _ -> Error "underflow"
          end
      end
  
  let run (is : instr list) : (int list, string) result = exec is []
  $ nl emit --format text basics-merge.nl
  let rec merge (a : int list) (b : int list) : int list =
    match a with
    | [] -> b
    | x :: xs -> begin
        match b with
        | [] -> a
        | y :: ys -> if x <= y then x :: merge xs b else y :: merge a ys
      end
  $ nl emit --format text basics-account.nl
  type account = { id : string; balance : int }
  type txn = Deposit of int | Withdraw of int
  
  let apply_one (a : account) (t : txn) : (account, string) result =
    match t with
    | Deposit n -> Ok { a with balance = a.balance + n }
    | Withdraw n ->
        if a.balance - n < 0 then Error "overdraft"
        else Ok { a with balance = a.balance - n }
  
  let rec apply_all (a : account) (ts : txn list) : (account, string) result =
    match ts with
    | [] -> Ok a
    | t :: rest -> Result.bind (apply_one a t) (fun a2 -> apply_all a2 rest)
  $ nl emit --format text basics-flatten.nl
  let flatten (o : (int, string) result option) : (int, string) result =
    match o with
    | None -> Error "missing"
    | Some (Ok n) when n < 0 -> Error "negative"
    | Some (Ok n) -> Ok n
    | Some (Error e) -> Error e
  $ nl emit --format text basics-nel.nl
  module Nel : sig
    type 'a t
  
    val make : 'a list -> 'a t option
    val head : 'a t -> 'a
    val to_list : 'a t -> 'a list
  end = struct
    type 'a t = { hd : 'a; tl : 'a list }
  
    let make (l : 'a list) : 'a t option =
      match l with [] -> None | h :: rest -> Some { hd = h; tl = rest }
  
    let head (n : 'a t) : 'a = n.hd
    let to_list (n : 'a t) : 'a list = n.hd :: n.tl
  end
  $ nl emit --format text todo.nl
  type op = Add | Sub | Mul
  
  let eval (o : op) (a : int) (b : int) : int =
    match o with Add -> a + b | Sub -> a - b | Mul -> Nl_rt.todo "todo.nl:4 Mul"

A file name that starts with a digit gets the prefix N on its module name (11 §5); the dune
library name follows.

  $ nl emit --format json --deterministic 0001-length.nl | grep -o '"module":"[A-Za-z0-9_]*"'
  "module":"N0001_length"
  $ nl emit --format text --out proj 0001-length.nl > /dev/null
  $ ls proj/src
  dune
  n0001_length.ml
  $ cat proj/src/dune
  (library
   (name n0001_length)
   (libraries nl_rt))

A catch-all typed on an open row forwards the tags left once the row is closed.

  $ nl emit --format text row-catchall-late.nl
  let main (env : Eio_unix.Stdenv.base) : unit =
    let r = ref (Error `A) in
    begin
      (let t1 =
         match !r with
         | Ok v -> Int.to_string v
         | Error `A -> "A"
         | Error (`C as e) -> "other"
       in
       let t2 = Nl_rt_eio.stdout env in
       Nl_rt_eio.copy_string t1 t2);
      r := Error `C
    end
