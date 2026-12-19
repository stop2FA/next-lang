(* Minimal runtime for emitted nl programs. Its pure parts depend on the OCaml stdlib only; Test, Gen
   and the JSON and sexp hooks use unix, qcheck-core, yojson and sexplib0. Module names here shadow
   stdlib names, so every stdlib call is qualified with [Stdlib.]. No function raises except as
   documented: precondition failures abort (exit 2; inside a test child or a Web request handler,
   [Aborted], see [abort]). *)

(* Inside a forked test child ([Test.child]) an abort is a test failure carrying its message (and,
   in a property, the counterexample): it raises [Aborted] for the runner to report instead of
   exiting. Inside a Web request handler ([serving]) it raises [Aborted] too. Elsewhere it prints and exits 2 (03 §6.2). *)
exception Aborted of string

let in_test_child = ref false

(* the test mark, read-only outside this file; only [Test.child] sets it *)
let under_test () = !in_test_child

(* the last abort raised in this test child: QCheck2 reports an exception from a generator as a
   message of its own ([Failed_other]), which this recovers *)
let last_abort = ref None

(* true while the calling fiber runs a Web request handler; there an abort raises
   [Aborted] for the server to answer 500, so it ends the request, not the process. Only Nl_rt_web sets it. *)
let serving = ref (fun () -> false)

let abort msg =
  if !in_test_child then (
    last_abort := Some msg;
    raise (Aborted msg))
  else if !serving () then raise (Aborted msg)
  else (
    prerr_endline msg;
    exit 2)

let todo msg = abort ("nl: todo at " ^ msg)

let check label ok = if not ok then abort ("nl: runtime check failed: " ^ label)

let div a b = if b = 0 then abort "nl: division by zero" else a / b

let rem a b = if b = 0 then abort "nl: division by zero" else a mod b

let div_opt a b = if b = 0 then None else Some (a / b)

module Arr = struct
  let get_opt a i = if i >= 0 && i < Stdlib.Array.length a then Some a.(i) else None

  let set_opt a i v =
    if i >= 0 && i < Stdlib.Array.length a then begin
      a.(i) <- v;
      true
    end
    else false

  let make n x =
    check "Arr.make: negative length" (n >= 0);
    check "Arr.make: length too large" (n <= Stdlib.Sys.max_array_length);
    Stdlib.Array.make n x

  let init n f =
    check "Arr.init: negative length" (n >= 0);
    check "Arr.init: length too large" (n <= Stdlib.Sys.max_array_length);
    Stdlib.Array.init n f
end

module Iarray = struct
  type 'a t = 'a array

  let of_list = Stdlib.Array.of_list

  let init n f =
    check "Iarray.init: negative length" (n >= 0);
    check "Iarray.init: length too large" (n <= Stdlib.Sys.max_array_length);
    Stdlib.Array.init n f

  let get_opt a i = if i >= 0 && i < Stdlib.Array.length a then Some a.(i) else None

  (** [get a i] is element [i]; out of bounds it aborts the program with exit code 2 (like
      [Nl_rt.check]), it does not raise. Use [get_opt] for a checked access. *)
  let get a i =
    check "Iarray.get: index out of bounds" (i >= 0 && i < Stdlib.Array.length a);
    a.(i)

  let length = Stdlib.Array.length

  let to_list = Stdlib.Array.to_list
end

module List = struct
  let hd_opt = function [] -> None | x :: _ -> Some x

  let tl_opt = function [] -> None | _ :: t -> Some t

  let rec last_opt = function [] -> None | [ x ] -> Some x | _ :: t -> last_opt t

  let nth_opt l n = if n < 0 then None else Stdlib.List.nth_opt l n

  let init n f =
    check "List.init: negative length" (n >= 0);
    Stdlib.List.init n f

  let take n l =
    let rec go n l acc = match l with x :: t when n > 0 -> go (n - 1) t (x :: acc) | _ -> Stdlib.List.rev acc in
    go n l []

  let rec drop n l = match l with _ :: t when n > 0 -> drop (n - 1) t | _ -> l

  let combine_opt a b = try Some (Stdlib.List.combine a b) with Invalid_argument _ -> None
end

module String = struct
  let get_opt s i = if i >= 0 && i < Stdlib.String.length s then Some s.[i] else None

  let sub_opt s pos len =
    let n = Stdlib.String.length s in
    if pos >= 0 && pos <= n && len >= 0 && len <= n - pos then Some (Stdlib.String.sub s pos len)
    else None

  let starts_with s prefix = Stdlib.String.starts_with ~prefix s

  let ends_with s suffix = Stdlib.String.ends_with ~suffix s

  let to_list s = Stdlib.List.of_seq (Stdlib.String.to_seq s)

  let of_list cs = Stdlib.String.of_seq (Stdlib.List.to_seq cs)

  let make n c =
    check "String.make: negative length" (n >= 0);
    check "String.make: length too large" (n <= Stdlib.Sys.max_string_length);
    Stdlib.String.make n c

  let index_from_opt s i c = if i >= 0 && i <= Stdlib.String.length s then Stdlib.String.index_from_opt s i c else None

  let init n f =
    check "String.init: negative length" (n >= 0);
    check "String.init: length too large" (n <= Stdlib.Sys.max_string_length);
    Stdlib.String.init n f

  let find_opt s needle =
    let n = Stdlib.String.length s and m = Stdlib.String.length needle in
    let rec at i j = j >= m || (s.[i + j] = needle.[j] && at i (j + 1)) in
    let rec go i = if i + m > n then None else if at i 0 then Some i else go (i + 1) in
    go 0

  let replace_all s needle by =
    let n = Stdlib.String.length s and m = Stdlib.String.length needle in
    if m = 0 then s
    else begin
      let b = Stdlib.Buffer.create n in
      let rec at i j = j >= m || (s.[i + j] = needle.[j] && at i (j + 1)) in
      let rec go i =
        if i + m > n then Stdlib.Buffer.add_string b (Stdlib.String.sub s i (n - i))
        else if at i 0 then (Stdlib.Buffer.add_string b by; go (i + m))
        else (Stdlib.Buffer.add_char b s.[i]; go (i + 1))
      in
      go 0;
      Stdlib.Buffer.contents b
    end

  let split_on sep s =
    let n = Stdlib.String.length s and m = Stdlib.String.length sep in
    if m = 0 then [ s ]
    else begin
      let rec at i j = j >= m || (s.[i + j] = sep.[j] && at i (j + 1)) in
      let rec go start i acc =
        if i + m > n then Stdlib.List.rev (Stdlib.String.sub s start (n - start) :: acc)
        else if at i 0 then go (i + m) (i + m) (Stdlib.String.sub s start (i - start) :: acc)
        else go start (i + 1) acc
      in
      go 0 0 []
    end
end

module Int = struct
  let of_float f =
    if Float.is_nan f || f < Stdlib.Float.of_int Stdlib.min_int || f >= Stdlib.Float.of_int Stdlib.max_int
    then None
    else Some (Stdlib.truncate f)
end

module Char = struct
  let chr_opt n = if n >= 0 && n <= 255 then Some (Stdlib.Char.chr n) else None

  let to_string c = Stdlib.String.make 1 c

  let is_digit c = c >= '0' && c <= '9'

  let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

  let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012'
end

module Option = struct
  let value o default = match o with Some x -> x | None -> default

  let fold none some = function None -> none | Some x -> some x
end

module Result = struct
  let value r default = match r with Ok x -> x | Error _ -> default

  let fold ok error = function Ok x -> ok x | Error e -> error e

  let equal ok error a b =
    match (a, b) with Ok x, Ok y -> ok x y | Error x, Error y -> error x y | _ -> false

  let compare ok error a b =
    match (a, b) with
    | Ok x, Ok y -> ok x y
    | Error x, Error y -> error x y
    | Ok _, Error _ -> -1
    | Error _, Ok _ -> 1
end

module Hashtbl = struct
  let to_list t =
    Stdlib.List.sort (fun (a, _) (b, _) -> Stdlib.compare a b) (Stdlib.Hashtbl.fold (fun k v acc -> (k, v) :: acc) t [])
end

let rem_opt a b = if b = 0 then None else Some (a mod b)

(* Combinators called by derived show/hash/yojson/sexp/gen code. *)
module Pp = struct
  type 'a t = Format.formatter -> 'a -> unit

  let int f x = Format.fprintf f "%d" x
  let float f x = if x = 0. && 1. /. x < 0. then Format.pp_print_string f "-0." else Format.fprintf f "%F" x
  let string f x = Format.fprintf f "%S" x
  let char f x = Format.fprintf f "%C" x
  let bool f x = Format.fprintf f "%b" x
  let unit f () = Format.pp_print_string f "()"

  let seq op cl pp f l =
    Format.pp_print_string f op;
    Stdlib.List.iteri
      (fun i x ->
        if i > 0 then Format.pp_print_string f "; ";
        pp f x)
      l;
    Format.pp_print_string f cl

  (* adapt a counterexample (Sexp) printer to a Format printer, for derived show-T parameters *)
  let of_sexp p f v = Format.pp_print_string f (Sexplib0.Sexp.to_string_hum (p v))

  let list pp f l = seq "[" "]" pp f l
  let array pp f a = seq "[|" "|]" pp f (Stdlib.Array.to_list a)

  let tuple f ps =
    Format.pp_print_string f "(";
    Stdlib.List.iteri
      (fun i p ->
        if i > 0 then Format.pp_print_string f ", ";
        p f)
      ps;
    Format.pp_print_string f ")"

  let record f fields =
    Format.pp_print_string f "{ ";
    Stdlib.List.iteri
      (fun i (name, p) ->
        if i > 0 then Format.pp_print_string f "; ";
        Format.pp_print_string f name;
        Format.pp_print_string f " = ";
        p f)
      fields;
    Format.pp_print_string f " }"

  let ctor f name args =
    match args with
    | [] -> Format.pp_print_string f name
    | [ a ] ->
        let s = Format.asprintf "%t" a in
        if Stdlib.String.length s > 0 && Stdlib.String.get s 0 = '-' then Format.fprintf f "(%s (%s))" name s
        else Format.fprintf f "(%s %s)" name s
    | _ -> Format.fprintf f "(%s %t)" name (fun f -> tuple f args)

  let option pp f = function
    | None -> Format.pp_print_string f "None"
    | Some x -> ctor f "Some" [ (fun f -> pp f x) ]

  let result pa pe f = function
    | Ok x -> ctor f "Ok" [ (fun f -> pa f x) ]
    | Error e -> ctor f "Error" [ (fun f -> pe f e) ]

  let opaque f _ = Format.pp_print_string f "<opaque>"
  let to_string pp x = Format.asprintf "%a" pp x
end

module Wide = Wide

module Hash = struct
  let init = 0
  let fold_int st x = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int
  let fold_float st x = fold_int st (Stdlib.Hashtbl.hash x)
  let fold_string st x = fold_int st (Stdlib.Hashtbl.hash x)
  let fold_char st x = fold_int st (Stdlib.Hashtbl.hash x)
  let fold_bool st x = fold_int st (Stdlib.Hashtbl.hash x)
  let fold_unit st () = fold_int st 0
  let finish st = st
end

module Json = struct
  type t = Yojson.Safe.t

  type view =
    | Int of int
    | Float of float
    | String of string
    | Bool of bool
    | Null
    | List of t list
    | Assoc of (string * t) list

  let view (j : t) : view =
    match j with
    | `Int n -> Int n
    | `Intlit s -> (match int_of_string_opt s with Some n -> Int n | None -> String s)
    | `Float x -> Float x
    | `String s -> String s
    | `Bool b -> Bool b
    | `Null -> Null
    | `List l -> List l
    | `Tuple l -> List l
    | `Variant (n, None) -> List [ `String n ]
    | `Variant (n, Some v) -> List [ `String n; v ]
    | `Assoc l -> Assoc l

  let make : view -> t = function
    | Int n -> `Int n
    | Float x -> `Float x
    | String s -> `String s
    | Bool b -> `Bool b
    | Null -> `Null
    | List l -> `List l
    | Assoc l -> `Assoc l

  let from_string s = try Ok (Yojson.Safe.from_string s) with e -> Error (Printexc.to_string e)
  let to_string j = Yojson.Safe.to_string j
  let member k l = Stdlib.List.assoc_opt k l
  let field_opt k j = match view j with Assoc l -> Stdlib.List.assoc_opt k l | _ -> None
  let string_opt j = match view j with String s -> Some s | _ -> None
  let items_opt j = match view j with List l -> Some l | _ -> None
end

(* the Yojson.Basic slice (63-bit ints, no Intlit/Tuple/Variant) *)
module Json_basic = struct
  type t = Yojson.Basic.t

  type view =
    | Int of int
    | Float of float
    | String of string
    | Bool of bool
    | Null
    | List of t list
    | Assoc of (string * t) list

  let view (j : t) : view =
    match j with
    | `Int n -> Int n
    | `Float x -> Float x
    | `String s -> String s
    | `Bool b -> Bool b
    | `Null -> Null
    | `List l -> List l
    | `Assoc l -> Assoc l

  let make : view -> t = function
    | Int n -> `Int n
    | Float x -> `Float x
    | String s -> `String s
    | Bool b -> `Bool b
    | Null -> `Null
    | List l -> `List l
    | Assoc l -> `Assoc l

  let from_string s = try Ok (Yojson.Basic.from_string s) with Yojson.Json_error m -> Error m
  let field_opt k j = match j with `Assoc l -> Stdlib.List.assoc_opt k l | _ -> None
  let string_opt j = match j with `String s -> Some s | _ -> None
  let items_opt j = match j with `List l -> Some l | _ -> None
  let to_safe (j : t) : Yojson.Safe.t = (j :> Yojson.Safe.t)
end

module Sexp_dec = struct
  let rec field k = function
    | [] -> None
    | Sexplib0.Sexp.List [ Sexplib0.Sexp.Atom k2; v ] :: _ when Stdlib.String.equal k k2 -> Some v
    | _ :: tl -> field k tl
end

module Sexp_of = struct
  type sexp = Sexplib0.Sexp.t

  let int = Sexplib0.Sexp_conv.sexp_of_int
  let float = Sexplib0.Sexp_conv.sexp_of_float
  let string = Sexplib0.Sexp_conv.sexp_of_string
  let char = Sexplib0.Sexp_conv.sexp_of_char
  let bool = Sexplib0.Sexp_conv.sexp_of_bool
  let unit () = Sexplib0.Sexp.List []
  let list f l = Sexplib0.Sexp.List (Stdlib.List.map f l)
  let option f = function None -> Sexplib0.Sexp.List [] | Some x -> Sexplib0.Sexp.List [ f x ]

  let result fa fe = function
    | Ok x -> Sexplib0.Sexp.List [ Atom "Ok"; fa x ]
    | Error e -> Sexplib0.Sexp.List [ Atom "Error"; fe e ]

  let tuple l = Sexplib0.Sexp.List l
  let of_show show v = Sexplib0.Sexp.Atom (show v)
  let opaque ty _ = Sexplib0.Sexp.Atom ("<opaque:" ^ ty ^ ">")
  let to_string s = Sexplib0.Sexp.to_string_hum s
end

module Seq = struct
  let take n s = Stdlib.Seq.take (if n < 0 then 0 else n) s
end

module Gen = struct
  let half n = if n >= 0 then n / 2 else 0

  let int_range lo hi =
    check "Gen.int_range: low > high" (lo <= hi);
    QCheck2.Gen.int_range lo hi

  let oneof gs =
    check "Gen.oneof: empty list" (gs <> []);
    QCheck2.Gen.oneof gs

  let oneof_list xs =
    check "Gen.oneof_list: empty list" (xs <> []);
    QCheck2.Gen.oneof_list xs

  let option g = QCheck2.Gen.option g

  (* Default sizes are small (QCheck2's small_nat: 0..99), see spec 05 §2. *)
  let list g = QCheck2.Gen.list_size QCheck2.Gen.nat_small g
  let string = QCheck2.Gen.string_size QCheck2.Gen.nat_small
  let string_size size = QCheck2.Gen.string_size size

  (* k in 0..min 4 n elements, each generated with fuel n/(k+1): total size stays O(n) *)
  let list_sized elem n =
    let n = if n < 0 then 0 else n in
    QCheck2.Gen.bind (QCheck2.Gen.int_range 0 (min 4 n)) (fun k -> QCheck2.Gen.list_size (QCheck2.Gen.return k) (elem (n / (k + 1))))

  (* Up to 100 draws of [g]'s tree until the root satisfies [f]; the shrinks are [g]'s, pruned to
     those satisfying [f]. Exhaustion happens only while generating, never while shrinking, so a
     failing property keeps its counterexample. *)
  let such_that f g =
    let rec pick st n =
      if n = 0 then (
        check "Gen.such-that: predicate rejected 100 values in a row" false;
        assert false)
      else
        let t = QCheck2.Gen.generate_tree ~rand:st g in
        if f (QCheck2.Tree.root t) then t else pick st (n - 1)
    in
    let shrink t = Stdlib.Seq.filter (fun c -> f (QCheck2.Tree.root c)) (QCheck2.Tree.children t) in
    QCheck2.Gen.map QCheck2.Tree.root (QCheck2.Gen.make_primitive ~gen:(fun st -> pick st 100) ~shrink)
end

(* Test registry and runner (05 §1, 10 §3). Tests register at module initialisation; [run]
   forks one child per test so a hang, crash or abort is contained and reported. Never raises. *)
module Test = struct
  type kind = Unit of (unit -> bool) | Prop of (int -> int -> status_t)
  and status_t = St_pass | St_fail of string option * string option

  type status = Pass | Fail of { counterexample : string option; diagnostic : string option } | Timeout
  type result = { name : string; status : status; seed : int option }

  (* A property is stored as a closure [cases -> seed -> outcome], run inside the child. *)
  let registered : (string * kind) list ref = ref []

  let add_unit name f = registered := (name, Unit f) :: !registered

  (* an abort (todo, a failed runtime check) reads as its own message *)
  let exn_diag = function Aborted m -> m | e -> "exception: " ^ Printexc.to_string e

  let add_property name gen printer prop =
    let show v = Sexp_of.to_string (printer v) in
    let check cases seed =
      let cell = QCheck2.Test.make_cell ~count:cases ~name ~print:show gen prop in
      let res = QCheck2.Test.check_cell ~rand:(Random.State.make [| seed |]) cell in
      match QCheck2.TestResult.get_state res with
      | QCheck2.TestResult.Success -> St_pass
      | QCheck2.TestResult.Failed { instances = c :: _ } -> St_fail (Some (show c.QCheck2.TestResult.instance), None)
      | QCheck2.TestResult.Failed { instances = [] } -> St_fail (None, None)
      | QCheck2.TestResult.Failed_other { msg } -> St_fail (None, Some (match !last_abort with Some m -> m | None -> msg))
      | QCheck2.TestResult.Error { instance; exn; _ } ->
          St_fail (Some (show instance.QCheck2.TestResult.instance), Some (exn_diag exn))
    in
    registered := (name, Prop check) :: !registered

  let units () =
    Stdlib.List.rev !registered
    |> Stdlib.List.filter_map (fun (n, k) -> match k with Unit f -> Some (n, f) | Prop _ -> None)

  let reset () = registered := []

  let contains hay needle =
    let n = Stdlib.String.length needle and h = Stdlib.String.length hay in
    let rec go i = i + n <= h && (Stdlib.String.sub hay i n = needle || go (i + 1)) in
    go 0

  (* Child side: compute the outcome, marshal it to [fd], leave via [Stdlib.exit]. *)
  let child fd kind cases seed =
    in_test_child := true;
    let out =
      match kind with
      | Unit f -> (
          match f () with
          | true -> St_pass
          | false -> St_fail (None, None)
          | exception e -> St_fail (None, Some (exn_diag e)))
      | Prop p -> ( try p cases seed with e -> St_fail (None, Some (exn_diag e)))
    in
    (try
       let oc = Unix.out_channel_of_descr fd in
       Marshal.to_channel oc out [];
       flush oc
     with _ -> ());
    Stdlib.exit 0

  let fail_diag d = Fail { counterexample = None; diagnostic = Some d }

  (* Parent side: read the child's marshalled outcome until EOF or the deadline. *)
  let run_one kind cases seed timeout =
    flush stdout;
    flush stderr;
    match Unix.pipe () with
    | exception e -> fail_diag ("pipe: " ^ Printexc.to_string e)
    | rd, wr -> (
        match Unix.fork () with
        | exception e ->
            Unix.close rd;
            Unix.close wr;
            fail_diag ("fork: " ^ Printexc.to_string e)
        | 0 ->
            Unix.close rd;
            child wr kind cases seed
        | pid ->
            Unix.close wr;
            let deadline = Unix.gettimeofday () +. timeout in
            let buf = Buffer.create 256 and chunk = Bytes.create 4096 in
            let rec loop () =
              let left = deadline -. Unix.gettimeofday () in
              if left <= 0. then `Timeout
              else
                match Unix.select [ rd ] [] [] left with
                | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
                | [], _, _ -> `Timeout
                | _ -> (
                    match Unix.read rd chunk 0 (Bytes.length chunk) with
                    | 0 -> `Eof
                    | n ->
                        Buffer.add_subbytes buf chunk 0 n;
                        loop ()
                    | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
                    | exception _ -> `Eof)
            in
            let outcome = loop () in
            Unix.close rd;
            let reap () = try snd (Unix.waitpid [] pid) with _ -> Unix.WEXITED 0 in
            (match outcome with
            | `Timeout ->
                (try Unix.kill pid Sys.sigkill with _ -> ());
                ignore (reap ());
                Timeout
            | `Eof -> (
                let code = reap () in
                let s = Buffer.contents buf in
                if Stdlib.String.length s > 0 then
                  match (Marshal.from_string s 0 : status_t) with
                  | St_pass -> Pass
                  | St_fail (counterexample, diagnostic) -> Fail { counterexample; diagnostic }
                  | exception _ -> fail_diag "unreadable result from test process"
                else
                  match code with
                  | Unix.WEXITED n -> fail_diag (Printf.sprintf "exited with code %d" n)
                  | Unix.WSIGNALED n | Unix.WSTOPPED n -> fail_diag (Printf.sprintf "killed by signal %d" n))))

  let run ?filter ?(cases = 100) ?seed ?(timeout = 10.0) () =
    let seed = match seed with Some s -> s | None -> Random.State.bits (Random.State.make_self_init ()) in
    Stdlib.List.rev !registered
    |> Stdlib.List.filter (fun (n, _) -> match filter with None -> true | Some f -> contains n f)
    |> Stdlib.List.map (fun (name, kind) ->
           let status = run_one kind cases seed timeout in
           { name; status; seed = (match kind with Prop _ -> Some seed | Unit _ -> None) })

  let usage () =
    prerr_endline "usage: [--filter S] [--cases N] [--seed N] [--timeout SECS] [--format json|text]";
    Stdlib.exit 2

  let main () =
    (* the test mark crosses processes and runtime copies. Every forked child, and every
       process a test-io starts, inherits it; [Deploy.marked] reads it. It can only restrict. *)
    Unix.putenv "NL_TEST_CHILD" "1";
    let filter = ref None and cases = ref None and seed = ref None and timeout = ref None and fmt = ref "json" in
    let int_of s = match int_of_string_opt s with Some n -> n | None -> usage () in
    let rec parse = function
      | [] -> ()
      | "--filter" :: v :: r -> filter := Some v; parse r
      | "--cases" :: v :: r -> cases := Some (int_of v); parse r
      | "--seed" :: v :: r -> seed := Some (int_of v); parse r
      | "--timeout" :: v :: r -> (match float_of_string_opt v with Some t -> timeout := Some t | None -> usage ()); parse r
      | "--format" :: ("json" | "text" as v) :: r -> fmt := v; parse r
      | _ -> usage ()
    in
    parse (Stdlib.List.tl (Stdlib.Array.to_list Sys.argv));
    let run_seed =
      match !seed with Some s -> s | None -> Random.State.bits (Random.State.make_self_init ())
    in
    let rs = run ?filter:!filter ?cases:!cases ~seed:run_seed ?timeout:!timeout () in
    let count p = Stdlib.List.length (Stdlib.List.filter p rs) in
    let passed = count (fun r -> r.status = Pass) in
    let timeouts = count (fun r -> r.status = Timeout) in
    let total = Stdlib.List.length rs in
    let failed = total - passed - timeouts in
    let ok = failed = 0 && timeouts = 0 in
    let opt k = function Some v -> [ (k, `String v) ] | None -> [] in
    let print_json r =
      let base = [ ("test", `String r.name) ] in
      let fields =
        match r.status with
        | Pass -> [ ("status", `String "pass") ]
        | Timeout -> [ ("status", `String "timeout") ]
        | Fail { counterexample; diagnostic } ->
            (("status", `String "fail") :: opt "counterexample" counterexample)
            @ opt "diagnostic" diagnostic
            @ (match r.seed with Some s -> [ ("seed", `Int s) ] | None -> [])
      in
      print_endline (Yojson.Safe.to_string (`Assoc (base @ fields)))
    in
    let print_text r =
      match r.status with
      | Pass -> Printf.printf "PASS %s\n" r.name
      | Timeout -> Printf.printf "TIMEOUT %s\n" r.name
      | Fail { counterexample; diagnostic } ->
          Printf.printf "FAIL %s\n" r.name;
          Stdlib.Option.iter (Printf.printf "  counterexample: %s\n") counterexample;
          Stdlib.Option.iter (Printf.printf "  diagnostic: %s\n") diagnostic
    in
    if !fmt = "text" then begin
      Stdlib.List.iter print_text rs;
      Printf.printf "%d tests, %d failed, %d timed out (seed %d)\n" total failed timeouts run_seed
    end
    else begin
      Stdlib.List.iter print_json rs;
      print_endline
        (Yojson.Safe.to_string
           (`Assoc
             [ ( "summary",
                 `Assoc
                   [ ("tests", `Int total); ("passed", `Int passed); ("failed", `Int failed);
                     ("timeouts", `Int timeouts); ("seed", `Int run_seed); ("ok", `Bool ok) ] ) ]))
    end;
    flush stdout;
    Stdlib.exit (if ok then 0 else 1)
end

module Float = struct
  let to_fixed n x = Printf.sprintf "%.*f" n x

  let round x =
    let pos a = let f = Stdlib.floor a in if a -. f >= 0.5 then f +. 1. else f in
    if x < 0. then -.(pos (-.x)) else pos x

  let to_string x = if x = 0. && 1. /. x < 0. then "-0." else Stdlib.string_of_float x

  let of_string_opt s =
    let t = Stdlib.String.concat "" (Stdlib.String.split_on_char '_' s) in
    let n = Stdlib.String.length t in
    let sub i j = Stdlib.String.sub t i (j - i) in
    let rec skip p i = if i < n && p (Stdlib.String.get t i) then skip p (i + 1) else i in
    let space c = c = ' ' || c = '\t' || c = '\n' || c = '\011' || c = '\012' || c = '\r' in
    let dec c = c >= '0' && c <= '9' in
    let hex c = dec c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F') in
    let alnum c = hex c || (c >= 'g' && c <= 'z') || (c >= 'G' && c <= 'Z') in
    let at i c = i < n && Stdlib.Char.lowercase_ascii (Stdlib.String.get t i) = c in
    let sign i = if i < n && (Stdlib.String.get t i = '+' || Stdlib.String.get t i = '-') then i + 1 else i in
    let b = skip space 0 in
    let m = sign b in
    let head = sub b m in
    let word = Stdlib.String.lowercase_ascii (sub m n) in
    let number pre d e ws i =
      let j = skip d i in
      let k = if at j '.' then skip d (j + 1) else j in
      let frac = if k > j then sub (j + 1) k else "" in
      let mant = (if j > i then sub i j else "0") ^ if frac = "" then "" else "." ^ frac in
      if j = i && frac = "" then None
      else if k = n then Some (head ^ pre ^ mant ^ if e = 'p' then "p0" else "")
      else if at k e then
        let x = if ws then skip space (k + 1) else k + 1 in
        let y = skip dec (sign x) in
        if y > sign x && y = n then Some (head ^ pre ^ mant ^ Stdlib.String.make 1 e ^ sub x y) else None
      else None
    in
    let canon =
      if word = "nan" || word = "inf" || word = "infinity" then Some (head ^ word)
      else if n - m >= 5 && Stdlib.String.sub word 0 4 = "nan(" && Stdlib.String.get t (n - 1) = ')' && skip alnum (m + 4) = n - 1 then
        Some (head ^ "nan")
      else if at m '0' && at (m + 1) 'x' then number "0x" hex 'p' (b = 0) (m + 2)
      else number "" dec 'e' false m
    in
    match canon with Some c -> Stdlib.float_of_string_opt c | None -> None
end

(* JSON writer: Stdlib-only, so it is tabled for module mode and melange. Strings per
   RFC 8259 (quote, backslash, the short escapes, \u00XX for the other bytes below 0x20; every other byte as is);
   a float in its shortest round-tripping %g form with ".0" on an integral one, NaN and the infinities an abort (as
   [div] by zero: nl has no exceptions, 03 §6.2); arrays and objects from already-written members, objects in the
   given order; -0 is written as "-0.0" explicitly, the same text on both targets. To nl every result is the
   opaque fragment [Req.json-out], so members are only ever writer output; [to_text] is its one exit (identity). *)
module Json_write = struct
  let escape_into b s =
    Stdlib.String.iter
      (fun c ->
        match c with
        | '"' -> Stdlib.Buffer.add_string b "\\\""
        | '\\' -> Stdlib.Buffer.add_string b "\\\\"
        | '\n' -> Stdlib.Buffer.add_string b "\\n"
        | '\r' -> Stdlib.Buffer.add_string b "\\r"
        | '\t' -> Stdlib.Buffer.add_string b "\\t"
        | '\b' -> Stdlib.Buffer.add_string b "\\b"
        | '\012' -> Stdlib.Buffer.add_string b "\\f"
        | c when Stdlib.Char.code c < 0x20 -> Stdlib.Buffer.add_string b (Stdlib.Printf.sprintf "\\u%04x" (Stdlib.Char.code c))
        | c -> Stdlib.Buffer.add_char b c)
      s

  let string s =
    let b = Stdlib.Buffer.create (Stdlib.String.length s + 2) in
    Stdlib.Buffer.add_char b '"';
    escape_into b s;
    Stdlib.Buffer.add_char b '"';
    Stdlib.Buffer.contents b

  let int n = Stdlib.string_of_int n
  let bool x = if x then "true" else "false"
  let null = "null"

  let float x =
    if x <> x || x = Stdlib.infinity || x = Stdlib.neg_infinity then abort "nl: to-req-json: NaN or infinity in a float"
    else if x = 0.0 && 1.0 /. x < 0.0 then "-0.0"
    else
      let g p = Stdlib.Printf.sprintf "%.*g" p x in
      let s = if Stdlib.float_of_string (g 15) = x then g 15 else if Stdlib.float_of_string (g 16) = x then g 16 else g 17 in
      if Stdlib.String.for_all (fun c -> c = '-' || (c >= '0' && c <= '9')) s then s ^ ".0" else s

  let array items =
    let b = Stdlib.Buffer.create 64 in
    Stdlib.Buffer.add_char b '[';
    Stdlib.List.iteri (fun i s -> if i > 0 then Stdlib.Buffer.add_char b ','; Stdlib.Buffer.add_string b s) items;
    Stdlib.Buffer.add_char b ']';
    Stdlib.Buffer.contents b

  let obj kvs =
    let b = Stdlib.Buffer.create 64 in
    Stdlib.Buffer.add_char b '{';
    Stdlib.List.iteri
      (fun i (k, v) ->
        if i > 0 then Stdlib.Buffer.add_char b ',';
        Stdlib.Buffer.add_char b '"';
        escape_into b k;
        Stdlib.Buffer.add_string b "\":";
        Stdlib.Buffer.add_string b v)
      kvs;
    Stdlib.Buffer.add_char b '}';
    Stdlib.Buffer.contents b

  let to_text (s : string) : string = s
end

module Req = struct
  let of_string (s : string) : string = s
  let unchecked (s : string) : string = s
  let length s = Stdlib.String.length s
  let equal (s : string) (t : string) = Stdlib.String.equal s t
  let starts_with s prefix = Stdlib.String.starts_with ~prefix s
  let ends_with s suffix = Stdlib.String.ends_with ~suffix s

  let contains s sub =
    let n = Stdlib.String.length s and m = Stdlib.String.length sub in
    let rec at i = i + m <= n && (Stdlib.String.sub s i m = sub || at (i + 1)) in
    at 0

  let contains_char s c = Stdlib.String.contains s c
  let index_opt s c = Stdlib.String.index_opt s c
  let rindex_opt s c = Stdlib.String.rindex_opt s c

  let sub_opt s pos len =
    let n = Stdlib.String.length s in
    if pos >= 0 && pos <= n && len >= 0 && len <= n - pos then Some (Stdlib.String.sub s pos len)
    else None

  let split c s = Stdlib.String.split_on_char c s
  let trim s = Stdlib.String.trim s
  let lowercase s = Stdlib.String.lowercase_ascii s
  let uppercase s = Stdlib.String.uppercase_ascii s
  let append (a : string) (b : string) = a ^ b
  let all_bytes f s = Stdlib.String.for_all f s

  let segment_opt s =
    let ok c = c <> '/' && c <> '\\' && c >= ' ' && c <> '\127' in
    if s <> "" && Stdlib.String.get s (0) <> '.' && all_bytes ok s then Some s else None

  let path_opt s =
    let ok c = c >= ' ' && c <> '\127' && c <> '\\' in
    if (s = "" || Stdlib.String.get s (0) = '/') && all_bytes ok s
       && not (Stdlib.List.mem ".." (Stdlib.String.split_on_char '/' s))
    then Some s
    else None

  let header_value_opt s =
    let ok c = c = '\t' || (c >= ' ' && c <> '\127') in
    if all_bytes ok s then Some s else None

  let slug_opt s =
    let n = Stdlib.String.length s in
    let ok c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-' in
    if n >= 1 && n <= 128 && all_bytes ok s then Some s else None

  let to_int_opt s =
    let n = Stdlib.String.length s in
    let start = if n > 0 && Stdlib.String.get s (0) = '-' then 1 else 0 in
    let digit c = c >= '0' && c <= '9' in
    if n > start && all_bytes digit (Stdlib.String.sub s start (n - start)) then int_of_string_opt s
    else None

  let to_bool_opt s = if s = "true" then Some true else if s = "false" then Some false else None
  let one_of_opt s l = Stdlib.List.find_opt (fun (x : string) -> Stdlib.String.equal x s) l
  let equal_text (a : string) (b : string) = Stdlib.String.equal a b
  let compare_text (a : string) (b : string) = Stdlib.String.compare a b
  let hash_fold_text st (x : string) = ((st * 31) + Stdlib.Hashtbl.hash (Stdlib.Hashtbl.hash x)) land max_int
  let text_to_sql (s : string) : string option = Some s
end

(* Req.json: a JSON tree parsed from request text, viewed with its
   strings as request text. Needs yojson, so module mode does not inline it (like Json). *)
module Req_json = struct
  type t = Yojson.Safe.t

  type view =
    | Null
    | Bool of bool
    | Int of int
    | Float of float
    | String of string
    | List of t list
    | Assoc of (string * t) list

  (* the deepest nesting [json_opt] parses. Yojson's reader and the walks over a tree recurse once per
     level, so a 1 MiB body of [[] would grow a connection fiber's stack to hundreds of MB *)
  let max_depth = 512

  (* a linear pre-scan over every way Yojson's reader nests: outside string literals (a
     backslash escapes the next byte inside one), [[] [{] [(] [<] open a level and []] [}] [)] [>] close one. False
     when the depth exceeds [max_depth], when it goes below 0 (a closer with no opener), or on any [/] outside a
     string: strict JSON has none there, and refusing it means a [/* */] or [//] comment can never hide an opener or
     a quote from the scan, so comments are refused. Tuples and variants are refused after parsing anyway; strict
     JSON never holds [(] [<] [)] [>] outside a string, so counting them only refuses earlier *)
  let depth_ok (s : string) : bool =
    let n = Stdlib.String.length s in
    let rec go i d in_str =
      if i >= n then true
      else
        let c = Stdlib.String.unsafe_get s i in
        if in_str then if c = '\\' then go (i + 2) d true else go (i + 1) d (c <> '"')
        else
          match c with
          | '"' -> go (i + 1) d true
          | '[' | '{' | '(' | '<' -> d < max_depth && go (i + 1) (d + 1) false
          | ']' | '}' | ')' | '>' -> d > 0 && go (i + 1) (d - 1) false
          | '/' -> false
          | _ -> go (i + 1) d false
    in
    go 0 0 false

  (* only the parser's own errors: [from_string] reports every malformed input as [Json_error] (it
     turns its internal [End_of_input] into one; caught too, defensively). Nesting deeper than [max_depth] is refused
     before parsing. A [Stack_overflow] or [Out_of_memory] that still escapes ends the process outside a Web handler;
     inside one the server answers it 500 like any handler exception (03 §6.2) *)
  let json_opt (s : string) : t option =
    if not (depth_ok s) then None
    else
    (* strict JSON: Yojson's extensions NaN/Infinity, tuples and variants are
       refused, so a parsed tree is one the browser's JSON.parse also reads and `json-of-tree` writes back without
       aborting (comments never reach the parser: [depth_ok] refuses any [/] outside a string) *)
    let rec strict (j : t) =
      match j with
      | `Float x -> x = x && x <> Stdlib.infinity && x <> Stdlib.neg_infinity
      | `Tuple _ | `Variant _ -> false
      | `List l -> Stdlib.List.for_all strict l
      | `Assoc l -> Stdlib.List.for_all (fun (_, v) -> strict v) l
      | `Null | `Bool _ | `Int _ | `Intlit _ | `String _ -> true
    in
    match Yojson.Safe.from_string s with
    | j -> if strict j then Some j else None
    | exception (Yojson.Json_error _ | Yojson.End_of_input) -> None

  let view (j : t) : view =
    match j with
    | `Int n -> Int n
    | `Intlit s -> (match int_of_string_opt s with Some n -> Int n | None -> String s)
    | `Float x -> Float x
    | `String s -> String s
    | `Bool b -> Bool b
    | `Null -> Null
    | `List l -> List l
    | `Tuple l -> List l
    | `Variant (n, None) -> List [ `String n ]
    | `Variant (n, Some v) -> List [ `String n; v ]
    | `Assoc l -> Assoc l

  let member_opt (k : string) (l : (string * t) list) : t option = Stdlib.List.assoc_opt k l
  let to_text (j : t) : string = Yojson.Safe.to_string j

  (* `Req.json-of-tree`: the tree as strict JSON through Json_write (an `Intlit` is the digits it was read from;
     a tuple or variant, never built by [json_opt], is written as its [view] list) *)
  let rec to_out (j : t) : string =
    match j with
    | `Null -> Json_write.null
    | `Bool b -> Json_write.bool b
    | `Int n -> Json_write.int n
    | `Intlit s -> s
    | `Float x -> Json_write.float x
    | `String s -> Json_write.string s
    | `List l | `Tuple l -> Json_write.array (Stdlib.List.map to_out l)
    | `Variant (n, None) -> Json_write.array [ Json_write.string n ]
    | `Variant (n, Some v) -> Json_write.array [ Json_write.string n; to_out v ]
    | `Assoc l -> Json_write.obj (Stdlib.List.map (fun (k, v) -> (k, to_out v)) l)
end

module Html = struct
  let raw (s : string) : string = s

  let text s =
    let b = Stdlib.Buffer.create (Stdlib.String.length s + 16) in
    Stdlib.String.iter
      (fun c ->
        match c with
        | '&' -> Stdlib.Buffer.add_string b "&amp;"
        | '<' -> Stdlib.Buffer.add_string b "&lt;"
        | '>' -> Stdlib.Buffer.add_string b "&gt;"
        | '"' -> Stdlib.Buffer.add_string b "&quot;"
        | '\'' -> Stdlib.Buffer.add_string b "&#39;"
        | '/' -> Stdlib.Buffer.add_string b "&#47;"
        | c when Stdlib.Char.code c < 0x20 || Stdlib.Char.code c = 0x7f ->
            Stdlib.Buffer.add_string b "&#";
            Stdlib.Buffer.add_string b (Stdlib.string_of_int (Stdlib.Char.code c));
            Stdlib.Buffer.add_char b ';'
        | c -> Stdlib.Buffer.add_char b c)
      s;
    Stdlib.Buffer.contents b

  let of_req s = text s
  let concat l = Stdlib.String.concat "" l
  let empty = ""
  let to_string (s : string) : string = s
  let pp_t f (x : string) = Format.fprintf f "%S" x
  let equal_t (a : string) (b : string) = Stdlib.String.equal a b
  let compare_t (a : string) (b : string) = Stdlib.String.compare a b
  let hash_fold_t st (x : string) = ((st * 31) + Stdlib.Hashtbl.hash (Stdlib.Hashtbl.hash x)) land max_int
end

module Url = struct
  let of_string_opt s =
    let n = Stdlib.String.length s in
    let clean c = c >= ' ' && c <> '\127' && c <> ' ' && c <> '"' && c <> '<' && c <> '>' && c <> '\\' in
    let host_at p = n > p && Stdlib.String.get s (p) <> '/' && Stdlib.String.get s (p) <> '?' && Stdlib.String.get s (p) <> '#' in
    let shape =
      if Stdlib.String.starts_with ~prefix:"https://" s then host_at 8
      else if Stdlib.String.starts_with ~prefix:"http://" s then host_at 7
      else n >= 1 && Stdlib.String.get s (0) = '/' && (n = 1 || Stdlib.String.get s (1) <> '/')
    in
    if shape && Stdlib.String.for_all clean s then Some s else None

  let of_req_opt s = of_string_opt s

  let percent_encode s =
    let hex = "0123456789ABCDEF" in
    let b = Stdlib.Buffer.create (Stdlib.String.length s * 3) in
    Stdlib.String.iter
      (fun c ->
        match c with
        | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' -> Stdlib.Buffer.add_char b c
        | c ->
            Stdlib.Buffer.add_char b '%';
            Stdlib.Buffer.add_char b (Stdlib.String.get hex (Stdlib.Char.code c lsr 4));
            Stdlib.Buffer.add_char b (Stdlib.String.get hex (Stdlib.Char.code c land 15)))
      s;
    Stdlib.Buffer.contents b

  let with_param u k v =
    let i = match Stdlib.String.index_opt u '#' with Some i -> i | None -> Stdlib.String.length u in
    let base = Stdlib.String.sub u 0 i and frag = Stdlib.String.sub u i (Stdlib.String.length u - i) in
    base ^ (if Stdlib.String.contains base '?' then "&" else "?") ^ percent_encode k ^ "=" ^ percent_encode v ^ frag

  let to_string (s : string) : string = s
  let pp_t f (x : string) = Format.fprintf f "%S" x
  let equal_t (a : string) (b : string) = Stdlib.String.equal a b
  let compare_t (a : string) (b : string) = Stdlib.String.compare a b
  let hash_fold_t st (x : string) = ((st * 31) + Stdlib.Hashtbl.hash (Stdlib.Hashtbl.hash x)) land max_int
end

module Secret = struct
  let of_string (s : string) : string = s
  let of_env_opt name = Stdlib.Sys.getenv_opt name
  let length s = Stdlib.String.length s
  let reveal (s : string) : string = s

  let equal a b =
    let la = Stdlib.String.length a and lb = Stdlib.String.length b in
    let n = if la > lb then la else lb in
    let d = ref (la lxor lb) in
    for i = 0 to n - 1 do
      let x = if i < la then Stdlib.Char.code (Stdlib.String.get a i) else 0 in
      let y = if i < lb then Stdlib.Char.code (Stdlib.String.get b i) else 0 in
      d := !d lor (x lxor y)
    done;
    !d = 0
end

module Decimal = struct
  let pow10 n =
    let r = ref 1 in
    for _ = 1 to n do r := !r * 10 done;
    !r

  (* the scaled value is compared before it is formed, so it never wraps at the target's
     width ([!ip * p] cannot: the digit loop keeps [!ip <= bound / p]); a negative amount is built below zero,
     so [lo = min_int] is reachable; there [-lo] wraps to min_int and [bound] is [hi], harmless since each sign
     is checked against its own limit below *)
  let parse ~scale ~lo ~hi s =
    let n = Stdlib.String.length s in
    let neg = n > 0 && Stdlib.String.get s 0 = '-' in
    let start = if neg then 1 else 0 in
    let digit c = c >= '0' && c <= '9' in
    let p = pow10 scale in
    let bound = Stdlib.max hi (-lo) in
    if neg && lo >= 0 then None
    else
      let i = ref start and ip = ref 0 and ok = ref true in
      while !ok && !i < n && digit (Stdlib.String.get s !i) do
        ip := (!ip * 10) + (Stdlib.Char.code (Stdlib.String.get s !i) - 48);
        if !ip > bound / p then ok := false;
        incr i
      done;
      if (not !ok) && !i < n && digit (Stdlib.String.get s !i) then None
      else if !i = start then None
      else begin
        let frac =
          if !i = n then Some 0
          else if Stdlib.String.get s !i <> '.' then None
          else begin
            let digits = n - !i - 1 in
            if digits < 1 || digits > scale then None
            else begin
              let f = ref 0 and good = ref true in
              for j = !i + 1 to n - 1 do
                let c = Stdlib.String.get s j in
                if digit c then f := (!f * 10) + (Stdlib.Char.code c - 48) else good := false
              done;
              if !good then Some (!f * pow10 (scale - digits)) else None
            end
          end
        in
        match frac with
        | None -> None
        | Some f ->
            if not !ok then None
            else
              let w = !ip * p in
              if neg then (if -w >= lo + f && -w - f <= hi then Some (-w - f) else None)
              else if w <= hi - f && w + f >= lo then Some (w + f)
              else None
      end

  (* never negates [v]: the sign, then the magnitudes of quotient and remainder, so [min_int] prints *)
  let format v scale =
    if scale = 0 then string_of_int v
    else
      let p = pow10 scale in
      let sign = if v < 0 then "-" else "" in
      let f = string_of_int (Stdlib.abs (v mod p)) in
      sign ^ string_of_int (Stdlib.abs (v / p)) ^ "." ^ Stdlib.String.make (scale - Stdlib.String.length f) '0' ^ f

  let div_floor a n =
    if n <= 0 then invalid_arg "Decimal.div_floor: divisor must be positive";
    let q = a / n in
    if a mod n < 0 then q - 1 else q

  let div_ceil a n =
    if n <= 0 then invalid_arg "Decimal.div_ceil: divisor must be positive";
    let q = a / n in
    if a mod n > 0 then q + 1 else q

  (* floor(a*b/s) exactly: the split product computed with 63-bit wraparound, so
     the result is known mod 2^63; a float estimate of a*b/s (error far below 2^62) decides whether
     the true quotient equals the wrapped one, i.e. whether it fits. Under melange (32-bit int) the
     inline table's mel variant computes a*b exactly in Int64 instead. *)
  let mul_div_floor a b s =
    if s <= 0 || s > 1_000_000_000 then invalid_arg "Decimal.mul_div_floor: scale out of range";
    let a1 = div_floor a s and b1 = div_floor b s in
    let a0 = a - (a1 * s) and b0 = b - (b1 * s) in
    let w = (a1 * b1 * s) + (a1 * b0) + (a0 * b1) + div_floor (a0 * b0) s in
    let fl = float_of_int a *. float_of_int b /. float_of_int s in
    if Stdlib.Float.abs fl > 4.7e18 then None
    else if Stdlib.Float.abs (fl -. float_of_int w) < 4.0e18 then Some w
    else None

  let impossible () = invalid_arg "Decimal: impossible overflow"
  let mul_bp a b = match mul_div_floor a b 10000 with Some r -> r | None -> impossible ()
  let mul_bp_ticks = mul_bp
  let notional q p = match mul_div_floor q p 100_000_000 with Some r -> r | None -> impossible ()
  let pnl_of_cents c = c
  let cents_of_pnl_opt p = if p < 0 then None else Some p

  (* the SQL hooks: a numeric column of scale [scale] prints exactly that many fraction
     digits, so any other count is refused; NULL is an error ([option] fields never reach a hook) *)
  let of_sql scale parse (v : string option) =
    match v with
    | None -> Error "null"
    | Some s -> (
        let digits = match Stdlib.String.index_opt s '.' with Some i -> Stdlib.String.length s - i - 1 | None -> 0 in
        match parse s with
        | Some x when digits = scale -> Ok x
        | _ -> Error (Stdlib.Printf.sprintf "expected a decimal with %d fraction digits" scale))

  (* exact expansion of a %g exponent form ("1e-05", "-1.5e+02") into plain decimal digits; never rounds *)
  let expand_exp s =
    match Stdlib.String.index_opt s 'e' with
    | None -> s
    | Some k -> (
        let mant = Stdlib.String.sub s 0 k in
        match int_of_string_opt (Stdlib.String.sub s (k + 1) (Stdlib.String.length s - k - 1)) with
        | None -> s
        | Some ex ->
            let neg = Stdlib.String.length mant > 0 && Stdlib.String.get mant 0 = '-' in
            let mant = if neg then Stdlib.String.sub mant 1 (Stdlib.String.length mant - 1) else mant in
            let ip, fp =
              match Stdlib.String.index_opt mant '.' with
              | None -> (mant, "")
              | Some d -> (Stdlib.String.sub mant 0 d, Stdlib.String.sub mant (d + 1) (Stdlib.String.length mant - d - 1))
            in
            let digits = ip ^ fp in
            let nd = Stdlib.String.length digits in
            let pos = Stdlib.String.length ip + ex in
            let body =
              if pos <= 0 then "0." ^ Stdlib.String.make (-pos) '0' ^ digits
              else if pos >= nd then digits ^ Stdlib.String.make (pos - nd) '0'
              else Stdlib.String.sub digits 0 pos ^ "." ^ Stdlib.String.sub digits pos (nd - pos)
            in
            if neg then "-" ^ body else body)

  let decode_float f =
    let f = if f = 0.0 then 0.0 else f in
    if Stdlib.Float.is_nan f || Stdlib.Float.abs f = infinity then None
    else
      let rec go = function
        | [] -> None
        | fmt :: rest ->
            let s = Stdlib.Printf.sprintf fmt f in
            if float_of_string s = f then Some (expand_exp s) else go rest
      in
      go [ "%.15g"; "%.16g"; "%.17g" ]

  let err scale = Error (Stdlib.Printf.sprintf "expected a decimal with at most %d fraction digits" scale)

  let of_json scale lo hi (j : Yojson.Safe.t) =
    let via s = match parse ~scale ~lo ~hi s with Some v -> Ok v | None -> err scale in
    match j with
    | `String s -> via s
    | `Intlit s -> via s
    | `Int n ->
        let p = pow10 scale in
        (* when lo = min_int, -lo wraps to min_int and bound is hi; harmless: v is range-checked after *)
        let bound = Stdlib.max hi (-lo) in
        if n > bound / p || n < -(bound / p) then err scale
        else
          let v = n * p in
          if v >= lo && v <= hi then Ok v else err scale
    | `Float f -> (match decode_float f with Some s -> via s | None -> err scale)
    | _ -> err scale

  (* Req.json: a request body decimal is a string through the strict parser or an
     integer literal (whole units); a JSON float is refused, unlike [of_json] *)
  let of_req_json scale dec (j : Yojson.Safe.t) =
    match j with `String _ | `Int _ | `Intlit _ -> dec j | _ -> err scale

  let of_sexp scale lo hi = function
    | Sexplib0.Sexp.Atom s -> (match parse ~scale ~lo ~hi s with Some v -> Ok v | None -> err scale)
    | _ -> err scale

  let parse_cents = parse ~scale:2 ~lo:0 ~hi:1_000_000_000_000_000
  let to_string_cents v = format v 2
  let pp_cents f v = Format.fprintf f "%s" (format v 2)
  let equal_cents (a : int) (b : int) = Stdlib.Int.equal a b
  let compare_cents (a : int) (b : int) = Stdlib.Int.compare a b
  let hash_fold_cents st (x : int) = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int
  let cents_to_sql v = Some (format v 2)
  let cents_of_sql v = of_sql 2 parse_cents v
  let cents_to_req_json v = Json_write.string (format v 2)
  let cents_to_yojson v : Yojson.Safe.t = `String (format v 2)
  let cents_of_yojson j = of_json 2 0 1_000_000_000_000_000 j
  let cents_of_yojson_row j = match cents_of_yojson j with Ok v -> Ok v | Error m -> Error (`Json_error m)
  let cents_of_req_json j = match of_req_json 2 cents_of_yojson j with Ok v -> Ok v | Error m -> Error (`Json_error m)
  let cents_to_sexp v = Sexplib0.Sexp.Atom (format v 2)
  let cents_of_sexp s = of_sexp 2 0 1_000_000_000_000_000 s
  let cents_of_sexp_row s = match cents_of_sexp s with Ok v -> Ok v | Error m -> Error (`Sexp_error m)
  let gen_cents = Gen.int_range 0 1_000_000_000_000_000

  let parse_pnl = parse ~scale:2 ~lo:(-1_000_000_000_000_000) ~hi:1_000_000_000_000_000
  let to_string_pnl v = format v 2
  let pp_pnl f v = Format.fprintf f "%s" (format v 2)
  let equal_pnl (a : int) (b : int) = Stdlib.Int.equal a b
  let compare_pnl (a : int) (b : int) = Stdlib.Int.compare a b
  let hash_fold_pnl st (x : int) = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int
  let pnl_to_sql v = Some (format v 2)
  let pnl_of_sql v = of_sql 2 parse_pnl v
  let pnl_to_req_json v = Json_write.string (format v 2)
  let pnl_to_yojson v : Yojson.Safe.t = `String (format v 2)
  let pnl_of_yojson j = of_json 2 (-1_000_000_000_000_000) 1_000_000_000_000_000 j
  let pnl_of_yojson_row j = match pnl_of_yojson j with Ok v -> Ok v | Error m -> Error (`Json_error m)
  let pnl_of_req_json j = match of_req_json 2 pnl_of_yojson j with Ok v -> Ok v | Error m -> Error (`Json_error m)
  let pnl_to_sexp v = Sexplib0.Sexp.Atom (format v 2)
  let pnl_of_sexp s = of_sexp 2 (-1_000_000_000_000_000) 1_000_000_000_000_000 s
  let pnl_of_sexp_row s = match pnl_of_sexp s with Ok v -> Ok v | Error m -> Error (`Sexp_error m)
  let gen_pnl = Gen.int_range (-1_000_000_000_000_000) 1_000_000_000_000_000

  let parse_ticks = parse ~scale:4 ~lo:0 ~hi:100_000_000_000
  let to_string_ticks v = format v 4
  let pp_ticks f v = Format.fprintf f "%s" (format v 4)
  let equal_ticks (a : int) (b : int) = Stdlib.Int.equal a b
  let compare_ticks (a : int) (b : int) = Stdlib.Int.compare a b
  let hash_fold_ticks st (x : int) = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int
  let ticks_to_sql v = Some (format v 4)
  let ticks_of_sql v = of_sql 4 parse_ticks v
  let ticks_to_req_json v = Json_write.string (format v 4)
  let ticks_to_yojson v : Yojson.Safe.t = `String (format v 4)
  let ticks_of_yojson j = of_json 4 0 100_000_000_000 j
  let ticks_of_yojson_row j = match ticks_of_yojson j with Ok v -> Ok v | Error m -> Error (`Json_error m)
  let ticks_of_req_json j = match of_req_json 4 ticks_of_yojson j with Ok v -> Ok v | Error m -> Error (`Json_error m)
  let ticks_to_sexp v = Sexplib0.Sexp.Atom (format v 4)
  let ticks_of_sexp s = of_sexp 4 0 100_000_000_000 s
  let ticks_of_sexp_row s = match ticks_of_sexp s with Ok v -> Ok v | Error m -> Error (`Sexp_error m)
  let gen_ticks = Gen.int_range 0 100_000_000_000

  let parse_micros = parse ~scale:6 ~lo:0 ~hi:1_000_000_000_000
  let to_string_micros v = format v 6
  let pp_micros f v = Format.fprintf f "%s" (format v 6)
  let equal_micros (a : int) (b : int) = Stdlib.Int.equal a b
  let compare_micros (a : int) (b : int) = Stdlib.Int.compare a b
  let hash_fold_micros st (x : int) = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int
  let micros_to_sql v = Some (format v 6)
  let micros_of_sql v = of_sql 6 parse_micros v
  let micros_to_req_json v = Json_write.string (format v 6)
  let micros_to_yojson v : Yojson.Safe.t = `String (format v 6)
  let micros_of_yojson j = of_json 6 0 1_000_000_000_000 j
  let micros_of_yojson_row j = match micros_of_yojson j with Ok v -> Ok v | Error m -> Error (`Json_error m)
  let micros_of_req_json j = match of_req_json 6 micros_of_yojson j with Ok v -> Ok v | Error m -> Error (`Json_error m)
  let micros_to_sexp v = Sexplib0.Sexp.Atom (format v 6)
  let micros_of_sexp s = of_sexp 6 0 1_000_000_000_000 s
  let micros_of_sexp_row s = match micros_of_sexp s with Ok v -> Ok v | Error m -> Error (`Sexp_error m)
  let gen_micros = Gen.int_range 0 1_000_000_000_000

  let parse_bp = parse ~scale:4 ~lo:(-1_000_000) ~hi:1_000_000
  let to_string_bp v = format v 4
  let pp_bp f v = Format.fprintf f "%s" (format v 4)
  let equal_bp (a : int) (b : int) = Stdlib.Int.equal a b
  let compare_bp (a : int) (b : int) = Stdlib.Int.compare a b
  let hash_fold_bp st (x : int) = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int
  let bp_to_sql v = Some (format v 4)
  let bp_of_sql v = of_sql 4 parse_bp v
  let bp_to_req_json v = Json_write.string (format v 4)
  let bp_to_yojson v : Yojson.Safe.t = `String (format v 4)
  let bp_of_yojson j = of_json 4 (-1_000_000) 1_000_000 j
  let bp_of_yojson_row j = match bp_of_yojson j with Ok v -> Ok v | Error m -> Error (`Json_error m)
  let bp_of_req_json j = match of_req_json 4 bp_of_yojson j with Ok v -> Ok v | Error m -> Error (`Json_error m)
  let bp_to_sexp v = Sexplib0.Sexp.Atom (format v 4)
  let bp_of_sexp s = of_sexp 4 (-1_000_000) 1_000_000 s
  let bp_of_sexp_row s = match bp_of_sexp s with Ok v -> Ok v | Error m -> Error (`Sexp_error m)
  let gen_bp = Gen.int_range (-1_000_000) 1_000_000
end

module Sha256 = struct
  let k =
    [| 0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l; 0x3956c25bl; 0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l;
       0xd807aa98l; 0x12835b01l; 0x243185bel; 0x550c7dc3l; 0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l; 0xc19bf174l;
       0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl; 0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal;
       0x983e5152l; 0xa831c66dl; 0xb00327c8l; 0xbf597fc7l; 0xc6e00bf3l; 0xd5a79147l; 0x06ca6351l; 0x14292967l;
       0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl; 0x53380d13l; 0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l;
       0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l; 0xd192e819l; 0xd6990624l; 0xf40e3585l; 0x106aa070l;
       0x19a4c116l; 0x1e376c08l; 0x2748774cl; 0x34b0bcb5l; 0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl; 0x682e6ff3l;
       0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l; 0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l |]

  (* lowercase hex of a string of any length, two digits a byte (Digest.to_hex too, since
     Stdlib.Digest.to_hex raises on anything but 16 bytes) *)
  let hex_of (s : string) : string =
    let digits = "0123456789abcdef" in
    Stdlib.String.init
      (2 * Stdlib.String.length s)
      (fun i ->
        let c = Stdlib.Char.code (Stdlib.String.get s (i / 2)) in
        Stdlib.String.get digits (if i mod 2 = 0 then c lsr 4 else c land 15))

  (* Over [int32], so a digest is the same under melange's 32-bit ints: the
     64-bit bit length [len * 8] is written as two 32-bit halves, exact for every [len]: the high half
     [len / 2^29] holds bits >= 32, the low half [(len mod 2^29) * 8] bits < 32. Under melange the [* 8] fits:
     [len mod 2^29 < 2^29], so the product is below 2^32 and its 32 bits are the low half (an int above 2^31
     wraps to the same bits, which [Int32.of_int] keeps). v.(0..7) holds
     a..h; each round shifts it down one place (h <- g, g <- f, f <- e, d <- c, c <- b, b <- a) and sets
     e <- d + t1, a <- t1 + t2; the 32 digest bytes are h.(0..7), each big-endian *)
  let raw (s : string) : string =
    let ( +% ) = Stdlib.Int32.add and ( ^% ) = Stdlib.Int32.logxor and ( &% ) = Stdlib.Int32.logand in
    let shr = Stdlib.Int32.shift_right_logical in
    let rotr x n = Stdlib.Int32.logor (shr x n) (Stdlib.Int32.shift_left x (32 - n)) in
    let len = Stdlib.String.length s in
    let padded = (len + 9 + 63) / 64 * 64 in
    let b = Stdlib.Bytes.make padded '\000' in
    Stdlib.Bytes.blit_string s 0 b 0 len;
    Stdlib.Bytes.set b len '\x80';
    let put_word o (x : int32) =
      for i = 0 to 3 do
        Stdlib.Bytes.set b (o + i) (Stdlib.Char.chr (Stdlib.Int32.to_int (shr x (24 - (8 * i))) land 0xFF))
      done
    in
    put_word (padded - 8) (Stdlib.Int32.of_int (len / 536870912));
    put_word (padded - 4) (Stdlib.Int32.of_int ((len mod 536870912) * 8));
    let get_word o =
      let byte j = Stdlib.Int32.of_int (Stdlib.Char.code (Stdlib.Bytes.get b (o + j))) in
      Stdlib.Int32.logor
        (Stdlib.Int32.logor (Stdlib.Int32.shift_left (byte 0) 24) (Stdlib.Int32.shift_left (byte 1) 16))
        (Stdlib.Int32.logor (Stdlib.Int32.shift_left (byte 2) 8) (byte 3))
    in
    let h = [| 0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al; 0x510e527fl; 0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l |] in
    let w = Stdlib.Array.make 64 0l in
    let v = Stdlib.Array.make 8 0l in
    for blk = 0 to (padded / 64) - 1 do
      for t = 0 to 15 do
        w.(t) <- get_word ((blk * 64) + (t * 4))
      done;
      for t = 16 to 63 do
        let x = w.(t - 15) and y = w.(t - 2) in
        let s0 = rotr x 7 ^% rotr x 18 ^% shr x 3 in
        let s1 = rotr y 17 ^% rotr y 19 ^% shr y 10 in
        w.(t) <- w.(t - 16) +% s0 +% w.(t - 7) +% s1
      done;
      Stdlib.Array.blit h 0 v 0 8;
      for t = 0 to 63 do
        let e = v.(4) and a = v.(0) in
        let ch = (e &% v.(5)) ^% (Stdlib.Int32.lognot e &% v.(6)) in
        let t1 = v.(7) +% (rotr e 6 ^% rotr e 11 ^% rotr e 25) +% ch +% k.(t) +% w.(t) in
        let maj = (a &% v.(1)) ^% (a &% v.(2)) ^% (v.(1) &% v.(2)) in
        let t2 = (rotr a 2 ^% rotr a 13 ^% rotr a 22) +% maj in
        v.(7) <- v.(6);
        v.(6) <- v.(5);
        v.(5) <- v.(4);
        v.(4) <- v.(3) +% t1;
        v.(3) <- v.(2);
        v.(2) <- v.(1);
        v.(1) <- v.(0);
        v.(0) <- t1 +% t2
      done;
      for i = 0 to 7 do
        h.(i) <- h.(i) +% v.(i)
      done
    done;
    let out = Stdlib.Bytes.create 32 in
    Stdlib.Array.iteri
      (fun i x ->
        for j = 0 to 3 do
          Stdlib.Bytes.set out ((4 * i) + j) (Stdlib.Char.chr (Stdlib.Int32.to_int (shr x (24 - (8 * j))) land 0xFF))
        done)
      h;
    Stdlib.Bytes.to_string out

  let hex (s : string) : string = hex_of (raw s)
end

module Sha512 = struct
  let k =
    [| 0x428a2f98d728ae22L; 0x7137449123ef65cdL; 0xb5c0fbcfec4d3b2fL; 0xe9b5dba58189dbbcL; 0x3956c25bf348b538L;
       0x59f111f1b605d019L; 0x923f82a4af194f9bL; 0xab1c5ed5da6d8118L; 0xd807aa98a3030242L; 0x12835b0145706fbeL;
       0x243185be4ee4b28cL; 0x550c7dc3d5ffb4e2L; 0x72be5d74f27b896fL; 0x80deb1fe3b1696b1L; 0x9bdc06a725c71235L;
       0xc19bf174cf692694L; 0xe49b69c19ef14ad2L; 0xefbe4786384f25e3L; 0x0fc19dc68b8cd5b5L; 0x240ca1cc77ac9c65L;
       0x2de92c6f592b0275L; 0x4a7484aa6ea6e483L; 0x5cb0a9dcbd41fbd4L; 0x76f988da831153b5L; 0x983e5152ee66dfabL;
       0xa831c66d2db43210L; 0xb00327c898fb213fL; 0xbf597fc7beef0ee4L; 0xc6e00bf33da88fc2L; 0xd5a79147930aa725L;
       0x06ca6351e003826fL; 0x142929670a0e6e70L; 0x27b70a8546d22ffcL; 0x2e1b21385c26c926L; 0x4d2c6dfc5ac42aedL;
       0x53380d139d95b3dfL; 0x650a73548baf63deL; 0x766a0abb3c77b2a8L; 0x81c2c92e47edaee6L; 0x92722c851482353bL;
       0xa2bfe8a14cf10364L; 0xa81a664bbc423001L; 0xc24b8b70d0f89791L; 0xc76c51a30654be30L; 0xd192e819d6ef5218L;
       0xd69906245565a910L; 0xf40e35855771202aL; 0x106aa07032bbd1b8L; 0x19a4c116b8d2d0c8L; 0x1e376c085141ab53L;
       0x2748774cdf8eeb99L; 0x34b0bcb5e19b48a8L; 0x391c0cb3c5c95a63L; 0x4ed8aa4ae3418acbL; 0x5b9cca4f7763e373L;
       0x682e6ff3d6b2b8a3L; 0x748f82ee5defb2fcL; 0x78a5636f43172f60L; 0x84c87814a1f0ab72L; 0x8cc702081a6439ecL;
       0x90befffa23631e28L; 0xa4506cebde82bde9L; 0xbef9a3f7b2c67915L; 0xc67178f2e372532bL; 0xca273eceea26619cL;
       0xd186b8c721c0c207L; 0xeada7dd6cde0eb1eL; 0xf57d4f7fee6ed178L; 0x06f067aa72176fbaL; 0x0a637dc5a2c898a6L;
       0x113f9804bef90daeL; 0x1b710b35131c471bL; 0x28db77f523047d84L; 0x32caab7b40c72493L; 0x3c9ebe0a15c9bebcL;
       0x431d67c49c100d4cL; 0x4cc5d4becb3e42b6L; 0x597f299cfc657e2aL; 0x5fcb6fab3ad6faecL; 0x6c44198c4a475817L |]

  (* SHA-512 (FIPS 180-4) over [int64], the same on both targets (Int64 is emulated under
     melange: correct, slower). The 128-bit bit length [len * 8] is written as two 64-bit words: the high word
     [len lsr 61] (0 for every real [len]) and the low word [len lsl 3], both exact over [Int64.of_int len] on a
     63-bit or a 32-bit int. v.(0..7) holds a..h and shifts down one place a round, as in Sha256.raw; the 64
     digest bytes are h.(0..7), each big-endian *)
  let raw (s : string) : string =
    let ( +% ) = Stdlib.Int64.add and ( ^% ) = Stdlib.Int64.logxor and ( &% ) = Stdlib.Int64.logand in
    let shr = Stdlib.Int64.shift_right_logical in
    let rotr x n = Stdlib.Int64.logor (shr x n) (Stdlib.Int64.shift_left x (64 - n)) in
    let len = Stdlib.String.length s in
    let padded = (len + 17 + 127) / 128 * 128 in
    let b = Stdlib.Bytes.make padded '\000' in
    Stdlib.Bytes.blit_string s 0 b 0 len;
    Stdlib.Bytes.set b len '\x80';
    let byte_of (x : int64) n = Stdlib.Char.chr (Stdlib.Int64.to_int (shr x n &% 0xFFL)) in
    let put_word o (x : int64) =
      for i = 0 to 7 do
        Stdlib.Bytes.set b (o + i) (byte_of x (56 - (8 * i)))
      done
    in
    put_word (padded - 16) (shr (Stdlib.Int64.of_int len) 61);
    put_word (padded - 8) (Stdlib.Int64.shift_left (Stdlib.Int64.of_int len) 3);
    let get_word o =
      let rec go j acc =
        if j = 8 then acc
        else
          go (j + 1)
            (Stdlib.Int64.logor (Stdlib.Int64.shift_left acc 8)
               (Stdlib.Int64.of_int (Stdlib.Char.code (Stdlib.Bytes.get b (o + j)))))
      in
      go 0 0L
    in
    let h =
      [| 0x6a09e667f3bcc908L; 0xbb67ae8584caa73bL; 0x3c6ef372fe94f82bL; 0xa54ff53a5f1d36f1L; 0x510e527fade682d1L;
         0x9b05688c2b3e6c1fL; 0x1f83d9abfb41bd6bL; 0x5be0cd19137e2179L |]
    in
    let w = Stdlib.Array.make 80 0L in
    let v = Stdlib.Array.make 8 0L in
    for blk = 0 to (padded / 128) - 1 do
      for t = 0 to 15 do
        w.(t) <- get_word ((blk * 128) + (t * 8))
      done;
      for t = 16 to 79 do
        let x = w.(t - 15) and y = w.(t - 2) in
        let s0 = rotr x 1 ^% rotr x 8 ^% shr x 7 in
        let s1 = rotr y 19 ^% rotr y 61 ^% shr y 6 in
        w.(t) <- w.(t - 16) +% s0 +% w.(t - 7) +% s1
      done;
      Stdlib.Array.blit h 0 v 0 8;
      for t = 0 to 79 do
        let e = v.(4) and a = v.(0) in
        let ch = (e &% v.(5)) ^% (Stdlib.Int64.lognot e &% v.(6)) in
        let t1 = v.(7) +% (rotr e 14 ^% rotr e 18 ^% rotr e 41) +% ch +% k.(t) +% w.(t) in
        let maj = (a &% v.(1)) ^% (a &% v.(2)) ^% (v.(1) &% v.(2)) in
        let t2 = (rotr a 28 ^% rotr a 34 ^% rotr a 39) +% maj in
        v.(7) <- v.(6);
        v.(6) <- v.(5);
        v.(5) <- v.(4);
        v.(4) <- v.(3) +% t1;
        v.(3) <- v.(2);
        v.(2) <- v.(1);
        v.(1) <- v.(0);
        v.(0) <- t1 +% t2
      done;
      for i = 0 to 7 do
        h.(i) <- h.(i) +% v.(i)
      done
    done;
    let out = Stdlib.Bytes.create 64 in
    Stdlib.Array.iteri
      (fun i x ->
        for j = 0 to 7 do
          Stdlib.Bytes.set out ((8 * i) + j) (byte_of x (56 - (8 * j)))
        done)
      h;
    Stdlib.Bytes.to_string out
end

module Idem = struct
  let escape (p : string) : string =
    let b = Stdlib.Buffer.create (Stdlib.String.length p + 8) in
    Stdlib.String.iter
      (fun c ->
        match c with
        | '\\' -> Stdlib.Buffer.add_string b "\\\\"
        | '\x1f' -> Stdlib.Buffer.add_string b "\\x1f"
        | c -> Stdlib.Buffer.add_char b c)
      p;
    Stdlib.Buffer.contents b

  let of_parts (parts : string list) : string = Sha256.hex (Stdlib.String.concat "\x1f" (Stdlib.string_of_int (Stdlib.List.length parts) :: Stdlib.List.map escape parts))

  let to_text (k : string) : string = k

  let pp_key f (x : string) = Format.fprintf f "%S" x
end

(* a digest is its raw bytes (16 for md5, 32 for sha256; 64 for sha512); this
   module shadows Stdlib's, so the Stdlib one is written Stdlib.Digest from here on *)
module Digest = struct
  type t = string

  let md5 (s : string) : t = Stdlib.Digest.string s
  let sha256 (s : string) : t = Sha256.raw s
  let sha512 (s : string) : t = Sha512.raw s
  let to_hex (d : t) : string = Sha256.hex_of d
  let to_raw (d : t) : string = d
  let pp_t f (x : t) = Format.fprintf f "%S" (Sha256.hex_of x)
  let equal_t (a : t) (b : t) = Stdlib.String.equal a b
  let compare_t (a : t) (b : t) = Stdlib.String.compare a b
  let hash_fold_t st (x : t) = ((st * 31) + Stdlib.Hashtbl.hash (Stdlib.Hashtbl.hash x)) land max_int
end

(* standard alphabet, padded; decode_opt is strict: a length that is a multiple of 4, alphabet
   bytes only, = only as the last one or two bytes, and zero padding bits *)
module Base64 = struct
  let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

  let encode (s : string) : string =
    let n = Stdlib.String.length s in
    let groups = (n + 2) / 3 in
    let out = Stdlib.Bytes.create (4 * groups) in
    let byte i = if i < n then Stdlib.Char.code (Stdlib.String.get s i) else 0 in
    for g = 0 to groups - 1 do
      let i = 3 * g in
      let v = (byte i lsl 16) lor (byte (i + 1) lsl 8) lor byte (i + 2) in
      for j = 0 to 3 do
        Stdlib.Bytes.set out ((4 * g) + j) (if j <= n - i then Stdlib.String.get alphabet ((v lsr (18 - (6 * j))) land 63) else '=')
      done
    done;
    Stdlib.Bytes.to_string out

  let sextet (c : char) : int =
    match c with
    | 'A' .. 'Z' -> Stdlib.Char.code c - 65
    | 'a' .. 'z' -> Stdlib.Char.code c - 71
    | '0' .. '9' -> Stdlib.Char.code c + 4
    | '+' -> 62
    | '/' -> 63
    | _ -> -1

  let decode_opt (s : string) : string option =
    let n = Stdlib.String.length s in
    if n mod 4 <> 0 then None
    else
      let pad = if n = 0 || Stdlib.String.get s (n - 1) <> '=' then 0 else if Stdlib.String.get s (n - 2) = '=' then 2 else 1 in
      let out = Stdlib.Bytes.create ((n / 4 * 3) - pad) in
      let rec go i =
        if i >= n then Some (Stdlib.Bytes.to_string out)
        else
          let last = i + 4 = n in
          let at j = sextet (Stdlib.String.get s (i + j)) in
          let a = at 0 and b = at 1 in
          let c = if last && pad = 2 then 0 else at 2 in
          let d = if last && pad >= 1 then 0 else at 3 in
          if a < 0 || b < 0 || c < 0 || d < 0 then None
          else if last && pad = 2 && b land 15 <> 0 then None
          else if last && pad = 1 && c land 3 <> 0 then None
          else
            let w = (a lsl 18) lor (b lsl 12) lor (c lsl 6) lor d in
            let keep = if last then 3 - pad else 3 in
            for k = 0 to keep - 1 do
              Stdlib.Bytes.set out ((i / 4 * 3) + k) (Stdlib.Char.chr ((w lsr (16 - (8 * k))) land 255))
            done;
            go (i + 4)
      in
      go 0
end

module Outcome = Outcome

module Bounded = Bounded

module Quota = Quota

(* Time: [Instant.t] is microseconds since 1970-01-01T00:00:00Z, [Duration.t]
   microseconds, each a [Wide.t] ([int] natively, [Int64.t] under melange), as is
   every count of seconds since the epoch; [Date.t] is days since 1970-01-01, an [int], as are offsets
   (seconds), civil fields and TZif indices. Flat functions, each with its Rt_inline entry, except the
   yojson/sexp/req-json/gen hooks, which are library-only as Decimal's. *)
module Time = struct
  type instant = Wide.t
  type duration = Wide.t
  type weekday = Mon | Tue | Wed | Thu | Fri | Sat | Sun [@@warning "-37"]

  (* floor division and its remainder (the sign of [b]) over day counts and months; a split of a Wide count
     goes through [Wide.fdiv]/[Wide.fmod] *)
  let fdiv a b =
    let q = a / b in
    if a mod b <> 0 && (a < 0) <> (b < 0) then q - 1 else q

  let fmod a b = a - (b * fdiv a b)

  (* Howard Hinnant, "chrono-Compatible Low-Level Date Algorithms": days_from_civil, civil_from_days;
     exact for every day count whose year fits in an int (era = floor(y/400)) *)
  let days_from_civil y m d =
    let y = if m <= 2 then y - 1 else y in
    let era = fdiv y 400 in
    let yoe = y - (era * 400) in
    let mp = if m > 2 then m - 3 else m + 9 in
    let doy = (((153 * mp) + 2) / 5) + d - 1 in
    let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
    (era * 146097) + doe - 719468

  let civil_from_days z =
    let z = z + 719468 in
    let era = fdiv z 146097 in
    let doe = z - (era * 146097) in
    let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
    let y = yoe + (era * 400) in
    let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
    let mp = ((5 * doy) + 2) / 153 in
    let d = doy - (((153 * mp) + 2) / 5) + 1 in
    let m = if mp < 10 then mp + 3 else mp - 9 in
    ((if m <= 2 then y + 1 else y), m, d)

  (* Mon = 1 .. Sun = 7; 1970-01-01 was a Thursday *)
  let iso_weekday_of_days z = fmod (z + 3) 7 + 1

  let date_weekday z =
    match iso_weekday_of_days z with 1 -> Mon | 2 -> Tue | 3 -> Wed | 4 -> Thu | 5 -> Fri | 6 -> Sat | _ -> Sun

  let date_iso_weekday z = iso_weekday_of_days z

  let date_leap_year y = (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0

  let date_days_in_month y m =
    match m with
    | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
    | 4 | 6 | 9 | 11 -> 30
    | 2 -> if date_leap_year y then 29 else 28
    | _ -> 0

  let date_of_ymd y m d =
    if y >= 0 && y <= 9999 && m >= 1 && m <= 12 && d >= 1 && d <= date_days_in_month y m then Some (days_from_civil y m d)
    else None

  let date_year z =
    let y, _, _ = civil_from_days z in
    y

  let date_month z =
    let _, m, _ = civil_from_days z in
    m

  let date_day z =
    let _, _, d = civil_from_days z in
    d

  (* the ISO week of Dec 28 is the last week of its year (52 or 53) *)
  let iso_weeks_in_year y =
    let dec28 = days_from_civil y 12 28 in
    let ordinal = dec28 - days_from_civil y 1 1 + 1 in
    (ordinal - iso_weekday_of_days dec28 + 10) / 7

  let date_iso_week z =
    let y, _, _ = civil_from_days z in
    let ordinal = z - days_from_civil y 1 1 + 1 in
    let w = (ordinal - iso_weekday_of_days z + 10) / 7 in
    if w < 1 then (y - 1, iso_weeks_in_year (y - 1)) else if w > iso_weeks_in_year y then (y + 1, 1) else (y, w)

  let date_add_days (z : int) n = z + n
  let date_days_between (a : int) b = b - a
  let date_before (a : int) b = a < b
  let date_after (a : int) b = a > b
  let date_of_epoch_days (n : int) = n
  let date_to_epoch_days (z : int) = z

  let date_add_months_clamped z n =
    let y, m, d = civil_from_days z in
    let t = (y * 12) + (m - 1) + n in
    let y' = fdiv t 12 and m' = fmod t 12 + 1 in
    let dim = date_days_in_month y' m' in
    days_from_civil y' m' (if d > dim then dim else d)

  (* the fixed-position scanners: [digits_at s pos len] is the value of [len] ASCII digits at [pos], or -1 when
     a byte is not a digit; the caller has checked the bounds *)
  let digits_at s pos len =
    let rec go i acc =
      if i = pos + len then acc
      else
        let c = Stdlib.String.get s i in
        if c >= '0' && c <= '9' then go (i + 1) ((acc * 10) + (Stdlib.Char.code c - 48)) else -1
    in
    go pos 0

  (* [YYYY-MM-DD] at [pos] (needs [pos + 10 <= length]), checked by [date_of_ymd] *)
  let ymd_at s pos =
    if Stdlib.String.get s (pos + 4) <> '-' || Stdlib.String.get s (pos + 7) <> '-' then None
    else
      let y = digits_at s pos 4 and m = digits_at s (pos + 5) 2 and d = digits_at s (pos + 8) 2 in
      if y < 0 || m < 0 || d < 0 then None else date_of_ymd y m d

  (* [f] read from [k] (1..6) fraction digits, in microseconds *)
  let frac_scale f k =
    let r = ref f in
    for _ = k to 5 do
      r := !r * 10
    done;
    !r

  (* the 0/3/6-digit rule for a microsecond part in [0, 10^6) *)
  let fraction_digits f =
    if f = 0 then "" else if f mod 1000 = 0 then Stdlib.Printf.sprintf ".%03d" (f / 1000) else Stdlib.Printf.sprintf ".%06d" f

  (* 0000..9999 as four digits; outside it the ISO 8601 expanded year: a sign, then at least four digits *)
  let year_string y =
    if y >= 0 && y <= 9999 then Stdlib.Printf.sprintf "%04d" y
    else Stdlib.Printf.sprintf "%c%04d" (if y < 0 then '-' else '+') (Stdlib.abs y)

  let date_parse s = if Stdlib.String.length s = 10 then ymd_at s 0 else None

  let date_to_string z =
    let y, m, d = civil_from_days z in
    Stdlib.Printf.sprintf "%s-%02d-%02d" (year_string y) m d

  (* YYYY-MM-DD'T'HH:MM:SS('.'F{1,9})?('Z'|('+'|'-')HH:MM): no 24:00, no :60, offset required, digits 7-9 floored;
     the UTC instant must lie in [0000-01-01T00:00:00Z, 10000-01-01T00:00:00Z), what the printer prints and reads back *)
  let instant_parse s =
    let n = Stdlib.String.length s in
    let digit c = c >= '0' && c <= '9' in
    if n < 20 then None
    else
      match ymd_at s 0 with
      | None -> None
      | Some days ->
          let hh = digits_at s 11 2 and mi = digits_at s 14 2 and ss = digits_at s 17 2 in
          if Stdlib.String.get s 10 <> 'T' || Stdlib.String.get s 13 <> ':' || Stdlib.String.get s 16 <> ':' then None
          else if hh < 0 || hh > 23 || mi < 0 || mi > 59 || ss < 0 || ss > 59 then None
          else
            let i, frac =
              if Stdlib.String.get s 19 <> '.' then (19, 0)
              else
                let rec run j = if j < n && digit (Stdlib.String.get s j) then run (j + 1) else j in
                let j = run 20 in
                let k = j - 20 in
                if k < 1 || k > 9 then (-1, 0)
                else
                  let k6 = if k > 6 then 6 else k in
                  (j, frac_scale (digits_at s 20 k6) k6)
            in
            let off =
              if i < 0 then None
              else if i + 1 = n && Stdlib.String.get s i = 'Z' then Some 0
              else if i + 6 = n && (Stdlib.String.get s i = '+' || Stdlib.String.get s i = '-') && Stdlib.String.get s (i + 3) = ':'
              then
                let oh = digits_at s (i + 1) 2 and om = digits_at s (i + 4) 2 in
                if oh < 0 || oh > 23 || om < 0 || om > 59 then None
                else
                  let o = (oh * 3600) + (om * 60) in
                  Some (if Stdlib.String.get s i = '-' then -o else o)
              else None
            in
            match off with
            | None -> None
            | Some o ->
                let secs = Wide.add (Wide.mul (Wide.of_int days) (Wide.of_int 86400)) (Wide.of_int ((hh * 3600) + (mi * 60) + ss - o)) in
                let v = Wide.add (Wide.mul secs Wide.us_per_second) (Wide.of_int frac) in
                if Wide.compare v (Wide.of_string "-62167219200000000") < 0 || Wide.compare v (Wide.of_string "253402300800000000") >= 0 then None
                else Some v

  (* always UTC: YYYY-MM-DDTHH:MM:SS[.fff|.ffffff]Z *)
  let instant_to_string us =
    let secs = Wide.fdiv us Wide.us_per_second and f = Wide.to_int (Wide.fmod us Wide.us_per_second) in
    let sod = Wide.to_int (Wide.fmod secs (Wide.of_int 86400)) in
    let y, m, d = civil_from_days (Wide.to_int (Wide.fdiv secs (Wide.of_int 86400))) in
    Stdlib.Printf.sprintf "%s-%02d-%02dT%02d:%02d:%02d%sZ" (year_string y) m d (sod / 3600) (sod / 60 mod 60) (sod mod 60)
      (fraction_digits f)

  (* floor to the microsecond; None for nan, the infinities and |x| >= 2^62 microseconds (the bound a float
     constant, so both targets accept the same range) *)
  let instant_of_float_seconds x =
    let u = Stdlib.floor (x *. 1e6) in
    if Stdlib.Float.is_nan u || Stdlib.Float.abs u >= 4611686018427387904. then None else Some (Wide.of_float_floor u)

  let instant_to_float_seconds us = Wide.to_float us /. 1e6
  let instant_epoch = Wide.zero
  let instant_to_unix_seconds us = Wide.to_int (Wide.fdiv us Wide.us_per_second)
  let instant_to_unix_ms us = Wide.to_int (Wide.fdiv us (Wide.of_int 1000))
  let instant_to_unix_us us = Wide.to_int us
  let instant_of_unix_seconds s = Wide.mul (Wide.of_int s) Wide.us_per_second
  let instant_of_unix_ms ms = Wide.mul (Wide.of_int ms) (Wide.of_int 1000)
  let instant_of_unix_us us = Wide.of_int us
  let instant_diff a b = Wide.sub a b
  let instant_add i d = Wide.add i d
  let instant_sub i d = Wide.sub i d
  let instant_before a b = Wide.compare a b < 0
  let instant_after a b = Wide.compare a b > 0
  let instant_within a b d = Wide.compare d Wide.zero >= 0 && Wide.compare (Wide.abs (Wide.sub a b)) d <= 0
  let instant_min a b = if Wide.compare a b <= 0 then a else b
  let instant_max a b = if Wide.compare a b >= 0 then a else b

  let duration_zero = Wide.zero
  let duration_of_us n = Wide.of_int n
  let duration_of_ms n = Wide.mul (Wide.of_int n) (Wide.of_int 1000)
  let duration_of_seconds n = Wide.mul (Wide.of_int n) Wide.us_per_second
  let duration_of_minutes n = Wide.mul (Wide.of_int n) Wide.us_per_minute
  let duration_of_hours n = Wide.mul (Wide.of_int n) Wide.us_per_hour
  let duration_of_days n = Wide.mul (Wide.of_int n) Wide.us_per_day
  let duration_to_us d = Wide.to_int d
  let duration_to_ms d = Wide.to_int (Wide.fdiv d (Wide.of_int 1000))
  let duration_to_seconds d = Wide.to_int (Wide.fdiv d Wide.us_per_second)
  let duration_add a b = Wide.add a b
  let duration_sub a b = Wide.sub a b
  let duration_neg d = Wide.neg d
  let duration_abs d = if Wide.compare d Wide.zero < 0 then Wide.neg d else d
  let duration_scale d k = Wide.mul d (Wide.of_int k)
  let duration_shorter a b = Wide.compare a b < 0
  let duration_longer a b = Wide.compare a b > 0
  let duration_negative d = Wide.compare d Wide.zero < 0

  (* '-'?'PT'(0|[1-9][0-9]{0,12})('.'F{1,6})?'S'; exactly the native int range, -2^62 .. 2^62-1, on both
     targets: the bound is checked on the digits; natively -2^62 itself is still reached by a wrap, v = 2^62
     wrapping to min_int and neg min_int = min_int, while under melange v = 2^62 fits Int64 and neg gives -2^62 *)
  let duration_parse s =
    let n = Stdlib.String.length s in
    let digit c = c >= '0' && c <= '9' in
    let neg = n > 0 && Stdlib.String.get s 0 = '-' in
    let p = if neg then 1 else 0 in
    if n < p + 4 || Stdlib.String.get s p <> 'P' || Stdlib.String.get s (p + 1) <> 'T' || Stdlib.String.get s (n - 1) <> 'S' then None
    else
      let rec run j = if j < n && digit (Stdlib.String.get s j) then run (j + 1) else j in
      let a = p + 2 in
      let j = run a in
      let k = j - a in
      if k = 0 || k > 13 || (k > 1 && Stdlib.String.get s a = '0') then None
      else
        let whole = Wide.of_string (Stdlib.String.sub s a k) in
        let frac =
          if j = n - 1 then Some 0
          else if Stdlib.String.get s j <> '.' then None
          else
            let m = n - 1 - (j + 1) in
            if m < 1 || m > 6 || run (j + 1) <> n - 1 then None else Some (frac_scale (digits_at s (j + 1) m) m)
        in
        match frac with
        | None -> None
        | Some f ->
            let lim = Wide.of_string "4611686018427" in
            let c = Wide.compare whole lim in
            if c > 0 || (c = 0 && f > (if neg then 387904 else 387903)) then None
            else
              let v = Wide.add (Wide.mul whole Wide.us_per_second) (Wide.of_int f) in
              Some (if neg then Wide.neg v else v)

  let duration_to_string d =
    let w = Wide.div d Wide.us_per_second and f = Wide.to_int (Wide.rem d Wide.us_per_second) in
    let w = if Wide.compare w Wide.zero < 0 then Wide.neg w else w and f = if f < 0 then -f else f in
    (if Wide.compare d Wide.zero < 0 then "-" else "") ^ "PT" ^ Wide.to_string w ^ fraction_digits f ^ "S"

  (* deriver hooks: show is the text, eq/compare/hash the integer; yojson, sexp, req-json are the
     string and decode strings only; gen ranges: instants [1970, 2100), durations +-30 days, dates 1900-2100 *)
  let instant_pp_t f v = Format.fprintf f "%s" (instant_to_string v)
  let instant_equal_t a b = Wide.equal a b
  let instant_compare_t a b = Wide.compare a b
  let instant_hash_fold_t st x = ((st * 31) + Wide.hash x) land max_int
  let instant_err = "expected an RFC 3339 timestamp with an offset, e.g. \"2026-12-01T03:00:00Z\""
  let instant_t_to_yojson v : Yojson.Safe.t = `String (instant_to_string v)

  let instant_t_of_yojson_row (j : Yojson.Safe.t) =
    match j with
    | `String s -> (match instant_parse s with Some v -> Ok v | None -> Error (`Json_error instant_err))
    | _ -> Error (`Json_error instant_err)

  let instant_t_of_req_json j = instant_t_of_yojson_row j
  let instant_t_to_sexp v = Sexplib0.Sexp.Atom (instant_to_string v)

  let instant_t_of_sexp_row = function
    | Sexplib0.Sexp.Atom s -> (match instant_parse s with Some v -> Ok v | None -> Error (`Sexp_error instant_err))
    | _ -> Error (`Sexp_error instant_err)

  let instant_gen_t = Gen.int_range 0 ((days_from_civil 2100 1 1 * 86_400_000_000) - 1)

  let duration_pp_t f v = Format.fprintf f "%s" (duration_to_string v)
  let duration_equal_t a b = Wide.equal a b
  let duration_compare_t a b = Wide.compare a b
  let duration_hash_fold_t st x = ((st * 31) + Wide.hash x) land max_int
  let duration_err = "expected a duration like \"PT90S\""
  let duration_t_to_yojson v : Yojson.Safe.t = `String (duration_to_string v)

  let duration_t_of_yojson_row (j : Yojson.Safe.t) =
    match j with
    | `String s -> (match duration_parse s with Some v -> Ok v | None -> Error (`Json_error duration_err))
    | _ -> Error (`Json_error duration_err)

  let duration_t_of_req_json j = duration_t_of_yojson_row j
  let duration_t_to_sexp v = Sexplib0.Sexp.Atom (duration_to_string v)

  let duration_t_of_sexp_row = function
    | Sexplib0.Sexp.Atom s -> (match duration_parse s with Some v -> Ok v | None -> Error (`Sexp_error duration_err))
    | _ -> Error (`Sexp_error duration_err)

  let duration_gen_t = Gen.int_range (-2_592_000_000_000) 2_592_000_000_000

  let date_pp_t f v = Format.fprintf f "%s" (date_to_string v)
  let date_equal_t (a : int) (b : int) = Stdlib.Int.equal a b
  let date_compare_t (a : int) (b : int) = Stdlib.Int.compare a b
  let date_hash_fold_t st (x : int) = ((st * 31) + Stdlib.Hashtbl.hash x) land max_int
  let date_err = "expected a date YYYY-MM-DD"
  let date_t_to_yojson v : Yojson.Safe.t = `String (date_to_string v)

  let date_t_of_yojson_row (j : Yojson.Safe.t) =
    match j with
    | `String s -> (match date_parse s with Some v -> Ok v | None -> Error (`Json_error date_err))
    | _ -> Error (`Json_error date_err)

  let date_t_of_req_json j = date_t_of_yojson_row j
  let date_t_to_sexp v = Sexplib0.Sexp.Atom (date_to_string v)

  let date_t_of_sexp_row = function
    | Sexplib0.Sexp.Atom s -> (match date_parse s with Some v -> Ok v | None -> Error (`Sexp_error date_err))
    | _ -> Error (`Sexp_error date_err)

  let date_gen_t = Gen.int_range (days_from_civil 1900 1 1) (days_from_civil 2100 12 31)

  (* a weekday is the bare string "Mon".."Sun", decoded exactly; compare is ISO order *)
  let date_weekday_text = function
    | Mon -> "Mon"
    | Tue -> "Tue"
    | Wed -> "Wed"
    | Thu -> "Thu"
    | Fri -> "Fri"
    | Sat -> "Sat"
    | Sun -> "Sun"

  let date_weekday_rank = function Mon -> 1 | Tue -> 2 | Wed -> 3 | Thu -> 4 | Fri -> 5 | Sat -> 6 | Sun -> 7

  let date_weekday_of_text = function
    | "Mon" -> Some Mon
    | "Tue" -> Some Tue
    | "Wed" -> Some Wed
    | "Thu" -> Some Thu
    | "Fri" -> Some Fri
    | "Sat" -> Some Sat
    | "Sun" -> Some Sun
    | _ -> None

  let date_pp_weekday f w = Format.fprintf f "%s" (date_weekday_text w)
  let date_equal_weekday a b = Stdlib.Int.equal (date_weekday_rank a) (date_weekday_rank b)
  let date_compare_weekday a b = Stdlib.Int.compare (date_weekday_rank a) (date_weekday_rank b)
  let date_hash_fold_weekday st w = ((st * 31) + Stdlib.Hashtbl.hash (date_weekday_rank w)) land max_int
  let weekday_err = "expected a weekday Mon..Sun"
  let date_weekday_to_yojson w : Yojson.Safe.t = `String (date_weekday_text w)

  let date_weekday_of_yojson_row (j : Yojson.Safe.t) =
    match j with
    | `String s -> (match date_weekday_of_text s with Some w -> Ok w | None -> Error (`Json_error weekday_err))
    | _ -> Error (`Json_error weekday_err)

  let date_weekday_of_req_json j = date_weekday_of_yojson_row j
  let date_weekday_to_sexp w = Sexplib0.Sexp.Atom (date_weekday_text w)

  let date_weekday_of_sexp_row = function
    | Sexplib0.Sexp.Atom s -> (match date_weekday_of_text s with Some w -> Ok w | None -> Error (`Sexp_error weekday_err))
    | _ -> Error (`Sexp_error weekday_err)

  let date_gen_weekday = Gen.oneof_list [ Mon; Tue; Wed; Thu; Fri; Sat; Sun ]

  (* the SQL hooks: an instant is sent as RFC 3339 and read back as RFC 3339 or as the
     server's timestamptz text, [YYYY-MM-DD HH:MM:SS[.frac]] with a [+-HH], [+-HH:MM] or [+-HH:MM:SS] offset;
     a date as YYYY-MM-DD, a weekday as "Mon".."Sun"; NULL is an error *)
  let instant_to_sql us = Some (instant_to_string us)

  let instant_of_sql (v : string option) =
    let bad = Error "expected a timestamptz, e.g. \"2026-11-09 12:00:00+00\"" in
    match v with
    | None -> Error "null"
    | Some s -> (
        let n = Stdlib.String.length s in
        let s = if n > 19 && Stdlib.String.get s 10 = ' ' then Stdlib.String.mapi (fun i c -> if i = 10 then 'T' else c) s else s in
        let rec sign i = if i >= n then n else match Stdlib.String.get s i with '+' | '-' -> i | _ -> sign (i + 1) in
        let i = sign 19 in
        let text, extra =
          if n - i = 3 then (Some (s ^ ":00"), 0)
          else if n - i = 9 && Stdlib.String.get s (i + 6) = ':' then
            let ss = digits_at s (i + 7) 2 in
            if ss < 0 || ss > 59 then (None, 0) else (Some (Stdlib.String.sub s 0 (i + 6)), if Stdlib.String.get s i = '-' then -ss else ss)
          else (Some s, 0)
        in
        match Stdlib.Option.bind text instant_parse with
        | None -> bad
        | Some us ->
            let us = Wide.sub us (Wide.mul (Wide.of_int extra) Wide.us_per_second) in
            if Wide.compare us (Wide.of_string "-62167219200000000") < 0 || Wide.compare us (Wide.of_string "253402300800000000") >= 0 then bad
            else Ok us)

  let date_to_sql d = Some (date_to_string d)

  let date_of_sql (v : string option) =
    match v with
    | None -> Error "null"
    | Some s -> (match date_parse s with Some d -> Ok d | None -> Error "expected a date YYYY-MM-DD")

  let weekday_to_sql w = Some (date_weekday_text w)

  let weekday_of_sql (v : string option) =
    match v with
    | None -> Error "null"
    | Some s -> (match date_weekday_of_text s with Some w -> Ok w | None -> Error "expected a weekday Mon..Sun")

  (* the to-req-json hooks write the string the of-req-json hooks read *)
  let instant_t_to_req_json v = Json_write.string (instant_to_string v)
  let duration_t_to_req_json v = Json_write.string (duration_to_string v)
  let date_t_to_req_json v = Json_write.string (date_to_string v)
  let date_weekday_to_req_json w = Json_write.string (date_weekday_text w)

  (* Zones. A POSIX TZ rule (RFC 8536 3.3): offsets are seconds east (the text
     counts west); a rule day is M m.w.d (week 5 = the last), J n (1-365, Feb 29 never counted) or n (0-365);
     a rule time is seconds after local midnight, within +-167 h *)
  type posix_day = Mwd of int * int * int | Jul of int | Yday of int [@@warning "-37"]

  type posix_dst = { dst_name : string; dst_off : int; start : posix_day; start_at : int; stop : posix_day; stop_at : int }
  [@@warning "-69"]

  type posix = { std_name : string; std_off : int; dst : posix_dst option } [@@warning "-69"]

  (* [trans] ascending, in microseconds; [idx.(i)] indexes [offsets] (seconds east) from [trans.(i)] on;
     [offsets.(0)] before the first transition, [rule] after the last *)
  type tz = { name : string; trans : Wide.t array; idx : int array; offsets : int array; rule : posix option }
  [@@warning "-69"]

  (* a view: the instant [us], the offset in force there [off] (seconds east) and the zone's name *)
  type datetime = { us : Wide.t; off : int; zone : string } [@@warning "-69"]

  type resolved = Exact of Wide.t | Fold of Wide.t * Wide.t | Gap of Wide.t [@@warning "-37"]

  (* std offset [dst [offset] ,start[/time],end[/time]]; a dst part needs its rule *)
  let posix_parse s =
    let n = Stdlib.String.length s in
    let p = ref 0 in
    let peek () = if !p < n then Stdlib.String.get s !p else '\000' in
    let digit c = c >= '0' && c <= '9' in
    let expect c = if peek () = c then incr p else raise Stdlib.Exit in
    let num hi =
      let st = !p in
      while !p < n && !p - st < 3 && digit (peek ()) do
        incr p
      done;
      if !p = st then raise Stdlib.Exit;
      let v = digits_at s st (!p - st) in
      if v > hi then raise Stdlib.Exit else v
    in
    let two () =
      expect ':';
      if !p + 2 > n then raise Stdlib.Exit;
      let v = digits_at s !p 2 in
      if v < 0 || v > 59 then raise Stdlib.Exit;
      p := !p + 2;
      v
    in
    let signed hi =
      let neg = peek () = '-' in
      if neg || peek () = '+' then incr p;
      let h = num hi in
      let m = if peek () = ':' then two () else 0 in
      let sec = if peek () = ':' then two () else 0 in
      let v = (h * 3600) + (m * 60) + sec in
      if neg then -v else v
    in
    let name () =
      let ok c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') in
      let quoted c = ok c || digit c || c = '+' || c = '-' in
      if peek () = '<' then (
        incr p;
        let st = !p in
        while !p < n && quoted (peek ()) do
          incr p
        done;
        let k = !p - st in
        expect '>';
        if k < 3 then raise Stdlib.Exit;
        Stdlib.String.sub s st k)
      else
        let st = !p in
        while !p < n && ok (peek ()) do
          incr p
        done;
        if !p - st < 3 then raise Stdlib.Exit;
        Stdlib.String.sub s st (!p - st)
    in
    let day () =
      match peek () with
      | 'M' ->
          incr p;
          let m = num 12 in
          expect '.';
          let w = num 5 in
          expect '.';
          let d = num 6 in
          if m < 1 || w < 1 then raise Stdlib.Exit;
          Mwd (m, w, d)
      | 'J' ->
          incr p;
          let j = num 365 in
          if j < 1 then raise Stdlib.Exit;
          Jul j
      | c when digit c -> Yday (num 365)
      | _ -> raise Stdlib.Exit
    in
    let at () =
      if peek () = '/' then (
        incr p;
        signed 167)
      else 7200
    in
    match
      let std_name = name () in
      let std_off = -signed 24 in
      if !p = n then { std_name; std_off; dst = None }
      else
        let dst_name = name () in
        let dst_off = if peek () = ',' then std_off + 3600 else -signed 24 in
        expect ',';
        let start = day () in
        let start_at = at () in
        expect ',';
        let stop = day () in
        let stop_at = at () in
        if !p <> n then raise Stdlib.Exit;
        { std_name; std_off; dst = Some { dst_name; dst_off; start; start_at; stop; stop_at } }
    with
    | r -> Some r
    | exception Stdlib.Exit -> None

  (* the day (since 1970-01-01) a rule day names in the year whose Jan 1 is [jan1], [leap] 1 in a leap year:
     month starts and lengths by formula, so a lookup needs one civil conversion per year *)
  let posix_rule_day jan1 leap d =
    match d with
    | Mwd (m, w, wd) ->
        let first = jan1 + if m <= 2 then 31 * (m - 1) else ((((153 * (m - 3)) + 2) / 5) + 59 + leap) in
        let r = (first + 4) mod 7 in
        let k = wd - if r < 0 then r + 7 else r in
        let day = first + (if k < 0 then k + 7 else k) + (7 * (w - 1)) in
        let dim = if m = 2 then 28 + leap else 30 + ((m + (m lsr 3)) land 1) in
        if day >= first + dim then day - 7 else day
    | Jul j -> jan1 + j - 1 + if j >= 60 then leap else 0
    | Yday k -> jan1 + k

  (* the UTC second a rule edge falls on in that year: the start (read in standard time) or the stop (in DST) *)
  let posix_edge r d jan1 leap start =
    let secs day at = Wide.add (Wide.mul (Wide.of_int day) (Wide.of_int 86400)) (Wide.of_int at) in
    if start then secs (posix_rule_day jan1 leap d.start) (d.start_at - r.std_off)
    else secs (posix_rule_day jan1 leap d.stop) (d.stop_at - d.dst_off)

  (* the offset a rule gives at [us]: of the six edges of the years y-1, y, y+1 (start, stop, in that order),
     the latest at or before it, a tie going to the later edge; standard time when none is. Every edge of a
     year Y lies within 200 h (167 h rule time + 26 h offset, rounded up) of [Jan 1 Y, Jan 1 Y+1), so more than
     200 h inside year y the y+1 edges are all later, and a qualifying y edge 200 h past Jan 1 beats both y-1
     edges: the common case computes two rule days of one year, allocation-free *)
  let posix_offset_at r us =
    match r.dst with
    | None -> r.std_off
    | Some d ->
        let secs = Wide.fdiv us Wide.us_per_second in
        let y = date_year (Wide.to_int (Wide.fdiv (Wide.add secs (Wide.of_int r.std_off)) (Wide.of_int 86400))) in
        let le a b = Wide.compare a b <= 0 in
        let rec go k last bt bo =
          if k = last then bo
          else
            let start = k land 1 = 0 and yy = y - 1 + (k / 2) in
            let t = posix_edge r d (days_from_civil yy 1 1) (if date_leap_year yy then 1 else 0) start in
            if le t secs && le bt t then go (k + 1) last t (if start then d.dst_off else r.std_off) else go (k + 1) last bt bo
        in
        let jan1 = days_from_civil y 1 1 and leap = if date_leap_year y then 1 else 0 in
        let lo = Wide.add (Wide.mul (Wide.of_int jan1) (Wide.of_int 86400)) (Wide.of_int 720_000)
        and hi = Wide.sub (Wide.mul (Wide.of_int (jan1 + 365 + leap)) (Wide.of_int 86400)) (Wide.of_int 720_000) in
        if not (le lo secs && le secs hi) then go 0 6 Wide.min_int r.std_off
        else
          let s = posix_edge r d jan1 leap true and e = posix_edge r d jan1 leap false in
          if le e secs && le s e && le lo e then r.std_off
          else if le s secs && (not (le e secs) || not (le s e)) && le lo s then d.dst_off
          else go 0 4 Wide.min_int r.std_off

  (* "+05:30"; ":SS" when the offset has seconds *)
  let offset_string off =
    let a = if off < 0 then -off else off in
    let sec = a mod 60 in
    Stdlib.Printf.sprintf "%c%02d:%02d%s" (if off < 0 then '-' else '+') (a / 3600) (a / 60 mod 60)
      (if sec = 0 then "" else Stdlib.Printf.sprintf ":%02d" sec)

  let tz_utc_zone = { name = "UTC"; trans = [||]; idx = [||]; offsets = [| 0 |]; rule = None }

  let tz_fixed s =
    if s < -86340 || s > 86340 then None
    else Some { name = offset_string s; trans = [||]; idx = [||]; offsets = [| s |]; rule = None }

  let tz_of_posix s =
    match posix_parse s with
    | None -> None
    | Some r -> Some { name = s; trans = [||]; idx = [||]; offsets = [| r.std_off |]; rule = Some r }

  (* RFC 8536 header at [pos]: the version byte and the counts isut, isstd, leap, time, type, char *)
  let tzif_header s pos =
    if pos + 44 > Stdlib.String.length s || Stdlib.String.sub s pos 4 <> "TZif" then None
    else
      let v = Stdlib.String.get s (pos + 4) in
      let c k = Stdlib.Int32.to_int (Stdlib.String.get_int32_be s (pos + 20 + (4 * k))) in
      let cs = Stdlib.Array.init 6 c in
      if (v <> '\000' && v <> '2' && v <> '3' && v <> '4') || Stdlib.Array.exists (fun k -> k < 0 || k > 1_000_000) cs then None
      else if cs.(4) < 1 || cs.(5) < 1 || (cs.(0) <> 0 && cs.(0) <> cs.(4)) || (cs.(1) <> 0 && cs.(1) <> cs.(4)) then None
      else Some (v, cs)

  (* the data block after the header, [ts]-byte times: its length *)
  let tzif_block_length cs ts = (cs.(3) * ts) + cs.(3) + (cs.(4) * 6) + cs.(5) + (cs.(2) * (ts + 4)) + cs.(1) + cs.(0)

  (* the block at [pos]: transitions (us, saturated at +-2^62), type indices, offsets; None when malformed or
     when it lists leap seconds (a "right/" zone counts TAI-like seconds, not Unix time) *)
  let tzif_block s pos cs ts =
    let timecnt = cs.(3) and typecnt = cs.(4) and charcnt = cs.(5) in
    if cs.(2) <> 0 || pos + tzif_block_length cs ts > Stdlib.String.length s then None
    else
      let raw i =
        if ts = 8 then Stdlib.String.get_int64_be s (pos + (8 * i)) else Stdlib.Int64.of_int32 (Stdlib.String.get_int32_be s (pos + (4 * i)))
      in
      let lim = 4611686018427L in
      let us i =
        let x = raw i in
        let x =
          if Stdlib.Int64.compare x (Stdlib.Int64.neg lim) < 0 then Stdlib.Int64.neg lim else if Stdlib.Int64.compare x lim > 0 then lim else x
        in
        let hi = Stdlib.Int64.to_int (Stdlib.Int64.shift_right x 20) and lo = Stdlib.Int64.to_int (Stdlib.Int64.logand x 0xFFFFFL) in
        Wide.mul (Wide.add (Wide.mul (Wide.of_int hi) (Wide.of_int 1048576)) (Wide.of_int lo)) Wide.us_per_second
      in
      let ip = pos + (timecnt * ts) in
      let tp = ip + timecnt in
      let ascending = ref true in
      for i = 1 to timecnt - 1 do
        if Stdlib.Int64.compare (raw (i - 1)) (raw i) >= 0 then ascending := false
      done;
      let idx = Stdlib.Array.init timecnt (fun i -> Stdlib.Char.code (Stdlib.String.get s (ip + i))) in
      let offsets = Stdlib.Array.init typecnt (fun k -> Stdlib.Int32.to_int (Stdlib.String.get_int32_be s (tp + (6 * k)))) in
      let types_ok =
        Stdlib.Array.for_all (fun k -> k < typecnt) idx
        && Stdlib.Array.for_all (fun o -> o >= -89999 && o <= 93599) offsets
        && Stdlib.List.for_all
             (fun k -> Stdlib.Char.code (Stdlib.String.get s (tp + (6 * k) + 4)) <= 1 && Stdlib.Char.code (Stdlib.String.get s (tp + (6 * k) + 5)) < charcnt)
             (Stdlib.List.init typecnt Stdlib.Fun.id)
      in
      if !ascending && types_ok then Some (Stdlib.Array.init timecnt us, idx, offsets) else None

  (* RFC 8536 v1-v4 from the file's bytes: v2+ reads the 64-bit block and the footer between the final two
     newlines (empty: no rule); a v1-only file is its 32-bit block and nothing after it *)
  let tz_of_tzif name s =
    let n = Stdlib.String.length s in
    match tzif_header s 0 with
    | None -> None
    | Some ('\000', cs) -> (
        if 44 + tzif_block_length cs 4 <> n then None
        else match tzif_block s 44 cs 4 with None -> None | Some (trans, idx, offsets) -> Some { name; trans; idx; offsets; rule = None })
    | Some (_, cs1) -> (
        let p2 = 44 + tzif_block_length cs1 4 in
        match tzif_header s p2 with
        | None | Some ('\000', _) -> None
        | Some (_, cs) -> (
            let f = p2 + 44 + tzif_block_length cs 8 in
            if f >= n - 1 || Stdlib.String.get s f <> '\n' || Stdlib.String.get s (n - 1) <> '\n' then None
            else
              let footer = Stdlib.String.sub s (f + 1) (n - f - 2) in
              let rule = if footer = "" then Some None else Stdlib.Option.map Stdlib.Option.some (posix_parse footer) in
              match (Stdlib.String.contains footer '\n', rule, tzif_block s (p2 + 44) cs 8) with
              | false, Some rule, Some (trans, idx, offsets) -> Some { name; trans; idx; offsets; rule }
              | _ -> None))

  let tz_name z = z.name
  let tz_pp_t f z = Format.fprintf f "%s" z.name

  (* the offset (seconds east) at [us]: binary search of the table; the rule after its last transition *)
  let tz_offset_at z us =
    let n = Stdlib.Array.length z.trans in
    if n = 0 || Wide.compare us z.trans.(n - 1) > 0 then
      match z.rule with Some r -> posix_offset_at r us | None -> if n = 0 then z.offsets.(0) else z.offsets.(z.idx.(n - 1))
    else if Wide.compare us z.trans.(0) < 0 then z.offsets.(0)
    else
      let rec go lo hi =
        if hi - lo <= 1 then lo
        else
          let mid = (lo + hi) / 2 in
          if Wide.compare z.trans.(mid) us <= 0 then go mid hi else go lo mid
      in
      z.offsets.(z.idx.(go 0 n))

  let datetime_in_zone z us = { us; off = tz_offset_at z us; zone = z.name }
  let datetime_in_utc us = { us; off = 0; zone = "UTC" }
  let datetime_instant d = d.us

  (* civil fields, from the wall clock [us + off] read as UTC; each field is below 2^31 (a day count of a
     Wide instant, an hour, a microsecond part) before it leaves [Wide] *)
  let datetime_wall d = Wide.add d.us (Wide.mul (Wide.of_int d.off) Wide.us_per_second)
  let datetime_date d = Wide.to_int (Wide.fdiv (datetime_wall d) Wide.us_per_day)
  let datetime_year d = date_year (datetime_date d)
  let datetime_month d = date_month (datetime_date d)
  let datetime_day d = date_day (datetime_date d)
  let datetime_hour d = Wide.to_int (Wide.div (Wide.fmod (datetime_wall d) Wide.us_per_day) Wide.us_per_hour)
  let datetime_minute d = Wide.to_int (Wide.div (Wide.fmod (datetime_wall d) Wide.us_per_hour) Wide.us_per_minute)
  let datetime_second d = Wide.to_int (Wide.div (Wide.fmod (datetime_wall d) Wide.us_per_minute) Wide.us_per_second)
  let datetime_micro d = Wide.to_int (Wide.fmod (datetime_wall d) Wide.us_per_second)
  let datetime_weekday d = date_weekday (datetime_date d)
  let datetime_offset d = Wide.mul (Wide.of_int d.off) Wide.us_per_second
  let datetime_zone_name d = d.zone

  (* the candidates [w - o] for the offsets a day either side, kept when [o] is in force there; none is
     a gap, read with the pre-gap offset *)
  let datetime_of_civil z date h m sec =
    if h < 0 || h > 23 || m < 0 || m > 59 || sec < 0 || sec > 59 then None
    else
      let w = Wide.mul (Wide.add (Wide.mul (Wide.of_int date) (Wide.of_int 86400)) (Wide.of_int ((h * 3600) + (m * 60) + sec))) Wide.us_per_second in
      let o1 = tz_offset_at z (Wide.sub w Wide.us_per_day) and o2 = tz_offset_at z (Wide.add w Wide.us_per_day) in
      let at o = Wide.sub w (Wide.mul (Wide.of_int o) Wide.us_per_second) in
      let cand o = if tz_offset_at z (at o) = o then [ at o ] else [] in
      match Stdlib.List.sort_uniq Wide.compare (if o1 = o2 then cand o1 else cand o1 @ cand o2) with
      | [ i ] -> Some (Exact i)
      | a :: b :: _ -> Some (Fold (a, b))
      | [] -> Some (Gap (at o1))

  let datetime_earliest r = match r with Exact i -> i | Fold (a, _) -> a | Gap i -> i

  (* the first instant in (lo, hi] whose offset differs from [lo]'s, given that [hi]'s does: a transition *)
  let tz_transition_in z lo hi =
    let o = tz_offset_at z lo in
    let rec go lo hi =
      if Wide.compare (Wide.sub hi lo) Wide.one <= 0 then hi
      else
        let mid = Wide.add lo (Wide.div (Wide.sub hi lo) (Wide.of_int 2)) in
        if tz_offset_at z mid = o then go mid hi else go lo mid
    in
    go lo hi

  (* the first instant whose local date is [date]. 00:00 is the first unless it falls in a gap:
     then the day began at the transition, also when the jump crosses midnight (23:30 -> 00:30) *)
  let datetime_start_of_day z date =
    match datetime_of_civil z date 0 0 0 with
    | Some (Gap i) ->
        let lo = Wide.sub i Wide.us_per_day in
        if tz_offset_at z lo = tz_offset_at z i then i else tz_transition_in z lo i
    | Some r -> datetime_earliest r
    | None -> Wide.mul (Wide.of_int date) Wide.us_per_day

  (* the first instant after [cur] whose local date is not [d], the date of [cur]: the next local midnight at
     the offset in force, unless a transition comes first and moves the date (assumes at most one transition
     between [cur] and that midnight, as [datetime_of_civil] does) *)
  let rec datetime_next_date_change z cur d =
    let o = tz_offset_at z cur in
    let m = Wide.sub (Wide.mul (Wide.of_int (d + 1)) Wide.us_per_day) (Wide.mul (Wide.of_int o) Wide.us_per_second) in
    if tz_offset_at z m = o then m
    else
      let t = tz_transition_in z cur m in
      let local = Wide.add t (Wide.mul (Wide.of_int (tz_offset_at z t)) Wide.us_per_second) in
      if Wide.to_int (Wide.fdiv local Wide.us_per_day) <> d then t else datetime_next_date_change z t d

  (* [from, till) cut at every change of the local date: (date, length) per run, so each instant is booked to
     its own [datetime_date]. A transition across midnight can repeat a date (a fall back from 00:01 to 23:01
     gives d, d+1, d, d+1) or skip one (a jump over a whole day) *)
  let datetime_split_days z from till =
    let rec go cur acc =
      if Wide.compare cur till >= 0 then Stdlib.List.rev acc
      else
        let d = Wide.to_int (Wide.fdiv (Wide.add cur (Wide.mul (Wide.of_int (tz_offset_at z cur)) Wide.us_per_second)) Wide.us_per_day) in
        let next = datetime_next_date_change z cur d in
        let stop = if Wide.compare next till < 0 then next else till in
        go stop ((d, Wide.sub stop cur) :: acc)
    in
    go from []

  let datetime_to_rfc3339 d =
    Stdlib.Printf.sprintf "%s-%02d-%02dT%02d:%02d:%02d%s%s" (year_string (datetime_year d)) (datetime_month d) (datetime_day d)
      (datetime_hour d) (datetime_minute d) (datetime_second d) (fraction_digits (datetime_micro d))
      (if d.off = 0 && d.zone = "UTC" then "Z" else offset_string d.off)

  (* RFC 5545 3.3.5 form 2, always UTC, whole seconds *)
  let datetime_to_basic d =
    let u = datetime_in_utc d.us in
    Stdlib.Printf.sprintf "%s%02d%02dT%02d%02d%02dZ" (year_string (datetime_year u)) (datetime_month u) (datetime_day u)
      (datetime_hour u) (datetime_minute u) (datetime_second u)

  (* the HTML datetime-local value: YYYY-MM-DDTHH:MM, ":SS" when the second is nonzero, no fraction *)
  let datetime_to_local_input d =
    let sec = datetime_second d in
    Stdlib.Printf.sprintf "%s-%02d-%02dT%02d:%02d%s" (year_string (datetime_year d)) (datetime_month d) (datetime_day d)
      (datetime_hour d) (datetime_minute d) (if sec = 0 then "" else Stdlib.Printf.sprintf ":%02d" sec)

  let datetime_of_local_input z s =
    let n = Stdlib.String.length s in
    if (n <> 16 && n <> 19) || Stdlib.String.get s 10 <> 'T' || Stdlib.String.get s 13 <> ':' || (n = 19 && Stdlib.String.get s 16 <> ':')
    then None
    else
      match ymd_at s 0 with
      | None -> None
      | Some date ->
          let h = digits_at s 11 2 and m = digits_at s 14 2 and sec = if n = 19 then digits_at s 17 2 else 0 in
          datetime_of_civil z date h m sec

  (* deriver hooks: show is RFC 3339 with the RFC 9557 zone suffix; eq/compare/hash the instant,
     then the zone name *)
  let datetime_pp_t f d = Format.fprintf f "%s[%s]" (datetime_to_rfc3339 d) d.zone
  let datetime_equal_t a b = Wide.equal a.us b.us && Stdlib.String.equal a.zone b.zone

  let datetime_compare_t a b =
    let c = Wide.compare a.us b.us in
    if c <> 0 then c else Stdlib.String.compare a.zone b.zone

  let datetime_hash_fold_t st d =
    let st = ((st * 31) + Wide.hash d.us) land max_int in
    ((st * 31) + Stdlib.Hashtbl.hash d.zone) land max_int
end

(* Route core: what (derive route-params) builds, and the fixed error body.
   A param's [enc] is the value's text (percent-encoding is the caller's, at use) and its [dec] a gate from
   request text; [shape] says what a field accepts and how it is written in a JSON body. [params.encode] gives
   each live field's wire name and texts in field order; [params.decode] reads them back through a lookup by
   wire name (the values in request order) and names the wire name in its message, never the request text.
   An int is the browser's: -2^31 .. 2^31-1 in canonical decimal. *)
module Route_core = struct
  type json = Num | Bool | Str | Raw

  type shape = { accepts : string; json : json }

  type 'v param = { info : shape; enc : 'v -> string; dec : string -> 'v option }

  type field = { name : string; wire : string; is_list : bool; shape : shape }

  type 'p params = { fields : field list; encode : 'p -> (string * string list) list; decode : (string -> string list) -> ('p, string) result }

  type code = Bad_params | No_route | Method_not_allowed | Unsupported_media | Server_error

  let int_of_text s =
    let n = Stdlib.String.length s in
    let neg = n > 0 && Stdlib.String.get s 0 = '-' in
    let d = if neg then 1 else 0 in
    let k = n - d in
    let digits = k >= 1 && Stdlib.String.for_all (fun c -> c >= '0' && c <= '9') (Stdlib.String.sub s d k) in
    if (not digits) || k > 10 || (k > 1 && Stdlib.String.get s d = '0') || (neg && k = 1 && Stdlib.String.get s d = '0') then None
    else if k = 10 && Stdlib.String.compare (Stdlib.String.sub s d 10) (if neg then "2147483648" else "2147483647") > 0 then None
    else Stdlib.int_of_string_opt s

  let int_param = { info = { accepts = "int"; json = Num }; enc = Stdlib.string_of_int; dec = int_of_text }

  let bool_param =
    { info = { accepts = "bool"; json = Bool };
      enc = (fun b -> if b then "true" else "false");
      dec = (fun s -> if s = "true" then Some true else if s = "false" then Some false else None) }

  let text_param = { info = { accepts = "text"; json = Str }; enc = (fun (s : string) -> s); dec = (fun (s : string) -> Some s) }
  let date_param = { info = { accepts = "date YYYY-MM-DD"; json = Str }; enc = Time.date_to_string; dec = Time.date_parse }

  let enum_param name (cases : (string * 'v) list) =
    { info = { accepts = name; json = Str };
      enc = (fun v -> match Stdlib.List.find_opt (fun (_, x) -> x = v) cases with Some (w, _) -> w | None -> abort "nl: Route.enum-param: value not in the case list");
      dec = (fun s -> Stdlib.List.assoc_opt s cases) }

  let field name wire (p : 'v param) = { name; wire; is_list = false; shape = p.info }
  let list_field name wire (p : 'v param) = { name; wire; is_list = true; shape = p.info }
  let put (p : 'v param) v = [ p.enc v ]
  let put_list (p : 'v param) vs = Stdlib.List.map p.enc vs
  let expected (p : 'v param) wire = Stdlib.Printf.sprintf "%s: expected %s" wire p.info.accepts

  let one (p : 'v param) wire vs =
    match vs with
    | [ s ] -> (match p.dec s with Some v -> Ok v | None -> Error (expected p wire))
    | [] -> Error (wire ^ ": missing")
    | _ -> Error (wire ^ ": repeated")

  let many (p : 'v param) wire vs =
    let rec go acc = function
      | [] -> Ok (Stdlib.List.rev acc)
      | s :: rest -> (match p.dec s with Some v -> go (v :: acc) rest | None -> Error (expected p wire))
    in
    go [] vs

  let json_field name wire = { name; wire; is_list = false; shape = { accepts = "JSON"; json = Raw } }

  let make fields encode decode = { fields; encode; decode }
  let encode_params (p : 'p params) v = p.encode v
  let decode_params (p : 'p params) get = p.decode get

  let code_text = function
    | Bad_params -> "bad-params"
    | No_route -> "no-route"
    | Method_not_allowed -> "method-not-allowed"
    | Unsupported_media -> "unsupported-media"
    | Server_error -> "server-error"

  let code_of_text = function
    | "bad-params" -> Some Bad_params
    | "no-route" -> Some No_route
    | "method-not-allowed" -> Some Method_not_allowed
    | "unsupported-media" -> Some Unsupported_media
    | "server-error" -> Some Server_error
    | _ -> None

  let error_json code text = Json_write.array [ Json_write.string "Route-error"; Json_write.string (code_text code); Json_write.string text ]

  let read_string s i =
    let n = Stdlib.String.length s in
    let b = Stdlib.Buffer.create 16 in
    let hex c = match c with '0' .. '9' -> Stdlib.Char.code c - 48 | 'a' .. 'f' -> Stdlib.Char.code c - 87 | 'A' .. 'F' -> Stdlib.Char.code c - 55 | _ -> -1 in
    let hex4 j =
      if j + 4 > n then -1
      else
        let a = hex (Stdlib.String.get s j) and c = hex (Stdlib.String.get s (j + 1)) in
        let d = hex (Stdlib.String.get s (j + 2)) and e = hex (Stdlib.String.get s (j + 3)) in
        if a < 0 || c < 0 || d < 0 || e < 0 then -1 else (a lsl 12) lor (c lsl 8) lor (d lsl 4) lor e
    in
    let add u =
      let byte x = Stdlib.Buffer.add_char b (Stdlib.Char.chr x) in
      if u < 0x80 then byte u
      else if u < 0x800 then (byte (0xC0 lor (u lsr 6)); byte (0x80 lor (u land 0x3F)))
      else if u < 0x10000 then (byte (0xE0 lor (u lsr 12)); byte (0x80 lor ((u lsr 6) land 0x3F)); byte (0x80 lor (u land 0x3F)))
      else (byte (0xF0 lor (u lsr 18)); byte (0x80 lor ((u lsr 12) land 0x3F)); byte (0x80 lor ((u lsr 6) land 0x3F)); byte (0x80 lor (u land 0x3F)))
    in
    let rec go j =
      if j >= n then None
      else
        match Stdlib.String.get s j with
        | '"' -> Some (Stdlib.Buffer.contents b, j + 1)
        | '\\' when j + 1 < n -> (
            let short c = Stdlib.Buffer.add_char b c; go (j + 2) in
            match Stdlib.String.get s (j + 1) with
            | '"' -> short '"'
            | '\\' -> short '\\'
            | '/' -> short '/'
            | 'b' -> short '\b'
            | 'f' -> short '\012'
            | 'n' -> short '\n'
            | 'r' -> short '\r'
            | 't' -> short '\t'
            | 'u' ->
                let u = hex4 (j + 2) in
                if u < 0 || (u >= 0xDC00 && u <= 0xDFFF) then None
                else if u >= 0xD800 && u <= 0xDBFF then
                  if j + 12 <= n && Stdlib.String.get s (j + 6) = '\\' && Stdlib.String.get s (j + 7) = 'u' then
                    let l = hex4 (j + 8) in
                    if l >= 0xDC00 && l <= 0xDFFF then (add (0x10000 + ((u - 0xD800) lsl 10) + (l - 0xDC00)); go (j + 12)) else None
                  else None
                else (add u; go (j + 6))
            | _ -> None)
        | c when Stdlib.Char.code c < 0x20 -> None
        | c -> Stdlib.Buffer.add_char b c; go (j + 1)
    in
    if i < n && Stdlib.String.get s i = '"' then go (i + 1) else None

  let error_of_json s =
    let n = Stdlib.String.length s in
    let rec ws i = if i < n && (match Stdlib.String.get s i with ' ' | '\t' | '\n' | '\r' -> true | _ -> false) then ws (i + 1) else i in
    let lit c i = let i = ws i in if i < n && Stdlib.String.get s i = c then Some (i + 1) else None in
    let str i = read_string s (ws i) in
    let ( let* ) = Stdlib.Option.bind in
    let* i = lit '[' 0 in
    let* tag, i = str i in
    let* i = lit ',' i in
    let* c, i = str i in
    let* code = code_of_text c in
    let* i = lit ',' i in
    let* text, i = str i in
    let* i = lit ']' i in
    if tag = "Route-error" && ws i = n then Some (code, text) else None

  type seg = Lit of string | Param of string

  let lit_byte c = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' -> true | _ -> false

  let param_name s =
    s <> ""
    && (match Stdlib.String.get s 0 with 'a' .. 'z' -> true | _ -> false)
    && Stdlib.String.for_all (fun c -> match c with 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false) s

  let clip_seg s = if Stdlib.String.length s <= 24 then s else Stdlib.String.sub s 0 21 ^ "..."

  let parse_pattern s =
    let n = Stdlib.String.length s in
    if n = 0 then Error "the pattern is empty"
    else if Stdlib.String.get s 0 <> '/' then Error "a pattern starts with /"
    else if n = 1 then Ok []
    else
      let rec go acc seen parts =
        match parts with
        | [] -> Ok (Stdlib.List.rev acc)
        | "" :: _ -> Error "a pattern has no empty segment (// or a trailing /)"
        | p :: rest ->
            if Stdlib.String.get p 0 = ':' then
              let name = Stdlib.String.sub p 1 (Stdlib.String.length p - 1) in
              if not (param_name name) then Error ("`" ^ clip_seg p ^ "` is not a parameter: write :name (a-z, 0-9, -)")
              else if Stdlib.List.mem name seen then Error ("`:" ^ clip_seg name ^ "` appears twice")
              else go (Param name :: acc) (name :: seen) rest
            else if p = "." || p = ".." then Error "a pattern segment is never . or .."
            else if Stdlib.String.for_all lit_byte p then go (Lit p :: acc) seen rest
            else Error ("segment `" ^ clip_seg p ^ "` has a byte outside a-z A-Z 0-9 - . _ ~")
      in
      go [] [] (Stdlib.String.split_on_char '/' (Stdlib.String.sub s 1 (n - 1)))
end

(* Deployments: one environment selected once from NL_DEPLOY, every field together.
   Stdlib only and inlined in module mode (it enters the melange core too); the environment lookup and the test
   mark are parameters here, read by Nl_rt_eio.deploy_select. A settings value carries its environment's name
   (the nl phantom is erased) and whether the site has that environment at all ([no_*]). *)
module Deploy = struct
  type settings = { env_name : string; available : bool; host : string; port : int; database : string; user : string; password_env : string }
  [@@warning "-69"]

  type table = { dev : settings; test : settings; staging : settings; prod : settings } [@@warning "-69"]

  type selected = Dev of settings | Test of settings | Staging of settings | Prod of settings [@@warning "-37"]

  type error = Unset | Unknown of string | Unavailable of string | Under_test of string | Password_unset of string
  [@@warning "-37"]

  let make env_name ~host ~port ~database ~user ~password_env = { env_name; available = true; host; port; database; user; password_env }
  let dev_settings ~host ~port ~database ~user ~password_env = make "dev" ~host ~port ~database ~user ~password_env
  let test_settings ~host ~port ~database ~user ~password_env = make "test" ~host ~port ~database ~user ~password_env
  let staging_settings ~host ~port ~database ~user ~password_env = make "staging" ~host ~port ~database ~user ~password_env
  let prod_settings ~host ~port ~database ~user ~password_env = make "prod" ~host ~port ~database ~user ~password_env
  let absent env_name = { env_name; available = false; host = ""; port = 0; database = ""; user = ""; password_env = "" }
  let no_dev = absent "dev"
  let no_test = absent "test"
  let no_staging = absent "staging"
  let no_prod = absent "prod"
  let make_table ~dev ~test ~staging ~prod = { dev; test; staging; prod }
  let env_of_string s = match s with "dev" | "test" | "staging" | "prod" -> Some s | _ -> None

  let clip n s =
    if Stdlib.String.length s <= n then s
    else
      let rec back k = if k > 0 && Stdlib.Char.code (Stdlib.String.get s k) land 0xC0 = 0x80 then back (k - 1) else k in
      Stdlib.String.sub s 0 (back n)

  let select_with ~(getenv : string -> string option) ~under_test (t : table) =
    match getenv "NL_DEPLOY" with
    | None -> Error Unset
    | Some v -> (
        let pick name s arm =
          if under_test && not (Stdlib.String.equal name "test") then Error (Under_test name)
          else if s.available then Ok (arm s)
          else Error (Unavailable name)
        in
        match v with
        | "dev" -> pick "dev" t.dev (fun s -> Dev s)
        | "test" -> pick "test" t.test (fun s -> Test s)
        | "staging" -> pick "staging" t.staging (fun s -> Staging s)
        | "prod" -> pick "prod" t.prod (fun s -> Prod s)
        | _ -> Error (Unknown (clip 40 v)))

  let marked ~(getenv : string -> string option) ~in_process =
    in_process || match getenv "NL_TEST_CHILD" with Some "1" -> true | Some _ | None -> false

  let check ~(getenv : string -> string option) ~under_test (s : settings) =
    if not s.available then Error (Unavailable s.env_name)
    else if under_test && not (Stdlib.String.equal s.env_name "test") then Error (Under_test s.env_name)
    else match getenv s.password_env with None | Some "" -> Error (Password_unset s.password_env) | Some p -> Ok p

  let name_of = function Dev _ -> "dev" | Test _ -> "test" | Staging _ -> "staging" | Prod _ -> "prod"
  let host s = s.host
  let port s = s.port
  let database s = s.database
  let user s = s.user
  let password_env s = s.password_env

  let pp_error f = function
    | Unset -> Pp.ctor f "Unset" []
    | Unknown s -> Pp.ctor f "Unknown" [ (fun f -> Pp.string f s) ]
    | Unavailable s -> Pp.ctor f "Unavailable" [ (fun f -> Pp.string f s) ]
    | Under_test s -> Pp.ctor f "Under-test" [ (fun f -> Pp.string f s) ]
    | Password_unset s -> Pp.ctor f "Password-unset" [ (fun f -> Pp.string f s) ]

  let equal_error (a : error) (b : error) = a = b
end

(* Typed SQL, the pure half: the lexer that rewrites @name placeholders to
   $N, the values sent and the rows read back, the query record. Stdlib only and inlined in module mode; the
   connections are nl_rt.sql's (Nl_rt_sql). nl/lib/sql/sql_text.ml is a verbatim copy of the lexer, from
   [type token] to [declare_params], the T-SQL twin and the parameter types included; tests/unit/test_rt_inline.ml
   checks it. *)
module Sql = struct
  (* a token: a word (lowercased; keywords and identifiers alike), a quoted identifier (with its quotes), a placeholder (its name, the offset of its
     [@] and the offset after it), a [$1]-style positional (as written), an operator run or punctuation, or a literal (a
     string, a dollar-quoted body, a number); comments and blanks are dropped *)
  type token = Word of string | Quoted of string | Param of string * int * int | Positional of string | Op of string | Lit [@@warning "-37"]

  let is_digit c = c >= '0' && c <= '9'
  let ident_start c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c >= '\128'
  let ident_char c = ident_start c || is_digit c || c = '$'
  let param_start c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
  let param_char c = param_start c || is_digit c || c = '.'
  let op_char c = Stdlib.String.contains "+-*/<>=~!@#%^&|`?" c

  let tokens s =
    let n = Stdlib.String.length s in
    let at i = if i < n then Stdlib.String.get s i else '\000' in
    let rec run p i = if i < n && p (at i) then run p (i + 1) else i in
    let rec quoted q i =
      if i >= n then n else if at i = q then if at (i + 1) = q then quoted q (i + 2) else i + 1 else quoted q (i + 1)
    in
    let rec escaped i =
      if i >= n then n
      else if at i = '\\' then escaped (i + 2)
      else if at i = '\'' then if at (i + 1) = '\'' then escaped (i + 2) else i + 1
      else escaped (i + 1)
    in
    let rec comment depth i =
      if i >= n then n
      else if at i = '*' && at (i + 1) = '/' then if depth = 1 then i + 2 else comment (depth - 1) (i + 2)
      else if at i = '/' && at (i + 1) = '*' then comment (depth + 1) (i + 2)
      else comment depth (i + 1)
    in
    let rec closing tag i =
      let m = Stdlib.String.length tag in
      if i + m > n then n else if Stdlib.String.sub s i m = tag then i + m else closing tag (i + 1)
    in
    let rec op i =
      if i >= n || not (op_char (at i)) then i
      else if at i = '@' && param_start (at (i + 1)) then i
      else if (at i = '-' && at (i + 1) = '-') || (at i = '/' && at (i + 1) = '*') then i
      else op (i + 1)
    in
    let rec go i acc =
      if i >= n then Stdlib.List.rev acc
      else
        let c = at i in
        if c = '\'' then go (quoted '\'' (i + 1)) (Lit :: acc)
        else if c = '"' then
          let j = quoted '"' (i + 1) in
          go j (Quoted (Stdlib.String.sub s i (j - i)) :: acc)
        else if (c = 'e' || c = 'E') && at (i + 1) = '\'' then go (escaped (i + 2)) (Lit :: acc)
        else if c = '-' && at (i + 1) = '-' then go (run (fun c -> c <> '\n') i) acc
        else if c = '/' && at (i + 1) = '*' then go (comment 1 (i + 2)) acc
        else if c = '@' && param_start (at (i + 1)) then
          let j = run param_char (i + 1) in
          let j = if at j = '?' then j + 1 else j in
          go j (Param (Stdlib.String.sub s (i + 1) (j - i - 1), i, j) :: acc)
        else if c = '$' && is_digit (at (i + 1)) then
          let j = run is_digit (i + 1) in
          go j (Positional (Stdlib.String.sub s i (j - i)) :: acc)
        else if c = '$' then
          let j = if ident_start (at (i + 1)) then run (fun c -> c <> '$' && ident_char c) (i + 1) else i + 1 in
          if at j = '$' then go (closing (Stdlib.String.sub s i (j + 1 - i)) (j + 1)) (Lit :: acc) else go (i + 1) (Op "$" :: acc)
        else if ident_start c then
          let j = run ident_char i in
          go j (Word (Stdlib.String.lowercase_ascii (Stdlib.String.sub s i (j - i))) :: acc)
        else if is_digit c then
          let num c = ident_char c || c = '.' in
          let rec digits i = if i < n && num (at i) && not ((at i = 'e' || at i = 'E') && at (i + 1) = '\'') then digits (i + 1) else i in
          go (digits i) (Lit :: acc)
        else if op_char c then
          let j = op (i + 1) in
          go j (Op (Stdlib.String.sub s i (j - i)) :: acc)
        else if c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012' then go (i + 1) acc
        else go (i + 1) (Op (Stdlib.String.make 1 c) :: acc)
    in
    go 0 []

  let placeholders s = Stdlib.List.filter_map (function Param (p, i, j) -> Some (p, i, j) | _ -> None) (tokens s)

  let rewrite s =
    let ps = placeholders s in
    let names = Stdlib.List.fold_left (fun acc (p, _, _) -> if Stdlib.List.mem p acc then acc else acc @ [ p ]) [] ps in
    let index p =
      let rec go k = function [] -> k | x :: t -> if x = p then k else go (k + 1) t in
      go 1 names
    in
    let b = Stdlib.Buffer.create (Stdlib.String.length s) in
    let last =
      Stdlib.List.fold_left
        (fun pos (p, i, j) ->
          Stdlib.Buffer.add_string b (Stdlib.String.sub s pos (i - pos));
          Stdlib.Buffer.add_string b ("$" ^ Stdlib.string_of_int (index p));
          j)
        0 ps
    in
    Stdlib.Buffer.add_string b (Stdlib.String.sub s last (Stdlib.String.length s - last));
    (Stdlib.Buffer.contents b, names)

  let has_dollar_positional s = Stdlib.List.exists (function Positional _ -> true | _ -> false) (tokens s)

  let first_positional s = Stdlib.List.find_map (function Positional p -> Some p | _ -> None) (tokens s)

  let write_keywords =
    [ "insert"; "update"; "delete"; "merge"; "truncate"; "create"; "alter"; "drop"; "grant"; "revoke"; "call"; "copy"; "lock";
      "vacuum"; "refresh"; "reindex"; "cluster"; "do" ]

  let write_keyword s =
    let rec go = function
      | [] -> None
      | Word "for" :: Word ("update" | "share") :: rest
      | Word "for" :: Word "no" :: Word "key" :: Word "update" :: rest
      | Word "for" :: Word "key" :: Word "share" :: rest ->
          go rest
      | Word w :: _ when Stdlib.List.mem w write_keywords -> Some w
      | _ :: rest -> go rest
    in
    go (tokens s)

  let like_params s =
    let rec operand acc = function
      | Param (p, _, _) :: rest -> more (if Stdlib.List.mem p acc then acc else p :: acc) rest
      | (Lit | Word _ | Quoted _) :: rest -> more acc rest
      | rest -> (acc, rest)
    and more acc = function
      | Op ":" :: Op ":" :: Word _ :: rest -> more acc rest
      | Op "||" :: rest -> operand acc rest
      | rest -> (acc, rest)
    in
    let rec go acc = function
      | [] -> Stdlib.List.rev acc
      | Word ("like" | "ilike") :: rest | Word "similar" :: Word "to" :: rest -> (
          match operand acc rest with
          | _, (Word "escape" :: _ as rest) -> go acc rest
          | acc, rest -> go acc rest)
      | _ :: rest -> go acc rest
    in
    go [] (tokens s)

  let read_head s =
    let rec unlock = function
      | Word "for" :: Word ("update" | "share") :: rest
      | Word "for" :: Word "no" :: Word "key" :: Word "update" :: rest
      | Word "for" :: Word "key" :: Word "share" :: rest ->
          unlock rest
      | t :: rest -> t :: unlock rest
      | [] -> []
    in
    let rec split d cur acc = function
      | [] -> Stdlib.List.rev (if cur = [] then acc else Stdlib.List.rev cur :: acc)
      | Op ";" :: rest when d = 0 -> split d [] (if cur = [] then acc else Stdlib.List.rev cur :: acc) rest
      | (Op "(" as t) :: rest -> split (d + 1) (t :: cur) acc rest
      | (Op ")" as t) :: rest -> split (d - 1) (t :: cur) acc rest
      | t :: rest -> split d (t :: cur) acc rest
    in
    let dml = function Word ("insert" | "update" | "delete" | "merge") -> true | _ -> false in
    let analyze = function Word ("analyze" | "analyse") -> true | _ -> false in
    let rec into d = function
      | [] -> false
      | Op "(" :: rest -> into (d + 1) rest
      | Op ")" :: rest -> into (d - 1) rest
      | Word "into" :: _ when d = 0 -> true
      | _ :: rest -> into d rest
    in
    let rec main d = function
      | [] -> []
      | Op "(" :: rest -> main (d + 1) rest
      | Op ")" :: rest -> main (d - 1) rest
      | Word ("select" | "values" | "table" | "insert" | "update" | "delete" | "merge") :: _ as t when d = 0 -> t
      | _ :: rest -> main d rest
    in
    let rec options = function [] | Op ")" :: _ -> [] | t :: rest -> t :: options rest in
    let read st =
      let st = unlock st in
      match st with
      | Word "explain" :: Op "(" :: rest -> not (Stdlib.List.exists analyze (options rest))
      | Word "explain" :: t :: _ -> not (analyze t)
      | Word ("select" | "values" | "table" | "show") :: _ -> not (Stdlib.List.exists dml st || into 0 st)
      | Word "with" :: rest -> (
          match main 0 rest with
          | Word ("select" | "values" | "table") :: _ as m -> not (Stdlib.List.exists dml st || into 0 m)
          | _ -> false)
      | _ -> false
    in
    match split 0 [] [] (tokens s) with [] -> false | sts -> Stdlib.List.for_all read sts

  let statement s =
    let name = function Word a | Quoted a -> Some a | _ -> None in
    let target = function
      | a :: Op "." :: b :: _ when name a <> None && name b <> None -> Some (Stdlib.Option.get (name a) ^ "." ^ Stdlib.Option.get (name b))
      | a :: _ -> name a
      | [] -> None
    in
    let rec go d cte = function
      | [] -> if cte then `Write None else `Other
      | Op "(" :: rest -> go (d + 1) cte rest
      | Op ")" :: rest -> go (d - 1) cte rest
      | Word "for" :: Word ("update" | "share") :: rest
      | Word "for" :: Word "no" :: Word "key" :: Word "update" :: rest
      | Word "for" :: Word "key" :: Word "share" :: rest ->
          go d cte rest
      | Word ("insert" | "update" | "delete" | "merge") :: rest when d > 0 -> go d true rest
      | Word "select" :: _ when d = 0 -> if cte then `Write None else `Other
      | Word w :: rest when d = 0 && Stdlib.List.mem w write_keywords -> (
          if cte then `Write None
          else
            match (w, rest) with
            | "insert", Word "into" :: t | "update", Word "only" :: t | "delete", Word "from" :: Word "only" :: t -> `Write (target t)
            | "update", t | "delete", Word "from" :: t -> `Write (target t)
            | _ -> `Write None)
      | _ :: rest -> go d cte rest
    in
    if read_head s then `Read else go 0 false (tokens s)

  let counted s =
    let rec group d = function
      | Op "(" :: rest -> group (d + 1) rest
      | Op ")" :: rest -> if d = 1 then Some rest else group (d - 1) rest
      | _ :: rest -> group d rest
      | [] -> None
    in
    let rec ctes = function
      | (Word _ | Quoted _) :: rest -> (
          let rest = match rest with Op "(" :: _ -> group 0 rest | _ -> Some rest in
          match rest with
          | Some (Word "as" :: rest) -> (
              let rest = match rest with Word "not" :: Word "materialized" :: r | Word "materialized" :: r -> r | r -> r in
              match rest with
              | Op "(" :: _ -> (
                  match group 0 rest with Some (Op "," :: rest) -> ctes rest | Some rest -> Some rest | None -> None)
              | _ -> None)
          | _ -> None)
      | _ -> None
    in
    let rec bare d = function
      | [] -> true
      | Op "(" :: rest -> bare (d + 1) rest
      | Op ")" :: rest -> bare (d - 1) rest
      | Word "returning" :: _ when d = 0 -> false
      | _ :: rest -> bare d rest
    in
    let head = function Word ("insert" | "update" | "delete" | "merge") :: rest -> bare 0 rest | _ -> false in
    match tokens s with
    | Word "with" :: rest -> (
        let rest = match rest with Word "recursive" :: r -> r | r -> r in
        match ctes rest with Some rest -> head rest | None -> false)
    | ts -> head ts

  (* the T-SQL lexer twin: its own token kinds ([bracket] and "quoted" identifiers are Tname, @@name is
     Tsys and never a placeholder, #temp is Ttemp, a line-alone GO is Tgo (offset of its G, the
     repeat count, 1 when absent)); declared locals and exec formals are not
     placeholders; the rewrite is positional @pN; tsql_kind sorts a text into read/write/batch, DDL or a refusal *)
  type tsql_token = Tword of string | Tname of string | Tparam of string * int * int | Tsys of string | Ttemp of string | Tgo of int * int | Top of string | Tlit [@@warning "-37"]

  let tsql_tokens s =
    let n = Stdlib.String.length s in
    let at i = if i < n then Stdlib.String.get s i else '\000' in
    let rec run p i = if i < n && p (at i) then run p (i + 1) else i in
    let rec quoted q i =
      if i >= n then n else if at i = q then if at (i + 1) = q then quoted q (i + 2) else i + 1 else quoted q (i + 1)
    in
    let rec comment depth i =
      if i >= n then n
      else if at i = '*' && at (i + 1) = '/' then if depth = 1 then i + 2 else comment (depth - 1) (i + 2)
      else if at i = '/' && at (i + 1) = '*' then comment (depth + 1) (i + 2)
      else comment depth (i + 1)
    in
    let blank c = c = ' ' || c = '\t' || c = '\r' || c = '\012' in
    let line_alone i j =
      let rec back k = k < 0 || at k = '\n' || (blank (at k) && back (k - 1)) in
      let rec ahead k = k >= n || at k = '\n' || (at k = '-' && at (k + 1) = '-') || ((blank (at k) || is_digit (at k)) && ahead (k + 1)) in
      back (i - 1) && ahead j
    in
    let op_char c = Stdlib.String.contains "+-*/<>=~!%^&|" c in
    let rec op i =
      if i >= n || not (op_char (at i)) then i
      else if (at i = '-' && at (i + 1) = '-') || (at i = '/' && at (i + 1) = '*') then i
      else op (i + 1)
    in
    let rec go i acc =
      if i >= n then Stdlib.List.rev acc
      else
        let c = at i in
        if c = '\'' then go (quoted '\'' (i + 1)) (Tlit :: acc)
        else if (c = 'n' || c = 'N') && at (i + 1) = '\'' then go (quoted '\'' (i + 2)) (Tlit :: acc)
        else if c = '"' || c = '[' then
          let j = quoted (if c = '"' then '"' else ']') (i + 1) in
          go j (Tname (Stdlib.String.sub s i (j - i)) :: acc)
        else if c = '-' && at (i + 1) = '-' then go (run (fun c -> c <> '\n') i) acc
        else if c = '/' && at (i + 1) = '*' then go (comment 1 (i + 2)) acc
        else if c = '@' && at (i + 1) = '@' then
          let j = run ident_char (i + 2) in
          go j (Tsys (Stdlib.String.lowercase_ascii (Stdlib.String.sub s i (j - i))) :: acc)
        else if c = '@' && param_start (at (i + 1)) then
          let j = run param_char (i + 1) in
          let j = if at j = '?' then j + 1 else j in
          go j (Tparam (Stdlib.String.sub s (i + 1) (j - i - 1), i, j) :: acc)
        else if c = '#' then
          let j = run (fun c -> c = '#' || ident_char c) (i + 1) in
          go j (Ttemp (Stdlib.String.sub s i (j - i)) :: acc)
        else if ident_start c || c = '$' then
          let j = run ident_char (i + 1) in
          let w = Stdlib.String.lowercase_ascii (Stdlib.String.sub s i (j - i)) in
          if w = "go" && line_alone i j then
            let k = run blank j in
            let e = run is_digit k in
            let count = if e = k then 1 else Stdlib.Option.value (Stdlib.int_of_string_opt (Stdlib.String.sub s k (e - k))) ~default:0 in
            go (run (fun c -> c <> '\n') j) (Tgo (i, count) :: acc)
          else go j (Tword w :: acc)
        else if is_digit c then go (run (fun c -> ident_char c || c = '.') i) (Tlit :: acc)
        else if op_char c then
          let j = op (i + 1) in
          go j (Top (Stdlib.String.sub s i (j - i)) :: acc)
        else if blank c || c = '\n' then go (i + 1) acc
        else go (i + 1) (Top (Stdlib.String.make 1 c) :: acc)
    in
    go 0 []

  let tsql_heads =
    [ "select"; "insert"; "update"; "delete"; "merge"; "with"; "declare"; "set"; "if"; "else"; "while"; "begin"; "end"; "exec"; "execute";
      "return"; "print"; "raiserror"; "throw"; "waitfor"; "goto"; "break"; "continue" ]

  let tsql_keywords =
    [ "add"; "alter"; "backup"; "begin"; "break"; "bulk"; "checkpoint"; "close"; "commit"; "continue"; "create"; "dbcc"; "deallocate";
      "declare"; "delete"; "deny"; "drop"; "dump"; "end"; "exec"; "execute"; "fetch"; "goto"; "grant"; "if";
      "insert"; "kill"; "load"; "merge"; "open"; "print"; "raiserror"; "readtext"; "receive"; "reconfigure"; "restore"; "return"; "revert";
      "revoke"; "rollback"; "save"; "select"; "send"; "set"; "setuser"; "shutdown"; "throw"; "truncate"; "update"; "updatetext"; "use";
      "waitfor"; "while"; "with"; "writetext" ]

  let tsql_locals s =
    let add p acc =
      let p = Stdlib.String.lowercase_ascii p in
      if Stdlib.List.mem p acc then acc else acc @ [ p ]
    in
    let rec go decl d acc = function
      | [] -> acc
      | Tword "declare" :: Tparam (p, _, _) :: rest -> go true 0 (add p acc) rest
      | Top "(" :: rest -> go decl (d + 1) acc rest
      | Top ")" :: rest -> go decl (d - 1) acc rest
      | Top "," :: Tparam (p, _, _) :: rest when decl && d = 0 -> go decl d (add p acc) rest
      | Top ";" :: rest -> go false d acc rest
      | Tword w :: rest when d = 0 && Stdlib.List.mem w tsql_heads -> go false d acc rest
      | _ :: rest -> go decl d acc rest
    in
    go false 0 [] (tsql_tokens s)

  (* the placeholders: exec formals (@f = ..) and declared locals excluded; a name declared anywhere in the text is a
     local everywhere, before its declare too.
     `=-` lexes as one operator token; the formal rule tests the token's first character *)
  let tsql_placeholders s =
    let locals = tsql_locals s in
    let rec go exec acc = function
      | [] -> Stdlib.List.rev acc
      | Tword ("exec" | "execute") :: rest -> go true acc rest
      | Tword w :: rest when Stdlib.List.mem w tsql_heads -> go false acc rest
      | Top ";" :: rest -> go false acc rest
      | Tparam _ :: Top o :: rest when exec && Stdlib.String.length o > 0 && Stdlib.String.get o 0 = '=' -> go exec acc rest
      | Tparam (p, i, j) :: rest when not (Stdlib.List.mem (Stdlib.String.lowercase_ascii p) locals) -> go exec ((p, i, j) :: acc) rest
      | _ :: rest -> go exec acc rest
    in
    go false [] (tsql_tokens s)

  let tsql_rewrite s =
    let ps = tsql_placeholders s in
    let names = Stdlib.List.fold_left (fun acc (p, _, _) -> if Stdlib.List.mem p acc then acc else acc @ [ p ]) [] ps in
    let index p =
      let rec go k = function [] -> k | x :: t -> if x = p then k else go (k + 1) t in
      go 1 names
    in
    let b = Stdlib.Buffer.create (Stdlib.String.length s) in
    let last =
      Stdlib.List.fold_left
        (fun pos (p, i, j) ->
          Stdlib.Buffer.add_string b (Stdlib.String.sub s pos (i - pos));
          Stdlib.Buffer.add_string b ("@p" ^ Stdlib.string_of_int (index p));
          j)
        0 ps
    in
    Stdlib.Buffer.add_string b (Stdlib.String.sub s last (Stdlib.String.length s - last));
    (Stdlib.Buffer.contents b, names)

  let tsql_refusal s =
    let rec go = function
      | [] -> None
      | Ttemp _ :: _ -> Some "a `#temp` table is session state a pooled connection does not keep and describe cannot read: use a table variable"
      | Tgo _ :: _ -> Some "`GO` is a client batch separator, not T-SQL: one query is one batch"
      | Tword "set" :: rest -> (
          let rec options acc = function
            | Tword w :: Top "," :: more -> options (w :: acc) more
            | Tword w :: Tword ("on" | "off") :: _ -> Some (w :: acc)
            | _ -> None
          in
          match options [] rest with
          | Some ws when Stdlib.List.mem "nocount" ws -> Some "`set nocount` hides the row counts nl reads: remove it"
          | Some ws when Stdlib.List.mem "implicit_transactions" ws || Stdlib.List.mem "ansi_defaults" ws ->
              Some
                "`set implicit_transactions` or `set ansi_defaults` leaves later writes uncommitted on a pooled connection: use `Mssql.transaction`"
          | _ -> go rest)
      | Tword "begin" :: Tword ("tran" | "transaction" | "distributed") :: _
      | Tword "save" :: Tword ("tran" | "transaction") :: _
      | Tword ("commit" | "rollback") :: _ ->
          Some "transaction control (`begin tran`, `commit`, `rollback`) in a query text: use `Mssql.transaction`"
      | _ :: rest -> go rest
    in
    go (tsql_tokens s)

  let tsql_kind s =
    match tsql_refusal s with
    | Some r -> `Refused r
    | None -> (
        let ddl = ref false and batch = ref false and count = ref 0 and head = ref "" and main = ref "" in
        let setok = ref false and source = ref false and cases = ref 0 and offset = ref false in
        let statement w =
          offset := false;
          if !head <> "with" then count := !count + 1;
          head := w;
          main := w
        in
        let rec go d = function
          | [] -> ()
          | Top ";" :: rest ->
              head := "";
              offset := false;
              go d rest
          | Top "(" :: rest -> go (d + 1) rest
          | Top ")" :: rest -> go (d - 1) rest
          | Tword "case" :: rest ->
              cases := !cases + 1;
              go d rest
          | Tword "end" :: rest when !cases > 0 ->
              cases := !cases - 1;
              go d rest
          | Tword "else" :: rest when !cases > 0 -> go d rest
          | _ :: rest when d > 0 -> go d rest
          | Tword ("union" | "except" | "intersect") :: Tword "all" :: Tword "select" :: rest
          | Tword ("union" | "except" | "intersect") :: Tword "select" :: rest ->
              go d rest
          | Tword ("create" | "alter" | "drop" | "truncate" | "grant" | "revoke" | "deny") :: rest ->
              ddl := true;
              go d rest
          | Tword "with" :: rest when !head = "" ->
              count := !count + 1;
              head := "with";
              go d rest
          | Tword "into" :: rest when !head = "select" ->
              ddl := true;
              go d rest
          | Tword ("values" | "default") :: rest ->
              source := false;
              go d rest
          | Tword "select" :: rest when !head = "insert" && !source ->
              source := false;
              go d rest
          | Tword ("select" | "insert" | "update" | "delete" | "merge" as w) :: rest ->
              if w = "update" then setok := true;
              if w = "insert" then source := true;
              if !head <> "merge" then statement w;
              go d rest
          | Tword "set" :: rest when !setok ->
              setok := false;
              go d rest
          | Tword w :: rest when w <> "with" && Stdlib.List.mem w tsql_heads ->
              batch := true;
              count := !count + 1;
              head := w;
              go d rest
          | Tword "offset" :: rest ->
              offset := true;
              go d rest
          | Tword ("rows" | "row") :: Tword "fetch" :: rest when !offset -> go d rest
          | Tword ("enable" | "disable") :: Tword "trigger" :: rest | Tword ("move" | "get") :: Tword "conversation" :: rest ->
              batch := true;
              go d rest
          | Tword w :: rest when w <> "with" && Stdlib.List.mem w tsql_keywords ->
              batch := true;
              go d rest
          | _ :: rest ->
              if !head = "" then batch := true;
              go d rest
        in
        go 0 (tsql_tokens s);
        if !ddl then `Ddl
        else if !batch || !count <> 1 then `Batch
        else match !main with "select" -> `Read | "insert" | "update" | "delete" | "merge" -> `Write | _ -> `Batch)

  let tsql_counted s =
    let rec output d = function
      | [] -> false
      | Top "(" :: rest -> output (d + 1) rest
      | Top ")" :: rest -> output (d - 1) rest
      | Tword "output" :: _ when d = 0 -> true
      | _ :: rest -> output d rest
    in
    tsql_kind s = `Write && not (output 0 (tsql_tokens s))

  (* the read batch is a positive whitelist over depth-0 tokens (parenthesised groups and
     case..end folded to one token), split on statement head words, not on `;`; None when accepted. A standalone
     server ignores fReadOnlyIntent, so this walk is the whole guard; 03 §4.10 records the limitation *)
  let tsql_read_batch ~many s =
    let refuse w =
      let rec cut k = if k > 0 && Stdlib.Char.code (Stdlib.String.get w k) land 0xC0 = 0x80 then cut (k - 1) else k in
      let w = if Stdlib.String.length w > 30 then Stdlib.String.sub w 0 (cut 30) ^ "..." else w in
      Some ("`" ^ (if many then "read-flat-query" else "read-batch-query") ^ "` holds declare, set @local, select, with, if/else, begin/end: `" ^ w ^ "` is refused")
    in
    let stops =
      [ "truncate"; "waitfor"; "while"; "goto"; "raiserror"; "print"; "return"; "throw"; "open"; "fetch"; "close"; "deallocate";
        "kill"; "dbcc"; "backup"; "restore"; "bulk"; "use"; "checkpoint"; "reconfigure"; "shutdown";
        "create"; "alter"; "drop"; "grant"; "revoke"; "deny"; "output" ]
    in
    let rec group d = function
      | Top "(" :: rest -> group (d + 1) rest
      | Top ")" :: rest -> if d <= 1 then rest else group (d - 1) rest
      | _ :: rest -> group d rest
      | [] -> []
    in
    let rec case_end d = function
      | Tword "case" :: rest -> case_end (d + 1) rest
      | Tword "end" :: rest -> if d <= 1 then rest else case_end (d - 1) rest
      | (Top "(" :: _) as ts -> case_end d (group 0 ts)
      | _ :: rest -> case_end d rest
      | [] -> []
    in
    let rec flat acc = function
      | [] -> Stdlib.List.rev acc
      | (Top "(" :: _) as ts -> flat (Tlit :: acc) (group 0 ts)
      | (Tword "case" :: _) as ts -> flat (Tlit :: acc) (case_end 0 ts)
      | t :: rest -> flat (t :: acc) rest
    in
    let boundary prev seen = function
      | Top ";" :: _ -> true
      | Tword "select" :: _ -> ( match prev with Some (Tword ("union" | "except" | "intersect" | "all")) -> false | _ -> true)
      | Tword "fetch" :: _ -> (
          match prev with Some (Tword ("rows" | "row")) when Stdlib.List.mem (Tword "offset") seen -> false | _ -> true)
      | Tword "with" :: Tlit :: _ -> false
      | Tword "with" :: Tword "ties" :: _ -> false
      | Tword ("enable" | "disable") :: Tword "trigger" :: _ | Tword ("move" | "get") :: Tword "conversation" :: _ -> true
      | Tword w :: _ -> Stdlib.List.mem w tsql_heads || Stdlib.List.mem w tsql_keywords || Stdlib.List.mem w stops
      | _ -> false
    in
    let rec until prev acc = function
      | ts when ts <> [] && boundary prev acc ts -> (Stdlib.List.rev acc, ts)
      | [] -> (Stdlib.List.rev acc, [])
      | t :: rest -> until (Some t) (t :: acc) rest
    in
    let assigns ts =
      let rec lead = function Tword ("distinct" | "all") :: r -> lead r | Tword "top" :: Tlit :: r -> lead r | r -> r in
      match lead ts with Tparam _ :: Top o :: _ -> Stdlib.String.contains o '=' | _ -> false
    in
    let rec bad_decl = function
      | Tparam _ :: Tword "as" :: Tword (("table" | "cursor") as w) :: _ | Tparam _ :: Tword (("table" | "cursor") as w) :: _ -> Some w
      | _ :: rest -> bad_decl rest
      | [] -> None
    in
    let retrievals = ref 0 and pending = ref false and blocks = ref [] in
    let rec go ts =
      let ctl = !pending || Stdlib.List.mem true !blocks in
      match ts with
      | [] -> None
      | Top ";" :: rest -> go rest
      | Tword "declare" :: rest -> (
          pending := false;
          let seg, rest = until None [] rest in
          match seg with
          | Tparam _ :: _ -> ( match bad_decl seg with Some w -> refuse w | None -> go rest)
          | _ -> if Stdlib.List.mem (Tword "cursor") seg then refuse "cursor" else refuse "declare")
      | Tword "set" :: rest -> (
          pending := false;
          match rest with
          | Tparam _ :: Top o :: _ when Stdlib.String.contains o '=' -> go (snd (until None [] rest))
          | Tword w :: _ -> refuse w
          | _ -> refuse "set")
      | Tword "select" :: rest ->
          pending := false;
          let seg, rest = until (Some (Tword "select")) [] rest in
          if Stdlib.List.mem (Tword "into") seg then refuse "into"
          else if assigns seg then go rest
          else if ctl && not many then Some "a retrieval `select` under `if`/`else` cannot be typed: move it out of the branch"
          else (
            retrievals := !retrievals + 1;
            go rest)
      | Tword "with" :: rest -> (
          match until None [] rest with _, (Tword "select" :: _ as rest) -> go rest | _ -> refuse "with")
      | Tword "if" :: rest ->
          let _, rest = until None [] rest in
          pending := true;
          go rest
      | Tword "else" :: rest ->
          pending := true;
          go rest
      | Tword "begin" :: Tword (("try" | "catch" | "dialog" | "conversation" | "distributed") as w) :: _ -> refuse w
      | Tword "begin" :: rest ->
          pending := false;
          blocks := ctl :: !blocks;
          go rest
      | Tword "end" :: Tword "conversation" :: _ -> refuse "conversation"
      | Tword "end" :: rest -> (
          match !blocks with
          | _ :: bs ->
              blocks := bs;
              go rest
          | [] -> refuse "end")
      | Tword w :: _ -> refuse w
      | Tname n :: _ -> refuse n
      | _ -> refuse "a statement that is not a keyword"
    in
    match go (flat [] (tsql_tokens s)) with
    | Some r -> Some r
    | None when many && !retrievals = 0 -> Some "`read-flat-query` needs at least one retrieval `select` (a select that sets no local)"
    | None when (not many) && !retrievals <> 1 -> Some "`read-batch-query` needs exactly one retrieval `select` (a select that sets no local)"
    | None -> None

  (* a parameter's declared server type: I1..I8 and F4..F8 for the widths [`1]..[`8] (digits are not
     variant tags; nominal, so the prelude can spell them); Unsupported names a field type the sql deriver has no row
     for *)
  type int_width = I1 | I2 | I4 | I8 [@@warning "-37"]
  type float_width = F4 | F8 [@@warning "-37"]
  type sqltype =
    | Bit
    | Int of int_width
    | Float of float_width
    | Decimal of int * int
    | Nvarchar of int option
    | Varchar of int option
    | Guid
    | Date
    | Datetime2 of int
    | Datetimeoffset of int
    | Varbinary of int option
    | Unsupported of string
  [@@warning "-37"]

  (* the @params declaration text of sp_executesql: positional @pN in list order, the rewrite's;
     Error names an Unsupported type, clipped to 160 bytes at a UTF-8 boundary *)
  let declare_params ps =
    let clip s =
      if Stdlib.String.length s <= 160 then s
      else
        let rec back i = if i > 0 && Stdlib.Char.code (Stdlib.String.get s i) land 0xC0 = 0x80 then back (i - 1) else i in
        Stdlib.String.sub s 0 (back 157) ^ "..."
    in
    let size = function None -> "max" | Some n -> Stdlib.string_of_int n in
    let decl = function
      | Bit -> Ok "bit"
      | Int I1 -> Ok "tinyint"
      | Int I2 -> Ok "smallint"
      | Int I4 -> Ok "int"
      | Int I8 -> Ok "bigint"
      | Float F4 -> Ok "real"
      | Float F8 -> Ok "float"
      | Decimal (p, s) -> Ok ("decimal(" ^ Stdlib.string_of_int p ^ "," ^ Stdlib.string_of_int s ^ ")")
      | Nvarchar n -> Ok ("nvarchar(" ^ size n ^ ")")
      | Varchar n -> Ok ("varchar(" ^ size n ^ ")")
      | Guid -> Ok "uniqueidentifier"
      | Date -> Ok "date"
      | Datetime2 n -> Ok ("datetime2(" ^ Stdlib.string_of_int n ^ ")")
      | Datetimeoffset n -> Ok ("datetimeoffset(" ^ Stdlib.string_of_int n ^ ")")
      | Varbinary n -> Ok ("varbinary(" ^ size n ^ ")")
      | Unsupported t -> Error t
    in
    let rec go k acc = function
      | [] -> Ok (Stdlib.String.concat "," (Stdlib.List.rev acc))
      | (name, t) :: rest -> (
          match decl t with
          | Ok d -> go (k + 1) (("@p" ^ Stdlib.string_of_int k ^ " " ^ d) :: acc) rest
          | Error u -> Error (clip ("parameter `" ^ name ^ "` has the type `" ^ u ^ "`, which has no SQL Server parameter type")))
    in
    go 1 [] ps

  (* values and rows: a value is the text sent for one placeholder or read from one column,
     None for NULL; a row keeps the server's column order, duplicates included *)
  type value = string option
  type row = (string * value) list
  type decode_error = Missing_column of string | Null_column of string | Bad_column of string * string [@@warning "-37"]
  type 'c write = 'c
  type any_conflict = Constraint of string [@@warning "-37"]

  (* the errors, shared by both dialects: Nl_rt_sql re-exports them, constructors and all *)
  type error = Connection of string | Query of string * string | Decode of decode_error [@@warning "-37"]
  type 'c write_error = Conflict of 'c | Check of string | Foreign_key of string | Not_null of string | Failed of error [@@warning "-37"]
  type 'e tx_error = Rolled_back of 'e | Tx_failed of error [@@warning "-37"]
  type 'e pooled = Pool_error of error | Returned of 'e [@@warning "-37"]

  (* the shared record: [text] is the wire text, [source] the text as written, [ptypes] the
     declared parameter types (MSSQL only) *)
  type ('p, 'r, 'm) query = {
    text : string;
    names : string list;
    params : 'p -> (string * value) list;
    rows : row -> ('r, decode_error) result;
    conflicts : string -> 'm option;
    dialect : [ `Pg | `Mssql ];
    source : string;
    kind : [ `Read | `Write | `Batch | `Flat ];
    ptypes : (string * sqltype) list option;
  }
  [@@warning "-69"]

  let read_query text params rows : (_, _, unit) query =
    let wire, names = rewrite text in
    { text = wire; names; params; rows; conflicts = (fun _ -> None); dialect = `Pg; source = text; kind = `Read; ptypes = None }

  let write_query text params rows conflicts : (_, _, _ write) query =
    let wire, names = rewrite text in
    { text = wire; names; params; rows; conflicts; dialect = `Pg; source = text; kind = `Write; ptypes = None }

  (* the MSSQL constructors: ptypes after params; the wire text is the positional @pN rewrite; the
     checker refused DDL and the refusals, so here an unexpected kind is just recorded as a batch; a batch-query is
     always a batch *)
  let mssql_kind s = match tsql_kind s with `Read -> `Read | `Write -> `Write | `Batch | `Ddl | `Refused _ -> `Batch

  let mssql_read_query text params ptypes rows : (_, _, unit) query =
    let wire, names = tsql_rewrite text in
    { text = wire; names; params; rows; conflicts = (fun _ -> None); dialect = `Mssql; source = text; kind = mssql_kind text; ptypes = Some ptypes }

  let mssql_write_query text params ptypes rows conflicts : (_, _, _ write) query =
    let wire, names = tsql_rewrite text in
    { text = wire; names; params; rows; conflicts; dialect = `Mssql; source = text; kind = mssql_kind text; ptypes = Some ptypes }

  let mssql_batch_query text params ptypes rows conflicts : (_, _, _ write) query =
    let wire, names = tsql_rewrite text in
    { text = wire; names; params; rows; conflicts; dialect = `Mssql; source = text; kind = `Batch; ptypes = Some ptypes }

  (* a read batch is a read; mssql_kind would record `Batch, so the kind is set here *)
  let mssql_read_batch_query text params ptypes rows : (_, _, unit) query =
    let wire, names = tsql_rewrite text in
    { text = wire; names; params; rows; conflicts = (fun _ -> None); dialect = `Mssql; source = text; kind = `Read; ptypes = Some ptypes }

  (* the rows of every result set through one decoder; the checker ran tsql_read_batch ~many:true; kind `Flat tells
     fetch to read every set (a read: no transaction wrapper) *)
  let mssql_read_flat_query text params ptypes rows : (_, _, unit) query =
    let wire, names = tsql_rewrite text in
    { text = wire; names; params; rows; conflicts = (fun _ -> None); dialect = `Mssql; source = text; kind = `Flat; ptypes = Some ptypes }

  let no_params () : (string * value) list = []
  let no_rows (_ : row) : (unit, decode_error) result = Ok ()
  let any_conflict_of_sql s = Some (Constraint s)
  let text_of q = q.text
  let param_names q = q.names
  let of_int n : value = Some (Stdlib.string_of_int n)
  let of_bool b : value = Some (if b then "true" else "false")

  let of_float f : value =
    if Stdlib.Float.is_nan f then Some "NaN"
    else if f = Stdlib.infinity then Some "Infinity"
    else if f = Stdlib.neg_infinity then Some "-Infinity"
    else
      let s = Stdlib.Printf.sprintf "%.15g" f in
      if Stdlib.float_of_string s = f then Some s
      else
        let s = Stdlib.Printf.sprintf "%.16g" f in
        if Stdlib.float_of_string s = f then Some s else Some (Stdlib.Printf.sprintf "%.17g" f)

  let of_string s : value = Some s
  let of_req_text (s : string) : value = Some s
  let null : value = None
  let of_option f = function None -> null | Some x -> f x
  let column_opt (r : row) k = Stdlib.List.assoc_opt k r
  let columns (r : row) = Stdlib.List.map fst r
  let is_null (v : value) = v = None

  let to_int_opt (v : value) =
    match v with
    | None -> None
    | Some s ->
        let n = Stdlib.String.length s in
        let start = if n > 0 && Stdlib.String.get s 0 = '-' then 1 else 0 in
        if n > start && Stdlib.String.for_all is_digit (Stdlib.String.sub s start (n - start)) then Stdlib.int_of_string_opt s
        else None

  let to_bool_opt (v : value) =
    match v with Some ("t" | "true") -> Some true | Some ("f" | "false") -> Some false | _ -> None

  let to_float_opt (v : value) =
    match v with
    | None -> None
    | Some "NaN" -> Some Stdlib.nan
    | Some "Infinity" -> Some Stdlib.infinity
    | Some "-Infinity" -> Some Stdlib.neg_infinity
    | Some s ->
        if s <> "" && Stdlib.String.for_all (fun c -> is_digit c || Stdlib.String.contains "+-.eE" c) s then
          Stdlib.float_of_string_opt s
        else None

  let to_string_opt (v : value) = v
  let row_of_list (l : (string * string option) list) : row = l

  let escape_like s =
    let b = Stdlib.Buffer.create (Stdlib.String.length s) in
    Stdlib.String.iter
      (fun c ->
        if c = '%' || c = '_' || c = '\\' then Stdlib.Buffer.add_char b '\\';
        Stdlib.Buffer.add_char b c)
      s;
    Stdlib.Buffer.contents b
end

module Ui = Ui

module Ui_render = Ui_render

module Ui_fake_dom = Ui_fake_dom

module Ui_runtime = Ui_runtime

module Ui_test_env = Ui_test_env

module Ui_test = Ui_test

(* Routes, the half both targets share: a route
   is a method, a pattern, a params codec and a reply codec; [make] decides each field's kind from the pattern and the
   method (a field named in the pattern is in the path; on GET, HEAD and DELETE every other field is a query value;
   on POST, PUT and PATCH every other field is a JSON body member); [request] builds the Ui.request; [decode] and
   [of_response] read a reply. ['j] is the target's Req.json (Yojson natively, Js.Json under melange): [Route] below,
   and its melange twin in nl/rt/mel/nl_rt.ml, fix it and supply the parser. Stdlib and Ui only; inlined in
   module mode and in the melange core. *)
module Route_ui = struct
  type kind = Path | Query | Body

  type failure = Bad_params of string | No_route | Method_not_allowed | Server_error | Decode of string

  type ('p, 'r, 'j) t = {
    meth : Ui.meth;
    pattern : string;
    segs : Route_core.seg list;
    params : 'p Route_core.params;
    kinds : (Route_core.field * kind) list;
    enc : 'r -> string;
    dec : 'j -> ('r, string) result;
    parse : string -> 'j option;
  }
  [@@warning "-69"]

  let body_method (m : Ui.meth) = match m with Ui.Post | Ui.Put | Ui.Patch -> true | Ui.Get | Ui.Head | Ui.Delete -> false

  let kinds_of (m : Ui.meth) (segs : Route_core.seg list) (fields : Route_core.field list) =
    let named n = Stdlib.List.exists (fun (f : Route_core.field) -> f.Route_core.name = n) fields in
    let in_path (f : Route_core.field) = Stdlib.List.exists (fun s -> s = Route_core.Param f.Route_core.name) segs in
    match Stdlib.List.find_opt (fun s -> match s with Route_core.Param n -> not (named n) | Route_core.Lit _ -> false) segs with
    | Some (Route_core.Param n) -> Error ("`:" ^ n ^ "` names no field of the params")
    | Some (Route_core.Lit _) | None ->
        let rec go acc fs =
          match fs with
          | [] -> Ok (Stdlib.List.rev acc)
          | (f : Route_core.field) :: rest ->
              if in_path f then
                if f.Route_core.is_list || f.Route_core.shape.Route_core.json = Route_core.Raw then
                  Error ("field " ^ f.Route_core.name ^ " is in the path: a segment is one int, bool, text, date or enum value")
                else go ((f, Path) :: acc) rest
              else if body_method m then go ((f, Body) :: acc) rest
              else if f.Route_core.shape.Route_core.json = Route_core.Raw then
                Error ("field " ^ f.Route_core.name ^ " is a JSON body value: a GET, HEAD or DELETE route takes path and query values only")
              else go ((f, Query) :: acc) rest
        in
        go [] fields

  let make ~(parse : string -> 'j option) (m : Ui.meth) (pattern : string) (params : 'p Route_core.params) (enc : 'r -> string)
      (dec : 'j -> ('r, [< `Json_error of string ]) result) : ('p, 'r, 'j) t =
    match Route_core.parse_pattern pattern with
    | Error e -> abort ("nl: Route.make: " ^ e)
    | Ok segs -> (
        match kinds_of m segs params.Route_core.fields with
        | Error e ->
            abort
              ("nl: Route.make: " ^ e
             ^ " (route: params not visible to the checker; pass the derived `P-route-params` value directly)")
        | Ok kinds ->
            let dec j = match dec j with Ok r -> Ok r | Error (`Json_error e) -> Error e in
            { meth = m; pattern; segs; params; kinds; enc; dec; parse })

  let pct (s : string) =
    let b = Stdlib.Buffer.create (Stdlib.String.length s) in
    let hex = "0123456789ABCDEF" in
    Stdlib.String.iter
      (fun c ->
        match c with
        | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' -> Stdlib.Buffer.add_char b c
        | _ ->
            let k = Stdlib.Char.code c in
            Stdlib.Buffer.add_char b '%';
            Stdlib.Buffer.add_char b (Stdlib.String.get hex (k lsr 4));
            Stdlib.Buffer.add_char b (Stdlib.String.get hex (k land 15)))
      s;
    Stdlib.Buffer.contents b

  let values (texts : (string * string list) list) (wire : string) = match Stdlib.List.assoc_opt wire texts with Some l -> l | None -> []

  let json_number (s : string) =
    let n = Stdlib.String.length s in
    let digit i = i < n && Stdlib.String.get s i >= '0' && Stdlib.String.get s i <= '9' in
    let rec digits i = if digit i then digits (i + 1) else i in
    let at i c = i >= 0 && i < n && Stdlib.String.get s i = c in
    let i = if at 0 '-' then 1 else 0 in
    let i = if at i '0' then i + 1 else if digit i then digits i else -1 in
    let i = if at i '.' then if digit (i + 1) then digits (i + 1) else -1 else i in
    let i = if at i 'e' || at i 'E' then (let j = if at (i + 1) '+' || at (i + 1) '-' then i + 2 else i + 1 in if digit j then digits j else -1) else i in
    i = n && (match Stdlib.float_of_string_opt s with Some x -> Stdlib.Float.is_finite x | None -> false)

  let body_json (r : ('p, 'r, 'j) t) (texts : (string * string list) list) =
    Json_write.obj
      (Stdlib.List.filter_map
         (fun ((f : Route_core.field), k) ->
           if k <> Body then None
           else
             let refuse what = abort ("nl: Route.fetch: field " ^ f.Route_core.wire ^ " of the params encoder is not " ^ what) in
             let one s =
               match f.Route_core.shape.Route_core.json with
               | Route_core.Str -> Json_write.string s
               | Route_core.Num -> if json_number s then s else refuse "a finite JSON number"
               | Route_core.Bool -> if s = "true" || s = "false" then s else refuse "true or false"
               | Route_core.Raw -> if r.parse s <> None then s else refuse "strict JSON text"
             in
             let vs = values texts f.Route_core.wire in
             Some (f.Route_core.wire, if f.Route_core.is_list then Json_write.array (Stdlib.List.map one vs) else match vs with [ s ] -> one s | _ -> Json_write.null))
         r.kinds)

  let request (r : ('p, 'r, 'j) t) (p : 'p) : Ui.request =
    let texts = r.params.Route_core.encode p in
    let wire n = match Stdlib.List.find_opt (fun ((f : Route_core.field), _) -> f.Route_core.name = n) r.kinds with Some (f, _) -> f.Route_core.wire | None -> n in
    let seg s = match s with Route_core.Lit l -> l | Route_core.Param n -> (match values texts (wire n) with [ v ] -> pct v | _ -> "") in
    let path = "/" ^ Stdlib.String.concat "/" (Stdlib.List.map seg r.segs) in
    let query =
      Stdlib.List.concat_map
        (fun ((f : Route_core.field), k) -> if k <> Query then [] else Stdlib.List.map (fun v -> pct f.Route_core.wire ^ "=" ^ pct v) (values texts f.Route_core.wire))
        r.kinds
    in
    let url = if query = [] then path else path ^ "?" ^ Stdlib.String.concat "&" query in
    let req = Ui.with_method r.meth (Ui.request url) in
    if body_method r.meth then Ui.with_body (body_json r texts) (Ui.with_header "Content-Type" "application/json" req) else req

  let failure_of (code : Route_core.code) (text : string) =
    match code with
    | Route_core.Bad_params | Route_core.Unsupported_media -> Bad_params text
    | Route_core.No_route -> No_route
    | Route_core.Method_not_allowed -> Method_not_allowed
    | Route_core.Server_error -> Server_error

  let reply (r : ('p, 'r, 'j) t) (text : string) =
    match r.parse text with None -> Error (Decode "the reply is not JSON") | Some j -> (match r.dec j with Ok v -> Ok v | Error m -> Error (Decode m))

  let decode (r : ('p, 'r, 'j) t) (text : string) : ('r, failure) result =
    match Route_core.error_of_json text with Some (code, t) -> Error (failure_of code t) | None -> reply r text

  let of_response (r : ('p, 'r, 'j) t) (resp : Ui.response) : ('r, failure) result =
    let status = Ui.status_of resp in
    if status = 200 then reply r (Ui.body_of resp)
    else
      match Route_core.error_of_json (Ui.body_of resp) with
      | Some (code, t) -> Error (failure_of code t)
      | None -> if status >= 500 then Error Server_error else Error (Decode ("status " ^ Stdlib.string_of_int status))

  let settle (r : ('p, 'r, 'j) t) (slot : ('k, ('r, failure) result) Ui.slot) (k : 'k) (o : (Ui.response, Ui.error) Outcome.t) =
    Ui.settle slot k o (fun resp -> Ok (of_response r resp))

  let one_json ~(parse : string -> 'j option) (dec : 'j -> ('v, [< `Json_error of string ]) result) (wire : string) (vs : string list) =
    match vs with
    | [ s ] -> (
        match parse s with
        | None -> Error (wire ^ ": expected JSON")
        | Some j -> (match dec j with Ok v -> Ok v | Error (`Json_error m) -> Error (wire ^ ": " ^ m)))
    | [] -> Error (wire ^ ": missing")
    | _ -> Error (wire ^ ": repeated")
end

(* Route on this target: Req.json is Yojson's tree (the melange twin in nl/rt/mel/nl_rt.ml takes Js.Json). Not
   inlined: Req_json needs yojson, so module mode refuses a Route value as it refuses Req.json. *)
module Route = struct
  type ('p, 'r) t = ('p, 'r, Req_json.t) Route_ui.t

  let make m pattern params enc dec : ('p, 'r) t = Route_ui.make ~parse:Req_json.json_opt m pattern params enc dec
  let one_json dec wire vs = Route_ui.one_json ~parse:Req_json.json_opt dec wire vs
end

module Par = Par

module Guard = Guard

module Lazy_cell = Lazy_cell
