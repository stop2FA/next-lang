(** Minimal runtime for emitted nl programs. Its pure parts depend on the OCaml stdlib only; Test, Gen
    and the JSON and sexp hooks use unix, qcheck-core, yojson and sexplib0. Precondition failures print
    to stderr and exit 2 (outside a test child or a Web request handler, where {!abort} raises
    {!Aborted}); no function raises except as documented. *)

exception Aborted of string
(** What {!abort} raises instead of exiting: inside a forked test child, a Web request handler, or an OCaml host's
    [Nl_rt_web.with_request_boundary]. *)

val serving : (unit -> bool) ref
(** Nl_rt_web's hook: [true] while the calling fiber runs a Web request handler.
    Only Nl_rt_web sets it; the default answers [false]. *)

val abort : string -> 'a
(** Prints the message to stderr and exits 2. Inside a forked test child ({!Test.run}) it raises
    {!Aborted} instead, which the runner reports as a failure whose [diagnostic] is the
    message (with the counterexample, in a property). Inside a Web request handler or an OCaml host's
    [Nl_rt_web.with_request_boundary] ({!serving}) it raises {!Aborted} too, which the server (or the host) answers
    with a 500 (03 §6.2): an abort there ends the request, not the process.
    Every abort below goes through it. *)

val todo : string -> 'a
(** Prints ["nl: todo at <msg>"] to stderr and exits 2. *)

val check : string -> bool -> unit
(** On [false], prints ["nl: runtime check failed: <label>"] and exits 2. *)

val div : int -> int -> int
(** Zero divisor: prints ["nl: division by zero"] and exits 2. *)

val rem : int -> int -> int
(** As [div], for [mod]. *)

val div_opt : int -> int -> int option
(** [None] for a zero divisor. *)

val under_test : unit -> bool
(** [true] inside a forked test child ({!Test.run}): the deploy test mark. Read-only; only the
    test runner sets it. *)

module Arr : sig
  val get_opt : 'a array -> int -> 'a option
  val set_opt : 'a array -> int -> 'a -> bool
  val make : int -> 'a -> 'a array
  val init : int -> (int -> 'a) -> 'a array
end

module Iarray : sig
  type 'a t
  val of_list : 'a list -> 'a t
  val init : int -> (int -> 'a) -> 'a t
  val get_opt : 'a t -> int -> 'a option
  val get : 'a t -> int -> 'a
  val length : 'a t -> int
  val to_list : 'a t -> 'a list
end

module List : sig
  val hd_opt : 'a list -> 'a option
  val tl_opt : 'a list -> 'a list option
  val last_opt : 'a list -> 'a option
  val nth_opt : 'a list -> int -> 'a option
  val init : int -> (int -> 'a) -> 'a list
  val take : int -> 'a list -> 'a list
  (** [n <= 0] gives [[]]; [n >= length] gives the whole list. *)

  val drop : int -> 'a list -> 'a list
  val combine_opt : 'a list -> 'b list -> ('a * 'b) list option
  (** [None] when the lengths differ. *)
end

module String : sig
  val get_opt : string -> int -> char option
  val sub_opt : string -> int -> int -> string option
  val starts_with : string -> string -> bool
  val ends_with : string -> string -> bool
  val to_list : string -> char list
  val of_list : char list -> string
  val make : int -> char -> string
  val index_from_opt : string -> int -> char -> int option
  (** [None] when [i] is out of range [0..length]. *)

  val init : int -> (int -> char) -> string
  (** Negative or too large length aborts. *)

  (* Substring search: Stdlib only, a naive scan, O(n*m) for an [n]-byte subject and an
     [m]-byte needle; byte comparison, no Unicode awareness. *)

  val find_opt : string -> string -> int option
  (** [find_opt s needle] is the index of the first occurrence of [needle] in [s]; [find_opt s ""] is [Some 0]. *)

  val replace_all : string -> string -> string -> string
  (** [replace_all s needle by] replaces every occurrence of [needle], left to right and non-overlapping; the
      replacement is never re-scanned ([replace_all "aaa" "aa" "b"] is ["ba"]); [replace_all s "" by] is [s]. *)

  val split_on : string -> string -> string list
  (** [split_on sep s] splits [s] at every occurrence of [sep] (separator first, as [split_on_char]), keeping empty
      pieces: [split_on "," "a,,b"] is [["a"; ""; "b"]], [split_on "," ""] is [[""]], [split_on "" s] is [[s]]. *)
end

module Int : sig
  val of_float : float -> int option
end

module Char : sig
  val chr_opt : int -> char option
  val to_string : char -> string
  val is_digit : char -> bool
  val is_alpha : char -> bool
  val is_space : char -> bool
  (** ASCII only; space is [' '], tab, newline, carriage return, form feed. *)
end

module Option : sig
  val value : 'a option -> 'a -> 'a
  val fold : 'b -> ('a -> 'b) -> 'a option -> 'b
end

module Result : sig
  val value : ('a, 'e) result -> 'a -> 'a
  val fold : ('a -> 'c) -> ('e -> 'c) -> ('a, 'e) result -> 'c
  val equal : ('a -> 'a -> bool) -> ('e -> 'e -> bool) -> ('a, 'e) result -> ('a, 'e) result -> bool
  val compare : ('a -> 'a -> int) -> ('e -> 'e -> int) -> ('a, 'e) result -> ('a, 'e) result -> int
  (** [Ok] sorts before [Error]. *)
end

module Hashtbl : sig
  val to_list : ('k, 'v) Stdlib.Hashtbl.t -> ('k * 'v) list
  (** Sorted by [compare] on keys, so the output is deterministic. *)
end

val rem_opt : int -> int -> int option
(** [None] for a zero divisor. *)

module Test : sig
  val add_unit : string -> (unit -> bool) -> unit
  (** Registers a unit test; nothing runs until {!run} or {!main}. *)

  val add_property : string -> 'a QCheck2.Gen.t -> ('a -> Sexplib0.Sexp.t) -> ('a -> bool) -> unit
  (** [add_property name gen printer prop]: a QCheck property over [gen]; counterexamples are
      rendered with [printer] and {!Sexp_of.to_string}. *)

  val units : unit -> (string * (unit -> bool)) list
  (** Registered unit tests, in registration order. *)

  val reset : unit -> unit
  (** Clears the registry (for tests of the runner itself). *)

  type status = Pass | Fail of { counterexample : string option; diagnostic : string option } | Timeout

  type result = { name : string; status : status; seed : int option }
  (** [seed] is [Some] for properties. *)

  val run : ?filter:string -> ?cases:int -> ?seed:int -> ?timeout:float -> unit -> result list
  (** Runs the registered tests in registration order, each in a forked child, with a per-test
      deadline ([timeout], default 10 s; SIGKILL on expiry gives [Timeout]). [filter] keeps names
      containing the string; [cases] (default 100) and [seed] (default: fresh draw) drive properties. *)

  val main : unit -> unit
  (** Command-line entry: [--filter S --cases N --seed N --timeout SECS --format json|text]. Prints
      one line per result then a summary (NDJSON by default); exits 0 iff every test passed. First sets
      [NL_TEST_CHILD=1] in its own environment, the cross-process test mark ({!Deploy.marked}). *)
end

module Pp : sig
  type 'a t = Format.formatter -> 'a -> unit
  val of_sexp : ('a -> Sexplib0.Sexp.t) -> 'a t
  (** Adapt a counterexample (Sexp) printer to a Format printer, for derived [show-T] parameters. *)

  val int : int t
  (** [%d]: [1], [-1]. *)

  val float : float t
  (** [%F]: [3.], [0.5], [-2.5]; [-0.] prints ["-0."] on every target. *)

  val string : string t
  (** [%S]: quoted and escaped. *)

  val char : char t
  (** [%C]: ['c']. *)

  val bool : bool t
  val unit : unit t
  (** Prints [()]. *)

  val list : 'a t -> 'a list t
  (** [[1; 2]], [[]]; elements are not parenthesised. *)

  val array : 'a t -> 'a array t
  (** [[|1; 2|]]. *)

  val option : 'a t -> 'a option t
  (** [None], [(Some 1)], [(Some (-1))]. *)

  val result : 'a t -> 'e t -> ('a, 'e) result t
  (** [(Ok 1)], [(Error "x")]. *)

  val tuple : Format.formatter -> (Format.formatter -> unit) list -> unit
  (** [(1, "a")]. *)

  val record : Format.formatter -> (string * (Format.formatter -> unit)) list -> unit
  (** [{ x = 1; y = -2 }]. *)

  val ctor : Format.formatter -> string -> (Format.formatter -> unit) list -> unit
  (** [Empty], [(Circle 3.)], [(Rect (1., 2.))]: one argument is printed bare, two or more as a
      tuple; an argument whose text starts with ['-'] is parenthesised. *)

  val opaque : 'a t
  (** Prints [<opaque>]. *)

  val to_string : 'a t -> 'a -> string
  (** [Format.asprintf "%a"]. *)
end

(** [Wide]: a count that needs more than 32 bits, such as microseconds since the
    epoch. [type t = int] natively; [Int64.t] under [--target melange] (rt/wide.ml). *)
module Wide = Wide

module Hash : sig
  val init : int
  (** [0]. *)

  val fold_int : int -> int -> int
  (** [(st * 31 + Hashtbl.hash x) land max_int]; order-sensitive. *)

  val fold_float : int -> float -> int
  val fold_string : int -> string -> int
  val fold_char : int -> char -> int
  val fold_bool : int -> bool -> int
  val fold_unit : int -> unit -> int

  val finish : int -> int
  (** Identity; kept so the fold/finish shape can change later. *)
end

module Json : sig
  type t = Yojson.Safe.t
  type view =
    | Int of int
    | Float of float
    | String of string
    | Bool of bool
    | Null
    | List of t list
    | Assoc of (string * t) list

  val view : t -> view
  (** [`Intlit s] is [Int] when it fits, else [String s]; [`Tuple l] is [List l]; [`Variant (n, None)]
      is [List [`String n]]; [`Variant (n, Some v)] is [List [`String n; v]]. *)

  val make : view -> t

  val from_string : string -> (t, string) result
  (** [Error] carries the parse exception's message. *)

  val to_string : t -> string
  (** Compact [Yojson.Safe.to_string]. *)

  val member : string -> (string * t) list -> t option

  val field_opt : string -> t -> t option
  (** Through {!view}: [Some v] when the view is [Assoc] and the key is present (the first match on a duplicate key;
      a present [null] is [Some `Null]), [None] on a non-object or a missing key. *)

  val string_opt : t -> string option
  (** Through {!view}: [Some] for a view [String], which includes an [`Intlit] beyond 63 bits. *)

  val items_opt : t -> t list option
  (** Through {!view}: [Some] for a view [List], which includes a [`Tuple] (and a [`Variant]). *)
end

module Json_basic : sig
  type t = Yojson.Basic.t
  (** The [Yojson.Basic] tree: ints are 63-bit [`Int]; no [`Intlit], [`Tuple] or [`Variant]. *)

  type view =
    | Int of int
    | Float of float
    | String of string
    | Bool of bool
    | Null
    | List of t list
    | Assoc of (string * t) list

  val view : t -> view
  val make : view -> t

  val from_string : string -> (t, string) result
  (** [Yojson.Basic.from_string]; [Error] carries the [Yojson.Json_error] message (an int past 63 bits anywhere
      refuses the whole document). Any other exception passes through. *)

  val field_opt : string -> t -> t option
  (** [Some v] for an [Assoc] holding the key (the first on a duplicate key), else [None]. *)

  val string_opt : t -> string option
  (** [Some] for [String] only. *)

  val items_opt : t -> t list option
  (** [Some] for [List] only. *)

  val to_safe : t -> Yojson.Safe.t
  (** The total coercion [(j :> Yojson.Safe.t)]. *)
end

module Sexp_dec : sig
  val field : string -> Sexplib0.Sexp.t list -> Sexplib0.Sexp.t option
  (** The value of the first [(k v)] pair whose key atom is [k]; other items are skipped. *)
end

module Sexp_of : sig
  type sexp = Sexplib0.Sexp.t
  val int : int -> sexp
  val float : float -> sexp
  val string : string -> sexp
  val char : char -> sexp
  val bool : bool -> sexp
  val unit : unit -> sexp
  (** [List []]. *)

  val list : ('a -> sexp) -> 'a list -> sexp

  val option : ('a -> sexp) -> 'a option -> sexp
  (** [None] is [List []]; [Some x] is [List [x]] (as ppx_sexp_conv). *)

  val result : ('a -> sexp) -> ('e -> sexp) -> ('a, 'e) result -> sexp
  (** [(Ok x)] / [(Error e)]. *)

  val tuple : sexp list -> sexp

  val of_show : ('a -> string) -> 'a -> sexp
  (** [Atom (show v)]. *)

  val opaque : string -> 'a -> sexp
  (** [Atom ("<opaque:" ^ ty ^ ">")]. *)

  val to_string : sexp -> string
  (** [Sexplib0.Sexp.to_string_hum]. *)
end

module Seq : sig
  val take : int -> 'a Stdlib.Seq.t -> 'a Stdlib.Seq.t
  (** [n < 0] is treated as [0]. *)
end

module Gen : sig
  val int_range : int -> int -> int QCheck2.Gen.t
  (** [low > high] aborts (exit 2); no [?origin]. *)

  val oneof : 'a QCheck2.Gen.t list -> 'a QCheck2.Gen.t
  val oneof_list : 'a list -> 'a QCheck2.Gen.t
  (** Both abort (exit 2) on an empty list. *)

  val half : int -> int
  (** [n / 2] for [n >= 0], [0] otherwise. *)

  val option : 'a QCheck2.Gen.t -> 'a option QCheck2.Gen.t
  (** [QCheck2.Gen.option] with its default [?ratio]. *)

  val list : 'a QCheck2.Gen.t -> 'a list QCheck2.Gen.t
  (** Length drawn from [nat_small]: 0..99. *)

  val string : string QCheck2.Gen.t
  (** Length drawn from [nat_small]: 0..99. *)

  val list_sized : (int -> 'a QCheck2.Gen.t) -> int -> 'a list QCheck2.Gen.t
  (** [list_sized elem n]: [k] elements, [k] drawn from [0 .. min 4 n], each from [elem (n / (k + 1))];
      the derived generator of a type recursive under [list]/[array] (08 §3.4). *)

  val string_size : int QCheck2.Gen.t -> string QCheck2.Gen.t
  (** Length drawn from the given generator; chars from the default char gen. *)

  val such_that : ('a -> bool) -> 'a QCheck2.Gen.t -> 'a QCheck2.Gen.t
  (** Retries up to 100 times (shrinking stays integrated); then aborts with exit 2. *)
end

module Float : sig
  val to_fixed : int -> float -> string
  (** [Printf.sprintf "%.*f" n x]: [n] digits after the point. *)

  val round : float -> float
  (** [Stdlib.Float.round] (half away from zero) from [Stdlib.floor] alone: Melange 5.1 leaves
      [Stdlib.Float.floor/round/ceil/trunc] on an unpolyfilled primitive. Bitwise equal natively
      ([-0.3] gives [-0.]). *)

  val to_string : float -> string
  (** [Stdlib.string_of_float], except that [-0.] prints as ["-0."] on every target. *)

  val of_string_opt : string -> float option
  (** [Stdlib.float_of_string_opt] natively (the same answer on every string): OCaml's grammar is checked
      first (underscores dropped anywhere, leading blanks, a sign, decimal or [0x] hex digits with one
      point, an exponent, [nan], [nan(..)], [inf], [infinity]; no trailing blank, no [0b]/[0o]), then a
      canonical text is parsed (no blanks, ["0"] for an empty integer part, no point before an empty
      fraction, ["p0"] after a hex mantissa: Melange rejects ["0x.8"], ["0x1."] and ["0x0.8"]), so
      Melange's laxer parser (["1.5 "], ["0b101"]) gives [None] too. *)
end

(** JSON writer: Stdlib only; inlined in module mode and in the melange core. Every
    function returns JSON text; [array] and [obj] take members that are already JSON text. *)
module Json_write : sig
  val escape_into : Buffer.t -> string -> unit
  (** RFC 8259: the double quote and [\\] escaped, [\\b \\f \\n \\r \\t] short, any other byte below 0x20 as [\\u00xx];
      every other byte (UTF-8 included) as is. *)

  val string : string -> string
  (** The quoted, escaped string. *)

  val int : int -> string
  val bool : bool -> string
  val null : string

  val float : float -> string
  (** The shortest of [%.15g], [%.16g], [%.17g] that reads back as the same float, with [".0"] appended when it
      has no point or exponent ([1.0], [-0.0]); NaN and the infinities [abort] (["nl: to-req-json: NaN or infinity
      in a float"], as {!div} by zero). *)

  val array : string list -> string
  val obj : (string * string) list -> string
  (** Keys escaped as strings, in the order given (a repeated key is written twice). *)

  val to_text : string -> string
  (** Identity: [Req.json-out-text], the exit from the nl fragment type [Req.json-out] to [Req.text]. *)
end

module Req : sig
  val of_string : string -> string
  (** Identity: taints a plain string. Call sites are counted by shim name. *)

  val unchecked : string -> string
  (** Identity: the counted escape from request text to [string]. *)

  val length : string -> int
  val equal : string -> string -> bool
  val starts_with : string -> string -> bool
  val ends_with : string -> string -> bool
  val contains : string -> string -> bool
  val contains_char : string -> char -> bool
  val index_opt : string -> char -> int option
  val rindex_opt : string -> char -> int option
  val sub_opt : string -> int -> int -> string option
  val split : char -> string -> string list
  val trim : string -> string
  val lowercase : string -> string
  val uppercase : string -> string
  val append : string -> string -> string
  val all_bytes : (char -> bool) -> string -> bool

  val segment_opt : string -> string option
  (** One path component: non-empty, no [/] or [\\], no control byte or 0x7f, not starting with [.]. *)

  val path_opt : string -> string option
  (** Empty or starting with [/]; no control byte, 0x7f or [\\]; no [..] segment. *)

  val header_value_opt : string -> string option
  (** No CR, LF, NUL or other control byte except TAB; not 0x7f. *)

  val slug_opt : string -> string option
  (** [[a-z0-9-]+], 1 to 128 bytes. *)

  val to_int_opt : string -> int option
  (** Optional leading [-] then decimal digits only; [None] on overflow. *)

  val to_bool_opt : string -> bool option
  val one_of_opt : string -> string list -> string option
  (** The list's own (trusted) element that equals the text. *)

  val equal_text : string -> string -> bool
  val compare_text : string -> string -> int
  val hash_fold_text : int -> string -> int

  val text_to_sql : string -> string option
  (** The SQL hook: request text reaches the server only as a parameter's value. *)
end

(** [Req.json]: a JSON tree parsed from request text; its view's strings and
    object keys are request text. *)
module Req_json : sig
  type t = Yojson.Safe.t

  type view =
    | Null
    | Bool of bool
    | Int of int
    | Float of float
    | String of string
    | List of t list
    | Assoc of (string * t) list

  val depth_ok : string -> bool
  (** The linear pre-scan [json_opt] runs first: false when [[] [{] [(] [<] nest deeper than 512 outside string
      literals, when a closer has no opener, or on any [/] outside a string (so comments are refused). *)

  val json_opt : string -> t option
  (** [Yojson.Safe.from_string], strict: [None] when [depth_ok] fails, on a parse error and on Yojson's extensions
      (NaN, the infinities, a tuple, a variant), so the tree is one the browser's [JSON.parse] reads too. *)

  val view : t -> view
  (** As {!Json.view}: [`Intlit s] is [Int] when it fits, else [String s]. *)

  val member_opt : string -> (string * t) list -> t option
  val to_text : t -> string
  (** Compact re-serialisation; still request text. *)

  val to_out : t -> string
  (** [Req.json-of-tree]: the tree as strict JSON through {!Json_write}. *)
end

module Html : sig
  val raw : string -> string
  (** Identity: the counted escape into trusted HTML. *)

  val text : string -> string
  (** Escapes the five characters ampersand, angle brackets and both quotes. *)

  val of_req : string -> string
  val concat : string list -> string
  val empty : string
  val to_string : string -> string
  val pp_t : Format.formatter -> string -> unit
  val equal_t : string -> string -> bool
  val compare_t : string -> string -> int
  val hash_fold_t : int -> string -> int
end

module Url : sig
  val of_string_opt : string -> string option
  (** An absolute http(s) URL with a host, or a site-relative path starting with one [/]; no control byte,
      space, backslash, a double quote, [<] or [>]. *)

  val of_req_opt : string -> string option
  val percent_encode : string -> string
  (** Every byte outside [A-Za-z0-9-._~] becomes [%XX]. *)

  val with_param : string -> string -> string -> string
  val to_string : string -> string
  val pp_t : Format.formatter -> string -> unit
  val equal_t : string -> string -> bool
  val compare_t : string -> string -> int
  val hash_fold_t : int -> string -> int
end

module Secret : sig
  val of_string : string -> string
  val of_env_opt : string -> string option
  val length : string -> int

  val reveal : string -> string
  (** Identity: the counted escape from [Secret.t] to [string]. *)

  val equal : string -> string -> bool
  (** Constant-time in the longer length. *)
end

module Decimal : sig
  (* Scaled-integer decimals. Scales: cents/pnl 2, ticks/bp 4, micros 6. *)

  (* Strict parser: optional '-' (only if [lo < 0]), digits, optional '.' with 1..[scale] digits; no rounding. *)
  val parse : scale:int -> lo:int -> hi:int -> string -> int option
  val format : int -> int -> string
  (* Value and scale; unreachable for [min_int] (all aliases are bounded far below). *)

  val div_floor : int -> int -> int
  val div_ceil : int -> int -> int
  (* Trusted contract: for [0 < s <= 10^9], [Some r] with [r*s <= a*b < (r+1)*s] (exact, in the integers);
      [None] iff that quotient leaves [[min_int, max_int]]; [Invalid_argument] on [s] out of range. *)
  val mul_div_floor : int -> int -> int -> int option
  (* Scale products, via [mul_div_floor] with scale 10^4 / 10^8; [Invalid_argument] on the impossible overflow. *)
  val mul_bp : int -> int -> int
  val mul_bp_ticks : int -> int -> int
  val notional : int -> int -> int
  val pnl_of_cents : int -> int
  val cents_of_pnl_opt : int -> int option
  (* [of_sql scale parse v]: the SQL hook's decoder; exactly [scale] fraction digits, NULL is [Error "null"]. *)
  val of_sql : int -> (string -> int option) -> string option -> (int, string) result
  (* Per-scale parsers, printers and deriver hooks (pp, equal, compare, hash_fold, json, sexp, gen) for cents, pnl, ticks, micros, bp. *)
  val parse_cents : string -> int option
  val to_string_cents : int -> string
  val pp_cents : Format.formatter -> int -> unit
  val equal_cents : int -> int -> bool
  val compare_cents : int -> int -> int
  val hash_fold_cents : int -> int -> int
  val cents_to_sql : int -> string option
  val cents_of_sql : string option -> (int, string) result
  val cents_to_req_json : int -> string
  val cents_to_yojson : int -> Yojson.Safe.t
  val cents_of_yojson : Yojson.Safe.t -> (int, string) result
  val cents_of_yojson_row : Yojson.Safe.t -> (int, [ `Json_error of string ]) result
  val cents_of_req_json : Yojson.Safe.t -> (int, [ `Json_error of string ]) result
  val cents_to_sexp : int -> Sexplib0.Sexp.t
  val cents_of_sexp : Sexplib0.Sexp.t -> (int, string) result
  val cents_of_sexp_row : Sexplib0.Sexp.t -> (int, [ `Sexp_error of string ]) result
  val gen_cents : int QCheck2.Gen.t
  val parse_pnl : string -> int option
  val to_string_pnl : int -> string
  val pp_pnl : Format.formatter -> int -> unit
  val equal_pnl : int -> int -> bool
  val compare_pnl : int -> int -> int
  val hash_fold_pnl : int -> int -> int
  val pnl_to_sql : int -> string option
  val pnl_of_sql : string option -> (int, string) result
  val pnl_to_req_json : int -> string
  val pnl_to_yojson : int -> Yojson.Safe.t
  val pnl_of_yojson : Yojson.Safe.t -> (int, string) result
  val pnl_of_yojson_row : Yojson.Safe.t -> (int, [ `Json_error of string ]) result
  val pnl_of_req_json : Yojson.Safe.t -> (int, [ `Json_error of string ]) result
  val pnl_to_sexp : int -> Sexplib0.Sexp.t
  val pnl_of_sexp : Sexplib0.Sexp.t -> (int, string) result
  val pnl_of_sexp_row : Sexplib0.Sexp.t -> (int, [ `Sexp_error of string ]) result
  val gen_pnl : int QCheck2.Gen.t
  val parse_ticks : string -> int option
  val to_string_ticks : int -> string
  val pp_ticks : Format.formatter -> int -> unit
  val equal_ticks : int -> int -> bool
  val compare_ticks : int -> int -> int
  val hash_fold_ticks : int -> int -> int
  val ticks_to_sql : int -> string option
  val ticks_of_sql : string option -> (int, string) result
  val ticks_to_req_json : int -> string
  val ticks_to_yojson : int -> Yojson.Safe.t
  val ticks_of_yojson : Yojson.Safe.t -> (int, string) result
  val ticks_of_yojson_row : Yojson.Safe.t -> (int, [ `Json_error of string ]) result
  val ticks_of_req_json : Yojson.Safe.t -> (int, [ `Json_error of string ]) result
  val ticks_to_sexp : int -> Sexplib0.Sexp.t
  val ticks_of_sexp : Sexplib0.Sexp.t -> (int, string) result
  val ticks_of_sexp_row : Sexplib0.Sexp.t -> (int, [ `Sexp_error of string ]) result
  val gen_ticks : int QCheck2.Gen.t
  val parse_micros : string -> int option
  val to_string_micros : int -> string
  val pp_micros : Format.formatter -> int -> unit
  val equal_micros : int -> int -> bool
  val compare_micros : int -> int -> int
  val hash_fold_micros : int -> int -> int
  val micros_to_sql : int -> string option
  val micros_of_sql : string option -> (int, string) result
  val micros_to_req_json : int -> string
  val micros_to_yojson : int -> Yojson.Safe.t
  val micros_of_yojson : Yojson.Safe.t -> (int, string) result
  val micros_of_yojson_row : Yojson.Safe.t -> (int, [ `Json_error of string ]) result
  val micros_of_req_json : Yojson.Safe.t -> (int, [ `Json_error of string ]) result
  val micros_to_sexp : int -> Sexplib0.Sexp.t
  val micros_of_sexp : Sexplib0.Sexp.t -> (int, string) result
  val micros_of_sexp_row : Sexplib0.Sexp.t -> (int, [ `Sexp_error of string ]) result
  val gen_micros : int QCheck2.Gen.t
  val parse_bp : string -> int option
  val to_string_bp : int -> string
  val pp_bp : Format.formatter -> int -> unit
  val equal_bp : int -> int -> bool
  val compare_bp : int -> int -> int
  val hash_fold_bp : int -> int -> int
  val bp_to_sql : int -> string option
  val bp_of_sql : string option -> (int, string) result
  val bp_to_req_json : int -> string
  val bp_to_yojson : int -> Yojson.Safe.t
  val bp_of_yojson : Yojson.Safe.t -> (int, string) result
  val bp_of_yojson_row : Yojson.Safe.t -> (int, [ `Json_error of string ]) result
  val bp_of_req_json : Yojson.Safe.t -> (int, [ `Json_error of string ]) result
  val bp_to_sexp : int -> Sexplib0.Sexp.t
  val bp_of_sexp : Sexplib0.Sexp.t -> (int, string) result
  val bp_of_sexp_row : Sexplib0.Sexp.t -> (int, [ `Sexp_error of string ]) result
  val gen_bp : int QCheck2.Gen.t
end

(** SHA-256 (FIPS 180-4), hand-written; no dependency. *)
module Sha256 : sig
  val hex_of : string -> string
  (** Lowercase hex of a string of any length, two characters a byte. *)

  val raw : string -> string
  (** The 32-byte digest. *)

  val hex : string -> string
  (** The lowercase hex digest, 64 characters: [hex_of (raw s)]. *)
end

(** SHA-512 (FIPS 180-4) over [int64], hand-written; no dependency. *)
module Sha512 : sig
  val raw : string -> string
  (** The 64-byte digest. *)
end

(** [Idem.key]: a key is its string. *)
module Idem : sig
  val of_parts : string list -> string
  (** [Sha256.hex] of the decimal part count and the parts, each escaped ([\\] to [\\\\], the unit separator to [\\x1f]), joined by the unit separator; so [[]] and [[""]] differ. *)

  val to_text : string -> string
  val pp_key : Format.formatter -> string -> unit
end

(** [Digest.t]: the raw digest bytes, 16 for [md5], 32 for [sha256] and 64 for [sha512]. *)
module Digest : sig
  type t = string

  val md5 : string -> t
  (** [Stdlib.Digest.string]. *)

  val sha256 : string -> t
  (** [Sha256.raw]. *)

  val sha512 : string -> t
  (** [Sha512.raw]. *)

  val to_hex : t -> string
  (** Lowercase hex of any length ([Sha256.hex_of]); never [Stdlib.Digest.to_hex], which raises on 32 bytes. *)

  val to_raw : t -> string
  val pp_t : Format.formatter -> t -> unit
  (** Prints the quoted hex. *)

  val equal_t : t -> t -> bool
  val compare_t : t -> t -> int
  val hash_fold_t : int -> t -> int
end

(** [Base64]: the standard alphabet, padded. *)
module Base64 : sig
  val encode : string -> string

  val decode_opt : string -> string option
  (** Strict: [None] unless the length is a multiple of 4, every byte is in the alphabet, [=] occurs only as the
      last one or two bytes and the padding bits are zero; [""] is [Some ""]. *)
end

(** [Outcome.t]: a call that completed, was refused before it ran, or whose result is unknown. *)
module Outcome = Outcome

(** [Bounded]: a cache bounded in entries and weight, with Lru or Fifo eviction and an
    optional ttl, and a queue that refuses a push when full (rt/bounded.ml). *)
module Bounded = Bounded

(** [Quota]: an atomic refined counter; [spend q n] takes [n] units or reports
    [Exhausted] (rt/quota.ml). *)
module Quota = Quota

(** [Instant.t], [Duration.t], [Date.t]: microseconds since 1970-01-01T00:00:00Z,
    microseconds, and days since 1970-01-01: the first two an [instant]/[duration], a [Wide.t] ([int] natively,
    [Int64.t] under melange), the day count an [int], as are offsets (seconds), civil fields
    and TZif indices. The prelude shims are [Nl_rt.Time.<module>_<name>]. Every split of a negative count floors. *)
module Time : sig
  type instant = Wide.t
  (** Microseconds since 1970-01-01T00:00:00Z: [int] natively, [Int64.t] under melange. *)

  type duration = Wide.t
  (** Microseconds. *)

  type weekday = Mon | Tue | Wed | Thu | Fri | Sat | Sun

  val fdiv : int -> int -> int
  (** Floor division. *)

  val fmod : int -> int -> int
  (** [a - b * fdiv a b]: the sign of [b]. *)

  val days_from_civil : int -> int -> int -> int
  (** Hinnant's [days_from_civil]: year, month, day to days since 1970-01-01; exact for every day count whose year fits in an int,
      unchecked (see [date_of_ymd]). *)

  val civil_from_days : int -> int * int * int
  (** Hinnant's [civil_from_days], the inverse. *)

  val iso_weekday_of_days : int -> int
  (** Mon = 1 .. Sun = 7. *)

  (** Date. *)

  val date_weekday : int -> weekday
  val date_iso_weekday : int -> int
  val date_leap_year : int -> bool
  val date_days_in_month : int -> int -> int
  (** Year, month; 0 when the month is outside 1..12. *)

  val date_of_ymd : int -> int -> int -> int option
  (** Year 0..9999, month 1..12, day 1..days-in-month; otherwise [None]. *)

  val date_year : int -> int
  val date_month : int -> int
  val date_day : int -> int

  val date_iso_week : int -> int * int
  (** (ISO year, week 1..53): 2027-01-01 is (2026, 53). *)

  val date_add_days : int -> int -> int
  val date_days_between : int -> int -> int
  (** [date_days_between a b] is [b - a]. *)

  val date_before : int -> int -> bool
  val date_after : int -> int -> bool
  val date_of_epoch_days : int -> int
  val date_to_epoch_days : int -> int

  val date_add_months_clamped : int -> int -> int
  (** The day is clamped to the target month: 2026-01-31 + 1 is 2026-02-28. *)

  val fraction_digits : int -> string
  (** A microsecond part in [[0, 10^6)]: [""] for 0, [".fff"] for whole milliseconds, [".ffffff"] otherwise. *)

  val date_parse : string -> int option
  (** Exactly [YYYY-MM-DD] with the [date_of_ymd] field rules. *)

  val date_to_string : int -> string
  (** [YYYY-MM-DD]; outside years 0000..9999 the expanded year ([+10000], [-0001]). *)

  (** Instant. *)

  val instant_parse : string -> instant option
  (** Strict RFC 3339: [YYYY-MM-DD'T'HH:MM:SS('.'F{1,9})?('Z'|('+'|'-')HH:MM)], uppercase [T] and
      [Z], the offset required, hours 00..23, seconds 00..59, offset 00..23:00..59, fraction digits 7..9 floored.
      [None] when the UTC instant falls outside [[0000-01-01T00:00:00Z, 10000-01-01T00:00:00Z)] after the offset, so
      the decoders take exactly what [instant_to_string] prints for an in-range instant. *)

  val instant_to_string : instant -> string
  (** Always UTC, [YYYY-MM-DDTHH:MM:SS[.fff|.ffffff]Z] ([fraction_digits]); outside years 0000..9999 the expanded
      year, which [instant_parse] refuses. *)

  val instant_of_float_seconds : float -> instant option
  (** Floor to the microsecond; [None] for nan, the infinities and [|x| >= 2^62] microseconds. *)

  val instant_to_float_seconds : instant -> float
  val instant_epoch : instant

  val instant_to_unix_seconds : instant -> int
  (** The [to_unix_*]/[of_unix_*] and [duration_*_us] functions pass a wide count through an [int]: exact natively, refused
      under melange. *)

  val instant_to_unix_ms : instant -> int
  val instant_to_unix_us : instant -> int
  val instant_of_unix_seconds : int -> instant
  val instant_of_unix_ms : int -> instant
  val instant_of_unix_us : int -> instant
  val instant_diff : instant -> instant -> duration
  (** [instant_diff a b] is [a - b]. *)

  val instant_add : instant -> duration -> instant
  val instant_sub : instant -> duration -> instant
  val instant_before : instant -> instant -> bool
  val instant_after : instant -> instant -> bool
  val instant_within : instant -> instant -> duration -> bool
  val instant_min : instant -> instant -> instant
  val instant_max : instant -> instant -> instant

  (** Duration. *)

  val duration_zero : duration
  val duration_of_us : int -> duration
  val duration_of_ms : int -> duration
  val duration_of_seconds : int -> duration
  val duration_of_minutes : int -> duration
  val duration_of_hours : int -> duration
  val duration_of_days : int -> duration
  val duration_to_us : duration -> int

  val duration_to_ms : duration -> int
  (** Floored; under melange it wraps beyond 32 bits of milliseconds (+-24.8 days), as [duration_to_seconds] beyond
      +-68 years. *)

  val duration_to_seconds : duration -> int
  val duration_add : duration -> duration -> duration
  val duration_sub : duration -> duration -> duration
  val duration_neg : duration -> duration
  val duration_abs : duration -> duration
  val duration_scale : duration -> int -> duration
  val duration_shorter : duration -> duration -> bool
  val duration_longer : duration -> duration -> bool
  val duration_negative : duration -> bool

  val duration_parse : string -> duration option
  (** ['-'?'PT'(0|[1-9][0-9]{0,12})('.'F{1,6})?'S'], over -2^62 .. 2^62-1 (the native int range) on both targets. *)

  val duration_to_string : duration -> string
  (** The [duration_parse] grammar with the 0/3/6-digit fraction rule of [fraction_digits] ([-PT1.500S], [PT1.000001S], [PT90S]). *)

  (** Deriver hooks. The JSON and sexp decoders take strings only. *)

  val instant_pp_t : Format.formatter -> instant -> unit
  val instant_equal_t : instant -> instant -> bool
  val instant_compare_t : instant -> instant -> int
  val instant_hash_fold_t : int -> instant -> int
  val instant_t_to_yojson : instant -> Yojson.Safe.t
  val instant_t_of_yojson_row : Yojson.Safe.t -> (instant, [ `Json_error of string ]) result
  val instant_t_of_req_json : Yojson.Safe.t -> (instant, [ `Json_error of string ]) result
  val instant_t_to_sexp : instant -> Sexplib0.Sexp.t
  val instant_t_of_sexp_row : Sexplib0.Sexp.t -> (instant, [ `Sexp_error of string ]) result
  val instant_gen_t : instant QCheck2.Gen.t
  (** Uniform over [[1970, 2100)]. *)

  val duration_pp_t : Format.formatter -> duration -> unit
  val duration_equal_t : duration -> duration -> bool
  val duration_compare_t : duration -> duration -> int
  val duration_hash_fold_t : int -> duration -> int
  val duration_t_to_yojson : duration -> Yojson.Safe.t
  val duration_t_of_yojson_row : Yojson.Safe.t -> (duration, [ `Json_error of string ]) result
  val duration_t_of_req_json : Yojson.Safe.t -> (duration, [ `Json_error of string ]) result
  val duration_t_to_sexp : duration -> Sexplib0.Sexp.t
  val duration_t_of_sexp_row : Sexplib0.Sexp.t -> (duration, [ `Sexp_error of string ]) result
  val duration_gen_t : duration QCheck2.Gen.t
  (** Uniform over +-30 days. *)

  val date_pp_t : Format.formatter -> int -> unit
  val date_equal_t : int -> int -> bool
  val date_compare_t : int -> int -> int
  val date_hash_fold_t : int -> int -> int
  val date_t_to_yojson : int -> Yojson.Safe.t
  val date_t_of_yojson_row : Yojson.Safe.t -> (int, [ `Json_error of string ]) result
  val date_t_of_req_json : Yojson.Safe.t -> (int, [ `Json_error of string ]) result
  val date_t_to_sexp : int -> Sexplib0.Sexp.t
  val date_t_of_sexp_row : Sexplib0.Sexp.t -> (int, [ `Sexp_error of string ]) result
  val date_gen_t : int QCheck2.Gen.t
  (** Uniform over 1900-01-01 .. 2100-12-31. *)

  val date_weekday_text : weekday -> string
  (** ["Mon"] .. ["Sun"]: the weekday's show and wire form. *)

  val date_weekday_rank : weekday -> int
  (** The ISO number, Monday 1 .. Sunday 7: the order of [date_compare_weekday]. *)

  val date_weekday_of_text : string -> weekday option
  (** Exactly ["Mon"] .. ["Sun"]; any other case or spelling is [None]. *)

  val date_pp_weekday : Format.formatter -> weekday -> unit
  val date_equal_weekday : weekday -> weekday -> bool
  val date_compare_weekday : weekday -> weekday -> int
  val date_hash_fold_weekday : int -> weekday -> int
  val date_weekday_to_yojson : weekday -> Yojson.Safe.t
  val date_weekday_of_yojson_row : Yojson.Safe.t -> (weekday, [ `Json_error of string ]) result
  val date_weekday_of_req_json : Yojson.Safe.t -> (weekday, [ `Json_error of string ]) result
  val date_weekday_to_sexp : weekday -> Sexplib0.Sexp.t
  val date_weekday_of_sexp_row : Sexplib0.Sexp.t -> (weekday, [ `Sexp_error of string ]) result
  val date_gen_weekday : weekday QCheck2.Gen.t
  (** Uniform over the seven. *)

  (** The SQL hooks; a NULL is [Error "null"]. *)

  val instant_to_sql : instant -> string option
  (** RFC 3339 in UTC, as [instant_to_string]. *)

  val instant_of_sql : string option -> (instant, string) result
  (** RFC 3339, or the server's timestamptz text [YYYY-MM-DD HH:MM:SS[.frac]] with a [+-HH], [+-HH:MM] or
      [+-HH:MM:SS] offset. *)

  val date_to_sql : int -> string option
  val date_of_sql : string option -> (int, string) result
  val weekday_to_sql : weekday -> string option
  val weekday_of_sql : string option -> (weekday, string) result

  (** The to-req-json hooks: the JSON string each of-req-json hook reads. *)

  val instant_t_to_req_json : instant -> string
  val duration_t_to_req_json : duration -> string
  val date_t_to_req_json : int -> string
  val date_weekday_to_req_json : weekday -> string

  (** Zones. *)

  type posix_day = Mwd of int * int * int | Jul of int | Yday of int
  (** A POSIX TZ rule day: [M m.w.d] (week 5 = the last such weekday), [J n] (1-365, Feb 29 never counted),
      [n] (0-365, Feb 29 counted). *)

  type posix_dst = { dst_name : string; dst_off : int; start : posix_day; start_at : int; stop : posix_day; stop_at : int }
  (** The DST half of a rule: its offset (seconds east), and when it starts and stops (seconds after local
      midnight, within +-167 h; the start read in standard time, the stop in DST). *)

  type posix = { std_name : string; std_off : int; dst : posix_dst option }
  (** A POSIX TZ rule (RFC 8536 3.3); offsets are seconds east, though the text counts west. *)

  type tz = { name : string; trans : Wide.t array; idx : int array; offsets : int array; rule : posix option }
  (** A zone: transitions ascending (us), the [offsets] index in force from each, [offsets.(0)] before the
      first and [rule] after the last. *)

  type datetime = { us : Wide.t; off : int; zone : string }
  (** A view of the instant [us] in the zone named [zone], whose offset there is [off] seconds east. *)

  type resolved = Exact of Wide.t | Fold of Wide.t * Wide.t | Gap of Wide.t
  (** A wall time: once; twice ([Fold (a, b)], [a] earlier); or never ([Gap i], read with the pre-gap offset). *)

  val tz_utc_zone : tz
  (** Named ["UTC"]. *)

  val tz_fixed : int -> tz option
  (** A fixed offset of seconds east, [|s| <= 86340], named ["+05:30"] (with [":SS"] when it has seconds). *)

  val tz_of_posix : string -> tz option
  (** A POSIX TZ rule, ["EST5EDT,M3.2.0,M11.1.0"], named by its text. A DST name needs its rule; offset hours
      0-24, rule times +-167 h. *)

  val tz_of_tzif : string -> string -> tz option
  (** [tz_of_tzif name bytes]: RFC 8536 v1-v4. A v2+ file is read from its 64-bit block and its footer (which
      must parse with [tz_of_posix], or be empty); a v1-only file from its 32-bit block. None for anything
      malformed, and for a file with leap-second records. *)

  val tz_name : tz -> string
  val tz_pp_t : Format.formatter -> tz -> unit
  (** The name. *)

  val tz_offset_at : tz -> instant -> int
  (** The offset (seconds east) in force at an instant. *)

  val datetime_in_zone : tz -> instant -> datetime
  val datetime_in_utc : instant -> datetime
  val datetime_instant : datetime -> instant
  val datetime_year : datetime -> int
  val datetime_month : datetime -> int
  val datetime_day : datetime -> int
  val datetime_hour : datetime -> int
  val datetime_minute : datetime -> int
  val datetime_second : datetime -> int
  val datetime_micro : datetime -> int
  val datetime_date : datetime -> int
  (** The local date; this and the civil fields leave [Wide] after the division that bounds them below 2^31 (a day
      count of any instant fits: +-5.8 million years). *)

  val datetime_weekday : datetime -> weekday

  val datetime_offset : datetime -> duration
  (** The offset as a duration (us). *)

  val datetime_zone_name : datetime -> string

  val datetime_of_civil : tz -> int -> int -> int -> int -> resolved option
  (** [datetime_of_civil z date hour minute second]; None when a field is out of range. *)

  val datetime_earliest : resolved -> instant
  (** [Exact i] and [Gap i] give [i], [Fold (a, _)] gives [a]. *)

  val tz_transition_in : tz -> instant -> instant -> instant
  (** [tz_transition_in z lo hi]: the first instant in [(lo, hi]] whose offset differs from [lo]'s, by bisection;
      [hi]'s offset must differ. *)

  val datetime_start_of_day : tz -> int -> instant
  (** The first instant whose local date is the given one: 00:00, or, when 00:00 is in a gap, the transition
      instant, also when the jump crosses midnight (Toronto 1919, 23:30 to 00:30). *)

  val datetime_next_date_change : tz -> instant -> int -> instant
  (** [datetime_next_date_change z cur d]: the first instant after [cur] (whose local date is [d]) with another
      local date: the next local midnight or a transition that moves the date. *)

  val datetime_split_days : tz -> instant -> instant -> (int * duration) list
  (** [[from, till)] cut at every change of the local date: [(date, length)] per run, each instant booked to its
      [datetime_date]; one pair per date except where a transition across midnight repeats a date (Moncton
      1987-2011 fell back from 00:01 to 23:01) or skips one; [] when [from >= till]. *)

  val datetime_to_rfc3339 : datetime -> string
  (** ["2026-11-30T19:00:00-08:00"], the fraction by the 0/3/6-digit rule; a view in the zone named ["UTC"]
      ends in [Z]. *)

  val datetime_to_basic : datetime -> string
  (** RFC 5545 form 2 in UTC, whole seconds: ["20261201T030000Z"]. *)

  val datetime_to_local_input : datetime -> string
  (** ["2026-11-30T19:00"], [":SS"] when the second is nonzero; no fraction. *)

  val datetime_of_local_input : tz -> string -> resolved option
  (** [YYYY-MM-DD'T'HH:MM(':'SS)?] in the zone. *)

  val datetime_pp_t : Format.formatter -> datetime -> unit
  (** ["2026-11-30T19:00:00-08:00[America/Los_Angeles]"] (RFC 9557). *)

  val datetime_equal_t : datetime -> datetime -> bool
  val datetime_compare_t : datetime -> datetime -> int
  val datetime_hash_fold_t : int -> datetime -> int
  (** By the instant, then the zone name. *)
end

(** Route core: what [(derive route-params)] builds and the fixed error body.
    Stdlib only; inlined in module mode and in the melange core. *)
module Route_core : sig
  type json = Num | Bool | Str | Raw
  (** How a field's text is written in a JSON body: a number, a boolean, a string, or (a body-only field outside
      the path and query types) JSON text written by its [to-req-json] encoder. *)

  type shape = { accepts : string; json : json }
  (** [accepts] names the type in a decode message (["int"], ["bool"], ["text"], ["date YYYY-MM-DD"], an enum's name). *)

  type 'v param = { info : shape; enc : 'v -> string; dec : string -> 'v option }
  (** One field type's codec: [enc] the value's text, not percent-encoded; [dec] a gate from request text. *)

  type field = { name : string; wire : string; is_list : bool; shape : shape }
  (** A params record's field: its nl name, its wire name ([(key "w")] or the name), whether it is a [(list t)]. *)

  type 'p params = { fields : field list; encode : 'p -> (string * string list) list; decode : (string -> string list) -> ('p, string) result }
  (** [encode] gives each field's wire name and texts, in field order; [decode] reads them through a lookup by wire
      name (the values in request order; [[]] when absent) and stops at the first bad field. *)

  type code = Bad_params | No_route | Method_not_allowed | Unsupported_media | Server_error

  val int_of_text : string -> int option
  (** Canonical decimal within -2^31 .. 2^31-1 (the browser's int): no sign but a leading [-], no leading zero, no [-0]. *)

  val int_param : int param
  val bool_param : bool param
  (** ["true"] / ["false"] exactly. *)

  val text_param : string param
  val date_param : int param
  (** [Time.date_to_string] / [Time.date_parse]. *)

  val enum_param : string -> (string * 'v) list -> 'v param
  (** Nullary constructors by wire name; [enc] compares structurally ([Invalid_argument] for a value not listed). *)

  val field : string -> string -> 'v param -> field
  val list_field : string -> string -> 'v param -> field
  val put : 'v param -> 'v -> string list
  val put_list : 'v param -> 'v list -> string list
  val expected : 'v param -> string -> string

  val one : 'v param -> string -> string list -> ('v, string) result
  (** Exactly one value: ["w: missing"], ["w: repeated"], ["w: expected int"]; never the request text. *)

  val many : 'v param -> string -> string list -> ('v list, string) result

  val json_field : string -> string -> field
  (** A body-only field: its value travels as one JSON text ([Raw]), written by [to-req-json], read by [of-req-json]
      (Route.one-json). *)

  val make : field list -> ('p -> (string * string list) list) -> ((string -> string list) -> ('p, string) result) -> 'p params
  val encode_params : 'p params -> 'p -> (string * string list) list
  val decode_params : 'p params -> (string -> string list) -> ('p, string) result
  val code_text : code -> string
  val code_of_text : string -> code option

  val error_json : code -> string -> string
  (** [["Route-error","<code>","<text>"]]. *)

  val read_string : string -> int -> (string * int) option
  (** The JSON string literal at the index and the index after it; escapes decoded ([\\u] to UTF-8, surrogate pairs
      joined, a lone surrogate refused); a raw control byte refused. *)

  val error_of_json : string -> (code * string) option
  (** The inverse of [error_json], whitespace allowed between tokens; [None] for any other text. *)

  type seg = Lit of string | Param of string
  (** A pattern segment: a literal, or [:name] naming a params field. *)

  val lit_byte : char -> bool
  val param_name : string -> bool
  val clip_seg : string -> string

  val parse_pattern : string -> (seg list, string) result
  (** ["/todos/:id/done"] into its segments ([["/"]] is none). [Error] (the [route/bad-pattern] text; the compiler's
      copy is Route_check.parse_pattern) for an empty pattern, one not starting with [/], an empty segment ([//] or a
      trailing [/]), [.] or [..], a literal byte outside [a-z A-Z 0-9 - . _ ~], a parameter name outside
      [[a-z][a-z0-9-]*], or a repeated parameter. *)
end

(** Deployments: the environment-indexed settings table and the pure selection over
    [NL_DEPLOY]. Stdlib only; inlined in module mode and in the melange core. *)
module Deploy : sig
  type settings = private { env_name : string; available : bool; host : string; port : int; database : string; user : string; password_env : string }
  (** [env_name] is ["dev"], ["test"], ["staging"] or ["prod"]; [available] is [false] only for the [no_*] values. *)

  type table = { dev : settings; test : settings; staging : settings; prod : settings }
  type selected = Dev of settings | Test of settings | Staging of settings | Prod of settings
  type error = Unset | Unknown of string | Unavailable of string | Under_test of string | Password_unset of string

  val dev_settings : host:string -> port:int -> database:string -> user:string -> password_env:string -> settings
  val test_settings : host:string -> port:int -> database:string -> user:string -> password_env:string -> settings
  val staging_settings : host:string -> port:int -> database:string -> user:string -> password_env:string -> settings
  val prod_settings : host:string -> port:int -> database:string -> user:string -> password_env:string -> settings
  val no_dev : settings
  val no_test : settings
  val no_staging : settings
  val no_prod : settings
  (** An environment the site does not have: selecting it is [Error (Unavailable name)]. *)

  val make_table : dev:settings -> test:settings -> staging:settings -> prod:settings -> table
  (** [Deploy.table] (its OCaml name differs from the type's, so module mode inlines the type without the value). *)

  val env_of_string : string -> string option
  (** The name itself for exactly ["dev"], ["test"], ["staging"], ["prod"] (no case folding, no trimming). *)

  val select_with : getenv:(string -> string option) -> under_test:bool -> table -> (selected, error) result
  (** [getenv "NL_DEPLOY"]: unset is [Unset]; not a name is [Unknown] (clipped to 40 bytes); under the test mark any name
      but ["test"] is [Under_test name]; a [no_*] entry is [Unavailable name]. Nothing else is read. *)

  val marked : getenv:(string -> string option) -> in_process:bool -> bool
  (** The test mark the Eio wrappers pass as [under_test]: [in_process] (the caller passes
      {!under_test} [()]) or [getenv "NL_TEST_CHILD" = Some "1"], which {!Test.main} sets before any test runs, so a
      process a test starts and a second runtime copy both see it. It can only restrict. *)

  val check : getenv:(string -> string option) -> under_test:bool -> settings -> (string, error) result
  (** [config-of]'s refusals, in order, shared by [Nl_rt_sql] and [Nl_rt_mssql]: [available = false] is
      [Unavailable env_name] (checked before any field is read: a [no_*] entry's fields are empty); [under_test] with
      [env_name <> "test"] is [Under_test env_name]; [getenv password_env] unset or empty is
      [Password_unset password_env]. Otherwise the password text, which no error ever carries. *)

  val name_of : selected -> string
  val host : settings -> string
  val port : settings -> int
  val database : settings -> string
  val user : settings -> string
  val password_env : settings -> string
  val pp_error : Format.formatter -> error -> unit
  (** The nl spelling: [Unset], [(Unknown "x")], [(Under-test "prod")]. *)

  val equal_error : error -> error -> bool
end

module Sql : sig
  (* Typed SQL, the pure half. *)

  (** The lexer: skips ['…'] (with [''], and [E'…'] with backslash escapes), ["…"], [--] to the end of the line,
      nested [/* … */] and [$tag$ … $tag$]; keywords are whole words compared lowercase. *)

  type token = Word of string | Quoted of string | Param of string * int * int | Positional of string | Op of string | Lit

  val tokens : string -> token list
  (** The lexer's token stream (comments and whitespace skipped); exposed for [Nl_rt_sql.exec_batch]'s
      statement-free refusal. *)

  val placeholders : string -> (string * int * int) list
  (** Every [@name] placeholder in source order: the name (with its trailing [?], if any), the offset of the
      [@] and the offset after the name. A name is [[A-Za-z_][A-Za-z0-9_.]*]; any other [@] is an operator. *)

  val rewrite : string -> string * string list
  (** Each placeholder replaced by [$N], [N] fixed by its name's first occurrence, and the distinct names in
      [$1..] order. *)

  val has_dollar_positional : string -> bool
  (** A [$1]-style positional outside strings, identifiers, comments and dollar quotes. *)

  val first_positional : string -> string option
  (** The first such positional as written (["$1"]), if any. *)

  val write_keyword : string -> string option
  (** The first write keyword ([insert update delete merge truncate create alter drop grant revoke call copy
      lock vacuum refresh reindex cluster do]), lowercase; the [update]/[share] of a row-locking clause ([for update],
      [for no key update], [for share], [for key share]) is not one. *)

  val like_params : string -> string list
  (** The distinct placeholders that are an operand of [like], [ilike] or [similar to], directly or through
      a [||] chain; a [::type] cast stays in the chain, a function call ends it. *)

  val read_head : string -> bool
  (** The read allow-list: every statement (split at depth-0 [;], empty ones dropped) is a read: its
      head is [select], [values], [table] or [show] with no [insert update delete merge] word anywhere (row-locking
      clauses aside) and, for [select], no depth-0 [into]; or [explain] not followed by [analyze]/[analyse] (nor by
      an option list naming one); or [with] whose main statement (the first depth-0 [select values table insert
      update delete merge]) is [select], [values] or [table], under the same two conditions. Anything else
      ([begin], [set], [notify], [call], [select ... into], ...) is not a read. *)

  val statement : string -> [ `Read | `Write of string option | `Other ]
  (** The statement's mode: [`Read] when {!read_head}; else the first of [select] or a write keyword
      at paren depth 0 decides it: a write keyword is [`Write], a [select] (or nothing) is [`Other] (neither a read
      nor a write), except that an [insert update delete merge] inside a [with] body (depth > 0, row-locking clauses
      aside) makes it a write with no target. A depth-0 [insert into T], [update [only] T] or [delete from [only] T]
      names its target [T] (lowercase, [schema.table] kept; a quoted identifier keeps its double quotes, as
      [to_regclass] reads it); a missing name is [None]. *)

  val counted : string -> bool
  (** Whether the statement is a bare write whose command tag carries a row count: after an optional leading CTE list
      ([with] [recursive] name [(cols)] [as] [(...)], comma-separated, balanced at depth 0) the first token is [insert],
      [update], [delete] or [merge], and no depth-0 [returning] follows. [Sql.exec-count] needs it. *)

  (** The T-SQL twin: skips ['…'] and [N'…'] (with ['']), [[…]] and ["…"] identifiers, [--] and
      nested [/* … */]; [@\@name] is never a placeholder; [=@x] is [=] then a placeholder. *)

  val tsql_locals : string -> string list
  (** The [declare]d locals ([declare @a int, @b int]), lowercase, in source order. *)

  val tsql_placeholders : string -> (string * int * int) list
  (** As {!placeholders}, minus the declared locals (compared lowercase) and an [exec]'s formal names ([@a =]). *)

  val tsql_rewrite : string -> string * string list
  (** Each placeholder replaced by [@pN], [N] fixed by its name's first occurrence (the positional form
      [sp_executesql] declares), and the distinct names in [@p1..] order. *)

  val tsql_kind : string -> [ `Read | `Write | `Batch | `Ddl | `Refused of string ]
  (** [`Refused reason] for a [#temp] table, a line-alone [GO], [set nocount], or transaction control ([begin tran],
      [commit], [rollback], [save tran]); else [`Ddl] for a depth-0 [create alter drop truncate grant revoke deny]
      or a [select … into]; else [`Read] for one [select] (or [with … select]), [`Write] for one [insert update
      delete merge] (an [insert … select] and a [merge]'s actions are one statement), [`Batch] for anything else:
      more than one statement, [declare set if while begin exec …] (a [case]'s [else]/[end] are not control flow). A
      depth-0 T-SQL statement keyword after the head ([writetext], [setuser], [receive] …, the list [tsql_keywords],
      and [disable trigger], [enable trigger], [move conversation], [get conversation]; [fetch] after [rows] excepted
      after an [offset]) also makes it [`Batch]. *)

  val tsql_read_batch : many:bool -> string -> string option
  (** [None] when the text is a read batch: only [declare @l <type>], [set @l = ..], [select],
      [with .. select], [if]/[else] and bare [begin]..[end] at depth 0, exactly one retrieval [select] (one that sets
      no local) and none under [if]/[else]; with [~many:true] ([Mssql.read-flat-query]) the same walk
      with the one-retrieval rules dropped: at least one retrieval [select], under [if]/[else] too. Else [Some] the
      refusal, naming the word. *)

  val tsql_counted : string -> bool
  (** [tsql_kind] is [`Write] and no depth-0 [output] clause follows: [Mssql.exec-count] needs it. *)

  (** Values, rows, queries. *)

  type value = string option
  (** The text sent for one placeholder or read from one column; [None] is NULL. *)

  type row = (string * value) list
  (** One result row in the server's column order, duplicate names included. *)

  type decode_error = Missing_column of string | Null_column of string | Bad_column of string * string

  type 'c write = 'c
  (** A write query's kind: its conflict type. A read's is [unit]. *)

  type any_conflict = Constraint of string

  (** The errors of both dialects; [Nl_rt_sql] re-exports them with their constructors. *)

  type error = Connection of string | Query of string * string | Decode of decode_error
  (** [Query (code, message)]: the SQLSTATE under Postgres; the runtime's own refusals use codes [nl/…]. *)

  type 'c write_error = Conflict of 'c | Check of string | Foreign_key of string | Not_null of string | Failed of error
  type 'e tx_error = Rolled_back of 'e | Tx_failed of error
  type 'e pooled = Pool_error of error | Returned of 'e

  (** A parameter's declared server type, read by the MSSQL dialect only. [I1]..[I8] and
      [F4]/[F8] stand for the widths [`1]..[`8] (digits are not variant tags; nominal, so the prelude can spell
      them); [Unsupported name] is a field type the sql deriver has no row for. *)
  type int_width = I1 | I2 | I4 | I8
  type float_width = F4 | F8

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

  val declare_params : (string * sqltype) list -> (string, string) result
  (** The [@params] declaration text of [sp_executesql]: [@p1 int,@p2 nvarchar(max)], the
      names positional [@pN] in list order (the rewrite's order); [Error] names an [Unsupported] type. *)

  type ('p, 'r, 'm) query = {
    text : string;  (** the [$N] text sent to the server *)
    names : string list;  (** the placeholder names, in [$1..] order *)
    params : 'p -> (string * value) list;
    rows : row -> ('r, decode_error) result;
    conflicts : string -> 'm option;  (** a constraint name to the write's conflict; [None] for a read *)
    dialect : [ `Pg | `Mssql ];  (** [`Pg] from [read_query]/[write_query] *)
    source : string;  (** the text as written, before the rewrite *)
    kind : [ `Read | `Write | `Batch | `Flat ];
    ptypes : (string * sqltype) list option;  (** the declared parameter types; [None] under Postgres *)
  }

  val read_query : string -> ('p -> (string * value) list) -> (row -> ('r, decode_error) result) -> ('p, 'r, unit) query
  (** The text is rewritten by [rewrite]; building a query sends nothing. *)

  val write_query :
    string -> ('p -> (string * value) list) -> (row -> ('r, decode_error) result) -> (string -> 'c option) -> ('p, 'r, 'c write) query

  val mssql_read_query :
    string -> ('p -> (string * value) list) -> (string * sqltype) list -> (row -> ('r, decode_error) result) -> ('p, 'r, unit) query
  (** The MSSQL twins: the text is rewritten by [tsql_rewrite], [ptypes] is [Some] the list,
      [kind] is [tsql_kind]'s ([`Batch] for anything but a read or a write); [mssql_batch_query]'s is always [`Batch]. *)

  val mssql_write_query :
    string ->
    ('p -> (string * value) list) ->
    (string * sqltype) list ->
    (row -> ('r, decode_error) result) ->
    (string -> 'c option) ->
    ('p, 'r, 'c write) query

  val mssql_batch_query :
    string ->
    ('p -> (string * value) list) ->
    (string * sqltype) list ->
    (row -> ('r, decode_error) result) ->
    (string -> 'c option) ->
    ('p, 'r, 'c write) query

  val mssql_read_batch_query :
    string -> ('p -> (string * value) list) -> (string * sqltype) list -> (row -> ('r, decode_error) result) -> ('p, 'r, unit) query
  (** [Mssql.read-batch-query]: [kind] is always [`Read]; the checker ran [tsql_read_batch]. *)

  val mssql_read_flat_query :
    string -> ('p -> (string * value) list) -> (string * sqltype) list -> (row -> ('r, decode_error) result) -> ('p, 'r, unit) query
  (** [Mssql.read-flat-query]: every result set's rows, in arrival order, through one decoder; the
      checker ran [tsql_read_batch ~many:true]; [kind] is [`Flat], a read whose every result set [Nl_rt_mssql.fetch] reads. *)

  val no_params : unit -> (string * value) list
  val no_rows : row -> (unit, decode_error) result
  (** Always [Ok ()]. *)

  val any_conflict_of_sql : string -> any_conflict option
  (** Always [Some (Constraint name)]. *)

  val text_of : ('p, 'r, 'm) query -> string
  val param_names : ('p, 'r, 'm) query -> string list
  val of_int : int -> value
  val of_bool : bool -> value
  (** ["true"] / ["false"]. *)

  val of_float : float -> value
  (** The shortest of [%.15g], [%.16g], [%.17g] that reads back exactly; ["NaN"], ["Infinity"], ["-Infinity"]. *)

  val of_string : string -> value
  val of_req_text : string -> value
  val null : value
  val of_option : ('a -> value) -> 'a option -> value
  val column_opt : row -> string -> value option
  (** The first column of that name. *)

  val columns : row -> string list
  val is_null : value -> bool
  val to_int_opt : value -> int option
  (** Strict decimal: an optional ['-'] and digits. [None] on NULL and on malformed text, as every [to_*_opt]. *)

  val to_bool_opt : value -> bool option
  (** ["t"], ["true"], ["f"], ["false"]. *)

  val to_float_opt : value -> float option
  (** Digits, signs, ['.'] and exponents, or the server's ["NaN"], ["Infinity"], ["-Infinity"]. *)

  val to_string_opt : value -> string option
  val row_of_list : (string * string option) list -> row
  val escape_like : string -> string
  (** [%], [_] and [\] each prefixed with [\]; the SQL says [like @p || '%' escape '\']. *)
end

(** [Ui]: the pure UI algebra (rt/ui.ml): effects and subscriptions as data,
    keyed slots, nodes and [to_html], the fetch classification. *)
module Ui = Ui

(** [Ui_render]: [Make (D : DOM)], the positional reconciler with keyed children
    (rt/ui_render.ml). *)
module Ui_render = Ui_render

(** [Ui_fake_dom]: the in-memory [Ui_render.DOM] the UI tests render into (rt/ui_fake_dom.ml). *)
module Ui_fake_dom = Ui_fake_dom

(** [Ui_runtime]: [Make (E : ENV)], the interpreter: the world ref, the FIFO
    dispatch queue, effect interpretation, the subscription diff, keyed-request supersede/abort (rt/ui_runtime.ml). *)
module Ui_runtime = Ui_runtime

(** [Ui_test_env]: the scripted [Ui_runtime.ENV] (manual clock, FIFO fetch queue, fired events, a log) over
    [Ui_fake_dom] (rt/ui_test_env.ml). *)
module Ui_test_env = Ui_test_env

(** [Ui_test]: [Ui_runtime.Make (Ui_test_env)] with steps that return the handle, for ui.nli's [once]
    Test.t (rt/ui_test.ml). *)
module Ui_test = Ui_test

(** Routes, both targets. ['j] is the target's [Req.json]. *)
module Route_ui : sig
  type kind = Path | Query | Body

  type failure = Bad_params of string | No_route | Method_not_allowed | Server_error | Decode of string
  (** [Route.failure]: a [Route-error] body's code ([unsupported-media] reads as [Bad_params]), or a reply that does
      not decode. *)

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

  val body_method : Ui.meth -> bool
  val kinds_of : Ui.meth -> Route_core.seg list -> Route_core.field list -> ((Route_core.field * kind) list, string) result
  (** A field named in the pattern is [Path] (one scalar: not a list, not [Raw]); on POST, PUT and PATCH every other
      field is [Body]; on GET, HEAD and DELETE every other field is [Query] and none may be [Raw]. *)

  val make :
    parse:(string -> 'j option) -> Ui.meth -> string -> 'p Route_core.params -> ('r -> string) -> ('j -> ('r, [< `Json_error of string ]) result) -> ('p, 'r, 'j) t
  (** Aborts on a bad pattern or a kind rule broken (the checker refuses both at compile time when it sees them). *)

  val pct : string -> string
  (** Percent-encoding: every byte but [A-Z a-z 0-9 - . _ ~] as [%XX]. *)

  val values : (string * string list) list -> string -> string list
  val body_json : ('p, 'r, 'j) t -> (string * string list) list -> string

  val request : ('p, 'r, 'j) t -> 'p -> Ui.request
  (** The method; the path with each parameter percent-encoded; on GET, HEAD and DELETE the query values in field
      order ([wire=value], both encoded); on POST, PUT and PATCH a [Content-Type: application/json] header and the body
      object of the body fields in field order. *)

  val failure_of : Route_core.code -> string -> failure
  val reply : ('p, 'r, 'j) t -> string -> ('r, failure) result

  val decode : ('p, 'r, 'j) t -> string -> ('r, failure) result
  (** A [Route-error] body is its failure, else the reply decoded ([Decode] when it is not JSON or not an ['r]). *)

  val of_response : ('p, 'r, 'j) t -> Ui.response -> ('r, failure) result
  (** By the status: 200 decodes the reply; otherwise a [Route-error] body is its failure, else [Server_error] for a
      5xx and [Decode "status N"] for any other. *)

  val settle : ('p, 'r, 'j) t -> ('k, ('r, failure) result) Ui.slot -> 'k -> (Ui.response, Ui.error) Outcome.t -> ('k, ('r, failure) result) Ui.slot

  val one_json : parse:(string -> 'j option) -> ('j -> ('v, [< `Json_error of string ]) result) -> string -> string list -> ('v, string) result
end

(** [Route] over this target's [Req.json] (Yojson); not inlined in module mode (it needs [Req_json]). *)
module Route : sig
  type ('p, 'r) t = ('p, 'r, Req_json.t) Route_ui.t

  val make : Ui.meth -> string -> 'p Route_core.params -> ('r -> string) -> (Req_json.t -> ('r, [< `Json_error of string ]) result) -> ('p, 'r) t
  val one_json : (Req_json.t -> ('v, [< `Json_error of string ]) result) -> string -> string list -> ('v, string) result
end

module Par = Par
module Guard = Guard

(** [Lazy_cell]: a value computed at most once, under a mutex (rt/lazy_cell.ml). *)
module Lazy_cell = Lazy_cell
