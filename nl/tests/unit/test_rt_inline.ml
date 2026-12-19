(* Rt_inline, the Stdlib-only runtime helpers module mode inlines as a local
   [module Nl_rt = struct ... end]; Guard joins it, and Rt_inline_eio inlines
   Nl_rt_eio. These tests keep the tables identical to nl/rt/nl_rt.ml, nl/rt/guard.ml and
   nl/rt/eio/nl_rt_eio.ml(i). *)

let syms () = List.map (fun (e : Nl.Rt_inline.entry) -> e.sym) Nl.Rt_inline.table
let eio_syms () = List.map (fun (e : Nl.Rt_inline.entry) -> e.sym) Nl.Rt_inline_eio.table
let show_list l = "[" ^ String.concat "; " l ^ "]"

let count_occurrences hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i acc = if i + n > h then acc else go (i + 1) (if String.sub hay i n = needle then acc + 1 else acc) in
  go 0 0

let index_from hay i needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = if i + n > h then None else if String.sub hay i n = needle then Some i else go (i + 1) in
  go i

(* the submodule of a symbol: Nl_rt.String.x -> Some "String"; Nl_rt.Bounded.Cache.x -> Some "Bounded";
   Nl_rt.div -> None *)
let submodule sym =
  match String.split_on_char '.' sym with _ :: m :: _ :: _ -> Some m | _ -> None

(* the offset in nl_rt.ml of its alias line [module M = M] for submodule [m], when it has one: such a
   submodule (Guard, Outcome, Ui) comes from its own file nl/rt/<lowercase M>.ml *)
let alias_offset m =
  let src = Run.read "nl/rt/nl_rt.ml" in
  let line = "module " ^ m ^ " = " ^ m in
  let rec go i =
    match index_from src i line with
    | None -> None
    | Some j ->
        let k = j + String.length line in
        if (j = 0 || src.[j - 1] = '\n') && (k = String.length src || src.[k] = '\n') then Some j else go (j + 1)
  in
  go 0

let aliased sym = match submodule sym with Some m -> alias_offset m <> None | None -> false

(* the source file an entry comes from: Nl_rt_eio.* from nl_rt_eio.ml, an aliased submodule's from its own
   file, the rest from nl_rt.ml *)
let source_of sym =
  if String.starts_with ~prefix:"Nl_rt_eio." sym then "nl/rt/eio/nl_rt_eio.ml"
  else
    match submodule sym with
    | Some m when aliased sym -> "nl/rt/" ^ String.uncapitalize_ascii m ^ ".ml"
    | _ -> "nl/rt/nl_rt.ml"

(* the region of its source an entry must come from: the whole file, or [module M = struct] to the next "\nend" *)
let region sym =
  let src = Run.read (source_of sym) in
  match submodule sym with
  | None -> src
  | Some _ when aliased sym -> src
  | Some m -> (
      let head = "\nmodule " ^ m ^ " = struct\n" in
      match index_from src 0 head with
      | None -> failwith ("no module " ^ m ^ " in nl_rt.ml")
      | Some i -> (
          let start = i + String.length head in
          match index_from src start "\nend" with
          | None -> failwith ("module " ^ m ^ " has no end")
          | Some j -> String.sub src start (j - start)))

(* the entry's text occurs once in its region, as whole lines *)
let own_text (e : Nl.Rt_inline.entry) =
  let r = region e.sym in
  let n = count_occurrences r e.text in
  if n <> 1 then failwith (Printf.sprintf "%s: its text occurs %d times in its region of %s" e.sym n (source_of e.sym));
  let i = Option.get (index_from r 0 e.text) in
  let j = i + String.length e.text in
  if not ((i = 0 || r.[i - 1] = '\n') && (j = String.length r || r.[j] = '\n')) then failwith (e.sym ^ ": text is not whole lines")

(* [ocamlc -c] (or [ocamlfind ocamlc -package pkgs -c]) of [text] as [name.ml] in [dir], with [flags], after
   [mli] as [name.mli] when given *)
let compile_ok ?pkgs ?(flags = []) ?mli dir name text =
  let file ext s = let p = Filename.concat dir (name ^ ext) in Out_channel.with_open_bin p (fun oc -> Out_channel.output_string oc s); p in
  let path = file ".ml" text in
  let intf = match mli with Some m -> [ file ".mli" m ] | None -> [] in
  let log = Filename.concat dir (name ^ ".log") in
  let head = match pkgs with None -> [ "ocamlc" ] | Some p -> [ "ocamlfind"; "ocamlc"; "-package"; p ] in
  let args = head @ flags @ [ "-c" ] @ intf @ [ path ] in
  let cmd = Filename.quote_command (List.hd args) (List.tl args) ~stdout:log ~stderr:log in
  Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote dir) cmd) = 0

(* the name the text binds: [let <name>], [exception <name>], [type <params> <name>], [module type <name>] or
   [module <name>], after the indentation *)
let defined_name text =
  let t = String.trim text in
  let word s = let n = String.length s in let rec go i = if i < n && Nl.Rt_inline.is_ident_char s.[i] then go (i + 1) else i in String.sub s 0 (go 0) in
  let rest p = String.sub t (String.length p) (String.length t - String.length p) in
  let after p = if String.starts_with ~prefix:p t then Some (word (rest p)) else None in
  let type_name () =
    let r = rest "type " in
    if String.starts_with ~prefix:"'" r then
      (* [type 'a t]: the parameter, then the name *)
      let r = String.sub r 1 (String.length r - 1) in
      let p = word r in
      word (String.trim (String.sub r (String.length p) (String.length r - String.length p)))
    else if String.starts_with ~prefix:"(" r then
      (* [type ('a, 'e) t]: the name follows the closing parenthesis *)
      match String.index_opt r ')' with
      | Some i -> word (String.trim (String.sub r (i + 1) (String.length r - i - 1)))
      | None -> ""
    else word r
  in
  match (match after "let rec " with Some n -> Some n | None -> after "let ") with
  | Some n -> n
  | None -> (
      match after "exception " with
      | Some n -> n
      | None -> (
          if String.starts_with ~prefix:"type " t then type_name ()
          else match after "module type " with Some n -> n | None -> ( match after "module " with Some n -> n | None -> "")))

let last_segment sym = List.nth (String.split_on_char '.' sym) (List.length (String.split_on_char '.' sym) - 1)

(* top-level [let x] / [type x] names of an OCaml source, in order *)
let toplevel_names src kw =
  List.filter_map
    (fun l ->
      if String.starts_with ~prefix:(kw ^ " ") l then Some (defined_name l) else None)
    (String.split_on_char '\n' src)

let init () =
  Run.register "rt_inline: each entry's sym names the binding its text defines" (fun () ->
    List.iter
      (fun (e : Nl.Rt_inline.entry) ->
        if defined_name e.text <> last_segment e.sym then
          failwith (Printf.sprintf "%s: its text defines %S" e.sym (defined_name e.text));
        let is_type = List.exists (fun p -> String.starts_with ~prefix:p (String.trim e.text)) [ "type "; "module type " ] in
        (* a [`Definition] (a variant inlined in full) is a type declaration too *)
        if is_type <> (e.kind <> `Value) then failwith (e.sym ^ ": kind does not match its text"))
      (Nl.Rt_inline.table @ Nl.Rt_inline_eio.table);
    (* negative control: get_opt's sym on sub_opt's text is caught *)
    let text sym = (List.find (fun (e : Nl.Rt_inline.entry) -> e.sym = sym) Nl.Rt_inline.table).text in
    Run.eq ~show:Fun.id (defined_name (text "Nl_rt.String.sub_opt")) "sub_opt";
    Run.eq ~show:Fun.id (defined_name (text "Nl_rt.Guard.t")) "t";
    if defined_name (text "Nl_rt.String.sub_opt") = last_segment "Nl_rt.String.get_opt" then failwith "control not caught");
  Run.register "rt_inline: every entry is nl_rt.ml's own text" (fun () ->
    List.iter own_text Nl.Rt_inline.table;
    Run.eq ~show:show_list (syms ())
      [ "Nl_rt.Aborted"; "Nl_rt.in_test_child"; "Nl_rt.under_test"; "Nl_rt.last_abort"; "Nl_rt.serving"; "Nl_rt.abort"; "Nl_rt.todo"; "Nl_rt.check"; "Nl_rt.div";
        "Nl_rt.rem"; "Nl_rt.div_opt"; "Nl_rt.Arr.get_opt"; "Nl_rt.Arr.set_opt"; "Nl_rt.Arr.make"; "Nl_rt.Arr.init"; "Nl_rt.Iarray.t"; "Nl_rt.Iarray.of_list"; "Nl_rt.Iarray.init"; "Nl_rt.Iarray.get_opt"; "Nl_rt.Iarray.get"; "Nl_rt.Iarray.length"; "Nl_rt.Iarray.to_list"; "Nl_rt.List.hd_opt"; "Nl_rt.List.tl_opt"; "Nl_rt.List.last_opt";
        "Nl_rt.List.nth_opt"; "Nl_rt.List.init"; "Nl_rt.List.take"; "Nl_rt.List.drop"; "Nl_rt.List.combine_opt"; "Nl_rt.String.get_opt"; "Nl_rt.String.sub_opt"; "Nl_rt.String.starts_with";
        "Nl_rt.String.ends_with"; "Nl_rt.String.to_list"; "Nl_rt.String.of_list"; "Nl_rt.String.make"; "Nl_rt.String.index_from_opt"; "Nl_rt.String.init";
        "Nl_rt.String.find_opt"; "Nl_rt.String.replace_all"; "Nl_rt.String.split_on";
        "Nl_rt.Int.of_float"; "Nl_rt.Char.chr_opt"; "Nl_rt.Char.to_string"; "Nl_rt.Char.is_digit"; "Nl_rt.Char.is_alpha";
        "Nl_rt.Char.is_space"; "Nl_rt.Option.value"; "Nl_rt.Option.fold"; "Nl_rt.Result.value"; "Nl_rt.Result.fold"; "Nl_rt.Result.equal"; "Nl_rt.Result.compare";
        "Nl_rt.Hashtbl.to_list"; "Nl_rt.rem_opt";
        "Nl_rt.Pp.t"; "Nl_rt.Pp.int"; "Nl_rt.Pp.float"; "Nl_rt.Pp.string"; "Nl_rt.Pp.char"; "Nl_rt.Pp.bool"; "Nl_rt.Pp.unit"; "Nl_rt.Pp.seq"; "Nl_rt.Pp.list"; "Nl_rt.Pp.array"; "Nl_rt.Pp.tuple"; "Nl_rt.Pp.record"; "Nl_rt.Pp.ctor"; "Nl_rt.Pp.option"; "Nl_rt.Pp.result"; "Nl_rt.Pp.opaque"; "Nl_rt.Pp.to_string";
        "Nl_rt.Wide.t"; "Nl_rt.Wide.zero"; "Nl_rt.Wide.one"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.to_int"; "Nl_rt.Wide.to_int_opt"; "Nl_rt.Wide.of_string"; "Nl_rt.Wide.to_string"; "Nl_rt.Wide.to_float"; "Nl_rt.Wide.of_float_floor"; "Nl_rt.Wide.add"; "Nl_rt.Wide.sub"; "Nl_rt.Wide.mul"; "Nl_rt.Wide.neg"; "Nl_rt.Wide.abs"; "Nl_rt.Wide.succ"; "Nl_rt.Wide.pred"; "Nl_rt.Wide.div"; "Nl_rt.Wide.rem"; "Nl_rt.Wide.fdiv"; "Nl_rt.Wide.fmod"; "Nl_rt.Wide.compare"; "Nl_rt.Wide.equal"; "Nl_rt.Wide.min"; "Nl_rt.Wide.max"; "Nl_rt.Wide.max_int"; "Nl_rt.Wide.min_int"; "Nl_rt.Wide.hash"; "Nl_rt.Wide.land_max_int"; "Nl_rt.Wide.us_per_second"; "Nl_rt.Wide.us_per_minute"; "Nl_rt.Wide.us_per_hour"; "Nl_rt.Wide.us_per_day";
        "Nl_rt.Hash.init"; "Nl_rt.Hash.fold_int"; "Nl_rt.Hash.fold_float"; "Nl_rt.Hash.fold_string"; "Nl_rt.Hash.fold_char"; "Nl_rt.Hash.fold_bool"; "Nl_rt.Hash.fold_unit"; "Nl_rt.Hash.finish";
        "Nl_rt.Seq.take"; "Nl_rt.Float.to_fixed"; "Nl_rt.Float.round"; "Nl_rt.Float.to_string"; "Nl_rt.Float.of_string_opt"; "Nl_rt.Json_write.escape_into"; "Nl_rt.Json_write.string"; "Nl_rt.Json_write.int"; "Nl_rt.Json_write.bool"; "Nl_rt.Json_write.null"; "Nl_rt.Json_write.float"; "Nl_rt.Json_write.array"; "Nl_rt.Json_write.obj"; "Nl_rt.Json_write.to_text";
        "Nl_rt.Req.of_string"; "Nl_rt.Req.unchecked"; "Nl_rt.Req.length"; "Nl_rt.Req.equal"; "Nl_rt.Req.starts_with"; "Nl_rt.Req.ends_with"; "Nl_rt.Req.contains"; "Nl_rt.Req.contains_char"; "Nl_rt.Req.index_opt"; "Nl_rt.Req.rindex_opt"; "Nl_rt.Req.sub_opt"; "Nl_rt.Req.split"; "Nl_rt.Req.trim"; "Nl_rt.Req.lowercase"; "Nl_rt.Req.uppercase"; "Nl_rt.Req.append"; "Nl_rt.Req.all_bytes"; "Nl_rt.Req.segment_opt"; "Nl_rt.Req.path_opt"; "Nl_rt.Req.header_value_opt"; "Nl_rt.Req.slug_opt"; "Nl_rt.Req.to_int_opt"; "Nl_rt.Req.to_bool_opt"; "Nl_rt.Req.one_of_opt"; "Nl_rt.Req.equal_text"; "Nl_rt.Req.compare_text"; "Nl_rt.Req.hash_fold_text"; "Nl_rt.Req.text_to_sql"; "Nl_rt.Html.raw"; "Nl_rt.Html.text"; "Nl_rt.Html.of_req"; "Nl_rt.Html.concat"; "Nl_rt.Html.empty"; "Nl_rt.Html.to_string"; "Nl_rt.Html.pp_t"; "Nl_rt.Html.equal_t"; "Nl_rt.Html.compare_t"; "Nl_rt.Html.hash_fold_t"; "Nl_rt.Url.of_string_opt"; "Nl_rt.Url.of_req_opt"; "Nl_rt.Url.percent_encode"; "Nl_rt.Url.with_param"; "Nl_rt.Url.to_string"; "Nl_rt.Url.pp_t"; "Nl_rt.Url.equal_t"; "Nl_rt.Url.compare_t"; "Nl_rt.Url.hash_fold_t"; "Nl_rt.Secret.of_string"; "Nl_rt.Secret.of_env_opt"; "Nl_rt.Secret.length"; "Nl_rt.Secret.reveal"; "Nl_rt.Secret.equal";
        "Nl_rt.Decimal.pow10"; "Nl_rt.Decimal.parse"; "Nl_rt.Decimal.format"; "Nl_rt.Decimal.div_floor"; "Nl_rt.Decimal.div_ceil"; "Nl_rt.Decimal.mul_div_floor"; "Nl_rt.Decimal.impossible"; "Nl_rt.Decimal.mul_bp"; "Nl_rt.Decimal.mul_bp_ticks"; "Nl_rt.Decimal.notional"; "Nl_rt.Decimal.pnl_of_cents"; "Nl_rt.Decimal.cents_of_pnl_opt"; "Nl_rt.Decimal.of_sql"; "Nl_rt.Decimal.parse_cents"; "Nl_rt.Decimal.to_string_cents"; "Nl_rt.Decimal.pp_cents"; "Nl_rt.Decimal.equal_cents"; "Nl_rt.Decimal.compare_cents"; "Nl_rt.Decimal.hash_fold_cents"; "Nl_rt.Decimal.cents_to_sql"; "Nl_rt.Decimal.cents_of_sql"; "Nl_rt.Decimal.cents_to_req_json"; "Nl_rt.Decimal.parse_pnl"; "Nl_rt.Decimal.to_string_pnl"; "Nl_rt.Decimal.pp_pnl"; "Nl_rt.Decimal.equal_pnl"; "Nl_rt.Decimal.compare_pnl"; "Nl_rt.Decimal.hash_fold_pnl"; "Nl_rt.Decimal.pnl_to_sql"; "Nl_rt.Decimal.pnl_of_sql"; "Nl_rt.Decimal.pnl_to_req_json"; "Nl_rt.Decimal.parse_ticks"; "Nl_rt.Decimal.to_string_ticks"; "Nl_rt.Decimal.pp_ticks"; "Nl_rt.Decimal.equal_ticks"; "Nl_rt.Decimal.compare_ticks"; "Nl_rt.Decimal.hash_fold_ticks"; "Nl_rt.Decimal.ticks_to_sql"; "Nl_rt.Decimal.ticks_of_sql"; "Nl_rt.Decimal.ticks_to_req_json"; "Nl_rt.Decimal.parse_micros"; "Nl_rt.Decimal.to_string_micros"; "Nl_rt.Decimal.pp_micros"; "Nl_rt.Decimal.equal_micros"; "Nl_rt.Decimal.compare_micros"; "Nl_rt.Decimal.hash_fold_micros"; "Nl_rt.Decimal.micros_to_sql"; "Nl_rt.Decimal.micros_of_sql"; "Nl_rt.Decimal.micros_to_req_json"; "Nl_rt.Decimal.parse_bp"; "Nl_rt.Decimal.to_string_bp"; "Nl_rt.Decimal.pp_bp"; "Nl_rt.Decimal.equal_bp"; "Nl_rt.Decimal.compare_bp"; "Nl_rt.Decimal.hash_fold_bp"; "Nl_rt.Decimal.bp_to_sql"; "Nl_rt.Decimal.bp_of_sql"; "Nl_rt.Decimal.bp_to_req_json";
        "Nl_rt.Sha256.k"; "Nl_rt.Sha256.hex_of"; "Nl_rt.Sha256.raw"; "Nl_rt.Sha256.hex"; "Nl_rt.Sha512.k"; "Nl_rt.Sha512.raw"; "Nl_rt.Idem.escape"; "Nl_rt.Idem.of_parts"; "Nl_rt.Idem.to_text"; "Nl_rt.Idem.pp_key";
        "Nl_rt.Digest.t"; "Nl_rt.Digest.md5"; "Nl_rt.Digest.sha256"; "Nl_rt.Digest.sha512"; "Nl_rt.Digest.to_hex"; "Nl_rt.Digest.to_raw"; "Nl_rt.Digest.pp_t"; "Nl_rt.Digest.equal_t"; "Nl_rt.Digest.compare_t"; "Nl_rt.Digest.hash_fold_t";
        "Nl_rt.Base64.alphabet"; "Nl_rt.Base64.encode"; "Nl_rt.Base64.sextet"; "Nl_rt.Base64.decode_opt"; "Nl_rt.Outcome.t"; "Nl_rt.Outcome.map"; "Nl_rt.Outcome.bind"; "Nl_rt.Outcome.to_result";
        "Nl_rt.Bounded.stamp"; "Nl_rt.Bounded.policy"; "Nl_rt.Bounded.added"; "Nl_rt.Bounded.pushed"; "Nl_rt.Bounded.Cache.entry"; "Nl_rt.Bounded.Cache.t"; "Nl_rt.Bounded.Cache.make"; "Nl_rt.Bounded.Cache.expired"; "Nl_rt.Bounded.Cache.live"; "Nl_rt.Bounded.Cache.compact"; "Nl_rt.Bounded.Cache.enqueue"; "Nl_rt.Bounded.Cache.drop"; "Nl_rt.Bounded.Cache.find_opt"; "Nl_rt.Bounded.Cache.drop_expired_head"; "Nl_rt.Bounded.Cache.evict"; "Nl_rt.Bounded.Cache.add"; "Nl_rt.Bounded.Cache.remove"; "Nl_rt.Bounded.Cache.length"; "Nl_rt.Bounded.Cache.weight"; "Nl_rt.Bounded.Cache.sweep"; "Nl_rt.Bounded.Cache.clear"; "Nl_rt.Bounded.Queue.t"; "Nl_rt.Bounded.Queue.make"; "Nl_rt.Bounded.Queue.push"; "Nl_rt.Bounded.Queue.pop_opt"; "Nl_rt.Bounded.Queue.length"; "Nl_rt.Quota.t"; "Nl_rt.Quota.spent"; "Nl_rt.Quota.make"; "Nl_rt.Quota.spend"; "Nl_rt.Quota.remaining"; "Nl_rt.Quota.limit"; "Nl_rt.Quota.reset";
        "Nl_rt.Time.instant"; "Nl_rt.Time.duration"; "Nl_rt.Time.weekday"; "Nl_rt.Time.fdiv"; "Nl_rt.Time.fmod"; "Nl_rt.Time.days_from_civil"; "Nl_rt.Time.civil_from_days"; "Nl_rt.Time.iso_weekday_of_days"; "Nl_rt.Time.date_weekday"; "Nl_rt.Time.date_iso_weekday"; "Nl_rt.Time.date_leap_year"; "Nl_rt.Time.date_days_in_month"; "Nl_rt.Time.date_of_ymd"; "Nl_rt.Time.date_year"; "Nl_rt.Time.date_month"; "Nl_rt.Time.date_day"; "Nl_rt.Time.iso_weeks_in_year"; "Nl_rt.Time.date_iso_week"; "Nl_rt.Time.date_add_days"; "Nl_rt.Time.date_days_between"; "Nl_rt.Time.date_before"; "Nl_rt.Time.date_after"; "Nl_rt.Time.date_of_epoch_days"; "Nl_rt.Time.date_to_epoch_days"; "Nl_rt.Time.date_add_months_clamped"; "Nl_rt.Time.digits_at"; "Nl_rt.Time.ymd_at"; "Nl_rt.Time.frac_scale"; "Nl_rt.Time.fraction_digits"; "Nl_rt.Time.year_string"; "Nl_rt.Time.date_parse"; "Nl_rt.Time.date_to_string"; "Nl_rt.Time.instant_parse"; "Nl_rt.Time.instant_to_string"; "Nl_rt.Time.instant_of_float_seconds"; "Nl_rt.Time.instant_to_float_seconds"; "Nl_rt.Time.instant_epoch"; "Nl_rt.Time.instant_to_unix_seconds"; "Nl_rt.Time.instant_to_unix_ms"; "Nl_rt.Time.instant_to_unix_us"; "Nl_rt.Time.instant_of_unix_seconds"; "Nl_rt.Time.instant_of_unix_ms"; "Nl_rt.Time.instant_of_unix_us"; "Nl_rt.Time.instant_diff"; "Nl_rt.Time.instant_add"; "Nl_rt.Time.instant_sub"; "Nl_rt.Time.instant_before"; "Nl_rt.Time.instant_after"; "Nl_rt.Time.instant_within"; "Nl_rt.Time.instant_min"; "Nl_rt.Time.instant_max"; "Nl_rt.Time.duration_zero"; "Nl_rt.Time.duration_of_us"; "Nl_rt.Time.duration_of_ms"; "Nl_rt.Time.duration_of_seconds"; "Nl_rt.Time.duration_of_minutes"; "Nl_rt.Time.duration_of_hours"; "Nl_rt.Time.duration_of_days"; "Nl_rt.Time.duration_to_us"; "Nl_rt.Time.duration_to_ms"; "Nl_rt.Time.duration_to_seconds"; "Nl_rt.Time.duration_add"; "Nl_rt.Time.duration_sub"; "Nl_rt.Time.duration_neg"; "Nl_rt.Time.duration_abs"; "Nl_rt.Time.duration_scale"; "Nl_rt.Time.duration_shorter"; "Nl_rt.Time.duration_longer"; "Nl_rt.Time.duration_negative"; "Nl_rt.Time.duration_parse"; "Nl_rt.Time.duration_to_string"; "Nl_rt.Time.instant_pp_t"; "Nl_rt.Time.instant_equal_t"; "Nl_rt.Time.instant_compare_t"; "Nl_rt.Time.instant_hash_fold_t"; "Nl_rt.Time.duration_pp_t"; "Nl_rt.Time.duration_equal_t"; "Nl_rt.Time.duration_compare_t"; "Nl_rt.Time.duration_hash_fold_t"; "Nl_rt.Time.date_pp_t"; "Nl_rt.Time.date_equal_t"; "Nl_rt.Time.date_compare_t"; "Nl_rt.Time.date_hash_fold_t"; "Nl_rt.Time.date_weekday_text"; "Nl_rt.Time.date_weekday_rank"; "Nl_rt.Time.date_weekday_of_text"; "Nl_rt.Time.date_pp_weekday"; "Nl_rt.Time.date_equal_weekday"; "Nl_rt.Time.date_compare_weekday"; "Nl_rt.Time.date_hash_fold_weekday"; "Nl_rt.Time.instant_to_sql"; "Nl_rt.Time.instant_of_sql"; "Nl_rt.Time.date_to_sql"; "Nl_rt.Time.date_of_sql"; "Nl_rt.Time.weekday_to_sql"; "Nl_rt.Time.weekday_of_sql"; "Nl_rt.Time.instant_t_to_req_json"; "Nl_rt.Time.duration_t_to_req_json"; "Nl_rt.Time.date_t_to_req_json"; "Nl_rt.Time.date_weekday_to_req_json";
        "Nl_rt.Time.posix_day"; "Nl_rt.Time.posix_dst"; "Nl_rt.Time.posix"; "Nl_rt.Time.tz"; "Nl_rt.Time.datetime"; "Nl_rt.Time.resolved"; "Nl_rt.Time.posix_parse"; "Nl_rt.Time.posix_rule_day"; "Nl_rt.Time.posix_edge"; "Nl_rt.Time.posix_offset_at"; "Nl_rt.Time.offset_string"; "Nl_rt.Time.tz_utc_zone"; "Nl_rt.Time.tz_fixed"; "Nl_rt.Time.tz_of_posix"; "Nl_rt.Time.tzif_header"; "Nl_rt.Time.tzif_block_length"; "Nl_rt.Time.tzif_block"; "Nl_rt.Time.tz_of_tzif"; "Nl_rt.Time.tz_name"; "Nl_rt.Time.tz_pp_t"; "Nl_rt.Time.tz_offset_at"; "Nl_rt.Time.datetime_in_zone"; "Nl_rt.Time.datetime_in_utc"; "Nl_rt.Time.datetime_instant"; "Nl_rt.Time.datetime_wall"; "Nl_rt.Time.datetime_date"; "Nl_rt.Time.datetime_year"; "Nl_rt.Time.datetime_month"; "Nl_rt.Time.datetime_day"; "Nl_rt.Time.datetime_hour"; "Nl_rt.Time.datetime_minute"; "Nl_rt.Time.datetime_second"; "Nl_rt.Time.datetime_micro"; "Nl_rt.Time.datetime_weekday"; "Nl_rt.Time.datetime_offset"; "Nl_rt.Time.datetime_zone_name"; "Nl_rt.Time.datetime_of_civil"; "Nl_rt.Time.datetime_earliest"; "Nl_rt.Time.tz_transition_in"; "Nl_rt.Time.datetime_start_of_day"; "Nl_rt.Time.datetime_next_date_change"; "Nl_rt.Time.datetime_split_days"; "Nl_rt.Time.datetime_to_rfc3339"; "Nl_rt.Time.datetime_to_basic"; "Nl_rt.Time.datetime_to_local_input"; "Nl_rt.Time.datetime_of_local_input"; "Nl_rt.Time.datetime_pp_t"; "Nl_rt.Time.datetime_equal_t"; "Nl_rt.Time.datetime_compare_t"; "Nl_rt.Time.datetime_hash_fold_t"; "Nl_rt.Route_core.json"; "Nl_rt.Route_core.shape"; "Nl_rt.Route_core.param"; "Nl_rt.Route_core.field"; "Nl_rt.Route_core.params"; "Nl_rt.Route_core.code"; "Nl_rt.Route_core.int_of_text"; "Nl_rt.Route_core.int_param"; "Nl_rt.Route_core.bool_param"; "Nl_rt.Route_core.text_param"; "Nl_rt.Route_core.date_param"; "Nl_rt.Route_core.enum_param"; "Nl_rt.Route_core.field"; "Nl_rt.Route_core.list_field"; "Nl_rt.Route_core.put"; "Nl_rt.Route_core.put_list"; "Nl_rt.Route_core.expected"; "Nl_rt.Route_core.one"; "Nl_rt.Route_core.many"; "Nl_rt.Route_core.json_field"; "Nl_rt.Route_core.make"; "Nl_rt.Route_core.encode_params"; "Nl_rt.Route_core.decode_params"; "Nl_rt.Route_core.code_text"; "Nl_rt.Route_core.code_of_text"; "Nl_rt.Route_core.error_json"; "Nl_rt.Route_core.read_string"; "Nl_rt.Route_core.error_of_json"; "Nl_rt.Route_core.seg"; "Nl_rt.Route_core.lit_byte"; "Nl_rt.Route_core.param_name"; "Nl_rt.Route_core.clip_seg"; "Nl_rt.Route_core.parse_pattern";
        "Nl_rt.Deploy.settings"; "Nl_rt.Deploy.table"; "Nl_rt.Deploy.selected"; "Nl_rt.Deploy.error"; "Nl_rt.Deploy.make"; "Nl_rt.Deploy.dev_settings"; "Nl_rt.Deploy.test_settings"; "Nl_rt.Deploy.staging_settings"; "Nl_rt.Deploy.prod_settings"; "Nl_rt.Deploy.absent"; "Nl_rt.Deploy.no_dev"; "Nl_rt.Deploy.no_test"; "Nl_rt.Deploy.no_staging"; "Nl_rt.Deploy.no_prod"; "Nl_rt.Deploy.make_table"; "Nl_rt.Deploy.env_of_string"; "Nl_rt.Deploy.clip"; "Nl_rt.Deploy.select_with"; "Nl_rt.Deploy.marked"; "Nl_rt.Deploy.check"; "Nl_rt.Deploy.name_of"; "Nl_rt.Deploy.host"; "Nl_rt.Deploy.port"; "Nl_rt.Deploy.database"; "Nl_rt.Deploy.user"; "Nl_rt.Deploy.password_env"; "Nl_rt.Deploy.pp_error"; "Nl_rt.Deploy.equal_error";
        "Nl_rt.Sql.token"; "Nl_rt.Sql.is_digit"; "Nl_rt.Sql.ident_start"; "Nl_rt.Sql.ident_char"; "Nl_rt.Sql.param_start"; "Nl_rt.Sql.param_char"; "Nl_rt.Sql.op_char"; "Nl_rt.Sql.tokens"; "Nl_rt.Sql.placeholders"; "Nl_rt.Sql.rewrite"; "Nl_rt.Sql.has_dollar_positional"; "Nl_rt.Sql.first_positional"; "Nl_rt.Sql.write_keywords"; "Nl_rt.Sql.write_keyword"; "Nl_rt.Sql.like_params"; "Nl_rt.Sql.read_head"; "Nl_rt.Sql.statement"; "Nl_rt.Sql.counted"; "Nl_rt.Sql.tsql_token"; "Nl_rt.Sql.tsql_tokens"; "Nl_rt.Sql.tsql_heads"; "Nl_rt.Sql.tsql_keywords"; "Nl_rt.Sql.tsql_locals"; "Nl_rt.Sql.tsql_placeholders"; "Nl_rt.Sql.tsql_rewrite"; "Nl_rt.Sql.tsql_refusal"; "Nl_rt.Sql.tsql_kind"; "Nl_rt.Sql.tsql_counted"; "Nl_rt.Sql.tsql_read_batch"; "Nl_rt.Sql.int_width"; "Nl_rt.Sql.float_width"; "Nl_rt.Sql.sqltype"; "Nl_rt.Sql.declare_params"; "Nl_rt.Sql.value"; "Nl_rt.Sql.row"; "Nl_rt.Sql.decode_error"; "Nl_rt.Sql.write"; "Nl_rt.Sql.any_conflict"; "Nl_rt.Sql.error"; "Nl_rt.Sql.write_error"; "Nl_rt.Sql.tx_error"; "Nl_rt.Sql.pooled"; "Nl_rt.Sql.query"; "Nl_rt.Sql.read_query"; "Nl_rt.Sql.write_query"; "Nl_rt.Sql.mssql_kind"; "Nl_rt.Sql.mssql_read_query"; "Nl_rt.Sql.mssql_write_query"; "Nl_rt.Sql.mssql_batch_query"; "Nl_rt.Sql.mssql_read_batch_query"; "Nl_rt.Sql.mssql_read_flat_query"; "Nl_rt.Sql.no_params"; "Nl_rt.Sql.no_rows"; "Nl_rt.Sql.any_conflict_of_sql"; "Nl_rt.Sql.text_of"; "Nl_rt.Sql.param_names"; "Nl_rt.Sql.of_int"; "Nl_rt.Sql.of_bool"; "Nl_rt.Sql.of_float"; "Nl_rt.Sql.of_string"; "Nl_rt.Sql.of_req_text"; "Nl_rt.Sql.null"; "Nl_rt.Sql.of_option"; "Nl_rt.Sql.column_opt"; "Nl_rt.Sql.columns"; "Nl_rt.Sql.is_null"; "Nl_rt.Sql.to_int_opt"; "Nl_rt.Sql.to_bool_opt"; "Nl_rt.Sql.to_float_opt"; "Nl_rt.Sql.to_string_opt"; "Nl_rt.Sql.row_of_list"; "Nl_rt.Sql.escape_like";
        "Nl_rt.Ui.now"; "Nl_rt.Ui.elapsed_ms"; "Nl_rt.Ui.now_to_string"; "Nl_rt.Ui.to_stamp"; "Nl_rt.Ui.instant"; "Nl_rt.Ui.parse_gmt_offset"; "Nl_rt.Ui.meth"; "Nl_rt.Ui.meth_name"; "Nl_rt.Ui.request"; "Nl_rt.Ui.request"; "Nl_rt.Ui.with_method"; "Nl_rt.Ui.with_header"; "Nl_rt.Ui.with_body"; "Nl_rt.Ui.with_timeout_ms"; "Nl_rt.Ui.response"; "Nl_rt.Ui.status_of"; "Nl_rt.Ui.body_of"; "Nl_rt.Ui.headers_of"; "Nl_rt.Ui.header_opt"; "Nl_rt.Ui.make_response"; "Nl_rt.Ui.error"; "Nl_rt.Ui.reply"; "Nl_rt.Ui.outcome_of_reply"; "Nl_rt.Ui.reply_of_outcome"; "Nl_rt.Ui.failure"; "Nl_rt.Ui.classify"; "Nl_rt.Ui.slot"; "Nl_rt.Ui.fetch"; "Nl_rt.Ui.fx"; "Nl_rt.Ui.none"; "Nl_rt.Ui.batch"; "Nl_rt.Ui.map_fx"; "Nl_rt.Ui.delay"; "Nl_rt.Ui.storage_set"; "Nl_rt.Ui.storage_remove"; "Nl_rt.Ui.replace_url"; "Nl_rt.Ui.navigate"; "Nl_rt.Ui.focus"; "Nl_rt.Ui.log"; "Nl_rt.Ui.fetch"; "Nl_rt.Ui.ready_opt"; "Nl_rt.Ui.is_loading"; "Nl_rt.Ui.reset"; "Nl_rt.Ui.load"; "Nl_rt.Ui.settle"; "Nl_rt.Ui.sub"; "Nl_rt.Ui.every"; "Nl_rt.Ui.on_hash"; "Nl_rt.Ui.on_key"; "Nl_rt.Ui.on_visibility"; "Nl_rt.Ui.on_storage"; "Nl_rt.Ui.on_online"; "Nl_rt.Ui.sub_key"; "Nl_rt.Ui.sub_diff"; "Nl_rt.Ui.form"; "Nl_rt.Ui.field_opt"; "Nl_rt.Ui.handler"; "Nl_rt.Ui.prop"; "Nl_rt.Ui.attr"; "Nl_rt.Ui.node"; "Nl_rt.Ui.el"; "Nl_rt.Ui.text"; "Nl_rt.Ui.html"; "Nl_rt.Ui.keyed"; "Nl_rt.Ui.attr"; "Nl_rt.Ui.data"; "Nl_rt.Ui.class_"; "Nl_rt.Ui.id"; "Nl_rt.Ui.href"; "Nl_rt.Ui.src"; "Nl_rt.Ui.value"; "Nl_rt.Ui.checked"; "Nl_rt.Ui.disabled"; "Nl_rt.Ui.selected"; "Nl_rt.Ui.select"; "Nl_rt.Ui.on_click"; "Nl_rt.Ui.on_input"; "Nl_rt.Ui.on_change"; "Nl_rt.Ui.on_submit"; "Nl_rt.Ui.on_key_down"; "Nl_rt.Ui.escape_html"; "Nl_rt.Ui.void_element"; "Nl_rt.Ui.to_html"; "Nl_rt.Ui.program"; "Nl_rt.Ui.make"; "Nl_rt.Ui.step";
        "Nl_rt.Ui_render.DOM"; "Nl_rt.Ui_render.Make"; "Nl_rt.Ui_fake_dom.event"; "Nl_rt.Ui_fake_dom.node"; "Nl_rt.Ui_fake_dom.next_id"; "Nl_rt.Ui_fake_dom.fresh"; "Nl_rt.Ui_fake_dom.create_element"; "Nl_rt.Ui_fake_dom.create_text"; "Nl_rt.Ui_fake_dom.set_text"; "Nl_rt.Ui_fake_dom.set_attribute"; "Nl_rt.Ui_fake_dom.remove_attribute"; "Nl_rt.Ui_fake_dom.same_prop"; "Nl_rt.Ui_fake_dom.put_prop"; "Nl_rt.Ui_fake_dom.is_disabled"; "Nl_rt.Ui_fake_dom.is_selected"; "Nl_rt.Ui_fake_dom.text_of"; "Nl_rt.Ui_fake_dom.option_value"; "Nl_rt.Ui_fake_dom.select_at"; "Nl_rt.Ui_fake_dom.options"; "Nl_rt.Ui_fake_dom.pick"; "Nl_rt.Ui_fake_dom.reset"; "Nl_rt.Ui_fake_dom.set_property"; "Nl_rt.Ui_fake_dom.remove_property"; "Nl_rt.Ui_fake_dom.set_inner_html"; "Nl_rt.Ui_fake_dom.inserted"; "Nl_rt.Ui_fake_dom.removed"; "Nl_rt.Ui_fake_dom.append"; "Nl_rt.Ui_fake_dom.replace"; "Nl_rt.Ui_fake_dom.remove"; "Nl_rt.Ui_fake_dom.add_listener"; "Nl_rt.Ui_fake_dom.add_prevent_default"; "Nl_rt.Ui_fake_dom.remove_listener"; "Nl_rt.Ui_fake_dom.child_count"; "Nl_rt.Ui_fake_dom.nth_child"; "Nl_rt.Ui_fake_dom.event_value"; "Nl_rt.Ui_fake_dom.event_fields"; "Nl_rt.Ui_fake_dom.prevent_default"; "Nl_rt.Ui_fake_dom.to_html"; "Nl_rt.Ui_fake_dom.find_by_id"; "Nl_rt.Ui_fake_dom.fire"; "Nl_rt.Ui_fake_dom.node_id"; "Nl_rt.Ui_fake_dom.ancestor_ids"; "Nl_rt.Ui_fake_dom.find_click_ancestor"; "Nl_rt.Ui_fake_dom.label"; "Nl_rt.Ui_fake_dom.count"; "Nl_rt.Ui_fake_dom.omitted_fields"; "Nl_rt.Ui_fake_dom.is_select"; "Nl_rt.Ui_fake_dom.has_option";
        "Nl_rt.Ui_runtime.ENV"; "Nl_rt.Ui_runtime.Make"; "Nl_rt.Ui_test_env.Dom"; "Nl_rt.Ui_test_env.t"; "Nl_rt.Ui_test_env.create"; "Nl_rt.Ui_test_env.root"; "Nl_rt.Ui_test_env.now"; "Nl_rt.Ui_test_env.online"; "Nl_rt.Ui_test_env.trace"; "Nl_rt.Ui_test_env.console"; "Nl_rt.Ui_test_env.log"; "Nl_rt.Ui_test_env.issue"; "Nl_rt.Ui_test_env.abort"; "Nl_rt.Ui_test_env.complete"; "Nl_rt.Ui_test_env.pending"; "Nl_rt.Ui_test_env.request_text"; "Nl_rt.Ui_test_env.fresh_id"; "Nl_rt.Ui_test_env.arm"; "Nl_rt.Ui_test_env.set_timer"; "Nl_rt.Ui_test_env.set_interval"; "Nl_rt.Ui_test_env.clear"; "Nl_rt.Ui_test_env.advance"; "Nl_rt.Ui_test_env.listen"; "Nl_rt.Ui_test_env.unlisten"; "Nl_rt.Ui_test_env.fire_event"; "Nl_rt.Ui_test_env.storage_set"; "Nl_rt.Ui_test_env.storage_remove"; "Nl_rt.Ui_test_env.replace_url"; "Nl_rt.Ui_test_env.navigate"; "Nl_rt.Ui_test_env.focus"; "Nl_rt.Ui_test.R"; "Nl_rt.Ui_test.t"; "Nl_rt.Ui_test.start"; "Nl_rt.Ui_test.send"; "Nl_rt.Ui_test.respond"; "Nl_rt.Ui_test.tick"; "Nl_rt.Ui_test.fire"; "Nl_rt.Ui_test.at_element"; "Nl_rt.Ui_test.on_element"; "Nl_rt.Ui_test.click"; "Nl_rt.Ui_test.press"; "Nl_rt.Ui_test.release"; "Nl_rt.Ui_test.input"; "Nl_rt.Ui_test.select"; "Nl_rt.Ui_test.submit"; "Nl_rt.Ui_test.world"; "Nl_rt.Ui_test.html"; "Nl_rt.Ui_test.pending"; "Nl_rt.Ui_test.request_text"; "Nl_rt.Ui_test.log"; "Nl_rt.Ui_test.response"; "Nl_rt.Ui_test.stop"; "Nl_rt.Route_ui.kind"; "Nl_rt.Route_ui.failure"; "Nl_rt.Route_ui.t"; "Nl_rt.Route_ui.body_method"; "Nl_rt.Route_ui.kinds_of"; "Nl_rt.Route_ui.make"; "Nl_rt.Route_ui.pct"; "Nl_rt.Route_ui.values"; "Nl_rt.Route_ui.json_number"; "Nl_rt.Route_ui.body_json"; "Nl_rt.Route_ui.request"; "Nl_rt.Route_ui.failure_of"; "Nl_rt.Route_ui.reply"; "Nl_rt.Route_ui.decode"; "Nl_rt.Route_ui.of_response"; "Nl_rt.Route_ui.settle"; "Nl_rt.Route_ui.one_json";
        "Nl_rt.Guard.t"; "Nl_rt.Guard.Lock_order"; "Nl_rt.Guard.held"; "Nl_rt.Guard.poisons"; "Nl_rt.Guard.on_poisoned"; "Nl_rt.Guard.create"; "Nl_rt.Guard.enter"; "Nl_rt.Guard.leave"; "Nl_rt.Guard.with_level";
        "Nl_rt.Guard.poisoned_message"; "Nl_rt.Guard.locked"; "Nl_rt.Guard.with_lock"; "Nl_rt.Guard.swap_lock"; "Nl_rt.Lazy_cell.t"; "Nl_rt.Lazy_cell.cell"; "Nl_rt.Lazy_cell.force" ];
    (* table order is source order: an aliased submodule's entries (Outcome, Bounded, Ui, Guard) sit at its alias line
       [module M = M] in nl_rt.ml, in their own file's order; every other entry at its offset, in its module *)
    let src = Run.read "nl/rt/nl_rt.ml" in
    let pos (e : Nl.Rt_inline.entry) =
      match submodule e.sym with
      | None -> (Option.get (index_from src 0 e.text), 0)
      | Some m when aliased e.sym -> (Option.get (alias_offset m), Option.get (index_from (region e.sym) 0 e.text))
      | Some m -> (Option.get (index_from src (Option.get (index_from src 0 ("\nmodule " ^ m ^ " = struct\n"))) e.text), 0)
    in
    let ps = List.map pos Nl.Rt_inline.table in
    Run.eq ps (List.sort compare ps));
  (* nl/lib/sql/sql_text.ml is the compiler's verbatim copy of Nl_rt.Sql's lexer,
     since the nl library does not link nl_rt: after its header comment it is the lexer entries' texts, in
     table order, separated by blank lines, and nothing else *)
  Run.register "rt_inline: sql_text copy" (fun () ->
    let lexer =
      [ "token"; "is_digit"; "ident_start"; "ident_char"; "param_start"; "param_char"; "op_char"; "tokens"; "placeholders";
        "rewrite"; "has_dollar_positional"; "first_positional"; "write_keywords"; "write_keyword"; "like_params"; "read_head"; "statement"; "counted";
        (* the T-SQL twin *)
        "tsql_token"; "tsql_tokens"; "tsql_heads"; "tsql_keywords"; "tsql_locals"; "tsql_placeholders"; "tsql_rewrite"; "tsql_refusal"; "tsql_kind"; "tsql_counted";
        (* the read batch walk *)
        "tsql_read_batch";
        (* the parameter types and their declaration text *)
        "int_width"; "float_width"; "sqltype"; "declare_params" ]
    in
    let copy = Run.read "nl/lib/sql/sql_text.ml" in
    let text n = (List.find (fun (e : Nl.Rt_inline.entry) -> e.sym = "Nl_rt.Sql." ^ n) Nl.Rt_inline.table).text in
    (* the body after the header comment is exactly the entries' texts, so an added definition
       at any indentation fails *)
    let body =
      match index_from copy 0 "*)\n\n" with
      | Some i when String.starts_with ~prefix:"(*" copy -> String.sub copy (i + 4) (String.length copy - i - 4)
      | _ -> failwith "sql_text.ml does not start with a header comment"
    in
    let body = if String.ends_with ~suffix:"\n" body then String.sub body 0 (String.length body - 1) else body in
    Run.eq ~show:Fun.id body (String.concat "\n\n" (List.map text lexer));
    (* the lexer entries are the first of Nl_rt.Sql, in this order *)
    let sql = List.filter_map (fun s -> if submodule s = Some "Sql" then Some (last_segment s) else None) (syms ()) in
    Run.eq ~show:show_list (List.filteri (fun i _ -> i < List.length lexer) sql) lexer);
  Run.register "rt_inline: no entry needs a non-Stdlib library or carries a comment" (fun () ->
    List.iter
      (fun (e : Nl.Rt_inline.entry) ->
        List.iter
          (fun bad ->
            if count_occurrences e.text bad > 0 && not (bad = "Domain" && Nl.Rt_inline.ocaml_only e.sym) then
              failwith (e.sym ^ " mentions " ^ bad))
          [ "Unix"; "Eio"; "Domain"; "QCheck"; "Sexplib0"; "Yojson"; "(*" ])
      Nl.Rt_inline.table);
  Run.register "rt_inline: deps are table symbols" (fun () ->
    (* [all] is [tbl]'s symbols after [offset] others *)
    let check offset all tbl =
      List.iteri
        (fun i (e : Nl.Rt_inline.entry) ->
          List.iter
            (fun d ->
              if not (List.mem d all) then failwith (e.sym ^ ": dep " ^ d ^ " is not a table symbol");
              (* defined earlier, so the inlined module compiles in table order; the entry's own position,
                 as a symbol may name a type and, later, a value (Nl_rt.Ui.fetch) *)
              if not (List.mem d (List.filteri (fun j _ -> j < offset + i) all)) then failwith (e.sym ^ ": dep " ^ d ^ " does not precede it"))
            e.deps)
        tbl
    in
    check 0 (syms ()) Nl.Rt_inline.table;
    check (List.length (syms ())) (syms () @ eio_syms ()) Nl.Rt_inline_eio.table;
    (* the check has teeth: a dep on a later entry is caught *)
    Run.fails (fun () -> check 0 [ "a"; "b" ] [ Nl.Rt_inline.e "a" [ "b" ] "let a = b"; Nl.Rt_inline.e "b" [] "let b = 1" ]));
  (* every Nl_rt.Time value has an entry, except the library-only hooks (yojson,
     sexp, req-json, gen and their message constants), exactly as Decimal's *)
  Run.register "rt_inline: every Nl_rt.Time value has an entry, bar the library hooks" (fun () ->
    let names kw = List.filter_map (fun l -> if String.starts_with ~prefix:("  " ^ kw ^ " ") l then Some (defined_name l) else None) (String.split_on_char '\n' (region "Nl_rt.Time.fdiv")) in
    let lib n = List.exists (fun s -> String.ends_with ~suffix:s n) [ "_to_yojson"; "_of_yojson_row"; "_of_req_json"; "_to_sexp"; "_of_sexp_row"; "_gen_t"; "_gen_weekday"; "_err" ] in
    let time = List.filter_map (fun s -> if submodule s = Some "Time" then Some (last_segment s) else None) (syms ()) in
    let want = List.filter (fun n -> not (lib n)) (names "type" @ names "let") in
    Run.eq ~show:show_list (List.sort compare time) (List.sort compare want);
    (* 21 + the weekday's five codecs, its gen and its message *)
    Run.eq (List.length (List.filter lib (names "let"))) 28;
    Run.eq (List.mem "instant_t_of_yojson_row" time) false;
    let wd = List.find (fun (e : Nl.Rt_inline.entry) -> e.sym = "Nl_rt.Time.weekday") Nl.Rt_inline.table in
    Run.eq (wd.kind = `Definition) true;
    Run.eq ~show:show_list (Nl.Rt_inline.ctors_of wd) [ "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat"; "Sun" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure [ "Nl_rt.Time.Sun" ]) [ "Nl_rt.Time.weekday" ];
    (* the microsecond split is Wide's; the day count's civil conversion keeps Time's int fdiv *)
    Run.eq ~show:show_list (Nl.Rt_inline.closure [ "Nl_rt.Time.instant_to_string" ])
      [ "Nl_rt.Wide.t"; "Nl_rt.Wide.of_int"; "Nl_rt.Wide.to_int"; "Nl_rt.Wide.fdiv"; "Nl_rt.Wide.fmod"; "Nl_rt.Wide.us_per_second";
        "Nl_rt.Time.fdiv"; "Nl_rt.Time.civil_from_days"; "Nl_rt.Time.fraction_digits"; "Nl_rt.Time.year_string";
        "Nl_rt.Time.instant_to_string" ];
    (* the zone records are type entries, the two variants definitions *)
    let kind s = (List.find (fun (e : Nl.Rt_inline.entry) -> e.sym = "Nl_rt.Time." ^ s) Nl.Rt_inline.table).kind in
    List.iter (fun s -> Run.eq (kind s = `Type) true) [ "posix_dst"; "posix"; "tz"; "datetime" ];
    List.iter (fun s -> Run.eq (kind s = `Definition) true) [ "posix_day"; "resolved" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure [ "Nl_rt.Time.Fold" ]) [ "Nl_rt.Wide.t"; "Nl_rt.Time.resolved" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure [ "Nl_rt.Time.tz_utc_zone" ])
      [ "Nl_rt.Wide.t"; "Nl_rt.Time.posix_day"; "Nl_rt.Time.posix_dst"; "Nl_rt.Time.posix"; "Nl_rt.Time.tz"; "Nl_rt.Time.tz_utc_zone" ];
    Run.eq (List.mem "Nl_rt.Time.posix_offset_at" (Nl.Rt_inline.closure [ "Nl_rt.Time.datetime_start_of_day" ])) true);
  (* the inlined [module Nl_rt] defines List, String, Option, ... of its own, so a text that
     names a Stdlib module must say [Stdlib.M] *)
  Run.register "rt_inline: ui texts qualify Stdlib" (fun () ->
    let shadowed =
      List.filter_map
        (fun l ->
          let head = "module " in
          if String.starts_with ~prefix:head l && String.ends_with ~suffix:" = struct" l then
            Some (String.sub l (String.length head) (String.length l - String.length head - String.length " = struct"))
          else None)
        (String.split_on_char '\n' (Run.read "nl/rt/nl_rt.ml"))
    in
    List.iter (fun m -> if not (List.mem m shadowed) then failwith (m ^ " not found")) [ "List"; "String"; "Option"; "Result"; "Hashtbl"; "Int"; "Char"; "Float"; "Seq"; "Sha256" ];
    let unqualified text =
      List.filter
        (fun m ->
          let needle = m ^ "." in
          let n = String.length needle in
          let rec go i =
            match index_from text i needle with
            | None -> false
            | Some j ->
                let std = j >= 7 && String.sub text (j - 7) 7 = "Stdlib." in
                (not std && (j = 0 || not (Nl.Rt_inline.is_ident_char text.[j - 1]))) || go (j + n)
          in
          go 0)
        shadowed
    in
    let checked = List.filter (fun (e : Nl.Rt_inline.entry) -> List.mem (submodule e.sym) [ Some "Wide"; Some "Hash"; Some "Ui"; Some "Outcome"; Some "Bounded"; Some "Quota"; Some "Ui_render"; Some "Ui_fake_dom"; Some "Ui_runtime"; Some "Ui_test_env"; Some "Ui_test" ]) Nl.Rt_inline.table in
    if List.length checked < 80 then failwith "too few ui entries";
    List.iter
      (fun (e : Nl.Rt_inline.entry) ->
        List.iter (fun text -> match unqualified text with [] -> () | m :: _ -> failwith (e.sym ^ " names " ^ m ^ " without Stdlib."))
          (e.text :: Option.to_list e.mel))
      checked;
    (* negative controls *)
    Run.eq ~show:show_list (unqualified "let f l = List.map g l") [ "List" ];
    Run.eq ~show:show_list (unqualified "let f s = Foo.String.length s") [ "String" ];
    Run.eq ~show:show_list (unqualified "let f s = Stdlib.String.length s + Stdlib.List.length []") []);
  (* every definition of ui_render.ml and ui_fake_dom.ml has an entry, and the
     inlined functor applied to the inlined fake DOM compiles under module mode's strict warnings *)
  Run.register "rt_inline: ui_render and ui_fake_dom" (fun () ->
    let names file kws =
      List.filter_map
        (fun l -> if List.exists (fun k -> String.starts_with ~prefix:(k ^ " ") l) kws then Some (defined_name l) else None)
        (String.split_on_char '\n' (Run.read file))
    in
    let of_ m = List.filter_map (fun s -> if submodule s = Some m then Some (last_segment s) else None) (syms ()) in
    Run.eq ~show:show_list (of_ "Ui_render") (names "nl/rt/ui_render.ml" [ "module" ]);
    Run.eq ~show:show_list (of_ "Ui_fake_dom") (names "nl/rt/ui_fake_dom.ml" [ "let"; "type" ]);
    let kind s = (List.find (fun (e : Nl.Rt_inline.entry) -> e.sym = s) Nl.Rt_inline.table).kind in
    Run.eq (kind "Nl_rt.Ui_render.DOM" = `Type, kind "Nl_rt.Ui_render.Make" = `Value) (true, true);
    let ops =
      [ "create_element"; "create_text"; "set_text"; "set_attribute"; "remove_attribute"; "set_property"; "remove_property"; "set_inner_html"; "append";
        "replace"; "remove"; "add_listener"; "add_prevent_default"; "remove_listener"; "child_count"; "nth_child"; "event_value"; "event_fields"; "prevent_default" ]
    in
    let set = Nl.Rt_inline.closure ("Nl_rt.Ui_render.Make" :: List.map (fun o -> "Nl_rt.Ui_fake_dom." ^ o) ops) in
    if List.mem "Nl_rt.Ui_fake_dom.to_html" set then failwith "the DOM operations need no to_html";
    let text =
      Nl.Rt_inline.module_text set
      ^ "\n\nmodule R = Nl_rt.Ui_render.Make (Nl_rt.Ui_fake_dom)\n\n"
      ^ "let () =\n  let root = Nl_rt.Ui_fake_dom.create_element \"div\" in\n  let r = R.mount root ignore in\n"
      ^ "  R.render r (Nl_rt.Ui.N_el (\"p\", [ Nl_rt.Ui.A_on (Nl_rt.Ui.H_click ()) ], [ Nl_rt.Ui.N_keyed (\"k\", Nl_rt.Ui.N_text \"x\") ]));\n"
      ^ "  if Nl_rt.Ui_fake_dom.child_count root <> 1 then exit 1\n"
    in
    let dir = Testlib.temp_dir "nl-rt-inline-ui" "" in
    let strict = [ "-w"; "+a-4-9-40-41-42-44-45-70"; "-warn-error"; "+a" ] in
    if not (compile_ok ~flags:strict ~mli:"" dir "render" text) then
      failwith ("the inlined renderer has a warning or does not compile (see " ^ Filename.concat dir "render.log" ^ ")");
    ignore (Sys.command (Filename.quote_command "rm" [ "-rf"; dir ])));
  (* every definition of ui_runtime.ml, ui_test_env.ml and ui_test.ml has an
     entry, and [Make (Ui_test_env)], inlined, compiles under module mode's strict warnings *)
  Run.register "rt_inline: ui_runtime, ui_test_env and ui_test" (fun () ->
    let names file =
      List.filter_map
        (fun l -> if List.exists (fun k -> String.starts_with ~prefix:(k ^ " ") l) [ "let"; "type"; "module" ] then Some (defined_name l) else None)
        (String.split_on_char '\n' (Run.read file))
    in
    let of_ m = List.filter_map (fun s -> if submodule s = Some m then Some (last_segment s) else None) (syms ()) in
    Run.eq ~show:show_list (of_ "Ui_runtime") (names "nl/rt/ui_runtime.ml");
    Run.eq ~show:show_list (of_ "Ui_test_env") (names "nl/rt/ui_test_env.ml");
    Run.eq ~show:show_list (of_ "Ui_test") (names "nl/rt/ui_test.ml");
    let kind s = (List.find (fun (e : Nl.Rt_inline.entry) -> e.sym = s) Nl.Rt_inline.table).kind in
    Run.eq (kind "Nl_rt.Ui_runtime.ENV" = `Type, kind "Nl_rt.Ui_runtime.Make" = `Value, kind "Nl_rt.Ui_test.R" = `Value) (true, true, true);
    List.iter
      (fun (e : Nl.Rt_inline.entry) -> if e.kind = `Definition then failwith (e.sym ^ " is a definition"))
      (List.filter (fun (e : Nl.Rt_inline.entry) -> List.mem (submodule e.sym) [ Some "Ui_runtime"; Some "Ui_test_env"; Some "Ui_test" ]) Nl.Rt_inline.table);
    (* the only Obj use is the supersede compare, confined to Ui_runtime.Make *)
    List.iter
      (fun (e : Nl.Rt_inline.entry) -> if count_occurrences e.text "Obj." > 0 && e.sym <> "Nl_rt.Ui_runtime.Make" then failwith (e.sym ^ " uses Obj"))
      Nl.Rt_inline.table;
    let dir = Testlib.temp_dir "nl-rt-inline-ui-rt" "" in
    let strict = [ "-w"; "+a-4-9-40-41-42-44-45-70"; "-warn-error"; "+a" ] in
    let set = Nl.Rt_inline.closure [ "Nl_rt.Ui_runtime.Make"; "Nl_rt.Ui_test_env.Dom"; "Nl_rt.Ui_test_env.root"; "Nl_rt.Ui_test_env.now"; "Nl_rt.Ui_test_env.online"; "Nl_rt.Ui_test_env.issue"; "Nl_rt.Ui_test_env.abort"; "Nl_rt.Ui_test_env.set_timer"; "Nl_rt.Ui_test_env.set_interval"; "Nl_rt.Ui_test_env.clear"; "Nl_rt.Ui_test_env.listen"; "Nl_rt.Ui_test_env.unlisten"; "Nl_rt.Ui_test_env.storage_set"; "Nl_rt.Ui_test_env.storage_remove"; "Nl_rt.Ui_test_env.replace_url"; "Nl_rt.Ui_test_env.navigate"; "Nl_rt.Ui_test_env.focus"; "Nl_rt.Ui_test_env.console"; "Nl_rt.Ui_test_env.trace"; "Nl_rt.Ui_test_env.create" ] in
    if List.mem "Nl_rt.Ui_test.R" set || List.mem "Nl_rt.Ui_test_env.complete" set then failwith "the functor application needs no Ui_test";
    let text =
      Nl.Rt_inline.module_text set
      ^ "\n\nmodule M = Nl_rt.Ui_runtime.Make (Nl_rt.Ui_test_env)\n\n"
      ^ "let () =\n  let t = M.start (Nl_rt.Ui_test_env.create ()) { Nl_rt.Ui.init = (fun () -> (0, [])); update = (fun w a -> (w + a, [])); view = (fun _ -> Nl_rt.Ui.N_text \"x\"); subs = (fun _ -> []) } in\n"
      ^ "  M.dispatch t 1;\n  if M.world t <> 1 || Nl_rt.Ui_test_env.now (M.env t) < 0. then exit 1\n"
    in
    if not (compile_ok ~flags:strict ~mli:"" dir "runtime" text) then
      failwith ("the inlined Make (Ui_test_env) has a warning or does not compile (see " ^ Filename.concat dir "runtime.log" ^ ")");
    ignore (Sys.command (Filename.quote_command "rm" [ "-rf"; dir ])));
  (* the melange generator's precondition, the whole table as one Nl_rt *)
  Run.register "rt_inline: the whole table compiles as one Nl_rt" (fun () ->
    let dir = Testlib.temp_dir "nl-rt-inline-whole" "" in
    let text = Nl.Rt_inline.module_text (List.map (fun (e : Nl.Rt_inline.entry) -> e.sym) Nl.Rt_inline.table) ^ "\n" in
    if not (compile_ok dir "whole" text) then failwith ("the whole table does not compile (see " ^ Filename.concat dir "whole.log" ^ ")");
    ignore (Sys.command (Filename.quote_command "rm" [ "-rf"; dir ])));
  (* every Stdlib-only module of nl_rt.ml (and the aliased Ui family) has an entry per definition *)
  Run.register "rt_inline: every Stdlib-only module is fully tabled" (fun () ->
    let kws = [ "let"; "type"; "exception"; "module" ] in
    (* the definitions at [indent]; a plain [module X = struct] there (Bounded.Cache) stands for
       its own definitions, one level in, as X.name *)
    let names indent src =
      let def p l = if List.exists (fun k -> String.starts_with ~prefix:(p ^ k ^ " ") l) kws then Some (defined_name l) else None in
      let plain_module l =
        let t = String.trim l in
        String.starts_with ~prefix:(indent ^ "module ") l && String.ends_with ~suffix:" = struct" t && not (String.contains t '(')
      in
      let rec go inside acc = function
        | [] -> List.rev acc
        | l :: rest -> (
            match inside with
            | Some _ when l = indent ^ "end" -> go None acc rest
            | Some x -> go inside (match def (indent ^ "  ") l with Some n -> (x ^ "." ^ n) :: acc | None -> acc) rest
            | None when plain_module l -> go (Some (defined_name l)) acc rest
            | None -> go None (match def indent l with Some n -> n :: acc | None -> acc) rest)
      in
      go None [] (String.split_on_char '\n' src)
    in
    (* a symbol's name inside its submodule: Nl_rt.String.x -> x; Nl_rt.Bounded.Cache.x -> Cache.x *)
    let rel s = match String.split_on_char '.' s with _ :: _ :: rest -> String.concat "." rest | _ -> s in
    let table_of m =
      List.filter_map
        (fun s -> if submodule s = m then Some (if m = None then last_segment s else rel s) else None)
        (syms ())
      |> List.filter (fun n -> not (m = Some "Pp" && n = "of_sexp"))
    in
    List.iter
      (fun m ->
        let sym = "Nl_rt." ^ m ^ ".x" in
        let src = region sym in
        (* outcome.ml indents its items by two spaces, like the submodules of nl_rt.ml *)
        let indent = if aliased sym && m <> "Outcome" then "" else "  " in
        Run.eq ~show:show_list (List.sort compare (table_of (Some m))) (List.sort compare (List.filter (fun n -> not (m = "Pp" && n = "of_sexp")) (names indent src))))
      [ "Arr"; "Iarray"; "List"; "String"; "Int"; "Char"; "Option"; "Result"; "Hashtbl"; "Seq"; "Float"; "Pp"; "Req"; "Html"; "Url"; "Secret";
        "Wide"; "Hash"; "Outcome"; "Bounded"; "Quota"; "Ui"; "Ui_render"; "Ui_runtime"; "Deploy"; "Json_write"; "Route_core";
        (* Digest and Base64 *)
        "Sha256"; "Sha512"; "Digest"; "Base64" ];
    (* the top level: nl_rt.ml's own column-0 let/type/exception names *)
    let top_src =
      List.filter
        (fun l -> List.exists (fun k -> String.starts_with ~prefix:(k ^ " ") l) [ "let"; "type"; "exception" ])
        (String.split_on_char '\n' (Run.read "nl/rt/nl_rt.ml"))
    in
    Run.eq ~show:show_list (List.sort compare (table_of None)) (List.sort compare (List.map defined_name top_src));
    (* the check has teeth: an extra source definition is caught *)
    Run.fails (fun () ->
      Run.eq ~show:show_list (List.sort compare (table_of (Some "Seq"))) (List.sort compare (names "  " "module Seq = struct\n  let take n s = s\n  let drop n s = s\nend")));
    (* ... and one inside a nested module, which is named by its path *)
    Run.eq ~show:show_list (names "" "type a = int\nmodule Q = struct\n  type 'a t = int\n  let f x = x\nend\nlet g = 1") [ "a"; "Q.t"; "Q.f"; "g" ]);
  (* the nl_rt.ml modules with no entry at all are absent from nl_rt.mel; each is unreachable
     under melange (refused, dropped, or Req_json's mel twin), so a new one must be decided here *)
  Run.register "rt_inline: the modules untabled for melange are pinned" (fun () ->
    let modules =
      List.filter_map
        (fun l ->
          if String.starts_with ~prefix:"module " l then
            match String.split_on_char ' ' l with _ :: m :: _ -> Some m | _ -> None
          else None)
        (String.split_on_char '\n' (Run.read "nl/rt/nl_rt.ml"))
    in
    let tabled = List.filter_map submodule (syms ()) in
    Run.eq ~show:show_list
      (List.filter (fun m -> not (List.mem m tabled)) modules)
      (* Route fixes Route_ui over this target's Req_json (the melange twin is in rt/mel/nl_rt.ml) *)
      (* Json_basic is Json's Yojson.Basic twin, native only as Json is *)
      [ "Json"; "Json_basic"; "Sexp_dec"; "Sexp_of"; "Gen"; "Test"; "Req_json"; "Route"; "Par" ]);
  (* the melange subset is what a melange program can reach: everything but the native-only modules *)
  Run.register "rt_inline: the melange set is closed" (fun () ->
    let ms = Nl.Rt_inline.melange_syms in
    Run.eq ~show:show_list (Nl.Rt_inline.closure ms) ms;
    List.iter (fun s -> if Nl.Rt_inline.ocaml_only s then failwith (s ^ " is ocaml_only")) ms;
    Run.eq (List.length (List.sort_uniq compare ms)) (List.length ms);
    List.iter (fun s -> Run.eq (List.mem s ms) true) [ "Nl_rt.Bounded.Cache.make"; "Nl_rt.Bounded.Queue.push"; "Nl_rt.Ui.to_stamp"; "Nl_rt.Ui_runtime.Make"; "Nl_rt.Req.of_string"; "Nl_rt.Ui_render.Make"; "Nl_rt.Outcome.map"; "Nl_rt.Ui.step"; "Nl_rt.Pp.to_string"; "Nl_rt.Float.round"; "Nl_rt.Wide.fdiv"; "Nl_rt.Hash.fold_int"; "Nl_rt.Sha256.hex"; "Nl_rt.Sha256.raw"; "Nl_rt.Digest.md5"; "Nl_rt.Sha512.raw"; "Nl_rt.Digest.sha512"; "Nl_rt.Digest.to_hex"; "Nl_rt.Base64.encode"; "Nl_rt.Base64.decode_opt"; "Nl_rt.Idem.escape"; "Nl_rt.Time.date_year"; "Nl_rt.Time.instant_add"; "Nl_rt.Time.tz_of_tzif"; "Nl_rt.Time.instant"; "Nl_rt.Time.datetime_hash_fold_t" ];
    (* Deploy is Stdlib-only and enters the melange core whole *)
    List.iter (fun s -> Run.eq (List.mem s ms) true)
      [ "Nl_rt.under_test"; "Nl_rt.Deploy.settings"; "Nl_rt.Deploy.table"; "Nl_rt.Deploy.selected"; "Nl_rt.Deploy.error"; "Nl_rt.Deploy.select_with"; "Nl_rt.Deploy.marked"; "Nl_rt.Deploy.check"; "Nl_rt.Deploy.name_of"; "Nl_rt.Deploy.pp_error" ];
    List.iter (fun s -> Run.eq (List.mem s ms) false) [ "Nl_rt.Decimal.of_sql"; "Nl_rt.Decimal.cents_to_sql"; "Nl_rt.Decimal.cents_of_sql"; "Nl_rt.Decimal.bp_of_sql"; "Nl_rt.Time.instant_to_sql"; "Nl_rt.Time.instant_of_sql"; "Nl_rt.Time.date_to_sql"; "Nl_rt.Time.date_of_sql"; "Nl_rt.Time.weekday_to_sql"; "Nl_rt.Time.weekday_of_sql"; "Nl_rt.Sql.rewrite"; "Nl_rt.Guard.create"; "Nl_rt.Lazy_cell.cell"; "Nl_rt.Lazy_cell.force"; "Nl_rt.Ui_fake_dom.fresh"; "Nl_rt.Ui_test_env.create"; "Nl_rt.Ui_test.start"; "Nl_rt.Req.text_to_sql" ];
    Run.eq (Nl.Rt_inline.ocaml_only "Nl_rt.Req.text_to_sql", Nl.Rt_inline.ocaml_only "Nl_rt.Req.of_string", Nl.Rt_inline.ocaml_only "Nl_rt.div") (true, false, false);
    (* Time's SQL hooks are ocaml_only per symbol, the rest of Time is not *)
    Run.eq (Nl.Rt_inline.ocaml_only "Nl_rt.Time.instant_of_sql", Nl.Rt_inline.ocaml_only "Nl_rt.Time.weekday_to_sql", Nl.Rt_inline.ocaml_only "Nl_rt.Time.instant_parse") (true, true, false);
    (* Decimal is in the set bar its SQL hooks *)
    List.iter (fun s -> Run.eq (List.mem s ms) true) [ "Nl_rt.Decimal.parse"; "Nl_rt.Decimal.format"; "Nl_rt.Decimal.mul_div_floor"; "Nl_rt.Decimal.parse_pnl"; "Nl_rt.Decimal.notional"; "Nl_rt.Decimal.pp_bp"; "Nl_rt.Decimal.cents_of_pnl_opt" ];
    Run.eq (Nl.Rt_inline.ocaml_only "Nl_rt.Decimal.of_sql", Nl.Rt_inline.ocaml_only "Nl_rt.Decimal.micros_to_sql", Nl.Rt_inline.ocaml_only "Nl_rt.Decimal.parse_micros") (true, true, false);
    List.iter
      (fun s ->
        if List.mem (submodule s) [ Some "Time"; Some "Decimal" ]
           && (String.ends_with ~suffix:"_to_sql" s || String.ends_with ~suffix:"_of_sql" s)
           && not (Nl.Rt_inline.ocaml_only s)
        then failwith (s ^ " is a SQL hook outside ocaml_only"))
      (syms ());
    (* the table is the melange set plus the ocaml-only symbols *)
    let rest = List.filter (fun s -> not (List.mem s ms)) (List.sort_uniq compare (syms ())) in
    List.iter (fun s -> if not (Nl.Rt_inline.ocaml_only s) then failwith (s ^ " is neither melange nor ocaml_only")) rest;
    let text = Nl.Rt_inline.melange_text () in
    if not (String.ends_with ~suffix:"\n" text) || String.starts_with ~prefix:"module Nl_rt" text then failwith "melange_text is the bare body";
    (* each entry's [mel] variant in place of its text *)
    let mel_table = List.map (fun (e : Nl.Rt_inline.entry) -> { e with text = Nl.Rt_inline.mel_text_of e }) Nl.Rt_inline.table in
    Run.eq ~show:Fun.id ("module Nl_rt = struct\n" ^ text ^ "end") (Nl.Rt_inline.module_text_in ~name:"Nl_rt" mel_table ms);
    let dir = Testlib.temp_dir "nl-rt-inline-melange" "" in
    if not (compile_ok dir "melange" ("module Nl_rt = struct\n" ^ text ^ "end\n")) then
      failwith ("the melange text does not compile (see " ^ Filename.concat dir "melange.log" ^ ")");
    ignore (Sys.command (Filename.quote_command "rm" [ "-rf"; dir ])));
  (* Melange 5.1 leaves these stdlib externals on caml_external_polyfill, which throws when called *)
  Run.register "rt_inline: melange text avoids unpolyfilled primitives" (fun () ->
    let text = Nl.Rt_inline.melange_text () in
    List.iter
      (fun bad -> if count_occurrences text bad > 0 then failwith ("the melange text uses " ^ bad))
      [ "Stdlib.Float.floor"; "Stdlib.Float.round"; "Stdlib.Float.ceil"; "Stdlib.Float.trunc"; "Float.is_integer"; "Float.succ"; "Float.pred"; "String.hash" ];
    (* the check has teeth *)
    Run.eq (count_occurrences "let f = Stdlib.Float.floor" "Stdlib.Float.floor") 1);
  Run.register "rt_inline: symbols_of_text" (fun () ->
    Run.eq ~show:show_list
      (Nl.Rt_inline.symbols_of_text
         "Nl_rt.String.sub_opt s 0 1 + Nl_rt.div a b; Nl_rt_eio.Net.x; Nl_rt.div; MyNl_rt.y")
      [ "Nl_rt.String.sub_opt"; "Nl_rt.div"; "Nl_rt_eio.Net.x" ];
    Run.eq ~show:show_list (Nl.Rt_inline.symbols_of_text "Nl_rt.x' (Nl_rt.Arr.get_opt.") [ "Nl_rt.x'"; "Nl_rt.Arr.get_opt" ];
    Run.eq ~show:show_list (Nl.Rt_inline.symbols_of_text "Nl_rt Nl_rtx.y _Nl_rt.z") []);
  Run.register "rt_inline: closure" (fun () ->
    Run.eq ~show:show_list
      (Nl.Rt_inline.closure [ "Nl_rt.div" ])
      [ "Nl_rt.Aborted"; "Nl_rt.in_test_child"; "Nl_rt.last_abort"; "Nl_rt.serving"; "Nl_rt.abort"; "Nl_rt.div" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure [ "Nl_rt.Pp.int" ]) [ "Nl_rt.Pp.int" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure [ "Nl_rt.Guard.with_lock" ]) [ "Nl_rt.Guard.t"; "Nl_rt.Guard.Lock_order"; "Nl_rt.Guard.held"; "Nl_rt.Guard.poisons"; "Nl_rt.Guard.on_poisoned"; "Nl_rt.Guard.enter"; "Nl_rt.Guard.leave"; "Nl_rt.Guard.with_level"; "Nl_rt.Guard.poisoned_message"; "Nl_rt.Guard.locked"; "Nl_rt.Guard.with_lock" ];
    Run.eq ~show:show_list
      (Nl.Rt_inline.closure [ "Nl_rt.String.sub_opt"; "Nl_rt.List.init"; "Nl_rt.Pp.int" ])
      [ "Nl_rt.Aborted"; "Nl_rt.in_test_child"; "Nl_rt.last_abort"; "Nl_rt.serving"; "Nl_rt.abort"; "Nl_rt.check"; "Nl_rt.List.init";
        "Nl_rt.String.sub_opt"; "Nl_rt.Pp.int" ];
    (* a symbol naming a type and a value (Nl_rt.Ui.request) occurs once in a closure *)
    let uniq = List.fold_left (fun acc s -> if List.mem s acc then acc else acc @ [ s ]) [] (syms ()) in
    Run.eq ~show:show_list (Nl.Rt_inline.closure (syms ())) uniq;
    (* such a symbol stands for both its entries in Nl_rt, for its value alone in Nl_rt_eio *)
    let kinds sym = List.map (fun (e : Nl.Rt_inline.entry) -> e.kind) (Nl.Rt_inline.entries_of Nl.Rt_inline_eio.all sym) in
    Run.eq (kinds "Nl_rt.Ui.request") [ `Type; `Value ];
    Run.eq (kinds "Nl_rt.Ui.attr") [ `Type; `Value ];
    Run.eq (kinds "Nl_rt_eio.buf_read") [ `Value ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure [ "Nl_rt.Ui.with_body" ]) [ "Nl_rt.Ui.meth"; "Nl_rt.Ui.request"; "Nl_rt.Ui.with_body" ];
    let t = Nl.Rt_inline.module_text (Nl.Rt_inline.closure [ "Nl_rt.Ui.request" ]) in
    Run.contains t "type request = {";
    Run.contains t "let request (url : string)");
  Run.register "rt_inline: module_text" (fun () ->
    let t = Nl.Rt_inline.module_text (Nl.Rt_inline.closure [ "Nl_rt.String.sub_opt"; "Nl_rt.List.init" ]) in
    if not (String.starts_with ~prefix:"module Nl_rt = struct" t) then failwith ("bad start:\n" ^ t);
    if not (String.ends_with ~suffix:"end" t) then failwith ("bad end:\n" ^ t);
    let l = Option.get (index_from t 0 "module List = struct") in
    let s = Option.get (index_from t 0 "module String = struct") in
    if not (l < s) then failwith "List after String";
    Run.contains t "let check label ok";
    (* one wrapper per maximal run: the String entries share one *)
    let all = Nl.Rt_inline.module_text (Nl.Rt_inline.closure (syms ())) in
    Run.eq (count_occurrences all "module String = struct") 1;
    Run.eq (count_occurrences all "module Guard = struct") 1;
    Run.eq (Nl.Rt_inline.module_text []) "";
    match Nl.Emit_file.format ~intf:false all with Ok _ -> () | Error e -> failwith ("ocamlformat: " ^ e));
  (* a type entry precedes every value entry of its module, whatever the table order *)
  Run.register "rt_inline: type entries first in their module" (fun () ->
    let t = Nl.Rt_inline_eio.module_text (Nl.Rt_inline.closure_in Nl.Rt_inline_eio.all [ "Nl_rt_eio.load_opt" ]) in
    Run.eq ~show:Fun.id t "module Nl_rt_eio = struct\ntype path = Eio.Fs.dir_ty Eio.Path.t\n\nlet load_opt (p : path) = try Some (Eio.Path.load p) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> None\nend";
    let g = Nl.Rt_inline.module_text [ "Nl_rt.Guard.t"; "Nl_rt.Guard.create" ] in
    if Option.get (index_from g 0 "type 'a t") > Option.get (index_from g 0 "let create") then failwith g);
  (* every table symbol's closure compiles on its own, so an entry whose deps are incomplete fails here.
     Nl_rt.last_abort is exempt: alone it is a weak [ref None] (its type is fixed by abort's use), which
     OCaml rejects at the top of a unit without an interface; emitted code never names it. *)
  Run.register "rt_inline: each symbol's closure compiles" (fun () ->
    let dir = Testlib.temp_dir "nl-rt-inline" "" in
    List.iteri
      (fun i sym ->
        if sym <> "Nl_rt.last_abort" then
          let name = Printf.sprintf "m%d" i in
          if not (compile_ok dir name (Nl.Rt_inline.module_text (Nl.Rt_inline.closure [ sym ]) ^ "\n")) then
            failwith (Printf.sprintf "%s: closure does not compile (see %s)" sym (Filename.concat dir (name ^ ".log"))))
      (syms ());
    (* the check has teeth: the text of div without its deps does not compile *)
    if compile_ok dir "broken" (Nl.Rt_inline.module_text [ "Nl_rt.div" ] ^ "\n") then
      failwith "div without abort compiled";
    ignore (Sys.command (Filename.quote_command "rm" [ "-rf"; dir ])));
  (* Nl_rt_eio inlined *)
  Run.register "rt_inline_eio: every Nl_rt_eio value has an entry ≡ nl_rt_eio.ml" (fun () ->
    List.iter own_text Nl.Rt_inline_eio.table;
    let src = Run.read "nl/rt/eio/nl_rt_eio.ml" in
    let entries kind =
      List.filter_map (fun (e : Nl.Rt_inline.entry) -> if e.kind = kind then Some (last_segment e.sym) else None) Nl.Rt_inline_eio.table
    in
    let sorted l = List.sort compare l in
    Run.eq ~show:show_list (sorted (entries `Value)) (sorted (toplevel_names src "let"));
    Run.eq ~show:show_list (sorted (entries `Type @ entries `Definition)) (sorted (toplevel_names src "type"));
    (* the definitions, the failure variant among them *)
    Run.eq ~show:show_list (entries `Definition) [ "read_error"; "fs_error"; "kind"; "failure"; "stream"; "flight_state"; "flight"; "disk_entry"; "disk_state"; "disk" ];
    List.iter
      (fun v -> if not (List.mem v (entries `Value)) then failwith ("no entry for Nl_rt_eio." ^ v))
      [ "run"; "read"; "capture"; "with_acquire" ];
    List.iter (fun t -> if not (List.mem t (entries `Type)) then failwith ("no type entry for Nl_rt_eio." ^ t)) [ "process_mgr"; "semaphore" ];
    (* Deploy.select's shim, over the inlined Nl_rt.Deploy and the test mark *)
    Run.eq ~show:show_list (List.filter (fun s -> s = "Nl_rt_eio.deploy_select") (eio_syms ())) [ "Nl_rt_eio.deploy_select" ];
    Run.eq ~show:show_list (List.filter (fun s -> String.starts_with ~prefix:"Nl_rt." s) (Nl.Rt_inline.closure_in Nl.Rt_inline_eio.all [ "Nl_rt_eio.deploy_select" ]))
      [ "Nl_rt.in_test_child"; "Nl_rt.under_test"; "Nl_rt.Deploy.settings"; "Nl_rt.Deploy.table"; "Nl_rt.Deploy.selected"; "Nl_rt.Deploy.error"; "Nl_rt.Deploy.clip"; "Nl_rt.Deploy.select_with"; "Nl_rt.Deploy.marked" ];
    (* the interface's values are among them *)
    let vals =
      List.filter_map
        (fun l -> if String.starts_with ~prefix:"val " l then Some (List.hd (String.split_on_char ' ' (String.sub l 4 (String.length l - 4)))) else None)
        (String.split_on_char '\n' (Run.read "nl/rt/eio/nl_rt_eio.mli"))
    in
    if List.length vals < 25 then failwith "too few vals parsed";
    List.iter (fun v -> if not (List.mem v (entries `Value)) then failwith ("no entry for Nl_rt_eio." ^ v)) vals);
  (* an inlined entry carries no comment, so an emitted module carries none of the runtime's *)
  Run.register "rt_inline_eio: no entry carries a comment" (fun () ->
    List.iter (fun (e : Nl.Rt_inline.entry) -> if count_occurrences e.text "(*" > 0 then failwith (e.sym ^ " carries a comment")) Nl.Rt_inline_eio.table);
  Run.register "rt_inline_eio: types ≡ nl_rt_eio.mli equations" (fun () ->
    (* a [type] line of the .mli is a definition when it is a [`Definition] entry's text (each of which
       must be one), otherwise an equation *)
    let mli_lines = String.split_on_char '\n' (Run.read "nl/rt/eio/nl_rt_eio.mli") in
    let defs = List.filter_map (fun (e : Nl.Rt_inline.entry) -> if e.kind = `Definition then Some e.text else None) Nl.Rt_inline_eio.table in
    List.iter (fun d -> if not (List.mem d mli_lines) then failwith ("definition not in nl_rt_eio.mli: " ^ d)) defs;
    Run.eq true (List.mem "type failure = Missing of string | Failed of int * string * string | Signaled of int * string * string | Not_run of string [@@warning \"-37\"]" defs);
    let eqs =
      List.filter_map
        (fun l ->
          if String.starts_with ~prefix:"type " l && not (List.mem l defs) then
            match index_from l 0 " = " with
            | Some i -> Some ("Nl_rt_eio." ^ String.trim (String.sub l 5 (i - 5)), String.trim (String.sub l (i + 3) (String.length l - i - 3)))
            | None -> None
          else None)
        mli_lines
    in
    let show l = show_list (List.map (fun (a, b) -> a ^ " = " ^ b) l) in
    Run.eq ~show (List.sort compare Nl.Rt_inline_eio.types) (List.sort compare eqs);
    Run.eq ~show:Fun.id (List.assoc "Nl_rt_eio.path" Nl.Rt_inline_eio.types) "Eio.Fs.dir_ty Eio.Path.t";
    Run.eq ~show:Fun.id (List.assoc "Nl_rt_eio.clock" Nl.Rt_inline_eio.types) "float Eio.Time.clock_ty Eio.Resource.t";
    Run.eq ~show:Fun.id (List.assoc "Nl_rt_eio.process_mgr" Nl.Rt_inline_eio.types) "Eio_unix.Process.mgr_ty Eio.Resource.t";
    Run.eq ~show:Fun.id (List.assoc "Nl_rt_eio.semaphore" Nl.Rt_inline_eio.types) "Eio.Semaphore.t";
    if List.mem_assoc "Nl_rt_eio.failure" Nl.Rt_inline_eio.types then failwith "failure has an equation");
  (* a constructor of a definition stands for it *)
  Run.register "rt_inline_eio: a definition's constructors select it" (fun () ->
    let fl = List.find (fun (e : Nl.Rt_inline.entry) -> e.sym = "Nl_rt_eio.failure") Nl.Rt_inline_eio.table in
    Run.eq ~show:show_list (Nl.Rt_inline.ctors_of fl) [ "Missing"; "Failed"; "Signaled"; "Not_run" ];
    let all = Nl.Rt_inline_eio.all in
    Run.eq ~show:show_list (Nl.Rt_inline.closure_in all [ "Nl_rt_eio.Missing" ]) [ "Nl_rt_eio.failure" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure_in all [ "Nl_rt_eio.Failed"; "Nl_rt_eio.Missing" ]) [ "Nl_rt_eio.failure" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure_in all [ "Nl_rt_eio.Other" ]) [];
    Run.eq ~show:show_list (Nl.Rt_inline.closure_in all [ "Nl_rt_eio.capture" ]) [ "Nl_rt_eio.failure"; "Nl_rt_eio.signal_number"; "Nl_rt_eio.reap_period"; "Nl_rt_eio.reap_watch"; "Nl_rt_eio.capture" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure_in all [ "Nl_rt_eio.read" ]) [ "Nl_rt_eio.err"; "Nl_rt_eio.reap_period"; "Nl_rt_eio.reap_watch"; "Nl_rt_eio.read" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure_in all [ "Nl_rt_eio.with_acquire" ]) [ "Nl_rt_eio.with_acquire" ];
    if not (Nl.Emit_file.in_table "Nl_rt_eio.Missing" && Nl.Emit_file.in_table "Nl_rt_eio.Failed") then failwith "ctor not in table";
    if Nl.Emit_file.in_table "Nl_rt_eio.Other" then failwith "Nl_rt_eio.Other in table";
    (* the definition prints before the value that uses it *)
    let t = Nl.Rt_inline_eio.module_text (Nl.Rt_inline.closure_in all [ "Nl_rt_eio.capture" ]) in
    let i s = Option.get (index_from t 0 s) in
    if not (i "type failure" < i "let capture") then failwith t;
    if index_from t 0 "let err" <> None then failwith ("capture does not need err:\n" ^ t));
  (* a variant [`Type] entry's constructors select it; an alias, record or module type
     entry has none *)
  Run.register "rt_inline: a variant type's constructors select it" (fun () ->
    let entry s = List.find (fun (e : Nl.Rt_inline.entry) -> e.sym = s) Nl.Rt_inline.table in
    let ctors s = Nl.Rt_inline.ctors_of (entry s) in
    Run.eq ~show:show_list (ctors "Nl_rt.Ui.slot") [ "Idle"; "Loading"; "Ready"; "Failed" ];
    Run.eq ~show:show_list (ctors "Nl_rt.Ui.error") [ "Offline"; "Network"; "Lost"; "Timeout"; "Decode"; "In_doubt" ];
    Run.eq ~show:show_list (ctors "Nl_rt.Ui.meth") [ "Get"; "Head"; "Post"; "Put"; "Patch"; "Delete" ];
    List.iter (fun s -> Run.eq ~show:show_list (ctors s) [])
      [ "Nl_rt.Ui.now"; "Nl_rt.Ui.request"; "Nl_rt.Ui.form"; "Nl_rt.Ui_render.DOM"; "Nl_rt.Ui_runtime.ENV"; "Nl_rt.Ui_test.t"; "Nl_rt.Sql.write"; "Nl_rt.Time.tz" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure [ "Nl_rt.Ui.Idle" ]) [ "Nl_rt.Ui.error"; "Nl_rt.Ui.slot" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure [ "Nl_rt.Ui.Offline" ]) [ "Nl_rt.Ui.error" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure [ "Nl_rt.Ui.Nope" ]) []);
  Run.register "rt_inline_eio: the Nl_rt and Nl_rt_eio blocks compile" (fun () ->
    let dir = Testlib.temp_dir "nl-rt-inline-eio" "" in
    let all = Nl.Rt_inline.closure_in Nl.Rt_inline_eio.all (syms () @ eio_syms ()) in
    let text = Nl.Rt_inline.module_text all ^ "\n\n" ^ Nl.Rt_inline_eio.module_text all ^ "\n" in
    if not (compile_ok ~pkgs:"eio,eio.unix,eio_posix" dir "whole" text) then
      failwith ("the inlined runtime does not compile (see " ^ Filename.concat dir "whole.log" ^ ")");
    (* each Nl_rt_eio symbol's closure, Nl_rt deps included, compiles on its own *)
    List.iteri
      (fun i sym ->
        let set = Nl.Rt_inline.closure_in Nl.Rt_inline_eio.all [ sym ] in
        let name = Printf.sprintf "e%d" i in
        let rt = Nl.Rt_inline.module_text set in
        let text = (if rt = "" then "" else rt ^ "\n\n") ^ Nl.Rt_inline_eio.module_text set ^ "\n" in
        if not (compile_ok ~pkgs:"eio,eio.unix,eio_posix" dir name text) then
          failwith (Printf.sprintf "%s: closure does not compile (see %s)" sym (Filename.concat dir (name ^ ".log"))))
      (eio_syms ());
    (* behind an empty .mli, with module mode's strict warnings, each value's closure holds
       nothing unused (an unused type is warning 34, an unread field 69). Type entries are reached only
       through deps. *)
    let strict = [ "-w"; "+a-4-9-40-41-42-44-45-70"; "-warn-error"; "+a" ] in
    List.iteri
      (fun i (en : Nl.Rt_inline.entry) ->
        (* a module entry (a functor such as Ui_test.R, or Ui_test_env.Dom) is not an [ignore]-able value:
           its closure is compiled through the values that use it; likewise an exception (Guard.Lock_order) *)
        if en.kind = `Value && not (String.starts_with ~prefix:"module " en.text) && not (String.starts_with ~prefix:"exception " en.text) then
          let set = Nl.Rt_inline.closure_in Nl.Rt_inline_eio.all [ en.sym ] in
          let rt = Nl.Rt_inline.module_text set and eio = Nl.Rt_inline_eio.module_text set in
          let text = String.concat "\n\n" (List.filter (( <> ) "") [ rt; eio ]) ^ "\n\nlet () = ignore " ^ en.sym ^ "\n" in
          let name = Printf.sprintf "s%d" i in
          if not (compile_ok ~pkgs:"eio,eio.unix,eio_posix" ~flags:strict ~mli:"" dir name text) then
            failwith (Printf.sprintf "%s: closure has an unused item under strict warnings (see %s)" en.sym (Filename.concat dir (name ^ ".log"))))
      (List.filter (fun (en : Nl.Rt_inline.entry) -> List.mem (submodule en.sym) [ Some "Guard"; Some "Lazy_cell"; Some "Time"; Some "Sql"; Some "Bounded"; Some "Quota"; Some "Ui"; Some "Ui_fake_dom"; Some "Ui_test_env"; Some "Ui_test" ]) Nl.Rt_inline.table @ Nl.Rt_inline_eio.table);
    (* each definition's closure, reached without the values that build its
       constructors (an annotation or a match in the module), holds nothing unused either (warning 37) *)
    List.iteri
      (fun i (en : Nl.Rt_inline.entry) ->
        if en.kind = `Definition then
          let set = Nl.Rt_inline.closure_in Nl.Rt_inline_eio.all [ en.sym ] in
          let rt = Nl.Rt_inline.module_text set and eio = Nl.Rt_inline_eio.module_text set in
          (* a submodule's entry is indented (Nl_rt.Sql.write_error) *)
          let head = String.trim en.text in
          let text = String.concat "\n\n" (List.filter (( <> ) "") [ rt; eio ]) ^ "\n\nlet () = ignore (None : " ^ (if String.length head > 7 && String.sub head 0 6 = "type '" && head.[7] = ' ' then "int "
            else if String.starts_with ~prefix:"type (" head then
              "(" ^ String.concat ", " (List.map (fun _ -> "int") (String.split_on_char ',' (List.hd (String.split_on_char ')' head)))) ^ ") "
            else "") ^ en.sym ^ " option)\n" in
          let name = Printf.sprintf "d%d" i in
          if not (compile_ok ~pkgs:"eio,eio.unix,eio_posix" ~flags:strict ~mli:"" dir name text) then
            failwith (Printf.sprintf "%s: definition has an unused item under strict warnings (see %s)" en.sym (Filename.concat dir (name ^ ".log"))))
      (List.filter (fun (en : Nl.Rt_inline.entry) -> List.mem (submodule en.sym) [ Some "Time"; Some "Sql" ]) Nl.Rt_inline.table @ Nl.Rt_inline_eio.table);
    (* capture's and with_acquire's closures are among those compiled strictly *)
    List.iter
      (fun s -> if not (List.exists (fun (en : Nl.Rt_inline.entry) -> en.sym = s && en.kind = `Value) Nl.Rt_inline_eio.table) then failwith s)
      [ "Nl_rt_eio.capture"; "Nl_rt_eio.with_acquire"; "Nl_rt_eio.run"; "Nl_rt_eio.read" ];
    Run.eq ~show:show_list (Nl.Rt_inline.closure_in Nl.Rt_inline_eio.all [ "Nl_rt_eio.buf_read" ]) [ "Nl_rt_eio.flow"; "Nl_rt_eio.buf_read" ];
    Run.eq ~show:show_list
      (Nl.Rt_inline.closure_in Nl.Rt_inline_eio.all [ "Nl_rt_eio.listen" ])
      [ "Nl_rt.Aborted"; "Nl_rt.in_test_child"; "Nl_rt.last_abort"; "Nl_rt.serving"; "Nl_rt.abort"; "Nl_rt_eio.net"; "Nl_rt_eio.socket";
        "Nl_rt_eio.abort"; "Nl_rt_eio.stale"; "Nl_rt_eio.guard"; "Nl_rt_eio.addr"; "Nl_rt_eio.listen" ];
    ignore (Sys.command (Filename.quote_command "rm" [ "-rf"; dir ])))

(* a melange int is 32 bits, so the shared text (an entry with no [mel]
   variant, outside ocaml_only) may carry no int literal beyond -2^31..2^31-1; a wider constant is written
   [Wide.of_string "..."]. [oversized_literals text] is every int literal of [text] outside that range, in
   order: a maximal run of digits and underscores (or a 0x/0o/0b literal) not inside an identifier, a string
   (["..."], [{|...|}], [{id|...|id}]), a char literal or a comment; a literal with an l/L/n suffix (int32, int64,
   nativeint) or a float ([1.], [1e6]) is not an int literal; a [-] right before it is its sign *)
let oversized_literals text =
  let n = String.length text in
  let at i = if i < n then text.[i] else '\000' in
  let is_digit c = c >= '0' && c <= '9' in
  let is_hex c = is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F') || c = '_' in
  let rec skip_string i = if i >= n then n else match text.[i] with '\\' -> skip_string (i + 2) | '"' -> i + 1 | _ -> skip_string (i + 1) in
  let rec skip_comment depth i =
    if i >= n then n
    else if at i = '"' then skip_comment depth (skip_string (i + 1))
    else if at i = '(' && at (i + 1) = '*' then skip_comment (depth + 1) (i + 2)
    else if at i = '*' && at (i + 1) = ')' then (if depth = 1 then i + 2 else skip_comment (depth - 1) (i + 2))
    else skip_comment depth (i + 1)
  in
  (* [{id|]: the closing [|id}] *)
  let quoted i =
    let rec id j = if j < n && (at j = '_' || (at j >= 'a' && at j <= 'z')) then id (j + 1) else j in
    let j = id (i + 1) in
    if at j = '|' then
      let close = "|" ^ String.sub text (i + 1) (j - i - 1) ^ "}" in
      let rec find k = if k + String.length close > n then n else if String.sub text k (String.length close) = close then k + String.length close else find (k + 1) in
      Some (find (j + 1))
    else None
  in
  (* a char literal at [i] (['x'], ['\n'], ['\''], ['\x1f'], ['\000']): its end *)
  let char_lit i =
    if at (i + 1) = '\\' then
      let rec close j = if j < n && j <= i + 6 then if at j = '\'' then Some (j + 1) else close (j + 1) else None in
      close (i + 3)
    else if at (i + 2) = '\'' && at (i + 1) <> '\'' then Some (i + 3)
    else None
  in
  let rec go i acc =
    if i >= n then List.rev acc
    else
      match text.[i] with
      | '"' -> go (skip_string (i + 1)) acc
      | '(' when at (i + 1) = '*' -> go (skip_comment 1 (i + 2)) acc
      | '{' -> (match quoted i with Some j -> go j acc | None -> go (i + 1) acc)
      | '\'' when i = 0 || not (Nl.Rt_inline.is_ident_char text.[i - 1]) -> (
          match char_lit i with Some j -> go j acc | None -> go (i + 1) acc)
      | c when is_digit c && (i = 0 || not (Nl.Rt_inline.is_ident_char text.[i - 1])) ->
          let prefixed = c = '0' && List.mem (at (i + 1)) [ 'x'; 'X'; 'o'; 'O'; 'b'; 'B' ] in
          let rec run j = if j < n && (if prefixed then is_hex text.[j] else is_digit text.[j] || text.[j] = '_') then run (j + 1) else j in
          let j = run (if prefixed then i + 2 else i) in
          let lit = String.sub text i (j - i) in
          let suffix = at j in
          let float = (not prefixed) && (suffix = '.' || suffix = 'e' || suffix = 'E') in
          let typed = List.mem suffix [ 'l'; 'L'; 'n' ] in
          (* a [-] is the literal's sign only as a unary minus: not after an operand ([x-1], [f 1-2], [(a)-1], [a.(0)-1]) *)
          let negative =
            i > 0 && text.[i - 1] = '-'
            &&
            let rec prev k = if k >= 0 && (text.[k] = ' ' || text.[k] = '\n') then prev (k - 1) else k in
            let k = prev (i - 2) in
            k < 0 || not (Nl.Rt_inline.is_ident_char text.[k] || text.[k] = ')' || text.[k] = ']')
          in
          let out =
            match int_of_string_opt lit with
            | None -> true
            | Some v -> if negative then v > 2147483648 else v > 2147483647
          in
          let j = if float then (let rec f k = if k < n && (is_digit text.[k] || List.mem text.[k] [ '.'; 'e'; 'E'; '_'; '-'; '+' ]) then f (k + 1) else k in f j) else j in
          go j (if out && not float && not typed then ((if negative then "-" else "") ^ lit) :: acc else acc)
      | _ -> go (i + 1) acc
  in
  go 0 []

(* the shared entries of [tbl] (not ocaml_only, no mel variant) carrying a literal beyond 32 bits, with it *)
let shared_oversized tbl =
  List.concat_map
    (fun (e : Nl.Rt_inline.entry) ->
      if Nl.Rt_inline.ocaml_only e.sym || e.mel <> None then [] else List.map (fun l -> (e.sym, l)) (oversized_literals e.text))
    tbl

(* [tbl] as melange compiles it: each entry's [mel] variant in place of its text *)
let with_mel tbl = List.map (fun (e : Nl.Rt_inline.entry) -> { e with text = Nl.Rt_inline.mel_text_of e }) tbl

let init () =
  init ();
  Run.register "rt_inline: melange variants name their symbol" (fun () ->
    let variants = List.filter (fun (e : Nl.Rt_inline.entry) -> e.mel <> None) Nl.Rt_inline.table in
    if List.length variants < 20 then failwith "too few melange variants";
    List.iter
      (fun (e : Nl.Rt_inline.entry) ->
        let m = Option.get e.mel in
        if defined_name m <> last_segment e.sym then failwith (Printf.sprintf "%s: its melange variant defines %S" e.sym (defined_name m));
        (* a variant refers to no runtime symbol its native text does not, so [deps] serve both *)
        List.iter (fun s -> if not (List.mem s (Nl.Rt_inline.symbols_of_text e.text)) then failwith (e.sym ^ ": its melange variant names " ^ s))
          (Nl.Rt_inline.symbols_of_text m);
        List.iter (fun bad -> if count_occurrences m bad > 0 then failwith (e.sym ^ ": its melange variant mentions " ^ bad)) [ "Unix"; "Eio"; "Domain"; "(*" ];
        if Nl.Rt_inline.ocaml_only e.sym then failwith (e.sym ^ " has a melange variant but is ocaml_only"))
      variants;
    List.iter (fun s -> if not (List.exists (fun (e : Nl.Rt_inline.entry) -> e.sym = s && e.mel <> None) variants) then failwith (s ^ " has no melange variant"))
      [ "Nl_rt.Wide.t"; "Nl_rt.Wide.of_string"; "Nl_rt.Wide.fdiv"; "Nl_rt.Wide.to_int_opt"; "Nl_rt.Decimal.mul_div_floor"; "Nl_rt.Decimal.parse_cents"; "Nl_rt.Decimal.parse_pnl"; "Nl_rt.Decimal.parse_ticks"; "Nl_rt.Decimal.parse_micros" ];
    (* the check has teeth: a variant binding another name is caught *)
    Run.eq ~show:Fun.id (defined_name "let of_int = Stdlib.Int64.of_int") "of_int";
    if defined_name "let of_int = Stdlib.Int64.of_int" = last_segment "Nl_rt.Wide.to_int" then failwith "control not caught");
  Run.register "rt_inline: the melange set compiles natively with the melange Wide" (fun () ->
    let ms = Nl.Rt_inline.melange_syms in
    let text = Nl.Rt_inline.module_text_in ~name:"Nl_rt" (with_mel Nl.Rt_inline.table) ms in
    Run.eq ~show:Fun.id text ("module Nl_rt = struct\n" ^ Nl.Rt_inline.melange_text () ^ "end");
    (* [Wide.t] is [Int64.t] here, so the shared text cannot mix it with [int] *)
    let dir = Testlib.temp_dir "nl-rt-inline-melwide" "" in
    (* Time is in the set, and its instants are the melange Wide there *)
    List.iter (fun s -> if not (List.mem s ms) then failwith (s ^ " is not in the melange set")) [ "Nl_rt.Time.tz_offset_at"; "Nl_rt.Time.instant_parse"; "Nl_rt.Time.datetime_split_days"; "Nl_rt.Decimal.mul_div_floor"; "Nl_rt.Decimal.parse_pnl" ];
    let proof = "\nlet (_ : Stdlib.Int64.t) = Nl_rt.Wide.us_per_day\nlet (_ : Stdlib.Int64.t) = Nl_rt.Time.instant_epoch\n" in
    if not (compile_ok dir "melwide" (text ^ proof)) then
      failwith ("the melange set does not compile with the melange Wide (see " ^ Filename.concat dir "melwide.log" ^ ")");
    let negs = [ -500_000; -1; -86_400_000_001; -1_000_000_000_000_000; -62_135_596_800_000_000 ] in
    let main =
      "\nlet () =\n  let w = Nl_rt.Wide.of_int and s = Stdlib.Int64.to_string in\n"
      ^ "  List.iter print_endline [ s (Nl_rt.Wide.fdiv (w (-7)) (w 2)); s (Nl_rt.Wide.fmod (w (-7)) (w 2)); s (Nl_rt.Wide.div (w (-7)) (w 2));\n"
      ^ "    s (Nl_rt.Wide.rem (w (-7)) (w 2)); s (Nl_rt.Wide.of_float_floor (-0.5)) ];\n"
      ^ "  List.iter (fun n -> print_endline (Nl_rt.Time.instant_to_string (w n))) ["
      ^ String.concat "; " (List.map (Printf.sprintf "(%d)") negs)
      ^ "]\n"
    in
    let ml = Filename.concat dir "melrun.ml" and exe = Filename.concat dir "melrun.byte" and out = Filename.concat dir "melrun.out" in
    Out_channel.with_open_bin ml (fun oc -> Out_channel.output_string oc (text ^ proof ^ main));
    let build = Filename.quote_command "ocamlc" [ "-o"; exe; ml ] ~stdout:(Filename.concat dir "melrun.log") ~stderr:(Filename.concat dir "melrun.log") in
    if Sys.command build <> 0 || Sys.command (Filename.quote_command exe [] ~stdout:out) <> 0 then
      failwith ("the melange-Wide module does not build or run (see " ^ Filename.concat dir "melrun.log" ^ ")");
    Run.eq ~show:show_list
      (String.split_on_char '\n' (String.trim (In_channel.with_open_bin out In_channel.input_all)))
      ([ "-4"; "1"; "-3"; "-1"; "-1" ] @ List.map Nl_rt.Time.instant_to_string negs);
    (* the check has teeth: a shared text adding an int to a Wide.t compiles natively but not here *)
    let wide = List.filter (fun (e : Nl.Rt_inline.entry) -> submodule e.sym = Some "Wide") Nl.Rt_inline.table in
    let bad = Nl.Rt_inline.e "Nl_rt.Wide.bad" [ "Nl_rt.Wide.add"; "Nl_rt.Wide.one" ] "let bad = add 1 one" in
    let syms_of tbl = List.map (fun (e : Nl.Rt_inline.entry) -> e.sym) tbl in
    let native = Nl.Rt_inline.module_text_in ~name:"Nl_rt" (wide @ [ bad ]) (syms_of (wide @ [ bad ])) in
    let mel = Nl.Rt_inline.module_text_in ~name:"Nl_rt" (with_mel (wide @ [ bad ])) (syms_of (wide @ [ bad ])) in
    Run.eq (compile_ok dir "badnative" (native ^ "\n"), compile_ok dir "badmel" (mel ^ "\n")) (true, false);
    ignore (Sys.command (Filename.quote_command "rm" [ "-rf"; dir ])));
  Run.register "rt_inline: no melange entry carries a literal beyond 32 bits" (fun () ->
    (match shared_oversized Nl.Rt_inline.table with
     | [] -> ()
     | l -> failwith (String.concat "; " (List.map (fun (s, lit) -> s ^ " carries " ^ lit) l)));
    (* the check has teeth: a fake entry list with 2^31 is flagged, by sym *)
    let fake =
      [ Nl.Rt_inline.e "Nl_rt.Fake.big" [] "let big = 2147483648";
        Nl.Rt_inline.e "Nl_rt.Fake.ok" [] "let ok = 2147483647 + (-2147483648) + 1_000 + 0x7fffffff";
        Nl.Rt_inline.e "Nl_rt.Fake.hex" [] "let hex = 0xFFFFFFFF land x1000000000000";
        Nl.Rt_inline.e "Nl_rt.Fake.skips" [] "let skips = (Wide.of_string \"4611686018427\", {|99999999999|}, 1e12, 86400000000., 0xFFFFFFFFl, 9999999999L, '\\'', '\\000', \"a\\\"9999999999\")";
        { (Nl.Rt_inline.e "Nl_rt.Fake.variant" [] "let variant = 4294967296") with mel = Some "let variant = 4294967296L" };
        Nl.Rt_inline.e "Nl_rt.Sql.native" [] "let native = 4294967296" ]
    in
    Run.eq ~show:(fun l -> String.concat "; " (List.map (fun (s, l) -> s ^ "=" ^ l) l))
      (shared_oversized fake) [ ("Nl_rt.Fake.big", "2147483648"); ("Nl_rt.Fake.hex", "0xFFFFFFFF") ];
    Run.eq ~show:show_list (oversized_literals "f (-2147483649) 3_000_000_000 x2147483648 a.(2147483648)") [ "-2147483649"; "3_000_000_000"; "2147483648" ];
    (* a binary minus is no sign, and a string inside a comment does not end it *)
    Run.eq ~show:show_list (oversized_literals "x-2147483648 (f 2147483648) (a)-2147483648 a.(0) - 2147483648") [ "2147483648"; "2147483648"; "2147483648"; "2147483648" ];
    Run.eq ~show:show_list (oversized_literals "-2147483648") [];
    Run.eq ~show:show_list (oversized_literals "f (-2147483648) x - -2147483648") [];
    Run.eq ~show:show_list (oversized_literals "(* \"*)\" 9999999999 *) 4294967296") [ "4294967296" ]);
  Run.register "rt_inline: Hash is tabled" (fun () ->
    let hash = [ "init"; "fold_int"; "fold_float"; "fold_string"; "fold_char"; "fold_bool"; "fold_unit"; "finish" ] in
    List.iter
      (fun n ->
        let s = "Nl_rt.Hash." ^ n in
        if not (List.mem s (syms ())) then failwith (s ^ " is not tabled");
        if not (List.mem s Nl.Rt_inline.melange_syms) then failwith (s ^ " is not in the melange set"))
      hash)
