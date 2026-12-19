include (
  Nl_rt_core :
    module type of struct
      include Nl_rt_core
    end
    with module Ui := Nl_rt_core.Ui
     and module Time := Nl_rt_core.Time
     and module Decimal := Nl_rt_core.Decimal)
module Boundary = Nl_rt_boundary
module Req_json = Nl_rt_req_json
module Browser_dom = Nl_rt_browser_dom
module Browser_env = Nl_rt_browser_env

(* the Req.json decoders of Time and Decimal over [Req_json.view]; natively they are the
   Yojson rows (untabled), so the generated core has none. Messages and acceptance mirror nl_rt.ml. *)
module Time = struct
  include Nl_rt_core.Time

  let instant_t_of_req_json (j : Nl_rt_req_json.t) =
    let err = "expected an RFC 3339 timestamp with an offset, e.g. \"2026-12-01T03:00:00Z\"" in
    match Nl_rt_req_json.view j with
    | String s -> (match instant_parse s with Some v -> Ok v | None -> Error (`Json_error err))
    | _ -> Error (`Json_error err)

  let duration_t_of_req_json (j : Nl_rt_req_json.t) =
    let err = "expected a duration like \"PT90S\"" in
    match Nl_rt_req_json.view j with
    | String s -> (match duration_parse s with Some v -> Ok v | None -> Error (`Json_error err))
    | _ -> Error (`Json_error err)

  let date_t_of_req_json (j : Nl_rt_req_json.t) =
    let err = "expected a date YYYY-MM-DD" in
    match Nl_rt_req_json.view j with
    | String s -> (match date_parse s with Some v -> Ok v | None -> Error (`Json_error err))
    | _ -> Error (`Json_error err)

  let date_weekday_of_req_json (j : Nl_rt_req_json.t) =
    let err = "expected a weekday Mon..Sun" in
    match Nl_rt_req_json.view j with
    | String s -> (match date_weekday_of_text s with Some v -> Ok v | None -> Error (`Json_error err))
    | _ -> Error (`Json_error err)
end

module Decimal = struct
  include Nl_rt_core.Decimal

  (* a string through the strict parser or an integer literal (whole units), a float refused; [view] gives
     [Int] only within melange's int, so a wider literal is a [Float] and refused, as it is out of range *)
  let of_req_json scale lo hi (j : Nl_rt_req_json.t) =
    let err = Error (`Json_error (Stdlib.Printf.sprintf "expected a decimal with at most %d fraction digits" scale)) in
    match Nl_rt_req_json.view j with
    | String s -> (match parse ~scale ~lo ~hi s with Some v -> Ok v | None -> err)
    | Int n ->
        let p = pow10 scale in
        (* when lo = min_int, -lo wraps to min_int and bound is hi; harmless: v is range-checked after *)
        let bound = Stdlib.max hi (-lo) in
        if n > bound / p || n < -(bound / p) then err
        else
          let v = n * p in
          if v >= lo && v <= hi then Ok v else err
    | _ -> err

  let cents_of_req_json j = of_req_json 2 0 Stdlib.max_int j
  let pnl_of_req_json j = of_req_json 2 Stdlib.min_int Stdlib.max_int j
  let ticks_of_req_json j = of_req_json 4 0 Stdlib.max_int j
  let micros_of_req_json j = of_req_json 6 0 Stdlib.max_int j
  let bp_of_req_json j = of_req_json 4 (-1_000_000) 1_000_000 j
end

module Ui = struct
  include Nl_rt_core.Ui
  type env = Nl_rt_browser_env.t
  let env : unit -> env = Nl_rt_browser_env.make
  let run : env -> ('w, 'a) program -> unit = Nl_rt_browser_env.run
  let query : env -> (string * string) list = Nl_rt_browser_env.query
  let hash : env -> string = Nl_rt_browser_env.hash
  let storage_get : env -> string -> string option = Nl_rt_browser_env.storage_get
  let local_zone_opt : env -> Time.tz option = Nl_rt_browser_env.local_zone_opt
  let zone_opt : env -> string -> Time.tz option = Nl_rt_browser_env.zone_opt
end

(* Route over the browser's Req.json (the native twin is in nl/rt/nl_rt.ml) *)
module Route = struct
  type ('p, 'r) t = ('p, 'r, Nl_rt_req_json.t) Nl_rt_core.Route_ui.t

  let make m pattern params enc dec : ('p, 'r) t = Nl_rt_core.Route_ui.make ~parse:Nl_rt_req_json.json_opt m pattern params enc dec
  let one_json dec wire vs = Nl_rt_core.Route_ui.one_json ~parse:Nl_rt_req_json.json_opt dec wire vs
end
