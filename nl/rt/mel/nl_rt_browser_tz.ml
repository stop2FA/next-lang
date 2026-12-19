(* Zones from Intl: a zone's offsets read through
   Intl.DateTimeFormat("en-US", { timeZone; timeZoneName: "longOffset" }).formatToParts, its transitions found in
   a window around now by a 15-day scan refined by bisection to the second; no POSIX rule, so outside the window
   the edge offset applies. The GMT+HH:MM parser is Nl_rt_core.Ui.parse_gmt_offset (Stdlib-only, tested natively).
   Nothing here reads a browser global at module initialisation. *)

module Time = Nl_rt_core.Time
module Wide = Nl_rt_core.Wide

type dtf
type options
type date
type part
type resolved

external make_options : timeZone:string -> timeZoneName:string -> unit -> options = "" [@@mel.obj]
external dtf_make : string -> options -> dtf = "DateTimeFormat" [@@mel.new] [@@mel.scope "Intl"]
external dtf_default : unit -> dtf = "DateTimeFormat" [@@mel.new] [@@mel.scope "Intl"]
external date_of_ms : float -> date = "Date" [@@mel.new]
external format_to_parts : dtf -> date -> part array = "formatToParts" [@@mel.send]
external part_type : part -> string = "type" [@@mel.get]
external part_value : part -> string = "value" [@@mel.get]
external resolved_options : dtf -> resolved = "resolvedOptions" [@@mel.send]
external resolved_time_zone : resolved -> string Js.Nullable.t = "timeZone" [@@mel.get]

let to_js = Nl_rt_boundary.to_js
let of_js = Nl_rt_boundary.of_js

(* one formatter per zone; None when Intl is missing or rejects the name (a RangeError) *)
let formatter (name : string) : dtf option =
  try Some (dtf_make "en-US" (make_options ~timeZone:(to_js name) ~timeZoneName:"longOffset" ())) with _ -> None

(* one Intl call: the timeZoneName part of [ms], as seconds east *)
let offset_with (f : dtf) (ms : float) : int option =
  (* the handler covers formatToParts alone, the one call here that can throw (a RangeError) *)
  match format_to_parts f (date_of_ms ms) with
  | parts ->
      Array.fold_left
        (fun acc p -> match acc with Some _ -> acc | None -> if part_type p = "timeZoneName" then Some (of_js (part_value p)) else None)
        None parts
      |> Fun.flip Option.bind Nl_rt_core.Ui.parse_gmt_offset
  | exception _ -> None

let offset_at (name : string) (ms : float) : int option = match formatter name with None -> None | Some f -> offset_with f ms

let day_ms = 86_400_000.
let back_days = 1826.
let ahead_days = 7305.
let step_ms = 15. *. day_ms

let tz_of_intl ~(name : string) ~(now_ms : float) : Time.tz option =
  match (Float.is_finite now_ms, formatter name) with
  | false, _ | _, None -> None
  | true, Some f -> (
      let name =
        try match Js.Nullable.toOption (resolved_time_zone (resolved_options f)) with Some s when s <> "" -> of_js s | _ -> name
        with _ -> name
      in
      let at = offset_with f in
      (* every probe is a whole second: start, step and the bisection midpoints are multiples of 1000 ms *)
      let start = (Stdlib.floor (now_ms /. 1000.) *. 1000.) -. (back_days *. day_ms) in
      let stop = start +. ((back_days +. ahead_days) *. day_ms) in
      (* [lo] has offset [o], [hi] (offset [ho]) does not: the first second after [lo] whose offset is not [o] *)
      let rec bisect o lo hi ho =
        if hi -. lo <= 1000. then Some (hi, ho)
        else
          let mid = lo +. (Stdlib.floor ((hi -. lo) /. 2000.) *. 1000.) in
          match at mid with None -> None | Some m when m = o -> bisect o mid hi ho | Some m -> bisect o lo mid m
      in
      (* from a change, the scan restarts there: two changes within one step are both found, unless the second returns to the first offset *)
      let rec scan t o acc =
        if t >= stop then Some (List.rev acc)
        else
          let next = Float.min stop (t +. step_ms) in
          match at next with
          | None -> None
          | Some n when n = o -> scan next o acc
          | Some n -> ( match bisect o t next n with None -> None | Some (c, co) -> scan c co ((c, co) :: acc))
      in
      match at start with
      | None -> None
      | Some off0 -> (
          match scan start off0 [] with
          | None -> None
          | Some changes ->
              let rec find i o = function [] -> None | x :: r -> if x = o then Some i else find (i + 1) o r in
              let offsets, idx =
                List.fold_left
                  (fun (offs, idx) (_, o) ->
                    match find 0 o offs with Some i -> (offs, i :: idx) | None -> (offs @ [ o ], List.length offs :: idx))
                  ([ off0 ], []) changes
              in
              Some
                {
                  Time.name;
                  trans = Array.of_list (List.map (fun (c, _) -> Wide.of_float_floor (c *. 1000.)) changes);
                  idx = Array.of_list (List.rev idx);
                  offsets = Array.of_list offsets;
                  rule = None;
                }))

let local_name () : string option =
  try
    match Js.Nullable.toOption (resolved_time_zone (resolved_options (dtf_default ()))) with
    | Some s when s <> "" -> Some (of_js s)
    | _ -> None
  with _ -> None
