(* Bar maths. Pure. *)

type bar = Bench_report.bar = {
  model : string option;
  nl_median : float option;
  ocaml_median : float option;
  met : bool option;
  tasks : int;
}

let score = Bench_report.score
let median = Bench_report.median
let in_bar (c : Bench_report.cell) = Bench_task.tags_in_bar c.tags

(* The (model, task) pairs that count: in the bar and with no driver-error cell in either language. *)
let counted_pairs (cells : Bench_report.cell list) =
  let keys = List.sort_uniq compare (List.map (fun (c : Bench_report.cell) -> (c.model, c.task)) cells) in
  List.filter
    (fun (m, t) ->
      let g = List.filter (fun (c : Bench_report.cell) -> c.model = m && c.task = t) cells in
      List.for_all in_bar g && List.for_all (fun (c : Bench_report.cell) -> c.error = None) g)
    keys

let pooled (cells : Bench_report.cell list) ~model =
  let cells = match model with Some m -> List.filter (fun (c : Bench_report.cell) -> c.model = m) cells | None -> cells in
  let pairs = counted_pairs cells in
  let sc lang =
    List.filter_map
      (fun (c : Bench_report.cell) ->
        if c.lang = lang && List.mem (c.model, c.task) pairs then Some (score c.iterations_to_green) else None)
      cells
  in
  (median (sc Bench_task.Nl), median (sc Bench_task.Ocaml), List.length pairs)

let met_of nl oc = match (nl, oc) with Some a, Some b -> Some (a <= b) | _ -> None

let bar (cells : Bench_report.cell list) ~model =
  let nl_median, ocaml_median, tasks = pooled cells ~model in
  let met =
    match model with
    | Some _ -> met_of nl_median ocaml_median
    | None -> (
        let models = List.sort_uniq compare (List.map (fun (c : Bench_report.cell) -> c.model) cells) in
        let per = List.map (fun m -> let nl, oc, _ = pooled cells ~model:(Some m) in met_of nl oc) models in
        match per with
        | [] -> None
        | _ -> if List.mem None per then None else Some (List.for_all (fun x -> x = Some true) per))
  in
  { model; nl_median; ocaml_median; met; tasks }

let bars cells ~models ~both_langs =
  if not both_langs then [] else List.map (fun m -> bar cells ~model:(Some m)) models @ [ bar cells ~model:None ]
