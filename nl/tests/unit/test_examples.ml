let reg_fmt () =
  Run.register "examples: reader round-trips and fmt is idempotent" (fun () ->
  let dir = Filename.concat (Run.repo_root ()) "examples" in
  let files = Sys.readdir dir |> Array.to_list |> List.filter (fun f -> Filename.check_suffix f ".nl") in
  if files = [] then failwith "no examples found";
  List.iter (fun f ->
    let src = In_channel.with_open_bin (Filename.concat dir f) In_channel.input_all in
    let r = Nl.Reader.read_string ~file:f src in
    if r.diags <> [] then failwith (f ^ ": reader diagnostics");
    let once = Nl.Fmt.format r in
    let r2 = Nl.Reader.read_string ~file:f once in
    if r2.diags <> [] then failwith (f ^ ": formatted text has diagnostics");
    if not (List.length r.tops = List.length r2.tops
            && List.for_all2 (fun a b -> Nl.Sexp.equal a.Nl.Sexp.form b.Nl.Sexp.form) r.tops r2.tops)
    then failwith (f ^ ": forms differ after format");
    if Nl.Fmt.format r2 <> once then failwith (f ^ ": fmt not idempotent")) files)

let reg_expand () =
  Run.register "examples: every example expands without error diagnostics" (fun () ->
    let dir = Filename.concat (Run.repo_root ()) "examples" in
    Sys.readdir dir |> Array.to_list |> List.filter (fun f -> Filename.check_suffix f ".nl")
    |> List.iter (fun f ->
         let r = Nl.Reader.read_file (Filename.concat dir f) in
         let ex = Nl.Expand.expand_program ~file:(Filename.concat dir f) ~known_globals:[] ~module_name:"Ex" r.tops in
         match List.filter Nl.Diag.is_error ex.diags with
         | [] -> ()
         | d :: _ -> failwith (f ^ ": " ^ d.code ^ ": " ^ d.message)))

(* every example file through the default pipeline (refinement on), once per file for the tests below *)
let nl_files sub =
  let dir = Filename.concat (Run.repo_root ()) sub in
  Sys.readdir dir |> Array.to_list |> List.filter (fun f -> Filename.check_suffix f ".nl") |> List.sort compare

let source sub f = In_channel.with_open_bin (Filename.concat (Filename.concat (Run.repo_root ()) sub) f) In_channel.input_all

(* the absolute path of [f] in [sub]: an example's stub .nli import (examples/nli/) resolves beside it *)
let path sub f = Filename.concat (Filename.concat (Run.repo_root ()) sub) f

let refined_memo = Hashtbl.create 128

let refined sub f =
  match Hashtbl.find_opt refined_memo (sub, f) with
  | Some r -> r
  | None ->
      let r = Nl.Driver.check_and_emit ~refine:true ~file:(Filename.concat (Filename.concat (Run.repo_root ()) sub) f) (source sub f) in
      Hashtbl.add refined_memo (sub, f) r;
      r

(* The negative examples: files of examples/ that show a diagnostic (no `examples/index.tsv` row, so `nl examples`
   never offers them as few-shot code). stats.nl is 06 §10's; m5-check.t pins its diagnostic. *)
let negative = [ "stats.nl"; "par-4.nl"; "par-5.nl"; "par-6.nl" ]

(* The send negatives (07 §13 E4, E5, E6) report exactly one send error each, and no refine diagnostic. *)
let send_negative = [ ("par-4.nl", "send/unsendable-capture"); ("par-5.nl", "send/lock-escape"); ("par-6.nl", "send/unsendable-capture") ]

(* the examples carry the annotations they need, so refinement reports nothing on them, not even a
   warning; the negative examples report exactly their refine/* error *)
let reg_refine () =
  Run.register "examples: no refine diagnostics" (fun () ->
    List.iter
      (fun sub ->
        List.iter
          (fun f ->
            let a, _ = refined sub f in
            let rs = List.filter (fun (d : Nl.Diag.t) -> Nl.Diag.phase d = "refine") a.diags in
            match (rs, sub = "examples" && List.mem f negative && not (List.mem_assoc f send_negative)) with
            | [], false -> ()
            | d :: _, false -> failwith (sub ^ "/" ^ f ^ ": " ^ d.code ^ ": " ^ d.message)
            | [ d ], true when Nl.Diag.is_error d -> ()
            | _, true -> failwith (sub ^ "/" ^ f ^ ": a negative example must report exactly one refine error"))
          (nl_files sub))
      [ "examples" ];
    (* the cram golden checks the very file examples/ holds *)
    let golden = In_channel.with_open_bin (Filename.concat (Run.repo_root ()) "nl/tests/cram/m5-check.t/stats.nl") In_channel.input_all in
    if golden <> source "examples" "stats.nl" then failwith "nl/tests/cram/m5-check.t/stats.nl differs from examples/stats.nl")

(* 06 §8: emission does not depend on refinement. Every example file emits the same
   .ml/.mli with refinement on (where it proves) and off; neither has a runtime check, since checks
   are opt-in (06 §8); --runtime-checks only adds the checks: the default output's identifiers
   all occur in the instrumented output, and any difference carries Nl_rt.check. Order is not compared, since a
   checked call binds its arguments first, which reorders them.
   Sufficient: instrumentation only wraps expressions in checks and binds call arguments; it removes
   and renames nothing, so a missing identifier would mean a dropped subterm. The order of evaluation
   is exercised by the e2e cases, which run the instrumented code. *)
let has hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  go 0

let idents s =
  let words = ref [] and b = Buffer.create 16 in
  let flush () = if Buffer.length b > 0 then (words := Buffer.contents b :: !words; Buffer.clear b) in
  String.iter (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' | '.' -> Buffer.add_char b c | _ -> flush ()) s;
  flush ();
  List.rev !words

let reg_emit_refine () =
  Run.register "examples: emission is byte-identical with and without refinement; runtime checks opt-in" (fun () ->
    let compared = ref 0 in
    List.iter
      (fun sub ->
        List.iter
          (fun f ->
            if sub = "examples" && List.mem_assoc f send_negative then () else
            let src = source sub f in
            let emit ?runtime_checks () =
              match Nl.Driver.check_and_emit ~refine:false ?runtime_checks ~file:(path sub f) src with
              | _, Ok (o : Nl.Emit_file.output) -> o
              | a, Error () -> failwith (sub ^ "/" ^ f ^ ": does not emit without refinement: " ^ String.concat ", " (List.map Nl.Diag.code a.diags))
            in
            let off = emit () in
            (match refined sub f with
             | _, Ok on ->
                 incr compared;
                 if on.ml <> off.ml || on.mli <> off.mli then failwith (sub ^ "/" ^ f ^ ": emission differs with refinement on")
             | _, Error () -> if not (sub = "examples" && List.mem f negative) then failwith (sub ^ "/" ^ f ^ ": does not emit with refinement on"));
            if has off.ml "Nl_rt.check" then failwith (sub ^ "/" ^ f ^ ": a runtime check without --runtime-checks");
            let checked = emit ~runtime_checks:true () in
            if checked.ml <> off.ml then (
              if not (has checked.ml "Nl_rt.check") then failwith (sub ^ "/" ^ f ^ ": --runtime-checks changed more than the checks");
              if not (List.for_all (fun w -> List.mem w (idents checked.ml)) (idents off.ml)) then
                failwith (sub ^ "/" ^ f ^ ": --runtime-checks dropped part of the program")))
          (nl_files sub))
      [ "examples" ];
    (* every file but the negative examples is compared byte for byte *)
    Run.eq !compared (List.length (nl_files "examples") - List.length negative))

(* every example file is proven terminating or annotated *)
let reg_total () =
  Run.register "examples: no total/no-decrease" (fun () ->
    List.iter (fun sub ->
      let dir = Filename.concat (Run.repo_root ()) sub in
      nl_files sub
      |> List.iter (fun f ->
           let src = In_channel.with_open_bin (Filename.concat dir f) In_channel.input_all in
           let a, _ = Nl.Driver.check_and_emit ~file:f src in
           match List.filter (fun (d : Nl.Diag.t) ->
                   d.code = "total/no-decrease" || d.code = "total/partial-in-logic") a.diags with
           | [] -> ()
           | d :: _ -> failwith (sub ^ "/" ^ f ^ ": " ^ d.code ^ ": " ^ d.message)))
      [ "examples" ])

(* 07 §10: the send pass only reports. Every example file emits the
   same .ml/.mli with it on and off, and the examples need no sendable annotation:
   the pass reports nothing on them. *)
let reg_emit_send () =
  Run.register "examples: emission is byte-identical with the send pass on and off" (fun () ->
    let compared = ref 0 in
    List.iter
      (fun sub ->
        List.iter
          (fun f ->
            if sub = "examples" && List.mem_assoc f send_negative then () else
            let src = source sub f in
            let emit ?send () =
              match Nl.Driver.check_and_emit ?send ~file:(path sub f) src with
              | _, Ok (o : Nl.Emit_file.output) -> Some o
              | _, Error () -> None
            in
            match (emit ~send:false (), emit ()) with
            | Some off, Some on ->
                incr compared;
                if on.ml <> off.ml || on.mli <> off.mli then failwith (sub ^ "/" ^ f ^ ": emission differs with the send pass on")
            | Some _, None -> failwith (sub ^ "/" ^ f ^ ": does not emit with the send pass on")
            | None, _ -> failwith (sub ^ "/" ^ f ^ ": does not emit with refinement off"))
          (nl_files sub))
      [ "examples" ];
    (* refinement is off, so stats.nl emits too; the send negatives do not (an error blocks emission) *)
    Run.eq !compared (List.length (nl_files "examples") - List.length send_negative));
  Run.register "examples: no send diagnostics" (fun () ->
    List.iter
      (fun sub ->
        List.iter
          (fun f ->
            let a, _ = refined sub f in
            match (List.filter (fun (d : Nl.Diag.t) -> Nl.Diag.phase d = "send") a.diags, sub = "examples" && List.mem_assoc f send_negative) with
            | [], false -> ()
            | d :: _, false -> failwith (sub ^ "/" ^ f ^ ": " ^ d.code ^ ": " ^ d.message)
            | [ d ], true when d.code = List.assoc f send_negative && Nl.Diag.is_error d -> ()
            | _, true -> failwith (sub ^ "/" ^ f ^ ": a send negative example must report exactly " ^ List.assoc f send_negative))
          (nl_files sub))
      [ "examples" ])

(* the four typestate examples check with no diagnostic at all (no error, no
   warning: once/dropped is a warning, so every handle is consumed on every path) and emit. Three of them import a
   stub .nli of examples/nli/ with no OCaml behind it, so they are built and run by the e2e cases typestate-charge,
   typestate-pool and typestate-repair (an nl module of the same names in place of the import); typestate-response.nl
   has no import; its own tests are built and run by the test below. *)
let reg_typestate () =
  Run.register "examples: the typestate examples check clean and emit" (fun () ->
    let files = List.filter (fun f -> String.starts_with ~prefix:"typestate-" f) (nl_files "examples") in
    Run.eq files [ "typestate-charge.nl"; "typestate-pool.nl"; "typestate-repair.nl"; "typestate-response.nl" ];
    List.iter
      (fun f ->
        let a, emitted = refined "examples" f in
        (match a.diags with [] -> () | d :: _ -> failwith (f ^ ": " ^ d.code ^ ": " ^ d.message));
        match emitted with
        | Ok _ -> ()
        | Error () -> failwith (f ^ ": does not emit"))
      files);
  (* typestate-response.nl imports nothing, so its own tests build and run here *)
  Run.register "examples: typestate-response builds and its tests pass (nl test)" (fun () ->
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    let file = path "examples" "typestate-response.nl" in
    let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; file |] in
    let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
    let out = In_channel.input_all o and err = In_channel.input_all e in
    let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
    if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s%s" code out err);
    Run.contains out {|"tests":3,"passed":3,"failed":0|})

(* the four time examples check with no diagnostic (0 errors, 0 warnings: the default-on
   lint/float-time and lint/ambient-clock included) and emit; none imports anything, so each one's in-file tests (pure
   zones from Tz.of-posix?, no IO) build and run through nl test. *)
let time_examples = [ "time-calendar.nl"; "time-session.nl"; "time-tides.nl"; "time-timer.nl" ]

let reg_time () =
  Run.register "examples: the time examples check clean and their tests pass" (fun () ->
    let files = List.filter (fun f -> String.starts_with ~prefix:"time-" f) (nl_files "examples") in
    Run.eq files time_examples;
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    List.iter
      (fun f ->
        let a, emitted = refined "examples" f in
        (match a.diags with [] -> () | d :: _ -> failwith (f ^ ": " ^ d.code ^ ": " ^ d.message));
        (match emitted with Ok _ -> () | Error () -> failwith (f ^ ": does not emit"));
        let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; path "examples" f |] in
        let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
        let out = In_channel.input_all o and err = In_channel.input_all e in
        let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
        if code <> 0 then failwith (Printf.sprintf "%s: nl test exited %d:\n%s%s" f code out err);
        Run.contains out {|"failed":0|};
        if has out {|"tests":0,|} then failwith (f ^ ": no tests ran"))
      files)

(* the sql examples check with no diagnostic (0 errors, 0 warnings) and emit, and their tests build and run
   through nl test. The tests cover text-of, param-names, the codecs, the conflict decoder and the outcome texts only;
   mssql-hut-desk.nl, the hut's desk over Mssql.*, adds Mssql.text-of, the derived T-sql-types and its decoders. Each main chooses its database by
   Deploy.select over a Deploy.table (dev and test on localhost, `Deploy.no-staging`, prod on db.example.invalid) and connects
   only inside an Ok arm, through Sql.config-of or Mssql.config-of; Error Unset prints the texts. Nothing connects:
   no test is a test-io, and no main runs here. sql-hut-rollcall and mssql-hut-desk import Stdlib.Sys (examples/nli/sys.nli) for
   main's argv (the badge and night; --fingerprint); sql-hut-booking imports nothing. sql-status.nl is the guarded status
   transition with hand-written status hooks; its tests cover text-of, param-names, the row decoder and decide.
   sql-build.nl is one (sql-queries ..) form over its own policy and snapshot (examples/nli/); its tests
   cover the built literals' text-of and param-names, a Row decoder and Counts.total. *)
let sql_examples =
  [ ("mssql-hut-desk.nl", 7); ("sql-build.nl", 7); ("sql-hut-booking.nl", 9); ("sql-hut-rollcall.nl", 7); ("sql-status.nl", 7) ]

let reg_sql () =
  Run.register "examples: the sql examples check clean and their tests pass" (fun () ->
    let files =
      List.filter (fun f -> String.starts_with ~prefix:"sql-" f || String.starts_with ~prefix:"mssql-" f) (nl_files "examples")
    in
    Run.eq files (List.map fst sql_examples);
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    List.iter
      (fun (f, n) ->
        let a, emitted = refined "examples" f in
        (match a.diags with [] -> () | d :: _ -> failwith (f ^ ": " ^ d.code ^ ": " ^ d.message));
        (match emitted with Ok _ -> () | Error () -> failwith (f ^ ": does not emit"));
        let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; path "examples" f |] in
        let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
        let out = In_channel.input_all o and err = In_channel.input_all e in
        let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
        if code <> 0 then failwith (Printf.sprintf "%s: nl test exited %d:\n%s%s" f code out err);
        Run.contains out (Printf.sprintf {|"tests":%d,"passed":%d,"failed":0|} n n))
      sql_examples)

(* the reply envelope example checks clean and its tests pass; it imports nothing,
   so its round-trip and untyped-classifier tests build and run through nl test (ui-reply.nl is in ui_examples) *)
let reply_examples = [ ("reply-envelope.nl", 9) ]

let reg_reply () =
  Run.register "examples: the reply example checks clean and its tests pass" (fun () ->
    let files = List.filter (fun f -> String.starts_with ~prefix:"reply-" f) (nl_files "examples") in
    Run.eq files (List.map fst reply_examples);
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    List.iter
      (fun (f, n) ->
        let a, emitted = refined "examples" f in
        (match a.diags with [] -> () | d :: _ -> failwith (f ^ ": " ^ d.code ^ ": " ^ d.message));
        (match emitted with Ok _ -> () | Error () -> failwith (f ^ ": does not emit"));
        let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; path "examples" f |] in
        let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
        let out = In_channel.input_all o and err = In_channel.input_all e in
        let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
        if code <> 0 then failwith (Printf.sprintf "%s: nl test exited %d:\n%s%s" f code out err);
        Run.contains out (Printf.sprintf {|"tests":%d,"passed":%d,"failed":0|} n n))
      reply_examples)

(* the ui examples check with no diagnostic (0 errors, 0 warnings: the default-on
   lint/ui-wildcard-action, lint/unkeyed-response and lint/ui-impure-update included) and emit; none imports anything,
   so each one's Ui.Test tests (no network: fetches complete only by Ui.Test.respond) build and run through nl test. *)
(* ui-clock.nl's program takes its zones as arguments (Ui.zone?/local-zone? are melange items),
   so its tests inject Tz.of-posix? zones; tests/e2e/ui-clock runs the same program under node with Intl's zones *)
(* ui-select.nl: the select rule through Ui.select and Ui.Test.select; its archive page, Ui.Test.press / release *)
let ui_examples = [ ("ui-bulk-email.nl", 5); ("ui-clock.nl", 5); ("ui-done-tasks.nl", 3); ("ui-register.nl", 5); ("ui-reply.nl", 4); ("ui-select.nl", 3) ]

let reg_ui () =
  Run.register "examples: the ui examples check clean and their tests pass" (fun () ->
    let files = List.filter (fun f -> String.starts_with ~prefix:"ui-" f) (nl_files "examples") in
    Run.eq files (List.map fst ui_examples);
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    List.iter
      (fun (f, n) ->
        let a, emitted = refined "examples" f in
        (match a.diags with [] -> () | d :: _ -> failwith (f ^ ": " ^ d.code ^ ": " ^ d.message));
        (match emitted with Ok _ -> () | Error () -> failwith (f ^ ": does not emit"));
        let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; path "examples" f |] in
        let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
        let out = In_channel.input_all o and err = In_channel.input_all e in
        let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
        if code <> 0 then failwith (Printf.sprintf "%s: nl test exited %d:\n%s%s" f code out err);
        Run.contains out (Printf.sprintf {|"tests":%d,"passed":%d,"failed":0|} n n))
      ui_examples)

(* the state examples, examples/lock-levels.nl, examples/quota-paid.nl and examples/disk-tile-cache.nl check with no diagnostic (0 errors, 0 warnings, strict: the default-on
   bounded-state and lock lints included; state-render-cache carries its one deliberate split-critical-section allow), emit,
   build in a scratch project (state-render-cache with the sibling server_stub.ml copied beside its .nli) and print what the
   example says. state-pool-init also passes its own tests through nl test. *)
let state_examples =
  [ ("disk-tile-cache.nl", "put 1/2/3.png stored length 1 bytes 40\nput 1/2/4.png stored length 2 bytes 80\nput 1/2/5.png stored length 2 bytes 80\nput big too-heavy length 2 bytes 80\nput ../x error disk: bad key\nget 1/2/3.png none\nget 1/2/5.png some 40\nremake 50 length 1 bytes 40\n");
    ("lock-levels.nl", "hello world\nhello world!\nhello nl\n");
    ("quota-paid.nl", "ok echo: a remaining 4\nok echo: b remaining 1\nerror quota exhausted: Paid.chat remaining 1\nok echo: d remaining 4\n");
    ("state-flight.nl", "renders 1 served 5\nrenders 2\nhit\n");
    ("state-pool-init.nl", "first db.internal#0\nsecond db.internal#0\nopened 1\n");
    (* the request path goes through Html.of-req, whose escaper writes '/' as &#47; *)
    ("state-render-cache.nl", "/a -> page &#47;a (render 1)\n/b -> page &#47;b (render 2)\n/a -> page &#47;a (render 1)\n/a -> page &#47;a (render 3)\n/a -> page &#47;a (render 3)\n");
    ("state-stream-drain.nl", "busy 17\nbusy 18\nbusy 19\nbusy 20\nqueued 16\n" ^ String.concat "" (List.init 16 (fun i -> Printf.sprintf "took %d\n" (i + 1))) ^ "left 0\n") ]

let reg_state () =
  Run.register "examples: the state, lock-levels, quota-paid and disk-tile-cache examples check strict, build and run" (fun () ->
    let files = List.filter (fun f -> String.starts_with ~prefix:"state-" f || f = "lock-levels.nl" || f = "quota-paid.nl" || f = "disk-tile-cache.nl") (nl_files "examples") in
    Run.eq files (List.map fst state_examples);
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    let run_out argv =
      let ((o, _, e) as p) = Unix.open_process_args_full argv.(0) argv (Unix.environment ()) in
      let out = In_channel.input_all o and err = In_channel.input_all e in
      let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
      (code, out, err)
    in
    List.iter
      (fun (f, want) ->
        let a, emitted = refined "examples" f in
        (match a.diags with [] -> () | d :: _ -> failwith (f ^ ": " ^ d.code ^ ": " ^ d.message));
        (match emitted with Ok _ -> () | Error () -> failwith (f ^ ": does not emit"));
        let code, out, err = run_out [| exe; "check"; "--strict"; "--format"; "json"; path "examples" f |] in
        if code <> 0 || not (Run.(try contains out {|"errors":0,"warnings":0|}; true with _ -> false)) then failwith (f ^ ": check --strict:\n" ^ out ^ err);
        let d = Testlib.temp_dir "nl-state" "" in
        let code, out, err = run_out [| exe; "emit"; "--build"; "--out"; Filename.concat d "proj"; path "examples" f |] in
        if code <> 0 then failwith (f ^ ": emit --build:\n" ^ out ^ err);
        (* the binary runs in the scratch directory, so a file it writes (disk-example-tmp)
           lands under [d], never under the test process's cwd *)
        let code, out, err = run_out [| "/bin/sh"; "-c"; "cd \"$1\" && exec \"$2\""; "sh"; d; Filename.concat d "proj/_build/default/bin/main.exe" |] in
        if code <> 0 then failwith (f ^ ": run:\n" ^ out ^ err);
        if out <> want then failwith (f ^ ": output differs:\n" ^ out))
      state_examples);
  (* claims about the state examples, stated as test names over the output the test above pins *)
  let out f = List.assoc f state_examples in
  let lines f = String.split_on_char '\n' (out f) in
  Run.register "examples: state-render-cache: a hit does not render (the second /a is still render 1)" (fun () ->
    match lines "state-render-cache.nl" with
    | a1 :: _ :: a2 :: _ when a1 = a2 && Run.(try contains a1 "(render 1)"; true with _ -> false) -> ()
    | _ -> failwith "a hit rendered");
  Run.register "examples: state-flight: a hit and a waiter do not render (5 served, 1 render)" (fun () ->
    Run.contains (out "state-flight.nl") "renders 1 served 5\n");
  Run.register "examples: state-stream-drain: a full stream refuses the item and the producer says so; nothing is dropped" (fun () ->
    let ls = lines "state-stream-drain.nl" in
    Run.eq ~show:string_of_int (List.length (List.filter (String.starts_with ~prefix:"busy ") ls)) 4;
    Run.eq ~show:string_of_int (List.length (List.filter (String.starts_with ~prefix:"took ") ls)) 16;
    Run.contains (out "state-stream-drain.nl") "queued 16\n";
    Run.contains (out "state-stream-drain.nl") "left 0\n");
  Run.register "examples: lock-levels: level 20 alone is fine (bump takes only the cache lock)" (fun () ->
    Run.contains (out "lock-levels.nl") "hello world!\n");
  Run.register "examples: state-pool-init passes its tests (nl test)" (fun () ->
    let root = Run.repo_root () in
    let exe = Filename.concat root "nl/_build/default/bin/main.exe" in
    let argv = [| exe; "test"; "--seed"; "1"; "--format"; "json"; path "examples" "state-pool-init.nl" |] in
    let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
    let out = In_channel.input_all o and err = In_channel.input_all e in
    let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
    if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s%s" code out err);
    Run.contains out {|"tests":2,"passed":2,"failed":0|})

(* examples/routes-todo.nl checks with no diagnostic (strict
   too: 0 errors, 0 warnings), emits, and its tests pass through nl test (Route.fetch read back through
   Ui.Test.request-text, Route.settle and Route.decode over every reply arm and failure shape). The stated duplication:
   tests/e2e/routes-client/main.nl repeats its route table (one file has one target, no nl-to-nl import), so the
   wire types (todo-item, reply and the three params records, with their keys and derive lists) and the top-level vals
   whose value is a Route.make call are the same 8 forms in the same order (Sexp.equal); tests/e2e/routes-todo/main.nl and
   tests/cram/routes.t/routes-todo.nl are byte copies. *)
let route_table src =
  let module X = Nl.Sexp in
  let head (t : X.t) = match t.node with X.List (X.Paren, { node = X.Atom (X.Ident, h); _ } :: _) -> Some h | _ -> None in
  List.filter_map
    (fun (t : X.top) ->
      match t.form.node with
      | X.List (X.Paren, ({ node = X.Atom (X.Ident, "val"); _ } :: _ as l)) when head (List.nth l (List.length l - 1)) = Some "Route.make" -> Some t.form
      | X.List (X.Paren, { node = X.Atom (X.Ident, "type"); _ } :: { node = X.Atom (X.Ident, n); _ } :: _)
        when List.mem n [ "todo-item"; "reply"; "list-params"; "create-params"; "done-params" ] -> Some t.form
      | _ -> None)
    (Nl.Reader.read_string ~file:"routes" src).tops

let reg_routes () =
  Run.register "examples: routes-todo checks clean and strict, and its tests pass (nl test)" (fun () ->
    let f = "routes-todo.nl" in
    Run.eq (List.filter (fun f -> String.starts_with ~prefix:"routes-" f) (nl_files "examples")) [ f ];
    let a, emitted = refined "examples" f in
    (match a.diags with [] -> () | d :: _ -> failwith (f ^ ": " ^ d.code ^ ": " ^ d.message));
    (match emitted with Ok _ -> () | Error () -> failwith (f ^ ": does not emit"));
    let exe = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe" in
    let run argv =
      let ((o, _, e) as p) = Unix.open_process_args_full exe argv (Unix.environment ()) in
      let out = In_channel.input_all o and err = In_channel.input_all e in
      let code = match Unix.close_process_full p with Unix.WEXITED n -> n | _ -> -1 in
      (code, out ^ err)
    in
    let code, out = run [| exe; "check"; "--strict"; "--format"; "json"; path "examples" f |] in
    if code <> 0 then failwith ("check --strict:\n" ^ out);
    Run.contains out {|"errors":0,"warnings":0|};
    let code, out = run [| exe; "test"; "--seed"; "1"; "--format"; "json"; path "examples" f |] in
    if code <> 0 then failwith (Printf.sprintf "nl test exited %d:\n%s" code out);
    Run.contains out {|"tests":6,"passed":6,"failed":0|});
  Run.register "examples: the routes-client e2e repeats routes-todo's route table verbatim; routes-todo's e2e is a copy" (fun () ->
    let root = Run.repo_root () in
    let read p = In_channel.with_open_bin (Filename.concat root p) In_channel.input_all in
    let example = read "examples/routes-todo.nl" in
    let table = route_table example in
    let show l = String.concat "\n" (List.map Nl.Sexp.to_string l) in
    Run.eq ~show:string_of_int (List.length table) 8;
    let client = route_table (read "nl/tests/e2e/routes-client/main.nl") in
    Run.eq ~show:string_of_int (List.length client) (List.length table);
    if not (List.for_all2 Nl.Sexp.equal client table) then failwith ("route tables differ:\n" ^ show client ^ "\n---\n" ^ show table);
    Run.eq ~show:Fun.id (read "nl/tests/e2e/routes-todo/main.nl") example;
    Run.eq ~show:Fun.id (read "nl/tests/cram/routes.t/routes-todo.nl") example;
    Run.eq ~show:Fun.id (read "nl/tests/cram/routes.t/nli/sys.nli") (read "examples/nli/sys.nli");
    Run.eq ~show:Fun.id (read "nl/tests/e2e/routes-todo/nli/sys.nli") (read "examples/nli/sys.nli"))

(* the phantom-state examples that do not declare once are not
   stale-handle programs: under the default check they have no error and no warning (lint/consume-once included).
   The typestate examples are once; "examples: the typestate examples check clean and emit" pins
   that they have no diagnostic at all. *)
let reg_consume () =
  Run.register "examples: refine-6, gadt-state and gadt-vec have no warning" (fun () ->
    List.iter
      (fun f ->
        let file = path "examples" f in
        let a = Nl.Driver.analyse ~file (source "examples" f) in
        match List.filter (fun (d : Nl.Diag.t) -> Nl.Diag.is_error d || d.severity = Nl.Diag.Warning) a.diags with
        | [] -> ()
        | d :: _ -> failwith (f ^ ": " ^ d.code ^ ": " ^ d.message))
      [ "refine-6.nl"; "gadt-state.nl"; "gadt-vec.nl" ])

(* nl scope over every example. Every example types under the defaults
   except the three send negatives, which are untyped by design; two runs are byte-identical; a
   small, stable part of sql-hut-rollcall.nl's snapshot is compared with a fixed text. *)
let reg_scope () =
  Run.register "examples: nl scope types every example but the send negatives, deterministically" (fun () ->
    let analyse f = let file = path "examples" f in (file, Nl.Driver.analyse ~target:Nl.Target.Ocaml ~file (source "examples" f)) in
    let snap fs = Nl.Scope.snapshot ~target:Nl.Target.Ocaml (List.map analyse fs) in
    let all = nl_files "examples" in
    let s1 = Nl.Scope.to_string_json (snap all) in
    let s2 = snap (List.rev all) in
    Run.eq ~show:Fun.id (Nl.Scope.to_string_json s2) s1;
    Run.eq ~show:(String.concat ", ") (List.map Filename.basename (Nl.Scope.untyped s2)) (List.map fst send_negative);
    (* the schema gate accepts a snapshot of every example *)
    Run.eq ~show:string_of_bool (Result.is_ok (Nl.Scope.of_json ~target:Nl.Target.Ocaml (Nl.Scope.to_json s2))) true;
    let at path =
      List.fold_left (fun j k -> match j with `Assoc l -> Option.value (List.assoc_opt k l) ~default:`Null | _ -> `Null)
        (Nl.Scope.to_json (snap [ "sql-hut-rollcall.nl" ])) path
      |> Yojson.Safe.to_string
    in
    Run.eq ~show:Fun.id (at [ "untyped" ]) "[]";
    Run.eq ~show:Fun.id (at [ "allows"; "total" ]) "1";
    Run.eq ~show:Fun.id (at [ "connections" ]) {|{"Deploy.select":1,"Sql.config-of":1,"Sql.connect-read-only":1}|};
    Run.eq ~show:Fun.id (at [ "sql"; "pg"; "write_vals" ]) "[]")

(* examples/index.tsv lists exactly the examples that are not negative; nl examples reads
   the sidecar with an optional header, skips a row whose file is missing or names a path *)
let reg_sidecar () =
  Run.register "examples: index.tsv lists exactly the non-negative examples" (fun () ->
    let ex = Nl.Tools.sidecar ~root:(Run.repo_root ()) "examples" in
    let names = List.sort compare (List.map (fun (e : Nl.Tools.example) -> Filename.basename e.ex_path) ex) in
    Run.eq ~show:(String.concat ", ") names (List.filter (fun f -> not (List.mem f negative)) (nl_files "examples"));
    List.iter (fun (e : Nl.Tools.example) -> if e.topics = [] then failwith (e.ex_path ^ ": no topic")) ex);
  Run.register "examples: sidecar header, missing files and paths" (fun () ->
    let d = Testlib.temp_dir "nl-sidecar" "" in
    Unix.mkdir (Filename.concat d "examples") 0o755;
    let w n t = Out_channel.with_open_bin (Filename.concat d ("examples/" ^ n)) (fun oc -> output_string oc t) in
    w "a.nl" "(val a : int 1)\n";
    w "b.nl" "(val b : int 1)\n";
    let names () = List.map (fun (e : Nl.Tools.example) -> e.ex_path ^ ":" ^ String.concat "," e.topics) (Nl.Tools.sidecar ~root:d "examples") in
    let show = String.concat "; " in
    w "index.tsv" "file\ttopics\tsource\tlicense\tdate\na.nl\tx,y\t\t\t\nmissing.nl\tx\t\t\t\n../b.nl\tx\t\t\t\nb.nl\tz\n";
    Run.eq ~show (names ()) [ "examples/a.nl:x,y"; "examples/b.nl:z" ];
    (* without a header row the first row is a row *)
    w "index.tsv" "a.nl\tx\n";
    Run.eq ~show (names ()) [ "examples/a.nl:x" ])

let init () = reg_sidecar (); reg_fmt (); reg_expand (); reg_refine (); reg_emit_refine (); reg_total (); reg_emit_send (); reg_typestate (); reg_time (); reg_sql (); reg_ui (); reg_state (); reg_reply (); reg_routes (); reg_consume (); reg_scope ()
