let tests : (string * (unit -> unit)) list ref = ref []
let register name f = tests := (name, f) :: !tests

let eq ?show a b =
  if a <> b then
    let msg = match show with Some f -> Printf.sprintf "expected %s, got %s" (f b) (f a) | None -> "values differ" in
    failwith msg

let fails f =
  match f () with
  | exception _ -> ()
  | _ -> failwith "expected failure, but call succeeded"

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  if not (go 0) then failwith (Printf.sprintf "expected substring %S in:\n%s" needle hay)

let repo_root () =
  let rec up d =
    if Sys.file_exists (Filename.concat d "spec/README.md") then d
    else
      let p = Filename.dirname d in
      if p = d then failwith "repo root (spec/README.md) not found" else up p
  in
  up (Sys.getcwd ())

let read path = In_channel.with_open_bin (Filename.concat (repo_root ()) path) In_channel.input_all

let main () =
  let failed = ref 0 in
  List.iter
    (fun (name, f) ->
      match f () with
      | () -> Printf.printf "PASS %s\n" name
      | exception e ->
          incr failed;
          Printf.printf "FAIL %s: %s\n" name (match e with Failure m -> m | e -> Printexc.to_string e))
    (let only = Sys.getenv_opt "NL_TEST_ONLY" in
     List.filter (fun (n, _) -> match only with Some p when p <> "" -> String.starts_with ~prefix:p n | _ -> true) (List.rev !tests));
  if !failed > 0 then exit 1
