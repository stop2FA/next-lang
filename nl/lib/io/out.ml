(* The single seam for every stdout write and child process, so serve can capture them. *)
let buf : Buffer.t option ref = ref None

let print_string s = match !buf with Some b -> Buffer.add_string b s | None -> Stdlib.print_string s
let print_endline s =
  match !buf with
  | None -> Stdlib.print_endline s
  | Some b -> Buffer.add_string b s; Buffer.add_char b '\n'
let printf fmt = Printf.ksprintf print_string fmt

let capture f =
  let b = Buffer.create 256 in
  buf := Some b;
  match f () with
  | v -> buf := None; (v, Buffer.contents b)
  | exception e -> buf := None; raise e

let status = function Unix.WEXITED n -> n | _ -> 1

let rec waitpid pid = try Unix.waitpid [] pid with Unix.Unix_error (Unix.EINTR, _, _) -> waitpid pid

let run_child exe args =
  flush stdout;
  flush stderr;
  match !buf with
  | None ->
      let pid = Unix.create_process exe args Unix.stdin Unix.stdout Unix.stderr in
      status (snd (waitpid pid))
  | Some b ->
      let r, w = Unix.pipe ~cloexec:true () in
      let pid =
        try Unix.create_process exe args Unix.stdin w Unix.stderr
        with e -> Unix.close r; Unix.close w; raise e
      in
      Unix.close w;
      let chunk = Bytes.create 4096 in
      let rec drain () =
        match Unix.read r chunk 0 4096 with
        | 0 -> ()
        | n -> Buffer.add_subbytes b chunk 0 n; drain ()
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> drain ()
      in
      drain ();
      Unix.close r;
      status (snd (waitpid pid))
