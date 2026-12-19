(* The compiler identity: nl version + prelude digest + exe digest. Shared by the serve cache (Memo)
   and the served-tree stamp (Build); here, below both, so Build need not depend on serve/. *)

let sha s = Digestif.SHA256.(to_hex (digest_string s))
let sep = "\x00"

let prelude_digest =
  lazy
    (sha
       (String.concat sep
          ((Prelude_src.prelude :: List.concat_map (fun (n, t) -> [ n; t ]) Prelude_files.files)
          @ [ Prelude_libraries.src ])))

(* None when the running executable cannot be read: the store is then disabled *)
let exe_digest =
  lazy
    (let read p = try Some (sha (In_channel.with_open_bin p In_channel.input_all)) with _ -> None in
     match read "/proc/self/exe" with Some d -> Some d | None -> read Sys.executable_name)

let id_v =
  lazy
    (sha
       (String.concat sep
          [ "nl"; "0.0"; Lazy.force prelude_digest; Option.value (Lazy.force exe_digest) ~default:"unknown" ]))

let id () = Lazy.force id_v
let exe_readable () = Lazy.force exe_digest <> None
