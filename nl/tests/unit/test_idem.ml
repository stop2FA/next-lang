(* Nl_rt.Sha256 against the FIPS 180-4 vectors, and Idem keys. *)

let init () =
  Run.register "idem: sha256 fips vectors" (fun () ->
    let h = Nl_rt.Sha256.hex in
    Run.eq ~show:Fun.id (h "") "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
    Run.eq ~show:Fun.id (h "abc") "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
    Run.eq ~show:Fun.id
      (h "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")
      "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1";
    Run.eq ~show:Fun.id (h (String.make 1_000_000 'a')) "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0");
  (* the Int32 implementation gives every vector's digest; a 1000-byte message spans
     sixteen blocks and a length with bits in its second byte *)
  Run.register "idem: sha256 over Int32 matches the vectors" (fun () ->
    let h = Nl_rt.Sha256.hex in
    Run.eq ~show:Fun.id (h "abc") "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
    Run.eq ~show:Fun.id (h "") "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
    Run.eq ~show:Fun.id (h (String.make 1000 'a')) "41edece42d63e8d9bf515a9ba6932e1c20cbc9f5a5d134645adb5db1b9737ea3");

  Run.register "idem: sha256 padding boundaries" (fun () ->
    (* 55, 56, 63, 64 byte inputs straddle the one-block/two-block padding boundary *)
    Run.eq ~show:Fun.id (Nl_rt.Sha256.hex (String.make 55 'a')) "9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318";
    Run.eq ~show:Fun.id (Nl_rt.Sha256.hex (String.make 56 'a')) "b35439a4ac6f0948b6d6f9e3c6af0f5f590ce20f1bde7090ef7970686ec6738a";
    Run.eq ~show:Fun.id (Nl_rt.Sha256.hex (String.make 64 'a')) "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb";
    Run.eq (String.length (Nl_rt.Sha256.hex (String.make 63 'a'))) 64);

  Run.register "idem: separator escape" (fun () ->
    let k = Nl_rt.Idem.of_parts in
    Run.eq (String.length (k [ "a" ])) 64;
    let all_distinct l = List.length (List.sort_uniq compare l) = List.length l in
    Run.eq (all_distinct [ k [ "a\x1fb"; "c" ]; k [ "a"; "b\x1fc" ]; k [ "a"; "b"; "c" ] ]) true;
    Run.eq (all_distinct [ k [ "a\\"; "b" ]; k [ "a"; "\\b" ] ]) true;
    (* an empty part is not a missing part *)
    Run.eq (all_distinct [ k [ "a"; "" ]; k [ "a" ]; k [ ""; "a" ] ]) true;
    (* [] is not [""] *)
    Run.eq (k [] <> k [ "" ]) true;
    Run.eq ~show:Fun.id (k []) (Nl_rt.Sha256.hex "0");
    Run.eq ~show:Fun.id (k [ "" ]) (Nl_rt.Sha256.hex "1\x1f");
    Run.eq ~show:Fun.id (k [ "abc" ]) (Nl_rt.Sha256.hex "1\x1fabc");
    Run.eq ~show:Fun.id (k [ "a"; "b" ]) (Nl_rt.Sha256.hex "2\x1fa\x1fb");
    (* printf '2\x1fa\x1fb' | sha256sum *)
    Run.eq ~show:Fun.id (k [ "a"; "b" ]) "52f8702592a5d6d4423c74c18283c2a3815c461244657412d6297bf83c0cf639";
    Run.eq ~show:Fun.id (k [ "a\x1fb" ]) (Nl_rt.Sha256.hex "1\x1fa\\x1fb");
    Run.eq ~show:Fun.id (Nl_rt.Idem.to_text (k [ "x" ])) (k [ "x" ]))

let () =
  Run.register "idem: key derives show only" (fun () ->
    let errs src = List.map Nl.Diag.code (List.filter Nl.Diag.is_error (Testlib.diags src)) in
    let job d = Printf.sprintf "(type job (record (k : Idem.key) (n : int)) (derive %s))" d in
    Run.eq ~show:(String.concat ",") (errs (job "show")) [];
    List.iter
      (fun d -> Run.eq ~show:(String.concat ",") (List.sort_uniq compare (errs (job d))) [ "expand/derive-unsupported" ])
      [ "eq"; "compare"; "hash"; "yojson"; "sexp"; "gen" ];
    (* of-req-json reads the key as a body string: refused too *)
    Run.eq ~show:(String.concat ",") (List.sort_uniq compare (errs (job "of-req-json"))) [ "expand/derive-unsupported" ])
