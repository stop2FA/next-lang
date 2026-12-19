(* Nl_rt.Digest and Nl_rt.Base64 against their vectors, digestif (MD5, SHA-256)
   and the opam base64 library (a test-only oracle). The oracle is always written [Base64.decode]/[Base64.encode_string]
   outside any [open Nl_rt], where [Base64.] would name the runtime module. *)

let hex = Nl_rt.Digest.to_hex
let md5_oracle s = Digestif.MD5.(to_hex (digest_string s))
let sha256_oracle s = Digestif.SHA256.(to_hex (digest_string s))
let sha512_oracle s = Digestif.SHA512.(to_hex (digest_string s))
let oracle_decode s = match Base64.decode s with Ok d -> Some d | Error _ -> None
let show_opt = function Some s -> "Some " ^ String.escaped s | None -> "None"

(* deterministic pseudo-random bytes, so a failure reproduces *)
let bytes_of_len seed n =
  let st = Random.State.make [| seed; n |] in
  String.init n (fun _ -> Char.chr (Random.State.int st 256))

let samples =
  [ ""; "a"; "abc"; "message digest"; "abcdefghijklmnopqrstuvwxyz"; String.make 55 'x'; String.make 56 'x'; String.make 63 'y';
    String.make 64 'z'; String.make 65 'z'; "\x00\xff\x80\x7f"; bytes_of_len 7 1000; bytes_of_len 9 (1024 * 1024) ]

let init () =
  Run.register "digest: vectors" (fun () ->
    Run.eq ~show:Fun.id (hex (Nl_rt.Digest.md5 "")) "d41d8cd98f00b204e9800998ecf8427e";
    Run.eq ~show:Fun.id (hex (Nl_rt.Digest.md5 "abc")) "900150983cd24fb0d6963f7d28e17f72";
    Run.eq ~show:Fun.id (hex (Nl_rt.Digest.sha256 "abc")) "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
    Run.eq ~show:Fun.id (hex (Nl_rt.Digest.sha256 "")) "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
    Run.eq (String.length (Nl_rt.Digest.to_raw (Nl_rt.Digest.md5 "abc"))) 16;
    Run.eq (String.length (Nl_rt.Digest.to_raw (Nl_rt.Digest.sha256 "abc"))) 32;
    (* the CSP recipe: Base64 of the raw SHA-256 *)
    Run.eq ~show:Fun.id
      (Nl_rt.Base64.encode (Nl_rt.Digest.to_raw (Nl_rt.Digest.sha256 "alert(1)")))
      "bhHHL3z2vDgxUt0W3dWQOrprscmda2Y5pLsLg4GF+pI=";
    (* Stdlib.Digest.to_hex raises on 32 bytes; ours is length-generic *)
    Run.fails (fun () -> ignore (Stdlib.Digest.to_hex (Nl_rt.Digest.sha256 "abc")));
    Run.eq ~show:Fun.id (Nl_rt.Sha256.hex_of "") "";
    Run.eq ~show:Fun.id (Nl_rt.Sha256.hex_of "\x00\x0f\xf0\xff\xab") "000ff0ffab";
    Run.eq ~show:Fun.id (Format.asprintf "%a" Nl_rt.Digest.pp_t (Nl_rt.Digest.md5 "")) "\"d41d8cd98f00b204e9800998ecf8427e\"");
  Run.register "digest: Sha256.hex is hex_of raw, Idem.of_parts gives its pinned key" (fun () ->
    List.iter
      (fun s ->
        Run.eq ~show:Fun.id (Nl_rt.Sha256.hex s) (Nl_rt.Sha256.hex_of (Nl_rt.Sha256.raw s));
        Run.eq (String.length (Nl_rt.Sha256.raw s)) 32)
      samples;
    Run.eq ~show:Fun.id (Nl_rt.Idem.of_parts [ "a"; "b" ]) "52f8702592a5d6d4423c74c18283c2a3815c461244657412d6297bf83c0cf639");
  Run.register "digest: md5 and sha256 agree with digestif" (fun () ->
    List.iter
      (fun s ->
        Run.eq ~show:Fun.id (hex (Nl_rt.Digest.md5 s)) (md5_oracle s);
        Run.eq ~show:Fun.id (hex (Nl_rt.Digest.sha256 s)) (sha256_oracle s))
      samples);
  (* Digest.sha512, FIPS 180-4 vectors, then digestif over every sample (the 1 MiB
     one included, native only) and the SHA-512 block edges: 111 bytes pad into one block, 112 into two *)
  Run.register "digest: sha512 vectors" (fun () ->
    Run.eq ~show:Fun.id (hex (Nl_rt.Digest.sha512 "abc"))
      "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f";
    Run.eq ~show:Fun.id (hex (Nl_rt.Digest.sha512 ""))
      "cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e";
    Run.eq ~show:Fun.id
      (hex (Nl_rt.Digest.sha512 "abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu"))
      "8e959b75dae313da8cf4f72814fc143f8f7779c6eb9f7fa17299aeadb6889018501d289e4900f7e4331b99dec4b5433ac7d329eeb6dd26545e96e55b874be909";
    Run.eq (String.length (Nl_rt.Digest.to_raw (Nl_rt.Digest.sha512 "abc"))) 64;
    Run.eq (Nl_rt.Sha512.raw "abc") (Nl_rt.Digest.sha512 "abc");
    (* Base64 of a raw SHA-512 is 88 characters *)
    List.iter
      (fun s -> Run.eq (String.length (Nl_rt.Base64.encode (Nl_rt.Digest.to_raw (Nl_rt.Digest.sha512 s)))) 88)
      [ "abc"; "" ]);
  Run.register "digest: sha512 agrees with digestif" (fun () ->
    List.iter
      (fun s -> Run.eq ~show:Fun.id (hex (Nl_rt.Digest.sha512 s)) (sha512_oracle s))
      (samples @ List.map (fun n -> bytes_of_len 11 n) [ 111; 112; 127; 128; 129; 239; 240; 256 ]));
  Run.register "digest: equal, compare and hash hooks" (fun () ->
    let a = Nl_rt.Digest.md5 "a" and a' = Nl_rt.Digest.md5 "a" and b = Nl_rt.Digest.md5 "b" in
    Run.eq (Nl_rt.Digest.equal_t a a', Nl_rt.Digest.equal_t a b) (true, false);
    Run.eq (Nl_rt.Digest.compare_t a a', Nl_rt.Digest.compare_t a b <> 0) (0, true);
    Run.eq (Nl_rt.Digest.hash_fold_t 0 a) (Nl_rt.Digest.hash_fold_t 0 a');
    Run.eq (Nl_rt.Digest.hash_fold_t 0 a <> Nl_rt.Digest.hash_fold_t 0 b) true);
  Run.register "digest: base64 vectors" (fun () ->
    List.iter
      (fun (raw, enc) ->
        Run.eq ~show:Fun.id (Nl_rt.Base64.encode raw) enc;
        Run.eq ~show:show_opt (Nl_rt.Base64.decode_opt enc) (Some raw))
      [ ("", ""); ("f", "Zg=="); ("fo", "Zm8="); ("foo", "Zm9v"); ("foob", "Zm9vYg=="); ("fooba", "Zm9vYmE="); ("foobar", "Zm9vYmFy");
        ("\xff\xfe\xfd", "//79"); ("\xfb\xff", "+/8=") ]);
  Run.register "digest: base64 round trip and the opam base64 oracle" (fun () ->
    for n = 0 to 70 do
      let s = bytes_of_len 3 n in
      let e = Nl_rt.Base64.encode s in
      Run.eq ~show:Fun.id e (Base64.encode_string s);
      Run.eq ~show:show_opt (Nl_rt.Base64.decode_opt e) (Some s);
      Run.eq ~show:show_opt (oracle_decode e) (Some s)
    done;
    let big = bytes_of_len 5 (1024 * 1024) in
    Run.eq ~show:show_opt (Nl_rt.Base64.decode_opt (Nl_rt.Base64.encode big)) (Some big));
  Run.register "digest: base64 strict refusals, cross-checked with the oracle" (fun () ->
    let refused s = Run.eq ~show:show_opt (Nl_rt.Base64.decode_opt s) None in
    (* refused by both: a length not a multiple of 4 ("Wrong padding"), a byte outside the alphabet ("Malformed
       input"), = mid-string ("Too much input") *)
    List.iter
      (fun s ->
        refused s;
        Run.eq ~show:show_opt (oracle_decode s) None)
      [ "A"; "AB"; "ABC"; "ABCDE"; "Zg="; "Zm9v!A=="; "Zm9v Yg=="; "Zm-v"; "Zm_v"; "Zg==Zm8="; "Z=g="; "Zm=v"; "=AAA" ];
    (* the oracle's three lenient acceptances, each refused here *)
    let lenient s want =
      refused s;
      Run.eq ~show:show_opt (oracle_decode s) (Some want)
    in
    (* 1. non-zero padding bits: "QR==" has bits in the low nibble of R, "Zm9=" in the low two bits of 9 *)
    lenient "QR==" "A";
    lenient "Zm9=" "fo";
    (* 2. an all-padding block, and one alphabet byte then three =, both read as "" *)
    lenient "====" "";
    lenient "A===" "";
    (* 3. a trailing "====" block after data *)
    lenient "QUJD====" "ABC";
    (* "" is Some "" for both *)
    Run.eq ~show:show_opt (Nl_rt.Base64.decode_opt "") (Some "");
    Run.eq ~show:show_opt (oracle_decode "") (Some ""));
  Run.register "digest: nl programs over Digest and Base64 check and emit" (fun () ->
    let src =
      "(fn csp ((s : string)) : string (Base64.encode (Digest.to-raw (Digest.sha256 s))))\n\
       (fn stamp ((s : string)) : (option string) (String.sub? (Digest.to-hex (Digest.md5 s)) 0 8))\n\
       (fn back ((s : string)) : (option string) (Base64.decode? s))\n\
       (fn tag-of ((s : string)) : string (Base64.encode (Digest.to-raw (Digest.sha512 s))))\n\
       (type cached (record (body : string) (tag : Digest.t)) (derive show eq compare hash))\n"
    in
    Run.eq ~show:(String.concat ",") (Testlib.codes src) [];
    Run.eq ~show:(String.concat ",") (List.map Nl.Diag.code (Testlib.emit_diags src)) []);
  Run.register "digest: Digest.t is refused by the serial and sql derivers" (fun () ->
    List.iter
      (fun d ->
        let src = Printf.sprintf "(type r (record (f : Digest.t)) (derive %s))\n" d in
        let ds = Testlib.diags src in
        Run.eq ~show:(String.concat ",") (List.map Nl.Diag.code ds) [ "expand/derive-unsupported" ];
        Run.contains (String.concat "\n" (List.map (fun (dg : Nl.Diag.t) -> dg.message) ds))
          "`Digest.t` is bytes: store `Digest.to-hex` or mark the field `(opaque)`")
      [ "yojson"; "sexp"; "gen"; "of-req-json"; "to-req-json"; "route-params"; "sql-params"; "sql-row" ];
    (* an opaque field is skipped *)
    Run.eq ~show:(String.concat ",") (Testlib.codes "(type r (record (f : Digest.t (opaque) (default (Digest.md5 \"\"))) (n : int)) (derive yojson))\n") [])
