(fn hex-line ((name : string) (s : string) (d : Digest.t)) : string
  (String.concat "" [name " \"" s "\" " (Digest.to-hex d)]))

(fn show-opt ((o : (option string))) : string (match o ((Some s) (^ "Some \"" (^ s "\""))) (None "None")))

(fn b64-line ((s : string)) : string
  (let ((e (Base64.encode s)))
    (String.concat "" ["base64 \"" s "\" " e " " (show-opt (Base64.decode? e))])))

(fn decode-line ((s : string)) : string
  (String.concat "" ["decode? \"" s "\" " (show-opt (Base64.decode? s))]))

(fn lines ((_ : unit)) : (list string)
  [(hex-line "md5" "" (Digest.md5 ""))
   (hex-line "md5" "abc" (Digest.md5 "abc"))
   (hex-line "md5" "The quick brown fox jumps over the lazy dog" (Digest.md5 "The quick brown fox jumps over the lazy dog"))
   (hex-line "sha256" "" (Digest.sha256 ""))
   (hex-line "sha256" "abc" (Digest.sha256 "abc"))
   (hex-line "sha512" "" (Digest.sha512 ""))
   (hex-line "sha512" "abc" (Digest.sha512 "abc"))
   (hex-line "sha512" "abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu" (Digest.sha512 "abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu"))
   (^ "raw lengths " (String.concat " " [(Int.to_string (String.length (Digest.to-raw (Digest.md5 "x"))))
                                          (Int.to_string (String.length (Digest.to-raw (Digest.sha256 "x"))))
                                          (Int.to_string (String.length (Digest.to-raw (Digest.sha512 "x"))))]))
   (^ "csp sha256-" (Base64.encode (Digest.to-raw (Digest.sha256 "alert(1)"))))
   (^ "csp sha512-" (Base64.encode (Digest.to-raw (Digest.sha512 "alert(1)"))))
   (^ "equal " (if (Digest.equal-t (Digest.md5 "a") (Digest.md5 "a")) "true" "false"))
   (b64-line "")
   (b64-line "f")
   (b64-line "fo")
   (b64-line "foo")
   (b64-line "foobar")
   (decode-line "Zm9vYg==")
   (decode-line "QR==")
   (decode-line "A===")
   (decode-line "Zm9")
   (decode-line "Zm9v!A==")])

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string (^ (String.concat "\n" (lines ())) "\n") (Eio.Stdenv.stdout env)))
