(fn state ((d : Eio.Disk.t)) : string
  (^ " length "
    (^ (Int.to_string (Eio.Disk.length d)) (^ " bytes " (Int.to_string (Eio.Disk.bytes d))))))

(fn step ((d : Eio.Disk.t) (key : string) (body : string)) : string
  (let
    ((r (match (Eio.Disk.put d key body)
          ((Ok a) (match a (Bounded.Stored "stored") (Bounded.Too-heavy "too-heavy")))
          ((Error e) (^ "error " e)))))
    (^ "put " (^ key (^ " " (^ r (^ (if (String.starts_with? r "error") "" (state d)) "\n")))))))

(fn show_get ((d : Eio.Disk.t) (key : string)) : string
  (^ "get "
    (^ key
      (match (Eio.Disk.get? d key)
        ((Some s) (^ " some " (^ (Int.to_string (String.length s)) "\n")))
        (None " none\n")))))

(fn main ((env : Eio.env)) : unit
  (let ((dir (Eio.Path.join (Eio.Stdenv.cwd env) "disk-example-tmp"))
        (out (Eio.Stdenv.stdout env))
        (body (String.make 40 'x'))
        (_ (Eio.Path.rmtree dir)))
    (match (Eio.Disk.make ~dir: dir ~max_bytes: 100 ~max_files: 4 ())
      ((Error e) (Eio.Flow.copy_string (^ "make error " (^ e "\n")) out))
      ((Ok d)
       (let ((s1 (step d "1/2/3.png" body))
             (s2 (step d "1/2/4.png" body))
             (s3 (step d "1/2/5.png" body))
             (s4 (step d "big" (String.make 150 'x')))
             (s5 (step d "../x" body))
             (g1 (show_get d "1/2/3.png"))
             (g2 (show_get d "1/2/5.png")))
         (match (Eio.Disk.make ~dir: dir ~max_bytes: 50 ())
           ((Error e) (Eio.Flow.copy_string (^ "remake error " (^ e "\n")) out))
           ((Ok d2)
            (let ((r (^ "remake 50" (^ (state d2) "\n")))
                  (_ (Eio.Path.rmtree dir)))
              (Eio.Flow.copy_string (^ s1 (^ s2 (^ s3 (^ s4 (^ s5 (^ g1 (^ g2 r))))))) out)))))))))
