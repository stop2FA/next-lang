(fn handle ((resource : string) (secret : Secret.t)) : string
  (let ((req (Req.of-string resource)))
    (match (Req.path? req)
      (None "400 bad path")
      ((Some p)
        (match (Req.split '/' (Req.of-string p))
          ([_ users id]
            (if (Req.equal? users "users")
              (match (Req.to-int? id)
                ((Some n)
                  (let ((page (Html.concat [(Html.text (^ "<user/" (^ (Int.to_string n) ">"))) (Html.raw "<hr>")]))
                        (url (match (Url.of-string? "/users") ((Some u) (Url.to-string (Url.with-param (Url.with-param u "id" (Int.to_string n)) "q" "a b&c"))) (None "bad url"))))
                    (^ "200 " (^ (Html.to-string page) (^ " " url)))))
                (None
                  (match (Req.segment? id)
                    ((Some s) (^ "404 no such user " s))
                    (None "400 bad segment"))))
              "404"))
          (_ "404"))))))

(fn main ((env : Eio.env)) : unit (lint-allow secret-literal "fixture")
  (let ((out (Eio.Stdenv.stdout env))
        (secret (Secret.of-string "hunter2")))
    (do
      (Eio.Flow.copy_string (^ (handle "/users/42" secret) "\n") out)
      (Eio.Flow.copy_string (^ (handle "/users/../etc" secret) "\n") out)
      (Eio.Flow.copy_string (^ (handle "/users/4%0d2" secret) "\n") out)
      (Eio.Flow.copy_string (^ (if (Secret.equal? secret (Secret.of-string "hunter2")) "secret ok" "secret bad") "\n") out))))
