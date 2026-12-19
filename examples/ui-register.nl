(type world
  (record (event-id : int) (description : Req.text) (spots : int) (register : (Ui.slot int unit))))

(type msg
  (| Register (Registered int (Outcome.t Ui.response Ui.error))))

(fn register-request ((base : Url.t) (event-id : int)) : Ui.request
  (Ui.with-header "Idempotency-Key"
    (String.concat "" ["register:" (Int.to_string event-id)])
    (Ui.with-method Ui.Post (Ui.request (Url.with-param base "event" (Int.to_string event-id))))))

(fn decode-registered ((r : Ui.response)) : (result unit string)
  (let ((s (Ui.status-of r)))
    (if (and (<= 200 s) (<= s 299))
      (Ok ())
      (Error (String.concat "" ["status " (Int.to_string s)])))))

(fn registered? ((s : (Ui.slot int unit))) : bool
  (match s
    (Ui.Idle false)
    ((Ui.Loading _ _) false)
    ((Ui.Ready _ _) true)
    ((Ui.Failed _ _ _) false)))

(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))
  (match m
    (Register
      (if (registered? (. w register))
        (tuple w [])
        (match (Url.of-string? "/api/register")
          ((Some base)
           (match
             (Ui.load (. w register)
               (. w event-id)
               (register-request base (. w event-id))
               (lambda ((k : int) (o : (Outcome.t Ui.response Ui.error))) (Registered k o)))
             ((tuple s f) (tuple {w with register s} [f]))))
          (None (tuple w [(Ui.log "the endpoint literal is not a URL")])))))
    ((Registered k o)
     (let ((s (Ui.settle (. w register) k o decode-registered)))
       (if (and (Ui.loading? (. w register)) (registered? s))
         (tuple {w with register s spots (- (. w spots) 1)} [])
         (tuple {w with register s} []))))))

(fn status-line ((s : (Ui.slot int unit))) : string
  (match s
    (Ui.Idle "")
    ((Ui.Loading _ _) "registering")
    ((Ui.Ready _ _) "you are registered")
    ((Ui.Failed _ (Ui.In-doubt _) _) "may have registered: reload before trying again")
    ((Ui.Failed _ (Ui.Network m) _) (String.concat "" ["not registered: " m]))
    ((Ui.Failed _ (Ui.Lost m) _) (String.concat "" ["not registered: " m]))
    ((Ui.Failed _ (Ui.Timeout ms) _)
     (String.concat "" ["not registered: timed out after " (Int.to_string ms) " ms"]))
    ((Ui.Failed _ Ui.Offline _) "not registered: offline")
    ((Ui.Failed _ (Ui.Decode m) _) (String.concat "" ["not registered: " m]))))

(fn view ((w : world)) : (Ui.node msg)
  (Ui.el "div"
    []
    [(Ui.el "p" [(Ui.class "banner")] [(Ui.html (Html.raw "<b>Hello</b>"))])
     (Ui.el "div" [(Ui.class "description")] [(Ui.html (Html.of-req (. w description)))])
     (Ui.el "p"
       [(Ui.class "spots")]
       [(Ui.text (String.concat "" ["spots left: " (Int.to_string (. w spots))]))])
     (Ui.el "button"
       [(Ui.id "register")
        (Ui.disabled (or (Ui.loading? (. w register)) (registered? (. w register))))
        (Ui.on-click Register)]
       [(Ui.text "Register")])
     (Ui.el "p" [(Ui.class "status")] [(Ui.text (status-line (. w register)))])]))

(fn subs ((_ : world)) : (list (Ui.sub msg))
  [])

(fn program ((description : Req.text)) : (Ui.program world msg)
  (Ui.make ~init:
    (lambda ((_ : unit)) (tuple {event-id 42 description description spots 5 register Ui.Idle} []))
    ~update:
    update
    ~view:
    view
    ~subs:
    subs))

(fn has? ((hay : string) (needle : string)) : bool
  (Req.contains? (Req.of-string hay) needle))

(fn plain ((_ : unit)) : Req.text
  (Req.of-string "Bring a notebook."))

(test "the admin's description is escaped"
  (let ((t0 (Ui.Test.start (program (Req.of-string "<script>alert(1)</script>")))))
    (let ((h (Ui.Test.html t0)))
      (do (Ui.Test.stop t0)
        (and (has? h "&lt;script&gt;alert(1)&lt;") (not (has? h "<script>")))))))

(test "a double click sends one registration, and so do two Registers past the button"
  (let ((t0 (Ui.Test.start (program (plain ())))))
    (let ((t1 (Ui.Test.click t0 "register")))
      (let ((t2 (Ui.Test.click t1 "register")))
        (let ((clicked (List.length (Ui.Test.pending t2))))
          (do (Ui.Test.stop t2)
            (let ((s0 (Ui.Test.start (program (plain ())))))
              (let ((s1 (Ui.Test.send s0 Register)))
                (let ((s2 (Ui.Test.send s1 Register)))
                  (let ((sent (List.length (Ui.Test.pending s2))))
                    (do (Ui.Test.stop s2) (and (= clicked 1) (= sent 1)))))))))))))

(test "spots drop once"
  (let ((t0 (Ui.Test.start (program (plain ())))))
    (let ((t1 (Ui.Test.click t0 "register")))
      (let ((t2 (Ui.Test.respond t1 1 (Outcome.Done (Ui.Test.response 200 (Req.of-string ""))))))
        (let ((after-one (Ui.Test.html t2)))
          (let
            ((t3 (Ui.Test.respond t2 1 (Outcome.Done (Ui.Test.response 200 (Req.of-string ""))))))
            (let ((h (Ui.Test.html t3))
                  (log (Ui.Test.log t3))
                  (spots (. (Ui.Test.world t3) spots)))
              (do (Ui.Test.stop t3)
                (and (has? after-one "spots left: 4")
                  (has? h "spots left: 4")
                  (= spots 4)
                  (List.mem "respond #1: not pending" log))))))))))

(test "a Refused registration was not sent; an Unknown one may have run"
  (let ((t0 (Ui.Test.start (program (plain ())))))
    (let ((t1 (Ui.Test.click t0 "register")))
      (let ((t2 (Ui.Test.respond t1 1 (Outcome.Refused Ui.Offline))))
        (let ((refused (Ui.Test.html t2)))
          (let ((t3 (Ui.Test.click t2 "register")))
            (let ((t4 (Ui.Test.respond t3 2 (Outcome.Unknown (Ui.Network "reset")))))
              (let ((h (Ui.Test.html t4))
                    (spots (. (Ui.Test.world t4) spots)))
                (do (Ui.Test.stop t4)
                  (and (has? refused "not registered: offline")
                    (has? h "may have registered: reload before trying again")
                    (= spots 5)))))))))))

(test "the banner is the program's own markup"
  (let ((t0 (Ui.Test.start (program (plain ())))))
    (let ((h (Ui.Test.html t0))) (do (Ui.Test.stop t0) (has? h "<b>Hello</b>")))))

(fn main ((env : Eio.env)) : unit
  (let ((t0 (Ui.Test.start (program (Req.of-string "Room 4. <script>alert(1)</script>")))))
    (let ((t1 (Ui.Test.click t0 "register")))
      (let ((t2 (Ui.Test.click t1 "register")))
        (let ((t3 (Ui.Test.respond t2 1 (Outcome.Done (Ui.Test.response 200 (Req.of-string ""))))))
          (let
            ((t4 (Ui.Test.respond t3 1 (Outcome.Done (Ui.Test.response 200 (Req.of-string ""))))))
            (let ((w (Ui.Test.world t4)))
              (let
                ((out
                   (String.concat "\n"
                     (List.concat
                       [["== html" (Ui.Test.html t4) "== log"]
                        (Ui.Test.log t4)
                        ["== world"
                          (String.concat ""
                            ["event " (Int.to_string (. w event-id))
                              ": spots "
                              (Int.to_string (. w spots))
                              ", "
                              (status-line (. w register))])
                          ""]]))))
                (do (Ui.Test.stop t4) (Eio.Flow.copy_string out (Eio.Stdenv.stdout env)))))))))))
