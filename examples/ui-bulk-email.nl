(type world
  (record (recipients : (list string)) (send : (Ui.slot string int))))

(type msg
  (| Send (Sent string (Outcome.t Ui.response Ui.error))))

(fn descriptor ((recipients : (list string))) : string
  (String.concat "," recipients))

(fn init ((_ : unit)) : (tuple world (list (Ui.fx msg)))
  (tuple {recipients ["ana@example.com" "bo@example.com" "cy@example.com"] send Ui.Idle} []))

(fn send-request ((u : Url.t) (recipients : (list string))) : Ui.request
  (Ui.with-header "Idempotency-Key"
    (String.concat "" ["bulk:" (descriptor recipients)])
    (Ui.with-body (String.concat "\n" recipients) (Ui.with-method Ui.Post (Ui.request u)))))

(fn decode-sent ((r : Ui.response)) : (result int string)
  (let ((s (Ui.status-of r)))
    (if (and (<= 200 s) (<= s 299))
      (match (Req.to-int? (Ui.body-of r))
        ((Some n) (Ok n))
        (None (Error "the body is not a count")))
      (Error (String.concat "" ["status " (Int.to_string s)])))))

(fn sent-to? ((s : (Ui.slot string int)) (key : string)) : bool
  (match s
    (Ui.Idle false)
    ((Ui.Loading _ _) false)
    ((Ui.Ready k _) (= k key))
    ((Ui.Failed _ _ _) false)))

(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))
  (match m
    (Send
      (if (sent-to? (. w send) (descriptor (. w recipients)))
        (tuple w [])
        (match (Url.of-string? "/api/bulk-email")
          ((Some u)
           (match
             (Ui.load (. w send)
               (descriptor (. w recipients))
               (send-request u (. w recipients))
               (lambda ((k : string) (o : (Outcome.t Ui.response Ui.error))) (Sent k o)))
             ((tuple s f) (tuple {w with send s} [f]))))
          (None (tuple w [(Ui.log "the endpoint literal is not a URL")])))))
    ((Sent k o) (tuple {w with send (Ui.settle (. w send) k o decode-sent)} []))))

(fn reason ((e : Ui.error)) : string
  (match e
    (Ui.Offline "offline")
    ((Ui.Network m) m)
    ((Ui.Lost m) m)
    ((Ui.Timeout ms) (String.concat "" ["timed out after " (Int.to_string ms) " ms"]))
    ((Ui.Decode m) m)
    ((Ui.In-doubt e) (String.concat "" ["in doubt: " (reason e)]))))

(fn status-line ((s : (Ui.slot string int))) : string
  (match s
    (Ui.Idle "")
    ((Ui.Loading _ _) "sending")
    ((Ui.Ready _ n) (String.concat "" ["sent to " (Int.to_string n) " recipients"]))
    ((Ui.Failed _ (Ui.In-doubt _) _) "may have been sent: check the outbox before resending")
    ((Ui.Failed _ e _) (String.concat "" ["not sent: " (reason e)]))))

(fn view ((w : world)) : (Ui.node msg)
  (Ui.el "div"
    []
    [(Ui.el "button"
       [(Ui.id "send")
        (Ui.disabled
          (or (Ui.loading? (. w send)) (sent-to? (. w send) (descriptor (. w recipients)))))
        (Ui.on-click Send)]
       [(Ui.text "Send")])
     (Ui.el "p" [(Ui.class "status")] [(Ui.text (status-line (. w send)))])]))

(fn subs ((_ : world)) : (list (Ui.sub msg))
  [])

(fn program ((_ : unit)) : (Ui.program world msg)
  (Ui.make ~init: init ~update: update ~view: view ~subs: subs))

(fn has? ((hay : string) (needle : string)) : bool
  (Req.contains? (Req.of-string hay) needle))

(test "two Sends and two clicks issue one request"
  (let ((t0 (Ui.Test.start (program ()))))
    (let ((t1 (Ui.Test.send t0 Send)))
      (let ((t2 (Ui.Test.send t1 Send)))
        (let ((sent (List.length (Ui.Test.pending t2))))
          (do (Ui.Test.stop t2)
            (let ((c0 (Ui.Test.start (program ()))))
              (let ((c1 (Ui.Test.click c0 "send")))
                (let ((c2 (Ui.Test.click c1 "send")))
                  (let ((clicked (List.length (Ui.Test.pending c2)))
                        (log (Ui.Test.log c2)))
                    (do (Ui.Test.stop c2)
                      (and (= sent 1)
                        (= clicked 1)
                        (List.mem "click #send: disabled" log)))))))))))))

(test "a 2xx count is a status line"
  (let ((t0 (Ui.Test.start (program ()))))
    (let ((t1 (Ui.Test.click t0 "send")))
      (let ((t2 (Ui.Test.respond t1 1 (Outcome.Done (Ui.Test.response 200 (Req.of-string "12"))))))
        (let ((h (Ui.Test.html t2)))
          (do (Ui.Test.stop t2) (has? h "<p class=\"status\">sent to 12 recipients</p>")))))))

(test "Send after a 200 sends nothing more"
  (let ((t0 (Ui.Test.start (program ()))))
    (let ((t1 (Ui.Test.send t0 Send)))
      (let ((t2 (Ui.Test.respond t1 1 (Outcome.Done (Ui.Test.response 200 (Req.of-string "3"))))))
        (let ((t3 (Ui.Test.send t2 Send)))
          (let ((n (List.length (Ui.Test.pending t3)))) (do (Ui.Test.stop t3) (= n 0))))))))

(test "a Refused POST was not sent"
  (let ((t0 (Ui.Test.start (program ()))))
    (let ((t1 (Ui.Test.click t0 "send")))
      (let ((t2 (Ui.Test.respond t1 1 (Outcome.Refused (Ui.Network "connection refused")))))
        (let ((h (Ui.Test.html t2)))
          (do (Ui.Test.stop t2)
            (has? h "<p class=\"status\">not sent: connection refused</p>")))))))

(test "a lost POST may have been sent"
  (let ((t0 (Ui.Test.start (program ()))))
    (let ((t1 (Ui.Test.click t0 "send")))
      (let ((t2 (Ui.Test.respond t1 1 (Outcome.Unknown (Ui.Lost "reset")))))
        (let ((h (Ui.Test.html t2)))
          (do (Ui.Test.stop t2)
            (has? h "may have been sent: check the outbox before resending")))))))

(fn main ((env : Eio.env)) : unit
  (let ((t0 (Ui.Test.start (program ()))))
    (let ((t1 (Ui.Test.click t0 "send")))
      (let ((t2 (Ui.Test.click t1 "send")))
        (let ((t3 (Ui.Test.respond t2 1 (Outcome.Done (Ui.Test.response 200 (Req.of-string "3"))))))
          (let ((w (Ui.Test.world t3)))
            (let
              ((out
                 (String.concat "\n"
                   (List.concat
                     [["== html" (Ui.Test.html t3) "== log"]
                      (Ui.Test.log t3)
                      ["== world"
                        (String.concat ""
                          [(descriptor (. w recipients)) ": " (status-line (. w send))])
                        ""]]))))
              (do (Ui.Test.stop t3) (Eio.Flow.copy_string out (Eio.Stdenv.stdout env))))))))))
