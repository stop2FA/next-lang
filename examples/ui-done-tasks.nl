(type task
  (record (title : Req.text)))

(type world
  (record (account : int) (range : string) (done : (Ui.slot (tuple int string) (list task)))))

(type msg
  (| (Set-range string) (Loaded (tuple int string) (Outcome.t Ui.response Ui.error))))

(fn init ((_ : unit)) : (tuple world (list (Ui.fx msg)))
  (tuple {account 7 range "" done Ui.Idle} []))

(fn tasks-url ((base : Url.t) (account : int) (range : string)) : Url.t
  (Url.with-param (Url.with-param base "account" (Int.to_string account)) "range" range))

(fn decode-tasks ((r : Ui.response)) : (result (list task) string)
  (let ((s (Ui.status-of r)))
    (if (and (<= 200 s) (<= s 299))
      (Ok
        (List.map (lambda ((t : Req.text)) {title t})
          (List.filter (lambda ((t : Req.text)) (> (Req.length t) 0))
            (Req.split '\n' (Ui.body-of r)))))
      (Error (String.concat "" ["status " (Int.to_string s)])))))

(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))
  (match m
    ((Set-range r)
     (match (Url.of-string? "/tasks")
       ((Some base)
        (match
          (Ui.load (. w done)
            (tuple (. w account) r)
            (Ui.request (tasks-url base (. w account) r))
            (lambda ((k : (tuple int string)) (o : (Outcome.t Ui.response Ui.error))) (Loaded k o)))
          ((tuple s f) (tuple {w with range r done s} [f]))))
       (None (tuple w [(Ui.log "the endpoint literal is not a URL")]))))
    ((Loaded k o) (tuple {w with done (Ui.settle (. w done) k o decode-tasks)} []))))

(fn rows ((ts : (list task))) : (list (Ui.node msg))
  (List.map (lambda ((t : task)) (Ui.el "li" [] [(Ui.text-req (. t title))])) ts))

(fn status ((s : (Ui.slot (tuple int string) (list task)))) : string
  (match s
    (Ui.Idle "pick a range")
    ((Ui.Loading _ _) "loading")
    ((Ui.Ready _ ts) (String.concat "" [(Int.to_string (List.length ts)) " done"]))
    ((Ui.Failed _ (Ui.Decode m) _) (String.concat "" ["could not load: " m]))
    ((Ui.Failed _ Ui.Offline _) "could not load: offline")
    ((Ui.Failed _ (Ui.In-doubt _) _) "could not load: the answer was cut off")
    ((Ui.Failed _ _ _) "could not load: network")))

(fn range-button ((id : string) (r : string) (label : string)) : (Ui.node msg)
  (Ui.el "button" [(Ui.id id) (Ui.on-click (Set-range r))] [(Ui.text label)]))

(fn view ((w : world)) : (Ui.node msg)
  (Ui.el "div"
    []
    [(range-button "r30" "30" "30 days")
     (range-button "ryear" "year" "this year")
     (Ui.el "p" [(Ui.class "status")] [(Ui.text (status (. w done)))])
     (Ui.el "ul" [] (match (Ui.ready? (. w done)) ((Some ts) (rows ts)) (None [])))]))

(fn subs ((_ : world)) : (list (Ui.sub msg))
  [])

(fn program ((_ : unit)) : (Ui.program world msg)
  (Ui.make ~init: init ~update: update ~view: view ~subs: subs))

(fn titles ((w : world)) : (list string)
  (match (Ui.ready? (. w done))
    ((Some ts) (List.map (lambda ((t : task)) (Ui.to-html (Ui.text-req (. t title)))) ts))
    (None [])))

(test "a second range supersedes the first request"
  (let ((t0 (Ui.Test.start (program ()))))
    (let ((t1 (Ui.Test.send t0 (Set-range "30"))))
      (let ((t2 (Ui.Test.send t1 (Set-range "year"))))
        (let ((p (Ui.Test.pending t2)))
          (do (Ui.Test.stop t2) (= p [(tuple 2 "GET /tasks?account=7&range=year")])))))))

(test "the late answer for the old range is dropped; the year rows are shown"
  (let ((t0 (Ui.Test.start (program ()))))
    (let ((t1 (Ui.Test.send t0 (Set-range "30"))))
      (let ((t2 (Ui.Test.send t1 (Set-range "year"))))
        (let
          ((t3 (Ui.Test.respond t2 1 (Outcome.Done (Ui.Test.response 200 (Req.of-string "old"))))))
          (let
            ((t4
               (Ui.Test.respond t3 2 (Outcome.Done (Ui.Test.response 200 (Req.of-string "a\nb"))))))
            (let ((ts (titles (Ui.Test.world t4)))
                  (log (Ui.Test.log t4)))
              (do (Ui.Test.stop t4)
                (and (= ts ["a" "b"])
                  (List.mem "abort #1 (superseded)" log)
                  (List.mem "dropped stale key #1" log))))))))))

(test "a 500 is Failed (Decode), and the same range loads again"
  (let ((t0 (Ui.Test.start (program ()))))
    (let ((t1 (Ui.Test.send t0 (Set-range "30"))))
      (let ((t2 (Ui.Test.send t1 (Set-range "year"))))
        (let ((t3 (Ui.Test.respond t2 2 (Outcome.Done (Ui.Test.response 500 (Req.of-string ""))))))
          (let
            ((failed (match (. (Ui.Test.world t3) done)
                       ((Ui.Failed _ (Ui.Decode m) _) (= m "status 500"))
                       (_ false))))
            (let ((t4 (Ui.Test.send t3 (Set-range "year"))))
              (let ((p (Ui.Test.pending t4)))
                (do (Ui.Test.stop t4)
                  (and failed (= p [(tuple 3 "GET /tasks?account=7&range=year")])))))))))))

(fn main ((env : Eio.env)) : unit
  (let ((t0 (Ui.Test.start (program ()))))
    (let ((t1 (Ui.Test.click t0 "r30")))
      (let ((t2 (Ui.Test.click t1 "ryear")))
        (let
          ((t3
             (Ui.Test.respond t2
               1
               (Outcome.Done (Ui.Test.response 200 (Req.of-string "sweep the porch"))))))
          (let
            ((t4
               (Ui.Test.respond t3
                 2
                 (Outcome.Done
                   (Ui.Test.response 200 (Req.of-string "repot the fern\nwater the plants"))))))
            (let ((w (Ui.Test.world t4)))
              (let
                ((out
                   (String.concat "\n"
                     (List.concat
                       [["== html" (Ui.Test.html t4) "== log"]
                        (Ui.Test.log t4)
                        ["== world"
                          (String.concat ""
                            ["range " (. w range) ": " (String.concat ", " (titles w))])
                          ""]]))))
                (do (Ui.Test.stop t4) (Eio.Flow.copy_string out (Eio.Stdenv.stdout env)))))))))))
