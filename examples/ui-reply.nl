(type band
  (| (Red (key "r")) (Green (key "g")) (Blue (key "b")))
  (derive of-req-json eq))

(type frame
  (record (filter : band) (seconds : int) (airmass : float))
  (derive of-req-json eq))

(type refusal-wire
  (record (why : Req.text) (retry-nights : int (key "retry_nights")))
  (derive of-req-json eq))

(type seen
  (| (Seen-frames (list frame))
    Seen-cloud
    (Seen-behind int)
    Seen-set
    (Seen-refused refusal-wire)
    Garbled)
  (derive eq))

(fn frames-of ((js : (list Req.json))) : (option (list frame))
  (List.fold_right
    (lambda ((j : Req.json) (acc : (option (list frame))))
      (match (tuple (frame-of-req-json j) acc)
        ((tuple (Ok f) (Some fs)) (Some (:: f fs)))
        (_ None)))
    js
    (Some [])))

(fn int-field ((k : string) (kvs : (list (tuple Req.text Req.json)))) : (option int)
  (match (Option.map Req.view-json (Req.member? k kvs))
    ((Some (Req.Int n)) (Some n))
    (_ None)))

(fn by-key ((kvs : (list (tuple Req.text Req.json)))) : seen
  (match (Req.member? "refused" kvs)
    ((Some r) (match (refusal-wire-of-req-json r) ((Ok w) (Seen-refused w)) (_ Garbled)))
    (None (match (tuple (int-field "position" kvs) (int-field "altitude_deg" kvs))
            ((tuple (Some n) None) (Seen-behind n))
            ((tuple None (Some a)) (if (<= a 0) Seen-set Garbled))
            (_ Garbled)))))

(fn classify ((t : Req.text)) : seen
  (match (Option.map Req.view-json (Req.json? t))
    ((Some (Req.List js)) (match (frames-of js) ((Some fs) (Seen-frames fs)) (None Garbled)))
    ((Some (Req.String w)) (if (Req.equal? w "cloud") Seen-cloud Garbled))
    ((Some (Req.Assoc kvs)) (by-key kvs))
    (_ Garbled)))

(type world
  (record (asked : int) (request : (Ui.slot int seen))))

(type msg
  (| Ask (Answer int (Outcome.t Ui.response Ui.error))))

(fn decode ((r : Ui.response)) : (result seen string)
  (Ok (classify (Ui.body-of r))))

(fn ask ((w : world)) : (tuple world (list (Ui.fx msg)))
  (match (Url.of-string? "/queue/request")
    ((Some u)
     (match
       (Ui.load (. w request)
         (+ (. w asked) 1)
         (Ui.request u)
         (lambda ((n : int) (o : (Outcome.t Ui.response Ui.error))) (Answer n o)))
       ((tuple s f) (tuple {w with asked (+ (. w asked) 1) request s} [f]))))
    (None (tuple w [(Ui.log "the queue path is not a URL")]))))

(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))
  (match m
    (Ask (ask w))
    ((Answer n o) (tuple {w with request (Ui.settle (. w request) n o decode)} []))))

(fn exposure ((fs : (list frame))) : int
  (List.fold_left (lambda ((acc : int) (f : frame)) (+ acc (. f seconds))) 0 fs))

(fn summary ((s : seen)) : string
  (match s
    ((Seen-frames fs)
     (String.concat ""
       [(Int.to_string (List.length fs)) " frames, " (Int.to_string (exposure fs)) " s"]))
    (Seen-cloud "deferred for cloud")
    ((Seen-behind n) (^ (Int.to_string n) " ahead in the queue"))
    (Seen-set "the target has set")
    ((Seen-refused r)
     (String.concat "" ["refused; retry in " (Int.to_string (. r retry-nights)) " nights"]))
    (Garbled "unreadable reply")))

(fn can-ask? ((s : (Ui.slot int seen))) : bool
  (match s
    ((Ui.Ready _ Seen-set) false)
    ((Ui.Loading _ _) false)
    (_ true)))

(fn view ((w : world)) : (Ui.node msg)
  (Ui.el "section"
    []
    [(if (can-ask? (. w request))
       (Ui.el "button" [(Ui.id "ask") (Ui.on-click Ask)] [(Ui.text "ask the queue")])
       (Ui.text ""))
     (Ui.el "output"
       [(Ui.id "state")]
       [(Ui.text (match (. w request)
                   (Ui.Idle "not asked")
                   ((Ui.Loading _ _) "asking")
                   ((Ui.Ready _ s) (summary s))
                   ((Ui.Failed _ _ _) "no answer")))])]))

(fn subs ((_ : world)) : (list (Ui.sub msg))
  [])

(fn program ((_ : unit)) : (Ui.program world msg)
  (Ui.make ~init:
    (lambda ((_ : unit)) (tuple {asked 0 request Ui.Idle} []))
    ~update:
    update
    ~view:
    view
    ~subs:
    subs))

(fn reply ((t : (Ui.Test.t world msg)) (id : int) (text : string)) : (Ui.Test.t world msg)
  (Ui.Test.respond t id (Outcome.Done (Ui.Test.response 200 (Req.of-string text)))))

(fn shows? ((h : string) (s : string)) : bool
  (Req.contains? (Req.of-string h) s))

(fn asked-once ((text : string)) : string
  (let ((t (reply (Ui.Test.click (Ui.Test.start (program ())) "ask") 1 text)))
    (let ((h (Ui.Test.html t))) (do (Ui.Test.stop t) h))))

(test "a set target hides the ask button"
  (let ((h (asked-once "{\"altitude_deg\":-6}")))
    (and (shows? h "the target has set") (not (shows? h "ask the queue")))))

(test "a refusal shows its retry nights and keeps the ask button"
  (let ((h (asked-once "{\"refused\":{\"why\":\"over the allocation\",\"retry_nights\":2}}")))
    (and (shows? h "refused; retry in 2 nights")
      (shows? h "ask the queue")
      (not (shows? h "frames")))))

(test "frames show their count and total exposure"
  (shows?
    (asked-once
      "[{\"filter\":\"r\",\"seconds\":90,\"airmass\":1.1},{\"filter\":\"g\",\"seconds\":45,\"airmass\":1.2}]")
    "2 frames, 135 s"))

(test "asking again replaces the queue position with the new answer"
  (let ((t0 (Ui.Test.click (Ui.Test.start (program ())) "ask")))
    (let ((t1 (reply t0 1 "{\"position\":3}")))
      (let ((t2 (Ui.Test.click t1 "ask")))
        (let ((t3 (reply t2 2 "\"cloud\"")))
          (let ((h (Ui.Test.html t3))
                (asked (. (Ui.Test.world t3) asked)))
            (do (Ui.Test.stop t3)
              (and (shows? h "deferred for cloud") (not (shows? h "ahead")) (= asked 2)))))))))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (String.concat "\n"
      ["== behind" (asked-once "{\"position\":4}") "== garbled" (asked-once "42") ""])
    (Eio.Stdenv.stdout env)))
