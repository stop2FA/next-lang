(type net (| Up Down))

(type world
  (record (count : int (lint-allow unrefined-int "a click counter; the e2e clicks once")) (running : bool) (ticks : int)
          (who : Req.text) (hash : Req.text) (token : (option Req.text)) (n : (Ui.slot int Req.text))
          (n2 : (Ui.slot int Req.text)) (net : net)))

(type msg
  (| Inc (Tick Ui.now) (Hash Req.text) (Loaded int (Outcome.t Ui.response Ui.error))
     Load2 Load3 (Loaded2 int (Outcome.t Ui.response Ui.error)) (Online bool)))

(fn body-text ((r : Ui.response)) : (result Req.text string) (Ok (Ui.body-of r)))

(fn start ((w : world)) : (tuple world (list (Ui.fx msg)))
  (match (tuple (Url.of-string? "/n?k=1") (Url.of-string? "/"))
    ((tuple (Some u) (Some root))
     (match (Ui.load (. w n) 1 (Ui.request u) (lambda ((k : int) (o : (Outcome.t Ui.response Ui.error))) (Loaded k o)))
       ((tuple s f) (tuple {w with n s} [f (Ui.replace-url root)]))))
    (_ (tuple w [(Ui.log "a URL literal did not parse")]))))

(fn load2 ((w : world)) : (tuple world (list (Ui.fx msg)))
  (match (Url.of-string? "/n?k=2")
    ((Some u)
     (match (Ui.load (. w n2) 2 (Ui.request u) (lambda ((k : int) (o : (Outcome.t Ui.response Ui.error))) (Loaded2 k o)))
       ((tuple s f) (tuple {w with n2 s} [f]))))
    (None (tuple w [(Ui.log "a URL literal did not parse")]))))

(fn load3 ((w : world)) : (tuple world (list (Ui.fx msg)))
  (match (Url.of-string? "/n?k=3")
    ((Some u)
     (match (Ui.load (. w n2) 3 (Ui.with-timeout-ms 500 (Ui.request u))
              (lambda ((k : int) (o : (Outcome.t Ui.response Ui.error))) (Loaded2 k o)))
       ((tuple s f) (tuple {w with n2 s} [f]))))
    (None (tuple w [(Ui.log "a URL literal did not parse")]))))

(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))
  (match m
    (Inc (let ((c (+ (. w count) 1))) (tuple {w with count c running (or (. w running) (= c 1))} [])))
    ((Tick _) (let ((t (+ (. w ticks) 1))) (tuple {w with ticks t running (< t 3)} [])))
    ((Hash h) (tuple {w with hash h} []))
    ((Loaded k o) (tuple {w with n (Ui.settle (. w n) k o body-text)} []))
    (Load2 (load2 w))
    (Load3 (load3 w))
    ((Loaded2 k o) (tuple {w with n2 (Ui.settle (. w n2) k o body-text)} []))
    ((Online b) (tuple {w with net (if b Up Down)} []))))

(fn reason ((e : Ui.error)) : string
  (match e
    (Ui.Offline "Offline")
    ((Ui.Network m) (String.concat "" ["Network " m]))
    ((Ui.Lost m) (String.concat "" ["Lost " m]))
    ((Ui.Timeout ms) (String.concat "" ["Timeout " (Int.to_string ms)]))
    ((Ui.Decode m) (String.concat "" ["Decode " m]))
    ((Ui.In-doubt e) (String.concat "" ["In-doubt " (reason e)]))))

(fn status ((s : (Ui.slot int Req.text))) : string
  (match s
    (Ui.Idle "idle")
    ((Ui.Loading _ _) "loading")
    ((Ui.Ready _ _) "ready")
    ((Ui.Failed k e _) (String.concat "" ["failed " (Int.to_string k) " " (reason e)]))))

(fn body-view ((s : (Ui.slot int Req.text))) : (list (Ui.node msg))
  (match (Ui.ready? s)
    ((Some b) [(Ui.el "b" [] [(Ui.text-req b)]) (Ui.text (String.concat "" [" len " (Int.to_string (Req.length b))]))])
    (None [(Ui.text (status s))])))

(fn para ((id : string) (kids : (list (Ui.node msg)))) : (Ui.node msg) (Ui.el "p" [(Ui.id id)] kids))

(fn view ((w : world)) : (Ui.node msg)
  (Ui.el "div" []
    [(Ui.el "button" [(Ui.id "inc") (Ui.on-click Inc)] [(Ui.text "+")])
     (para "count" [(Ui.text (Int.to_string (. w count)))])
     (para "who" [(Ui.text-req (. w who))])
     (para "ticks" [(Ui.text (Int.to_string (. w ticks)))])
     (para "hash" [(Ui.text-req (. w hash))])
     (para "body" (body-view (. w n)))
     (Ui.el "button" [(Ui.id "load2") (Ui.on-click Load2)] [(Ui.text "load 2")])
     (Ui.el "button" [(Ui.id "load3") (Ui.on-click Load3)] [(Ui.text "load 3")])
     (para "err" [(Ui.text (status (. w n2)))])
     (para "online" [(Ui.text (match (. w net) (Up "online") (Down "offline")))])
     (Ui.el "form" [(Ui.attr "name" "createElement")]
       (List.concat
         [[(Ui.el "input" [(Ui.attr "name" "appendChild")] []) (Ui.el "button" [] [(Ui.text "go")])]
          (if (> (. w count) 0) [(Ui.el "span" [] [(Ui.text "clicked")])] [])]))]))

(fn subs ((w : world)) : (list (Ui.sub msg))
  (List.concat [(if (. w running) [(Ui.every 1000 (lambda ((t : Ui.now)) (Tick t)))] []) [(Ui.on-hash (lambda ((h : Req.text)) (Hash h))) (Ui.on-online (lambda ((b : bool)) (Online b)))]]))

(fn program ((w0 : world)) : (Ui.program world msg)
  (Ui.make ~init:(lambda ((_ : unit)) (start w0)) ~update:update ~view:view ~subs:subs))

(fn who-of ((q : (list (tuple Req.text Req.text)))) : Req.text
  (match q
    ([] (Req.of-string "nobody"))
    ((:: (tuple k v) rest) (if (Req.equal? k "who") v (who-of rest)))))

(fn main ((env : Ui.env)) : unit
  (let ((who (who-of (Ui.query env))) (hash (Ui.hash env)) (token (Ui.storage-get env "token")))
    (Ui.run env
      (program {count 0 running false ticks 0 who who hash hash token token n Ui.Idle n2 Ui.Idle net Up}))))
