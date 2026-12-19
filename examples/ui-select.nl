(type status
  (| Open Held Closed))

(type world
  (record (status : (option status)) (note : string)))

(type msg
  (| (Pick Req.text) (Save Ui.form) Clear))

(fn status-value ((s : status)) : string
  (match s
    (Open "open")
    (Held "held")
    (Closed "closed")))

(fn status-of ((v : Req.text)) : (option status)
  (if (Req.equal? v "open")
    (Some Open)
    (if (Req.equal? v "held") (Some Held) (if (Req.equal? v "closed") (Some Closed) None))))

(fn statuses ((_ : unit)) : (list (tuple string string))
  [(tuple (status-value Open) "Open")
   (tuple (status-value Held) "On hold")
   (tuple (status-value Closed) "Closed")])

(fn save ((w : world) (f : Ui.form)) : world
  (match (Ui.field? f "status")
    (None {w with note "choose a status"})
    ((Some v)
     (match (status-of v)
       ((Some s) {status (Some s) note (String.concat "" ["saved " (status-value s)])})
       (None {w with note "unknown status"})))))

(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))
  (match m
    ((Pick v)
     (match (status-of v)
       ((Some s) (tuple {w with status (Some s)} []))
       (None (tuple w []))))
    ((Save f) (tuple (save w f) []))
    (Clear (tuple {status None note ""} []))))

(fn view ((w : world)) : (Ui.node msg)
  (Ui.el "div"
    []
    [(Ui.el "form"
       [(Ui.id "edit") (Ui.on-submit (lambda ((f : Ui.form)) (Save f)))]
       [(Ui.select
          [(Ui.id "status")
           (Ui.attr "name" "status")
           (Ui.on-change (lambda ((v : Req.text)) (Pick v)))]
          "choose a status"
          (statuses ())
          (Option.map status-value (. w status)))
        (Ui.el "button" [] [(Ui.text "save")])])
     (Ui.el "button" [(Ui.id "clear") (Ui.on-click Clear)] [(Ui.text "clear")])
     (Ui.el "p" [(Ui.id "note")] [(Ui.text (. w note))])]))

(fn subs ((_ : world)) : (list (Ui.sub msg))
  [])

(fn program ((stored : (option status))) : (Ui.program world msg)
  (Ui.make ~init:
    (lambda ((_ : unit)) (tuple {status stored note ""} []))
    ~update:
    update
    ~view:
    view
    ~subs:
    subs))

(type page
  (record (rev : int)
    (watch : (Ui.slot int unit))
    (ticket : (Ui.slot int Req.text))
    (archived : bool)))

(type page-msg
  (| (Changed int (Outcome.t Ui.response Ui.error))
    (Loaded int (Outcome.t Ui.response Ui.error))
    Archive))

(fn rev-request ((path : string) (rev : int)) : (option Ui.request)
  (match (Url.of-string? path)
    ((Some u) (Some (Ui.request (Url.with-param u "rev" (Int.to_string rev)))))
    (None None)))

(fn any-answer ((_ : Ui.response)) : (result unit string)
  (Ok ()))

(fn ticket-body ((r : Ui.response)) : (result Req.text string)
  (Ok (Ui.body-of r)))

(fn answered? ((s : (Ui.slot int unit))) : bool
  (match s
    (Ui.Idle false)
    ((Ui.Loading _ _) false)
    ((Ui.Ready _ _) true)
    ((Ui.Failed _ _ _) false)))

(fn page-update ((p : page) (m : page-msg)) : (tuple page (list (Ui.fx page-msg)))
  (match m
    ((Changed k o)
     (let ((w (Ui.settle (. p watch) k o any-answer)))
       (match (if (answered? w) (rev-request "/api/ticket" (+ k 1)) None)
         ((Some req)
          (match
            (Ui.load (. p ticket)
              (+ k 1)
              req
              (lambda ((n : int) (r : (Outcome.t Ui.response Ui.error))) (Loaded n r)))
            ((tuple s f) (tuple {p with watch w ticket s rev (+ k 1)} [f]))))
         (None (tuple {p with watch w} [])))))
    ((Loaded k o) (tuple {p with ticket (Ui.settle (. p ticket) k o ticket-body)} []))
    (Archive (tuple {p with archived true} []))))

(fn page-view ((p : page)) : (Ui.node page-msg)
  (Ui.el "div"
    []
    [(if (Ui.loading? (. p ticket))
       (Ui.el "span" [(Ui.id "archive") (Ui.class "spinner")] [(Ui.text "reloading")])
       (Ui.el "button" [(Ui.id "archive") (Ui.on-click Archive)] [(Ui.text "archive")]))
     (Ui.el "p" [(Ui.id "state")] [(Ui.text (if (. p archived) "archived" "open"))])]))

(fn page-subs ((_ : page)) : (list (Ui.sub page-msg))
  [])

(fn page-init ((rev : int)) : (tuple page (list (Ui.fx page-msg)))
  (let ((p {rev rev watch Ui.Idle ticket Ui.Idle archived false}))
    (match (rev-request "/api/ticket/changes" rev)
      ((Some req)
       (match
         (Ui.load (. p watch)
           rev
           req
           (lambda ((n : int) (r : (Outcome.t Ui.response Ui.error))) (Changed n r)))
         ((tuple s f) (tuple {p with watch s} [f]))))
      (None (tuple p [])))))

(fn page-program ((rev : int)) : (Ui.program page page-msg)
  (Ui.make ~init:
    (lambda ((_ : unit)) (page-init rev))
    ~update:
    page-update
    ~view:
    page-view
    ~subs:
    page-subs))

(fn has? ((hay : string) (needle : string)) : bool
  (Req.contains? (Req.of-string hay) needle))

(test "edit shows the stored status, not the first option"
  (let ((t0 (Ui.Test.start (program (Some Held)))))
    (let ((h (Ui.Test.html t0)))
      (do (Ui.Test.stop t0)
        (and (has? h "<option value=\"held\" selected>On hold</option>")
          (has? h "<option value=\"open\">Open</option>")
          (has? h "<option value=\"\" disabled>choose a status</option>"))))))

(test "no stored status shows the placeholder and submit is refused"
  (let ((t0 (Ui.Test.start (program None))))
    (let ((h0 (Ui.Test.html t0)))
      (let ((t1 (Ui.Test.submit t0 "edit" [(tuple "status" (Req.of-string ""))])))
        (let ((refused (. (Ui.Test.world t1) note)))
          (let ((t2 (Ui.Test.select t1 "status" "closed")))
            (let ((t3 (Ui.Test.submit t2 "edit" [(tuple "status" (Req.of-string "closed"))])))
              (let ((w (Ui.Test.world t3))
                    (h (Ui.Test.html t3)))
                (do (Ui.Test.stop t3)
                  (and (has? h0 "<option value=\"\" selected disabled>choose a status</option>")
                    (= refused "choose a status")
                    (= (. w note) "saved closed")
                    (has? h "<option value=\"closed\" selected>Closed</option>")))))))))))

(test "a button replaced by a spinner between press and release does not fire"
  (let ((t0 (Ui.Test.start (page-program 1))))
    (let ((t1 (Ui.Test.press t0 "archive")))
      (let
        ((t2 (Ui.Test.respond t1 1 (Outcome.Done (Ui.Test.response 200 (Req.of-string "rev 2"))))))
        (let ((h (Ui.Test.html t2)))
          (let ((t3 (Ui.Test.release t2 "archive")))
            (let ((replaced (. (Ui.Test.world t3) archived))
                  (log (Ui.Test.log t3)))
              (do (Ui.Test.stop t3)
                (let ((u0 (Ui.Test.start (page-program 1))))
                  (let ((u1 (Ui.Test.release (Ui.Test.press u0 "archive") "archive")))
                    (let ((kept (. (Ui.Test.world u1) archived)))
                      (do (Ui.Test.stop u1)
                        (and (has? h "<span id=\"archive\" class=\"spinner\">reloading</span>")
                          (not replaced)
                          (List.mem "release #archive: pressed node replaced; no handler" log)
                          kept)))))))))))))

(fn main ((env : Eio.env)) : unit
  (let ((t0 (Ui.Test.start (program (Some Held)))))
    (let ((h0 (Ui.Test.html t0)))
      (let ((t1 (Ui.Test.click t0 "clear")))
        (let ((t2 (Ui.Test.submit t1 "edit" [(tuple "status" (Req.of-string ""))])))
          (let ((t3 (Ui.Test.select t2 "status" "open")))
            (let ((t4 (Ui.Test.submit t3 "edit" [(tuple "status" (Req.of-string "open"))])))
              (let
                ((out
                   (String.concat "\n"
                     (List.concat
                       [["== stored" h0 "== after" (Ui.Test.html t4) "== log"]
                        (Ui.Test.log t4)
                        [""]]))))
                (do (Ui.Test.stop t4) (Eio.Flow.copy_string out (Eio.Stdenv.stdout env)))))))))))
