(type status (| Open Held Closed))

(type world (record (status : (option status)) (note : string)))

(type msg (| (Pick Req.text) (Save Ui.form) Clear))

(fn status-value ((s : status)) : string (match s (Open "open") (Held "held") (Closed "closed")))

(fn status-of ((v : Req.text)) : (option status)
  (if (Req.equal? v "open") (Some Open)
    (if (Req.equal? v "held") (Some Held)
      (if (Req.equal? v "closed") (Some Closed) None))))

(fn statuses ((_ : unit)) : (list (tuple string string))
  [(tuple (status-value Open) "Open") (tuple (status-value Held) "On hold") (tuple (status-value Closed) "Closed")])

(fn save ((w : world) (f : Ui.form)) : world
  (match (Ui.field? f "status")
    (None {w with note "choose a status"})
    ((Some v)
     (match (status-of v)
       ((Some s) {status (Some s) note (String.concat "" ["saved " (status-value s)])})
       (None {w with note "unknown status"})))))

(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))
  (match m
    ((Pick v) (match (status-of v) ((Some s) (tuple {w with status (Some s)} [])) (None (tuple w []))))
    ((Save f) (tuple (save w f) []))
    (Clear (tuple {status None note ""} []))))

(fn view ((w : world)) : (Ui.node msg)
  (Ui.el "div" []
    [(Ui.el "form" [(Ui.id "edit") (Ui.on-submit (lambda ((f : Ui.form)) (Save f)))]
       [(Ui.select [(Ui.id "status") (Ui.attr "name" "status") (Ui.on-change (lambda ((v : Req.text)) (Pick v)))]
          "choose a status" (statuses ()) (Option.map status-value (. w status)))
        (Ui.el "button" [] [(Ui.text "save")])])
     (Ui.el "button" [(Ui.id "clear") (Ui.on-click Clear)] [(Ui.text "clear")])
     (Ui.el "p" [(Ui.id "note")] [(Ui.text (. w note))])]))

(fn subs ((_ : world)) : (list (Ui.sub msg)) [])

(fn program ((stored : (option status))) : (Ui.program world msg)
  (Ui.make ~init:(lambda ((_ : unit)) (tuple {status stored note ""} [])) ~update:update ~view:view ~subs:subs))

(fn main ((env : Ui.env)) : unit (Ui.run env (program (Some Held))))
