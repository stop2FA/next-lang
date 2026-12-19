(type todo-item (record (item-id : int (key "id")) (item-title : Req.text (key "title")) (done : bool)) (derive to-req-json of-req-json eq))
(type reply (| (Todos (list todo-item)) (Created int) (Done int) Stale (Failed Req.text Req.text)) (derive to-req-json of-req-json eq))
(type list-params (record (cap : int (key "limit"))) (derive route-params))
(type create-params (record (title : Req.text)) (derive route-params))
(type done-params (record (id : int)) (derive route-params))
(val todo-list : (Route.t list-params reply) (Route.make Ui.Get "/todos" list-params-route-params reply-to-req-json reply-of-req-json))
(val todo-create : (Route.t create-params reply) (Route.make Ui.Post "/todos" create-params-route-params reply-to-req-json reply-of-req-json))
(val todo-done : (Route.t done-params reply) (Route.make Ui.Post "/todos/:id/done" done-params-route-params reply-to-req-json reply-of-req-json))

(type world (record (key : int) (slot : (Ui.slot int (result reply Route.failure)))))

(type msg (| Load Add (Finish int) (Got int (Outcome.t Ui.response Ui.error))))

(fn send ((w : world) (req : Ui.request)) : (tuple world (list (Ui.fx msg)))
  (let ((k (+ (. w key) 1)))
    (match (Ui.load (. w slot) k req (lambda ((n : int) (o : (Outcome.t Ui.response Ui.error))) (Got n o)))
      ((tuple s f) (tuple {key k slot s} [f])))))

(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))
  (match m
    (Load (send w (Route.fetch todo-list {cap 10})))
    (Add (send w (Route.fetch todo-create {title (Req.of-string "milk & \"honey\" ü")})))
    ((Finish n) (send w (Route.fetch todo-done {id n})))
    ((Got k o) (tuple {w with slot (Route.settle todo-list (. w slot) k o)} []))))

(fn status-line ((s : (Ui.slot int (result reply Route.failure)))) : string
  (match s
    (Ui.Idle "")
    ((Ui.Loading _ _) "loading")
    ((Ui.Ready _ (Ok (Todos ts))) (String.concat "" [(Int.to_string (List.length ts)) " todos"]))
    ((Ui.Ready _ (Ok (Created n))) (String.concat "" ["created " (Int.to_string n)]))
    ((Ui.Ready _ (Ok (Done n))) (String.concat "" ["done " (Int.to_string n)]))
    ((Ui.Ready _ (Ok Stale)) "already done")
    ((Ui.Ready _ (Ok (Failed _ _))) "refused")
    ((Ui.Ready _ (Error (Route.Bad-params m))) (String.concat "" ["bad parameters: " (Req.unchecked m)]))
    ((Ui.Ready _ (Error Route.No-route)) "no such route")
    ((Ui.Ready _ (Error Route.Method-not-allowed)) "method not allowed")
    ((Ui.Ready _ (Error Route.Server-error)) "server error")
    ((Ui.Ready _ (Error (Route.Decode _))) "unreadable reply")
    ((Ui.Failed _ _ _) "could not load")))

(fn view ((w : world)) : (Ui.node msg)
  (Ui.el "div" []
    [(Ui.el "button" [(Ui.id "add") (Ui.on-click Add)] [(Ui.text "add")])
     (Ui.el "button" [(Ui.id "finish") (Ui.on-click (Finish 1))] [(Ui.text "finish 1")])
     (Ui.el "p" [(Ui.id "status")] [(Ui.text (status-line (. w slot)))])]))

(fn subs ((_ : world)) : (list (Ui.sub msg)) [])

(fn program ((_ : unit)) : (Ui.program world msg)
  (Ui.make ~init:(lambda ((_ : unit)) (send {key 0 slot Ui.Idle} (Route.fetch todo-list {cap 10}))) ~update:update ~view:view ~subs:subs))

(fn main ((env : Ui.env)) : unit (Ui.run env (program ())))
