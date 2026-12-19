(import Sys (ocaml "nli/sys.nli"))

(type todo-item
  (record (item-id : int (key "id")) (item-title : Req.text (key "title")) (done : bool))
  (derive to-req-json of-req-json eq))

(type reply
  (| (Todos (list todo-item)) (Created int) (Done int) Stale (Failed Req.text Req.text))
  (derive to-req-json of-req-json eq))

(type list-params
  (record (cap : int (key "limit")))
  (derive route-params))

(type create-params
  (record (title : Req.text))
  (derive route-params))

(type done-params
  (record (id : int))
  (derive route-params))

(val todo-list : (Route.t list-params reply)
  (Route.make Ui.Get "/todos" list-params-route-params reply-to-req-json reply-of-req-json))

(val todo-create : (Route.t create-params reply)
  (Route.make Ui.Post "/todos" create-params-route-params reply-to-req-json reply-of-req-json))

(val todo-done : (Route.t done-params reply)
  (Route.make Ui.Post
    "/todos/:id/done"
    done-params-route-params
    reply-to-req-json
    reply-of-req-json))

(type store
  (record (next : int) (items : (list todo-item))))

(fn failed ((field : string) (why : string)) : reply
  (Failed (Req.of-string field) (Req.of-string why)))

(fn list-todos ((db : (mutex store)) (p : list-params)) : reply
  (if (< (. p cap) 0)
    (failed "limit" "is negative")
    (Mutex.with_lock db (lambda ((s : store)) (Todos (List.take (. p cap) (. s items)))))))

(fn create ((db : (mutex store)) (p : create-params)) : reply
  (if (= (Req.length (. p title)) 0)
    (failed "title" "is empty")
    (Mutex.swap_lock db
      (lambda ((s : store))
        (let ((n (+ (. s next) 1)))
          (tuple
            {next n items (List.append (. s items) [{item-id n item-title (. p title) done false}])}
            (Created n)))))))

(fn mark ((n : int) (t : todo-item)) : todo-item
  (if (= (. t item-id) n) {t with done true} t))

(fn finish ((db : (mutex store)) (p : done-params)) : reply
  (Mutex.swap_lock db
    (lambda ((s : store))
      (match (List.find? (lambda ((t : todo-item)) (= (. t item-id) (. p id))) (. s items))
        (None (tuple s (failed "id" "no such todo")))
        ((Some t)
         (if (. t done)
           (tuple s Stale)
           (tuple {s with items (List.map (lambda ((t : todo-item)) (mark (. p id) t)) (. s items))}
             (Done (. p id)))))))))

(fn handler ((db : (mutex store))) : (result (-> Web.request Web.response) Route.conflict)
  (Route.dispatch
    [(Route.arm todo-list (lambda ((_ : Web.request) (p : list-params)) (list-todos db p)))
     (Route.arm todo-create (lambda ((_ : Web.request) (p : create-params)) (create db p)))
     (Route.arm todo-done (lambda ((_ : Web.request) (p : done-params)) (finish db p)))]))

(fn say ((env : Eio.env) (line : string)) : unit
  (Eio.Flow.copy_string (^ line "\n") (Eio.Stdenv.stdout env)))

(fn main ((env : Eio.env)) : unit
  (let ((db (Mutex.new (lambda ((_ : unit)) {next 0 items []}))))
    (match (handler db)
      ((Error (Route.Same-shape a b))
       (say env (String.concat " " ["routes" a "and" b "have one shape"])))
      ((Ok routes)
       (let ((site (Web.by-host [(tuple "localhost" routes)] routes)))
         (match (Array.to_list Sys.argv)
           ([_ "--stdio"] (Web.serve-stdio env site))
           ([_ port]
            (match (Int.of_string? port)
              ((Some p) (Web.serve env ~host: "127.0.0.1" ~port: p site))
              (None (say env "usage: routes-todo --stdio | routes-todo PORT"))))
           (_ (say env "usage: routes-todo --stdio | routes-todo PORT"))))))))

(type world
  (record (key : int) (slot : (Ui.slot int (result reply Route.failure)))))

(type msg
  (| Load (Add Req.text) (Finish int) (Got int (Outcome.t Ui.response Ui.error))))

(fn send ((w : world) (req : Ui.request)) : (tuple world (list (Ui.fx msg)))
  (let ((k (+ (. w key) 1)))
    (match
      (Ui.load (. w slot)
        k
        req
        (lambda ((n : int) (o : (Outcome.t Ui.response Ui.error))) (Got n o)))
      ((tuple s f) (tuple {key k slot s} [f])))))

(fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))
  (match m
    (Load (send w (Route.fetch todo-list {cap 10})))
    ((Add t) (send w (Route.fetch todo-create {title t})))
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
    ((Ui.Ready _ (Error (Route.Bad-params _))) "bad parameters")
    ((Ui.Ready _ (Error Route.No-route)) "no such route")
    ((Ui.Ready _ (Error Route.Method-not-allowed)) "method not allowed")
    ((Ui.Ready _ (Error Route.Server-error)) "server error")
    ((Ui.Ready _ (Error (Route.Decode _))) "unreadable reply")
    ((Ui.Failed _ _ _) "could not load")))

(fn titles ((s : (Ui.slot int (result reply Route.failure)))) : (list (Ui.node msg))
  (match s
    ((Ui.Ready _ (Ok (Todos ts)))
     (List.map (lambda ((t : todo-item)) (Ui.el "li" [] [(Ui.text-req (. t item-title))])) ts))
    ((Ui.Ready _ (Ok (Created _))) [])
    ((Ui.Ready _ (Ok (Done _))) [])
    ((Ui.Ready _ (Ok Stale)) [])
    ((Ui.Ready _ (Ok (Failed _ _))) [])
    ((Ui.Ready _ (Error _)) [])
    (Ui.Idle [])
    ((Ui.Loading _ _) [])
    ((Ui.Failed _ _ _) [])))

(fn view ((w : world)) : (Ui.node msg)
  (Ui.el "div"
    []
    [(Ui.el "button" [(Ui.id "load") (Ui.on-click Load)] [(Ui.text "load")])
     (Ui.el "button" [(Ui.id "finish") (Ui.on-click (Finish 1))] [(Ui.text "finish 1")])
     (Ui.el "p" [(Ui.id "status")] [(Ui.text (status-line (. w slot)))])
     (Ui.el "ul" [(Ui.id "todos")] (titles (. w slot)))]))

(fn subs ((_ : world)) : (list (Ui.sub msg))
  [])

(fn program ((_ : unit)) : (Ui.program world msg)
  (Ui.make ~init:
    (lambda ((_ : unit)) (tuple {key 0 slot Ui.Idle} []))
    ~update:
    update
    ~view:
    view
    ~subs:
    subs))

(fn has? ((hay : string) (needle : string)) : bool
  (Req.contains? (Req.of-string hay) needle))

(fn sent? ((got : (option Req.text)) (want : string)) : bool
  (match got
    ((Some r) (Req.equal? r want))
    (None false)))

(fn answer ((t : (Ui.Test.t world msg)) (id : int) (status : int) (text : string)) :
  (Ui.Test.t world msg)
  (Ui.Test.respond t id (Outcome.Done (Ui.Test.response status (Req.of-string text)))))

(test "fetch: the list route is a GET with its query"
  (let ((t (Ui.Test.click (Ui.Test.start (program ())) "load")))
    (let ((ok (sent? (Ui.Test.request-text t 1) "GET /todos?limit=10"))) (do (Ui.Test.stop t) ok))))

(test "fetch: the done route puts the id in the path and sends a JSON body"
  (let ((t (Ui.Test.click (Ui.Test.start (program ())) "finish")))
    (let
      ((ok
         (sent? (Ui.Test.request-text t 1)
           "POST /todos/1/done\nContent-Type: application/json\n\n{}")))
      (do (Ui.Test.stop t) ok))))

(test "fetch: the create route writes its text as a JSON string"
  (let ((t (Ui.Test.send (Ui.Test.start (program ())) (Add (Req.of-string "milk & \"honey\"")))))
    (let
      ((ok
         (sent? (Ui.Test.request-text t 1)
           "POST /todos\nContent-Type: application/json\n\n{\"title\":\"milk & \\\"honey\\\"\"}")))
      (do (Ui.Test.stop t) ok))))

(test "settle: a 200 reply is the reply, a Route-error body is its failure"
  (let
    ((t0
       (answer (Ui.Test.click (Ui.Test.start (program ())) "load")
         1
         200
         "[\"Todos\",[{\"id\":1,\"title\":\"milk\",\"done\":false}]]")))
    (let ((h0 (Ui.Test.html t0)))
      (let
        ((t1
           (answer (Ui.Test.click t0 "load")
             2
             405
             "[\"Route-error\",\"method-not-allowed\",\"method not allowed\"]")))
        (let ((h1 (Ui.Test.html t1)))
          (do (Ui.Test.stop t1)
            (and (has? h0 "1 todos") (has? h0 "<li>milk</li>") (has? h1 "method not allowed"))))))))

(fn round-trip? ((r : reply)) : bool
  (match (Route.decode todo-list (Req.json-out-text (reply-to-req-json r)))
    ((Ok back) (= back r))
    ((Error _) false)))

(test "decode: every reply arm comes back"
  (and (round-trip? (Todos [{item-id 1 item-title (Req.of-string "a/b ü") done true}]))
    (round-trip? (Created 7))
    (round-trip? (Done 7))
    (round-trip? Stale)
    (round-trip? (Failed (Req.of-string "id") (Req.of-string "no such todo")))))

(fn failure-of ((body : string)) : string
  (match (Route.decode todo-done (Req.of-string body))
    ((Ok _) "ok")
    ((Error (Route.Bad-params m)) (if (Req.equal? m "id: expected int") "bad-params" "bad-params?"))
    ((Error Route.No-route) "no-route")
    ((Error Route.Method-not-allowed) "method-not-allowed")
    ((Error Route.Server-error) "server-error")
    ((Error (Route.Decode _)) "decode")))

(test "decode: the five failure shapes"
  (and (= (failure-of "[\"Route-error\",\"bad-params\",\"id: expected int\"]") "bad-params")
    (= (failure-of "[\"Route-error\",\"no-route\",\"no route\"]") "no-route")
    (= (failure-of "[\"Route-error\",\"method-not-allowed\",\"method not allowed\"]")
      "method-not-allowed")
    (= (failure-of "[\"Route-error\",\"server-error\",\"x\"]") "server-error")
    (= (failure-of "<html>oops</html>") "decode")
    (= (failure-of "[\"Nope\"]") "decode")))
