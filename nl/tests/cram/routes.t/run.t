Routes: a route is a val bound to Route.make with a literal pattern; the route pass checks the pattern
against the params record and the method. routes-todo.nl is a byte copy of examples/routes-todo.nl, which
test_examples.ml checks.

The example checks clean, and nl scope counts its routes:

  $ nl check --format text routes-todo.nl
  0 errors, 0 warnings (trust: 4 nli_refined)

  $ nl scope --format text routes-todo.nl
  files: routes-todo.nl
  target: ocaml
  imports.modules nli/sys.nli
  imports.items: 1
  imports.target_bound.ocaml Route.arm
  imports.target_bound.ocaml Route.dispatch
  imports.target_bound.ocaml Ui.Test.click
  imports.target_bound.ocaml Ui.Test.html
  imports.target_bound.ocaml Ui.Test.request-text
  imports.target_bound.ocaml Ui.Test.respond
  imports.target_bound.ocaml Ui.Test.response
  imports.target_bound.ocaml Ui.Test.send
  imports.target_bound.ocaml Ui.Test.start
  imports.target_bound.ocaml Ui.Test.stop
  imports.target_bound.ocaml Web.by-host
  imports.target_bound.ocaml Web.serve
  imports.target_bound.ocaml Web.serve-stdio
  network.Ui.load: 1
  network.Web.serve: 1
  network.Web.serve-stdio: 1
  routes.names routes-todo.nl:todo-create
  routes.names routes-todo.nl:todo-done
  routes.names routes-todo.nl:todo-list
  routes.methods.Get: 1
  routes.methods.Post: 2
  state.makers.Mutex.new: 1
  state.locks: 3
  trust.nli_refined: 4
  tests.test: 6
  tests.fns: 20

The pattern is a string literal:

  $ nl check --format text non-literal.nl
  non-literal.nl:4:66 error route/non-literal: the route pattern must be a string literal: `Route.make` reads it at compile time
  1 errors, 0 warnings
  [1]

A malformed pattern:

  $ nl check --format text bad-pattern.nl
  bad-pattern.nl:3:66 error route/bad-pattern: `:id` appears twice
  bad-pattern.nl:4:65 error route/bad-pattern: a pattern has no empty segment (// or a trailing /)
  2 errors, 0 warnings
  [1]

A :param that names no field of the params record:

  $ nl check --format text mismatch.nl
  mismatch.nl:3:66 error route/param-mismatch: `:todo-id` is not a field of `done-params` (its fields: id)
  1 errors, 0 warnings
  [1]

A list field in the path, and a body-only JSON field on a Get route:

  $ nl check --format text param-type.nl
  param-type.nl:3:63 error route/param-type: field `tags` of `find-params` is in the path: a segment is one int, bool, Req.text, Date.t or enum value
  param-type.nl:4:60 error route/param-type: field `note` of `find-params` is a JSON body value: a `Get` route takes path and query values only
  2 errors, 0 warnings
  [1]

The expansion: the derived params codec (a body-only JSON field included) and the reply codecs beside the route:

  $ nl expand --format text --derive expand.nl
  (type reply
    (| (Done int) Stale)
    (derive to-req-json of-req-json))
  
  (fn reply-to-req-json ((v#1 : reply)) : Req.json-out
    (match v#1
      ((Done x0#1) (Req.json-array [(Req.json-string "Done") (Req.json-int x0#1)]))
      (Stale (Req.json-array [(Req.json-string "Stale")]))))
  
  (fn reply-of-req-json ((j#2 : Req.json)) : (result reply (| (Json_error string)))
    (match (Req.view-json j#2)
      ((Req.List items#2)
       (match items#2
         ([] (Error (Json_error "reply: expected constructor")))
         ((:: tag#2 args#2)
          (match (Req.view-json tag#2)
            ((Req.String s#2)
             (match (Req.one-of? s#2 ["Done" "Stale"])
               ((Some "Done")
                (match args#2
                  ([a0#2]
                   (let?
                     ((x0#2 (match (Req.view-json a0#2)
                              ((Req.Int n#2) (Ok n#2))
                              (_ (Error (Json_error "expected int"))))))
                     (Ok (Done x0#2))))
                  (_ (Error (Json_error "reply: wrong number of arguments for Done")))))
               ((Some "Stale")
                (match args#2
                  ([] (Ok Stale))
                  (_ (Error (Json_error "reply: wrong number of arguments for Stale")))))
               (_ (Error (Json_error "reply: unknown constructor")))))
            (_ (Error (Json_error "reply: expected constructor")))))))
      (_ (Error (Json_error "reply: expected constructor")))))
  
  (type done-params
    (record (id : int) (note : (option Req.text)))
    (derive route-params))
  
  (val done-params-route-params : (Route.params done-params)
    (Route.make-params [(Route.field "id" "id" Route.int-param) (Route.json-field "note" "note")]
      (lambda ((v#3 : done-params))
        [(tuple "id" (Route.put Route.int-param (. v#3 id)))
         (tuple "note"
           [(Req.json-out-text
              ((lambda ((x#3 : (option Req.text)))
                 (match x#3
                   (None Req.json-null)
                   ((Some y#3) (Req.json-text y#3))))
               (. v#3 note)))])])
      (lambda ((get#3 : (-> string (list Req.text))))
        (let? ((x-id#3 (Route.one Route.int-param "id" (get#3 "id")))
               (x-note#3
                 (Route.one-json
                   (lambda ((j#3 : Req.json))
                     (match (Req.view-json j#3)
                       (Req.Null (Ok None))
                       (_
                         (let?
                           ((y#3 (match (Req.view-json j#3)
                                   ((Req.String s#3) (Ok s#3))
                                   (_ (Error (Json_error "expected string"))))))
                           (Ok (Some y#3))))))
                   "note"
                   (get#3 "note"))))
          (Ok {id x-id#3 note x-note#3})))))
  
  (val todo-done : (Route.t done-params reply)
    (Route.make Ui.Post
      "/todos/:id/done"
      done-params-route-params
      reply-to-req-json
      reply-of-req-json))
