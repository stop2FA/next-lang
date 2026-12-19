(type reply (| (Done int) Stale) (derive to-req-json of-req-json))
(type done-params (record (id : int) (note : (option Req.text))) (derive route-params))
(val todo-done : (Route.t done-params reply) (Route.make Ui.Post "/todos/:id/done" done-params-route-params reply-to-req-json reply-of-req-json))
