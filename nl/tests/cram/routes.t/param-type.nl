(type reply (| (Done int) Stale) (derive to-req-json of-req-json))
(type find-params (record (tags : (list Req.text)) (note : (option Req.text))) (derive route-params))
(val by-tag : (Route.t find-params reply) (Route.make Ui.Post "/find/:tags" find-params-route-params reply-to-req-json reply-of-req-json))
(val find : (Route.t find-params reply) (Route.make Ui.Get "/find" find-params-route-params reply-to-req-json reply-of-req-json))
