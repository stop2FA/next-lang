(fn vias ((r : Web.request)) : string
  (String.concat "," (List.map Req.unchecked (Web.header-all r "via"))))

(fn first-via ((r : Web.request)) : string
  (match (Web.header? r "via")
    ((Some v) (Req.unchecked v))
    (None "-")))

(fn echo ((r : Web.request)) : Web.response
  (Web.text 200
    (String.concat ""
      ["target " (Req.unchecked (Web.target-of r))
       " path " (String.concat "/" (List.map Req.unchecked (Web.path-of r)))
       " via* [" (vias r) "] via? " (first-via r)])))

(fn fixture ((sw : Eio.sw) (cwd : Eio.path) (dir : string)) : Web.response
  (match (Eio.Path.open-dir? sw (Eio.Path.join cwd dir))
    (None (Web.text 200 "open-dir? None"))
    ((Some d)
     (match (Eio.Path.load? (Eio.Path.join d "hello.txt"))
       (None (Web.text 200 "open-dir? Some, no hello.txt"))
       ((Some s) (Web.text 200 (^ "open-dir? Some: " s)))))))

(fn handle ((sw : Eio.sw) (cwd : Eio.path) (ticks : (atomic int)) (r : Web.request)) : Web.response
  (match (Req.one-of? (Web.target-of r) ["/partial" "/old/" "/calm" "/site" "/missing" "/ticks"])
    ((Some "/partial") (Web.respond 206 "text/plain" "part"))
    ((Some "/old/") (Web.with-header "location" "/new/" (Web.respond 308 "" "")))
    ((Some "/calm") (Web.respond 420 "text/plain" "enhance your calm"))
    ((Some "/site") (fixture sw cwd "site"))
    ((Some "/missing") (fixture sw cwd "no-such-dir"))
    ((Some "/ticks") (Web.text 200 (^ "background ticks " (Int.to_string (Atomic.get ticks)))))
    ((Some _) (echo r))
    (None (echo r))))

(fn main ((env : Eio.env)) : unit
  (let ((ticks (Atomic.make 0)) (cwd (Eio.Stdenv.cwd env)))
    (Eio.Switch.run
      (lambda ((sw : Eio.sw))
        (do
          (Eio.Fiber.fork sw (lambda ((_ : unit)) (Atomic.incr ticks)))
          (Web.serve-stdio env (lambda ((r : Web.request)) (handle sw cwd ticks r))))))))
