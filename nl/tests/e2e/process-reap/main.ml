(* e2e process-reap: 300 child waits, each after reading the child's pipes, under the runtime's own
   Nl_rt_eio.reap_watch, on eio_posix, in a process with one domain. Both pipes are read to end of input in fibers of
   our own and the status is awaited after them, which puts the main thread back into ppoll just as the child's
   SIGCHLD is sent; a SIGCHLD that lands after OCaml's last pending-signal check and before ppoll is only recorded,
   and without reap_watch nothing wakes the scheduler to run the OCaml handler, so the child stays a zombie and the
   program sleeps forever. The watchdog is the shell's timeout in module.sh: a watchdog domain inside this process
   would run the recorded handler itself and hide the hang (why the unit case cannot detect it). *)
let lost_shape m () =
  let out = Buffer.create 16 and errb = Buffer.create 16 in
  let st =
    Eio.Switch.run (fun sw ->
        let r_out, w_out = Eio.Process.pipe ~sw m and r_err, w_err = Eio.Process.pipe ~sw m in
        let child = Eio.Process.spawn ~sw m ~stdout:w_out ~stderr:w_err [ "sh"; "-c"; "echo hi; echo x >&2; exit 1" ] in
        Eio.Flow.close w_out;
        Eio.Flow.close w_err;
        Eio.Fiber.both
          (fun () -> Eio.Flow.copy r_out (Eio.Flow.buffer_sink out))
          (fun () -> Eio.Flow.copy r_err (Eio.Flow.buffer_sink errb));
        Eio.Process.await child)
  in
  (st, Buffer.contents out, Buffer.contents errb)

let () =
  Eio_posix.run (fun env ->
      let m = Eio.Stdenv.process_mgr env in
      let bad = ref 0 in
      for _ = 1 to 300 do
        if Nl_rt_eio.reap_watch (lost_shape m) <> (`Exited 1, "hi\n", "x\n") then incr bad
      done;
      Printf.printf "%d of 300 wrong\n%!" !bad;
      if !bad <> 0 then exit 1)
