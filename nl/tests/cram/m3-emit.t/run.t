Emission of property and test-io (11 §1.1, 05 §1-2). Properties register a QCheck2 generator, a
counterexample printer and the predicate; several arguments nest right as pairs.

  $ nl emit --format text property.nl
  type point = { x : int; y : int }
  
  let gen_point : point QCheck2.Gen.t =
    QCheck2.Gen.map
      (fun p__1 ->
        let x0__1, x1__1 = p__1 in
        { x = x0__1; y = x1__1 })
      (QCheck2.Gen.pair QCheck2.Gen.int QCheck2.Gen.int)
  
  let point_to_sexp (v__2 : point) : Sexplib0.Sexp.t =
    Sexplib0.Sexp.List
      [
        Sexplib0.Sexp.List
          [ Sexplib0.Sexp.Atom "x"; Sexplib0.Sexp.Atom (Int.to_string v__2.x) ];
        Sexplib0.Sexp.List
          [ Sexplib0.Sexp.Atom "y"; Sexplib0.Sexp.Atom (Int.to_string v__2.y) ];
      ]
  
  let point_of_sexp (j__3 : Sexplib0.Sexp.t) :
      (point, [ `Sexp_error of string ]) result =
    match j__3 with
    | Sexplib0.Sexp.List kvs__3 ->
        Result.bind
          (match Nl_rt.Sexp_dec.field "x" kvs__3 with
          | Some j_x__3 -> begin
              match j_x__3 with
              | Sexplib0.Sexp.Atom s__3 -> begin
                  match int_of_string_opt s__3 with
                  | Some n__3 -> Ok n__3
                  | None -> Error (`Sexp_error "expected int")
                end
              | _ -> Error (`Sexp_error "expected int")
            end
          | None -> Error (`Sexp_error "point: missing field x"))
          (fun f_x__3 ->
            Result.bind
              (match Nl_rt.Sexp_dec.field "y" kvs__3 with
              | Some j_y__3 -> begin
                  match j_y__3 with
                  | Sexplib0.Sexp.Atom s__3 -> begin
                      match int_of_string_opt s__3 with
                      | Some n__3 -> Ok n__3
                      | None -> Error (`Sexp_error "expected int")
                    end
                  | _ -> Error (`Sexp_error "expected int")
                end
              | None -> Error (`Sexp_error "point: missing field y"))
              (fun f_y__3 -> Ok { x = f_x__3; y = f_y__3 }))
    | _ -> Error (`Sexp_error "point: expected list")
  
  let () =
    Nl_rt.Test.add_property "small ints are non-negative" QCheck2.Gen.nat_small
      (fun n -> Nl_rt.Sexp_of.int n)
      (fun n -> n >= 0)
  
  let () =
    Nl_rt.Test.add_property "three arguments"
      (QCheck2.Gen.pair QCheck2.Gen.nat_small
         (QCheck2.Gen.pair QCheck2.Gen.bool gen_point))
      (fun (a, (b, p)) ->
        Nl_rt.Sexp_of.tuple
          [ Nl_rt.Sexp_of.int a; Nl_rt.Sexp_of.bool b; point_to_sexp p ])
      (fun (a, (b, p)) -> b || a + p.x >= 0)

test-io runs its body under Eio_main.run

  $ nl emit --format text test-io.nl
  let () =
    Nl_rt.Test.add_unit "stdout is reachable" (fun () ->
        Eio_main.run (fun env ->
            (fun env ->
              begin
                Nl_rt_eio.copy_string "" (Nl_rt_eio.stdout env);
                true
              end)
              env))

and implies the eio_main library

  $ nl emit --out out test-io.nl > /dev/null
  $ cat out/src/dune
  (library
   (name test_io)
   (libraries eio_main nl_rt nl_rt.eio))
