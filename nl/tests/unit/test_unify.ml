open Nl.Ty

let init () =
  Run.register "unify: basic and occurs" (fun () ->
      let a = fresh_var 1 in
      Nl.Unify.unify a int_;
      Run.eq (to_string (repr a)) "int";
      let b = fresh_var 1 in
      try
        Nl.Unify.unify b (list_ b);
        failwith "no"
      with Nl.Unify.Occurs _ -> ());
  Run.register "unify: arrows and mismatch order" (fun () ->
      try
        Nl.Unify.unify (arrows [ int_ ] bool_) (arrows [ int_ ] string_);
        failwith "no"
      with Nl.Unify.Mismatch (e, a) ->
        Run.eq (to_string e) "bool";
        Run.eq (to_string a) "string");
  (* labels in arrows: equal labels unify, different labels or kinds do not *)
  Run.register "unify: labelled arrows" (fun () ->
      let a = larrows [ (Labelled "x", int_); (Optional "y", int_) ] int_ in
      let b = larrows [ (Labelled "x", int_); (Optional "y", int_) ] int_ in
      Nl.Unify.unify a b;
      let c = larrows [ (Labelled "x", int_); (Labelled "y", int_) ] int_ in
      Run.fails (fun () -> Nl.Unify.unify a c);
      let d = arrows [ int_; int_ ] int_ in
      Run.fails (fun () -> Nl.Unify.unify a d);
      Run.eq ~show:string_of_bool (labels_differ_only a d) true;
      Run.eq ~show:string_of_bool (labels_differ_only a (arrows [ int_ ] int_)) false);
  Run.register "unify: open rows grow by union" (fun () ->
      let r1 = TRow { tags = [ ("A", None) ]; rest = RVar (ref (RUnbound (1, 1))) } in
      let r2 = TRow { tags = [ ("B", Some int_) ]; rest = RVar (ref (RUnbound (2, 1))) } in
      Nl.Unify.unify r1 r2;
      Run.eq (to_string (repr r1)) "(| A (B int) ..)";
      Run.eq (to_string (repr r2)) "(| A (B int) ..)";
      match (r1, r2) with
      | TRow x, TRow y -> (
          match ((repr_row x).rest, (repr_row y).rest) with
          | RVar a, RVar b -> Run.eq (a == b) true
          | _ -> failwith "tails not open")
      | _ -> failwith "shape");
  Run.register "unify: closed row rejects new tag" (fun () ->
      let r1 = TRow { tags = [ ("A", None) ]; rest = Closed } in
      let r2 = TRow { tags = [ ("B", None) ]; rest = RVar (ref (RUnbound (3, 1))) } in
      Run.fails (fun () -> Nl.Unify.unify r1 r2));
  Run.register "unify: payload mismatch" (fun () ->
      let r1 = TRow { tags = [ ("A", Some int_) ]; rest = Closed } in
      let r2 = TRow { tags = [ ("A", Some string_) ]; rest = Closed } in
      try
        Nl.Unify.unify r1 r2;
        failwith "no"
      with Nl.Unify.Row_payload_mismatch ("A", _, _) -> ());
  Run.register "unify: subsumes" (fun () ->
      let sub = { tags = [ ("A", None) ]; rest = Closed }
      and sup = { tags = [ ("A", None); ("B", Some int_) ]; rest = Closed } in
      Run.eq (Nl.Unify.subsumes_row ~sub ~sup) true;
      Run.eq (Nl.Unify.subsumes_row ~sub:sup ~sup:sub) false);
  Run.register "ty: generalize and print" (fun () ->
      let a = fresh_var 2 in
      let s = generalize 1 (arrows [ a ] (list_ a)) in
      Run.eq (List.length s.vars) 1;
      Run.eq (to_string (instantiate 1 s)) "(-> a (list a))";
      Run.eq
        (to_string (result_ int_ (TRow { tags = [ ("NotFound", None); ("Invalid", Some string_) ]; rest = Closed })))
        "(result int (| (Invalid string) NotFound))");
  Run.register "ty: generalize skips vars at or below the level" (fun () ->
      let outer = fresh_var 1 and inner = fresh_var 2 in
      let s = generalize 1 (arrows [ outer ] inner) in
      Run.eq (List.length s.vars) 1;
      let t = instantiate 1 s in
      (match t with
      | TArrow (_, TVar r, _) -> (
          match outer with TVar r' -> Run.eq (r == r') true | _ -> failwith "outer")
      | _ -> failwith "shape");
      (* lowering via unification: inner unified with an outer var is no longer generic *)
      let o2 = fresh_var 1 and i2 = fresh_var 3 in
      Nl.Unify.unify o2 (list_ i2);
      Run.eq (generalize 1 (arrows [ i2 ] i2)).vars []);
  Run.register "ty: generalize row vars by level" (fun () ->
      let r = TRow { tags = [ ("A", None) ]; rest = RVar (ref (RUnbound (9001, 2))) } in
      let s = generalize 1 (result_ int_ r) in
      Run.eq (List.length s.rvars) 1;
      let s0 = generalize 2 (result_ int_ r) in
      Run.eq s0.rvars []);
  Run.register "ty: instantiate gives fresh distinct vars" (fun () ->
      let a = fresh_var 2 in
      let s = generalize 1 (arrows [ a ] a) in
      let t1 = instantiate 1 s and t2 = instantiate 1 s in
      Nl.Unify.unify t1 (arrows [ int_ ] int_);
      Run.eq (to_string t1) "(-> int int)";
      Run.eq (to_string t2) "(-> a a)";
      Nl.Unify.unify t2 (arrows [ bool_ ] bool_);
      Run.eq (to_string t2) "(-> bool bool)");
  Run.register "ty: arrow printing nested vs flattened" (fun () ->
      let a = fresh_var 1 and b = fresh_var 1 and c = fresh_var 1 in
      Run.eq (to_string (arrows [ a; b ] c)) "(-> a b c)";
      Run.eq (to_string (arrows [ arrows [ a ] b ] c)) "(-> (-> a b) c)";
      Run.eq (to_string (arrows [ c; a ] (arrows [ b ] c))) "(-> a b c a)";
      Run.eq (to_string (TTuple [ int_; option_ (ref_ string_) ])) "(tuple int (option (ref string)))";
      Run.eq (to_string (TCon ({ modpath = [ "M" ]; name = "t" }, []))) "M.t";
      Run.eq (to_string (TCon ({ modpath = [ "M"; "N" ]; name = "t" }, [ a ]))) "(M.N.t a)";
      Run.eq
        (to_string (TRow { tags = [ ("C", Some (TTuple [ int_; string_ ])) ]; rest = Closed }))
        "(| (C int string))");
  Run.register "ty: many vars name past z" (fun () ->
      let vs = List.init 28 (fun _ -> fresh_var 1) in
      let s = to_string (TTuple vs) in
      Run.contains s " z aa ab)");
  Run.register "unify: row var occurs check" (fun () ->
      let rv = ref (RUnbound (9002, 1)) in
      let r1 = TRow { tags = []; rest = RVar rv } in
      let r2 = TRow { tags = [ ("A", Some (list_ (result_ int_ r1))) ]; rest = RVar (ref (RUnbound (9003, 1))) } in
      try
        Nl.Unify.unify r1 r2;
        failwith "no"
      with Nl.Unify.Occurs _ -> ());
  Run.register "unify: open rows shared tag payload mismatch" (fun () ->
      let r1 = TRow { tags = [ ("A", Some int_); ("B", None) ]; rest = RVar (ref (RUnbound (9004, 1))) } in
      let r2 = TRow { tags = [ ("A", Some string_) ]; rest = RVar (ref (RUnbound (9005, 1))) } in
      (try
         Nl.Unify.unify r1 r2;
         failwith "no"
       with Nl.Unify.Row_payload_mismatch ("A", e, a) ->
         Run.eq (to_string e) "int";
         Run.eq (to_string a) "string");
      let r3 = TRow { tags = [ ("A", None) ]; rest = RVar (ref (RUnbound (9006, 1))) } in
      let r4 = TRow { tags = [ ("A", Some int_) ]; rest = RVar (ref (RUnbound (9007, 1))) } in
      try
        Nl.Unify.unify r3 r4;
        failwith "no"
      with Nl.Unify.Row_payload_mismatch ("A", e, a) ->
        Run.eq (to_string e) "unit";
        Run.eq (to_string a) "int");
  Run.register "unify: open row closes against closed row" (fun () ->
      let r1 = TRow { tags = [ ("A", None); ("B", Some int_) ]; rest = Closed } in
      let r2 = TRow { tags = [ ("A", None) ]; rest = RVar (ref (RUnbound (9008, 1))) } in
      Nl.Unify.unify r1 r2;
      Run.eq (to_string r2) "(| A (B int))";
      Run.eq (is_closed_row r2) true;
      Run.eq (is_closed_row r1) true;
      Run.eq (is_closed_row int_) false);
  Run.register "unify: payload vars unify through rows" (fun () ->
      let a = fresh_var 1 in
      let r1 = TRow { tags = [ ("A", Some a) ]; rest = RVar (ref (RUnbound (9009, 1))) } in
      let r2 = TRow { tags = [ ("A", Some int_) ]; rest = Closed } in
      Nl.Unify.unify (result_ unit_ r1) (result_ unit_ r2);
      Run.eq (to_string a) "int");
  Run.register "unify: subsumes with payloads" (fun () ->
      let sub = { tags = [ ("B", Some int_) ]; rest = Closed } in
      let sup = { tags = [ ("A", None); ("B", Some int_) ]; rest = Closed } in
      let sup' = { tags = [ ("A", None); ("B", Some string_) ]; rest = Closed } in
      let opn = { tags = [ ("B", Some int_) ]; rest = RVar (ref (RUnbound (9010, 1))) } in
      Run.eq (Nl.Unify.subsumes_row ~sub ~sup) true;
      Run.eq (Nl.Unify.subsumes_row ~sub ~sup:sup') false;
      Run.eq (Nl.Unify.subsumes_row ~sub:opn ~sup) false);
  Run.register "ty: repr_row merges RLink chains" (fun () ->
      let last = { tags = [ ("A", None) ]; rest = Closed } in
      let mid = { tags = [ ("C", Some int_) ]; rest = RVar (ref (RLink last)) } in
      let top = { tags = [ ("B", None) ]; rest = RVar (ref (RLink mid)) } in
      let r = repr_row top in
      Run.eq (List.map fst r.tags) [ "A"; "B"; "C" ];
      Run.eq (match r.rest with Closed -> true | RVar _ -> false) true;
      Run.eq (List.map fst (row_tags top)) [ "A"; "B"; "C" ];
      Run.eq (to_string (TRow top)) "(| A B (C int))");
  Run.register "ty: repr_row unifies a tag duplicated across a shared tail" (fun () ->
      let rho = RVar (ref (RUnbound (9100, 1))) in
      let rx = { tags = []; rest = rho } and ry = { tags = [ ("A", Some int_) ]; rest = rho } in
      Nl.Unify.unify (TRow rx) (TRow { tags = [ ("A", Some string_) ]; rest = RVar (ref (RUnbound (9101, 1))) });
      (* printing is pure: both payloads visible, nothing raised or bound *)
      let shown = to_string (TRow ry) in
      Run.eq shown "(| (A int) (A string) ..)";
      Run.eq (List.length (row_tags ry)) 2;
      Run.eq (is_closed_row (TRow ry)) false;
      (* the conflict is raised by unification *)
      (try
         Nl.Unify.unify (TRow ry) (TRow (fresh_row 1));
         failwith "no"
       with Nl.Unify.Row_payload_mismatch ("A", e, a) ->
         Run.eq (to_string e) "int";
         Run.eq (to_string a) "string");
      (* compatible duplicate: payloads unify, one copy kept *)
      let x = fresh_var 1 in
      let sg = RVar (ref (RUnbound (9102, 1))) in
      let ra = { tags = []; rest = sg } and rb = { tags = [ ("A", Some x) ]; rest = sg } in
      Nl.Unify.unify (TRow ra) (TRow { tags = [ ("A", Some int_) ]; rest = RVar (ref (RUnbound (9103, 1))) });
      Nl.Unify.unify (TRow rb) (TRow (fresh_row 1));
      Run.eq (to_string (TRow rb)) "(| (A int) (A int) ..)";
      Run.eq (to_string x) "int");
  Run.register "unify: payload unification that binds a tail re-resolves rows" (fun () ->
      let sigma = RVar (ref (RUnbound (9110, 1))) in
      let r1 =
        TRow { tags = [ ("A", Some (result_ unit_ (TRow { tags = []; rest = sigma }))) ]; rest = RVar (ref (RUnbound (9111, 1))) }
      in
      let r2 =
        TRow
          { tags = [ ("A", Some (result_ unit_ (TRow { tags = [ ("B", None) ]; rest = RVar (ref (RUnbound (9112, 1))) }))) ];
            rest = sigma }
      in
      Nl.Unify.unify r1 r2;
      Run.eq (to_string r1) "(| (A (result unit (| B ..))) B ..)";
      Run.eq (to_string r1) (to_string r2));
  Run.register "ty: row tail lowered by unification is not generalised" (fun () ->
      let a = fresh_var 1 in
      let r = TRow { tags = [ ("A", None) ]; rest = RVar (ref (RUnbound (9120, 2))) } in
      Nl.Unify.unify a (result_ int_ r);
      Run.eq (generalize 1 r).rvars [];
      (* row var meeting row var: the shared tail takes the lower level *)
      let r1 = TRow { tags = []; rest = RVar (ref (RUnbound (9121, 1))) } in
      let r2 = TRow { tags = [ ("B", None) ]; rest = RVar (ref (RUnbound (9122, 2))) } in
      Nl.Unify.unify r1 r2;
      Run.eq (generalize 1 r2).rvars [];
      Run.eq (List.length (generalize 0 r2).rvars) 1);
  Run.register "ty: generalize ignores colliding hand-built ids" (fun () ->
      let v1 = TVar (ref (Unbound (9130, 2))) and v2 = TVar (ref (Unbound (9130, 2))) in
      let s = generalize 1 (arrows [ v1 ] v2) in
      Run.eq (List.length s.vars) 2;
      Run.eq (to_string (instantiate 1 s)) "(-> a b)");
  Run.register "ty: to_string on a conflicting duplicate is pure" (fun () ->
      let x = fresh_var 1 in
      let tail = { tags = [ ("A", Some string_) ]; rest = RVar (ref (RUnbound (9140, 1))) } in
      let r = { tags = [ ("A", Some x); ("B", None) ]; rest = RVar (ref (RLink tail)) } in
      let s = to_string (TRow r) in
      Run.contains s "(A a)";
      Run.contains s "(A string)";
      Run.eq s "(| (A a) (A string) B ..)";
      (* x was not bound by printing *)
      Run.eq (to_string x) "a";
      Run.eq (List.map fst (row_tags r)) [ "A"; "A"; "B" ])
