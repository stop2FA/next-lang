(type in (record (a : int) (b : Req.text) (c : (option float)) (d : Decimal.cents) (e : Instant.t) (f : bool (key "is_f")))
  (derive sql-params))

(type r (record (id : int) (name : (option string)) (price : Decimal.cents) (when : Instant.t)) (derive sql-row))

(type c (| (Orders-pkey (key "orders_pkey")) Orders-invoice-key) (derive sql-conflict))

(fn texts ((ps : (list (tuple string Sql.value)))) : (list (tuple string (option string)))
  (List.map (lambda ((p : (tuple string Sql.value))) (let (((tuple k v) p)) (tuple k (Sql.to-string? v)))) ps))

(val at : Instant.t (Instant.of-unix-seconds 1762689600))

(test "params: every field under its key, NULL only for None"
  (= (texts (in-to-sql {a 1 b (Req.of-string "x") c None d 1230 e at f true}))
     [(tuple "a" (Some "1")) (tuple "b" (Some "x")) (tuple "c" None) (tuple "d" (Some "12.30"))
      (tuple "e" (Some "2025-11-09T12:00:00Z")) (tuple "is_f" (Some "true"))]))

(test "params: Some binds the value"
  (= (texts (in-to-sql {a -2 b (Req.of-string "") c (Some 1.5) d 0 e at f false}))
     [(tuple "a" (Some "-2")) (tuple "b" (Some "")) (tuple "c" (Some "1.5")) (tuple "d" (Some "0.00"))
      (tuple "e" (Some "2025-11-09T12:00:00Z")) (tuple "is_f" (Some "false"))]))

(fn row ((id : (option string)) (name : (option string)) (price : (option string))) : Sql.row
  (Sql.row-of-list [(tuple "id" id) (tuple "name" name) (tuple "price" price) (tuple "when" (Some "2025-11-09 12:00:00+00")) (tuple "extra" None)]))

(test "row: all present is Ok"
  (match (r-of-sql (row (Some "7") (Some "pen") (Some "12.30")))
    ((Ok x) (and (= (. x id) 7) (and (= (. x name) (Some "pen")) (and (= (. x price) 1230) (Instant.equal-t (. x when) at)))))
    (_ false)))

(test "row: NULL into an option field is None"
  (match (r-of-sql (row (Some "7") None (Some "12.30"))) ((Ok x) (= (. x name) None)) (_ false)))

(test "row: NULL into a non-option field is Null-column"
  (match (r-of-sql (row None (Some "pen") (Some "12.30"))) ((Error (Sql.Null-column "id")) true) (_ false)))

(test "row: a missing column is Missing-column"
  (match (r-of-sql (Sql.row-of-list [(tuple "id" (Some "7")) (tuple "name" None) (tuple "when" (Some "2025-11-09T12:00:00Z"))]))
    ((Error (Sql.Missing-column "price")) true) (_ false)))

(test "row: a hook's Error is Bad-column with the hook's message"
  (match (r-of-sql (row (Some "7") None (Some "12.3")))
    ((Error (Sql.Bad-column "price" m)) (= m "expected a decimal with 2 fraction digits")) (_ false)))

(test "row: a malformed int is Bad-column with its text"
  (match (r-of-sql (row (Some "x") None (Some "12.30"))) ((Error (Sql.Bad-column "id" "x")) true) (_ false)))

(test "conflict: by key" (match (c-of-sql "orders_pkey") ((Some Orders-pkey) true) (_ false)))
(test "conflict: by lowercased, underscored name" (match (c-of-sql "orders_invoice_key") ((Some Orders-invoice-key) true) (_ false)))
(test "conflict: the name itself is not a key" (match (c-of-sql "Orders-pkey") (None true) (_ false)))
(test "conflict: unknown is None" (match (c-of-sql "zzz") (None true) (_ false)))

(type r2 (record (ok : bool) (ratio : float) (seen : (option Instant.t)) (fee : (option Decimal.cents))) (derive sql-row))

(fn row2 ((ok : string) (seen : (option string)) (fee : (option string))) : Sql.row
  (Sql.row-of-list [(tuple "ok" (Some ok)) (tuple "ratio" (Some "1.5")) (tuple "seen" seen) (tuple "fee" fee)]))

(test "row: t, a float, an instant and cents present"
  (match (r2-of-sql (row2 "t" (Some "2025-11-09T12:00:00Z") (Some "12.30")))
    ((Ok x)
     (and (. x ok)
       (and (= (. x ratio) 1.5)
         (and (match (. x seen) ((Some w) (Instant.equal-t w at)) (None false)) (= (. x fee) (Some 1230))))))
    (_ false)))

(test "row: f, and NULL into option hook fields"
  (match (r2-of-sql (row2 "f" None None))
    ((Ok x) (and (not (. x ok)) (and (match (. x seen) (None true) (_ false)) (= (. x fee) None))))
    (_ false)))

(test "row: a bad option hook value is Bad-column"
  (match (r2-of-sql (row2 "t" None (Some "1"))) ((Error (Sql.Bad-column "fee" _)) true) (_ false)))
