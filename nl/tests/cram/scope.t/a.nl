(type order-in
  (record (id : int))
  (derive sql-params))

(val delete-order : (Sql.query order-in unit (Sql.write Sql.any-conflict))
  (Sql.write-query "delete from orders where id = @id"
    order-in-to-sql
    Sql.no-rows
    Sql.any-conflict-of-sql))

(fn ping ((env : Eio.env) (cfg : Sql.config)) : bool
  (match (Sql.connect (Eio.Stdenv.net env) cfg)
    ((Ok c) (do (Sql.close c) true))
    ((Error _) false)))

(fn purge ((env : Eio.env) (cfg : Sql.config) (id : int)) : int
  (match (Sql.connect (Eio.Stdenv.net env) cfg)
    ((Ok c)
     (let ((r (Sql.exec-count c delete-order {id id})))
       (do (Sql.close c) (match r ((Outcome.Done n) n) (_ 0)))))
    ((Error _) 0)))
