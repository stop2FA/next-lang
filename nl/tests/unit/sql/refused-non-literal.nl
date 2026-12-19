(val q : (Sql.query unit unit Sql.read)
  (let ((t "select 1")) (Sql.read-query t Sql.no-params Sql.no-rows)))
