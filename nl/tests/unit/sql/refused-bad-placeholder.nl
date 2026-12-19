(val q : (Sql.query unit unit Sql.read)
  (Sql.read-query "select * from posts where id = $1" Sql.no-params Sql.no-rows))
