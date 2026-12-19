(val q : (Sql.query unit unit (Sql.write Sql.any-conflict))
  (Sql.write-query "select 1" Sql.no-params Sql.no-rows Sql.any-conflict-of-sql))
