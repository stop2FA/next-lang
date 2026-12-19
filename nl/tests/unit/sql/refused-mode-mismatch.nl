(val q : (Sql.query unit unit Sql.read)
  (Sql.read-query "with gone as (delete from posts returning id) select id from gone" Sql.no-params Sql.no-rows))
