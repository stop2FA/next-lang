(type search (record (post : string)))
(fn search-to-sql ((x : search)) : (list (tuple string Sql.value)) [(tuple "post" (Sql.of-string (. x post)))])
(val q : (Sql.query search unit Sql.read)
  (Sql.read-query "select 1 from posts where title like @post || '%'" search-to-sql Sql.no-rows))
