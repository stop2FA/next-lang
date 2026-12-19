(fn id-to-sql ((x : int)) : (list (tuple string Sql.value)) [(tuple "id" (Sql.of-int x))])
(val q : (Sql.query int unit Sql.read)
  (Sql.read-query "select * from posts where id = @id" id-to-sql Sql.no-rows))
