(fn go ((c : (Sql.conn Sql.ro)) (q : (Sql.query unit unit (Sql.write Sql.any-conflict)))) : unit (borrow c)
  (match (Sql.exec c q ()) (_ ())))
