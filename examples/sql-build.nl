(import Notes-db (ocaml "nli/sql-build-db.nli"))

(sql-queries Notes-db.notes
  (principal Who)
  (query notebook-notes
    (select (from n "notes")
      (join b "notebooks" (on (col n "notebook_id") (col b "notebook_id")))
      (left-join t "tags" (on (col n "tag_id") (col t "tag_id")))
      (columns (col n "note_id") (col n "body") (col b "title") (as tag (col t "name")))
      (where (= (col b "notebook_id") (param notebook-id)))
      (order-by (desc (col n "pinned")) (asc (col n "note_id")))))
  (query note-count (count (from n "notes") (where (= (col n "notebook_id") (param notebook-id)))))
  (query notebook-add
    (insert b "notebooks" (values ("title" (param title))) (returning "notebook_id")))
  (query notebook-rename
    (update b
      "notebooks"
      (set ("title" (param title)))
      (where (= (col b "notebook_id") (param notebook-id)))))
  (query note-delete (delete n "notes" (where (= (col n "note_id") (param note-id)))))
  (query notebook-drop
    (steps (delete n "notes" (where (= (col n "notebook_id") (param notebook-id))))
      (delete b "notebooks" (where (= (col b "notebook_id") (param notebook-id)))))))

(fn drop-notebook ((c : (Mssql.conn Sql.rw)) (who : Who.t) (id : int)) :
  (Outcome.t int (Sql.write-error Sql.any-conflict))
  (borrow c)
  (Notebook-drop.run c who {Notebook-drop.notebook-id id}))

(test
  "notebook-rename is one counted update: the owner column is compared with the signed-in account"
  (and
    (= (Mssql.text-of Notebook-rename.by-login)
      "update [notebooks] set [title] = @p1 where [notebooks].[notebook_id] = @p2 and exists (select 1 from [accounts] [p1] where [p1].[account_id] = [notebooks].[account_id] and [p1].[email] = @p3 and [p1].[pass_hash] = @p4 and [p1].[active] = 1)")
    (= (Mssql.param-names Notebook-rename.by-login) ["title" "notebook_id" "email" "pass_hash"])))

(test "note-delete reaches its owner through the notebook a note belongs to"
  (and
    (= (Mssql.text-of Note-delete.by-login)
      "delete [notes] where [notes].[note_id] = @p1 and exists (select 1 from [notebooks] [o1] where [o1].[notebook_id] = [notes].[notebook_id] and exists (select 1 from [accounts] [p1] where [p1].[account_id] = [o1].[account_id] and [p1].[email] = @p2 and [p1].[pass_hash] = @p3 and [p1].[active] = 1))")
    (= (Mssql.param-names Note-delete.by-login) ["note_id" "email" "pass_hash"])))

(test "notebook-notes scopes the notes and the joined notebook; the global tags join has no owner"
  (let ((t (Mssql.text-of Notebook-notes.by-login)))
    (and
      (=
        (String.find? t
          "[t0].[note_id] as [note_id], [t0].[body] as [body], [t1].[title] as [title], [t2].[name] as [tag] from [notes] [t0] inner join [notebooks] [t1] on [t1].[notebook_id] = [t0].[notebook_id] and exists (")
        (Some 7))
      (Option.is_some
        (String.find? t
          " left join [tags] [t2] on [t2].[tag_id] = [t0].[tag_id] where [t1].[notebook_id] = @p3 and exists ("))
      (String.ends_with? t " order by [t0].[pinned] desc, [t0].[note_id]")
      (= (Mssql.param-names Notebook-notes.by-login) ["email" "pass_hash" "notebook_id"]))))

(test "a notebook-notes row decodes by column name; a NULL tag is None"
  (match
    (Notebook-notes.Row.row-of-sql
      (Sql.row-of-list
        [(tuple "note_id" (Some "7"))
         (tuple "body" (Some "milk"))
         (tuple "title" (Some "shopping"))
         (tuple "tag" None)]))
    ((Ok r)
     (and (= (. r Notebook-notes.Row.note_id) 7)
       (= (. r Notebook-notes.Row.title) "shopping")
       (= (. r Notebook-notes.Row.tag) None)))
    ((Error _) false)))

(test "note-count is one row with the column n"
  (and
    (=
      (String.find? (Mssql.text-of Note-count.by-login)
        "count(*) as [n] from [notes] [t0] where [t0].[notebook_id] = @p1 and exists (")
      (Some 7))
    (= (Mssql.param-names Note-count.by-login) ["notebook_id" "email" "pass_hash"])))

(test "notebook-add fills the owner column from the resolved account and returns the new id"
  (and
    (= (Mssql.text-of Notebook-add.by-login)
      "declare @principal int = (select [p].[account_id] from [accounts] [p] where [p].[email] = @p1 and [p].[pass_hash] = @p2 and [p].[active] = 1);\nif @principal is not null\nbegin\ninsert into [notebooks] ([account_id], [title]) values (@principal, @p3);\ndeclare @_new int = scope_identity();\nselect @_new as [notebook_id];\nend;")
    (= (Mssql.param-names Notebook-add.by-login) ["email" "pass_hash" "title"])))

(test "notebook-drop counts each step and returns no row when the account does not resolve"
  (and
    (String.ends_with? (Mssql.text-of Notebook-drop.by-login)
      "\nset @_c1 = @@rowcount;\ndelete [notebooks] where [notebooks].[notebook_id] = @p3 and [notebooks].[account_id] = @principal;\nset @_c2 = @@rowcount;\nselect @_c1 as [c1], @_c2 as [c2];\nend;")
    (= (Mssql.param-names Notebook-drop.by-login) ["email" "pass_hash" "notebook_id"])
    (= (Notebook-drop.Counts.total {Notebook-drop.Counts.c1 2 c2 1}) 3)))
