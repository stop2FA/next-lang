(import Free-db (ocaml "free-db.nli"))

(sql-queries Free-db.free
  (query item-names (select (from i "items") (join k "kinds" (on (col k "kind_id") (col i "kind_id"))) (columns (col i "name") (col k "label")) (where (= (col i "item_id") (param item-id)))))
  (query item-add (insert i "items" (values ("kind_id" (param kind-id)) ("name" (param name))) (returning "item_id")))
  (query all-kinds (select (from k "kinds") (columns (col k "label")))))
