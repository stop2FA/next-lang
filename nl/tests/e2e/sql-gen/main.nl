(import BlogPosts (ocaml "blogPosts.nli"))
(import InsertOrder (ocaml "insertOrder.nli"))
(open BlogPosts)

(fn row-line ((r : BlogPosts.row)) : string
  (^ (Int.to_string (. r id))
     (^ " " (^ (. r url) (^ " " (^ (Option.value (. r title) "(untitled)") (^ " " (Decimal.to-string-cents (. r price)))))))))

(fn day ((s : string)) : Date.t (match (Date.parse? s) ((Some d) d) (None (Date.of-epoch-days 0))))

(val post : BlogPosts.row
  {id 7 url "/2026/x" title None published-at None published-on (day "2026-11-09") featured true ratio None price 1999 comments (Some 3)})

(val lines : (list string)
  [(^ "posts: " (Sql.text-of BlogPosts.query))
   (^ "posts params: " (String.concat "," (Sql.param-names BlogPosts.query)))
   (^ "insert-order: " (Sql.text-of InsertOrder.query))
   (^ "insert-order params: " (String.concat "," (Sql.param-names InsertOrder.query)))
   (^ "row: " (row-line post))])

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string (String.concat "\n" (List.append lines [""])) (Eio.Stdenv.stdout env)))
