(type head
  (| Head))

(type body
  (| Body))

(type sent
  (| Sent))

(module Response
  (sig (type (response s) once)
    (val start : (-> int (response head)))
    (val header : (-> (response head) string string (response head)))
    (val body : (-> (response head) string (response body)))
    (val more : (-> (response body) string (response body)))
    (val finish : (-> (response body) (response sent)))
    (val empty : (-> (response head) (response sent)))
    (val status-of : (-> (r : (response s)) int) (borrow r))
    (val wire : (-> (response sent) string)))
  (type (response s)
    once
    (record (status : int) (headers : (list string)) (chunks : (list string))))
  (fn start ((status : int)) : (response head) {status status headers [] chunks []})
  (fn header ((r : (response head)) (k : string) (v : string)) : (response head)
    (match r
      ({status headers} {status status headers (:: (^ k (^ ": " v)) headers) chunks []})))
  (fn body ((r : (response head)) (s : string)) : (response body)
    (match r
      ({status headers} {status status headers headers chunks [s]})))
  (fn more ((r : (response body)) (s : string)) : (response body)
    (match r
      ({status headers chunks} {status status headers headers chunks (:: s chunks)})))
  (fn finish ((r : (response body))) : (response sent)
    (match r
      ({status headers chunks} {status status headers headers chunks chunks})))
  (fn empty ((r : (response head))) : (response sent)
    (match r
      ({status headers} {status status headers headers chunks []})))
  (fn status-of ((r : (response s))) : int (borrow r) (. r status))
  (fn wire ((r : (response sent))) : string
    (match r
      ({status headers chunks}
       (String.concat "\r\n"
         (@ (:: (^ "HTTP/1.1 " (Int.to_string status)) (List.rev headers))
           ["" (String.concat "" (List.rev chunks))]))))))

(fn hello ((name : string)) : (Response.response sent)
  (let ((r (Response.start 200))
        (r (Response.header r "content-type" "text/plain"))
        (r (Response.body r "hello, "))
        (r (Response.more r name)))
    (Response.finish r)))

(fn not-found ((path : string)) : (Response.response sent)
  (let ((r (Response.start 404)))
    (if (= path "/favicon.ico")
      (Response.empty r)
      (Response.finish (Response.body r (^ "no page at " path))))))

(fn logged ((r : (Response.response sent))) : (tuple string string)
  (let ((line (^ "status " (Int.to_string (Response.status-of r)))))
    (tuple line (Response.wire r))))

(test "hello"
  (= (Response.wire (hello "ada")) "HTTP/1.1 200\r\ncontent-type: text/plain\r\n\r\nhello, ada"))

(test "favicon is empty" (= (Response.wire (not-found "/favicon.ico")) "HTTP/1.1 404\r\n\r\n"))

(test "logged reads the status" (match (logged (not-found "/x")) ((tuple l _) (= l "status 404"))))
