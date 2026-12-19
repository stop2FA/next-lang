(fn headers-end? ((r : Eio.buf-read)) : bool
  (partial "reads until the peer sends a blank line or closes")
  (match (Eio.Buf_read.line? r)
    (None false)
    ((Some l) (if (= l "") true (headers-end? r)))))

(fn reply ((request-line : string)) : string
  (^ "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: "
    (^ (Int.to_string (String.length request-line)) (^ "\r\n\r\n" request-line))))

(fn serve ((flow : Eio.flow)) : unit
  (let ((r (Eio.Buf_read.of-flow flow)))
    (match (Eio.Buf_read.line? r)
      (None (Eio.Flow.close flow))
      ((Some first)
       (do
         (if (headers-end? r)
           (Eio.Flow.write flow (reply first))
           (Eio.Flow.write flow "HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\n\r\n"))
         (Eio.Flow.shutdown-send flow))))))

(fn main ((env : Eio.env)) : unit
  (Eio.Switch.run
    (lambda ((sw : Eio.sw))
      (let ((sock (Eio.Net.listen sw (Eio.Stdenv.net env) "127.0.0.1" 8099)))
        (match (Eio.Net.accept sw sock)
          ((tuple flow _) (serve flow)))))))
