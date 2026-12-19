(type order (record (qty : Req.text) (price : Decimal.cents) (note : Req.text)) (derive of-req-json))

(val body : Req.text (Req.of-string "{\"qty\":\"3\",\"price\":\"12.50\",\"note\":\"<b>\"}"))

(fn describe ((b : Req.text)) : string
  (match (Req.json? b)
    (None "bad json")
    ((Some j)
      (match (order-of-req-json j)
        ((Error (Json_error m)) (^ "decode error: " m))
        ((Ok o)
          (match (Req.to-int? (. o qty))
            (None "bad qty")
            ((Some n)
              (String.concat " "
                [(Int.to_string n) (Int.to_string (. o price)) (Html.to-string (Html.of-req (. o note)))]))))))))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (^ (String.concat "\n"
         [(describe body)
          (describe (Req.of-string "{\"qty\":\"x\",\"price\":\"1\",\"note\":\"\"}"))
          (describe (Req.of-string "{\"qty\":\"1\",\"price\":\"1.005\",\"note\":\"\"}"))
          (describe (Req.of-string "{\"qty\":\"1\"}"))
          (describe (Req.of-string "not json"))]) "\n")
    (Eio.Stdenv.stdout env)))
