(type band
  (| (Red (key "r")) (Green (key "g")) (Blue (key "b")))
  (derive yojson of-req-json eq))

(type frame
  (record (filter : band) (seconds : int) (airmass : float))
  (derive yojson of-req-json eq))

(type outcome
  (| (Exposed (list frame)) Clouded (Behind int) Set (Over-time float))
  (derive yojson of-req-json eq))

(type refusal
  (record (reason : string (key "why")) (nights : int (key "retry_nights")))
  (derive yojson))

(type refusal-wire
  (record (why : Req.text) (retry-nights : int (key "retry_nights")))
  (derive of-req-json eq))

(type seen
  (| (Seen-frames (list frame))
    Seen-cloud
    (Seen-behind int)
    Seen-set
    (Seen-refused refusal-wire)
    Garbled)
  (derive eq))

(fn body ((s : string)) : (option Req.json)
  (Req.json? (Req.of-string s)))

(fn frames-of ((js : (list Req.json))) : (option (list frame))
  (List.fold_right
    (lambda ((j : Req.json) (acc : (option (list frame))))
      (match (tuple (frame-of-req-json j) acc)
        ((tuple (Ok f) (Some fs)) (Some (:: f fs)))
        (_ None)))
    js
    (Some [])))

(fn int-field ((k : string) (kvs : (list (tuple Req.text Req.json)))) : (option int)
  (match (Option.map Req.view-json (Req.member? k kvs))
    ((Some (Req.Int n)) (Some n))
    (_ None)))

(fn by-key ((kvs : (list (tuple Req.text Req.json)))) : seen
  (match (Req.member? "refused" kvs)
    ((Some r) (match (refusal-wire-of-req-json r) ((Ok w) (Seen-refused w)) (_ Garbled)))
    (None (match (tuple (int-field "position" kvs) (int-field "altitude_deg" kvs))
            ((tuple (Some n) None) (Seen-behind n))
            ((tuple None (Some a)) (if (<= a 0) Seen-set Garbled))
            (_ Garbled)))))

(fn classify ((t : Req.text)) : seen
  (match (Option.map Req.view-json (Req.json? t))
    ((Some (Req.List js)) (match (frames-of js) ((Some fs) (Seen-frames fs)) (None Garbled)))
    ((Some (Req.String w)) (if (Req.equal? w "cloud") Seen-cloud Garbled))
    ((Some (Req.Assoc kvs)) (by-key kvs))
    (_ Garbled)))

(fn crosses? ((o : outcome)) : bool
  (match (body (Yojson.Safe.to-string (outcome-to-yojson o)))
    ((Some j) (match (outcome-of-req-json j) ((Ok back) (= back o)) (_ false)))
    (None false)))

(fn seen-of ((s : string)) : seen
  (classify (Req.of-string s)))

(test "a keyed band is a bare string; a nullary outcome is a one-element array"
  (and (= (Yojson.Safe.to-string (band-to-yojson Green)) "\"g\"")
    (= (Yojson.Safe.to-string (outcome-to-yojson Set)) "[\"Set\"]")
    (match (body "\"b\"")
      ((Some j) (= (band-of-req-json j) (Ok Blue)))
      (None false))))

(test "a refusal's string crosses as Req.text in its twin record"
  (match (body (Yojson.Safe.to-string (refusal-to-yojson {reason "dome fault" nights 3})))
    ((Some j)
     (match (refusal-wire-of-req-json j)
       ((Ok w) (and (Req.equal? (. w why) "dome fault") (= (. w retry-nights) 3)))
       (_ false)))
    (None false)))

(test "an untyped altitude at or under the horizon is Seen-set, above it Garbled"
  (and (= (seen-of "{\"altitude_deg\":-4}") Seen-set)
    (= (seen-of "{\"altitude_deg\":0}") Seen-set)
    (= (seen-of "{\"altitude_deg\":12}") Garbled)))

(test "every outcome crosses from yojson text to of-req-json, nullary tags included"
  (and
    (crosses?
      (Exposed [{filter Red seconds 120 airmass 1.25} {filter Blue seconds 300 airmass 1.5}]))
    (crosses? (Exposed []))
    (crosses? Clouded)
    (crosses? (Behind 4))
    (crosses? Set)
    (crosses? (Over-time 0.75))))

(test "an untyped bare \"cloud\" is Seen-cloud and any other word is Garbled"
  (and (= (seen-of "\"cloud\"") Seen-cloud) (= (seen-of "\"clear\"") Garbled)))

(test "an untyped array of frames is Seen-frames, one bad frame spoils it"
  (and
    (= (seen-of "[{\"filter\":\"g\",\"seconds\":60,\"airmass\":1.0}]")
      (Seen-frames [{filter Green seconds 60 airmass 1.0}]))
    (= (seen-of "[]") (Seen-frames []))
    (=
      (seen-of
        "[{\"filter\":\"g\",\"seconds\":60,\"airmass\":1.0},{\"filter\":\"uv\",\"seconds\":5,\"airmass\":1.0}]")
      Garbled)))

(test "an untyped {position: n} is Seen-behind n" (= (seen-of "{\"position\":7}") (Seen-behind 7)))

(test "an untyped {refused: ...} decodes its object through the twin"
  (match (seen-of "{\"refused\":{\"why\":\"moon too close\",\"retry_nights\":5}}")
    ((Seen-refused w) (and (Req.equal? (. w why) "moon too close") (= (. w retry-nights) 5)))
    (_ false)))

(test "text that is not JSON, or an object with both keys, is Garbled"
  (and (= (seen-of "{\"position\":") Garbled)
    (= (seen-of "{\"position\":1,\"altitude_deg\":-1}") Garbled)
    (= (seen-of "null") Garbled)))

(fn describe ((s : seen)) : string
  (match s
    ((Seen-frames fs) (^ "frames " (Int.to_string (List.length fs))))
    (Seen-cloud "cloud")
    ((Seen-behind n) (^ "behind " (Int.to_string n)))
    (Seen-set "set")
    ((Seen-refused w) (^ "refused, retry in " (Int.to_string (. w retry-nights))))
    (Garbled "garbled")))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (String.concat ""
      (List.map (lambda ((t : string)) (^ (describe (seen-of t)) "\n"))
        ["{\"position\":2}" "\"cloud\""
          "[]"
          "{\"altitude_deg\":-9}"
          "{\"refused\":{\"why\":\"x\",\"retry_nights\":1}}"
          "true"]))
    (Eio.Stdenv.stdout env)))
