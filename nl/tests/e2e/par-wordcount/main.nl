(fn words-of ((line : string)) : (list string)
  (List.filter (lambda ((w : string)) (not (= w ""))) (String.split_on_char ' ' line)))

(fn bump ((h : (Hashtbl.t string int)) (w : string)) : unit
  (match (Hashtbl.find? h w)
    ((Some n) (Hashtbl.replace h w (+ n 1)))
    (None (Hashtbl.replace h w 1))))

(fn by-word ((a : (tuple string int)) (b : (tuple string int))) : int
  (match (tuple a b)
    ((tuple (tuple x _) (tuple y _)) (String.compare x y))))

(fn count-chunk ((lines : (list string))) : (list (tuple string int))
  (let ((h (Hashtbl.create 64)))
    (do
      (List.iter
        (lambda ((line : string)) (List.iter (lambda ((w : string)) (bump h w)) (words-of line)))
        lines)
      (List.sort by-word (Hashtbl.to-list h)))))

(fn coalesce ((l : (list (tuple string int)))) : (list (tuple string int))
  (List.fold_right
    (lambda ((p : (tuple string int)) (acc : (list (tuple string int))))
      (match (tuple p acc)
        ((tuple (tuple w n) (:: (tuple v m) rest))
         (if (= w v) (:: (tuple w (+ n m)) rest) (:: p acc)))
        (_ (:: p acc))))
    l
    []))

(fn merge-counts ((a : (list (tuple string int))) (b : (list (tuple string int)))) :
  (list (tuple string int))
  (coalesce (List.sort by-word (List.append a b))))

(fn by-count ((a : (tuple string int)) (b : (tuple string int))) : int
  (match (tuple a b)
    ((tuple (tuple x m) (tuple y n)) (if (= m n) (String.compare x y) (Int.compare n m)))))

(fn top ((k : int) (counts : (list (tuple string int)))) : (list (tuple string int))
  (List.take k (List.sort by-count counts)))

(fn chunk ((k : int) (lines : (list string))) : (list string)
  (List.filter_map
    (lambda ((p : (tuple int string))) (match p ((tuple i l) (if (= (mod i 4) k) (Some l) None))))
    (List.mapi (lambda ((i : int) (l : string)) (tuple i l)) lines)))

(fn lines-of ((text : string)) : (list string)
  (List.filter (lambda ((l : string)) (not (= l ""))) (String.split_on_char '\n' text)))

(fn report ((top10 : (list (tuple string int))) (nlines : int) (nwords : int) (nchars : int)) :
  string
  (String.concat "\n"
    (List.append
      (List.map
        (lambda ((p : (tuple string int)))
          (match p
            ((tuple w n) (String.concat " " [w (Int.to_string n)]))))
        top10)
      [(String.concat " " ["lines" (Int.to_string nlines)])
       (String.concat " " ["words" (Int.to_string nwords)])
       (String.concat " " ["chars" (Int.to_string nchars)])
       ""])))

(test "words-of skips runs of spaces" (= (words-of "  a  b ") ["a" "b"]))

(test "count-chunk counts and sorts" (= (count-chunk ["b a" "a"]) [(tuple "a" 2) (tuple "b" 1)]))

(test "merge-counts adds equal words"
  (= (merge-counts [(tuple "a" 1) (tuple "c" 2)] [(tuple "a" 2) (tuple "b" 1)])
    [(tuple "a" 3) (tuple "b" 1) (tuple "c" 2)]))

(test "merge-counts is associative: the result does not depend on how the chunks were grouped"
  (let ((a [(tuple "b" 1) (tuple "a" 2)])
        (b [(tuple "a" 1) (tuple "c" 4)])
        (c [(tuple "c" 1) (tuple "b" 2)]))
    (= (merge-counts (merge-counts a b) c) (merge-counts a (merge-counts b c)))))

(test "top breaks ties by the word"
  (= (top 2 [(tuple "b" 2) (tuple "a" 2) (tuple "c" 5)]) [(tuple "c" 5) (tuple "a" 2)]))

(test "chunk deals every line to exactly one chunk"
  (=
    (List.length
      (List.concat (List.map (lambda ((k : int)) (chunk k ["a" "b" "c" "d" "e"])) [0 1 2 3])))
    5))

(test "lines-of drops the trailing empty line" (= (lines-of "a b\nc\n") ["a b" "c"]))

(fn count-all ((pool : Par.pool) (lines : (list string))) : (tuple (list (tuple string int)) int)
  (let ((ilines (Iarray.of_list lines))
        (chars (Atomic.make 0))
        (counts
          (Par.reduce pool
            merge-counts
            []
            (Par.map pool count-chunk (List.map (lambda ((k : int)) (chunk k lines)) [0 1 2 3])))))
    (do
      (Par.for pool
        0
        (Iarray.length ilines)
        (lambda (i)
          (let ((_ (Atomic.fetch_and_add chars (String.length (Iarray.get! ilines i))))) ())))
      (tuple counts (Atomic.get chars)))))

(test-io "count-all counts words and characters"
  (lambda ((env : Eio.env))
    (= (Par.with_pool env 4 (lambda ((pool : Par.pool)) (count-all pool ["a b" "b" "c a b"])))
      (tuple [(tuple "a" 2) (tuple "b" 3) (tuple "c" 1)] 9))))

(fn main ((env : Eio.env)) : unit
  (let ((lines (lines-of (Eio.Flow.read-source (Eio.Stdenv.stdin env))))
        (result (Par.with_pool env 4 (lambda ((pool : Par.pool)) (count-all pool lines)))))
    (match result
      ((tuple counts nchars)
       (Eio.Flow.copy_string
         (report (top 10 counts)
           (List.length lines)
           (List.fold_left
             (lambda ((a : int) (p : (tuple string int))) (match p ((tuple _ n) (+ a n))))
             0
             counts)
           nchars)
         (Eio.Stdenv.stdout env))))))
