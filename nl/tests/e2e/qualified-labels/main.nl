(module M (type t (record (domain : string) (mutable hits : int))))

(module A (module B (type r (record (f : int)))))

(type local (record (domain : string) (port : int)))

(fn mk ((d : string)) : M.t {M.domain d hits 0})

(fn bump ((x : M.t)) : unit (set! (. x M.hits) (+ (. x M.hits) 1)))

(fn rename ((x : M.t)) : M.t {x with M.domain "b.example"})

(fn dom ((x : M.t)) : string (match x ({M.domain} domain)))

(fn nested ((y : A.B.r)) : int (. y A.B.f))

(fn main ((env : Eio.env)) : unit
  (let ((x (mk "a.example")) (l {domain "local" port 80}))
    (do
      (bump x)
      (bump x)
      (Eio.Flow.copy_string
        (String.concat "\n"
          [ (dom x) (. (rename x) M.domain) (Int.to_string (. x M.hits)) (Int.to_string (nested {A.B.f 7})) (. l domain) "" ])
        (Eio.Stdenv.stdout env)))))
