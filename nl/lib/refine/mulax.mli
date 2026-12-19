(** Ground multiplication axiom instances. [mul] ({!Logic.MulU}) is uninterpreted in
    the solver; these facts, each a theorem of ℤ with the actual argument terms in place, are its
    theory. No quantifier is ever produced (06 §2.1): the obligation stays QF_UFLIA. No instance
    mentions [mulw] ({!Logic.MulW}). *)

val instances : Logic.prop list -> Logic.prop -> Logic.prop list
(** [instances hyps goal]: for every [MulU (a, b)] term of [hyps @ [goal]], in order of first
    occurrence, in this order:
    + commutativity [(= (mul a b) (mul b a))] (omitted when [a = b]);
    + units and zero: [(=> (= a 0) (= (mul a b) 0))], the same for [b], [(=> (= a 1) (= (mul a b) b))],
      [(=> (= b 1) (= (mul a b) a))];
    + sign: [a, b >= 0 ⇒ mul >= 0], [a >= 0, b <= 0 ⇒ mul <= 0], [a <= 0, b >= 0 ⇒ mul <= 0],
      [a, b <= 0 ⇒ mul >= 0], [a, b > 0 ⇒ mul > 0];
    + growth: [a >= 0, b >= 1 ⇒ mul >= a], [b >= 0, a >= 1 ⇒ mul >= b];
    + literal bounds: with [(<= a A)] (or [(>= A a)]) and [(<= b B)] among the hypotheses' top-level conjuncts
      ([A, B >= 0], the tightest of each), [(=> (and (>= a 0) (>= b 0) (<= a A) (<= b B)) (<= (mul a b) A·B))];
      likewise [(>= a A')] (or [(<= A' a)]), [(>= b B')] give [(>= (mul a b) A'·B')], left out when
      [A'·B' = 0] (the sign instance says as much). A strict bound counts as the integer one it implies:
      [(< a K)] or [(> K a)] as [A = K-1], [(> a K)] or [(< K a)] as [A' = K+1]. The product is folded with
      checked 63-bit arithmetic; on overflow the instance is skipped;
    + monotonicity against every earlier product sharing an operand position:
      [(=> (and (>= a 0) (<= b c)) (<= (mul a b) (mul a c)))] and its converse, and the mirror for a
      shared second operand.
    Duplicates are dropped; at most 64 instances (the cap; generation stops there). Its length is the
    obligation JSON's ["mul_instances"], so 64 is a cap hit. *)

(** A fact's top-level conjuncts, nested [And]s flattened (Measax shares it). *)
val conjuncts : Logic.prop -> Logic.prop list
