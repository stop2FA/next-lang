(** The scoped tree of a built query: dialect-neutral (parameters carry the snapshot's neutral column
    type), the only input of a printer. Every scoping element is tree data: the owner comparison of each
    tenant occurrence against a principal reference, the via [exists] of each owned occurrence, the
    login, staff and active-target witnesses, the own-row tie, an insert's owner value, the ref checks,
    and a batch's "resolve the principal, guard, steps, returned identity". A printer renders the tree;
    it reads no policy, snapshot or principal clause. Every type is private and {!lower} is the only
    maker; {!scoped_ok} states the invariant, and both {!lower} and a printer assert it. *)

type nty = Sql_build.nty

type scoped =
  | Tenant of string  (** owner column *)
  | Owned of (string * string * table) list  (** via column, the parent's key column, parent (a tenant table) *)
  | Global
  | Global_read of string list

and table = private { tname : string; cls : scoped }  (** a tenant + global-read table is [Tenant] here *)

(** the role of a row the scoping adds: an owned row's parent, a login row (the principal's own row), the staff
    witness row, the active-target row, the row a batch resolves its principal from *)
type role = Owner_parent | Login_row | Staff_row | Target_row | Principal_row

type alias = private
  | Src of string  (** a source of the query: ["t0"], ["t1"], .. chosen by {!lower} *)
  | Gen of role * int  (** a row the scoping adds; the int is unique per text; a printer spells it *)
  | Target  (** the write target of an update or delete *)

type column = private { owner : alias; cname : string; ty : nty }

type param = private { pname : string; placeholder : string; pty : nty }
(** [pname]: the nl field name ("group-id"; [""] for a constant); [placeholder] without [@] ("group_id", "k1") *)

type principal = P_login | P_staff_as | P_minted | P_none

(** a principal value: a [Who] field and its column type *)
type pref = private
  | Login_field of string * nty  (** a login match: the field (the policy placeholder without [@]) *)
  | Staff_field of string * nty  (** the staff clause's typed field *)
  | Target_key of nty  (** Staff-as: the tenant acted as ([target]) *)
  | Minted_key of string * nty  (** the principal clause's field *)
  | Resolved  (** in a batch: the principal its {!resolve} produced *)

type cmp = Eq | Ne | Lt | Le | Gt | Ge

type value = private
  | Col of column
  | Param of param
  | Const of param * string  (** a [(text ..)] constant, sent as a parameter, never inlined; the text *)
  | Int of int32  (** non-negative *)
  | Null
  | Now
  | New of string  (** the identity a named earlier step of the batch created *)
  | Principal of pref
  | Key_of of occ * column * pred  (** the one row of [occ] that satisfies [pred]: its column (the login key) *)

and pred = private
  | True
  | Cmp of cmp * value * value
  | Is_null of value
  | Not_null of value
  | In of value * value list
  | And of pred list
  | Or of pred list
  | Not of pred
  | Exists of source * pred

and source = private { first : occ; joins : join list }

and join = private { kind : join_kind; occ : occ; on : column * column; auth : pred }
(** [on]: the joined side's column, the other side's; the occurrence's [scope] and [auth] (Staff-as: the witness pair)
    belong to the join's condition *)

and join_kind = Inner | Left

and occ = private { a : alias; t : table; scope : pred }
(** [scope]: the owner conjunct of a tenant or owned occurrence (a write target: or its own-row tie); [True] for a
    global table and for a [Gen] row of the principal roles *)

type item = It_col of string * column | It_int of string * int32 | It_max of string * column | It_min of string * column
type dir = Asc | Desc

type assign = private { col : string; v : value; refs : (string * table) option }
(** a written column, its value, and when it is a foreign key into a tenant or owned table: (the parent's key, the
    parent); a [Param] or [Const] value there has its ref check *)

type stmt = private
  | Select of { distinct : bool; src : source; items : item list; where : pred; auth : pred; order : (dir * column) list; limit : int32 option }
  | Count of { src : source; where : pred; auth : pred }
  | Update of { target : occ; set : assign list; where : pred; ref_checks : pred; auth : pred }
  | Delete of { target : occ; where : pred; auth : pred }
  | Insert of { into : table; values : assign list; returning : (string * nty) option }
      (** [values]: the owner column first when the table is a tenant's, its value the principal; [returning]: the
          identity column the step creates *)
  | Insert_select of { into : table; values : assign list; src : source; where : pred; ref_checks : pred }
(** [where]: the program's; [auth]: what authenticates the statement when its first source or target is no tenant or
    owned table, and under Staff-as the witness pair; [True] otherwise *)

type resolve = private
  | R_none  (** Minted or no principal: nothing to resolve *)
  | R_login of { row : occ; key : column; cond : pred }  (** the key of the one login row satisfying [cond] *)
  | R_staff of { cond : pred }  (** the target when [cond] (the witness pair) holds, else null *)

type body = private
  | Single of stmt
  | Batch of {
      resolve : resolve;
      key_ty : nty option;  (** the resolved principal's type *)
      guard : pred;  (** the principal is not null, and the program's guard *)
      checks : pred;  (** the ref checks of the inserts, decided before any write *)
      steps : (string option * stmt) list;  (** a named step's identity is [New name] for later steps *)
      returned : int option;
          (** the step whose identity the batch returns. [None]: the batch reports the total rows its steps
              affected, and each printer must realise that: one count per step, read right after the step, returned
              as one row from inside the guarded part, so a skipped batch (the principal unresolved, a guard or a ref
              check false) returns no row. The T-SQL printer prints [set @_c<i> = @@rowcount;] after step i and
              [select @_c1 as [c1], ..;] last inside [begin .. end] *)
    }

type query = private {
  name : string;
  texts : (principal * body) list;  (** one per case: Login, Staff-as, Minted as the policy has them; [P_none] alone without a principal *)
  params : param list;  (** the query's own, in order of first use *)
  consts : (param * string) list;
  row : (string * nty) list;  (** select/count items; the returned identity *)
  side : Sql_build.pside;  (** the policy's principal side the texts were lowered for: {!scoped_ok} checks content against it *)
}

exception Internal of string
(** a bug in nl, never a diagnostic: the caller reports [internal/ice] at the [(query ..)] form, naming the query *)

val lower : Sql_build.checked -> query
(** the only maker of every node above; asserts {!scoped_ok}. [ref_checks]: for a written foreign key whose
    parent is known ([written]) and whose value is a [(param ..)] or [(text ..)]: [exists] of the parent row by
    its key, scoped, under [is null or] for a parameter into a nullable column. *)

val scoped_ok : query -> (unit, string) result
(** the invariant a printer relies on, per text: every tenant occurrence compares its owner column with a principal
    value (or sits under a login row's [exists]), every owned occurrence has one parent [exists] per via, every write
    target is tied, every join under Staff-as carries the witness pair, every statement whose first source or target
    is unscoped is authenticated under a principal, an insert fills a tenant's owner column from the principal and
    shows each written via parameter owned, and every batch under a principal resolves it and guards on it *)

val tables : body -> string list
(** every table name a text holds (a printer's aliases avoid them, ignoring case) *)

(** For the mutation test of {!scoped_ok} only: a tree with every node of one kind removed. *)
module Mutate_for_tests : sig
  type kind =
    | Occ_scope
    | Join_auth
    | Stmt_auth
    | Guard_principal
    | Owner_fill
    | Ref_checks
    | Resolve
    | Drop_credentials  (** a principal row's login match conjuncts *)
    | Drop_require  (** a principal row's require conjuncts *)
    | Swap_principal  (** an owner tie's or fill's principal reference, for another parameter *)
    | Empty_login_where  (** a login row's where down to its tie *)
    | Alter_witness  (** the staff witness's staff match, the target row's key *)
    | Relabel_unscoped of role
        (** every occurrence of no principal role, labelled with this principal role, its scope
            dropped *)
    | Relabel_table  (** every principal-role occurrence moved to another table of the query (or a fabricated one) *)

  val drop : kind -> query -> query
end
