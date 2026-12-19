(* The filesystem helpers of nl build (stamp, tree, build, tree guard): every test is lstat-based unless
   named otherwise, and no walk follows a symlink. *)

val exists : string -> bool                      (* lstat: a dangling symlink exists *)
val is_link : string -> bool
val is_dir : string -> bool                      (* stat: a symlink to a directory is one *)
val is_real_dir : string -> bool                 (* lstat: a directory, not a symlink to one *)
val read : string -> string                      (* raises Sys_error *)
val read_opt : string -> string option
val write : string -> string -> unit             (* creates the parent directories *)
val mkdir_p : string -> unit
val rm_rf : string -> unit                       (* best effort, never follows a symlink *)

type kind = File | Link | Dir

(* every entry under [dir] as (relative path, kind), sorted bytewise, directories included; a symlink is
   listed as [Link] and never descended into; an unreadable directory is listed but not entered *)
val walk : string -> (string * kind) list

(* an exception's OS text, cut to 40 bytes, for a message of at most 160 bytes *)
val os_message : exn -> string
