type operator
(** [operator] represents a pair that includes the operators signature(what it
    looks like) and the action the operator performs*)

(** [term] represents the most basic functions that exist, a constant or the
    identity function *)
type term =
  | Constant of float
  | Identity

type t
(** [t] represents an equation tree. *)

val to_string : t -> string
(** [to_string] is the string representation of an equation tree. *)

val make_tree : string -> t -> t -> t
(** [make_tree] returns an equation tree that combines 2 trees and a given
    operator such that the operator is the top node and the 2 trees are its
    children. *)

val make_unary_tree : string -> t -> t
(** [make_unary_tree] returns an equation tree that combines 1 tree and a given
    operator such that the operator is the top node and the 1 tree is its child.
*)

val make_leaf : term -> t
(** [make_leaf] returns an equation tree that is just a Leaf encapsulating a
    given term. *)

val eval : t -> float -> float
(** [eval] evaluates the equation tree given some value . *)

val all_functions : (t * bool * int) list ref
