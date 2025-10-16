val graph_eq : EquationTree.t -> float -> float -> unit
(** [graph_eq] graphs the function on the given domain*)

val init : unit -> unit
(** [init] Initializes the grapher window*)

val quit : unit -> unit
(** [quit] quits from the grapher and closes it*)

val ymin : ('a * 'b) list -> 'b
(** [ymin] finds the minimum y coordinate from a list of points*)

val ymax : ('a * 'b) list -> 'b
(** [ymax] finds the maximum y coordinate from a list of points*)

val ymin_of_graphs : ('a * float) list list -> float
(** [ymin_of_graphs] finds the minimum y coordinate from a list of lists of
    points for different functions*)

val ymax_of_graphs : ('a * float) list list -> float
(** [ymax_of_graphs] finds the maximum y coordinate from a list of lists of
    points for different functions*)

val sidespace : float -> float -> float list
(** [sidespace] finds the x coordinate for each individual point to be
    represented on the domain*)

val upspace : float -> float -> float list
(** [upspace] finds the y coordinate for each individual point to be represented
    on the range *)
