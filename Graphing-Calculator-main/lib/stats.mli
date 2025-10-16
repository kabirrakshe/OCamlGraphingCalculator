val count : float list -> float
(** [count] determines the number of elements in a given float list. Requires:
    all values are floats and list is not empty. *)

val total : float list -> float
(** [total] sums all the elements in a given float list. Requires: all values
    are floats and list is not empty. *)

val geomean : float list -> float
(** [geomean] finds the geometric mean of a given float list. Requires: all
    values are non-negative floats and list is not empty. *)

val harmean : float list -> float
(** [harmean] finds the harmonic mean of a given float list. Requires: all
    values are strictly positive floats and list is not empty. *)

val rms : float list -> float
(** [rms] computes the root mean square (quadratic mean) of a given float list.
    Requires: all values are floats and list is not empty. *)

val mean : float list -> float
(** [mean] finds the arithmetic mean of a given float list. Requires: all values
    are floats and list is not empty. *)

val med : float list -> float
(** [med] finds the median of a given float list. Requires: all values are
    floats and list is not empty. *)

val min : float list -> float
(** [min] finds the minimum value in a given float list (can be unsorted).
    Requires: all values are floats and list is not empty. *)

val max : float list -> float
(** [max] finds the maximum value in a given float list (can be unsorted).
    Requires: all values are floats and list is not empty. *)

val quartile : float list -> float -> float
(** [quartile] takes a given quartile as input and computes that quartile from
    the given float list. Requires: given quartile is 1., 2., or 3., and list is
    not empty. *)

val quantile : float list -> float -> float
(** [quantile] finds the number in the given quantile of the given float list.
    Requires: all values are floats, list is not empty, and given quantile goes
    from 0.0 to 1.0 (inclusive). *)

val stdev : float list -> float
(** [stdev] finds the sample standard deviation of a given float list. Requires:
    all values are floats and list is not empty. *)

val stdevp : float list -> float
(** [stdevp] finds the population standard deviation of a given float list.
    Requires: all values are floats and list is not empty. *)

val var : float list -> float
(** [var] finds the sample variation of a given float list. Requires: all values
    are floats and list has at least two elements. *)

val varp : float list -> float
(** [varp] finds the population variation of a given float list. Requires: all
    values are floats and list has at least two elements. *)

val mad : float list -> float
(** [mad] finds the mean absolute deviation of a given float list. Requires: all
    values are floats and list is not empty. *)

val cov : float list -> float list -> float
(** [cov] finds the sample covariance of two given float lists. Requires: all
    values are floats, lists have at least two elements each, and lists have
    same size. *)

val covp : float list -> float list -> float
(** [covp] finds the population covariance of two given float lists. Requires:
    all values are floats, lists have at least two elements each, and lists have
    same size. *)

val pearson : float list -> float list -> float
(** [pearson] finds the Pearson coefficient of two given float lists. Requires:
    all values are floats, lists have same size, and lists have at least two
    elements each. *)

val spearman : float list -> float list -> float
(** [pearson] finds the Spearman coefficient of two given float lists. Requires:
    all values are floats, lists have same size, and lists have at least two
    elements each. *)

val stats : float list -> string
(** [stats] returns a message containing the basic statistics of a given float
    list: minimum, median, mean, maximum, and 1st and 2nd quartiles. Requires:
    all values are floats and list is not empty. *)

val linreg : float list -> float list -> float list list
(** [linreg] returns a list of the data needed to form a line of best fit based
    on linear regression (r, r^2, y-intercept, and slope) and a list of
    residuals corresponding to the same order that the x-intercepts were
    inputted. Requires: all values are floats, lists are not empty, and lists
    have same size. *)
