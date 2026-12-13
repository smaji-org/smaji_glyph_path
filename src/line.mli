(*
 * line.mli
 * -----------
 * Copyright : (c) 2025 - 2026, smaji.org
 * Copyright : (c) 2025 - 2026, ZAN DoYe <zandoye@gmail.com>
 * Licence   : GPL2
 *
 * This file is a part of Smaji_glyph_path.
 *)

(** {1 General 2d line}
  A line is represented by a point on the line plus a non-zero direction vector.
  *)

type point = Point.t

type t
(** The type of 2d line, consisting of a point on the line and a non-zero direction vector. *)

val create : point -> point -> t
(** [create origin vec] creates a line through [origin] with direction [vec]. Raises [Invalid_argument] if [vec] is the zero vector. *)

val get_point : t -> point
(** [get_point t] returns a point on the line [t]. *)

val get_vec : t -> point
(** [get_vec t] returns the non-zero direction vector of the line [t]. *)

val is_vertical : t -> bool
(** [is_vertical t] is [true] iff the direction vector of [t] is parallel to the y-axis, i.e. [t] is a vertical line. *)

val is_horizontal : t -> bool
(** [is_horizontal t] is [true] iff the direction vector of [t] is parallel to the x-axis, i.e. [t] is a horizontal line. *)

val slope : t -> float option
(** [slope t] returns the slope dy/dx of the line [t], or [None] if [t] is vertical (the slope is then infinite and has no float representation). *)

(** {2 Constructors } *)

val of_slope_yox : float -> point -> t
(** [of_slope_yox slope point] creates a line through [point] with slope dy/dx = [slope] (y = slope * x + b form). *)

val of_slope_xoy : float -> point -> t
(** [of_slope_xoy slope point] creates a line through [point] with slope dx/dy = [slope] (x = slope * y + b form). *)

val of_slope : x:float -> y:float -> point -> t
(** [of_slope ~x ~y point] creates a line through [point] whose direction vector is [(x, y)]. Unlike [Line.of_slope], the axis-aligned cases (x = 0. or y = 0.) need no special handling. Raises [Invalid_argument] if both [x] and [y] are zero. *)

val of_vec_point : vec:point -> point -> t
(** [of_vec_point ~vec point] is an alias of [create point vec]. Raises [Invalid_argument] if [vec] is the zero vector. *)

val of_points : point -> point -> t
(** [of_points a b] creates the line through [a] and [b].
  Raises [Invalid_argument] if [a] and [b] are the same point. *)

val to_string : t -> string
(** The written representation of the line [t]. *)

(** {2 Intersection } *)

type intersection=
  | Point of point
  (** The single intersection point of two lines *)
  | Line of t
  (** The two lines are the same line *)
  | None
  (** The two lines are parallel and distinct *)

val get_intersection_point : intersection -> point
(** [get_intersection_point i] returns the intersection point.
  Raises [Invalid_argument] if [i] is [Line] or [None]. *)

val intersection : t -> t -> intersection
(** [intersection l1 l2] returns the intersection of the lines [l1] and [l2].
  Parallelism is detected via the cross product of the two direction vectors with a relative tolerance: two vectors are considered parallel when [abs (cross v1 v2) <= 1e-12 *. len v1 *. len v2]. *)

(** {2 Vector utils } *)

val vector_len : point -> float
(** [vector_len vec] returns the euclidean length of the vector [vec]. *)

val extended_vec : point -> float -> point
(** [extended_vec vec len] returns the vector in the direction of [vec] with length [len]. *)

val extended_angle : radian:float -> float -> point
(** [extended_angle ~radian length] returns the vector of length [length] pointing at angle [radian]. *)

val unit_vector : point -> point
(** [unit_vector vec] returns the unit vector in the direction of [vec].
  Raises [Invalid_argument] if [vec] is the zero vector. *)

val vector_sum : point list -> point
(** [vector_sum l] returns the sum of the vectors in [l]. *)

val vector_mean : point list -> point
(** [vector_mean l] returns the mean vector of the vectors in [l]. The zero vector is returned for the empty list. *)
