(*
 * point.mli
 * -----------
 * Copyright : (c) 2025 - 2026, smaji.org
 * Copyright : (c) 2025 - 2026, ZAN DoYe <zandoye@gmail.com>
 * Licence   : GPL2
 *
 * This file is a part of Smaji_glyph_path.
 *)


type cell = float
type t = { x : cell; y : cell }

val abs : t -> t
(** [abs x] is the absolute value of [x]. *)

val distance : ?from:t -> t -> float
(** [distance ?from to_] is the distance between [from] and [to_]. [from] is the original point if not specified. *)

val length : t list -> float
(** [length points] is the length of the path described by the sequential points in [points] *)

val perimeter : t list -> float
(** [perimeter points] is the perimeter of the path described by the sequential points in [points]. This function treats the given points as a closed path. That is, the first and last points will be connected before the calculation is performing. *)

val radian : t -> cell
(** [radian p] is the radian angle of [p].
  The result lies in [0, 2 * Float.pi); [Invalid_argument] is raised if [p] is the zero vector. *)

val rotate : radian:cell -> t -> t
(** [rotate ~radian p] return the [radian] rotated vector. *)

val zero : t
(** The zero point. *)

val to_tuple : t -> cell * cell
val of_tuple : cell * cell -> t
val to_string : t -> string
val neg : t -> t
(** [neg p] is the negative point of [p]. *)

module Ops : sig
  val ( + ) : t -> t -> t
  val ( - ) : t -> t -> t
  val ( * ) : t -> t -> t
  val ( / ) : t -> t -> t
  val ( *> ) : cell -> t -> t
  val ( /> ) : cell -> t -> t
  val ( *< ) : t -> cell -> t
  val ( /< ) : t -> cell -> t
end

