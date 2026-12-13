(*
 * line.ml
 * -----------
 * Copyright : (c) 2025 - 2026, smaji.org
 * Copyright : (c) 2025 - 2026, ZAN DoYe <zandoye@gmail.com>
 * Licence   : GPL2
 *
 * This file is a part of Smaji_glyph_path.
 *)

open! Bugfix

type point= Point.t

(*
  A line is a point on it plus a non-zero direction vector.
  The invariant vec <> zero is enforced by all constructors below.
  *)
type t= {
  origin: point;
  vec: point;
}

let create (origin:point) (vec:point)=
  if vec.x = 0. && vec.y = 0. then
    invalid_arg "zero vector is invalid"
  else
    { origin; vec }

let get_point (t:t)= t.origin

let get_vec (t:t)= t.vec

let is_vertical (t:t)= t.vec.x = 0.

let is_horizontal (t:t)= t.vec.y = 0.

let slope (t:t)=
  if t.vec.x = 0. then
    None
  else
    Some (t.vec.y /. t.vec.x)

(* constructors *)

let of_slope_yox slope point=
  (* y = slope * x + b, direction (1, slope) *)
  create point { x= 1.; y= slope }

let of_slope_xoy slope point=
  (* x = slope * y + b, direction (slope, 1) *)
  create point { x= slope; y= 1. }

let of_slope ~x ~y point=
  (* any direction, axis aligned cases included *)
  create point { x; y }

let of_vec_point ~vec point=
  create point vec

let of_points (a:point) (b:point)=
  if a = b then
    invalid_arg "the two points are the same"
  else
    let open Point.Ops in
    create a (b - a)

let to_string (t:t)= Printf.sprintf "{ origin: %s; vec: %s }"
  (Point.to_string t.origin) (Point.to_string t.vec)

(* intersection *)

type intersection=
  | Point of point
  | Line of t
  | None

(* the z component of the cross product of two 2d vectors *)
let cross (v1:point) (v2:point)=
  v1.x *. v2.y -. v1.y *. v2.x

let intersection (l1:t) (l2:t)=
  let open Point.Ops in
  let d= l2.origin - l1.origin in
  let denom= cross l1.vec l2.vec in
  if denom = 0. then
    (* parallel: the lines coincide iff d is also parallel to l1.vec *)
    if cross d l1.vec = 0. then
      Line l1
    else
      None
  else
    (* solve l1.origin + t * l1.vec = l2.origin + s * l2.vec
     * crossing both sides with l2.vec gives t = (d x l2.vec) / (l1.vec x l2.vec) *)
    let t= (cross d l2.vec) /. denom in
    Point (l1.origin + t *> l1.vec)

let get_intersection_point= function
  | Point point-> point
  | Line _ | None-> invalid_arg "parallel lines"

(* vector utils *)

let vector_len (vec:point)=
  Float.sqrt(vec.x *. vec.x +. vec.y *. vec.y)

let extended_vec (vec:point) len=
  let vec_len= vector_len vec in
  let x= len *. (vec.x /. vec_len)
  and y= len *. (vec.y /. vec_len) in
  Point.{ x;y }

let extended_angle ~radian length=
  let x= cos radian *. length
  and y= sin radian *. length in
  Point.{ x;y }

let unit_vector (vec:point)=
  if vec.x = 0. && vec.y = 0. then
    invalid_arg "zero vector is invalid"
  else
    let len= vector_len vec in
    Point.{ x= vec.x /. len; y= vec.y /. len }

let vector_sum= Point.(List.fold_left Ops.(+) zero)

let vector_mean l=
  match l with
  | []-> Point.zero
  | _->
  let open Point in
  let (count, sum)= List.fold_left
    (fun (c, acc) vec->
      (c+.1., Point.Ops.(+) acc vec))
    (0., Point.zero) l
  in
  { x= sum.x /. count; y= sum.y /. count }
