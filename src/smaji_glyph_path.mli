(*
 * smaji_glyph_path.mli
 * -----------
 * Copyright : (c) 2023 - 2026, smaji.org
 * Copyright : (c) 2023 - 2026, ZAN DoYe <zandoye@gmail.com>
 * Licence   : GPL2
 *
 * This file is a part of Smaji_glyph_path.
 *)

(** A closed path is an outline. In a glif file, all its contours, by definition, are outlines. *)

module Bugfix = Bugfix
(** alter a behavior in the stdlib which in most cases is illegal outside the ocaml world *)

module Point = Point
(** Module used for basic point data structure *)

module Path = Path
(** Module used for basic path data structure *)

module Svg = Svg
(** Module used for svg path *)

module Glif = Glif
(** Module used for glif outline *)

module Bezier = Bezier
(** Module used for bezier curve plotting *)

module Matrix = Matrix
(** 2d matrix utils *)

module Line = Line
(** 2d line utils *)

module Utils = Utils
(** Internal general utils *)

val glif_of_svg : ?name:string -> Svg.t -> Glif.t option
(** Convert from svg to glif *)

val glif_of_svg_exn : ?name:string -> Svg.t -> Glif.t
(** Convert from svg to glif, raising an exception if the conversion fails *)

val svg_of_glif : Glif.t -> Svg.t
(** Convert from glif to svg.
  glif composition is not supported in this low level library,
  please visit project smaji_gsd or smaji_god for more information. *)

