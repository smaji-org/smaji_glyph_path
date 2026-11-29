(*
 * smaji_glyph_path.ml
 * -----------
 * Copyright : (c) 2023 - 2026, smaji.org
 * Copyright : (c) 2023 - 2026, ZAN DoYe <zandoye@gmail.com>
 * Licence   : GPL2
 *
 * This file is a part of Smaji_glyph_path.
 *)

open! Bugfix

module Point = Point
module Path= Path
module Svg= Svg
module Glif= Glif
module Bezier = Bezier
module Utils= Utils
module Matrix = Matrix
module Line = Line
module Bugfix = Bugfix

let glif_of_svg_exn (svg:Svg.t)=
  let name= ""
  and format= 2
  and formatMinor= 0
  and advance=
    let width= svg.viewBox.width
    and height= svg.viewBox.height in
    Glif.{ width; height }
  and unicodes= []
  and elements=
    let[@tail_mod_cons] rec trace ~prev subs=
      match subs with
      | []-> []
      | sub::tl->
        let identifier= None
        and last= Path.get_end (Svg_path.sub_to_path ~prev sub)
        and points= sub
          |> Svg_path.sub_to_path ~prev
          |> Glif.points_of_path
        in
        Glif.Contour { identifier; points } :: trace ~prev:last tl
    in
    svg.paths
      |> List.map @@ trace ~prev:Point.zero
      |> List.concat
  in
  Glif.{
    name;
    format;
    formatMinor;
    advance;
    unicodes;
    elements
  }

let glif_of_svg (svg:Svg.t)=
  try Some (glif_of_svg_exn svg) with
  | Invalid_argument _-> None


let svg_of_glif (glif:Glif.t)=
  let viewBox= Svg.ViewBox.{
    min_x= 0.;
    min_y= 0.;
    width= glif.advance.width;
    height= glif.advance.height;
    }
  in
  let paths= glif.elements
    |> List.filter_map @@ function
      | Glif.Component _component-> None
      (* glif composition is not supported in this low level library,
         please visit project smaji_gsd or smaji_god for more information. *)
      | Glif.Contour contour-> contour.points
        |> Glif.outline_of_points
        |> Option.map @@ fun outline-> [Svg_path.sub_of_path outline]
  in
  Svg.{ viewBox; paths }

