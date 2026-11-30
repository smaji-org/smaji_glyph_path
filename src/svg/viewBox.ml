(*
 * viewBox.ml
 * -----------
 * Copyright : (c) 2023 - 2026, smaji.org
 * Copyright : (c) 2023 - 2026, ZAN DoYe <zandoye@gmail.com>
 * Licence   : GPL2
 *
 * This file is a part of Smaji_glyph_path.
 *)

open! Bugfix

type t= {
  min_x: float;
  min_y: float;
  width: float;
  height: float;
}

module Parser = struct
  open Utils.MiniParsec

  let ( let* )= bind

  let string_of_cl cl= String.concat "" (List.map (String.make 1) cl)

  let space= char ' ' <|> char '\t' <|> (newline |>> (fun _-> '\n'))

  let spaces= many space

  let spaces1= many1 space

  let number_sep= spaces >> option (char ',') >> spaces

  let svg_number=
    let fractional= char '.' >> many1 num_dec |>> (fun cl-> string_of_cl ('.'::cl)) |>> float_of_string in
    let integer= many1 num_dec |>> string_of_cl |>> float_of_string in
    let complete=
      let* i= integer in
      let* f= fractional in
      return (i +. f)
    and i= integer << option (char '.')
    and f= fractional in
    complete <|> i <|> f

  let float1=
    let* sign= option ((char '-') <|> (char '+')) in
    let* svg_number= svg_number in
    let* e= option (
      (char 'e' <|> char 'E') >>
      let* sign= option ((char '-') <|> (char '+')) in
      let* exp= many1 num_dec in
      let sign=
        match sign with
        | None-> 1.
        | Some c-> if c = '-' then -1. else 1.
      in
      let exp= exp |> string_of_cl |> float_of_string in
      return (Float.pow 10. (sign *. exp))
      )
    in
    let neg=
      match sign with
      | None-> false
      | Some c-> c = '-'
    in
    let e=
      match e with
      | None-> 1.
      | Some e-> e
    in
    let result= e *. (if neg then -. svg_number else svg_number) in
    return result

  let float4=
    let* point1= float1 in
    let* _= number_sep in
    let* point2= float1 in
    let* _= number_sep in
    let* point3= float1 in
    let* _= number_sep in
    let* point4= float1 in
    return (point1, point2, point3, point4)

  let viewBox=
    let* _= spaces in
    let* (min_x, min_y, width, height)= float4 in
    return {
      min_x;
      min_y;
      width;
      height;
    }
end

let of_string str=
  match Utils.MiniParsec.parse_string Parser.viewBox str with
  | Ok (viewBox, _)-> Some viewBox
  | Error _-> None

let to_string_hum t=
  Printf.sprintf "{min_x: %s; min_y: %s; width: %s; height: %s}"
    (string_of_float t.min_x)
    (string_of_float t.min_y)
    (string_of_float t.width)
    (string_of_float t.height)

let to_string_svg t=
  Printf.sprintf "%s,%s %s,%s"
    (string_of_float t.min_x)
    (string_of_float t.min_y)
    (string_of_float t.width)
    (string_of_float t.height)

