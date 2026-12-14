(*
 * point.ml
 * -----------
 * Copyright : (c) 2025 - 2026, smaji.org
 * Copyright : (c) 2025 - 2026, ZAN DoYe <zandoye@gmail.com>
 * Licence   : GPL2
 *
 * This file is a part of Smaji_glyph_path.
 *)


open! Bugfix

type cell = float
type t= {
  x: cell;
  y: cell;
}

let abs t= {
  x= abs_float(t.x);
  y= abs_float(t.y);
}

let zero= {
  x= 0.;
  y= 0.;
}

let to_tuple p=
  (p.x, p.y)
let of_tuple (x,y)= {x;y}

module Ops = struct
  let ( *> ) f p= { x= f *. p.x; y= f *. p.y }
  let ( /> ) f p=
    if p.x = 0. then invalid_arg "division by zero (x)" else
    if p.y = 0. then invalid_arg "division by zero (y)" else
    { x= f /. p.x; y= f /. p.y }
  let ( *< ) = Fun.flip ( *> )
  let ( /< ) p f=
    if f = 0. then invalid_arg "division by zero" else
    { x= p.x /. f; y= p.y /. f}

  let ( + ) p1 p2= { x= p1.x+.p2.x; y= p1.y+.p2.y }
  let ( - ) p1 p2= { x= p1.x-.p2.x; y= p1.y-.p2.y }
  let ( * ) p1 p2= { x= p1.x*.p2.x; y= p1.y*.p2.y }
  let ( / ) p1 p2=
    if p2.x = 0. then invalid_arg "division by zero (x)" else
    if p2.y = 0. then invalid_arg "division by zero (y)" else
    { x= p1.x/.p2.x; y= p1.y/.p2.y }
end

let to_string p= Printf.sprintf "(%s,%s)"
  (string_of_float p.x)
  (string_of_float p.y)

let neg p= { x= (-. p.x); y= (-. p.y) }

let distance ?(from={x=0.;y=0.}) (p2:t)=
  let open Ops in
  let difference= (p2 - from) in
  let x= difference.x
  and y= difference.y in
  x *. x +. y *. y |> Float.sqrt

let length_and_last points=
  let rec length acc prev points=
    match points with
    | []->
      acc, Some prev
    | point::tl->
      let acc= acc +. distance ~from:prev point in
      length acc point tl
  in
  match points with
  | fst::snd::tl-> length 0. fst (snd::tl)
  | [point]-> 0., Some point
  | []-> 0., None

let length points=
  let length, _last= length_and_last points in
  length

let perimeter points=
  match length_and_last points with
  | acc, Some last->
    let hd= List.hd points in
    acc +. distance ~from:hd last
  | acc, None-> acc

let radian vec=
  if vec = zero then invalid_arg "zero vector" else
  let length= distance vec in
  let calc v= acos (v.x /. length) in
  if vec.y >= 0. then
    calc vec
  else
    Float.pi
    +. calc {
      x= -. vec.x;
      y= -. vec.y;
    }

let rotate ~radian:_radian p=
  let c= cos _radian and s= sin _radian in
  { x= c *. p.x -. s *. p.y; y= s *. p.x +. c *. p.y }
