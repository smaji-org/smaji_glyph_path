(*
 * test.ml
 * -----------
 * Copyright : (c) 2023 - 2026, smaji.org
 * Copyright : (c) 2023 - 2026, ZAN DoYe <zandoye@gmail.com>
 * Licence   : GPL2
 *
 * This file is a part of Smaji_glyph_path.
 *)

open Smaji_glyph_path
open Bugfix

(* {2 Test helpers} *)

let near a b= Float.abs (a -. b) <= 1e-9

let check name b=
  if not b then invalid_arg ("check failed: " ^ name)

let check_point name (p1:Point.t) (p2:Point.t)=
  check name (near p1.Point.x p2.Point.x && near p1.Point.y p2.Point.y)

let expect_invalid_arg name (f:unit -> unit)=
  let raised=
    try ignore (f ()); false
    with Invalid_argument _-> true
  in
  check (name ^ " should raise Invalid_argument") raised

(* {2 Point} *)

module TestPoint = struct
  open Point

  let%expect_test "ops"=
    let p= {x= 1.; y= 2.}
    and q= {x= 3.; y= 4.} in
    Printf.printf "%s %s %s %s\n"
      (Ops.(to_string (p + q)))
      (Ops.(to_string (q - p)))
      (Ops.(to_string (p * q)))
      (Ops.(to_string ({x= 6.; y= 4.} / {x= 2.; y= 2.})));
    Printf.printf "%s %s %s %s\n"
      (Ops.(to_string (2. *> p)))
      (Ops.(to_string (2. /> p)))
      (Ops.(to_string (p *< 2.)))
      (Ops.(to_string ({x= 6.; y= 4.} /< 2.)));
    (* abs / neg / tuple roundtrip *)
    Printf.printf "%s %s %s\n"
      (to_string (abs {x= -3.; y= 4.}))
      (to_string (neg {x= -3.; y= 4.}))
      (to_string (of_tuple (to_tuple {x= 1.5; y= -2.5})));
    [%expect {|
      (4.0,6.0) (2.0,2.0) (3.0,8.0) (3.0,2.0)
      (2.0,4.0) (2.0,1.0) (2.0,4.0) (3.0,2.0)
      (3.0,4.0) (3.0,-4.0) (1.5,-2.5)|}]

  let%expect_test "distance length perimeter"=
    let o= {x= 0.; y= 0.}
    and a= {x= 3.; y= 4.} in
    Printf.printf "%s %s\n"
      (string_of_float (distance a))          (* 5 *)
      (string_of_float (distance ~from:o a)); (* 5 *)
    Printf.printf "%s %s\n"
      (string_of_float (length [o; a]))               (* 5 *)
      (string_of_float (perimeter [o; {x= 3.; y= 0.}; a])); (* 3 + 4 + 5 = 12 *)
    [%expect {|
      5.0 5.0
      5.0 12.0|}]

  let%expect_test "radian"=
    let pi= Float.pi in
    ListLabels.iter
      [ ({x= 1.; y= 0.}, 0.);
        ({x= 0.; y= 1.}, pi /. 2.);
        ({x= -1.; y= 0.}, pi);
        ({x= 0.; y= -1.}, 3. *. pi /. 2.) ]
      ~f:(fun (v, expect)->
        let r= radian v in
        check "radian value" (near r expect);
        check "radian range" (0. <= r && r < 2. *. pi));
    print_endline "radian checked";
    expect_invalid_arg "radian zero" (fun ()-> ignore (radian zero));
    [%expect {| radian checked|}]

  let%expect_test "rotate"=
    let r= rotate ~radian:(Float.pi /. 2.) {x= 1.; y= 0.} in
    check_point "rotate 90" r {x= 0.; y= 1.};
    let r2= rotate ~radian:Float.pi {x= 1.; y= 2.} in
    check_point "rotate 180" r2 {x= -1.; y= -2.};
    print_endline "rotate checked";
    [%expect {| rotate checked|}]

  (* known limitation: division raises when ANY component of the divisor is
   * zero, even if the other component is valid *)
  let%expect_test "division by a zero component raises"=
    expect_invalid_arg "{1,2} / {0,1}"
      (fun ()-> ignore (Ops.({x= 1.; y= 2.} / {x= 0.; y= 1.}) : Point.t));
    print_endline "division checked";
    [%expect {| division checked|}]
end

(* {2 Line} *)

module TestLine = struct
  open Line

  let%expect_test "create and accessors"=
    let o= Point.{x= 1.; y= 2.}
    and v= Point.{x= 3.; y= 4.} in
    let l= create o v in
    check_point "get_point" (get_point l) o;
    check_point "get_vec" (get_vec l) v;
    expect_invalid_arg "create with zero vector"
      (fun ()-> ignore (create o Point.zero : Line.t));
    expect_invalid_arg "of_points with equal points"
      (fun ()-> ignore (of_points o o : Line.t));
    print_endline "line created";
    [%expect {| line created|}]

  let%expect_test "orientation and slope"=
    check "vertical" (is_vertical (of_slope ~x:0. ~y:5. Point.zero));
    check "not vertical" (not (is_vertical (of_slope ~x:1. ~y:0. Point.zero)));
    check "horizontal" (is_horizontal (of_slope ~x:7. ~y:0. Point.zero));
    check "not horizontal" (not (is_horizontal (of_slope ~x:0. ~y:7. Point.zero)));
    (match slope (of_slope ~x:2. ~y:4. Point.zero) with
    | Some k-> check "slope 2" (near k 2.)
    | None-> failwith "slope should not be None");
    (match slope (of_slope ~x:0. ~y:1. Point.zero) with
    | None-> ()
    | Some _-> failwith "vertical line slope should be None");
    (* y = 2x + 1: direction is (1, slope) *)
    check_point "of_slope_yox" (get_vec (of_slope_yox 2. Point.zero))
      Point.{x= 1.; y= 2.};
    (* x = 2y + 1: direction is (slope, 1) *)
    check_point "of_slope_xoy" (get_vec (of_slope_xoy 2. Point.zero))
      Point.{x= 2.; y= 1.};
    print_endline "orientation checked";
    [%expect {| orientation checked|}]

  let%expect_test "intersection"=
    (* l1 is the x-axis, l2 the vertical line x = 5: they cross at (5, 0) *)
    let l1= of_slope ~x:1. ~y:0. Point.{x= 0.; y= 0.}
    and l2= of_slope ~x:0. ~y:1. Point.{x= 5.; y= 1.} in
    (match intersection l1 l2 with
    | Point p-> check_point "crossing" p Point.{x= 5.; y= 0.}
    | _-> failwith "should cross");
    (* coincident: same line, different direction *)
    let l3= of_slope ~x:1. ~y:0. Point.{x= 5.; y= 0.} in
    (match intersection l1 l3 with
    | Line _-> ()
    | _-> failwith "should be coincident");
    (* parallel distinct *)
    let l4= of_slope ~x:1. ~y:0. Point.{x= 0.; y= 2.} in
    (match intersection l1 l4 with
    | None-> ()
    | _-> failwith "should be parallel distinct");
    (* mathematically parallel, cross product non-zero only by rounding *)
    let l5= of_slope ~x:1. ~y:3. Point.zero
    and l6= of_slope ~x:0.1 ~y:0.3 Point.{x= 10.; y= 20.} in
    (match intersection l5 l6 with
    | None-> ()
    | _-> failwith "should be parallel (relative tolerance)");
    (* get_intersection_point accepts only the Point case *)
    expect_invalid_arg "get_intersection_point None"
      (fun ()-> ignore (get_intersection_point (intersection l1 l4) : Point.t));
    print_endline "intersection checked";
    [%expect {| intersection checked|}]

  let%expect_test "vector utils"=
    check "vector_len" (near (vector_len Point.{x= 3.; y= 4.}) 5.);
    check_point "unit_vector" (unit_vector Point.{x= 3.; y= 4.})
      Point.{x= 0.6; y= 0.8};
    check_point "extended_vec" (extended_vec Point.{x= 1.; y= 0.} 5.)
      Point.{x= 5.; y= 0.};
    check_point "extended_angle" (extended_angle ~radian:0. 5.)
      Point.{x= 5.; y= 0.};
    check_point "vector_sum"
      (vector_sum [Point.{x= 1.; y= 2.}; Point.{x= 3.; y= 4.}])
      Point.{x= 4.; y= 6.};
    check_point "vector_mean"
      (vector_mean [Point.{x= 0.; y= 0.}; Point.{x= 2.; y= 4.}])
      Point.{x= 1.; y= 2.};
    check_point "vector_mean empty" (vector_mean []) Point.zero;
    expect_invalid_arg "unit_vector zero"
      (fun ()-> ignore (unit_vector Point.zero : Point.t));
    print_endline "vector utils checked";
    [%expect {| vector utils checked|}]
end

(* {2 Matrix} *)

module TestMatrix = struct
  open Matrix

  let%expect_test "apply rotations"=
    let p= Point.{x= 1.; y= 0.} in
    check_point "clockwise_90" (apply clockwise_90 p) Point.{x= 0.; y= 1.};
    check_point "anticlock_90" (apply anticlock_90 p) Point.{x= 0.; y= -1.};
    check_point "clockwise_180" (apply clockwise_180 p) Point.{x= -1.; y= 0.};
    check_point "anticlock_180" (apply anticlock_180 p) Point.{x= -1.; y= 0.};
    (* degree form matches radian form up to rounding *)
    let q= apply (clockwise_d ~degree:90.) p in
    check_point "clockwise_d 90" q Point.{x= 0.; y= 1.};
    print_endline "rotations checked";
    [%expect {| rotations checked|}]

  let%expect_test "multiplication and inverse"=
    (* clockwise_90 * clockwise_90 = clockwise_180, exactly *)
    check "clockwise_90^2 = clockwise_180"
      ((clockwise_90 * clockwise_90) = clockwise_180);
    (* clockwise then anticlockwise is the identity *)
    let m= clockwise ~radian:1. * anticlock ~radian:1. in
    check_point "m * m^-1 = identity" (apply m Point.{x= 2.; y= 3.})
      Point.{x= 2.; y= 3.};
    print_endline "multiplication checked";
    [%expect {| multiplication checked|}]
end

(* {2 Bezier} *)

module TestBezier = struct
  open Bezier

  let%expect_test "lerp"=
    let p0= Point.{x= 0.; y= 0.}
    and p1= Point.{x= 0.; y= 10.}
    and p2= Point.{x= 10.; y= 0.}
    and p3= Point.{x= 10.; y= 10.} in
    check_point "lerp1 0" (lerp1 p0 p1 0.) p0;
    check_point "lerp1 1" (lerp1 p0 p1 1.) p1;
    check_point "lerp1 1/2" (lerp1 p0 p1 0.5) Point.{x= 0.; y= 5.};
    check_point "lerp2 0" (lerp2 p0 p1 p2 0.) p0;
    check_point "lerp2 1" (lerp2 p0 p1 p2 1.) p2;
    check_point "lerp2 1/2" (lerp2 p0 p1 p2 0.5) Point.{x= 2.5; y= 5.};
    check_point "lerp3 0" (lerp3 p0 p1 p2 p3 0.) p0;
    check_point "lerp3 1" (lerp3 p0 p1 p2 p3 1.) p3;
    (* p0=(0,0) p1=(0,10) p2=(10,0) p3=(10,10): B(1/2) = (5, 5) *)
    check_point "lerp3 1/2" (lerp3 p0 p1 p2 p3 0.5) Point.{x= 5.; y= 5.};
    check_point "lerp 2 points" (lerp [p0; p1] 0.5) Point.{x= 0.; y= 5.};
    expect_invalid_arg "lerp one point" (fun ()-> ignore (lerp [p0] 0.5 : Point.t));
    expect_invalid_arg "lerp1 out of range" (fun ()-> ignore (lerp1 p0 p1 1.5 : Point.t));
    print_endline "lerp checked";
    [%expect {| lerp checked|}]

  let%expect_test "plot"=
    let p0= Point.{x= 0.; y= 0.}
    and p1= Point.{x= 0.; y= 10.}
    and p2= Point.{x= 10.; y= 0.}
    and p3= Point.{x= 10.; y= 10.} in
    let q2= plot2 ~s:4 p0 p1 p2 in
    check "plot2 length" (List.length q2 = 5);
    check_point "plot2 first" (List.hd q2) p0;
    check_point "plot2 last" (List.rev q2 |> List.hd) p2;
    let q3= plot3 ~s:8 p0 p1 p2 p3 in
    check "plot3 length" (List.length q3 = 9);
    let q= plot ~s:2 [p0; p1; p2] in
    check "plot length" (List.length q = 3);
    check "plot2 default steps" (List.length (plot2 p0 p1 p2) = 33);
    check "plot_cubic is plot3" (plot_cubic ~s:3 p0 p1 p2 p3 = plot3 ~s:3 p0 p1 p2 p3);
    expect_invalid_arg "plot2 ~s:0" (fun ()-> ignore (plot2 ~s:0 p0 p1 p2 : Point.t list));
    expect_invalid_arg "plot ~s:0" (fun ()-> ignore (plot ~s:0 [p0; p1] : Point.t list));
    (* known limitation (CHANGES): a single-point list raises instead of
     * returning the point itself *)
    expect_invalid_arg "plot single point"
      (fun ()-> ignore (plot [p0] : Point.t list));
    print_endline "plot checked";
    [%expect {| plot checked|}]

  let%expect_test "best_fit_frame"=
    let frame= best_fit_frame
      [Point.{x= 1.; y= 2.}; Point.{x= 4.; y= -1.}; Point.{x= 0.; y= 9.}] in
    check "frame x" (near frame.Path.x 0.);
    check "frame y" (near frame.Path.y (-1.));
    check "frame width" (near frame.width 4.);
    check "frame height" (near frame.height 10.);
    (* a single point: degenerate frame *)
    let frame= best_fit_frame [Point.{x= 1.; y= 2.}] in
    check "degenerate frame"
      (near frame.width 0. && near frame.height 0.);
    expect_invalid_arg "best_fit_frame empty"
      (fun ()-> ignore (best_fit_frame [] : Path.frame));
    print_endline "best_fit_frame checked";
    [%expect {| best_fit_frame checked|}]
end

(* {2 Path} *)

module TestPath = struct
  open Path
  open Point
  open Printf

  let%expect_test "frame and frame_algo_svg"=
    let start= {x= 200.; y= 400. }
    and segments= [
      Ccurve {
        ctrl1= {x= 100.; y= 600. };
        ctrl2= {x= 200.; y= 800. };
        end'= {x= 400.; y= 500. };
      };
      SQcurve {x= 550.; y= 400. };
      ]
    in
    let path= { start; segments } in
    let frame, _prev= frame path in
    printf "frame: %.3f, %.3f, %.3f, %.3f\n"
      frame.x frame.y
      frame.width frame.height;
    let frame, _prev= frame_algo_svg path in
    printf "frame_algo_svg: %.3f, %.3f, %.3f, %.3f\n"
      frame.x frame.y
      frame.width frame.height;
    [%expect {|
      frame: 160.770, 320.000, 399.230, 332.982
      frame_algo_svg: 160.770, 400.000, 389.230, 252.982|}]

  let%expect_test "exact extrema of curves"=
    (* quadratic (0,0) -> (5,10) -> (10,0): the y extremum is exactly at
     * t = 1/2, y = 5 *)
    let qcurve= {
      start= {x= 0.; y= 0.};
      segments= [Qcurve { ctrl= {x= 5.; y= 10.}; end'= {x= 10.; y= 0.} }];
    } in
    let f, _= frame qcurve in
    printf "quadratic: %s\n" (frame_to_string f);
    (* cubic (0,0) -> (0,10) -> (10,10) -> (10,0): the y extremum is exactly
     * at t = 1/2, y = 7.5 *)
    let ccurve= {
      start= {x= 0.; y= 0.};
      segments= [Ccurve {
        ctrl1= {x= 0.; y= 10.};
        ctrl2= {x= 10.; y= 10.};
        end'= {x= 10.; y= 0.};
      }];
    } in
    let f, _= frame ccurve in
    printf "cubic: %s\n" (frame_to_string f);
    [%expect {|
      quadratic: { x= 0.0; y= 0.0; width= 10.0; height= 5.0 }
      cubic: { x= 0.0; y= 0.0; width= 10.0; height= 7.5 }|}]

  let%expect_test "translate scale and end"=
    let path= {
      start= {x= 0.; y= 0.};
      segments= [
        Line {x= 1.; y= 0.};
        Qcurve { ctrl= {x= 2.; y= 2.}; end'= {x= 3.; y= 0.} };
      ];
    } in
    let translated= translate ~d:{x= 10.; y= 20.} path in
    check_point "translated start" translated.start {x= 10.; y= 20.};
    let scaled= scale ~r:{x= 2.; y= 3.} path in
    check_point "scaled start" scaled.start Point.zero;
    (match List.rev scaled.segments with
    | Qcurve c :: _-> check_point "scaled end" c.end' {x= 6.; y= 0.}
    | _-> failwith "unexpected segment");
    check "get_end" (get_end path = {x= 3.; y= 0.});
    check "is_closed" (not (is_closed path));
    check "is_open" (is_open path);
    (* an empty path ends at its start and is not closed *)
    let empty= { start= {x= 1.; y= 2.}; segments= [] } in
    check "get_end empty" (get_end empty = {x= 1.; y= 2.});
    check "is_closed empty" (not (is_closed empty));
    print_endline "transform checked";
    [%expect {| transform checked|}]

  let%expect_test "frame_update frame_merge"=
    let f1= frame_update {x= 1.; y= 2.} None in
    check "frame_update None" (f1 = Some {x= 1.; y= 2.; width= 0.; height= 0.});
    let f2= frame_update {x= -1.; y= 5.} f1 in
    check "frame_update" (f2 = Some {x= -1.; y= 2.; width= 2.; height= 3.});
    let f3= frame_update {x= 4.; y= 4.} None in
    check "frame_merge"
      (frame_merge f2 f3 = Some {x= -1.; y= 2.; width= 5.; height= 3.});
    check "frame_merge None" (frame_merge f2 None = f2);
    check "frame_merge None left" (frame_merge None f3 = f3);
    print_endline "frame arithmetic checked";
    [%expect {| frame arithmetic checked|}]

  let%expect_test "segment_frame"=
    let f= segment_frame {x= 0.; y= 0.} (Line {x= 3.; y= 4.}) in
    check "segment_frame Line"
      (f = {x= 0.; y= 0.; width= 3.; height= 4.});
    let f= segment_frame {x= 0.; y= 0.}
      (Qcurve { ctrl= {x= 5.; y= 10.}; end'= {x= 10.; y= 0.} }) in
    check "segment_frame Qcurve"
      (f = {x= 0.; y= 0.; width= 10.; height= 5.});
    expect_invalid_arg "segment_frame SQcurve"
      (fun ()-> ignore (segment_frame Point.zero (SQcurve Point.zero) : Path.frame));
    expect_invalid_arg "segment_frame SCcurve"
      (fun ()-> ignore (segment_frame Point.zero
        (SCcurve { ctrl= Point.zero; end'= Point.zero }) : Path.frame));
    print_endline "segment_frame checked";
    [%expect {| segment_frame checked|}]

  (* known limitation: fit_frame scales the two axes independently, so the
   * aspect ratio is NOT preserved *)
  let%expect_test "fit_frame"=
    let p= {
      start= {x= 0.; y= 0.};
      segments= [
        Line {x= 10.; y= 0.};
        Line {x= 10.; y= 1.};
        Line {x= 0.; y= 0.};
      ];
    } in
    let target= { x= 0.; y= 0.; width= 100.; height= 100. } in
    (match fit_frame ~target [p] with
    | [scaled]->
      let f, _= frame scaled in
      printf "10x1 into 100x100: %s\n" (frame_to_string f)
    | _-> failwith "fit_frame should return one path");
    check "fit_frame empty" (fit_frame ~target [] = []);
    [%expect {| 10x1 into 100x100: { x= 0.0; y= 0.0; width= 100.0; height= 100.0 }|}]
end

(* {2 Svg_path and Svg} *)

module TestSvg = struct
  let viewBox= Svg.ViewBox.{ min_x= 1.0; min_y= 2.0; width= 4.0; height= 3.0 }

  let sub1=
    Svg.Svg_path.[
      Cmd_M {x=1.0; y=2.0};
      Cmd_l {x=3.0; y=4.};
      Cmd_v 5.0;
      Cmd_h 6.0;
      ]

  and sub2=
    Svg.Svg_path.[
      Cmd_m {x=10.0; y=10.};
      Cmd_l {x=3.0; y=4.};
      Cmd_v 5.0;
      Cmd_h 6.0;
      Cmd_t { end'= {x=7.0; y=8.} };
      Cmd_C {
        ctrl1= {x=100.0; y=100.};
        ctrl2= {x=150.0; y=30.};
        end'= {x=200.0; y=50.};
        };
      ]

  and sub_closed=
    Svg.Svg_path.[
      Cmd_m {x=10.0; y=10.};
      Cmd_l {x=5.0; y=5.};
      Cmd_z;
    ]

  let svg_individual= Svg.{ viewBox; paths= [ [sub1]; [sub2] ] }
  let svg_continuous= Svg.{ viewBox; paths= [ [sub1; sub2] ] }
  let svg_closed= Svg.{ viewBox; paths= [ [sub1]; [sub_closed] ] }

  let%expect_test "parse moves"=
    ListLabels.iter
      [ "M12,23-3,1m 0.2\n, \n0.3L 20 , 20";
        "m12,23-3,1 2,3L20 , 20" ]
      ~f:(fun str->
        match Svg.Svg_path.of_string str with
        | Some path->
          path |> List.map Svg.Svg_path.sub_to_string_hum
            |> String.concat "\n" |> print_endline
        | None-> print_endline "parse failed");
    [%expect {|
      M 12.0,23.0; L -3.0,1.0
      m 0.2,0.3; L 20.0,20.0
      m 12.0,23.0; l -3.0,1.0; l 2.0,3.0; L 20.0,20.0|}]

  let%expect_test "parse curves"=
    ListLabels.iter
      [ "M20,20C1,2,3,4,5,6-1,2,3,4,5,6\n1,2,3,4,5,6";
        "M20,20S3,4,5,6-3,4,5,6\n3,4,5,6";
        "M20,20Q1,2,3,4-1,2,3,4q1,2,3,4";
        "M20,20T1,2-1,2t1,2" ]
      ~f:(fun str->
        match Svg.Svg_path.of_string str with
        | Some path->
          path |> List.map Svg.Svg_path.sub_to_string_hum
            |> String.concat "\n" |> print_endline
        | None-> print_endline "parse failed");
    [%expect {|
      M 20.0,20.0; C {ctrl1: 1.0,2.0; ctrl2: 3.0,4.0; end: 5.0,6.0}; C {ctrl1: -1.0,2.0; ctrl2: 3.0,4.0; end: 5.0,6.0}; C {ctrl1: 1.0,2.0; ctrl2: 3.0,4.0; end: 5.0,6.0}
      M 20.0,20.0; S {ctrl2: 3.0,4.0; end: 5.0,6.0}; S {ctrl2: -3.0,4.0; end: 5.0,6.0}; S {ctrl2: 3.0,4.0; end: 5.0,6.0}
      M 20.0,20.0; Q {ctrl: 1.0,2.0; end: 3.0,4.0}; Q {ctrl: -1.0,2.0; end: 3.0,4.0}; q {ctrl: 1.0,2.0; end: 3.0,4.0}
      M 20.0,20.0; T 1.0,2.0; T -1.0,2.0; t 1.0,2.0|}]

  let%expect_test "parse H V and exponents"=
    ListLabels.iter
      [ "M0,0H10V20";          (* absolute H/V *)
        "M0,0h10.5v-2.5";      (* relative H/V with fractions *)
        "M0,0L1e2,2E-1" ]      (* exponent notation *)
      ~f:(fun str->
        match Svg.Svg_path.of_string str with
        | Some path->
          path |> List.map Svg.Svg_path.sub_to_string_hum
            |> String.concat "\n" |> print_endline
        | None-> print_endline "parse failed");
    [%expect {|
      M 0.0,0.0; H 10.0; V 20.0
      M 0.0,0.0; h 10.5; v -2.5
      M 0.0,0.0; L 100.0,0.2|}]

  let%expect_test "viewBox"=
    (match Svg.ViewBox.of_string " 1 2, 3  ,  4 \n " with
    | Some viewBox-> Svg.ViewBox.to_string_hum viewBox |> print_endline
    | None-> print_endline "");
    (match Svg.ViewBox.of_string "1 2 3" with
    | None-> print_endline "too few numbers rejected"
    | Some _-> print_endline "too few numbers accepted (unexpected)");
    [%expect {|
      {min_x: 1.0; min_y: 2.0; width: 3.0; height: 4.0}
      too few numbers rejected|}]

  let%expect_test "svg_to_string individual, continuous and with Z"=
    Svg.to_svg_string svg_individual |> print_endline;
    Svg.to_svg_string svg_continuous |> print_endline;
    Svg.to_svg_string svg_closed |> print_endline;
    [%expect {|
      <svg viewBox="1.0,2.0 4.0,3.0" xmlns="http://www.w3.org/2000/svg">
        <path d="
          M 1.0,2.0
          l 3.0,4.0
          v 5.0
          h 6.0"
        />
        <path d="
          m 10.0,10.0
          l 3.0,4.0
          v 5.0
          h 6.0
          t 7.0,8.0
          C 100.0,100.0,150.0,30.0,200.0,50.0"
        />
      </svg>
      <svg viewBox="1.0,2.0 4.0,3.0" xmlns="http://www.w3.org/2000/svg">
        <path d="
          M 1.0,2.0
          l 3.0,4.0
          v 5.0
          h 6.0

          m 10.0,10.0
          l 3.0,4.0
          v 5.0
          h 6.0
          t 7.0,8.0
          C 100.0,100.0,150.0,30.0,200.0,50.0"
        />
      </svg>
      <svg viewBox="1.0,2.0 4.0,3.0" xmlns="http://www.w3.org/2000/svg">
        <path d="
          M 1.0,2.0
          l 3.0,4.0
          v 5.0
          h 6.0"
        />
        <path d="
          m 10.0,10.0
          l 5.0,5.0
          z"
        />
      </svg>|}]

  let%expect_test "paths_frame"=
    ListLabels.iter
      [ ("individual", Svg.Svg_path.paths_frame svg_individual.Svg.paths);
        ("continuous", Svg.Svg_path.paths_frame svg_continuous.Svg.paths);
        ("closed", Svg.Svg_path.paths_frame svg_closed.Svg.paths);
        ("empty", Svg.Svg_path.paths_frame []) ]
      ~f:(fun (title, frame)->
        match frame with
        | Some frame-> Printf.printf "%s: %s\n" title (Path.frame_to_string frame)
        | None-> Printf.printf "%s: None\n" title);
    [%expect {|
      individual: { x= 1.0; y= 2.0; width= 199.0; height= 59.113161244 }
      continuous: { x= 1.0; y= 2.0; width= 199.0; height= 62.2448842581 }
      closed: { x= 1.0; y= 2.0; width= 14.0; height= 13.0 }
      empty: None|}]

  let%expect_test "viewBox reset and fit"=
    let svg= svg_individual |> Svg.Adjust.viewBox_reset in
    Svg.to_svg_string svg |> print_endline;
    Svg.Adjust.viewBox_fit_frame_reset svg_individual
      |> Svg.to_svg_string |> print_endline;
    [%expect {|
      <svg viewBox="0.0,0.0 4.0,3.0" xmlns="http://www.w3.org/2000/svg">
        <path d="
          M 0.0,0.0
          l 3.0,4.0
          v 5.0
          h 6.0"
        />
        <path d="
          m 10.0,10.0
          l 3.0,4.0
          v 5.0
          h 6.0
          t 7.0,8.0
          C 99.0,98.0,149.0,28.0,199.0,48.0"
        />
      </svg>
      <svg viewBox="0.0,0.0 199.0,59.113161244" xmlns="http://www.w3.org/2000/svg">
        <path d="
          M 0.0,0.0
          l 3.0,4.0
          v 5.0
          h 6.0"
        />
        <path d="
          m 10.0,10.0
          l 3.0,4.0
          v 5.0
          h 6.0
          t 7.0,8.0
          C 99.0,98.0,149.0,28.0,199.0,48.0"
        />
      </svg>|}]

  let%expect_test "Adjust scale and translate"=
    (* use a fully absolute sub path so that the adjustment is unambiguous:
     * relative commands are unaffected by translation/scaling *)
    let sub_abs= Svg.Svg_path.[
      Cmd_M {x= 0.; y= 0.};
      Cmd_L {x= 10.; y= 0.};
      Cmd_L {x= 10.; y= 10.};
      Cmd_z;
    ] in
    let svg= Svg.{ viewBox; paths= [ [ sub_abs ] ] } in
    (* the viewBox is not affected *)
    let scaled= Svg.Adjust.scale ~x:2. ~y:3. svg in
    check "viewBox unchanged by scale" (scaled.Svg.viewBox = viewBox);
    (match Svg.Svg_path.paths_frame scaled.Svg.paths with
    | Some frame->
      check "scaled frame"
        (near frame.Path.x 0. && near frame.Path.y 0.
        && near frame.width 20. && near frame.height 30.);
    | None-> failwith "scaled frame should exist");
    let translated= Svg.Adjust.translate ~dx:10. ~dy:20. svg in
    (match Svg.Svg_path.paths_frame translated.Svg.paths with
    | Some frame->
      check "translated frame"
        (near frame.Path.x 10. && near frame.Path.y 20.
        && near frame.width 10. && near frame.height 10.);
    | None-> failwith "translated frame should exist");
    print_endline "adjust checked";
    [%expect {| adjust checked|}]

  let%expect_test "sub_to_path"=
    let p1= Svg.Svg_path.sub_to_path sub1 in
    let prev= Path.get_end p1 in
    let p2= Svg.Svg_path.sub_to_path ~prev sub2 in
    Path.path_to_string p1 |> print_endline;
    Path.path_to_string p2 |> print_endline;
    [%expect {|
      {
        start: (1.0,2.0)
        Line (4.0,6.0)
        Line (4.0,11.0)
        Line (10.0,11.0)
      }
      {
        start: (20.0,21.0)
        Line (23.0,25.0)
        Line (23.0,30.0)
        Line (29.0,30.0)
        SQcurve (36.0,38.0)
        Ccurve { ctrl1: (100.0,100.0); ctrl2: (150.0,30.0); end: (200.0,50.0) }
      }
      |}]

  let%expect_test "get_start and sub_get_start"=
    (* without ~prev a relative start is measured from Point.zero *)
    check "get_start default"
      (Svg.Svg_path.get_start [sub2] = Point.{x= 10.; y= 10.});
    (* with ~prev the relative start is threaded *)
    check "get_start with prev"
      (Svg.Svg_path.get_start ~prev:Point.{x= 1.; y= 2.} [sub2]
        = Point.{x= 11.; y= 12.});
    check "sub_get_start absolute"
      (Svg.Svg_path.sub_get_start sub1 = Point.{x= 1.; y= 2.});
    print_endline "start checked";
    [%expect {| start checked|}]

  let%expect_test "load_file a.svg"=
    (match Svg.load_file "a.svg" with
    | Some svg->
      svg |> Svg.to_svg_string |> print_endline;
      svg |> Svg.Adjust.viewBox_fit_frame_reset |> Svg.to_svg_string |> print_endline
    | None-> print_endline "");
    [%expect {|
      <svg viewBox="45.0,-33.8 150.0,150.0" xmlns="http://www.w3.org/2000/svg">
        <path d="
          M 151.3,99.8
          c -18.6,-0.1,-33.9,-7.4,-46.1,-21.9
          c -9.4,-11.3,-14.1,-24.1,-14.1,-38.2
          c 0.0,-18.8,7.3,-34.2,21.9,-46.4
          c 11.2,-9.3,24.0,-14.0,38.3,-14.1
          v 5.3
          h -0.1
          c -15.0,0.0,-27.2,5.0,-36.6,14.9
          c -9.6,10.2,-14.4,23.6,-14.4,40.3
          c 0.0,16.4,5.0,29.8,14.9,40.3
          c 9.7,9.8,21.8,14.6,36.3,14.6
          V 99.8
          z"
        />
      </svg>
      <svg viewBox="0.0,0.0 60.3,120.6" xmlns="http://www.w3.org/2000/svg">
        <path d="
          M 60.2,120.6
          c -18.6,-0.1,-33.9,-7.4,-46.1,-21.9
          c -9.4,-11.3,-14.1,-24.1,-14.1,-38.2
          c 0.0,-18.8,7.3,-34.2,21.9,-46.4
          c 11.2,-9.3,24.0,-14.0,38.3,-14.1
          v 5.3
          h -0.1
          c -15.0,0.0,-27.2,5.0,-36.6,14.9
          c -9.6,10.2,-14.4,23.6,-14.4,40.3
          c 0.0,16.4,5.0,29.8,14.9,40.3
          c 9.7,9.8,21.8,14.6,36.3,14.6
          V 120.6
          z"
        />
      </svg> |}]

  (* negative cases: malformed inputs must be rejected, not silently mangled *)
  let%expect_test "of_string rejects malformed data"=
    ListLabels.iter
      [ "", "empty";
        "L1,1", "no leading M/m";
        "M0,0 @@@garbage", "trailing garbage";
        "M0,0 L1,1 Q9,9", "truncated command" ]
      ~f:(fun (str, why)->
        match Svg.Svg_path.of_string str with
        | None-> Printf.printf "%s: rejected\n" why
        | Some _-> Printf.printf "%s: ACCEPTED (unexpected)\n" why);
    [%expect {|
      empty: rejected
      no leading M/m: rejected
      trailing garbage: rejected
      truncated command: rejected|}]

  let%expect_test "sub_to_path rejects malformed sub"=
    let sub_second_m= Svg.Svg_path.[
      Cmd_M {Point.x= 0.; y= 0.};
      Cmd_L {Point.x= 1.; y= 1.};
      Cmd_M {Point.x= 2.; y= 2.};
    ] in
    let sub_after_z= Svg.Svg_path.[
      Cmd_M {Point.x= 0.; y= 0.};
      Cmd_L {Point.x= 1.; y= 1.};
      Cmd_z;
      Cmd_L {Point.x= 2.; y= 2.};
    ] in
    expect_invalid_arg "second M/m"
      (fun ()-> ignore (Svg.Svg_path.sub_to_path sub_second_m : Path.t));
    expect_invalid_arg "command after Z"
      (fun ()-> ignore (Svg.Svg_path.sub_to_path sub_after_z : Path.t));
    print_endline "malformed sub checked";
    [%expect {| malformed sub checked|}]

  let%expect_test "Svg.of_string rejects malformed svg"=
    ListLabels.iter
      [ ("not xml at all", "not xml");
        ("<svg><path d=\"M0,0 L1,1\"/></svg>", "no viewBox");
        ("<svg viewBox=\"0 0 9 9\"><path d=\"M0,0 #bad\"/></svg>", "malformed d") ]
      ~f:(fun (str, why)->
        match Svg.of_string str with
        | None-> Printf.printf "%s: rejected\n" why
        | Some _-> Printf.printf "%s: ACCEPTED (unexpected)\n" why);
    [%expect {|
      not xml: rejected
      no viewBox: rejected
      malformed d: rejected|}]
end

(* {2 Glif} *)

module TestGlif = struct
  open Glif

  let print_contours (glif:t)=
    glif.elements |> ListLabels.iter ~f:(function
    | Component component->
      Printf.printf "component %s\n" (Option.value ~default:"" component.base)
    | Contour contour->
      ListLabels.iter contour.points
        ~f:(fun point-> Printf.printf "%s %s %s\n"
          (string_of_contour_point_type point.typ)
          (string_of_float point.p.x)
          (string_of_float point.p.y)))

  let%expect_test "load_file a.xml"=
    (match load_file "a.xml" with
    | Some glif-> print_contours glif
    | None-> print_endline "");
    [%expect {|
      component 4e00
      offcurve 237.0 152.0
      offcurve 193.0 187.0
      curve 134.0 187.0
      offcurve 74.0 187.0
      offcurve 30.0 150.0
      curve 30.0 88.0
      offcurve 30.0 23.0
      offcurve 74.0 -10.0
      curve 134.0 -10.0
      offcurve 193.0 -10.0
      offcurve 237.0 25.0
      curve 237.0 88.0|}]

  let%expect_test "outline_of_points a and b"=
    ListLabels.iter ["a.xml"; "b.xml"]
      ~f:(fun file->
        Printf.printf "-- %s --\n" file;
        file |> load_file |> Option.iter @@ fun glif->
          glif.elements |> ListLabels.iter ~f:(function
            | Component _-> ()
            | Contour contour->
              contour.points
                |> outline_of_points
                |> Option.iter @@ fun path->
                  path |> Path.path_to_string |> print_endline));
    [%expect {|
      -- a.xml --
      {
        start: (134.0,187.0)
        Ccurve { ctrl1: (74.0,187.0); ctrl2: (30.0,150.0); end: (30.0,88.0) }
        Ccurve { ctrl1: (30.0,23.0); ctrl2: (74.0,-10.0); end: (134.0,-10.0) }
        Ccurve { ctrl1: (193.0,-10.0); ctrl2: (237.0,25.0); end: (237.0,88.0) }
        Ccurve { ctrl1: (237.0,152.0); ctrl2: (193.0,187.0); end: (134.0,187.0) }
      }
      -- b.xml --
      {
        start: (297.0,-12.0)
        Ccurve { ctrl1: (408.0,-12.0); ctrl2: (508.0,85.0); end: (508.0,251.0) }
        Ccurve { ctrl1: (508.0,401.0); ctrl2: (440.0,498.0); end: (315.0,498.0) }
        Ccurve { ctrl1: (261.0,498.0); ctrl2: (207.0,469.0); end: (162.0,431.0) }
        Line (165.0,518.0)
        Line (165.0,712.0)
        Line (82.0,712.0)
        Line (82.0,0.0)
        Line (148.0,0.0)
        Line (156.0,50.0)
        Line (159.0,50.0)
        Ccurve { ctrl1: (202.0,11.0); ctrl2: (252.0,-12.0); end: (297.0,-12.0) }
      }
      {
        start: (283.0,58.0)
        Ccurve { ctrl1: (251.0,58.0); ctrl2: (207.0,71.0); end: (165.0,108.0) }
        Line (165.0,362.0)
        Ccurve { ctrl1: (211.0,406.0); ctrl2: (253.0,428.0); end: (294.0,428.0) }
        Ccurve { ctrl1: (385.0,428.0); ctrl2: (422.0,357.0); end: (422.0,250.0) }
        Ccurve { ctrl1: (422.0,130.0); ctrl2: (363.0,58.0); end: (283.0,58.0) }
      }|}]

  let%expect_test "points_of_path b"=
    "b.xml" |> load_file |> Option.iter @@ fun glif->
      glif.elements |> ListLabels.iter ~f:(function
        | Component _-> ()
        | Contour contour->
          contour.points
            |> outline_of_points
            |> Option.iter @@ fun path->
              path
                |> points_of_path
                |> List.map string_of_contour_point
                |> String.concat "\n"
                |> print_endline);
    [%expect {|
      offcurve (408.0,-12.0)
      offcurve (508.0,85.0)
      curve (508.0,251.0)
      offcurve (508.0,401.0)
      offcurve (440.0,498.0)
      curve (315.0,498.0)
      offcurve (261.0,498.0)
      offcurve (207.0,469.0)
      curve (162.0,431.0)
      line (165.0,518.0)
      line (165.0,712.0)
      line (82.0,712.0)
      line (82.0,0.0)
      line (148.0,0.0)
      line (156.0,50.0)
      line (159.0,50.0)
      offcurve (202.0,11.0)
      offcurve (252.0,-12.0)
      curve (297.0,-12.0)
      offcurve (251.0,58.0)
      offcurve (207.0,71.0)
      curve (165.0,108.0)
      line (165.0,362.0)
      offcurve (211.0,406.0)
      offcurve (253.0,428.0)
      curve (294.0,428.0)
      offcurve (385.0,428.0)
      offcurve (422.0,357.0)
      curve (422.0,250.0)
      offcurve (422.0,130.0)
      offcurve (363.0,58.0)
      curve (283.0,58.0)|}]

  let%expect_test "contour_point_type_of_string"=
    ListLabels.iter
      [ ("move", Move); ("line", Line); ("", Offcurve);
        ("offcurve", Offcurve); ("curve", Curve); ("qcurve", Qcurve) ]
      ~f:(fun (str, expect)->
        check ("type of " ^ (if str = "" then "empty string" else str))
          (contour_point_type_of_string str = expect));
    expect_invalid_arg "contour_point_type bogus"
      (fun ()-> ignore (contour_point_type_of_string "bogus"));
    print_endline "contour_point_type checked";
    [%expect {| contour_point_type checked|}]

  (* negative cases *)
  let%expect_test "Glif rejects malformed input"=
    ListLabels.iter
      [ ("not xml at all", "not xml");
        ("<glyph><outline><contour><point x=\"abc\" y=\"0\"/></contour></outline></glyph>",
         "malformed float");
        ("<glyph><outline><contour><point x=\"0\" y=\"0\" type=\"bogus\"/></contour></outline></glyph>",
         "unknown point type") ]
      ~f:(fun (str, why)->
        match of_string str with
        | None-> Printf.printf "%s: rejected\n" why
        | Some _-> Printf.printf "%s: ACCEPTED (unexpected)\n" why);
    expect_invalid_arg "of_string_exn"
      (fun ()-> ignore (of_string_exn "not xml" : Glif.t));
    print_endline "glif negative checked";
    [%expect {|
      not xml: rejected
      malformed float: rejected
      unknown point type: rejected
      glif negative checked|}]

  (* the glif printers had no direct coverage: what glif_string_of_t emits
   * must be accepted back by of_string and yield the same value *)
  let%expect_test "glif_string_of_t roundtrip"=
    let glif= {
      name= "g";
      format= 2;
      formatMinor= 0;
      advance= {width= 554.; height= 712.};
      unicodes= [0x62];
      elements= [
        Contour {
          identifier= None;
          points= [
            { p= Point.{x= 0.; y= 0.}; typ= Move };
            { p= Point.{x= 100.; y= 0.}; typ= Line };
            { p= Point.{x= 100.; y= 100.}; typ= Line };
            { p= Point.{x= 0.; y= 0.}; typ= Line };
          ];
        };
      ];
    } in
    let str= glif_string_of_t glif in
    print_endline str;
    check "small glif roundtrip" (of_string str = Some glif);
    (* the same on a real file: b.xml survives a print/parse roundtrip *)
    (match load_file "b.xml" with
    | Some glif->
      check "b.xml roundtrip" (of_string (glif_string_of_t glif) = Some glif)
    | None-> failwith "b.xml should load");
    print_endline "glif string roundtrip checked";
    [%expect {|
      <?xml version="1.0" encoding="UTF-8"?>
      <glyph name="g" format="2" formatMinor="0">
        <advance width="554.0" height="712.0" />
        <unicode hex="62" />
        <outline>
          <contour>
            <point x="0.0" y="0.0" type="move" />
            <point x="100.0" y="0.0" type="line" />
            <point x="100.0" y="100.0" type="line" />
            <point x="0.0" y="0.0" type="line" />
          </contour>
        </outline>
      </glyph>
      glif string roundtrip checked|}]

  let%expect_test "outline_of_points rejects malformed contour"=
    (* a contour with a non-leading move point *)
    let points= [
      { p= Point.{x= 0.; y= 0.}; typ= Line };
      { p= Point.{x= 1.; y= 1.}; typ= Move };
    ] in
    check "malformed contour" (outline_of_points points = None);
    (* dangling offcurves before a curve *)
    let points= [
      { p= Point.{x= 0.; y= 0.}; typ= Line };
      { p= Point.{x= 1.; y= 1.}; typ= Offcurve };
      { p= Point.{x= 2.; y= 2.}; typ= Offcurve };
      { p= Point.{x= 3.; y= 3.}; typ= Offcurve };
      { p= Point.{x= 4.; y= 4.}; typ= Curve };
    ] in
    check "dangling offcurve" (outline_of_points points = None);
    check "empty contour" (outline_of_points [] = None);
    print_endline "outline negative checked";
    [%expect {| outline negative checked|}]
end

(* {2 Svg <-> Glif roundtrip} *)

module TestRoundtrip = struct
  open Glif

  let frame_of_paths paths= Svg.Svg_path.paths_frame paths

  let check_frame name (svg:Svg.t) (svg2:Svg.t)=
    match frame_of_paths svg.Svg.paths, frame_of_paths svg2.Svg.paths with
    | Some f1, Some f2->
      check name (
        near f1.Path.x f2.Path.x && near f1.Path.y f2.Path.y
        && near f1.width f2.width && near f1.height f2.height)
    | _-> failwith (name ^ ": frame should exist")

  (* known limitation: the start point of a closed sub path may drift and Z
   * degenerates to an explicit Line back to the start, but the bounding
   * frame of the content is preserved *)
  let%expect_test "roundtrip preserves frames"=
    let sub_closed= Svg.Svg_path.[
      Cmd_M {Point.x= 10.; y= 90.};
      Cmd_L {Point.x= 90.; y= 90.};
      Cmd_L {Point.x= 90.; y= 10.};
      Cmd_z;
    ]
    and sub_open= Svg.Svg_path.[
      Cmd_M {Point.x= 0.; y= 0.};
      Cmd_L {Point.x= 10.; y= 0.};
      Cmd_L {Point.x= 10.; y= 10.};
    ]
    and sub_curve= Svg.Svg_path.[
      Cmd_M {Point.x= 0.; y= 0.};
      Cmd_C {
        ctrl1= {Point.x= 0.; y= 10.};
        ctrl2= {Point.x= 10.; y= 10.};
        end'= {Point.x= 10.; y= 0.};
      };
      Cmd_q {ctrl= {Point.x= 15.; y= -5.}; end'= {Point.x= 20.; y= 0.}};
    ] in
    let svg= Svg.{
      viewBox= {Svg.ViewBox.min_x= 0.; min_y= 0.; width= 100.; height= 100.};
      paths= [ [ sub_closed ]; [ sub_open ]; [ sub_curve ] ];
    } in
    let svg2= svg_of_glif (glif_of_svg_exn svg) in
    check_frame "closed frame" svg svg2;
    check_frame "open frame" svg svg2;
    check_frame "curve frame" svg svg2;
    print_endline "roundtrip frames checked";
    [%expect {| roundtrip frames checked|}]

  (* documented semantics: the advance is taken from the viewBox width and
   * height, while the contour coordinates stay in the svg coordinate system,
   * i.e. they are offset by the viewBox min_x / min_y *)
  let%expect_test "glif_of_svg: advance from viewBox, coordinates kept"=
    let svg= Svg.{
      viewBox= {Svg.ViewBox.min_x= 10.; min_y= 20.; width= 100.; height= 80.};
      paths= [ [ [ Svg.Svg_path.Cmd_M {Point.x= 30.; y= 40.};
                    Svg.Svg_path.Cmd_L {Point.x= 60.; y= 70.} ] ] ];
    } in
    let glif= glif_of_svg_exn ~name:"g" svg in
    Printf.printf "name=%S advance=%s x %s, %d contour(s)\n"
      glif.name
      (string_of_float glif.advance.width)
      (string_of_float glif.advance.height)
      (List.length glif.elements);
    (match glif.elements with
    | [Contour contour]->
      (match contour.points with
      | hd::_->
        Printf.printf "first point: %s\n"
          (string_of_contour_point hd)
      | _-> ());
    | _-> failwith "one contour expected");
    [%expect {|
      name="g" advance=100.0 x 80.0, 1 contour(s)
      first point: move (30.0,40.0)|}]

  let%expect_test "svg_of_glif: viewBox from advance"=
    let glif= {
      name= "g";
      format= 2;
      formatMinor= 0;
      advance= {width= 100.; height= 80.};
      unicodes= [0x4e00];
      elements= [
        Contour {
          identifier= None;
          points= [
            { p= Point.{x= 10.; y= 10.}; typ= Move };
            { p= Point.{x= 50.; y= 10.}; typ= Line };
            { p= Point.{x= 50.; y= 50.}; typ= Line };
          ];
        };
      ];
    } in
    let svg= svg_of_glif glif in
    Printf.printf "viewBox: %s\n" (Svg.ViewBox.to_string_svg svg.Svg.viewBox);
    (match svg.Svg.paths with
    | [_]-> Printf.printf "1 sub path\n"
    | _-> Printf.printf "%d sub path(s)\n" (List.length svg.Svg.paths));
    [%expect {|
      viewBox: 0.0,0.0 100.0,80.0
      1 sub path|}]

  let%expect_test "glif_of_svg rejects malformed sub"=
    (* a sub path with a second M/m makes sub_to_path raise, so the _exn
     * variant raises and the option variant returns None *)
    let svg= Svg.{
      viewBox= {Svg.ViewBox.min_x= 0.; min_y= 0.; width= 10.; height= 10.};
      paths= [ [ [ Svg.Svg_path.Cmd_M {Point.x= 0.; y= 0.};
                    Svg.Svg_path.Cmd_M {Point.x= 1.; y= 1.} ] ] ];
    } in
    check "glif_of_svg None" (glif_of_svg svg = None);
    expect_invalid_arg "glif_of_svg_exn"
      (fun ()-> ignore (glif_of_svg_exn svg : Glif.t));
    print_endline "glif_of_svg negative checked";
    [%expect {| glif_of_svg negative checked|}]
end
