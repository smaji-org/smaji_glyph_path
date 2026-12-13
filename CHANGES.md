upcoming 0.2.0
------------------

### Breaking changes

* `Svg_path`: `sub` is redefined as a flat `command list`; the `start` field and the whole `start_point` type (with its helpers) are gone, and the start point is now the leading `Cmd_M` / `Cmd_m`, so it can no longer disagree with the rest of the sub path. `command` gains `Cmd_M`, `Cmd_m` and `Cmd_Z` (`Cmd_Z` / `Cmd_z` differ only in the case of the emitted `d` attribute), so exhaustive matches no longer compile.
* `Svg_path`: a sub path must start with exactly one `Cmd_M` / `Cmd_m` and must not contain any command after `Z` / `z`; `sub_to_path`, `sub_to_path_end`, `sub_frame` and `to_paths` (hence `frame` and `paths_frame`) raise `Invalid_argument` otherwise — they used to silently drop or misplace those commands. `of_string` always produces values that satisfy this, and returns `None` when the path data does not start with `M` / `m` (it used to return `Some []`).
* `Svg_path` / `Svg` printers lose `?close` / `?prev` and emit exactly the commands they are given; closure must be spelled out with a trailing `Cmd_z` / `Cmd_Z` instead of being appended by the printer.
* `Glif.of_string` returns `t option` instead of `t`; use the new `Glif.of_string_exn` for the previous behaviour.
* `Line` is redefined as a point on the line plus a non-zero direction vector; `type t` is abstract and the `YoX` / `XoY` constructors are gone. This fixes the representational flaw of the slope-intercept form, where horizontal lines had no `XoY` form and vertical lines no `YoX` form. `intersection_of_lines` is renamed to `intersection`.
* `Path`: `end_of_segments` is removed (use `get_end`); `frame_dummy` (an all-infinities sentinel) is removed, the empty frame is now `None`, and `frame_update` / `frame_merge` take and return `frame option` accordingly.
* `Glif.outline_of_points`, `outline_of_points_open` and `outline_of_points_close` return `None` on a malformed contour instead of trapping on an internal `assert`.

### Migration

```ocaml
(* 0.1.0 *)
let sub : Svg_path.sub =
  { Svg_path.start = Absolute { x = 1.; y = 2. };
    segments = [ Cmd_l { x = 3.; y = 4. } ] }

(* 0.2.0 *)
let sub : Svg_path.sub =
  [ Cmd_M { x = 1.; y = 2. }; Cmd_l { x = 3.; y = 4. } ]
```

```ocaml
(* 0.1.0 *)
let line : Line.t = Line.YoX { slope = 2.; y = 1. }
let point = Line.get_intersection_point (Line.intersection_of_lines l1 l2)

(* 0.2.0 *)
let line : Line.t = Line.of_slope_yox 2. { x = 0.; y = 1. }
let point = Line.get_intersection_point (Line.intersection l1 l2)
```
Horizontal and vertical lines need no special case: they are just lines
whose direction vector has a zero component.

### Added

* `Svg_path.to_paths`, `get_start` and `sub_get_start`, all with an optional `~prev`.
* `Point.perimeter`, the length of a *closed* path.
* `Glif.of_string_exn`.
* `Line.create`, `get_point`, `get_vec`, `is_vertical`, `is_horizontal`, `slope` (`None` for a vertical line), `of_slope_yox` and `of_slope_xoy`.
* `Utils.MiniParsec.newline_crlf` and `newline_lfcr`.
* `glif_of_svg` and `glif_of_svg_exn` take an optional `~name` parameter.

### Changed

* `Svg_path.of_string` splits the input at every `M` / `m` **and** at every `Z` / `z`, so the commands following a `Z` are kept (as a following sub path) instead of being dropped; the case of every command is preserved on output. The parsers (`Svg_path.Parser` and `ViewBox.Parser`) accept `,` as a separator and support the full SVG number grammar.
* `Point.length` no longer closes the path before measuring it; the new `Point.perimeter` does. `Point.rotate` is improved.
* `Bezier.plot`, `plot_quadratic` and `plot_cubic` plot more steps when no step is given, and raise `Invalid_argument` when an explicit `~s` is less than 1 (`~s:0` used to yield NaN sample points).
* `Line.intersection` detects two coincident lines geometrically, via the cross product, instead of requiring structural equality; parallel distinct lines still yield `None`.
* `Path.frame`, `frame_algo_svg` and `segment_frame` compute exact bounding boxes of quadratic and cubic Bézier segments by solving the derivative equations for the axis extrema, instead of sampling the curves with `Bezier.plot_quadratic` / `plot_cubic`, which could miss the peak between two samples. No infinite value can leak into the frame arithmetic anymore, and `Path.fit_frame` returns `[]` for an empty path list explicitly.
* `Glif`: `contour_point_type_of_string` accepts the empty string as `Offcurve` (a `<point>` without a `type` attribute) and raises on an unknown type; `points_of_path` follows the SVG behaviour for the smooth commands `S` and `T`; `get_advance` also reads `height`; `glif_string_of_outline_elm` emits `identifier`; `glif_string_of_t` fixes the `<unicode>` indentation; `outline_of_points_close` detects a contour that has no start point; `glif_of_svg_exn` traces the current point across sub paths.
* `Utils`: `MiniParsec` fixes the `cnum` bookkeeping; `Dlist.insert_elt_left`, `insert_elt_right` and `remove` maintain the `length` field.
* `Bugfix.string_ends_with` handles `suffix_len < str_len`.

### Fixed

* `Svg_path.command_adjust_position` no longer translates the arc radii `rx` / `ry` of `Cmd_A`: they are sizes, not positions.
* `Svg_path.sub_to_path_end`: `Cmd_z` now yields the sub path start as the end point.
* `Svg.load_file_exn` raises the documented exception.
* `Path.is_closed` returns `false` for a path with no segment.
* `Path.fit_frame` uses a safe division when computing the ratio.

### Documentation

* `Svg_path`: the file header said `path.mli`; the descriptions of `cubic_desc` and `quadratic_desc` were swapped; typos corrected.
* `Glif`: `load_file` and `load_file_exn` documented the wrong return value and the wrong exception; typos corrected.
* Doc comments across `Path`, `Point`, `Svg` and the copyright headers.

### Internal

* Dead code removal in `Svg_path`.
* Tests extended with the `Z` command; refreshed `README` and `opam` file.

0.1.0 (2026-08-09)
------------------

Initial release, including modules:

* `Point`: Provides fundamental 2D vector arithmetic (addition, scaling, rotation, distance calculation, etc.).
* `Matrix`: 2x2 matrix transformations for handling rotation and coordinate system changes.
* `Bezier`: Provides Bézier curve interpolation algorithms to convert curves into point sequences.
* `Line`: Handles line intersection calculations and vector-based line segment operations.
* `Path`: Defines basic path data types (supporting Line, Qcurve, Ccurve, etc.) and provides core geometric algorithms such as translation, scaling, and bounding box fitting.
* `Svg_path`: Handles the mapping and conversion between SVG path commands (e.g., M, L, C, Q, A) and the internal Path structure.
* `Svg`: Manages SVG container structures. Note: Only supports `<path>` element, its `d` attribute, and optional `<g>` container. Provides ViewBox auto-reset and fitting functionality.
* `Glif`: UFO Glif Path Module. Specifically designed to parse glyph path data from the Unified Font Object (UFO) format and convert them into the internal path model.
