open Graphics
open Constants
open EquationTree

[@@@coverage off]

let init () =
  Graphics.open_graph
    (" " ^ string_of_int screen_width ^ "x" ^ string_of_int screen_height);
  Graphics.set_window_title "KFP Solutions";
  Graphics.set_color black

[@@@coverage on]

let sidespace min max =
  let step = (max -. min) /. float_of_int n in
  List.init (n + 1) (fun i -> min +. (float_of_int i *. step))

let upspace min max =
  let step = (max -. min) /. float_of_int n in
  List.init (n + 1) (fun i -> round_2 (min +. (float_of_int i *. step)))

let ymin lst =
  let _, y =
    List.nth (List.sort (fun (x1, y1) (x2, y2) -> compare y1 y2) lst) 0
  in
  y

let ymax lst =
  let _, y =
    List.nth (List.sort (fun (x1, y1) (x2, y2) -> compare y2 y1) lst) 0
  in
  y

let ymin_of_graphs lst =
  List.fold_left
    (fun acc pts ->
      match pts with
      | [] -> acc
      | _ -> Float.min acc (ymin pts))
    infinity lst

let ymax_of_graphs lst =
  List.fold_left
    (fun acc pts ->
      match pts with
      | [] -> acc
      | _ -> Float.max acc (ymax pts))
    neg_infinity lst

[@@@coverage off]

let points tree xmin xmax =
  List.map (fun x -> (x, eval tree x)) (sidespace xmin xmax)

let graph_points points (y1 : float) (y2 : float) =
  let changex = widthx / n in
  for i = 0 to n do
    Graphics.fill_circle
      (originx + (i * changex))
      (originy
      + int_of_float
          ((snd (List.nth points i) -. y1) /. (y2 -. y1) *. float_of_int widthy)
      )
      6
  done;
  ()

let graph_eq eq xmin xmax =
  let lst = points eq xmin xmax in
  graph_points lst (ymin lst) (ymax lst)

let quit () =
  ignore (read_key ());
  close_graph ()

[@@@coverage on]
