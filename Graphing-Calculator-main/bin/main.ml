open FinalProject.EquationTree
open Printf
open FinalProject.Grapher
open Graphics
open FinalProject.Constants
open FinalProject.Stats
open Unix
open Option
open Str
open Random

(* Initializes the Random module*)
let () = Random.self_init ()

(* Stores all data lists*)
let all_lists = ref []

(* Lists all of the possible operations in order of what should be calculated
   first*)
let order_of_operations =
  [
    "-";
    "\\+";
    "/";
    "\\*";
    "\\^";
    "ln";
    "log";
    "sqrt";
    "sin";
    "cos";
    "tan";
    "csc";
    "sec";
    "cot";
  ]

(* Stores the ymin of the range*)
let ymin_final = ref 0.0

(* Stores the ymax of the range*)
let ymax_final = ref 0.0

(* Stores the global xmin of the domain*)
let global_xmin = ref (-10.0)

(* Stores the global xmax of the domain*)
let global_xmax = ref 10.0

(* Stores whether the first ever graph hasn't been graphed yet*)
let first_graph = ref true

(** [dv] calculates the derivative of the function *)
let dv f x = (eval f (x +. 1e-5) -. eval f x) /. 1e-5

(* Stores the initial color of the first function *)
let initial_color = ref 0

(** [first] grabs the first value of a triple*)
let first obj =
  match obj with
  | a, b, c -> a

(** [second] grabs the first value of a triple*)
let second obj =
  match obj with
  | a, b, c -> b

(** [third] grabs the first value of a triple*)
let third obj =
  match obj with
  | a, b, c -> c

(** [num_numbers_after_decimal_point] calculates the number of numbers past the
    decimal point of a float*)
let num_numbers_after_decimal_point num =
  let char_list = List.of_seq (String.to_seq (string_of_float num)) in
  let index =
    Option.get
      (List.find_index (fun v -> if v = '.' then true else false) char_list)
  in
  let sum = ref 0 in
  List.iteri (fun i v -> if i > index then sum := !sum + 1 else ()) char_list;
  !sum

(** [enumerated_list] prints out the function names and their respective
    functions in no particular order*)
let rec enumerated_list count = function
  | h :: t ->
      print_endline ("(f" ^ string_of_int count ^ ") " ^ to_string (first h));
      enumerated_list (count + 1) t
  | [] -> ()

(** [enumerated_grapher_list] prints out the function names, whether or not they
    are being graphed, and their respective functions in no particular order*)
let rec enumerated_grapher_list count = function
  | h :: t ->
      print_endline
        ("(f" ^ string_of_int count ^ ")          "
        ^ string_of_bool (second h)
        ^ String.make (10 - String.length (string_of_bool (second h))) ' '
        ^ to_string (first h));
      enumerated_grapher_list (count - 1) t
  | [] -> ()

(** [string_of_float_list] Turns a list of floats into a string of value
    separated by commas*)
let string_of_float_list lst =
  String.concat ", " (List.map (fun x -> string_of_float x) lst)

(** [stat_enumerated_list] prints out the stat list names with their respective
    lists in no particular order*)
let rec stat_enumerated_list count = function
  | h :: t ->
      print_endline ("(l" ^ string_of_int count ^ ") " ^ string_of_float_list h);
      stat_enumerated_list (count + 1) t
  | [] -> ()

(**[get_value] gets the y coordinates from the x coordinate in a list of points*)
let get_value e assoc_lst = snd (List.find (fun x -> fst x = e) assoc_lst)

(** [leaf_id] is the respective term for the given string. If the string can be
    interpreted as a value, [leaf_id] is a Constant and if not, it is the
    Identity function *)
let leaf_id str assoc =
  try
    let x = float_of_string str in
    make_leaf (Constant x)
  with _ ->
    if str = "x" then make_leaf Identity
    else if str = "e" then make_leaf (Constant (exp 1.0))
    else get_value str assoc

(** [search_forward_mod] checks whether or not the regular expression finds a
    match within a given string. *)
let search_forward_mod str e =
  try
    let _ = Str.search_forward (Str.regexp e) str 0 in
    true
  with Not_found -> false

(** [check_unary] checks if a given operator is unary or not*)
let check_unary (op : string) =
  match op with
  | "sin" -> true
  | "cos" -> true
  | "tan" -> true
  | "csc" -> true
  | "sec" -> true
  | "cot" -> true
  | "log" -> true
  | "ln" -> true
  | "sqrt" -> true
  | _ -> false

(** [search_for] is the equation tree for a given string that does not have
    parentheses in it, representing the mathematical expression of the string if
    possible. *)
let rec search_for str (viable : string list) assoc =
  try
    let suffix = int_of_string_opt (String.sub str 1 (String.length str - 1)) in
    if String.starts_with ~prefix:"f" str && suffix <> None then
      first (List.nth !all_functions (Option.get suffix))
    else if String.length str = 1 || float_of_string_opt str <> None then
      leaf_id str assoc
    else if str = "pi" then make_leaf (Constant (4.0 *. atan 1.0))
    else
      let b = Str.search_forward (Str.regexp (List.hd viable)) str 0 in
      let found = Str.matched_string str in
      let viable_new = List.filter (search_forward_mod str) viable in
      match viable_new with
      | h :: t ->
          if check_unary found then
            make_unary_tree found
              (search_for
                 (String.make 1 str.[b + String.length found])
                 viable_new assoc)
          else
            make_tree found
              (search_for (String.sub str 0 b) viable_new assoc)
              (search_for
                 (String.sub str (b + 1) (String.length str - b - 1))
                 viable_new assoc)
      | [] -> raise (failwith "Unjustified Error")
  with Not_found -> search_for str (List.tl viable) assoc

(** [search_parentheses] is the equation tree for a given string, representing
    the mathematical expression of the string if possible. The string is allowed
    to have parentheses but cannot start with a negative sign. *)
let rec search_parentheses str subfunctions =
  try
    let b = Str.search_forward (Str.regexp "([^()]+)") str 0 in
    let found = Str.matched_string str in
    let key = alpha_map.(List.length subfunctions) in
    let new_subs =
      ( key,
        search_for
          (String.sub found 1 (String.length found - 2))
          order_of_operations subfunctions )
      :: subfunctions
    in
    search_parentheses
      (String.sub str 0 b ^ key
      ^ String.sub str
          (b + String.length found)
          (String.length str - (b + String.length found)))
      new_subs
  with Not_found -> search_for str order_of_operations subfunctions

(* Here is where the new GUI methods are implemented *)
(* These comments are acting as a separator *)

(** [print_perimeter] prints the perimeter of the graph*)
let print_perimeter () =
  Graphics.moveto perimeterx preimetery;
  Graphics.lineto perimeterx (preimetery + sizey);
  Graphics.moveto perimeterx preimetery;
  Graphics.lineto (perimeterx + sizex) preimetery;
  Graphics.moveto (perimeterx + sizex) (preimetery + sizey);
  Graphics.lineto (perimeterx + sizex) preimetery;
  Graphics.moveto (perimeterx + sizex) (preimetery + sizey);
  Graphics.lineto perimeterx (preimetery + sizey);
  ()

(** [print_under_x_spot] prints the given value underneath the coordinate*)
let print_under_x_spot (value : float) (x : int) (y : int) =
  let str = string_of_float (round_2 value) in
  let w, _ = Graphics.text_size str in
  Graphics.moveto (x - (w / 2)) (y - 13);
  Graphics.draw_string str

(** [print_under_y_spot] prints the given value next to the coordinate*)
let print_next_y_spot (value : float) (x : int) (y : int) =
  let str = string_of_float (round_2 value) in
  let w, _ = Graphics.text_size str in
  Graphics.moveto (originx - 10 - w) y;
  Graphics.draw_string str

(** [print_x_axis] prints out the x axis*)
let print_x_axis lst =
  let change = widthx / n in
  for i = 0 to n - 1 do
    if i mod 5 = 0 then (
      Graphics.moveto (originx + (i * change)) (originy + 10);
      Graphics.lineto (originx + (i * change)) (originy - 10);
      print_under_x_spot (List.nth lst i) (originx + (i * change)) (originy - 10))
    else (
      Graphics.moveto (originx + (i * change)) (originy + 5);
      Graphics.lineto (originx + (i * change)) (originy - 5));
    Graphics.moveto (originx + (i * change)) originy;
    Graphics.lineto (originx + ((i + 1) * change)) originy
  done;
  Graphics.moveto (originx + (n * change)) (originy + 10);
  Graphics.lineto (originx + (n * change)) (originy - 10);
  print_under_x_spot (List.nth lst n) (originx + (n * change)) (originy - 10);
  Graphics.moveto (originx + widthx) originy;
  Graphics.lineto (originx + widthx) (originy + widthy);
  ()

(** [print_y_axis] prints out the y axis*)
let print_y_axis lst =
  let change = widthy / n in
  for i = 0 to n - 1 do
    if i mod 5 = 0 then (
      Graphics.moveto (originx + 10) (originy + (i * change));
      Graphics.lineto (originx - 10) (originy + (i * change));
      print_next_y_spot (List.nth lst i)
        (originx - 4 - (8 * num_numbers_after_decimal_point (List.nth lst i)))
        (originy + (i * change)))
    else (
      Graphics.moveto (originx + 5) (originy + (i * change));
      Graphics.lineto (originx - 5) (originy + (i * change)));
    Graphics.moveto originx (originy + (i * change));
    Graphics.lineto originx (originy + ((i + 1) * change))
  done;
  Graphics.moveto (originx + 10) (originy + (n * change));
  Graphics.lineto (originx - 10) (originy + (n * change));
  print_next_y_spot (List.nth lst n) (originx - 10) (originy + (n * change));
  Graphics.moveto originx (originy + widthy);
  Graphics.lineto (originx + widthx) (originy + widthy);
  ()

(** [print_points] prints out the points on the graph*)
let print_points points (y1 : float) (y2 : float) =
  let changex = widthx / n in
  let mappee =
    List.init (n + 1) (fun i ->
        let x_val, y_val = List.nth points i in
        let x_screen = originx + (i * changex) in
        let y_screen =
          originy
          + int_of_float ((y_val -. y1) /. (y2 -. y1) *. float_of_int widthy)
        in
        (x_screen, y_screen))
  in
  let firstTimeBelowChange = ref false in
  let firstTimeAboveChange = ref false in
  let adjusted_mappee =
    List.mapi
      (fun index (i, j) ->
        if j <= widthy + originy && j >= originy then (i, j)
        else if j < originy then
          if !firstTimeBelowChange = false then (
            firstTimeBelowChange := true;
            if index + 1 > List.length mappee - 1 then (i, originy)
            else
              let a, b = List.nth mappee (index + 1) in
              let slope =
                (float_of_int b -. float_of_int j)
                /. (float_of_int a -. float_of_int i)
              in
              let x_coord =
                ((float_of_int originy -. float_of_int j) /. slope)
                +. float_of_int i
              in
              (int_of_float x_coord, originy))
          else (i, originy)
        else if !firstTimeAboveChange = false then (
          firstTimeAboveChange := true;
          if index - 1 < 0 then (i, originy + widthy)
          else
            let a, b = List.nth mappee (index - 1) in
            let slope =
              (float_of_int b -. float_of_int j)
              /. (float_of_int a -. float_of_int i)
            in
            let x_coord =
              ((float_of_int (originy + widthy) -. float_of_int j) /. slope)
              +. float_of_int i
            in
            (int_of_float x_coord, originy + widthy))
        else (i, originy + widthy))
      mappee
  in
  draw_poly_line (Array.of_list adjusted_mappee);
  ()

(** [redraw_active_graphs] redraws all active graphs on the graph*)
let redraw_active_graphs () =
  clear_graph ();
  Graphics.set_color Graphics.black;
  print_perimeter ();
  print_x_axis (sidespace !global_xmin !global_xmax);
  print_y_axis (upspace !ymin_final !ymax_final);
  for i = 0 to List.length !all_functions - 1 do
    Graphics.set_color (third (List.nth !all_functions i));
    if second (List.nth !all_functions i) = true then
      let points =
        List.map
          (fun x -> (x, eval (first (List.nth !all_functions i)) x))
          (sidespace !global_xmin !global_xmax)
      in
      print_points points !ymin_final !ymax_final
  done

(** [graph_function_picker] displays the functions that can be graphed and then
    based off of the users response acts accordingly*)
let rec graph_function_picker () =
  print_endline "Identifier    Toggle    Function";
  enumerated_grapher_list (List.length !all_functions - 1) !all_functions;
  let inp = String.make 1 (read_line ()).[1] in
  let tree =
    List.nth !all_functions (List.length !all_functions - 1 - int_of_string inp)
  in
  if second tree then (
    print_endline
      "This function is already being graphed. Would you like to toggle it off?\n\
       (y/n)";
    let response = read_line () in
    if response = "y" then (
      all_functions :=
        List.mapi
          (fun i (t, b, c) ->
            if i = List.length !all_functions - 1 - int_of_string inp then
              (t, false, c)
            else (t, b, c))
          !all_functions;
      redraw_active_graphs ());
    graph_function_picker ())
  else (
    all_functions :=
      List.mapi
        (fun i (t, b, c) ->
          if i = List.length !all_functions - 1 - int_of_string inp then
            (t, true, c)
          else (t, b, c))
        !all_functions;
    initial_color := Graphics.black;
    first tree)

(** [graph_driver] the driver for the graph command*)
let graph_driver () =
  try
    if List.length !all_functions < 1 then
      print_endline
        "You have no added functions, please add functions to be able to graph."
    else (
      print_endline
        "What Function would you like to graph? Please type the corresponding \
         identifier fn. ";

      let tree = graph_function_picker () in
      let points =
        List.map
          (fun x -> (x, eval tree x))
          (sidespace !global_xmin !global_xmax)
      in
      if !first_graph = true then (
        first_graph := false;
        FinalProject.Grapher.init ();
        Unix.sleepf 0.5;
        let ymin = ymin points in
        let ymax = ymax points in
        ymin_final := ymin;
        ymax_final := ymax;
        Graphics.set_color !initial_color;
        print_points points ymin ymax;
        Graphics.set_color Graphics.black;
        print_perimeter ();
        print_x_axis (sidespace !global_xmin !global_xmax);
        print_y_axis (upspace ymin ymax))
      else
        (* Extend ymin/ymax to fit the new function *)
        let ymin = ymin points in
        let ymax = ymax points in
        ymin_final := Float.min !ymin_final ymin;
        ymax_final := Float.max !ymax_final ymax;
        redraw_active_graphs ())
  with Failure msg -> print_endline msg

(** [domain_driver] the driver for the domain command*)
let domain_driver () =
  try
    print_string "Please Enter Graphing Interval in format x1,x2: ";
    let interval = String.split_on_char ',' (read_line ()) in
    global_xmin := float_of_string (List.hd interval);
    global_xmax := float_of_string (List.hd (List.tl interval));
    let active_points =
      List.filter_map
        (fun (tree, is_on, color) ->
          if is_on then
            Some
              (List.map
                 (fun x -> (x, eval tree x))
                 (sidespace !global_xmin !global_xmax))
          else None)
        !all_functions
    in
    ymin_final := ymin_of_graphs active_points;
    ymax_final := ymax_of_graphs active_points;
    redraw_active_graphs ()
  with Failure msg -> print_endline msg

(** [range_driver] the driver for the range command*)
let range_driver () =
  try
    print_string "Please Enter Graphing Interval in format y1,y2: ";
    let interval = String.split_on_char ',' (read_line ()) in
    ymin_final := float_of_string (List.hd interval);
    ymax_final := float_of_string (List.hd (List.tl interval));
    redraw_active_graphs ()
  with Failure msg -> print_endline msg

(** [function_driver] the driver for the function command*)
let function_driver () =
  try
    print_string "Please Enter a Function: y = ";
    let s = read_line () in
    (* GETTING ERROR HERE FOR FUNCTIONS BEGINNING WITH a (-) SIGN *)
    let clean_str =
      String.to_seq s
      |> Seq.filter (fun c ->
             not
               (Char.equal c ' ' || Char.equal c '\t' || Char.equal c '\n'
              || Char.equal c '\r'))
      |> String.of_seq
    in
    let tree = search_parentheses clean_str [] in
    let _ = print_endline ("Added " ^ to_string tree) in
    all_functions :=
      ( tree,
        false,
        Graphics.rgb (Random.int 256) (Random.int 256) (Random.int 256) )
      :: !all_functions
  with Failure msg -> print_endline msg

(* if Array.length Sys.argv != 4 then print_endline "Wrong\n Arguments" else try
   FinalProject.Grapher.init (); let s = Sys.argv.(1) in let xmin =
   int_of_string Sys.argv.(2) in let xmax = int_of_string Sys.argv.(3) in (*
   cleaning the string that the user input *) let clean_str = String.to_seq s |>
   Seq.filter (fun c -> not (Char.equal c ' ' || Char.equal c '\t' || Char.equal
   c '\n' || Char.equal c '\r')) |> String.of_seq in let tree =
   search_parentheses clean_str [] in let _ = print_endline (to_string tree) in
   (* Association list formed by sample x values and y values for an equation
   that user inputs *) let points = List.map (fun x -> (x, eval tree x))
   (sidespace xmin xmax) in print_perimeter (); print_x_axis (sidespace xmin
   xmax); print_y_axis (upspace (ymin points) (ymax points)); print_points
   points (ymin points) (ymax points); quit () with Failure msg -> print_endline
   msg *)

(** [eval_driver] is the driver program for evaluating functions and points *)
let eval_driver () =
  if List.length !all_functions < 1 then
    print_endline
      "You have no added functions, please add functions to be able to \
       evaluate them."
  else (
    print_endline
      "To evaluate an added function at a given point, please type in the \
       format {fn,x}, where fn is the identifier of the function you wish to \
       evaluate, and x is a number.";
    enumerated_list 0 !all_functions;
    let args = String.split_on_char ',' (read_line ()) in
    let f = int_of_string (String.make 1 (List.hd args).[1]) in
    let xval = float_of_string (List.hd (List.tl args)) in
    print_float (eval (first (List.nth !all_functions f)) xval));
  print_endline ""

(** [diff_driver] is the driver function for evaluating derivatives at points *)
let diff_driver () =
  if List.length !all_functions < 1 then
    print_endline
      "You have no added functions, please add functions to be able to \
       differentiate them."
  else (
    print_endline
      "To differentiate an added function at a given point, please type in the \
       format {fn,x}, where fn is the identifier of the function you wish to \
       differentiate, and x is a number.";
    enumerated_list 0 !all_functions;
    let args = String.split_on_char ',' (read_line ()) in
    let f = int_of_string (String.make 1 (List.hd args).[1]) in
    let xval = float_of_string (List.hd (List.tl args)) in
    print_float (dv (first (List.nth !all_functions f)) xval);
    print_endline "")

(* Helper function *)
let rec int_helper f a b width acc =
  if a >= b then acc
  else
    let avg = (eval f a +. eval f (a +. width)) /. 2. in
    int_helper f (a +. width) b width (acc +. avg)

(** [integ_driver] is the driver function for evaluating integrals at points *)
let integ_driver () =
  if List.length !all_functions < 1 then
    print_endline
      "You have no added functions, please add functions to be able to \
       integrate them."
  else (
    print_endline
      "What Function would you like to integrate? Please type the \
       corresponding identifier fn. ";
    enumerated_list 0 !all_functions;
    let inp = String.make 1 (read_line ()).[1] in
    let tree = first (List.nth !all_functions (int_of_string inp)) in
    print_string "Please Enter Integration Interval in format x1,x2: ";
    let interval = String.split_on_char ',' (read_line ()) in
    let xmin = float_of_string (List.hd interval) in
    let xmax = float_of_string (List.hd (List.tl interval)) in
    let width = (xmax -. xmin) /. 100.0 in
    print_float (width *. int_helper tree xmin xmax width 0.);
    print_endline "")

(* Helper function to print linear regression statistics *)
let print_linreg (lst : float list list) xs =
  let r = string_of_float (List.nth (List.nth lst 0) 0) in
  let r2 = string_of_float (List.nth (List.nth lst 0) 1) in
  let slope = string_of_float (List.nth (List.nth lst 0) 2) in
  let y = string_of_float (List.nth (List.nth lst 0) 3) in
  let residuals = List.nth lst 1 in
  let resid_coords =
    String.concat ", "
      (List.map2
         (fun resid x ->
           "(" ^ string_of_float x ^ ", " ^ string_of_float resid ^ ")")
         residuals xs)
  in
  print_endline ("r: " ^ r);
  print_endline ("r^2: " ^ r2);
  print_endline ("slope: " ^ slope);
  print_endline ("y-intercept: " ^ y);
  print_endline ("Residuals: " ^ resid_coords)

(* Helper function to add values to a float list and then add that list to
   repository *)
let rec add_list acc =
  print_endline "Enter next number in the list, or type anything else to finish";
  let inp = read_float_opt () in
  match inp with
  | Some x -> add_list (x :: acc)
  | None -> List.rev acc

(** [list_driver] is the driver function to add float lists *)
let list_driver () =
  try
    let new_list = add_list [] in
    all_lists := new_list :: !all_lists;
    print_endline "List completed"
  with Failure msg -> print_endline msg

(* Helper to check if any list values are negative *)
let rec exist_negatives (lst : float list) =
  match lst with
  | h :: t -> if h < 0. then true else exist_negatives t
  | [] -> false

(** [fl_lst] is the driver for functions that take in a float list *)
let fl_lst cmd =
  try
    if List.length !all_lists < 1 then
      print_endline "You have no added lists, please add one to operate on one"
    else (
      print_endline "Which list would you like to operate on?";
      stat_enumerated_list 0 !all_lists;
      let inp = String.make 1 (read_line ()).[1] in
      let chosen = List.nth !all_lists (int_of_string inp) in
      match cmd with
      | "count" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.count chosen);
          print_newline ()
      | "total" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.total chosen);
          print_newline ()
      | "geomean" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else if exist_negatives chosen then
            print_endline
              "Geometric mean requires list with only non-negative values. Try \
               again. "
          else print_float (FinalProject.Stats.geomean chosen);
          print_newline ()
      | "harmean" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.harmean chosen);
          print_newline ()
      | "rms" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.rms chosen);
          print_newline ()
      | "mean" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.mean chosen);
          print_newline ()
      | "med" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.med chosen);
          print_newline ()
      | "min" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.min chosen);
          print_newline ()
      | "max" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.max chosen);
          print_newline ()
      | "stdev" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.stdev chosen);
          print_newline ()
      | "stdevp" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.stdevp chosen);
          print_newline ()
      | "mad" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.mad chosen);
          print_newline ()
      | "var" ->
          if List.length chosen < 2 then
            print_endline
              "Variance requires a list of length at least 2. Try again. "
          else print_float (FinalProject.Stats.var chosen);
          print_newline ()
      | "varp" ->
          if List.length chosen < 2 then
            print_endline
              "Variance requires a list of length at least 2. Try again. "
          else print_float (FinalProject.Stats.varp chosen);
          print_newline ()
      | _ -> ())
  with Failure _ ->
    print_endline
      "Something's wrong. Make sure you're picking one of the lists available \
       to you, in the form ln. "

(** [fl_lst_flt] is the driver for functions that take a float list and a float
*)
let fl_lst_flt cmd =
  try
    if List.length !all_lists < 1 then
      print_endline "You have no added lists, please add one to operate on one"
    else (
      print_endline
        "What quartile/quantile would you like to evaluate on? Quartile must\n\
        \ be 1., 2., or 3., and quantile must be a float from 0. to 1. ";
      let num = read_float () in
      print_endline "Which list would you like to operate on?";
      stat_enumerated_list 0 !all_lists;
      let inp = String.make 1 (read_line ()).[1] in
      let chosen = List.nth !all_lists (int_of_string inp) in

      match cmd with
      | "quartile" ->
          if num <> 1. || num <> 2. || num <> 3. then
            print_endline "Try again. Quartile must be 1., 2., or 3."
          else if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.quartile chosen num);
          print_newline ()
      | "quantile" ->
          if num < 0. || num > 1. then
            print_endline "Try again. Quantile must be a float from 0. to 1."
          else if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_float (FinalProject.Stats.quantile chosen num);
          print_newline ()
      | _ -> ())
  with Failure _ ->
    print_endline
      "You must input a valid float list from the given set of lists in the \
       form ln and a float quartile/quantile. "

(** [fl_lst_2] is the driver for functions that take 2 float lists (not linreg
    or summary stats) *)
let fl_lst_2 cmd =
  try
    if List.length !all_lists < 1 then
      print_endline "You have no added lists, please add one to operate on one"
    else (
      print_endline "What's the first list you would like to evaluate on? ";
      stat_enumerated_list 0 !all_lists;
      let inp1 = String.make 1 (read_line ()).[1] in
      let list1 = List.nth !all_lists (int_of_string inp1) in
      print_endline "What's the second list you would like to operate on?";
      stat_enumerated_list 0 !all_lists;
      let inp2 = String.make 1 (read_line ()).[1] in
      let list2 = List.nth !all_lists (int_of_string inp2) in

      if List.length list1 < 2 || List.length list2 < 2 then
        print_endline "Lists must have at least 2 elements each. Try again. "
      else if List.length list1 <> List.length list2 then
        print_endline "Lists must have the same length. Try again. "
      else
        match cmd with
        | "cov" ->
            print_float (FinalProject.Stats.cov list1 list2);
            print_newline ()
        | "covp" ->
            print_float (FinalProject.Stats.covp list1 list2);
            print_newline ()
        | "pearson" ->
            print_float (FinalProject.Stats.pearson list1 list2);
            print_newline ()
        | "spearman" ->
            print_float (FinalProject.Stats.spearman list1 list2);
            print_newline ()
        | _ -> ())
  with Failure _ ->
    print_endline
      "Something's wrong. Make sure you're picking one of the lists available \
       to you, in the form ln. "

(** [sum_stats] is the driver for the summary stats function *)
let sum_stats cmd =
  try
    if List.length !all_lists < 1 then
      print_endline "You have no added lists, please add one to operate on one"
    else (
      print_endline "Which list would you like to see summary stats of?";
      stat_enumerated_list 0 !all_lists;
      let inp = String.make 1 (read_line ()).[1] in
      let chosen = List.nth !all_lists (int_of_string inp) in

      match cmd with
      | "stats" ->
          if List.length chosen < 1 then
            print_endline "List must be non-empty. Try again. "
          else print_endline (FinalProject.Stats.stats chosen);
          print_newline ()
      | _ -> ())
  with Failure _ ->
    print_endline
      "Something's wrong. Make sure you're picking one of the lists available \
       to you, in the form ln. "

(** [linreg_fl] is the driver for the linear regression function *)
let linreg_fl cmd =
  try
    if List.length !all_lists < 1 then
      print_endline "You have no added lists, please add one to operate on one"
    else (
      print_endline "Which list would you like to use as your x-coordinates?";
      stat_enumerated_list 0 !all_lists;
      let inp = String.make 1 (read_line ()).[1] in
      let xs = List.nth !all_lists (int_of_string inp) in
      print_endline "Which list would you like to use as your y-coordinates?";
      stat_enumerated_list 0 !all_lists;
      let inp2 = String.make 1 (read_line ()).[1] in
      let ys = List.nth !all_lists (int_of_string inp2) in
      match cmd with
      | "linreg" ->
          if List.length xs < 2 || List.length ys < 2 then
            print_endline
              "Lists must have at least 2 elements each. Try again. "
          else if List.length xs <> List.length ys then
            print_endline "Lists must have the same length. Try again. "
          else
            let linreg_list = FinalProject.Stats.linreg xs ys in
            let m = List.nth (List.nth linreg_list 0) 2 in
            let b = List.nth (List.nth linreg_list 0) 3 in
            if m < 0. then
              let clean_str =
                String.to_seq
                  ("(" ^ string_of_float m ^ ")" ^ "*x+" ^ string_of_float b)
                |> Seq.filter (fun c ->
                       not
                         (Char.equal c ' ' || Char.equal c '\t'
                        || Char.equal c '\n' || Char.equal c '\r'))
                |> String.of_seq
              in
              let tree = search_parentheses clean_str [] in
              let _ = print_endline ("Added " ^ to_string tree) in
              all_functions :=
                ( tree,
                  false,
                  Graphics.rgb (Random.int 256) (Random.int 256)
                    (Random.int 256) )
                :: !all_functions
            else
              let clean_str =
                String.to_seq (string_of_float m ^ "*x+" ^ string_of_float b)
                |> Seq.filter (fun c ->
                       not
                         (Char.equal c ' ' || Char.equal c '\t'
                        || Char.equal c '\n' || Char.equal c '\r'))
                |> String.of_seq
              in
              let tree = search_parentheses clean_str [] in
              let _ = print_endline ("Added " ^ to_string tree) in
              all_functions :=
                ( tree,
                  false,
                  Graphics.rgb (Random.int 256) (Random.int 256)
                    (Random.int 256) )
                :: !all_functions;
              print_linreg linreg_list xs;
              print_newline ()
      | _ -> ())
  with Failure _ ->
    print_endline
      "Something's wrong. Make sure you're picking one of the lists available \
       to you, in the form ln. "

(** [driver_helper] lets the main program run and continuously asks for input
    from the user via the driver functions *)
let rec driver_helper () =
  try
    let main_input = String.trim (read_line ()) in
    match main_input with
    | "function" ->
        function_driver ();
        driver_helper ()
    | "list" ->
        list_driver ();
        driver_helper ()
    | "graph" ->
        graph_driver ();
        driver_helper ()
    | "eval" ->
        eval_driver ();
        driver_helper ()
    | "current" ->
        enumerated_list 0 !all_functions;
        driver_helper ()
    | "diff" ->
        diff_driver ();
        driver_helper ()
    | "integrate" ->
        integ_driver ();
        driver_helper ()
    | "domain" ->
        domain_driver ();
        driver_helper ()
    | "range" ->
        range_driver ();
        driver_helper ()
    (* First group of stat functions below *)
    | "count" ->
        fl_lst "count";
        driver_helper ()
    | "total" ->
        fl_lst "total";
        driver_helper ()
    | "geomean" ->
        fl_lst "geomean";
        driver_helper ()
    | "harmean" ->
        fl_lst "harmean";
        driver_helper ()
    | "rms" ->
        fl_lst "rms";
        driver_helper ()
    | "mean" ->
        fl_lst "mean";
        driver_helper ()
    | "med" ->
        fl_lst "med";
        driver_helper ()
    | "min" ->
        fl_lst "min";
        driver_helper ()
    | "max" ->
        fl_lst "max";
        driver_helper ()
    | "stdev" ->
        fl_lst "stdev";
        driver_helper ()
    | "stdevp" ->
        fl_lst "stdevp";
        driver_helper ()
    | "mad" ->
        fl_lst "mad";
        driver_helper ()
    | "var" ->
        fl_lst "var";
        driver_helper ()
    | "varp" ->
        fl_lst "varp";
        driver_helper ()
    (* Second group of stat functions below *)
    | "quartile" ->
        fl_lst_flt "quartile";
        driver_helper ()
    | "quantile" ->
        fl_lst_flt "quantile";
        driver_helper ()
    (* Third group of stat functions below *)
    | "cov" ->
        fl_lst_2 "cov";
        driver_helper ()
    | "covp" ->
        fl_lst_2 "covp";
        driver_helper ()
    | "pearson" ->
        fl_lst_2 "pearson";
        driver_helper ()
    | "spearman" ->
        fl_lst_2 "spearman";
        driver_helper ()
    (* Summary stats below *)
    | "stat" ->
        sum_stats "stats";
        driver_helper ()
    (* Linreg below *)
    | "linreg" ->
        linreg_fl "linreg";
        driver_helper ()
    (* Help functions below *)
    | "stathelp" ->
        print_endline
          "All lists must be float lists (i.e. every element must have a \
           decimal point).\n\
           Multiple arguments must be separated by spaces.\n\
           {count} gives the number of elements in a given list\n\
           {total} gives the sum of the inputted values in a given list\n\
           {geomean} gives the geometric mean (product of values raised to \
           1/(number of values)) of a given list\n\
           {harmean} give the harmonic mean (number of values divded by sum of \
           reciprocals of each value) of a given list\n\
           {rms} gives the root mean square (aka quadratic mean, root of \
           arithmetic mean of values squared) of a given list\n\
           {mean} gives the arithmetic mean of a given list\n\
          \ \n\
           {med} gives the median (middle data point; average of middle two \
           data points if list has even number of values) of a given list \n\
           {min} gives the minimum value of a given list\n\
           {max} gives the maximum value of a given list\n\
           {quartile} takes a list and a quartile (integer value from 1 to 3) \
           and gives that quartile of the list\n\
           {quantile} takes a list and a quantile/percentage (float value 0.0 \
           to 1.0) and gives the number that's greater\n\
           than that percentage of values in the list. Will not necessarily \
           return a value in the list.\n\
          \ \n\
           {stdev} gives the sample standard deviation of a given list\n\
           {stdevp} gives the population standard deviation of a given list\n\
           {var} gives the sample variance of a given list (must have at least \
           2 elements)\n\
           {varp} gives the population variance of a given list (must have at \
           least 2 elements)\n\
           {mad} gives the mean absolute deviation (average distance between \
           mean and each value) of a given list\n\
           {cov} gives the sample covariance between two given lists (both \
           must have at least 2 elements and be same length)\n\
           {covp} gives the population covariance between two given lists\n\
           (both must have at least 2 elements and be same length)\n\
          \ \n\
           {pearson} gives the Pearson coefficient (linear correlation) \
           between two given lists\n\
           (both must have at least 2 elements and be same length)\n\
           {spearman} gives the Spearman coefficient (Pearson coefficient of \
           rank values of lists) between two given lists\n\
           (both must have at least 2 elements and be same length) \n\
          \ \n\
           {stats} give summary stats (min, median, mean, quartiles, max) of a \
           given list\n\
           {linreg} gives a list containing a the r, r^2, y-intercept, and \
           slope of the line of best fit,\n\
          \ along with a list of residuals, for a given list.\n\
          \ Also automatically puts the line of best fit into your function \
           list.";
        driver_helper ()
    | "help" ->
        print_endline
          "{function} allows you to add a function\n\
           {list} allows you to add a new float list\n\
           {eval} alows you to evaluate a function at a specific point\n\
           {domain} allows you to change the domain of the grapher\n\
           {range} allows you to change the range of the grapher\n\
           {graph} allows you to graph an added function\n\
           {current} prints out all the current function binds, in case you \
           need to use them\n\
           {diff} allows you to take a derivative of an added function\n\
           {integrate} allows you to take a definite integral of an added \
           function\n\
           {stat} allows you to find statistics of float lists\n\
           {stathelp} allows you to see all stat functions and their meanings\n\
           {help} displays a list of commands\n\
           Any other command simply prompts you again.\n\
           Note: Please enter input exactly as stated (excluding curly braces)";
        driver_helper ()
    | _ -> driver_helper ()
  with _ ->
    print_endline
      "Please make sure to format whatever you're doing carefully. There was \
       an error caught. All functions must be inputted without spaces, and \
       with operators between every term, (for example, 5x should be inputted \
       as 5*x). Functions beginning with a negative sign must be wrapped in \
       parentheses. Also, make sure that a function is not undefined in the \
       window you're graphing in. Make sure the graphing window is open at all \
       times. DO NOT CLOSE IT OR THE PROGRAM WILL CRASH. Also, the domain and \
       range commands only run properly when you've already graphed \
       something. ";
    driver_helper ()

let () =
  print_endline
    "Welcome to the Graphing Calculator Program. Type 'help' for a list of \
     commands.";
  driver_helper ()
