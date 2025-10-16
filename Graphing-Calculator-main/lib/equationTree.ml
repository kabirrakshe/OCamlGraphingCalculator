type operator =
  | Binary of string * (float -> float -> float)
  | Unary of string * (float -> float)

type term =
  | Constant of float
  | Identity

type t =
  | Node of operator * t * t
  | UnaryNode of operator * t
  | Leaf of term

let make_leaf (tm : term) = Leaf tm

let term_to_string = function
  | Constant f -> string_of_float f
  | Identity -> "x"

let operator_to_string = function
  | Binary (o, _) -> o
  | Unary (o, _) -> o

let rec to_string = function
  | Node (op, lt, rt) -> to_string lt ^ operator_to_string op ^ to_string rt
  | UnaryNode (op, mt) -> operator_to_string op ^ "(" ^ to_string mt ^ ")"
  | Leaf dt -> term_to_string dt

let rec eval (tr : t) (x : float) : float =
  match tr with
  | Node (Binary (_, op), lt, rt) -> op (eval lt x) (eval rt x)
  | Leaf dt -> (
      match dt with
      | Identity -> x
      | Constant c -> c)
  | UnaryNode (Unary (_, op), mt) -> op (eval mt x)
  | _ -> raise (failwith "Op wrong format")

let make_tree op lt rt =
  match op with
  | "*" -> Node (Binary ("*", ( *. )), lt, rt)
  | "^" -> Node (Binary ("^", ( ** )), lt, rt)
  | "+" -> Node (Binary ("+", ( +. )), lt, rt)
  | "-" -> Node (Binary ("-", ( -. )), lt, rt)
  | "/" -> Node (Binary ("/", ( /. )), lt, rt)
  | _ -> raise (failwith "Op wrong format")

let make_unary_tree op mt =
  match op with
  | "sin" -> UnaryNode (Unary ("sin", sin), mt)
  | "cos" -> UnaryNode (Unary ("cos", cos), mt)
  | "tan" -> UnaryNode (Unary ("tan", tan), mt)
  | "csc" -> UnaryNode (Unary ("csc", fun x -> 1. /. sin x), mt)
  | "sec" -> UnaryNode (Unary ("sec", fun x -> 1. /. cos x), mt)
  | "cot" -> UnaryNode (Unary ("cot", fun x -> 1. /. tan x), mt)
  | "log" -> UnaryNode (Unary ("log", log10), mt)
  | "ln" -> UnaryNode (Unary ("ln", log), mt)
  | "sqrt" -> UnaryNode (Unary ("sqrt", sqrt), mt)
  | _ -> raise (failwith "Op wrong format")

let (all_functions : (t * bool * int) list ref) = ref []
