let screen_width = 1000
let screen_height = 1000
let perimeterx = 175
let preimetery = 175
let sizex = 650
let sizey = 650
let originx = 225
let originy = 225
let widthx = 550
let widthy = 550

(** IMPORTANT: n MUST be a factor of widthx and widthy AKA widthx and widthy
    MUST be divisible by n! *)
let n = 50

(* Variable Names in Case of Use *)
let alpha_map =
  [|
    "a";
    "b";
    "c";
    "d";
    "f";
    "g";
    "h";
    "j";
    "k";
    "l";
    "m";
    "n";
    "o";
    "q";
    "r";
    "s";
    "t";
    "u";
    "v";
    "w";
    "y";
    "z";
  |]

let round_2 f = floor ((f *. 100.0) +. 0.5) /. 100.0
