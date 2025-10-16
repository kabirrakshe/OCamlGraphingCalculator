let count lst = float_of_int (List.length lst)

let rec total lst =
  match lst with
  | [] -> 0.0
  | h :: t -> h +. total t

(* Helper function to compute the product of all elements of a float list. *)
let rec prod (lst : float list) (acc : float) =
  List.fold_left (fun x y -> x *. y) 1.0 lst

let geomean lst = prod lst 1.0 ** (1.0 /. count lst)
let harmean lst = count lst /. total (List.map (fun x -> 1.0 /. x) lst)

let rms lst =
  let sqrd = List.map (fun x -> x *. x) lst in
  sqrt (total sqrd /. count lst)

let mean lst = total lst /. count lst

(* Helper function to sort all elements in a list (not necessarily floats). *)
let sort lst = List.sort (fun a b -> compare a b) lst

let med lst =
  let len = List.length lst in
  let lst1 = sort lst in
  if len mod 2 = 1 then List.nth lst1 (len / 2)
  else (List.nth lst1 (len / 2) +. List.nth lst1 ((len / 2) - 1)) /. 2.0

let min lst =
  let lst1 = sort lst in
  List.nth lst1 0

let max lst =
  let len = List.length lst in
  let lst1 = sort lst in
  List.nth lst1 (len - 1)

(* Helper function for slicing list for quartile calculation *)
let slice lst start len =
  let rec take n l acc =
    match (l, n) with
    | _, 0 -> List.rev acc
    | [], _ -> List.rev acc
    | x :: xs, _ -> take (n - 1) xs (x :: acc)
  in
  let rec drop n l =
    match (l, n) with
    | l, 0 -> l
    | [], _ -> []
    | _ :: xs, n -> drop (n - 1) xs
  in
  take len (drop start lst) []

let quartile lst qr =
  let sorted = sort lst in
  let len = List.length sorted in
  let lower = slice sorted 0 (len / 2) in
  let upper =
    slice sorted (if len mod 2 = 0 then len / 2 else (len / 2) + 1) (len / 2)
  in
  match qr with
  | 1. -> med lower
  | 2. -> med sorted
  | 3. -> med upper
  | _ -> 0.0

let quantile lst qt =
  let sorted = sort lst in
  if qt <= 0.0 then List.nth sorted 0
  else if qt >= 1.0 then List.nth sorted (List.length sorted - 1)
  else
    let len = List.length sorted in
    let float_len = float_of_int (len - 1) in
    let position_index = float_len *. qt in
    let lower_index = int_of_float position_index in
    let upper_index = lower_index + 1 in

    let lower_num = List.nth sorted lower_index in
    let upper_num = List.nth sorted upper_index in

    let dist =
      (qt -. (float_of_int lower_index /. float_len)) /. (1.0 /. float_len)
    in

    lower_num +. (dist *. (upper_num -. lower_num))

(* Helper function (used in variance calculations) to compute the sum of the
   squares of all differences between element of a list and that list's mean. *)
let var_helper lst =
  let mn = mean lst in
  let sqrd = List.map (fun x -> (x -. mn) *. (x -. mn)) lst in
  total sqrd

let var lst = var_helper lst /. (float_of_int (List.length lst) -. 1.0)
let varp lst = var_helper lst /. float_of_int (List.length lst)
let stdev lst = lst |> var |> sqrt
let stdevp lst = lst |> varp |> sqrt

let mad lst =
  let mn = mean lst in
  let subtr = List.map (fun x -> abs_float (x -. mn)) lst in
  total subtr /. float_of_int (List.length lst)

(* Helper function (used in covariance and Pearson coefficient calculations) to
   compute the sum of the products of the differences between corresponding
   elements of two given float lists and their respective lists' means. *)
let cov_helper lst1 lst2 =
  let mn1 = mean lst1 in
  let mn2 = mean lst2 in
  let mapped = List.map2 (fun x y -> (x -. mn1) *. (y -. mn2)) lst1 lst2 in
  total mapped

let cov lst1 lst2 =
  cov_helper lst1 lst2 /. (float_of_int (List.length lst1) -. 1.0)

let covp lst1 lst2 = cov_helper lst1 lst2 /. float_of_int (List.length lst2)

let pearson lst1 lst2 =
  let mn1 = mean lst1 in
  let mn2 = mean lst2 in
  let sqrd1 = total (List.map (fun x -> (x -. mn1) *. (x -. mn1)) lst1) in
  let sqrd2 = total (List.map (fun y -> (y -. mn2) *. (y -. mn2)) lst2) in
  cov_helper lst1 lst2 /. sqrt (sqrd1 *. sqrd2)

(* Helper function to drop the first n elements of a list *)
let rec tl_n n lst =
  if n <= 0 then lst
  else
    match lst with
    | [] -> []
    | _ :: rest -> tl_n (n - 1) rest

(* Helper function to calculate ranks of elements in a list needed for Spearman
   coefficient calculation. *)
let calculate_ranks (lst : float list) : float list =
  (* Pair each value with its original index *)
  let indexed = List.mapi (fun i v -> (v, i)) lst in

  (* Sort by value *)
  let sorted = List.sort (fun (a, _) (b, _) -> compare a b) indexed in

  (* Assign ranks, handling ties by averaging *)
  let rec assign_ranks items current_rank acc =
    match items with
    | [] -> acc
    | (v, _) :: _ ->
        (* Take all items with the same value *)
        let tied, rest = List.partition (fun (v', _) -> v = v') items in
        let tie_count = List.length tied in
        let avg_rank =
          current_rank +. ((float_of_int tie_count -. 1.0) /. 2.0)
        in
        let acc' =
          List.fold_left (fun a (_, i) -> (i, avg_rank) :: a) acc tied
        in
        assign_ranks rest (current_rank +. float_of_int tie_count) acc'
  in

  (* Assign ranks and sort back to original order *)
  let ranked = assign_ranks sorted 1.0 [] in
  let sorted_by_index =
    List.sort (fun (i1, _) (i2, _) -> compare i1 i2) ranked
  in
  List.map snd sorted_by_index

let spearman (list1 : float list) (list2 : float list) : float =
  let ranks1 = calculate_ranks list1 in
  let ranks2 = calculate_ranks list2 in

  let covar = cov ranks1 ranks2 in
  let st1 = stdev ranks1 in
  let st2 = stdev ranks2 in

  covar /. (st1 *. st2)

let stats lst =
  "Min: "
  ^ string_of_float (min lst)
  ^ "; Q1: "
  ^ string_of_float (quartile lst 1.)
  ^ "; Median: "
  ^ string_of_float (med lst)
  ^ "; Mean: "
  ^ string_of_float (mean lst)
  ^ "; Q3: "
  ^ string_of_float (quartile lst 3.)
  ^ "; Max: "
  ^ string_of_float (max lst)

let linreg xs ys =
  let x_mean = mean xs in
  let y_mean = mean ys in

  (* Compute slope (m) and intercept (b) *)
  let numerator, denominator =
    List.fold_left2
      (fun (num, den) x y ->
        let x_dev = x -. x_mean in
        let y_dev = y -. y_mean in
        (num +. (x_dev *. y_dev), den +. (x_dev *. x_dev)))
      (0.0, 0.0) xs ys
  in
  let slope = numerator /. denominator in
  let intercept = y_mean -. (slope *. x_mean) in

  (* Compute predicted ys and residuals *)
  let predicted_ys = List.map (fun x -> (slope *. x) +. intercept) xs in
  let residuals = List.map2 (fun y y_hat -> y -. y_hat) ys predicted_ys in

  (* Compute r and r² *)
  let ss_tot =
    List.fold_left (fun acc y -> acc +. ((y -. y_mean) ** 2.0)) 0.0 ys
  in
  let ss_res =
    List.fold_left (fun acc res -> acc +. (res ** 2.0)) 0.0 residuals
  in
  let r_squared = 1.0 -. (ss_res /. ss_tot) in

  let r =
    let y_dev_sum_sq =
      List.fold_left (fun acc y -> acc +. ((y -. y_mean) ** 2.0)) 0.0 ys
    in
    let x_dev_sum_sq =
      List.fold_left (fun acc x -> acc +. ((x -. x_mean) ** 2.0)) 0.0 xs
    in
    numerator /. sqrt (x_dev_sum_sq *. y_dev_sum_sq)
  in

  [ [ r_squared; r; slope; intercept ]; residuals ]
