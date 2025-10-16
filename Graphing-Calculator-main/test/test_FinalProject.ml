open OUnit2
open FinalProject.EquationTree
open FinalProject.Stats
open FinalProject.Grapher

let to_string_equation_tree_test tree expected =
  "The to_string method of an equation tree should be as expected" >:: fun _ ->
  assert_equal (FinalProject.EquationTree.to_string tree) expected
    ~printer:(fun x -> x)

let evaluate_tree_test tree value expected =
  "The evaluation of the tree for a given value should be as expected"
  >:: fun _ ->
  assert_equal
    (FinalProject.EquationTree.eval tree value)
    expected ~printer:string_of_float

(* Helper function to compare two floats with tolerance *)
let float_eq ~epsilon a b = abs_float (a -. b) < epsilon

(* Recursive helper to compare float lists with tolerance *)
let rec float_list_eq ~epsilon l1 l2 =
  match (l1, l2) with
  | [], [] -> true
  | x1 :: xs1, x2 :: xs2 ->
      float_eq ~epsilon x1 x2 && float_list_eq ~epsilon xs1 xs2
  | _ -> false

(* Compare float list list *)
let float_list_list_eq ~epsilon l1 l2 =
  List.length l1 = List.length l2
  && List.for_all2 (float_list_eq ~epsilon) l1 l2

(* Custom assert function *)
let assert_float_list_list_equal ~epsilon expected actual _ctx =
  assert_bool "Float list list not approximately equal"
    (float_list_list_eq ~epsilon expected actual)

let test_reg testing =
  let xs = [ 2.5; 1.0; 3.0; 4.0; 5.0 ] in
  let ys = [ 4.1; 2.0; 6.0; 8.1; 10.0 ] in
  let result = linreg xs ys in
  let expected =
    [
      [
        0.983783397589418795;
        0.991858557249681083;
        2.06847826086956532;
        -0.37228260869565144;
      ];
      [
        -0.698913043478262;
        0.303804347826086119;
        0.166847826086955031;
        0.198369565217389798;
        0.0298913043478243878;
      ];
    ]
  in
  assert_float_list_list_equal ~epsilon:1e-6 expected result testing

let tests =
  "test suite"
  >::: [
         (* Below: tests tree evaluation (constants and variables) *)
         to_string_equation_tree_test (make_leaf (Constant 3.0)) "3.";
         to_string_equation_tree_test
           (make_tree "+" (make_leaf (Constant 3.0)) (make_leaf (Constant 4.0)))
           "3.+4.";
         to_string_equation_tree_test
           (make_tree "+" (make_leaf (Constant 3.0)) (make_leaf Identity))
           "3.+x";
         to_string_equation_tree_test
           (make_tree "*" (make_leaf (Constant 4.0))
              (make_tree "+" (make_leaf (Constant 3.0)) (make_leaf Identity)))
           "4.*3.+x";
         evaluate_tree_test (make_leaf (Constant 3.0)) 0. 3.;
         evaluate_tree_test
           (make_tree "+" (make_leaf (Constant 3.0)) (make_leaf (Constant 4.0)))
           0. 7.;
         evaluate_tree_test
           (make_tree "+" (make_leaf (Constant 3.0)) (make_leaf Identity))
           10. 13.;
         evaluate_tree_test
           (make_tree "*" (make_leaf (Constant 3.0)) (make_leaf Identity))
           7. 21.;
         (* Below: tests stats functions *)
         ( "harmonic mean" >:: fun _ ->
           assert_equal
             (FinalProject.Stats.harmean [ 1.0; 2.7; 0.1; 8.6 ])
             0.348230353929214143 ~printer:string_of_float );
         ( "geometric mean" >:: fun _ ->
           assert_equal
             (FinalProject.Stats.geomean [ 1.0; 2.7; 0.1; 8.6 ])
             1.23442740244375471 ~printer:string_of_float );
         ( "mean" >:: fun _ ->
           assert_equal
             (FinalProject.Stats.mean [ 1.0; -2.7; 0.1; 8.6 ])
             1.74999999999999978 ~printer:string_of_float );
         ( "med" >:: fun _ ->
           assert_equal
             (FinalProject.Stats.med [ 1.0; -2.7; 0.1; 8.6 ])
             0.55 ~printer:string_of_float );
         ( "quartile" >:: fun _ ->
           assert_equal
             (FinalProject.Stats.quartile [ 1.0; 3.8; 2.3; -2.7; 0.1; 8.6 ] 1.)
             0.1 ~printer:string_of_float );
         ( "quantile" >:: fun _ ->
           assert_equal
             (FinalProject.Stats.quantile
                [ 1.0; 3.8; 2.3; -2.7; 0.1; 8.6 ]
                0.38)
             0.90999999999999992 ~printer:string_of_float );
         ( "stdevp" >:: fun _ ->
           assert_equal
             (FinalProject.Stats.stdevp [ 1.0; 3.8; 2.3; -2.7; 0.1; 8.6 ])
             3.49734025923828096 ~printer:string_of_float );
         ( "covp" >:: fun _ ->
           assert_equal
             (FinalProject.Stats.covp
                [ 1.0; 3.8; 2.3; -2.7; 0.1; 8.6 ]
                [ 3.0; 7.0; -22.3; 1.7; 0.1; 8.6 ])
             8.63972222222222186 ~printer:string_of_float );
         ( "mad" >:: fun _ ->
           assert_equal
             (FinalProject.Stats.mad [ 1.0; 3.8; 2.3; -2.7; 0.1; 8.6 ])
             2.71666666666666679 ~printer:string_of_float );
         ( "pearson" >:: fun _ ->
           assert_equal
             (FinalProject.Stats.pearson
                [ 1.0; 3.8; 2.3; -2.7; 0.1; 8.6 ]
                [ 3.0; 7.0; -22.3; 1.7; 0.1; 8.6 ])
             0.240787657023494056 ~printer:string_of_float );
         ( "spearman" >:: fun _ ->
           assert_equal
             (FinalProject.Stats.spearman
                [ 1.0; 3.8; 2.3; -2.7; 0.1; 8.6 ]
                [ 3.0; 7.0; -22.3; 1.7; 0.1; 8.6 ])
             0.6 ~printer:string_of_float );
         "linreg" >:: test_reg;
         ( "stats" >:: fun _ ->
           assert_equal
             (FinalProject.Stats.stats [ 1.0; 3.8; 2.3; -2.7; 0.1; 8.6 ])
             "Min: -2.7; Q1: 0.1; Median: 1.65; Mean: 2.18333333333; Q3: 3.8; \
              Max: 8.6" );
         (* Below: more tree evaluation functions*)
         evaluate_tree_test
           (make_tree "/"
              (make_unary_tree "sin" (make_leaf (Constant 3.0)))
              (make_unary_tree "cos" (make_leaf (Constant 3.0))))
           7.
           (eval (make_unary_tree "tan" (make_leaf (Constant 3.0))) 8.);
         evaluate_tree_test
           (make_tree "+"
              (make_tree "^"
                 (make_unary_tree "cot" (make_leaf (Constant 1.0)))
                 (make_leaf (Constant 2.0)))
              (make_leaf (Constant 1.0)))
           7.
           (eval
              (make_tree "^"
                 (make_unary_tree "csc" (make_leaf (Constant 1.0)))
                 (make_leaf (Constant 2.0)))
              8.);
         evaluate_tree_test
           (make_tree "^"
              (make_leaf (Constant 10.0))
              (make_unary_tree "log" (make_leaf (Constant 1000.0))))
           7. 1000.;
         evaluate_tree_test
           (make_unary_tree "ln" (make_leaf (Constant 1.)))
           7. 0.;
         evaluate_tree_test
           (make_tree "^"
              (make_unary_tree "sqrt" (make_leaf (Constant 55.5)))
              (make_leaf (Constant 2.)))
           7. 55.5;
         evaluate_tree_test
           (make_tree "-"
              (make_tree "^"
                 (make_unary_tree "sec" (make_leaf (Constant 1.0)))
                 (make_leaf (Constant 2.0)))
              (make_leaf (Constant 1.0)))
           7.
           (eval
              (make_tree "^"
                 (make_unary_tree "tan" (make_leaf (Constant 1.0)))
                 (make_leaf (Constant 2.0)))
              8.);
         to_string_equation_tree_test
           (make_tree "/"
              (make_unary_tree "sin" (make_leaf (Constant 3.0)))
              (make_unary_tree "cos" (make_leaf (Constant 3.0))))
           "sin(3.)/cos(3.)";
         to_string_equation_tree_test
           (make_tree "+"
              (make_tree "^"
                 (make_unary_tree "cot" (make_leaf (Constant 1.0)))
                 (make_leaf (Constant 2.0)))
              (make_leaf (Constant 1.0)))
           "cot(1.)^2.+1.";
         to_string_equation_tree_test
           (make_tree "^"
              (make_leaf (Constant 10.0))
              (make_unary_tree "log" (make_leaf (Constant 1000.0))))
           "10.^log(1000.)";
         to_string_equation_tree_test
           (make_unary_tree "ln" (make_leaf (Constant 1.)))
           "ln(1.)";
         to_string_equation_tree_test
           (make_tree "^"
              (make_unary_tree "sqrt" (make_leaf (Constant 55.5)))
              (make_leaf (Constant 2.)))
           "sqrt(55.5)^2.";
         to_string_equation_tree_test
           (make_tree "-"
              (make_tree "^"
                 (make_unary_tree "sec" (make_leaf (Constant 1.0)))
                 (make_leaf (Constant 2.0)))
              (make_leaf (Constant 1.0)))
           "sec(1.)^2.-1.";
         (* Tests for Grapher.mli *)
         ( "ymin_of_graphs" >:: fun _ ->
           assert_equal
             (ymin_of_graphs
                [
                  [
                    (0.328109, 0.729134);
                    (0.195320, 0.862014);
                    (0.703122, 0.441873);
                    (0.914730, 0.082134);
                  ];
                  [
                    (0.117308, 0.501823);
                    (0.863092, 0.129387);
                    (0.309284, 0.792301);
                    (0.473201, 0.345182);
                  ];
                  [
                    (0.982310, 0.421093);
                    (0.628309, 0.732184);
                    (0.120984, 0.839201);
                    (0.405198, 0.098321);
                  ];
                  [
                    (0.204918, 0.719283);
                    (0.678320, 0.301284);
                    (0.573092, 0.602130);
                    (0.831024, 0.753209);
                  ];
                  [
                    (0.349201, 0.910283);
                    (0.204139, 0.482019);
                    (0.639120, 0.320198);
                    (0.792134, 0.109283);
                  ];
                ])
             0.082134 ~printer:string_of_float );
         ( "ymax_of_graphs" >:: fun _ ->
           assert_equal
             (ymax_of_graphs
                [
                  [
                    (0.328109, 0.729134);
                    (0.195320, 0.862014);
                    (0.703122, 0.441873);
                    (0.914730, 0.082134);
                  ];
                  [
                    (0.117308, 0.501823);
                    (0.863092, 0.129387);
                    (0.309284, 0.792301);
                    (0.473201, 0.345182);
                  ];
                  [
                    (0.982310, 0.421093);
                    (0.628309, 0.732184);
                    (0.120984, 0.839201);
                    (0.405198, 0.098321);
                  ];
                  [
                    (0.204918, 0.719283);
                    (0.678320, 0.301284);
                    (0.573092, 0.602130);
                    (0.831024, 0.753209);
                  ];
                  [
                    (0.349201, 0.910283);
                    (0.204139, 0.482019);
                    (0.639120, 0.320198);
                    (0.792134, 0.109283);
                  ];
                ])
             0.910283 ~printer:string_of_float );
         ( "sidespacing" >:: fun _ ->
           assert_equal (sidespace 0.0 50.)
             [
               0.;
               1.;
               2.;
               3.;
               4.;
               5.;
               6.;
               7.;
               8.;
               9.;
               10.;
               11.;
               12.;
               13.;
               14.;
               15.;
               16.;
               17.;
               18.;
               19.;
               20.;
               21.;
               22.;
               23.;
               24.;
               25.;
               26.;
               27.;
               28.;
               29.;
               30.;
               31.;
               32.;
               33.;
               34.;
               35.;
               36.;
               37.;
               38.;
               39.;
               40.;
               41.;
               42.;
               43.;
               44.;
               45.;
               46.;
               47.;
               48.;
               49.;
               50.;
             ] );
         ( "upspacing" >:: fun _ ->
           assert_equal (upspace 0.0 50.0)
             [
               0.;
               1.;
               2.;
               3.;
               4.;
               5.;
               6.;
               7.;
               8.;
               9.;
               10.;
               11.;
               12.;
               13.;
               14.;
               15.;
               16.;
               17.;
               18.;
               19.;
               20.;
               21.;
               22.;
               23.;
               24.;
               25.;
               26.;
               27.;
               28.;
               29.;
               30.;
               31.;
               32.;
               33.;
               34.;
               35.;
               36.;
               37.;
               38.;
               39.;
               40.;
               41.;
               42.;
               43.;
               44.;
               45.;
               46.;
               47.;
               48.;
               49.;
               50.;
             ] );
       ]

let _ = run_test_tt_main tests
