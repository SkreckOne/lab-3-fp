open Lab_3_fp.Types
open Lab_3_fp.Algo

let eps = 1e-7
let check_float = Alcotest.(check (float eps))

let test_linear () =
  let pts = [ { x = 0.0; y = 0.0 }; { x = 2.0; y = 10.0 } ] in
  check_float "Linear: middle point" 5.0 (linear_algo pts 1.0);
  check_float "Linear: node point" 10.0 (linear_algo pts 2.0);
  check_float "Linear: start point" 0.0 (linear_algo pts 0.0)
;;

let test_lagrange () =
  let pts = [ { x = 0.0; y = 0.0 }; { x = 1.0; y = 1.0 }; { x = 2.0; y = 4.0 } ] in
  check_float "Lagrange: x=0.5 => y=0.25" 0.25 (lagrange_algo pts 0.5);
  check_float "Lagrange: x=1.5 => y=2.25" 2.25 (lagrange_algo pts 1.5);
  check_float "Lagrange: node check" 4.0 (lagrange_algo pts 2.0)
;;

let test_newton () =
  let pts = [ { x = 0.0; y = 0.0 }; { x = 1.0; y = 1.0 }; { x = 2.0; y = 4.0 } ] in
  check_float "Newton: x=0.5 => y=0.25" 0.25 (newton_algo pts 0.5);
  check_float "Newton: x=1.5 => y=2.25" 2.25 (newton_algo pts 1.5);
  let pts_cubic =
    [ { x = 0.; y = 0. }; { x = 1.; y = 1. }; { x = 2.; y = 8. }; { x = 3.; y = 27. } ]
  in
  check_float "Newton cubic: x=2.5" 15.625 (newton_algo pts_cubic 2.5)
;;

let test_consistency () =
  let pts = [ { x = 0.; y = 1. }; { x = 1.; y = 3. }; { x = 2.; y = 2. }; { x = 4.; y = 5. } ] in
  let target = 2.5 in
  let res_l = lagrange_algo pts target in
  let res_n = newton_algo pts target in
  check_float "Newton and Lagrange should be equal" res_l res_n
;;

let () =
  let open Alcotest in
  run
    "Interpolation Lab Tests"
    [ "Linear", [ test_case "Basic" `Quick test_linear ]
    ; "Lagrange", [ test_case "Quadratic" `Quick test_lagrange ]
    ; "Newton", [ test_case "Quadratic and Cubic" `Quick test_newton ]
    ; "Consistency", [ test_case "Newton vs Lagrange" `Quick test_consistency ]
    ]
;;
