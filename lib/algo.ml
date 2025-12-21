open Types

let newton_algo _window _target_x = 1.1

let linear_algo window target_x =
  match window with
  | [ p1; p2 ] ->
    let x0 = p1.x in
    let y0 = p1.y in
    let x1 = p2.x in
    let y1 = p2.y in
    y0 +. ((target_x -. x0) *. (y1 -. y0) /. (x1 -. x0))
  | _ -> failwith "too much args for linear"
;;

let lagrange_algo _window _target_x = 3.3
let gauss_algo _window _target_x = 4.4
