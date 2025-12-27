open Point

type dif_div_t =
  { p : Point.point
  ; min_x : float
  ; max_x : float
  }

let calc_div_dif window =
  let init_list = List.map (fun p -> { p; min_x = p.x; max_x = p.x }) window in
  let rec inner_cycle div_dif_i =
    match div_dif_i with
    | p1 :: p2 :: others ->
      let new_diff =
        { p = { x = 0.0; y = (p2.p.y -. p1.p.y) /. (p2.max_x -. p1.min_x) }
        ; min_x = p1.min_x
        ; max_x = p2.max_x
        }
      in
      new_diff :: inner_cycle (p2 :: others)
    | _ -> []
  in
  let rec outer_cycle cur_div_level =
    match cur_div_level with
    | [] -> []
    | first_diff :: _ ->
      let a_i = first_diff.p.y in
      let next_level = inner_cycle cur_div_level in
      a_i :: outer_cycle next_level
  in
  outer_cycle init_list
;;

let newton_algo window target_x =
  let coeffs = calc_div_dif window in
  let rec cycle coeffs acc factor points =
    match coeffs, points with
    | [], _ | _, [] -> acc
    | div_val :: rest_coeffs, p :: rest_points ->
      let new_acc = acc +. (div_val *. factor) in
      let new_factor = factor *. (target_x -. p.x) in
      cycle rest_coeffs new_acc new_factor rest_points
  in
  cycle coeffs 0.0 1.0 window
;;

let linear_algo window target_x =
  match window with
  | p1 :: p2 :: _ ->
    let x0 = p1.x in
    let y0 = p1.y in
    let x1 = p2.x in
    let y1 = p2.y in
    y0 +. ((target_x -. x0) *. (y1 -. y0) /. (x1 -. x0))
  | _ -> failwith "too much args for linear"
;;

let calc_lagrange_basic_polinom p_i points target_x =
  let acc =
    List.map (fun p_j -> (target_x -. p_j.x) /. (p_i.x -. p_j.x)) points
    |> List.fold_left ( *. ) 1.0
  in
  acc
;;

let lagrange_algo window target_x =
  let rec cycle points acc =
    match points with
    | [] -> acc
    | p_i :: rest ->
      let others = List.filter (fun p -> p != p_i) window in
      (* != чтобы не удалить несколько одинаковых объектов*)
      let l_i = calc_lagrange_basic_polinom p_i others target_x in
      cycle rest (acc +. (p_i.y *. l_i))
  in
  cycle window 0.0
;;

type chosen_algo =
  | Linear
  | Newton
  | Lagrange

let algo_to_string algo =
  match algo with Linear -> "linear" | Lagrange -> "lagrange" | Newton -> "newton"
;;
