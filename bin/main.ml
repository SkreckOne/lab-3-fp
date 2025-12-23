let usage_msg =
  "[--newton][--linear][--lagrange] [-n] <n value (int)> [--step] <(float) value of algo step>"
;;

let selected_algo = ref None
let arg_n = ref 0
let step = ref 0.0
let anon_fun arg = raise (Arg.Bad ("Unexpected argument: " ^ arg))

let set_algo algo =
  match !selected_algo with
  | Some _ -> raise (Arg.Bad "error: need to choose only one algo")
  | None -> selected_algo := Some algo
;;

let speclist =
  [ "--linear", Arg.Unit (fun () -> set_algo Lab_3_fp.Types.Linear), "Use linear method"
  ; "--newton", Arg.Unit (fun () -> set_algo Lab_3_fp.Types.Newton), "Use newton method"
  ; "--lagrange", Arg.Unit (fun () -> set_algo Lab_3_fp.Types.Lagrange), "Use lagrange method"
  ; "-n", Arg.Set_int arg_n, "Set n"
  ; "--step", Arg.Set_float step, "Set algo step"
  ]
;;

let () = Arg.parse speclist anon_fun usage_msg

let generate_seq last_x limit_x step =
  if step <= 0.0
  then Seq.empty
  else (
    let epsilon = 1e-10 in
    Seq.unfold
      (fun current ->
         if current > limit_x +. epsilon then None else Some (current, current +. step))
      (last_x +. step))
;;

let rec main_loop window window_size step algo cur_x =
  try
    let line = read_line () in
    let p = Lab_3_fp.Iostuff.parse_point line in
    if p.x < cur_x
    then failwith "last x is lower than previous"
    else (
      let new_window = window @ [ p ] in
      let n_current = List.length new_window in
      if n_current = 1
      then (
        Printf.printf ">%s: %.2f %.2f\n%!" (Lab_3_fp.Iostuff.algo_to_string algo) p.x p.y;
        main_loop new_window window_size step algo p.x)
      else if n_current < window_size
      then main_loop new_window window_size step algo cur_x
      else (
        let alg_func =
          match algo with
          | Lab_3_fp.Types.Linear -> Lab_3_fp.Algo.linear_algo
          | Lab_3_fp.Types.Newton -> Lab_3_fp.Algo.newton_algo
          | Lab_3_fp.Types.Lagrange -> Lab_3_fp.Algo.lagrange_algo
        in
        let shifted_window = List.tl new_window in
        let x_sequence = generate_seq cur_x p.x step in
        let new_last_x =
          Seq.fold_left
            (fun _ target_x ->
               let target_y = alg_func new_window target_x in
               Printf.printf
                 ">%s: %.2f %.2f\n%!"
                 (Lab_3_fp.Iostuff.algo_to_string algo)
                 target_x
                 target_y;
               target_x)
            cur_x
            x_sequence
        in
        main_loop shifted_window window_size step algo new_last_x))
  with
  | End_of_file ->
    (match window with
     | [] -> ()
     | _ ->
       let last_p = List.hd (List.rev window) in
       let alg_func =
         match algo with
         | Lab_3_fp.Types.Linear -> Lab_3_fp.Algo.linear_algo
         | Lab_3_fp.Types.Newton -> Lab_3_fp.Algo.newton_algo
         | Lab_3_fp.Types.Lagrange -> Lab_3_fp.Algo.lagrange_algo
       in
       let x_sequence = generate_seq cur_x last_p.x step in
       Seq.iter
         (fun target_x ->
            let target_y = alg_func window target_x in
            Printf.printf
              ">%s: %.2f %.2f\n%!"
              (Lab_3_fp.Iostuff.algo_to_string algo)
              target_x
              target_y)
         x_sequence);
    print_endline "Finished."
;;

let () =
  let algo = match !selected_algo with Some a -> a | None -> exit 1 in
  if !step <= 0.0
  then failwith "negative step"
  else (
    let window = [] in
    match algo with
    | Lab_3_fp.Types.Linear ->
      let window_size = 2 in
      main_loop window window_size !step algo 0.0
    | Lab_3_fp.Types.Lagrange ->
      let window_size = if !arg_n >= 1 && !arg_n <= 20 then !arg_n else exit 1 in
      main_loop window window_size !step algo 0.0
    | _ ->
      let window_size = max 2 !arg_n in
      main_loop window window_size !step algo 0.0)
;;
