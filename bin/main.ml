let usage_msg =
  "[--newton][--linear][--lagrange] [-n] <n value (int)> [--step] <(float) value of algo step>"
;;

let selected_algos = ref []
let arg_n = ref 0
let step = ref 0.0
let anon_fun arg = raise (Arg.Bad ("Unexpected argument: " ^ arg))
let set_algo algo = selected_algos := algo :: !selected_algos

let speclist =
  [ "--linear", Arg.Unit (fun () -> set_algo Lab_3_fp.Algo.Linear), "Use linear method"
  ; "--newton", Arg.Unit (fun () -> set_algo Lab_3_fp.Algo.Newton), "Use newton method"
  ; "--lagrange", Arg.Unit (fun () -> set_algo Lab_3_fp.Algo.Lagrange), "Use lagrange method"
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

let rec main_loop window window_size step algos cur_x =
  let get_alg = function
    | Lab_3_fp.Algo.Linear -> Lab_3_fp.Algo.linear_algo
    | Lab_3_fp.Algo.Newton -> Lab_3_fp.Algo.newton_algo
    | Lab_3_fp.Algo.Lagrange -> Lab_3_fp.Algo.lagrange_algo
  in
  try
    let line = read_line () in
    let p = Lab_3_fp.Point.parse_point line in
    if p.x < cur_x
    then failwith "last x is lower than previous"
    else (
      let new_window = window @ [ p ] in
      let n_current = List.length new_window in
      if n_current = 1
      then (
        List.iter
          (fun a -> Printf.printf ">%s: %.2f %.2f\n%!" (Lab_3_fp.Algo.algo_to_string a) p.x p.y)
          algos;
        main_loop new_window window_size step algos p.x)
      else if n_current < window_size
      then main_loop new_window window_size step algos cur_x
      else (
        let shifted_window = List.tl new_window in
        let x_sequence = generate_seq cur_x p.x step in
        let new_last_x =
          Seq.fold_left
            (fun _ target_x ->
               List.iter
                 (fun a ->
                    Printf.printf
                      ">%s: %.2f %.2f\n%!"
                      (Lab_3_fp.Algo.algo_to_string a)
                      target_x
                      (get_alg a new_window target_x))
                 algos;
               target_x)
            cur_x
            x_sequence
        in
        main_loop shifted_window window_size step algos new_last_x))
  with
  | End_of_file ->
    (match window with
     | [] -> ()
     | _ ->
       let last_p = List.hd (List.rev window) in
       let x_sequence = generate_seq cur_x last_p.x step in
       Seq.iter
         (fun target_x ->
            List.iter
              (fun a ->
                 Printf.printf
                   ">%s: %.2f %.2f\n%!"
                   (Lab_3_fp.Algo.algo_to_string a)
                   target_x
                   (get_alg a window target_x))
              algos)
         x_sequence);
    print_endline "Finished."
  | Failure msg ->
    Printf.eprintf "Skip line due to error: %s\n%!" msg;
    main_loop window window_size step algos cur_x
;;

let () =
  if !selected_algos = [] then exit 1;
  if !step <= 0.0
  then failwith "negative step"
  else (
    let window_size = max 2 !arg_n in
    main_loop [] window_size !step !selected_algos 0.0)
;;
