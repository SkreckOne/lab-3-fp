let parse_point line =
  let coords = String.split_on_char ';' line in
  try
    let float_coords = List.map (fun s -> Float.of_string (String.trim s)) coords in
    match float_coords with
    | [ x; y ] -> { Types.x; y }
    | _ -> failwith ("error parsing (x,y): " ^ line)
  with
  | Failure _ -> failwith ("error parsing float: " ^ line)
;;

let algo_to_string algo =
  match algo with
  | Types.Linear -> "linear"
  | Types.Gaus -> "gaus"
  | Types.Lagrange -> "lagrange"
  | Types.Newton -> "newton"
;;
