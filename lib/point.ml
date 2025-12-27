type point =
  { x : float
  ; y : float
  }

let parse_point line =
  let coords = String.split_on_char ';' line in
  try
    let float_coords = List.map (fun s -> Float.of_string (String.trim s)) coords in
    match float_coords with [ x; y ] -> { x; y } | _ -> failwith ("error parsing (x,y): " ^ line)
  with
  | Failure _ -> failwith ("error parsing float: " ^ line)
;;
