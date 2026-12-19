(* open Base *)

let color_name = function
  | `Red -> "red"
  | `Green -> "green"
  | `Rgb (r, g, b) -> Printf.sprintf "#%02x%02x%02x" r g b

let () = print_endline (color_name `Red)
let () = print_endline (color_name (`Rgb (255, 128, 0)))

let parse_int s =
  match int_of_string_opt s with
  | Some n -> Ok n
  | None   -> Error (`Parse_error s)

let check_positive n =
  if n > 0
  then Ok n
  else Error `Not_positive

let parse_positive s =
  match parse_int s with
  | Error e -> Error e
  | Ok n -> check_positive n
