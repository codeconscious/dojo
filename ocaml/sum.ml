(* open Base *)

let mutable_sum lst =
  let total = ref 0 in
  List.iter (fun x -> total := !total + x) lst;
  !total

let folded_sum xs =
  List.fold_left (+) 0 xs

let () =
  [1; 2; 3]
  |> folded_sum
  |> Printf.printf "%d "
