(* open Base *)

(* OCaml doesn't define these?! *)
let ( >> ) f g x = g (f x)
let ( << ) f g x = f (g x)

let to_string ch =
  String.make 1 ch

let has_no_g text =
  String.for_all (fun ch -> ch <> 'g') text

let print_bool =
  string_of_bool >> String.uppercase_ascii >> print_endline

let underscorize text =
  String.fold_left
    (fun acc ch -> acc ^ "_" ^ to_string ch)
    String.empty
    text

type person = {
  first_name : string ;
  last_name  : string }

let people = [
  { first_name = "Scott"; last_name = "Summers"  };
  { first_name = "Ororo"; last_name = "Munroe"   };
  { first_name = "Betsy"; last_name = "Braddock" }
]

let () =
  people
  |> List.map (fun p -> String.uppercase_ascii p.first_name)
  |> List.sort String.compare
  |> List.rev
  |> String.concat ", "
  |> print_endline;;

  print_bool @@ has_no_g "hello";;
  has_no_g "gello" |> print_bool;;

  print_endline @@ underscorize "howdy!"
