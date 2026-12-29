(* open Core *)
open Angstrom

(* 
i dont know whyt i have 

*)

type direction = Left | Right

type move = {
  dir : direction;
  distance : int;
}

let is_whitespace = function
  | ' ' | '\t' | '\n' | '\r' -> true
  | _ -> false

let is_digit = function
  | '0' .. '9' -> true
  | _ -> false

let ws = skip_while is_whitespace

let direction_p : direction t =
  (char 'L' *> return Left)
  <|> (char 'R' *> return Right)

let distance_p : int t =
  take_while1 is_digit >>| int_of_string

(* Parses one token like L25 or R25 *)
let move_p : move t =
  let+ dir = direction_p
  and+ distance = distance_p in
  { dir; distance }

(* Parses zero or more moves separated by whitespace (or optional commas) *)
let moves_p : move list t =
  let sep = ws *> option () (char ',' *> ws) in
  ws *> sep_by sep move_p <* ws <* end_of_input

let read_file path =
   In_channel.with_open_text path In_channel.input_all

(* let read_file path =  Stdio.In_channel.read_all path *)
(*   (\* Stdio.In_channel.with_open_text path Stdio.In_channel.input_all *\) *)

let parse_moves_string input =
  parse_string ~consume:All moves_p input

let parse_moves_file path =
  parse_moves_string (read_file path)

let string_of_move { dir; distance } =
  let d = match dir with Left -> "Left" | Right -> "Right" in
  Printf.sprintf "%s(%d)" d distance


let () =
  match parse_moves_string "L25 R25\nL10, R5" with
  | Ok moves ->
      moves
      |> List.map string_of_move
      |> String.concat "; "
      |> Printf.printf "Parsed: [%s]\n"
  | Error msg ->
      Printf.eprintf "Parse error: %s\n" msg


(* let demo () = *)
(*   match parse_moves_string "L25 R25\nL10, R5" with *)
(*   | Ok moves -> moves *)
(*                 |> List.map ~f: string_of_move *)
(*                 |> String.concat ~sep: "; " *)
(*                 |> Printf.printf "Parsed: [%s]\n" *)
(*   | Error msg ->  Printf.eprintf "Parse error: %s\n" msg *)

(* [1;2;3] |> List.map ~f:(fun x -> x + 2) *)


