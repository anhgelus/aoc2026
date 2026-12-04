open Aoc2026

module type Day = sig
  val part_one : string -> int
  val part_two : string -> int
end

let part p content (module P : Day) =
  (match p with
    | "1" -> P.part_one content
    | "2" -> P.part_two content
    | _ -> failwith "invalid part")
  |> print_int;
  print_newline ()

let () =
  let d, p =
    match Sys.argv.(1) |> String.split_first ~sep:":" with
    | Some v -> v
    | None -> failwith "invalid arg"
  in
  let ic = open_in_bin ("data/" ^ d) in
  let content = really_input_string ic (in_channel_length ic) in
  close_in ic;
  match d with
  | "1" -> part p content (module Day1 : Day)
  | "2" -> part p content (module Day2 : Day)
  | "3" -> part p content (module Day3 : Day)
  | "4" -> part p content (module Day4 : Day)
  | _ -> failwith "day not done (yet)"
