open Aoc2026.Day4

let example = "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???"

let () =
  let res = part_one example in
  if res != 16 then
    failwith @@ Printf.sprintf "invalid response: %d wanted 16" res
