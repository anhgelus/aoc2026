open Aoc2026.Day1

let example_one =
  "57\n\
   57\n\
   55\n\
   57\n\
   76\n\
   78\n\
   57\n\
   45\n\
   43\n\
   78\n\
   43\n\
   76\n\
   43\n\
   78\n\
   57\n\
   45\n\
   57\n\
   76\n\
   43\n\
   43\n\
   76"

let () =
  let res = part_one example_one in
  if res != 186276 then failwith @@ string_of_int res;
  let res = part_two example_one in
  if res != 193050 then failwith @@ string_of_int res
