open Aoc2026.Day3

let examples =
  [
    ( 1,
      [
        "#...#\n.....\n.....\n.....\n#...#";
        ".#..#\n.....\n.....\n.#..#\n.....";
        ".....\n.....\n.##..\n.##..\n.....";
        "#.###\n.##.#\n##.##\n.#.#.\n.##.#";
      ] );
    ( 2,
      [
        "#..#\n.##.\n.##.\n#..#";
        "#..#\n.##.\n.##.\n#..#";
        "#..#\n.##.\n.##.\n#..#";
        "#..#\n.##.\n.##.\n#..#";
      ] );
    (5, [ "#.#.#\n.....\n#.#.#\n.....\n#.#.#" ]);
    (30, [ "#####\n#####\n#####\n#####\n#####" ]);
  ]

let () =
  List.iter
    (fun (res, inputs) ->
      List.iter
        (fun input ->
          let r = part_one input in
          if r != res then
            failwith
            @@ Printf.sprintf "invalid result: %d wanted %d for\n%s" r res input)
        inputs)
    examples
