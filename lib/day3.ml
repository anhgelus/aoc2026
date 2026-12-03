type case = Ground | Tree

let part_one content =
  let lines = String.split_all ~sep:"\n" content |> List.map String.trim in
  (* initialize forest_map *)
  let forest_map =
    List.map
      (fun line ->
        String.to_seq line |> List.of_seq
        |> List.filter_mapi (fun i c ->
            match c with '#' -> Some i | _ -> None))
      lines
    |> Array.of_list
  in
  (* compute squares *)
  let rec compute nbr acc li =
    match li with
    | [] -> acc
    | _ :: [] -> acc
    | b :: t ->
        let acc =
          List.fold_left
            (fun acc e ->
              let dist = nbr + e - b in
              if dist >= Array.length forest_map then acc
              else if
                List.exists (fun i -> i == b) forest_map.(dist)
                && List.exists (fun i -> i == e) forest_map.(dist)
              then acc + 1
              else acc)
            acc t
        in
        compute nbr acc t
  in
  let _, i =
    Array.fold_left
      (fun (i, acc) v -> (i + 1, compute i acc v))
      (0, 0) forest_map
  in
  i

let part_two content = failwith "not implemented"
