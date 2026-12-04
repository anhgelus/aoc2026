let part_one content =
  String.split_on_char '\n' content
  |> List.filter (fun s -> not @@ String.is_empty s)
  |> List.fold_left
       (fun acc line ->
         let rec reducer seq r =
           match r with
           | [] -> List.length seq
           | h :: t ->
               let rec valid_seq i seq r =
                 match r with
                 | [] -> true
                 | h :: t ->
                     let n = i mod Array.length seq in
                     let v = seq.(n) in
                     if v == '?' then seq.(n) <- h;
                     if h != '?' && v != '?' && v != h then false
                     else valid_seq (i + 1) seq t
               in
               if valid_seq 0 (List.to_seq seq |> Array.of_seq) r then
                 List.length seq
               else reducer (seq @ [ h ]) t
         in
         let line = String.to_seq line |> List.of_seq in
         let head = List.hd line in
         acc + reducer [ head ] (List.tl line))
       0

let part_two content =
  let line = String.replace_all ~sub:"\n" ~by:"" content in
  let rec reducer seq r =
    match r with
    | [] -> List.length seq
    | h :: t ->
        let rec valid_seq i seq r =
          match r with
          | [] -> true
          | h :: t ->
              let n = i mod Array.length seq in
              let v = seq.(n) in
              if v == '?' then seq.(n) <- h;
              if h != '?' && v != '?' && v != h then false
              else valid_seq (i + 1) seq t
        in
        if valid_seq 0 (List.to_seq seq |> Array.of_seq) r then List.length seq
        else reducer (seq @ [ h ]) t
  in
  let line = String.to_seq line |> List.of_seq in
  let head = List.hd line in
  reducer [ head ] (List.tl line)
