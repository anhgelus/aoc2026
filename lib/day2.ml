let seq = "roygbv"
let seq_len = String.length seq

let dist a b =
  let pos_a =
    match String.find_first ~sub:(String.of_char a) seq with
    | Some v -> v + 1
    | None -> failwith "invalid input (not found)"
  in
  let pos_b =
    match String.find_first ~sub:(String.of_char b) seq with
    | Some v -> v
    | None -> failwith "invalid input (not found)"
  in
  ((pos_b - pos_a + seq_len) mod seq_len) + 1

let part_one content =
  let res, _ =
    String.trim content |> String.to_bytes
    |> Bytes.fold_left (fun (acc, last) v -> (acc + dist last v, v)) (0, 'r')
  in
  res

module StringMap = Map.Make (Char)

let part_two content =
  let count =
    String.trim content |> String.to_bytes
    |> Bytes.fold_left
         (fun acc v ->
           match StringMap.find_opt v acc with
           | Some a -> StringMap.add v (a + 1) acc
           | None -> StringMap.add v 1 acc)
         StringMap.empty
    |> StringMap.to_list
  in
  let rec reducer pos acc count =
    match count with
    | [] -> acc
    | _ ->
        (*extract the biggest points*)
        let (v, n), cnt =
          List.fold_left
            (fun ((acc_v, acc_n), cnt) (v, vn) ->
              if dist pos v > dist pos acc_v || acc_n == 0 then
                ((v, vn), if acc_n != 0 then (acc_v, acc_n) :: cnt else cnt)
              else ((acc_v, acc_n), (v, vn) :: cnt))
            ((pos, 0), [])
            count
        in
        reducer v (acc + dist pos v + ((n - 1) * 6)) cnt
  in
  reducer 'r' 0 count
