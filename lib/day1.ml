module StringMap = Map.Make (String)

let part_one content =
  String.split_all ~sep:"\n" content
  |> List.filter (fun v -> not @@ String.is_empty v)
  |> List.fold_left
       (fun acc v ->
         match StringMap.find_opt v acc with
         | Some a -> StringMap.add v (a + 1) acc
         | None -> StringMap.add v 1 acc)
       StringMap.empty
  |> StringMap.to_list
  |> List.sort (fun (_, a) (_, b) -> b - a)
  |> List.filter_mapi (fun i (v, _) -> if i < 3 then Some v else None)
  |> List.fold_left (fun acc v -> acc * int_of_string v) 1

let part_two content =
  String.split_all ~sep:"\n" content
  |> List.filter (fun v -> not @@ String.is_empty v)
  |> List.fold_left
       (fun acc v ->
         match StringMap.find_opt v acc with
         | Some a -> StringMap.add v (a + 1) acc
         | None -> StringMap.add v 1 acc)
       StringMap.empty
  |> StringMap.to_list
  |> List.sort (fun (_, a) (_, b) -> a - b)
  |> List.filter_mapi (fun i (v, _) -> if i < 3 then Some v else None)
  |> List.fold_left (fun acc v -> acc * int_of_string v) 1
