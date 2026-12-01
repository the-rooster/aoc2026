module PosMap = Map.Make(Int)

let get_lines =
  let file = Sys.argv.(1) in
  List.map (fun x -> int_of_string(x)) (In_channel.with_open_text file In_channel.input_lines)

let addone = function
  | Some n -> Some (n + 1)
  | None -> Some 1

let count nums =
  List.fold_left (fun acc x -> PosMap.update x addone acc ) PosMap.empty nums
  |> PosMap.bindings

let sort arr =
  List.sort (fun (_a,b) (_c,d) -> d - b) arr

let product nums = 
  nums |> List.map fst |> List.fold_left ( * ) 1

let part1 arr =
  List.take 3 arr |> product |>
  Printf.printf "Most freq: %d\n"

let part2 arr =
  List.take 3 (List.rev arr) |> product |>
  Printf.printf "Least freq: %d"

let () =
  let sorted = get_lines |> count |> sort in
  sorted |> part1;
  sorted |> part2