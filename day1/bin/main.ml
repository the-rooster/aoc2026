


module PosMap = Map.Make(Int)

let () =
  (* get command line arg *)
  let file = Sys.argv.(1) in
  (* declare map and update fun*)
  let addone = function 
    | Some n -> Some (n + 1)
    | None -> Some 1 in
  let m = PosMap.empty in
  (* declare counting fn *)
  let count m i = PosMap.update i addone m in
  (* read lines and count*)
  let lines = In_channel.with_open_text file In_channel.input_lines in
  (* count! and then find top3 and bot3 and the products*)
  let counts = List.fold_left (fun acc x -> count acc (int_of_string x)) m lines in
  let array = PosMap.bindings counts in
  let sorted = List.sort (fun (_a,b) (_c,d) -> d - b) array in
  let top3 = List.take 3 sorted in
  let part1 = List.fold_left (fun acc (k, _x) -> acc * k) 1 top3 in
  let () = Printf.printf "Most freq: %d\n" part1 in
  let bot3 = List.take 3 (List.rev sorted) in
  let part2 = List.fold_left(fun acc(k, _x) -> acc * k) 1 bot3 in
  Printf.printf "Least freq: %d" part2

