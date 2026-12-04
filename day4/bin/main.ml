let get_lines =
  let file = Sys.argv.(1) in
  In_channel.with_open_text file In_channel.input_lines

let join_lines lines =
  List.fold_left (fun acc x -> acc ^ x) "" lines

let range n =
  List.init n (fun x -> x)

let range_start_at_1 n =
  List.init n (fun x -> x + 1)

let split s n =
  (* split s into substrings of length n *)
  let len = ((String.length s) / n) + (if (String.length s mod n) != 0 then 1 else 0) in
  let padded_s = s ^ (String.make (((String.length s) mod n) * n)'?') in
  range len |> List.fold_left (fun acc x -> acc @ [(String.sub padded_s (x*n) n)]) []

let is_valid_instruction_length n subs =
  (* go through substrings and see if an instruction of the split length could construct all of these *)
  let is_valid = ref true in
  let instruction = Array.init n (fun _ -> '?') in
  subs |> List.to_seq |> Seq.take_while (fun _ -> !is_valid) |>
  Seq.iter (fun s ->
    s |>  String.iteri (fun i c ->
        if instruction.(i) != '?' && instruction.(i) != c && c != '?' then
          is_valid := false;
        
        if instruction.(i) == '?' && c != '?' then
          instruction.(i) <- c;
        
      )  
  );
  is_valid

let get_min_instructions partial_barcode =
  (* iterate through instruction sizes from 1 ... length of barcode

      for each length of instruction, get all substrings of the barcode of that length
      for each substring, check if either the character is equal for each index of the substrings
        or that there is only one character at that index and the rest of the substrings have a "?" or all have a "?"
  *)
  let min_instructions = ref 0 in
  String.length partial_barcode |> range_start_at_1 |> List.to_seq |> Seq.take_while (fun _ -> !min_instructions == 0) |> 
  Seq.iter (fun n ->
    let found = split partial_barcode n |> is_valid_instruction_length n in
    if !found then
      min_instructions := n
  );
  !min_instructions

let get_sum_min_instructions lines =
  lines |> List.fold_left (fun acc x ->
      get_min_instructions x |> ((+) acc)
    ) 0

let () = 
  get_lines |> get_sum_min_instructions |> Printf.printf "Part 1: %d\n";
  get_lines |> join_lines |> get_min_instructions |> Printf.printf "Part 2: %d";
