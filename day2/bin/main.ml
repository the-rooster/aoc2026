let find_index target lst =
  List.find_mapi (fun i x -> if x = target then Some i else None) lst

let get_ind c = 
  let roygbv = ['r';'o';'y';'g';'b';'v'] in
  find_index c roygbv

let unwrap = function
  | Some x -> x
  | None -> 0

let get_dist a b =
  let ind_a = unwrap (get_ind a) in
  let ind_b = unwrap (get_ind b) in
  if ind_a >= ind_b then ind_b - ind_a + 6 else ind_b - ind_a

let explode s = List.init (String.length s) (String.get s)

let get_program =
  let file = Sys.argv.(1) in
  In_channel.with_open_text file In_channel.input_all |> explode

let run_program prog =
  let status = (0,'r') in
  List.fold_left (fun acc x -> (
     (fst acc) + (get_dist (snd acc) x), x
     )) status prog |> fst

let rearrange_program prog =
  (* resort program to rrr..vvvv...bbbb...gggg...yyyy...ooo. *)
  List.sort (fun a b -> if a == 'r' then -1 else if b == 'r' then 1 else  (unwrap (get_ind b)) - (unwrap (get_ind a))) prog

let () = 
  get_program |> run_program |> Printf.printf "Part 1: %d\n";
  get_program |> rearrange_program |> run_program |> Printf.printf "Part 2: %d";
  
