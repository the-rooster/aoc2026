let int_value c = int_of_char c - int_of_char '0'

let append_single s a =
  if s = "0" then (String.make 1 a) else
  s ^ (String.make 1 a)

let multiply s a = 
  string_of_int ((int_of_string s) * (int_value a))

let divide s a = 
  string_of_int ((int_of_string s) / (int_value a)) 

let oct s =
  Printf.sprintf "%o" (int_of_string s) 

let bkspc s =
  if (String.length s) == 1 then "0" else
  String.sub s 0 ((String.length s) - 1)

let swap s a b =
  String.map (fun c -> if c == a then b else c) s

let get_buttons =
  let file = Sys.argv.(1) in
  In_channel.with_open_text file In_channel.input_all |> String.split_on_char ' ' |>
  List.fold_left (fun acc x -> acc @ [String.sub x 1 ((String.length x) - 1)]) []

let rec get_next_press_sum disp presses seen buttons =
    
  if presses == 3 then begin
      if (Hashtbl.mem seen disp) then begin
        Hashtbl.add seen disp ();
        0
      end else begin
        Hashtbl.add seen disp ();
        int_of_string disp
      end
  end
  else
    buttons |> List.fold_left (fun acc button ->
        
        if button.[0] == '*' then
          acc + get_next_press_sum (multiply disp button.[1]) (presses + 1) seen buttons
        else if button.[0] == '/' then
          acc + get_next_press_sum (divide disp button.[1]) (presses + 1) seen buttons
        else if button.[0] == 'o' then
          acc + get_next_press_sum (oct disp) (presses + 1) seen buttons
        else if button.[0] == 'b' then
          acc + get_next_press_sum (bkspc disp) (presses + 1) seen buttons
        else if button.[1] == '-' then
          acc + get_next_press_sum (swap disp button.[0] button.[3]) (presses + 1) seen buttons
        else
          acc + get_next_press_sum (append_single disp button.[0]) (presses + 1) seen buttons

      ) 0

let rec get_all_nums_sum disp seen buttons =
  if (Hashtbl.mem seen disp) then begin
    0
  end
  else begin
    Hashtbl.add seen disp ();
    buttons |> List.fold_left (fun acc button ->
        let new_disp = ref disp in
        if button.[0] == '*' then
          new_disp := multiply disp button.[1]
        else if button.[0] == '/' then
          new_disp := divide disp button.[1]
        else if button.[0] == 'o' then
          new_disp := oct disp
        else if button.[0] == 'b' then
          new_disp := bkspc disp
        else if button.[1] == '-' then
          new_disp := swap disp button.[0] button.[3]
        else
          new_disp := append_single disp button.[0];
        
        if (String.length !new_disp) <= 4 && not (Hashtbl.mem seen !new_disp) then begin
          let res = acc + (int_of_string !new_disp) + (get_all_nums_sum !new_disp seen buttons) in
          res
        end
      else
        
        acc
      ) 0 
      end

let () = 
  get_buttons |> get_next_press_sum "0" 0 (Hashtbl.create 1000) |> Printf.printf "Part 1: %d\n";
  get_buttons |> get_all_nums_sum "0" (Hashtbl.create 1000) |> Printf.printf "Part 2: %d"; 
