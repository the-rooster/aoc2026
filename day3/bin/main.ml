module IntTriple = struct
  type t = int * int * int
  let compare = Stdlib.compare
  let equal (a,b,c) (d,e,f) = a == d && b == e && c == f
  let hash (a,b,c) =
    Hashtbl.hash (a,b,c)
end

module IntPair = struct
  type t = int * int
  let compare = Stdlib.compare
  let equal (a,b) (c,d) = a == c && b == d
  let hash (a,b) =
    Hashtbl.hash (a,b)
end

module IntTripleMap = Hashtbl.Make(IntTriple)
module IntPairMap = Hashtbl.Make(IntPair)


let add_vec (a,b) (c,d) =
  (a+c,b+d)

let string_fold_lefti f init s =
  let (_, result) =
    String.fold_left
      (fun (i, acc) c -> (i + 1, f i acc c))
      (0, init)
      s
  in
  result

let fold_lefti f init s =
  let (_, result) =
    List.fold_left
      (fun (i, acc) c -> (i + 1, f i acc c))
      (0, init)
      s
  in
  result



let get_lines =
  let file = Sys.argv.(1) in
  In_channel.with_open_text file In_channel.input_lines

(* returns a set of (row, first index, second index) of a possible square edge *)
let get_tree_rows lines =
  (* iterate through grid row by row.
   if we find a tree, find all other possible tree pairs that could make a square in that row
    and store it in a tuple set. return the tuple set *)
  let res = IntTripleMap.create 1000 in
  fold_lefti (fun i _acc x ->
      (* for each row*)
      string_fold_lefti (fun j _acc y -> 
        (* found a tree *)
        if y == '#' then
          string_fold_lefti (fun k _acc z -> 
            (* found a connecting tree on the same row *)
            if z == '#' && j != (k + j + 1) then
              (* add to accumulator (all tree pairs for the starting tree in this row) *)
              IntTripleMap.replace res (i,j,(k + (j + 1))) ();
          ) () (String.sub x (j + 1) ((String.length x) - (j + 1)));
      ) () x;
  ) () lines;
  res

let get_all_trees lines =
  (* get all trees in a set *)
  let res = IntPairMap.create 1000 in
  fold_lefti(fun i _acc x -> 
    string_fold_lefti(fun j _acc y ->
      if y == '#' then
        IntPairMap.replace res (i,j) ();
      ) () x;
    ) () lines;
  res

let get_squares tree_set = 
  (* for each tree pair, see if there is a corresponding pair to form a square *)
  tree_set |> IntTripleMap.to_seq |> List.of_seq |> List.fold_left (fun acc x -> acc @ [fst x]) [] |> List.fold_left (fun acc x ->
    (* find matching pair below *)
    let (i, j, k) = x in
    let dist = k - j in
    let hasPair = IntTripleMap.mem tree_set ((i + dist), j, k) in
    if hasPair then
      acc + 1
    else
      acc
    
  ) 0

(* Takes in a set of all trees in (i,j) format. Convert set to a list, and for all trees (in,jn) with in > i and jn >= j, see if
  there is another pair of trees if you add the rotated distance vector to both trees*)
let get_rotated_squares tree_set =
  let tree_list = tree_set |> IntPairMap.to_seq |> List.of_seq |> 
  List.fold_left (fun acc x ->
    acc @ [(fst x)]
    ) []
  |> List.sort (fun x y -> (fst x) - (fst y)) in

  fold_lefti (fun i acc t1 -> 
    (* iterate through all tree pairs with in > i *)
    List.filteri (fun _ t -> ((fst t) > (fst t1)) && (snd t) >= (snd t1)) tree_list |>
    List.fold_left(fun acc2 t2 ->
    (* rotated distance vec (swap x and y)*)
    let dist_vec = ((snd t2) - (snd t1), (fst t1) - (fst t2)) in
    let t12 = add_vec t1 dist_vec in
    let t22 = add_vec t2 dist_vec in
    let hasTree1 = IntPairMap.mem tree_set t12 in
    let hasTree2 = IntPairMap.mem tree_set t22 in
    if hasTree1 && hasTree2 && (((fst t1) != (fst t2)) || ((snd t1) != (snd t2))) then
      acc2 + 1
    else
      acc2
    ) 0 |> ((+) acc)

  ) 0 tree_list


let () = 
  get_lines |> get_tree_rows |> get_squares |> Printf.printf "Part 1: %d\n";
  get_lines |> get_all_trees |> get_rotated_squares |> Printf.printf "Part 2: %d";
