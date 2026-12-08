(* part 1:
    the middle is the furthest from every edge node (with only three edges)

    - build the graph structure
    - collect all nodes with 3 edges in a set
    - also keep a set of all nodes seen so far
    - build a new set from every node connected to the set that have 4 connections
    - repeat above set, grabbing all new unseen nodes
    - when the set is of size 1, this is the middle :)
*)

module Vec2 = struct
  type t = {
    x: int; y:int
  }
end

module GraphNode = struct
  type t = {
    id: string; neighbors: ((t ref) List.t) ref; mutable p: Vec2.t;
  }

  let create id = {id = id; neighbors= ref []; p = {x=0;y=0} }
  
  let add_neighbor neighbor node =
    node.neighbors := neighbor :: !(node.neighbors)
  
end

module Graph = struct
  type t = {
    nodes: (string,GraphNode.t ref) Hashtbl.t
  }

  let get_or_create_node (graph: t) (id: string) = 
    let node = Hashtbl.find_opt graph.nodes id in
    match node with
      | Some v -> v
      | None ->
        let new_node = ref (GraphNode.create id) in
        Hashtbl.add graph.nodes id new_node;
        new_node
  
  let add_bi_edge (graph: t) (id: string) (neighbor: string) =
    let source = get_or_create_node graph id in
    let neighbor = get_or_create_node graph neighbor in
    (!source).neighbors := neighbor :: !((!source).neighbors);
    (!neighbor).neighbors := source :: !((!neighbor).neighbors)

  let create (lines: string list) = 
    let graph = {nodes = Hashtbl.create 10000} in
    List.fold_left (fun acc x -> (String.split_on_char '-' x) :: acc) [] lines  |>
    List.iter (fun y -> 
    (* create source node if it doesn't exist yet. then, go through all neighbors and create them if they don't exist yet and add to neighbors list *)
      let source = List.nth y 0 in
      String.split_on_char ',' (List.nth y 1) |>
      List.iter (fun z ->
        add_bi_edge graph source z
      );
    );
    graph

end

let trim_leaves (graph: Graph.t) =
  (* return a new graph with all of the nodes with <= 3 edges gone.
     mutates graph in place.
  *)
  graph.nodes |> Hashtbl.filter_map_inplace (fun _key (x: GraphNode.t ref) ->
      if (List.length !(!x.neighbors)) <= 3 then None else Some x
    );

  (* get rid of neighbors with <= 3 edges from remaining nodes *)
  graph.nodes |> Hashtbl.iter (fun _key (x: GraphNode.t ref) -> 
      (!x).neighbors := List.filter (fun (x: GraphNode.t ref) ->
        (Hashtbl.mem graph.nodes (!x).id)
        ) !((!x).neighbors)
  )

let rec find_middle (graph: Graph.t) =
  (* keep peeling until we get a graph with size 1 *)
  if (Hashtbl.length graph.nodes) <= 1 then begin
    Hashtbl.fold (fun k v acc -> v :: acc) graph.nodes [] |> (fun (x: GraphNode.t ref list) -> !(List.nth x 0).id)
  end
  else begin
    trim_leaves graph;
    find_middle graph
  end

let get_corner (graph: Graph.t) =
  (* get a corner *)
  let corners = graph.nodes |> Hashtbl.to_seq |> Seq.filter (fun (_k,(v: GraphNode.t ref)) ->
      (List.length !((!v).neighbors)) = 2
    ) |> List.of_seq in
  snd (List.nth corners 1)


let rec get_row (corner: GraphNode.t ref) (seen: (string,unit) Hashtbl.t) (row: GraphNode.t ref list ref) (x: int) = 
  (* add corner to row *)
  row := corner :: !row;
  (!corner).p <- {x = x; y = (!corner).p.y};
  (* get row from corner. just choose one of the neighbors of a corner, and iterate along all nodes that have 3 connections until you find another that has 2 *)
  let next_nodes = !((!corner).neighbors) |> List.filter (fun (x: GraphNode.t ref) -> (List.length !((!x).neighbors)) <= 3 && not (Hashtbl.mem seen (!x).id)) in
  (* there can only be one neighbor not seen with <= 3 edges. except at a corner, but picking the first one we see is good enough to get the first row! *)
  let next_node = List.nth next_nodes 0 in 
  Hashtbl.add seen (!corner).id ();
  (* if this node has 2 connections, we are done here. return row and nodes seen so far hashtable (we will use it again!) *)
  if (List.length !((!next_node).neighbors)) <= 2 then begin
    row := next_node :: !row;
    (!next_node).p <- {x = x + 1; y = (!next_node).p.y};
    Hashtbl.add seen (!next_node).id ();
    row
  end
  else
    get_row next_node seen row (x+1)

let get_next_row (seen: (string,unit) Hashtbl.t) (row: GraphNode.t ref list) (y: int) =
  (* get the next row by getting all neighbors not seen *)
  let next_row = row |> List.fold_left (fun acc (x: GraphNode.t ref) ->
    (* if this node hasn't been seen yet, add it to seen and give it the same x coordinate as its parent *)
    let neighbors = !((!x).neighbors) |> List.filter (fun (z: GraphNode.t ref) -> not (Hashtbl.mem seen (!z).id)) in
    neighbors |> List.iter (fun (z: GraphNode.t ref) -> 
      (!z).p <- {x = (!x).p.x; y = y };
      Hashtbl.add seen (!z).id ()
      );
    
    acc @ neighbors
    ) [] in
  match (List.length next_row) with
    | 0 -> None
    | _ -> Some next_row


let label_node_coords (graph: Graph.t) =
  (* 
     all edge nodes have 3 connections, and corner nodes have 2 connections.
     we should start at one corner in the beginning, label it (a,b) and then do the following:
     follow one track of nodes with 3 connections, call it x. one we reach the next corner (the next node with only 2 connections)
     we take our entire set, and walk down row by row, incrementing y for each node.
     we discover n by finding nodes with id 1, 2 and 3
     id 1 has coords 47, 30
     2 has 29,59
     3 has 56,35

     from here we must solve the linear equations to give us a and b and n. and then in the process above
     we should have found node with id 2026 which when plugging in a and b and n, we get the answer

     NOTE: it can be observed that the y distance between 1 and 2, and 3 and 1 are prime. this means that n must be 1 (because it cant be both 5 and 29)
     thus, we just need to readjust for the origin, and find the relative coords for 2026 from this to find the answer :)
  *)

  (* get a corner *)
  let seen = Hashtbl.create 1000 in
  let corner = get_corner graph in
  let first_row = get_row corner seen (ref []) 0 in

  let rec get_all_rows row y =
    match row with
      | None -> ()
      | Some row -> get_all_rows (get_next_row seen row y) (y + 1)
  in
  
  get_all_rows (Some !first_row) 1


let get_node_2026 (graph: Graph.t) =
  Graph.get_or_create_node graph "2026"

(* from fiddling around with the numbers, we must flip the x axis for the corner we choose (otherwise you get negative coordinates and stuff) *)
(* just the way it is lol. can come back and clean it up later if i desire *)
(* it can be computed by comparing the 3 known node coords and finding the sign for n that yields positive coordinates for all *)
let get_a (node_1: GraphNode.t) =
  47 + (node_1.p.x)

let get_b (node_1: GraphNode.t) =
  30 + (node_1.p.y)


let get_lines =
  let file = Sys.argv.(1) in
  In_channel.with_open_text file In_channel.input_lines

let () =
  get_lines |> Graph.create |> find_middle |> Printf.printf "Part 1: %s\n";

  (* part 2. i know it's super messed up but thats just the way it is *)
  let graph = get_lines |> Graph.create in
  label_node_coords graph;
  let node1 = Graph.get_or_create_node graph "1" in
  let a = get_a !node1 in
  let b = get_b !node1 in
  Printf.printf "%d %d\n" a b;
  let node2 = Graph.get_or_create_node graph "2" in

  Printf.printf "coords node 2 %d %d\n" (!node2).p.x (!node2).p.y;

  let node2026 = Graph.get_or_create_node graph "2026" in
  Printf.printf "Part 2: coord node 2026 %d,%d\n" (a - (!node2026).p.x) (b - (!node2026).p.y)
