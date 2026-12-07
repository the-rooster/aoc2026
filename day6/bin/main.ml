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

  let create id = {id = id; neighbors= ref []; p = {0;0} }
  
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

let label_node_coords (graph: Graph.t) =
  (* 
     all edge nodes have 3 connections, and corner nodes have 2 connections.
     we should start at one corner in the beginning, label it (a,b) and then do the following:
     follow one track of nodes with 3 connections, call it x, and the other track and call it y
     when we find the next edge we switch coordinates and directions until they meet
     from there, we can reconstruct the whole grid. each coordinate will be some (a + i*n,b + j*n) where n needs to be discovered
     (n is the spacing between nodes, a and b is the starting coordinate of the selected corner)
     
     we discover n by finding nodes with id 1, 2 and 3
     id 1 has coords 47, 30
     2 has 29,59
     3 has 56,35

     from here we must solve the linear equations to give us a and b and i and j. and then in the process above
     we should have found node with id 2026 which when plugging in a and b and n, we get the answer
  *)

let get_lines =
  let file = Sys.argv.(1) in
  In_channel.with_open_text file In_channel.input_lines

let () =
  get_lines |> Graph.create |> find_middle |> Printf.printf "Part 1: %s\n";
