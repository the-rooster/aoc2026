(* part 1:
    the middle is the furthest from every edge node (with only three edges)

    - build the graph structure
    - collect all nodes with 3 edges in a set
    - also keep a set of all nodes seen so far
    - build a new set from every node connected to the set that have 4 connections
    - repeat above set, grabbing all new unseen nodes
    - when the set is of size 1, this is the middle :)
*)

module GraphNode = struct
  type t = {
    id: string; neighbors: ((t ref) List.t) ref
  }

  let create id = {id = id; neighbors= ref [] }
  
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

let get_lines =
  let file = Sys.argv.(1) in
  In_channel.with_open_text file In_channel.input_lines



let () =
  get_lines |> Graph.create |> find_middle |> Printf.printf "Part 1: %s\n";
