type node = N of int
type edge = node * node
type graph = node list * edge list

type color = Red | Green | Blue
type coloring = (node * color) list


let g1 : graph = 
  ( [N 1; N 2; N 3; N 4], 
    [ (N 1,N 2); (N 1,N 3); (N 2,N 3); (N 3,N 4) ] )

let g1_coloring : coloring = 
  [ (N 1,Blue); (N 2,Red); (N 3,Green); (N 4,Red) ]
  let g1_coloring_2 : coloring = 
    [ (N 1,Green); (N 2,Blue); (N 3,Red); (N 4,Blue) ]

let bad_g1_coloring : coloring = 
  [ (N 1, Red); (N 2, Red); (N 3,Blue); (N 4,Green) ]
let bad_g1_coloring_2 : coloring = 
  [ (N 1, Red); (N 2, Blue); (N 3, Green); (N 4, Green) ]


let g2 : graph =
  ( [N 1; N 2; N 3; N 4], 
    [ (N 1, N 2); (N 1, N 3); (N 1, N 4); 
      (N 2, N 3); (N 3, N 4); (N 4, N 2) ] )


let g3 : graph =
  ( [N 1; N 2; N 3; N 4],
    [ (N 1, N 2); (N 2, N 3); (N 3, N 4); (N 1, N 4)] )

let g3_coloring : coloring = 
  [ (N 1, Green); (N 2, Blue); (N 3, Red); (N 4, Blue) ]

let bad_g3_coloring : coloring =
  [ (N 1, Red); (N 2, Blue); (N 3, Green); (N 4, Red) ]


let g4 : graph =
  ( [N 1; N 2; N 3; N 4; N 5; N 6],
    [ (N 1, N 2); (N 1, N 3); (N 2, N 6); (N 2, N 4); (N 1, N 5); ] )


let g5 : graph =
  ( [N 1; N 2; N 3; N 4; N 5],
    [ (N 1, N 2); (N 1, N 3); (N 2, N 3); (N 2, N 4); (N 2, N 5);
      (N 3, N 4); (N 3, N 5); (N 4, N 5)] )


let rec get_color (c:coloring) (n:node) : color option =
  match c with
  | [] -> None
  | (n', clr)::rest when n' = n -> Some clr
  | _ :: rest -> get_color rest n


let valid_coloring (c:coloring) ((nodes,edges): graph) : bool =
  (* A coloring is valid if all edges have nodes that are not colored
     or are colored differently. *)
  let rec check_edges es =
    match es with
    | [] -> true
    | (n1,n2) :: rest -> 
       match get_color c n1, get_color c n2 with
       | Some c1, Some c2 when c1 = c2 -> false
       | _ -> check_edges rest
  in check_edges edges

(* write color_option here *)
let color_option (g : graph) : coloring option =
  let rec try_graph (partial_coloring : coloring) (rest_nodes : node list) =
    if (rest_nodes = []) && (valid_coloring partial_coloring g) then Some partial_coloring
    else match rest_nodes with
         | [] -> None
         | n::ns ->
            let rec try_colors = function
              | [] -> None
              | c::cs ->
                 let new_coloring = (n, c) :: partial_coloring in
                 match try_graph new_coloring ns with
                 | Some result -> Some result
                 | None -> try_colors cs
            in
            try_colors [Red; Green; Blue]
  in
  let (nodes, _) = g in
  try_graph [] nodes

exception FoundColoring of coloring

(* write color_exception here *)
let color_exception (g : graph) : unit =
  let rec try_graph (partial_coloring : coloring) (rest_nodes : node list) =
    if (rest_nodes = []) && (valid_coloring partial_coloring g)
    then raise (FoundColoring partial_coloring)
    else match rest_nodes with
         | [] -> ()
         | n::ns ->
            let rec try_colors = function
              | [] -> ()
              | c::cs ->
                 let new_coloring = (n, c) :: partial_coloring in
                 try_graph new_coloring ns ;
                 try_colors cs
            in
            try_colors [Red; Green; Blue]
  in
  let (nodes, _) = g in
  try_graph [] nodes


let _ =
  assert (valid_coloring g1_coloring g1);
  assert (valid_coloring g1_coloring_2 g1);
  assert (not (valid_coloring bad_g1_coloring g1));
  assert (not (valid_coloring bad_g1_coloring_2 g1));
  assert (valid_coloring g3_coloring g3);

  (* g1 has a coloring so we should find one and it should be valid.
     Returning None is thus incorrect. *)
  assert (match color_option g1 with
          | Some c -> valid_coloring c g1
          | None -> false);

  (* g2 does not have a coloring so we should not find one. *)
  assert (match color_option g2 with
          | Some c -> false
          | None -> true);

  (* g3 has a coloring *)
     assert (match color_option g3 with
             | Some c -> valid_coloring c g3
             | None -> false);

  (* g4 has a coloring *)
  assert (match color_option g4 with
          | Some c -> valid_coloring c g4
          | None -> false);

  (* g5 does not have a coloring *)
  assert (match color_option g5 with
          | Some c -> false
          | None -> true);


  (* g1 has a coloring so we should find one and it should be valid. *)
     (* Thus the function should not return the unit value and should *)
     (* raise an exception carrying a valid coloring. *)
  assert (try color_exception g1 <> () with
          | FoundColoring c -> valid_coloring c g1);

  (* we expect color_exception g2 to return () and not raise an
     exception. *)
  assert (try color_exception g2 = () with
          | FoundColoring c -> false);
        
  (* g3 has a coloring *)
  assert (try color_exception g3 <> () with
          | FoundColoring c -> valid_coloring c g3);

  (* g4 has a coloring *)
  assert (try color_exception g4 <> () with
          | FoundColoring c -> valid_coloring c g4);

  (* g5 does not have a coloring *)
  assert (try color_exception g5 = () with
          | FoundColoring c -> false)
