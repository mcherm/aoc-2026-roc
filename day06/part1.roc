import "input.txt" as input_str : Str

unwrap : Try(a,b) -> a
unwrap = |t| match t {
    Ok(a) => a
    Err(_) => crash "unwrap"
}

Node := U32.{
    is_eq : _
    to_hash : _

    from_str : Str -> Try(Node,[BadNumStr])
    from_str = |s| Ok(Node.(U32.from_str(s)?))

    to_str : Node -> Str
    to_str = |Node.(x)| x.to_str()
}

n : U32 -> Node
n = |x| Node.from_str(x.to_str()) |> unwrap


read_line : Str -> Try((Node, List(Node)),[InvalidMesh,BadNumStr])
read_line = |s| {
    match s.split_on("-") {
        [node_str, edge_list] => {
            node = Node.from_str(node_str)?
            edges = if edge_list == "" [] else edge_list.split_on(",").map_try(Node.from_str)?
            Ok((node, edges))
        }
        _ => Err(InvalidMesh)
    }
}

expect read_line("6-9,8") == Ok((n(6),[n(9),n(8)]))
expect read_line("66-99,88") == Ok((n(66),[n(99),n(88)]))
expect read_line("6-") == Ok((n(6),[]))
expect read_line("6-55") == Ok((n(6),[n(55)]))


read_input : Str -> Try(Dict(Node,List(Node)),[InvalidMesh,BadNumStr])
read_input = |input| {
    var $node_dict = Dict.empty()
    lines = input.trim_end().split_on("\n")
    for line in lines {
        (node, edges) = read_line(line)?
        if $node_dict.contains(node) return Err(InvalidMesh)
        $node_dict = $node_dict.insert(node, edges)
    }
    Ok($node_dict)
}

Mesh := {
    nodes: Dict(Node,List(Node)),
    side_len: U64,
    corners: Set(Node)
}

# Given a Mesh with links in one direction, makes a new Mesh
# with links in both directions. Returns InvalidMesh as an
# error if assumptions aren't correct (like if a link was
# included in both directions within the input).
analyze_mesh : Dict(Node,List(Node)) -> Try(Mesh,[InvalidMesh])
analyze_mesh = |old_dict| {
    # Reverse the links
    var $new_dict = old_dict
    for (node,edges) in old_dict.iter() {
        for edge in edges {
            old_reverse_edges = $new_dict.get(edge).ok_or([])
            if old_reverse_edges.contains(node) return Err(InvalidMesh)
            new_reverse_edges = old_reverse_edges.append(node)
            $new_dict = $new_dict.insert(edge, new_reverse_edges)
        }
    }
    nodes = $new_dict

    # Count nodes; find side_len
    node_count = nodes.len()
    side_len : U64
    side_len = node_count.to_f64().sqrt().round_to_u64_try() |> unwrap
    if side_len * side_len != node_count return Err(InvalidMesh)
    if side_len.is_even() return Err(InvalidMesh)

    # Find corners
    corners = nodes.iter()
        .keep_if(|(_,edges)| edges.len() == 2)
        .map(|(node,_)| node)
        .collect()

    Ok(Mesh.{nodes, side_len, corners})
}


sample_input = "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3\n"
sample_dict = Dict.from_list([
    (n(7),[n(8)]),
    (n(6),[n(9),n(8)]),
    (n(1),[n(4),n(6)]),
    (n(5),[n(7),n(6),n(2)]),
    (n(9),[n(2),n(4)]),
    (n(3),[n(1)]),
    (n(8),[n(3)]),
])

expect read_input(sample_input) == Ok(sample_dict)
expect analyze_mesh(sample_dict).map_ok(|mesh| mesh.side_len) == Ok(3)
expect analyze_mesh(sample_dict).map_ok(|mesh| mesh.corners) ==
    Ok(Set.from_list([n(4),n(2),n(3),n(7)]))


# Given a Set, this picks an arbitrary element and returns a tuple
# with that element, and a Set of the rest of the elements. It
# returns an error instead if the Set was empty.
pop_one : Set(a) -> Try((a, Set(a)),[SetWasEmpty])
    where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
pop_one = |s| match s.iter().next() {
    One({item, rest}) => Ok((item, Set.from_iter(rest)))
    Skip({rest}) => pop_one(Set.from_iter(rest))
    Done => Err(SetWasEmpty)
}

# Given a Mesh, find all immediate neighbors of all nodes
# in the given set, and return them.
neighbors : Mesh, Set(Node) -> Set(Node)
neighbors = |mesh, start_set| start_set.to_list()
    .join_map(|node| mesh.nodes.get(node).ok_or([]))
    |> Set.from_list

# Given a Mesh and a specific corner node in it, return the
# set of diagonal elements that are half-way away from the
# corner.
find_diag : Mesh, Node -> Set(Node)
find_diag = |mesh, corner| {
    var $prev_level = Set.empty()
    var $this_level = Set.single(corner)
    for _ in 0..<(mesh.side_len - 1) {
        next_level = neighbors(mesh, $this_level).difference($prev_level)
        $prev_level = $this_level
        $this_level = next_level
    }
    $this_level
}

find_center : Mesh -> Try(Node,[SetWasEmpty,InvalidMesh])
find_center = |mesh| {
    (first_corner, other_corners) = pop_one(mesh.corners)?
    first_diag = find_diag(mesh, first_corner)

    catty_corners = other_corners.intersection(first_diag)
    (second_corner, _) = pop_one(catty_corners)?
    second_diag = find_diag(mesh, second_corner)

    centers = first_diag.intersection(second_diag)
    if centers.len() != 1 return Err(InvalidMesh)
    Ok(centers.to_list().first() |> unwrap)
}

main! = |_| {
    starting_dict = read_input(input_str)?
    mesh = analyze_mesh(starting_dict)?
    center = find_center(mesh)?

    echo!("The answer is ")
    echo!(center.to_str())
    echo!("\n")

	Ok({})
}
