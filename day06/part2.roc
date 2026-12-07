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


# Given a Mesh, a specific corner node in it, and a list of
# nodes to find, return the distances (in diagonal steps)
# those nodes are from the corner as a dict from Node to
# distance.
produce_labels : Mesh, Node, Set(Node) -> Dict(Node,I64)
produce_labels = |mesh, corner, nodes_to_find| {
    var $result = Dict.with_capacity(nodes_to_find.len())
    var $nodes_left_to_find = nodes_to_find
    var $prev_level = Set.empty()
    var $this_level = Set.single(corner)
    var $level = 0
    while True {
        for node in $nodes_left_to_find {
            if $this_level.contains(node) {
                $result = $result.insert(node, $level)
                $nodes_left_to_find = $nodes_left_to_find.remove(node)
                if $nodes_left_to_find.is_empty() {
                    return $result
                }
            }
        }
        next_level = neighbors(mesh, $this_level).difference($prev_level)
        $prev_level = $this_level
        $this_level = next_level
        $level = $level + 1
        if $this_level.is_empty() crash "we ran off the end without finding ${$nodes_left_to_find.to_inspect()}"
    }
}


# This is given a Mesh and a list of Nodes. It finds the (j,k)
# position for each one measured from two particular corners
# (doesn't really matter WHICH two non-opposite corners) and
# returns them as a map from Node to coordinate pair.
#
# It can also fail with SetWasEmpty or InvalidMesh, but both
# should never happen on real input.
#
# It is significantly more efficient to do it for ALL the
# nodes at once than it would be to do each separately, at
# least given the way I'm doing it here.
find_nodes_from_corners : Mesh, List(Node) -> Try(Dict(Node,(I64,I64)), [SetWasEmpty,InvalidMesh])
find_nodes_from_corners = |mesh, nodes| {
    (first_corner, other_corners) = pop_one(mesh.corners)?

    # search for the coordinates of the nodes in our list PLUS the other corners
    nodes_to_search = Set.from_list(nodes).union(other_corners)
    j_distances = produce_labels(mesh, first_corner, nodes_to_search)

    # pick out a second corner that's catty-corner (not across) from first_corner
    catty_corners = other_corners.drop_if(|corner| {
            j_distances.get(corner) |> unwrap != mesh.side_len.to_i64_wrap() - 1
    })
    (second_corner, _) = pop_one(catty_corners)?

    # search for the other coordinate in our list
    k_distances = produce_labels(mesh, second_corner, Set.from_list(nodes))

    # Now return the 2 coordinates for each node
    nodes.map(|node| {
        j : I64
        j = j_distances.get(node) |> unwrap
        k : I64
        k = k_distances.get(node) |> unwrap
        (node, (j,k))
    }) |> Dict.from_list |> Ok
}

Coord : (I64, I64)
CoordPair : (Coord, Coord)

# Given 3 points, each of which is given in 2 coordinate systems, and
# another point given only in the first coordinate system, find the
# last point in the second coordinate system.
find_point : (CoordPair, CoordPair, CoordPair), Coord -> Coord
find_point = |( ((j1,k1),(x1,y1)), ((j2,k2),(x2,y2)), ((j3,k3),(x3,y3)) ),(j4,k4)| {
    # We have 3 points whose coordinates we know in 2 different coordinate systems,
    # (we'll call them points 1, 2, and 3), and one more point known only in one of
    # the systems (we'll call that point 4). We want to find the coordinates of
    # point 4 in the other coordinate system. We'll use (j,k) for the coordinate
    # system we know 4 in, and (x,y) for the coordinate system we want to find.
    #
    # In this problem, (j,k) will be units of diagonals across the grid,
    # measured from the corner and (x,y) will be the units given in the problem.
    # We'll use "p" for a point in the (x,y) system and "q" for the same point
    # in the (j,k) system.
    #
    # We'll take point 1 as our origin and locate points 2, 3, and 4 relative to
    # point 1. We'll use "d" as a prefix for values measured from point 1. So
    # working in vectors, we can say that dp2 = p2 - p1, dp3 = p3 - p1,
    # dp4 = p4 - p1, dq2 = q2 - q1, dq3 = q3 - q1, and dq4 = q4 - q1. We calculate
    # the individual coordinates as follows:
    dj2 = j2 - j1
    dj3 = j3 - j1
    dj4 = j4 - j1
    dk2 = k2 - k1
    dk3 = k3 - k1
    dk4 = k4 - k1
    dx2 = x2 - x1
    dx3 = x3 - x1
    dy2 = y2 - y1
    dy3 = y3 - y1

    # Now, we want to express point 4 in terms of some combination of dq2
    # and dq3. We want to find the u and v such that dq4 = u * dq2 + v * dq3.
    # If we find that, it will ALSO be true that dp4 = u * dp2 + v * dp3.
    #
    # To find u, we'll want to ignore dq3 direction. So we'll want to take
    # the dot product with a vector that's 90 degrees from dq3. Define
    # perp3 as the vector made by rotating dq3 90 degrees: swap j and k and
    # reverse the sign of one, so perp3 = (dk3, -dj3).
    #
    # Now we can find u by taking a dot product. We have the equation
    # dq4 = u * dq2 + v * dq3. Take the dot product with perp3 and we get
    # dq4 <dot> perp3 = u * (dq2 <dot> perp3) + v * (dq3 <dot> perp3) BUT,
    # the last term is zero (because dq3 and perp3 are perpendicular) so
    # dq4 <dot> perp3 = u * (dq2 <dot> perp3). Solving for u, we get
    # u = (dq4 <dot> perp3) / (dq2 <dot> perp3).
    #
    # Now multiply out the dot product. We get u = u_top / u_bot where
    # u_top = dj4 * dk3 - dk4 * dj3 and u_bot = dj2 * dk3 - dk2 * dj3.
    #
    # We can do the same thing for v. We'll create perp2 = (-dk2, dj2).
    # We run through the same logic and end up with:
    # v_top = dk4 * dj2 - dj4 * dk2 and v_bot = dj2 * dk3 - dk2 * dj3.
    #
    # Notice that u_bot = v_bot, so we'll just call it "bot".
    #
    # We'll calculate those values.
    u_top = dj4 * dk3 - dk4 * dj3
    v_top = dj2 * dk4 - dj4 * dk2
    bot = dj2 * dk3 - dk2 * dj3

    # Now that we have u and v, we can find the differences in the x,y
    # coordinate system.
    dx4_top = dx2 * u_top + dx3 * v_top
    dy4_top = dy2 * u_top + dy3 * v_top
    dx4 = dx4_top / bot
    dy4 = dy4_top / bot

    # # We are guessing that the problem is designed to produce integer
    # # answers. Let's verify that the numbers divided exactly.
    if (dx2 * u_top + dx3 * v_top) % bot != 0 crash "not evenly divisible"
    if (dy2 * u_top + dy3 * v_top) % bot != 0 crash "not evenly divisible"

    # We add back p1 to find the actual coordinates.
    x4 = x1 + dx4
    y4 = y1 + dy4

    # And that's the answer.
    (x4, y4)
}

expect find_point( (((0,0),(0,0)), ((1,2),(-1,3)), ((3,1),(2,4))), (4,3) ) == (1,7)
expect find_point( (((1,3),(11,20)), ((2,0),(10,22)), ((2,4),(12,20))), (4,2) ) == (12,22)

solve_part_2 : Mesh -> Try(Str,[BadNumStr,InvalidMesh,SetWasEmpty])
solve_part_2 = |mesh| {
    # Constants given in the problem
    n1 = Node.from_str("1")?
    n2 = Node.from_str("2")?
    n3 = Node.from_str("3")?
    n4 = Node.from_str("2026")?
    p1 = (47,30)
    p2 = (29,59)
    p3 = (56,35)

    # Get (j,k) coordination for our nodes
    node_coord = find_nodes_from_corners(mesh, [n1,n2,n3,n4])?
    q1 = node_coord.get(n1) |> unwrap
    q2 = node_coord.get(n2) |> unwrap
    q3 = node_coord.get(n3) |> unwrap
    q4 = node_coord.get(n4) |> unwrap

    # Run it through the solver
    p4 = find_point( ((q1,p1),(q2,p2),(q3,p3)), q4 )
    (x4,y4) = p4

    Ok("${x4.to_str()},${y4.to_str()}")
}

main! = |_| {
    starting_dict = read_input(input_str)?
    mesh = analyze_mesh(starting_dict)?
    answer = solve_part_2(mesh)?

    echo!("The answer is ")
    echo!(answer)
    echo!("\n")

	Ok({})
}
