import "input.txt" as input_str : Str
import Grid exposing [Coord, Delta, Direction]

unwrap : Try(a,b) -> a
unwrap = |t| match t {
    Ok(a) => a
    Err(_) => crash "unwrap"
}


NeighborEffect : [Connect, Block, Unknown]

# Call this if you look in Direction and see the given Ascii
# character and it will return whether this is a known connection,
# known block of connection, or unknown.
neighbor_effect : Direction, U8 -> NeighborEffect
neighbor_effect = |dir, c| match c {
    '#' => Block
    '.' => Unknown
    '|' => match dir {
        North | South => Connect
        East | West => Block
    }
    '-' => match dir {
        East | West => Connect
        North | South => Block
    }
    'F' => match dir {
        North | West => Connect
        South | East => Block
    }
    '7' => match dir {
        North | East => Connect
        South | West => Block
    }
    'L' => match dir {
        South | West => Connect
        North | East => Block
    }
    'J' => match dir {
        South | East => Connect
        North | West => Block
    }
    _ => crash "invalid character"
}


connection_lookup : Dict(Set(Direction),U8)
connection_lookup = Dict.from_list([
    (Set.from_list([North, South]), '|'),
    (Set.from_list([East,  West ]), '-'),
    (Set.from_list([East,  South]), 'F'),
    (Set.from_list([South, West ]), '7'),
    (Set.from_list([North, East ]), 'L'),
    (Set.from_list([North, West ]), 'J'),
])



# Returns the same grid, updated so that the indicated Coord has
# been changed from a damaged trace ('.') to something else if
# the neighbors of that cell make it clear what should be there.
# There are NO changes if the neighbors do not uniquely determine
# what goes there or if the location contains anything other than
# '.'. It ALSO returns a boolean saying whether anything changed.
# It will crash if the Coord is invalid.
attempt_update : Grid, Coord -> (Grid, Bool)
attempt_update = |grid, base_coord| {
    # Check if this one can even be decided
    if grid.get_c(base_coord) |> unwrap != '.' {
        return (grid, False)
    }

    # find the neighbors
    neighbors = grid.neighbors(base_coord)

    # collect 3 sets of directions
    $blocked : Set(Direction)
    var $blocked = Grid.all_directions.difference(
        neighbors.map(|{dir,..}| dir)
    )
    $connected : Set(Direction)
    var $connected = Set.empty()
    $unknown : Set(Direction)
    var $unknown = Set.empty()

    for {dir, coord} in neighbors {
        match neighbor_effect(dir, grid.get_c(coord) |> unwrap) {
            Connect => {
                $connected = $connected.insert(dir)
            }
            Block => {
                $blocked = $blocked.insert(dir)
            }
            Unknown => {
                $unknown = $unknown.insert(dir)
            }
        }
    }

    expect $connected.len() + $blocked.len() + $unknown.len() == 4

    if $connected.len() > 2 or $blocked.len() > 2 {
        crash "the grid was invalid"
    }
    known_connections = if $connected.len() == 2 {
        $connected
    } else if $blocked.len() == 2 {
        Grid.all_directions.difference($blocked)
    } else {
        # we don't have enough information to decide
        return (grid, False)
    }

    new_value = match connection_lookup.get(known_connections) {
        Ok(c) => c
        Err(KeyNotFound) => {
            dbg("known_connections", known_connections)
            crash "this lookup should never fail"
        }
    }
    new_grid = grid.set(base_coord, new_value) |> unwrap
    (new_grid, True)
}


# get the next item from an iterator
iter_next : Iter(a) -> Try(a,[Empty])
iter_next = |iter| {
    match iter.next() {
        One({item,..}) => Ok(item)
        Skip({rest,..}) => iter_next(rest)
        Done => Err(Empty)
    }
}

# Given a set, return some item and the set with that item
# removed, or Err(Empty) if it is the empty set.
pop_set : Set(a) -> Try((a, Set(a)), [Empty])
    where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
pop_set = |s| {
    item = iter_next(s.iter_rev())?
    Ok((item, s.remove(item)))
}


deduce_all : Grid => Grid
deduce_all = |orig_grid| {
    $to_update : Set(Coord)
    var $to_update = orig_grid.all_coords()
    var $grid = orig_grid
    while True {
        match pop_set($to_update) {
            Err(Empty) => return $grid
            Ok((coord, new_to_update)) => {
                (new_grid, changed) = attempt_update($grid, coord)
                $grid = new_grid
                $to_update = new_to_update
                if (changed) {
                    new_to_check : Set(Coord)
                    new_to_check = $grid.neighbors(coord)
                        .map(|{coord: c,..}| c)
                    $to_update = $to_update.union(new_to_check)
                }
            }
        }
    }
}


print_time : Grid -> U64
print_time = |grid| {
    var $total_print_time = 0
    for y in 0..<grid.get_height() {
        for x in 0..<grid.get_width() {
            cost : U64
            cost = match grid.get_c(Coord.(x,y)) |> unwrap {
                '|' => 2
                '-' => 3
                'F' => 5
                '7' => 7
                'L' => 11
                'J' => 13
                _ => 0
            }
            factor = 1 + y + x * 1000
            $total_print_time = $total_print_time + cost * factor
        }
    }
    $total_print_time
}


expect print_time(Grid.from_str("F-7\n|#|\nL-J") |> unwrap) == 50104


main! = |_| {
    base_grid = Grid.from_str(input_str)?
    full_grid = deduce_all(base_grid)
    time_needed = print_time(full_grid)


    echo!("The answer is ")
    echo!(time_needed.to_str())
    echo!("\n")

	Ok({})
}
