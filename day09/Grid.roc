
Grid := {cells: List(U8), width: U64, height: U64}.{

    Coord := (U64,U64).{
        is_eq : _
        to_hash : _

        new : U64, U64 -> Coord
        new = |x, y| Coord.(x,y)

        get_x : Coord -> U64
        get_x = |Coord.(x,_)| x

        get_y : Coord -> U64
        get_y = |Coord.(_,y)| y

        plus : Coord, Coord -> Coord
        plus = |Coord.(x1,y1), Coord.(x2,y2)| Coord.(x1+x2, y1+y2)

        plus_c : Coord, Coord -> Coord
        plus_c = |Coord.(x1,y1), Coord.(x2,y2)| Coord.(x1+x2, y1+y2)

        plus_d : Coord, Delta -> Try(Coord,[OutOfBounds])
        plus_d = |Coord.(x1,y1), Delta.(x2,y2)| {
            xi = x2 + (x1.to_i64_try() ? |_| OutOfBounds)
            yi = y2 + (y1.to_i64_try() ? |_| OutOfBounds)
            xu = xi.to_u64_try() ? |_| OutOfBounds
            yu = yi.to_u64_try() ? |_| OutOfBounds
            Ok(Coord.(xu, yu))
        }
    }


    Delta := (I64,I64).{
        is_eq : _
        to_hash : _

        new : I64, I64 -> Delta
        new = |x, y| Delta.(x,y)

        get_x : Delta -> I64
        get_x = |Delta.(x,_)| x

        get_y : Delta -> I64
        get_y = |Delta.(_,y)| y

        plus : Delta, Delta -> Delta
        plus = |Delta.(x1,y1),Delta.(x2,y2)| Delta.(x1+x2, y1+y2)
    }


    Direction : [North, East, South, West]

    all_directions : Set(Direction)
    all_directions = Set.from_list([North, East, South, West])

    unit_vec : Direction -> Delta
    unit_vec = |dir| match dir {
        North => Delta.(0,-1)
        East => Delta.(1,0)
        South => Delta.(0,1)
        West => Delta.(-1,0)
    }


    # ========== Start of Grid commands ==========

    is_eq : _

    # Given x and y, returns the ascii character at that location,
    # or Err(OutOfBounds) if x or y is out of the valid bounds
    get_at : Grid, U64, U64 -> Try(U8,[OutOfBounds])
    get_at = |Grid.{cells, width, height}, x, y| {
        if x >= width {
            return Err(OutOfBounds)
        }
        if y >= height {
            return Err(OutOfBounds)
        }
        Ok(cells.get(width * y + x) |> unwrap)
    }

    # Given a valid Coord, return the value at that coordinate, or
    # Err(OutOfBounds) if the Coord is not inside the grid.
    get_c : Grid, Coord -> Try(U8,[OutOfBounds])
    get_c = |grid, Coord.(x,y)| grid.get_at(x,y)

    get_width : Grid -> U64
    get_width = |Grid.{width, ..}| width

    get_height : Grid -> U64
    get_height = |Grid.{height, ..}| height

    # Print it the same way it gets read in.
    to_str : Grid -> Str
    to_str = |Grid.{width, height, ..} as grid| {
        $result : List(U8)
        var $result = List.with_capacity(width * height + height)
        for y in 0..<height {
            for x in 0..<width {
                $result = $result.append(grid.get_at(x,y) |> unwrap)
            }
            $result = $result.append('\n')
        }
        Str.from_utf8_lossy($result)
    }

    to_inspect : Grid -> Str
    to_inspect = |grid| "\n${grid.to_str()}(width: ${grid.get_width().to_str()}, height: ${grid.get_height().to_str()})\n"

    # Return this same grid with a cell set to a new value
    set : Grid, Coord, U8 -> Try(Grid,[OutOfBounds])
    set = |Grid.{cells, width, height}, Coord.(x,y), ch| {
        if ch >= 128 {
            crash "attempt to set a non-ascii character in a Grid"
        }
        if x >= width or y >= height {
            return Err(OutOfBounds)
        }
        new_cells = cells.set(width * y + x, ch) |> unwrap
        Ok(Grid.{cells: new_cells, width, height})
    }


    # Reads from a string that contains lines (the last line may have
    # OR lack a newline) where the characters are ASCII values.
    # Returns the corresponding Grid, or Err(InvalidGrid) if it is
    # invalid in any way. A completely empty grid is considered invalid.
    from_str : Str -> Try(Grid,[InvalidGrid])
    from_str = |s| {
        lines = s.trim_end().split_on("\n")
        height = lines.len()
        if height == 0 {
            return Err(InvalidGrid)
        }
        width = lines.get(0) |> unwrap .count_utf8_bytes()
        var $cells = List.with_capacity(height * width)
        for y in 0..<height {
            line : List(U8)
            line = lines.get(y) |> unwrap .to_utf8()
            if line.len() != width {
                return Err(InvalidGrid)
            }
            for x in 0..<width {
                val = line.get(x) |> unwrap
                if val >= 128 { # verify it is ASCII
                    return Err(InvalidGrid)
                }
                $cells = $cells.append(val)
            }
        }
        Ok(Grid.{cells: $cells, height, width})
    }

    # Return a Set of all the Coords that are valid for this Grid
    all_coords : Grid -> Set(Coord)
    all_coords = |Grid.{width,height,..}| {
        $all_cells : Set(Coord)
        var $all_cells = Set.with_capacity(height * width)
        for y in 0..<height {
            for x in 0..<width {
                $all_cells = $all_cells.insert(Coord.(x,y))
            }
        }
        $all_cells
    }

    # Returns a list of the neighbors of this Coord -- assuming that
    # the Coord is valid for this grid, (if not, it will return SOME
    # list, but no guarantees about just what). The list will contain
    # fewer than 4 entries if this Coord is on the edge. Each entry
    # is a dict with dir (a Direction) and coord (the Coord of the
    # neighbor).
    neighbors : Grid, Coord -> Set({dir: Direction, coord: Coord})
    neighbors = |Grid.{width, height, ..}, Coord.(x,y) as coord| {
        $result : Set({dir: Direction, coord: Coord})
        var $result = Set.with_capacity(4)
        if y > 0 {
            $result = $result.insert({
                dir: North
                coord: coord.plus_d(g_unit_vec(North)) |> unwrap
            })
        }
        if x < width - 1 {
            $result = $result.insert({
                dir: East
                coord: coord.plus_d(g_unit_vec(East)) |> unwrap
            })
        }
        if y < height - 1 {
            $result = $result.insert({
                dir: South
                coord: coord.plus_d(g_unit_vec(South)) |> unwrap
            })
        }
        if x > 0 {
            $result = $result.insert({
                dir: West
                coord: coord.plus_d(g_unit_vec(West)) |> unwrap
            })
        }
        $result
    }

}

g_unit_vec = Grid.unit_vec


unwrap : Try(a,b) -> a
unwrap = |t| match t {
    Ok(a) => a
    Err(_) => crash "unwrap"
}


expect Coord.new(3,6) == Coord.(3,6)
expect Coord.(3,6).get_x() == 3
expect Coord.(3,6).get_y() == 6
expect Coord.(3,6) + Coord.(2,1) == Coord.(5,7)
expect Delta.new(3,6) == Delta.(3,6)
expect Delta.(3,6).get_x() == 3
expect Delta.(3,6).get_y() == 6
expect Delta.new(-3,-6) == Delta.(-3,-6)
expect Delta.(3,6) + Delta.(2,1) == Delta.(5,7)
expect Coord.(3,6).plus_d(Delta.(2,1)) |> unwrap == Coord.(5,7)
expect Coord.(3,6).plus_d(Delta.(-2,0)) |> unwrap == Coord.(1,6)
expect g_unit_vec(South) == Delta.(0,1)
expect g_unit_vec(North) + g_unit_vec(South) == Delta.(0,0)
expect g_unit_vec(East) + g_unit_vec(West) == Delta.(0,0)

sample_2_2 = Grid.from_str("ab\ncd\n") |> unwrap
sample_3_3 = Grid.from_str("abc\ndef\nghi") |> unwrap

expect sample_2_2.get_at(0,0) |> unwrap == 'a'
expect sample_2_2.get_at(1,0) |> unwrap == 'b'
expect sample_2_2.get_at(0,1) |> unwrap == 'c'
expect sample_2_2.get_at(1,1) |> unwrap == 'd'
expect sample_2_2.get_at(2,0) == Err(OutOfBounds)
expect sample_2_2.get_at(0,2) == Err(OutOfBounds)
expect sample_2_2.get_c(Coord.(1,0)) |> unwrap == 'b'
expect sample_2_2.set(Coord.(0,0),'A') |> unwrap == Grid.from_str("Ab\ncd") |> unwrap
expect sample_2_2.to_str() == "ab\ncd\n"
expect sample_2_2.to_inspect() == "\nab\ncd\n(width: 2, height: 2)\n"
expect sample_2_2.all_coords() == Set.from_list([
    Coord.(0,0), Coord.(1,0), Coord.(0,1), Coord.(1,1)
])
expect sample_3_3.neighbors(Coord.(0,0)) == Set.from_list([
    {dir: South, coord: Coord.(0,1)}, {dir: East, coord: Coord.(1,0)}
])
expect sample_3_3.neighbors(Coord.(1,0)) == Set.from_list([
    {dir: South, coord: Coord.(1,1)}, {dir: East, coord: Coord.(2,0)},
    {dir: West, coord: Coord.(0,0)},
])
expect sample_3_3.neighbors(Coord.(1,1)) == Set.from_list([
    {dir: North, coord: Coord.(1,0)}, {dir: East, coord: Coord.(2,1)},
    {dir: South, coord: Coord.(1,2)}, {dir: West, coord: Coord.(0,1)},
])
expect sample_3_3.neighbors(Coord.(2,2)) == Set.from_list([
    {dir: North, coord: Coord.(2,1)}, {dir: West, coord: Coord.(1,2)},
])
