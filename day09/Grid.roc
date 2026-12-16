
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

        plus_d : Coord, Delta -> Try(Coord,[OutOfBounds])
        plus_d = |Coord.(x1,y1), Delta.(x2,y2)| {
            xi = x2 + (x1.to_i64_try() ? |_| OutOfBounds)
            yi = y2 + (y1.to_i64_try() ? |_| OutOfBounds)
            xu = xi.to_u64_try() ? |_| OutOfBounds
            yu = yi.to_u64_try() ? |_| OutOfBounds
            Ok(Coord.(xu, yu))
        }
    }

    expect Coord.new(3,6) == Coord.(3,6)
    expect Coord.(3,6).get_x() == 3
    expect Coord.(3,6).get_y() == 6
    expect Coord.(3,6) + Coord.(2,1) == Coord.(5,7)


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

    expect Delta.new(3,6) == Delta.(3,6)
    expect Delta.(3,6).get_x() == 3
    expect Delta.(3,6).get_y() == 6
    expect Delta.new(-3,-6) == Delta.(-3,-6)
    expect Delta.(3,6) + Delta.(2,1) == Delta.(5,7)
    expect Coord.(3,6).plus_d(Delta.(2,1)) |> unwrap == Coord.(5,7)
    expect Coord.(3,6).plus_d(Delta.(-2,0)) |> unwrap == Coord.(1,6)

}


unwrap : Try(a,b) -> a
unwrap = |t| match t {
    Ok(a) => a
    Err(_) => crash "unwrap"
}
