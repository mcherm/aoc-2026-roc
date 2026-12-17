import "input.txt" as input_str : Str
import Grid exposing [Coord, Delta, Direction]

unwrap : Try(a,b) -> a
unwrap = |t| match t {
    Ok(a) => a
    Err(_) => crash "unwrap"
}



main! = |_| {
    grid = Grid.from_str(input_str)?
    dbg(grid)


    echo!("The answer is ")
    echo!("UNKNOWN")
    echo!("\n")

	Ok({})
}
