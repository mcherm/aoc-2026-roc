import "input.txt" as input_str : Str
import Grid exposing [Coord]

unwrap : Try(a,b) -> a
unwrap = |t| match t {
    Ok(a) => a
    Err(_) => crash "unwrap"
}

main! = |_| {
    dbg(Coord.new(3,6))


    echo!("The answer is ")
    echo!("UNKNOWN")
    echo!("\n")

	Ok({})
}
