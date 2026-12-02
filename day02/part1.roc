import "input.txt" as input_str : Str

take_first : Str, U64 -> Str
take_first = |s, n| Str.from_utf8_lossy(s.to_utf8().take_first(n))

map_waypoint : U8 -> Try(U64,[InvalidWaypoint])
map_waypoint = |c| match c {
    'r' => Ok(0)
    'o' => Ok(1)
    'y' => Ok(2)
    'g' => Ok(3)
    'b' => Ok(4)
    'v' => Ok(5)
    _ => Err(InvalidWaypoint)
}

distance_to : U64, U64 -> U64
distance_to = |a, b| if b == a {
        6
    } else if b > a {
        b - a
    } else {
        b + 6 - a
    }


main! = |_| {

    # in_str = "obbvb"
    in_str = input_str.trim_end()

    digits = in_str.to_utf8().keep_oks(map_waypoint)

    var $sum = 0
    var $prev_digit = 0
    for digit in digits {
        $sum = $sum + distance_to($prev_digit, digit)
        $prev_digit = digit
    }

    echo!("The distance is ")
    echo!($sum.to_str())
    echo!("\n")

	Ok({})
}
