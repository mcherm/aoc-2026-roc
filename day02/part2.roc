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

counter : List(t) -> Dict(t,U64)
    where [
		t.is_eq : t, t -> Bool,
		t.to_hash : t, Hasher -> Hasher,
	]
counter = |xs| xs
    .fold(Dict.empty(), |count_acc, x| {
        count_acc.update(x, |i| match i {
            Ok(old_count) => Ok(old_count + 1)
            Err(Missing) => Ok(1)
        })
    })


main! = |_| {

    #in_str = "roygbvroygbvroygbv"
    in_str = input_str.trim_end()

    digits = in_str.to_utf8().keep_oks(map_waypoint)

    place = 0

    counts = counter(digits)
        .iter()
        |> List.from_iter
        .sort_by(|x| distance_to(place,x.0))


    var $sum = 0
    var $place = 0
    var $counts_left = counts
    while True {
        $counts_left = $counts_left.sort_by(|x| distance_to($place, x.0))
        if $counts_left.is_empty() break
        this_count = $counts_left.last()?
        $counts_left = $counts_left.drop_last(1)
        (new_color, count) = this_count
        expect(count >= 1)
        $sum = $sum + distance_to($place, new_color) + 6 * (count - 1)
        $place = new_color
    }

    echo!("The distance is ")
    echo!($sum.to_str())
    echo!("\n")

	Ok({})
}
