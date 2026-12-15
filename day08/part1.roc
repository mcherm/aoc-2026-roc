import "input.txt" as input_str : Str

unwrap : Try(a,b) -> a
unwrap = |t| match t {
    Ok(a) => a
    Err(_) => crash "unwrap"
}

Settings : {seed: List(U8), pwd_start: U64, pwd_len: U64}

read_input : Str -> Try(Settings,[InvalidFormat])
read_input = |input| {
    lines = input.trim_end()
        .split_on("\n")
    if lines.len() != 3 {
        return Err(InvalidFormat)
    }
    seed = match lines.get(0) |> unwrap {
        "Seed: ${s}" => s.to_utf8()
        _ => return Err(InvalidFormat)
    }
    pwd_start = match lines.get(1) |> unwrap {
        "Password start: ${s}" => U64.from_str(s) ? |BadNumStr| InvalidFormat
        _ => return Err(InvalidFormat)
    }
    pwd_len = match lines.get(2) |> unwrap {
        "Password length: ${s}" => U64.from_str(s) ? |BadNumStr| InvalidFormat
        _ => return Err(InvalidFormat)
    }
    Ok({seed, pwd_start, pwd_len})
}

# Use naive techniques to extend the list to at least the given length (possibly
# longer) and return that.
naive_extend : List(U8), U64 -> List(U8)
naive_extend = |seed, min_len| {
    var $step = 1
    $string : List(U8)
    var $string = seed
    while True {
        if $string.len() >= min_len {
            return $string
        }
        next_bit = $string.sublist({start: $step - 1, len: $step})
        $string = $string.concat(next_bit.rev())
        $step = $step + 1
    }
}

s_print : List(U8) -> Str
s_print = |x| Str.from_utf8(x) |> unwrap


main! = |_| {
    {seed, pwd_start, pwd_len} = read_input(input_str)?

    extended = naive_extend(seed, pwd_start + pwd_len)
    pwd_list = extended.sublist({start: pwd_start - 1, len: pwd_len})
    pwd_str = Str.from_utf8(pwd_list)?

    echo!("The answer is ")
    echo!("'${pwd_str}'")
    echo!("\n")

	Ok({})
}
