import "input.txt" as input_str : Str

unwrap : Try(a,b) -> a
unwrap = |t| match t {
    Ok(a) => a
    Err(_) => crash "unwrap"
}

# Get the next item from an iterator
get_next : Iter(a) -> Try(a,[EmptyIterator])
get_next = |iter| match iter.next() {
    One({item,..}) => Ok(item)
    Skip({rest}) => get_next(rest)
    Done => Err(EmptyIterator)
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


# Find the sqrt of an integer (rounding down) using Newton's method
# Approach from Gemini.
floor_sqrt : U64 -> U64
floor_sqrt = |n| {
    if n < 2 {
        return n
    }
    shift = (64 - n.count_leading_zero_bits() + 1).shr_wrap(1)
    var $x = 1.U64.shl_wrap(shift)
    while True {
        next = ($x + n / $x).shr_wrap(1)
        if next >= $x {
            return $x
        }
        $x = next
    }
}

# for a position i, with a given seed_len, this returns
# which step that position i was generated from (or 0
# if it is part of the seed)
find_p : U64, U64 -> U64
find_p = |seed_len, i| {
    if i < seed_len {
        return 0
    }
    (floor_sqrt(1 + 8 * (i - seed_len)) - 1) / 2
}

expect find_p(3,3) == 0
expect find_p(3,4) == 1
expect find_p(3,5) == 1
expect find_p(3,6) == 2
expect find_p(3,7) == 2
expect find_p(3,8) == 2
expect find_p(3,9) == 3



s_print : List(U8) -> Str
s_print = |x| Str.from_utf8(x) |> unwrap


value_at : List(U8), U64 -> U8
value_at = |seed, i| {
    # dbg("value_at(${i.to_str()})")
    seed_len = seed.len()
    if i < seed_len {
        seed.get(i) |> unwrap
    } else {
        p = find_p(seed_len, i)
        len_for_p = seed_len + (p * (p + 1)) / 2
        next_index = 2 * p + len_for_p - i
        # dbg("p", p, "len_for_p", len_for_p, "next_index", next_index) # FIXME: Remove
        value_at(seed, next_index)
    }
}

expect (0..=17).iter().map(|i| value_at("abc".to_utf8(),i)).collect()
    == "abcacbcaccbcacacbc".to_utf8()


solve : Settings -> Str
solve = |{seed, pwd_start, pwd_len}| {
    start = pwd_start - 1 # because of zero indexing not 1 indexing
    part2_start = start + 100000000000000
    end = part2_start + pwd_len
    chars = (part2_start..<end).iter()
        .map(|i| value_at(seed, i))
        .collect()
    s_print(chars)
}


main! = |_| {
    settings = read_input(input_str)?

    pwd_str = solve(settings)

    echo!("The answer is ")
    echo!("'${pwd_str}'")
    echo!("\n")

	Ok({})
}
