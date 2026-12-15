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


main! = |_| {
    settings : Settings
    settings = read_input(input_str)?
    dbg(settings)

    echo!("The answer is ")
    echo!("UNKNOWN")
    echo!("\n")

	Ok({})
}
