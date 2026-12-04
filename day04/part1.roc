import "input.txt" as input_str : Str

unwrap : Try(a,b) -> a
unwrap = |t| match t {
    Ok(a) => a
    Err(_) => crash "unwrap"
}


Color := [R,O,Y,G,B,V].{
    is_eq : _

    from_char : U8 -> Try(Color, [InvalidValue])
    from_char = |c| match c {
        'r' => Ok(R)
        'o' => Ok(O)
        'y' => Ok(Y)
        'g' => Ok(G)
        'b' => Ok(B)
        'v' => Ok(V)
        _ => Err(InvalidValue)
    }

    to_char : Color -> U8
    to_char = |c| match c {
        R => 'r'
        O => 'o'
        Y => 'y'
        G => 'g'
        B => 'b'
        V => 'v'
    }

    to_str : Color -> Str
    to_str = |c| Str.from_utf8_lossy(List.single(c.to_char()))

    to_inspect : Color -> Str
    to_inspect = |c| c.to_str()
}


ColorPlus := [Color(Color), Unknown].{
    is_eq : _

    from_char : U8 -> Try(ColorPlus, [InvalidValue])
    from_char = |c| match Color.from_char(c) {
        Ok(cc) => Ok(Color(cc))
        Err(InvalidValue) => if c == '?' {
            Ok(Unknown)
        } else {
            Err(InvalidValue)
        }
    }

    to_char : ColorPlus -> U8
    to_char = |cp| match cp {
        Color(c) => c.to_char()
        Unknown => '?'
    }

    to_str : ColorPlus -> Str
    to_str = |cp| Str.from_utf8_lossy(List.single(cp.to_char()))

    to_inspect : ColorPlus -> Str
    to_inspect = |cp| cp.to_str()
}


SmudgedBarcode := (List(ColorPlus)).{
    from_list : List(ColorPlus) -> SmudgedBarcode
    from_list = |xs| SmudgedBarcode.(xs)

    from_str : Str -> Try(SmudgedBarcode,[InvalidSmudge])
    from_str = |s| {
        items : List(ColorPlus)
        items = s.to_utf8().map_try(|c| {
            ColorPlus.from_char(c).map_err(|_e| InvalidSmudge)
        })?
        Ok(SmudgedBarcode.(items))
    }

    from_colors : List(ColorPlus) -> SmudgedBarcode
    from_colors = |xs| SmudgedBarcode.(xs)

    all_unknown : U64 -> SmudgedBarcode
    all_unknown = |length| SmudgedBarcode.from_colors(List.repeat(Unknown, length))

    as_list : SmudgedBarcode -> List(ColorPlus)
    as_list = |sb| match sb {
        SmudgedBarcode.(x) => x
    }

    to_str : SmudgedBarcode -> Str
    to_str = |sb| Str.from_utf8_lossy(sb.as_list().map(ColorPlus.to_char))

    to_inspect : SmudgedBarcode -> Str
    to_inspect = |sb| sb.to_str()

    get : SmudgedBarcode, U64 -> Try(ColorPlus,[OutOfBounds])
    get = |sb, i| sb.as_list().get(i)

    len : SmudgedBarcode -> U64
    len = |sb| List.len(sb.as_list())

    # Given a SmudgedBarcode, an index, and a color, this attempts to return
    # a new SmudgedBarcode that requires the value at that index to be that
    # color. It will crash if the index is out of bounds. It returns Err(NoFit)
    # if the existing location requires a different color, and a SmudgedBarcode
    # requiring that color at that location if not.
    require_value_unsafe : SmudgedBarcode, U64, Color -> Try(SmudgedBarcode,[NoFit])
    require_value_unsafe = |sb, i, c| {
        match sb.get(i) |> unwrap {
            Unknown => Ok(SmudgedBarcode.(sb.as_list().set(i, Color(c)) |> unwrap))
            Color(c_existing) if c_existing == c => Ok(sb)
            Color(_) => Err(NoFit)
        }
    }

}


favorite_color : U8
favorite_color = 'r'

try_print_instructions : SmudgedBarcode, U64 -> Try(SmudgedBarcode,[NoFit])
try_print_instructions = |sb, len| {
    smudge_pieces = sb.as_list().chunks_of(len).map(SmudgedBarcode.from_list)
    var $instructions = SmudgedBarcode.all_unknown(len)
    for piece in smudge_pieces {
        for i in 0..<piece.len() {
            this_color = piece.get(i) |> unwrap
            $instructions = match this_color {
                Unknown => Ok($instructions),
                Color(c) => $instructions.require_value_unsafe(i, c)
            }?
        }
    }
    Ok($instructions)
}

shortest_instructions : SmudgedBarcode -> SmudgedBarcode
shortest_instructions = |sb| {
    for i in 1..=sb.len() {
        match try_print_instructions(sb,i) {
            Ok(instructions) => return instructions
            Err(NoFit) => {}
        }
    }
    crash "at worst a full length match should work so we never reach this"
}

main! = |_| {
    smudges : List(SmudgedBarcode)
    smudges = input_str
        .drop_last_bytes(1)?
        .split_on("\n")
        .map_try(SmudgedBarcode.from_str)?

    answer = smudges
        .map(shortest_instructions)
        .map(|x| x.len())
        .sum()

    echo!("The answer is ")
    echo!(answer.to_str())
    echo!("\n")

	Ok({})
}
