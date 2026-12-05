import "input.txt" as input_str : Str

unwrap : Try(a,b) -> a
unwrap = |t| match t {
    Ok(a) => a
    Err(_) => crash "unwrap"
}

# Convert a number into a series of octal digits (as U8's).
to_octal : U64 -> List(U8)
to_octal = |n| {
    if n == 0 {
        return [0]
    }
    var $list = []
    var $x = n
    while $x > 0 {
        $list = $list.prepend($x.rem_by(8).to_u8_wrap())
        $x = $x.div_by(8)
    }
    $list
}


## A displayed value. Stored as a U64.
Display := U64.{
    is_eq : _
    to_hash : _

    zero : Display
    zero = Display.(0)

    from_num : U64 -> Display
    from_num = |x| Display.(x)

    from_list : List(U8) -> Display
    from_list = |xs| Display.from_num(xs.fold(0, |n, i| n * 10 + i.to_u64()))

    to_num : Display -> U64
    to_num = |Display.(x)| x

    to_list : Display -> List(U8)
    to_list = |disp| disp.to_str().iter_utf8().map(|xx| xx - '0').collect()

    to_str : Display -> Str
    to_str = |disp| disp.to_num().to_str()

    to_inspect : Display -> Str
    to_inspect = |dsp| "<${dsp.to_str()}>"
}


## Represents the buttons you can press. Has an "apply" method.
Button := [Digit(U8), Times(U8), Divide(U8), Replace(U8,U8), Oct, Bksp].{
    is_eq : _
    to_hash : _

    apply : Button, Display -> Display
    apply = |btn, dsp| match btn {
        Digit(d) => dsp
            .to_num()
            .times(10)
            .plus(d.to_u64())
            |> Display.from_num
        Times(d) => dsp
            .to_num()
            .times(d.to_u64())
            |> Display.from_num
        Divide(d) => dsp
            .to_num()
            .div_by(d.to_u64())
            |> Display.from_num
        Replace(d1,d2) => dsp
            .to_list()
            .iter()
            .map(|x| if x == d1 {d2} else {x})
            .collect()
            |> Display.from_list
        Oct => dsp
            .to_num()
            |> to_octal
            |> Display.from_list
        Bksp => dsp
            .to_num()
            .div_by(10)
            |> Display.from_num
    }

    parse_u8 : Str -> Try(U8,[InvalidButton])
    parse_u8 = |s| U8.from_str(s).map_err(|_| InvalidButton)

    parse : Str -> Try(Button,[InvalidButton])
    parse = |s| match s {
        "[*${n}]" => Ok(Times(parse_u8(n)?))
        "[/${n}]" => Ok(Divide(parse_u8(n)?))
        "[${n1}->${n2}]" => Ok(Replace(parse_u8(n1)?,parse_u8(n2)?))
        "[oct]" => Ok(Oct)
        "[bksp]" => Ok(Bksp)
        "[${n}]" => Ok(Digit(parse_u8(n)?))
        _ => Err(InvalidButton)
    }

    to_str : Button -> Str
    to_str = |btn| match btn {
        Digit(d) => "[${d.to_str()}]"
        Times(d) => "[*${d.to_str()}]"
        Divide(d) => "[/${d.to_str()}]"
        Replace(d1,d2) => "[${d1.to_str()}->${d2.to_str()}]"
        Oct => "[oct]"
        Bksp => "[bksp]"
    }

    to_inspect : Button -> Str
    to_inspect = to_str
}


# Returns all combinations of the items in the list up to the given length
combinations : List(a), U64 -> List(List(a))
combinations = |xs, len| match len {
    0 => [[]]
    k => combinations(xs,k-1)
        .join_map(|start| xs.map(|xx| start.append(xx)))
}

# Return the result of applying a list of Buttons in order to a zero display
apply_buttons : List(Button) -> Display
apply_buttons = |btns| btns.fold(Display.zero, |dsp, btn| btn.apply(dsp))

# Convert a range into a List. Needed, because join_map doesn't exist for
# Range or Iter, only for List.
range_list : Range(U64) -> List(U64)
range_list = |range| List.from_iter(range.iter())

# Necessary only for debugging, not for solving the problem, this
# takes a collection of Buttons and a length and produces a map of
# possible inputs of that length or shorter to the Display each
# outputs.
apply_button_combos : List(Button), U64 -> Dict(List(Button),Display)
apply_button_combos = |btns, max_len| {
    var $dict_entries = []
    for len in 0..=max_len {
        combos = combinations(btns, len)
        mappings = combos.map(|x| (x, apply_buttons(x)))
        $dict_entries = $dict_entries.concat(mappings)
    }
    Dict.from_list($dict_entries)
}

parse_input : Str -> Try(List(Button),[InvalidButton])
parse_input = |s| {
    s.trim()
        .split_on(" ")
        .map_try(Button.parse)
}

count_unique_combos : List(Button), U64 -> U64
count_unique_combos = |buttons, len| {
    combos = apply_button_combos(buttons, len)
    combos.values() |> Set.from_list .iter() .map(Display.to_num) .sum()
}

main! = |_| {

    buttons = parse_input(input_str)?
    count = count_unique_combos(buttons, 3)

    echo!("The answer is ")
    echo!(count.to_str())
    echo!("\n")

	Ok({})
}
