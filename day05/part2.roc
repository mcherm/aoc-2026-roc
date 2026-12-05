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


## A displayed value, not to exceed 4 digits. Stored as a U64.
BoundedDisplay := U64.{
    is_eq : _
    to_hash : _

    zero : BoundedDisplay
    zero = BoundedDisplay.(0)

    in_bounds : U64 -> Bool
    in_bounds = |x| x <= 9999

    from_num : U64 -> Try(BoundedDisplay,[TooBig])
    from_num = |x| if in_bounds(x) Ok(BoundedDisplay.(x)) else Err(TooBig)

    from_list : List(U8) -> Try(BoundedDisplay,[TooBig])
    from_list = |xs| BoundedDisplay.from_num(xs.fold(0, |n, i| n * 10 + i.to_u64()))

    to_num : BoundedDisplay -> U64
    to_num = |BoundedDisplay.(x)| x

    to_list : BoundedDisplay -> List(U8)
    to_list = |disp| disp.to_str().iter_utf8().map(|xx| xx - '0').collect()

    to_str : BoundedDisplay -> Str
    to_str = |disp| disp.to_num().to_str()

    to_inspect : BoundedDisplay -> Str
    to_inspect = |dsp| "<${dsp.to_str()}>"
}


## Represents the buttons you can press. Has an "apply" method.
Button := [Digit(U8), Times(U8), Divide(U8), Replace(U8,U8), Oct, Bksp].{
    is_eq : _
    to_hash : _

    apply : Button, BoundedDisplay -> BoundedDisplay
    apply = |btn, dsp| match btn {
        Digit(d) => dsp
            .to_num()
            .times(10)
            .plus(d.to_u64())
            |> BoundedDisplay.from_num
            .ok_or(dsp)
        Times(d) => dsp
            .to_num()
            .times(d.to_u64())
            |> BoundedDisplay.from_num
            .ok_or(dsp)
        Divide(d) => dsp
            .to_num()
            .div_by(d.to_u64())
            |> BoundedDisplay.from_num
            .ok_or(dsp)
        Replace(d1,d2) => dsp
            .to_list()
            .iter()
            .map(|x| if x == d1 {d2} else {x})
            .collect()
            |> BoundedDisplay.from_list
            .ok_or(dsp)
        Oct => dsp
            .to_num()
            |> to_octal
            |> BoundedDisplay.from_list
            .ok_or(dsp)
        Bksp => dsp
            .to_num()
            .div_by(10)
            |> BoundedDisplay.from_num
            .ok_or(dsp)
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


parse_input : Str -> Try(List(Button),[InvalidButton])
parse_input = |s| {
    s.trim()
        .split_on(" ")
        .map_try(Button.parse)
}

# Given a set of BoundedDisplays and a list of buttons, this returns the
# set of BoundedDisplays reachable by performing one button press from
# any of those.
find_next_reachable : Set(BoundedDisplay), List(Button) -> Set(BoundedDisplay)
find_next_reachable = |old_set, buttons| {
    var $new_set = Set.empty()
    for old_val in old_set {
        for button in buttons {
            $new_set = $new_set.insert(button.apply(old_val))
        }
    }
    $new_set
}

# Finds the set of BoundedDisplay reachable from the starting state using
# any of the given buttons any number of times.
seek_max_set : List(Button) -> Set(BoundedDisplay)
seek_max_set = |buttons| {
    var $prev_size = 0
    var $reachable = Set.single(BoundedDisplay.zero)
    while $reachable.len() > $prev_size {
        $prev_size = $reachable.len()
        $reachable = find_next_reachable($reachable, buttons)
    }
    $reachable
}


main! = |_| {

    buttons = parse_input(input_str)?
    reachable = seek_max_set(buttons)
    answer = reachable.iter().map(|x| x.to_num()).sum()

    echo!("The answer is ")
    echo!(answer.to_str())
    echo!("\n")

	Ok({})
}
