import "input.txt" as input_str : Str

unwrap : Try(a,b) -> a
unwrap = |t| match t {
    Ok(a) => a
    Err(_) => crash "unwrap"
}

Instruction := [
    Specified({name: Str, x: I64, y: I64})
    Relative({name: Str, dx: I64, dy: I64, source: Str})
    Between({name: Str, a: Str, b: Str})
    Beyond({name: Str, start: Str, half: Str})
    Equal({name: Str, other: Str})
].{
    is_eq : _

    from_str : Str -> Try(Instruction, [BadInstruction])
    from_str = |line| match line {
        "${name} is at ${x_str},${y_str}" => {
            x = I64.from_str(x_str) ? |_| BadInstruction
            y = I64.from_str(y_str) ? |_| BadInstruction
            Ok(Specified({name, x, y}))
        }
        "${name} is ${dx_str},${dy_str} from ${source}" => {
            dx = I64.from_str(dx_str) ? |_| BadInstruction
            dy = I64.from_str(dy_str) ? |_| BadInstruction
            Ok(Relative({name, dx, dy, source}))
        }
        "${name} is between ${a} and ${b}" => {
            Ok(Between({name, a, b}))
        }
        _ => Err(BadInstruction)
    }

    get_name : Instruction -> Str
    get_name = |ins| match ins {
        Specified({name, ..}) => name
        Relative({name, ..}) => name
        Between({name, ..}) => name
        Beyond({name, ..}) => name
        Equal({name, ..}) => name
    }

    # Returns true if this depends (in fields other than "name") on any value in
    # the set provided.
    depends_on_any_of : Instruction, Set(Str) -> Bool
    depends_on_any_of = |ins, set| {
        result = match ins {
            Specified(_) => False
            Relative({source, ..}) => set.contains(source)
            Between({a, b, ..}) => set.contains(a) or set.contains(b)
            Beyond({start, half, ..}) => set.contains(start) or set.contains(half)
            Equal({other, ..}) => set.contains(other)
        }
        result
    }
}


read_input : Str -> Try(List(Instruction),[BadInstruction])
read_input = |input| {
    input.trim_end()
        .split_on("\n")
        .map_try(Instruction.from_str)
}

InstructionMap := MultiMap(Str,Instruction).{
    from_list : List(Instruction) -> InstructionMap
    from_list = |instructions| {
        var $multi_map = MultiMap.empty()
        for instruction in instructions {
            name = instruction.get_name()
            $multi_map = multi_map_insert($multi_map, name, instruction)
        }
        InstructionMap.($multi_map)
    }

    get : InstructionMap, Str -> Try(List(Instruction),[LocationUnknown])
    get = |InstructionMap.(dict), key| dict.get(key).map_err(|_| {
        dbg "Location is unknown for '${key.to_str()}'."
        LocationUnknown
    })
}

# Adds two points
add_coord : (I64,I64), (I64,I64) -> (I64,I64)
add_coord = |(x1,y1), (x2,y2)| (x1 + x2, y1 + y2)

# Return half of this number if it is even, or crash if it isn't
half_exact : I64 -> I64
half_exact = |x| if x.is_odd() {crash "expected ${x.to_str()} to be even"} else x / 2

# Return a point half-way between two points. Crashes if that's not an integer position
mid_coord : (I64,I64), (I64,I64) -> (I64,I64)
mid_coord = |(x1,y1), (x2,y2)| (half_exact(x1 + x2), half_exact(y1 + y2))

# Given points a and b (in order), find c such that b is half-way between a and c
double_coord : (I64,I64), (I64,I64) -> (I64,I64)
double_coord = |(x1,y1), (x2,y2)| (x1 + x2 + x2, y1 + y2 + y2)


# Finds a given point's position using the instructions in an InstructionMap.
find_location : InstructionMap, Str, U64 -> Try((I64,I64),[LocationUnknown,OutOfOptions])
find_location = |imap, target, max_calls| find_location_inner(imap, target, Set.empty(), max_calls)



# Finds a given point's position using the instructions in an InstructionMap.
# This implementation recurses, avoiding depending on something we've used
# in the call stack.
find_location_inner : InstructionMap, Str, Set(Str), U64 -> Try((I64,I64),[LocationUnknown,OutOfOptions])
find_location_inner = |imap, target, call_stack, max_calls| {
    if max_calls == 0 crash "That's enough calls"
    new_call_stack = call_stack.insert(target)
    instructions = imap.get(target) ? |_| LocationUnknown
    var $safe_instructions = instructions.drop_if(|i| i.depends_on_any_of(call_stack))
    while $safe_instructions.len() > 0 {
        instruction_to_try = $safe_instructions.last() |> unwrap
        match find_location_ccc(imap, instruction_to_try, new_call_stack, max_calls-1) {
            Ok(location) => return Ok(location)
            Err(LocationUnknown) => return Err(LocationUnknown)
            Err(OutOfOptions) => {}
        }
        $safe_instructions = $safe_instructions.drop_last(1)
    }
    Err(OutOfOptions)
}


find_location_ccc : InstructionMap, Instruction, Set(Str), U64 -> Try((I64,I64),[LocationUnknown,OutOfOptions])
find_location_ccc = |imap, instruction_to_use, new_call_stack, max_calls| {
    match instruction_to_use {
        Specified({x, y, ..}) => Ok((x,y))
        Relative({dx, dy, source, ..}) => Ok(add_coord( (dx,dy), find_location_inner(imap, source, new_call_stack, max_calls)?))
        Between({a, b, ..}) => Ok(mid_coord(
            find_location_inner(imap, a, new_call_stack, max_calls)?,
            find_location_inner(imap, b, new_call_stack, max_calls)?
        ))
        Beyond({start, half, ..}) => Ok(double_coord(
            find_location_inner(imap, start, new_call_stack, max_calls)?,
            find_location_inner(imap, half, new_call_stack, max_calls)?
        ))
        Equal({other, ..}) => Ok(find_location_inner(imap, other, new_call_stack, max_calls)?)
    }
}


a.DictKey : where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
a.DictValue : where [a.is_eq : a, a -> Bool]

MultiMap(a,b) : Dict(a, List(b))

# Given a MultiMap, this adds a new entry
multi_map_insert : MultiMap(a,b), a, b -> MultiMap(a,b)
        where [a.DictKey, b.DictValue]
multi_map_insert = |mm, k, v| mm.update(k, |vlist_try| match vlist_try {
    Err(Missing) => Ok(List.single(v))
    Ok(vlist) => Ok(vlist.append(v))
})


# Given a list of things, this returns a list of unique unordered pairs of distinct values
unique_unordered_pairs : List(a) -> List((a,a))
unique_unordered_pairs = |xs| {
    var $result = []
    for i in 0..<xs.len() {
        for j in i+1..<xs.len() {
            $result = $result.append((xs.get(i) |> unwrap, xs.get(j) |> unwrap))
        }
    }
    $result
}

expect unique_unordered_pairs([1,2,3]) == [(1,2), (1,3), (2,3)]


enhance_instructions : InstructionMap -> InstructionMap
enhance_instructions = |InstructionMap.(idict)| {
    var $new_dict = idict
    $unique_betweens : List(Instruction)
    var $unique_betweens = []
    for instructions in idict.values() {
        for instruction in instructions {
            match instruction {
                Between({name, a, b}) as between => {
                    $unique_betweens = $unique_betweens.append(between)
                    # a -> name -> b
                    $new_dict = multi_map_insert($new_dict, b,
                        Beyond({name: b, start: a, half: name}))
                    # b -> name -> a
                    $new_dict = multi_map_insert($new_dict, a,
                        Beyond({name: a, start: b, half: name}))
                }
                Relative({name, dx, dy, source}) => {
                    # source -> name
                    $new_dict = multi_map_insert($new_dict, source,
                        Relative({name: source, dx: -dx, dy: -dy, source: name}))
                }
                _ => {}
            }
        }
    }

    set_equal : MultiMap(Str,Instruction), Str, Str -> MultiMap(Str,Instruction)
    set_equal = |mm, a, b| {
        var $result = mm
        $result = multi_map_insert($result, a, Equal({name: a, other: b}))
        $result = multi_map_insert($result, b, Equal({name: b, other: a}))
        $result
    }

    for pair in unique_unordered_pairs($unique_betweens) {
        match pair {
            (Between({name: nm1, a: a1, b: b1}), Between({name: nm2, a: a2, b: b2})) => {
                if a1 == a2 and b1 == b2 {
                    $new_dict = set_equal($new_dict, nm1, nm2)
                } else if a1 == b2 and b1 == a2 {
                    $new_dict = set_equal($new_dict, nm1, nm2)
                } else if a1 == a2 and nm1 == nm2 {
                    $new_dict = set_equal($new_dict, b1, b2)
                } else if b1 == b2 and nm1 == nm2 {
                    $new_dict = set_equal($new_dict, a1, a2)
                }
            }
            _ => crash "Pair of betweens wasn't actually betweens"
        }
    }
    InstructionMap.($new_dict)
}

pprint : MultiMap(Str,Instruction) -> Str
pprint = |mm| {
    mm.to_list()
        .map(|(k,v)| "${k.to_str()}: ".concat(Str.inspect(v)))
        |> (|ss| Str.join_with(ss, "\n"))
}


main! = |_| {
    instructions = read_input(input_str)?
    imap = InstructionMap.from_list(instructions)
#     (shovel_x, shovel_y) = find_location(imap, "SHOVEL")?
#
#     echo!("The answer to part 1 is ")
#     echo!("${shovel_x.to_str()},${shovel_y.to_str()}")
#     echo!("\n\n")

    eimap = enhance_instructions(imap)
    # match eimap {
    #     InstructionMap.(mm) => echo!(pprint(mm))
    # }
    # echo!("\n\n\n")
    (quantum_x, quantum_y) = find_location(eimap, "X", 30)?

    echo!("The answer to part 2 is ")
    echo!("${quantum_x.to_str()},${quantum_y.to_str()}")
    echo!("\n")

	Ok({})
}
