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
    }
}


read_input : Str -> Try(List(Instruction),[BadInstruction])
read_input = |input| {
    input.trim_end()
        .split_on("\n")
        .map_try(Instruction.from_str)
}

InstructionMap := Dict(Str,Instruction).{
    from_list : List(Instruction) -> InstructionMap
    from_list = |xs| xs
        .map(|x| (x.get_name(), x))
        |> Dict.from_list
        |> (|dic| InstructionMap.(dic))

    get : InstructionMap, Str -> Try(Instruction,[LocationUnknown])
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
# This implementation simply recurses, without even using memoization.
find_location : InstructionMap, Str -> Try((I64,I64),[LocationUnknown])
find_location = |imap, target| {
    match imap.get(target) ? |_| LocationUnknown {
        Specified({x, y, ..}) => Ok((x,y))
        Relative({dx, dy, source, ..}) => Ok(add_coord( (dx,dy), find_location(imap, source)?))
        Between({a, b, ..}) => Ok(mid_coord( find_location(imap,a)?, find_location(imap,b)? ))
        Beyond({start, half, ..}) => Ok(double_coord( find_location(imap,start)?, find_location(imap,half)? ))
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


enhance_instructions : InstructionMap -> InstructionMap
enhance_instructions = |InstructionMap.(idict)| {
    var $new_dict = idict
    for instruction in idict.values() {
        match instruction {
            Between({name, a, b}) => {
                # a -> name -> b
                $new_dict = $new_dict.insert(b, Beyond({name: b, start: a, half: name}))
                # b -> name -> a
                $new_dict = $new_dict.insert(a, Beyond({name: a, start: b, half: name}))
            }
            _ => {}
        }
    }
    InstructionMap.($new_dict)
}


main! = |_| {
    instructions = read_input(input_str)?
    imap = InstructionMap.from_list(instructions)
    (shovel_x, shovel_y) = find_location(imap, "SHOVEL")?

    echo!("The answer to part 1 is ")
    echo!("${shovel_x.to_str()},${shovel_y.to_str()}")
    echo!("\n\n")

    eimap = enhance_instructions(imap)
    (quantum_x, quantum_y) = find_location(eimap, "X")?

    echo!("The answer to part 2 is ")
    echo!("${quantum_x.to_str()},${quantum_y.to_str()}")
    echo!("\n")

	Ok({})
}
