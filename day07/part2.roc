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
].{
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


# Finds a given point's position using the instructions in an InstructionMap.
# This implementation simply recurses, without even using memoization.
find_location : InstructionMap, Str -> Try((I64,I64),[LocationUnknown,CodeNotDone])
find_location = |imap, target| {
    match imap.get(target) ? |_| LocationUnknown {
        Specified({x, y, ..}) => Ok((x,y))
        Relative({dx, dy, source, ..}) => Ok(add_coord( (dx,dy), find_location(imap, source)?))
        Between({a, b, ..}) => Ok(mid_coord( find_location(imap,a)?, find_location(imap,b)? ))
    }
}

temp_func : Instruction -> Try((Str, List(Instruction)),[WrongKind])
temp_func = |ins| match ins {
    Between(_) => Ok((ins.get_name(), [ins]))
    _ => Err(WrongKind)
}


EnhancedInstructionMap := {imap: InstructionMap, rev_links: Dict(Str, List(Instruction))}.{
    new : InstructionMap -> EnhancedInstructionMap
    new = |InstructionMap.(idict) as imap| {
        $rev_links : Dict(Str,List(Instruction))
        var $rev_links = Dict.empty()
        for instruction in idict.values() {
            match instruction {
                Between(_) => {
                    $rev_links = $rev_links.update(
                        instruction.get_name(),
                        |lookup| match lookup {
                            Err(Missing) => Ok(List.single(instruction))
                            Ok(old_list) => Ok(old_list.append(instruction))
                        }
                    )
                }
                _ => {}
            }
        }
        EnhancedInstructionMap.{imap, rev_links: $rev_links}
    }
}

main! = |_| {
    instructions = read_input(input_str)?
    imap = InstructionMap.from_list(instructions)
    (shovel_x, shovel_y) = find_location(imap, "SHOVEL")?

    echo!("The answer to part 1 is ")
    echo!("${shovel_x.to_str()},${shovel_y.to_str()}")
    echo!("\n\n")

    eimap = EnhancedInstructionMap.new(imap)
    dbg(eimap.rev_links)

    echo!("The answer to part 2 is ")
    echo!("???")
    echo!("\n")

	Ok({})
}
