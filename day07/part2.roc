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
    get = |InstructionMap.(dict), key| dict.get(key).map_err(|_| LocationUnknown)
}


# Find the greatest common divisor of two integers. (Always returns a non-negative number.)
# If one integer is 0, it returns 0.
gcd : I64, I64 -> I64
gcd = |a,b| {
    aa = I64.abs(a)
    bb = I64.abs(b)
    var $x = I64.max(aa, bb)
    var $y = I64.min(aa, bb)
    if $y == 0 {
        return 0
    }
    while $y > 0 {
        r = $x % $y
        $x = $y
        $y = r
    }
    $x
}

expect gcd(15, 10) == 5
expect gcd(10, 5) == 5
expect gcd(9, 3) == 3
expect gcd(-15, 10) == 5
expect gcd(15, -10) == 5
expect gcd(-15, 10) == 5
expect gcd(15, 15) == 15
expect gcd(15, 1) == 1
expect gcd(1, 15) == 1
expect gcd(12, 12) == 12
expect gcd(1, 8) == 1
expect gcd(6, 0) == 0
expect gcd(0, 0) == 0


Rat := (I64,I64).{
    is_eq : _

    from_int : I64 -> Rat
    from_int = |x| Rat.(x,1)

    from_numeral : Numeral -> Try(Rat, [InvalidNumeral(Str)])
    from_numeral = |numeral| Ok(Rat.from_int(I64.from_numeral(numeral)?))

    # Construct a Rat from numerator, denominator by reducing to least terms
    # and crashing of denominator == 0.
    reduce : I64, I64 -> Rat
    reduce = |numer, denom| {
        if denom == 0 {
            crash "Division by zero in Rat number"
        }
        if numer == 0 {
            return Rat.from_int(0)
        }
        g = gcd(numer, denom)
        sgn = if denom < 0 -1 else 1
        Rat.(((sgn * numer) // g, (sgn * denom) // g))
    }

    plus : Rat, Rat -> Rat
    plus = |Rat.(a,b), Rat.(c,d)| Rat.reduce(a * d + b * c, b * d)

    minus : Rat, Rat -> Rat
    minus = |Rat.(a,b), Rat.(c,d)| Rat.reduce(a * d - b * c, b * d)

    times : Rat, Rat -> Rat
    times = |Rat.(a,b), Rat.(c,d)| Rat.reduce(a * c, b * d)

    div_by : Rat, Rat -> Rat
    div_by = |Rat.(a,b), Rat.(c,d)| Rat.reduce(a * d, b * c)

    is_integer : Rat -> Bool
    is_integer = |Rat.(_,b)| b == 1

    to_str : Rat -> Str
    to_str = |Rat.(a,b)| "${a.to_str()}/${b.to_str()}"
}

expect Rat.from_int(3) == Rat.(3,1)
expect 3.Rat == Rat.(3,1)
expect 3.Rat == 3
expect Rat.reduce(8,4) == Rat.(2, 1)
expect Rat.(2,3) + Rat.(5,7) == Rat.(29,21)
expect Rat.(-2,3) + Rat.(-5,7) == Rat.(-29,21)
expect 6.Rat + -6.Rat == 0.Rat
expect 3.Rat * 4.Rat == 12.Rat
expect Rat.(4,3) * Rat.(3,2) == 2
expect Rat.(2,3) - Rat.(5,7) == Rat.(-1,21)
expect 5.Rat - 5.Rat == 0.Rat
expect 12.Rat / 3.Rat == 4.Rat
expect 12.Rat / 15.Rat == Rat.(4,5)
expect 3.Rat.is_integer()
expect !(Rat.(3,2).is_integer())


# Return true if the string is all ASCII caps; false if not
all_caps : Str -> Bool
all_caps = |s| {
    chars : List(U8)
    chars = s.iter_utf8().collect()
    List.all(chars, |ch| ch >= 'A' and ch <= 'Z')
}


# A SparseEquation represents an equation of the form `a*v1 + b*v2 + ... + c == 0`,
# where v1, v2, ... are variables and a, b, c are Rat constants. It is optimized
# for the case where there are a LOT of possible variables, but only a few that
# are not multiplied by zero. So we store the constant and a dict of variables
# that AREN'T zero.
SparseEquation := {map: Dict(Str,Rat), const: Rat}.{
    is_eq : _

    parse_term : Str -> Try((Str,Rat),[EquationSyntax])
    parse_term = |s| match s {
        "${variable}*${coef}" => {
            if !all_caps(variable) {
                return Err(EquationSyntax)
            }
            coefficient : Rat
            coefficient = match I64.from_str(coef) {
                Ok(x) => Rat.from_int(x)
                Err(BadNumStr) => return Err(EquationSyntax)
            }
            Ok((variable, coefficient))
        }
        _ => Err(EquationSyntax)
    }

    # Read equation arguments in a format that looks like this: "X*3+Y*2"
    # Variable names must be all-caps ascii
    parse_args : Str -> Try(Dict(Str,Rat),[EquationSyntax])
    parse_args = |s| {
        if s.is_empty() {
            return Ok(Dict.empty())
        }
        Ok(s.split_on("+")
            .map_try(SparseEquation.parse_term)?
            |> Dict.from_list)
    }

    # Read equations in a format that looks like this: "X*3+Y*2=6"
    parse : Str -> Try(SparseEquation,[EquationSyntax])
    parse = |s| match s {
        "${args}=${c}" => {
            map = SparseEquation.parse_args(args)?
            const = Rat.from_int(-1 * I64.from_str(c).map_err(|_| EquationSyntax)?)
            Ok(SparseEquation.{map, const})
        }
        _ => {
            dbg("in parse NO MATCH for '${s}'")
            Err(EquationSyntax)
        }
    }
}

expect SparseEquation.parse("=3") == Ok(SparseEquation.{map: Dict.empty(), const: -3})
expect SparseEquation.parse("X*2=3") ==
    Ok(SparseEquation.{map: Dict.from_list([("X",2)]), const: -3})
expect SparseEquation.parse("X*2+Y*3=-7") ==
    Ok(SparseEquation.{map: Dict.from_list([("X",2),("Y",3)]), const: 7})
expect SparseEquation.parse("XY*1=0") ==
    Ok(SparseEquation.{map: Dict.from_list([("XY",1)]), const: 0})



solve : List(SparseEquation), Str -> Try(Rat, [Inconsistent])
solve = |in_equations, target| {
    var $equations = in_equations
    _do_not_use = $equations
    $known_values : Dict(Str,Rat)
    var $known_values = Dict.empty()

    while !$known_values.contains(target) {

    }

    Ok($known_values.get(target) |> unwrap)
}



main! = |_| {


#     instructions = read_input(input_str)?
#     _imap = InstructionMap.from_list(instructions)
#
#     echo!("The answer is ")
#     echo!("UNKNOWN")
#     echo!("\n")

	Ok({})
}
