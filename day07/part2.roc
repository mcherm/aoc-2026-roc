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

    # Construct a Rat from a string, fractions not supported (for now), just integers
    from_str : Str -> Try(Rat,[BadNumStr])
    from_str = |s| Ok(Rat.from_int(I64.from_str(s)?))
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
expect Rat.from_str("3") == Ok(3)


# Return true if the string is all ASCII caps; false if not
all_caps : Str -> Bool
all_caps = |s| {
    chars : List(U8)
    chars = s.iter_utf8().collect()
    List.all(chars, |ch| ch >= 'A' and ch <= 'Z')
}


# A LinearExpression represents an expression of the form `c+a*v1 + b*v2 + ...`,
# where v1, v2, ... are variables and c, a, b are Rat constants. It is optimized
# for the case where there are a LOT of possible variables, but only a few that
# are not multiplied by zero. So we store the constant and a dict of variables
# that AREN'T zero.
LinearExpression := {const: Rat, terms: Dict(Str,Rat)}.{
    is_eq : _

    get_terms : LinearExpression -> Dict(Str,Rat)
    get_terms = |LinearExpression.{terms, ..}| terms

    get_const : LinearExpression -> Rat
    get_const = |LinearExpression.{const, ..}| const

    # Returns whether this is a constant with no terms
    is_const : LinearExpression -> Bool
    is_const = |LinearExpression.{terms, ..}| terms.is_empty()

    # parse a single term (eg: "XY*3")
    parse_term : Str -> Try((Str,Rat),[ExpressionSyntax])
    parse_term = |s| match s {
        "${variable}*${coef}" => {
            if !all_caps(variable) {
                return Err(ExpressionSyntax)
            }
            coefficient : Rat
            coefficient = match I64.from_str(coef) {
                Ok(x) => Rat.from_int(x)
                Err(BadNumStr) => return Err(ExpressionSyntax)
            }
            Ok((variable, coefficient))
        }
        _ => Err(ExpressionSyntax)
    }

    # Read equation terms in a format that looks like this: "X*3+Y*2"
    # Variable names must be all-caps ascii
    parse_terms : Str -> Try(Dict(Str,Rat),[ExpressionSyntax])
    parse_terms = |s| {
        if s.is_empty() {
            return Ok(Dict.empty())
        }
        Ok(s.split_on("+")
            .map_try(LinearExpression.parse_term)?
            |> Dict.from_list)
    }

    # Read equations in a format that looks like this: "6+X*3+Y*2"
    parse : Str -> Try(LinearExpression,[ExpressionSyntax])
    parse = |s| {
        if s.is_empty() {
            return Ok(LinearExpression.{const:0, terms:Dict.empty()})
        }
        match s.split_first("+") {
            Ok({before, after}) => Ok(LinearExpression.{
                const: Rat.from_str(before).map_err(|_| ExpressionSyntax)?,
                terms: LinearExpression.parse_terms(after)?
            })
            Err(NotFound) => {
                # for now we're requiring the constant be present
                Ok(LinearExpression.{
                    const: Rat.from_str(s).map_err(|_| ExpressionSyntax)?,
                    terms: Dict.empty()
                })
            }
        }
    }

    # This is like parse(), except it unwraps; it is intended for processing
    # literals in the code
    literal : Str -> LinearExpression
    literal = |s| LinearExpression.parse(s) |> unwrap
}


lit_exp = |s| LinearExpression.literal(s)

expect lit_exp("3") ==
    LinearExpression.{const: 3, terms: Dict.empty()}
expect lit_exp("3+X*2") ==
    LinearExpression.{const: 3, terms: Dict.from_list([("X",2)])}
expect lit_exp("-7+X*2+Y*3") ==
    LinearExpression.{const: -7, terms: Dict.from_list([("X",2),("Y",3)])}
expect lit_exp("0+XY*1") ==
    LinearExpression.{const: 0, terms: Dict.from_list([("XY",1)])}
expect lit_exp("3").is_const() == True
expect lit_exp("3+X*2").is_const() == False


#TODO: Do this next
# # Give an expression where we know `expression == 0`, and a varible that
# # appears (with non-zero coefficient) in the expression, this returns
# # an expression such that `variable == new_expression` is true.
# solve_equation : LinearExpression, Str -> LinearExpression


# This is a dict mapping variables to an expression we know that variable is
# equal to. It maintains the invariant that no expression contains any
# variable that is a key in the Dict
SolvedVariables : Dict(Str,LinearExpression)

# An inner helper for solve()
solve_step : SolvedVariables, LinearExpression -> Try(SolvedVariables,[Inconsistent])
solve_step = |solved, orig_eq| {
    # clean_eq = substitute_known_pivots(orig_eq)
    clean_eq = orig_eq # FIXME: Need substiute logic here

    # check for having no variables
    if clean_eq.get_terms().is_empty() {
        if clean_eq.get_const() == 0 {
            # the equation was degenerate but consistent. Adds no new info
            return Ok(solved)
        } else {
            # the equation is inconsistent!
            return Err(Inconsistent)
        }
    }

    # pick a pivot
    pivot = "X" # FIXME: What?
    # solve for the pivot
    expr_for_pivot = LinearExpression.parse("5") |> unwrap
    # restore the invariant

    new_solved = solved.insert(pivot, expr_for_pivot)

    Ok(new_solved)
}


solve : List(LinearExpression), Str -> Try(Rat, [InsufficientInfo,Inconsistent])
solve = |equations, target| {
    $solved_variables : SolvedVariables
    var $solved_variables = Dict.empty()

    for equation in equations {
        $solved_variables = solve_step($solved_variables, equation)?
        dbg("$solved_variables =", $solved_variables) # FIXME: Remove
    }

    match $solved_variables.get(target) {
        Ok(expr) => {
            if expr.is_const() {
                Ok(expr.get_const())
            } else {
                Err(InsufficientInfo)
            }
        }
        Err(KeyNotFound) => Err(InsufficientInfo)
    }
}


expect solve([lit_exp("-5+X*1")],"X") == Ok(5)


main! = |_| {

    dbg("solve =", solve([lit_exp("-5+X*1")],"X")?)

#     instructions = read_input(input_str)?
#     _imap = InstructionMap.from_list(instructions)
#
#     echo!("The answer is ")
#     echo!("UNKNOWN")
#     echo!("\n")

	Ok({})
}
