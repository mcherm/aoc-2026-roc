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
            return Rat.from_int(0) # ALL zeros are "0/1", never any other denominator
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

    as_integer : Rat -> Try(I64,[NonIntegerResult])
    as_integer = |Rat.(a,b)| if b == 1 Ok(a) else Err(NonIntegerResult)

    to_str : Rat -> Str
    to_str = |Rat.(a,b)| {
        if b == 1 {
            a.to_str()
        } else {
            "${a.to_str()}/${b.to_str()}"
        }
    }

    to_inspect : Rat -> Str
    to_inspect = |rat| rat.to_str()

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
expect 3.Rat.to_str() == "3"
expect (3.Rat / 5.Rat).to_str() == "3/5"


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

    ##
    from_const_and_terms : Rat, Dict(Str,Rat) -> LinearExpression
    from_const_and_terms = |const, terms|  LinearExpression.{const, terms}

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

    to_inspect : LinearExpression -> Str
    to_inspect = |LinearExpression.{const, terms}| {
        if terms.is_empty() {
            const.to_inspect()
        } else {
            terms_text = terms.iter()
                .map(|(variable,coef)| "${variable}*${coef.to_inspect()}")
                .collect()
                |> Str.join_with("+")
            "${const.to_inspect()}+${terms_text}"
        }
    }

    plus : LinearExpression, LinearExpression -> LinearExpression
    plus = |LinearExpression.{const: c1, terms: t1}, LinearExpression.{const: c2, terms: t2}| {
        c3 = c1 + c2
        var $t3 = t1
        for (v,t2_coef) in t2.iter() {
            $t3 = $t3.update(v, |t1_coef_wrap| {
                match t1_coef_wrap {
                    Ok(t1_coef) => {
                        # this variable is in t1 and t2
                        coef_sum = t1_coef + t2_coef # add the coefficients
                        if coef_sum == 0 {
                            Err(Missing) # Remove the field
                        } else {
                            Ok(coef_sum) # Set it to the sum
                        }
                    }
                    Err(Missing) => {
                        # this variable is in t2 and not t1
                        Ok(t2_coef) # use t2's coefficient
                    }
                }
            })
        }
        LinearExpression.from_const_and_terms(c3, $t3)
    }

    # Multiply all coefficients in an expression by the given rational number
    scale_by : LinearExpression, Rat -> LinearExpression
    scale_by = |LinearExpression.{const, terms}, multiplier| {
        new_const = const * multiplier
        new_terms = terms.map(|_variable, coef| coef * multiplier)
        LinearExpression.from_const_and_terms(new_const, new_terms)
    }

    # Given a variable and a LinearExpression for it, substitute that expr into THIS
    # LinearExpression everywhere that variable appears, and return the result
    substitute_var : LinearExpression, Str, LinearExpression -> LinearExpression
    substitute_var = |base_expr, variable, subst_expr| {
        # first check... maybe it's not even in there!
        if !base_expr.get_terms().contains(variable) {
            return base_expr
        }

        # multiply subst_expr by enough to replace the variable
        base_factor = base_expr.get_terms().get(variable) |> unwrap
        scaled_subst_expr = subst_expr.scale_by(base_factor)

        # create the value that will cancel out the variable
        canceling_expr = LinearExpression.from_const_and_terms(0, Dict.single(variable, base_factor * -1))

        # add it together
        base_expr + canceling_expr + scaled_subst_expr
    }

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
expect lit_exp("3").to_inspect() == "3"
expect lit_exp("3+X*2").to_inspect() == "3+X*2"
expect lit_exp("3+X*2+Y*6").to_inspect() == "3+X*2+Y*6"
expect lit_exp("3") + lit_exp("4") == lit_exp("7")
expect lit_exp("0+X*1") + lit_exp("9+Y*3") == lit_exp("9+X*1+Y*3")
expect lit_exp("3+X*2+Y*6").scale_by(4) == lit_exp("12+X*8+Y*24")

expect lit_exp("2+Z*5").substitute_var("X", lit_exp("2+Y*3")) == lit_exp("2+Z*5")
expect lit_exp("2+X*1").substitute_var("X", lit_exp("2+Y*3")) == lit_exp("4+Y*3")
expect lit_exp("2+X*2+Y*1").substitute_var("X", lit_exp("2+Y*3")) == lit_exp("6+Y*7")



# Give an expression where we know `expression == 0`, and a varible that
# appears (with non-zero coefficient) in the expression, this returns
# an expression such that `variable == new_expression` is true.
isolate_variable : LinearExpression, Str -> LinearExpression
isolate_variable = |LinearExpression.{const, terms}, variable| {
    if !terms.contains(variable) {
        crash "isolate_variable() invoked on an equation without that variable"
    }
    scale : Rat
    scale = terms.get(variable) |> unwrap * -1
    new_terms : Dict(Str,Rat)
    new_terms = terms.iter()
        .drop_if(|(v,_)| v == variable)
        .map(|(v,coef)| (v, coef / scale))
        .collect()
    new_const = const / scale
    LinearExpression.from_const_and_terms(new_const, new_terms)
}

expect isolate_variable(lit_exp("8+X*2"), "X") == lit_exp("-4")
expect isolate_variable(lit_exp("-24+X*3+Y*12"), "X") == lit_exp("8+Y*-4")
expect isolate_variable(lit_exp("-24+X*12+Y*4"), "Y") == lit_exp("6+X*-3")


# This is a dict mapping variables to an expression we know that variable is
# equal to. It maintains the invariant that no expression contains any
# variable that is a key in the Dict
SolvedVariables := Dict(Str,LinearExpression).{
    # Return an empty set of SolvedVariables
    empty : () -> SolvedVariables
    empty = || SolvedVariables.(Dict.empty())

    # Iterate the (variable, expression) pairs in the SolvedVariables
    iter : SolvedVariables -> Iter((Str, LinearExpression))
    iter = |SolvedVariables.(dict)| dict.iter()

    # Given a SolvedVariables and a variable name NOT already solved for and
    # an expression for the variable (that doesn't contain the variable itself),
    # this returns a new SolvedVariables in which the value has been substituted
    # everywhere it appears
    substitute_var : SolvedVariables, Str, LinearExpression -> SolvedVariables
    substitute_var = |SolvedVariables.(current_dict), variable, expr_for_variable| {
        new_dict : Dict(Str, LinearExpression)
        new_dict = current_dict.map(|known_var, prev_expr| {
            if known_var == variable {
                crash "substituting in a variable already defined"
            }
            prev_expr.substitute_var(variable, expr_for_variable)
        })
        SolvedVariables.(new_dict)
    }

    # Inserts a new variable to expression mapping. It must be the case that the
    # variable is a new one, not in the SolvedVariables and the LinearExpression
    # doesn't contain any of the variables already solved.
    insert_new : SolvedVariables, Str, LinearExpression -> SolvedVariables
    insert_new = |SolvedVariables.(current_dict), variable, expr| {
        SolvedVariables.(current_dict.insert(variable, expr))
    }

    # Get the expression for a given solved variable
    get_expr : SolvedVariables, Str -> Try(LinearExpression,[KeyNotFound])
    get_expr = |SolvedVariables.(dict), variable| dict.get(variable)

    # Attempt to get the solved value (as a Rat), returning Err(InsufficientInfo)
    # if it hasn't been fully determined.
    get_value : SolvedVariables, Str -> Try(Rat,[InsufficientInfo])
    get_value = |solved, variable| {
        expr = solved.get_expr(variable) ? |KeyNotFound| InsufficientInfo
        if expr.is_const() {
            Ok(expr.get_const())
        } else {
            Err(InsufficientInfo)
        }
    }

}

# Given the current solved variables and a LinearExpression which is guaranteed
# to have at least one variable, thisp icks a variable in the LinearExpression
# to be isolated.
select_variable_to_isolate : SolvedVariables, LinearExpression -> Str
select_variable_to_isolate = |_solved, expr| {
    # NOTE: There might be ways to get it to converge a little quicker by careful
    # selection of which variable to isolate, but I don't think that opitmization
    # is needed, so for now we'll just take the "first" one.
    var $term_iter = expr.get_terms().iter()
    while True {
        match $term_iter.next() {
            Done => crash "select_variable_to_isolate was passed a LinearExpression no terms"
            One({item, ..}) => return item.0
            Skip({rest}) => {
                $term_iter = rest
            }
        }
    }
}

expect select_variable_to_isolate(SolvedVariables.empty(), lit_exp("0+X*1+Y*1")) == "X"
expect select_variable_to_isolate(SolvedVariables.empty(), lit_exp("0+Y*1+X*1")) == "Y"



# Given a collection of SolvedVariables and an expression that MIGHT contain some
# of the variables that have been solved, this substitutes in, returning an
# expression that does not contain any of the solved variables.
substitute_all : SolvedVariables, LinearExpression -> LinearExpression
substitute_all = |solved, expr| {
    var $result = expr
    for (variable, subst_expr) in solved.iter() {
        $result = $result.substitute_var(variable, subst_expr)
    }
    $result
}

# An inner helper for solve()
solve_system_step : SolvedVariables, LinearExpression -> Try(SolvedVariables,[Inconsistent])
solve_system_step = |solved, expr| {
    # clean_expr = substitute_known_pivots(expr)
    clean_expr = substitute_all(solved, expr)

    # check for having no variables
    if clean_expr.get_terms().is_empty() {
        if clean_expr.get_const() == 0 {
            # the equation was degenerate but consistent. Adds no new info
            return Ok(solved)
        } else {
            # the equation is inconsistent!
            return Err(Inconsistent)
        }
    }

    # pick what to eliminate
    var_to_solve_for = select_variable_to_isolate(solved, clean_expr)

    # isolate the one we are solving for
    expr_for_solved_var = isolate_variable(clean_expr, var_to_solve_for)

    # Substitute in for all existing solved expressions
    new_solved = solved.substitute_var(var_to_solve_for, expr_for_solved_var)

    # Include our new expression
    final_solved = new_solved.insert_new(var_to_solve_for, expr_for_solved_var)

    Ok(final_solved)
}


# Passed a list of LinearExpressions, this either discovers that they are
# inconsistent and returns Err(Inconsistent), or it solves them as best it
# can and returns a SolvedVariables.
solve_system : List(LinearExpression) -> Try(SolvedVariables,[Inconsistent])
solve_system = |equations| {
    $solved_variables : SolvedVariables
    var $solved_variables = SolvedVariables.empty()

    for equation in equations {
        $solved_variables = solve_system_step($solved_variables, equation)?
    }

    Ok($solved_variables)
}

expect solve_system([lit_exp("-5+X*1")]) |> unwrap
    .get_value("X") |> unwrap == 5
expect solve_system([lit_exp("-6+X*1"), lit_exp("0+Y*2+X*-1")]) |> unwrap
    .get_value("Y") |> unwrap == 3
expect solve_system([lit_exp("-3+A*1"), lit_exp("2+A*1+B*-1")]) |> unwrap
    .get_value("B") |> unwrap == 5
expect solve_system([lit_exp("-1+B*1+A*-1"), lit_exp("-7+C*1")]) |> unwrap
    .get_value("C") |> unwrap == 7
expect solve_system([lit_exp("1+B*1+A*-1")]) |> unwrap
    .get_value("A") == Err(InsufficientInfo)
expect solve_system([lit_exp("-7+A*3+B*2"), lit_exp("-7+A*-3+B*-3")]) |> unwrap
    .get_value("B") |> unwrap == -14


convert_instructions_to_equations : List(Instruction) -> (List(LinearExpression),List(LinearExpression))
convert_instructions_to_equations = |instructions| {
    $x_exprs : List(LinearExpression)
    var $x_exprs = []
    $y_exprs : List(LinearExpression)
    var $y_exprs = []

    for instruction in instructions {
        match instruction {
            Specified({name, x, y}) => {
                x_rat = Rat.from_int(x)
                y_rat = Rat.from_int(y)
                x_expr = LinearExpression.from_const_and_terms(x_rat, Dict.single(name, -1))
                y_expr = LinearExpression.from_const_and_terms(y_rat, Dict.single(name, -1))
                $x_exprs = $x_exprs.append(x_expr)
                $y_exprs = $y_exprs.append(y_expr)
            }
            Relative({name, dx, dy, source}) => {
                dx_rat = Rat.from_int(dx)
                dy_rat = Rat.from_int(dy)
                x_expr = LinearExpression.from_const_and_terms(
                    dx_rat, Dict.from_list([(source, 1), (name, -1)]))
                y_expr = LinearExpression.from_const_and_terms(
                    dy_rat, Dict.from_list([(source, 1), (name, -1)]))
                $x_exprs = $x_exprs.append(x_expr)
                $y_exprs = $y_exprs.append(y_expr)
            }
            Between({name, a, b}) => {
                x_expr = LinearExpression.from_const_and_terms(
                    0, Dict.from_list([(a,1), (b,1), (name,-2)]))
                y_expr = LinearExpression.from_const_and_terms(
                    0, Dict.from_list([(a,1), (b,1), (name,-2)]))
                $x_exprs = $x_exprs.append(x_expr)
                $y_exprs = $y_exprs.append(y_expr)
            }
        }
    }

    ($x_exprs, $y_exprs)
}

solve_using_equations : List(Instruction), Str -> Try((I64,I64),[Inconsistent,NonIntegerResult,InsufficientInfo])
solve_using_equations = |instructions, target| {
    (x_exprs, y_exprs) = convert_instructions_to_equations(instructions)

    x_solve = solve_system(x_exprs)?
    y_solve = solve_system(y_exprs)?

    x_int = x_solve.get_value(target)?.as_integer()?
    y_int = y_solve.get_value(target)?.as_integer()?

    Ok((x_int, y_int))
}





main! = |_| {
    instructions = read_input(input_str)?

    (x,y) = solve_using_equations(instructions, "X")?

    echo!("The answer is ")
    echo!("${x.to_str()},${y.to_str()}")
    echo!("\n")

	Ok({})
}
