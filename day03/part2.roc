import "input.txt" as input_str : Str


unwrap : Try(a,b) -> a
unwrap = |t| match t {
    Ok(a) => a
    Err(_) => crash "unwrap"
}


Forest := {
    data : List(Bool),
    dim: U64,
}.{
    from_str : Str -> Try(Forest, [InvalidForest])
    from_str = |s| {
        lines = s.drop_last_bytes(1)
            .map_err(|_err| InvalidForest)?
            .split_on("\n")
        dim = List.len(lines)

        data : List(Bool)
        data = lines
            .map_try(|line| {
                if line.count_utf8_bytes() != dim {
                    return Err(InvalidForest)
                }
                Ok(line.to_utf8())
            })
            .map_err(|_err| InvalidForest)?
            .join()
            .map_try(|x| match x {
                '#' => Ok(True)
                '.' => Ok(False)
                _ => Err(InvalidForest)
            })?
        expect(List.len(data) == dim * dim)

        Ok({data, dim})
    }

    ## Returns True if there is a tree at the given y,x position.
    ## ```roc
	## expect Forest.from_str("#.\n.#\n")?.tree_at(0,0) == Ok(True)
	## ``
	tree_at : Forest, U64, U64 -> Try(Bool,[OutOfBounds])
    tree_at = |forest, y, x| {
        if y < forest.dim and x < forest.dim {
            forest.data.get(y * forest.dim + x)
        } else {
            Err(OutOfBounds)
        }
    }

    count_squares : Forest -> U64
    count_squares = |f| {
        dim = f.dim
        var $count = 0
        for y in 0..<dim {
            for x in 0..<dim {
                if f.tree_at(y,x) |> unwrap {
                    a_min = 1
                    a_max = dim - x
                    for a in a_min..<a_max {
                        b_min = 0
                        b_max = U64.min(x + 1, dim - U64.min(dim, y + a))
                        for b in b_min..<b_max {
                            if f.tree_at(y + b, x + a) |> unwrap {
                                if f.tree_at(y + b + a, x + a - b) |> unwrap {
                                    if f.tree_at(y + a, x - b) |> unwrap {
                                        $count = $count + 1
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
        $count
    }
}



main! = |_| {
    forest : Forest
    forest = Forest.from_str(input_str)?

    count : U64
    count = forest.count_squares()

    echo!("The answer is ")
    echo!(count.to_str())
    echo!("\n")

	Ok({})
}
