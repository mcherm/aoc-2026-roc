import "input.txt" as input_str : Str

main! = |_| {
    counts : Dict(U32,U32)
    counts = input_str
        .split_on("\n")
        .map(|x| U32.from_str(x).ok_or(0))
        .fold(Dict.empty(), |count_acc, item| {
            count_acc.update(item, |i| match i {
                Ok(old_count) => Ok(old_count + 1)
                Err(Missing) => Ok(1)
            })
        })
    echo!(counts.get(784)?.to_str())
    echo!("\n")


    get_key : (U32,U32) -> U32
    get_key = |x| x.0

    get_val : (U32,U32) -> U32
    get_val = |x| x.1


    result = counts.iter()
        |> List.from_iter
        .sort_by_reversed(get_val)
        .iter()
        .take_first(3)
        .map(get_key)
        .product()?

    echo!("The product is ")
    echo!(result.to_str())
    echo!(".\n")

	Ok({})
}
