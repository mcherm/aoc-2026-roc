import "input.txt" as input_str : Str

main! = |_| {
    counts : Dict(U32,U32)
    counts = input_str
        .split_on("\n")
        .keep_oks(U32.from_str)
        .fold(Dict.empty(), |count_acc, item| {
            count_acc.update(item, |i| match i {
                Ok(old_count) => Ok(old_count + 1)
                Err(Missing) => Ok(1)
            })
        })

    result = counts.iter()
        |> List.from_iter
        .sort_by_reversed(|x| x.1)
        .iter()
        .take_first(3)
        .map(|x| x.0)
        .product()?

    echo!("The product is ")
    echo!(result.to_str())
    echo!(".\n")

	Ok({})
}
