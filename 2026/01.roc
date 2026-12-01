
import "inputs/01.txt" as puzzle_input : Str

example : Str
example =
	\\57
	\\57
	\\55
	\\57
	\\76
	\\78
	\\57
	\\45
	\\43
	\\78
	\\43
	\\76
	\\43
	\\78
	\\57
	\\45
	\\57
	\\76
	\\43
	\\43
	\\76
	\\

expect part1(example) == 186276
expect part2(example) == 193050

lines : Str -> List(Str)
lines = |input| input.split_on("\n").keep_if(|e| e != "")

id_counts = |input| {
	ids = lines(input).map(|l| I64.from_str(l) ?? crash "Invalid number")
	ids.fold(
		Dict.with_capacity(ids.len()),
		|dict, id| dict.update(
			id,
			|possible_value| match possible_value {
				Ok(value) => Ok(value + 1)
				Err(Missing) => Ok(1)
			},
		),
	)
}

part1 : _ -> I64
part1 = |input| {
	id_counts(input).to_list()
		.sort_by(|(_, count)| count)
		.take_last(3)
		.fold(1, |accu, (id, _)| accu * id)
}

part2 = |input| {
	id_counts(input).to_list()
		.sort_by(|(_, count)| count)
		.take_first(3)
		.fold(1, |accu, (id, _)| accu * id)
}

res1 = part1(puzzle_input)

res2 = part2(puzzle_input)

main! = |_args| {
	# comptine
	echo!("Part1 ${res1.to_str()}\n")
	echo!("Part2 ${res2.to_str()}\n")
	# runtime
	echo!("Part1 ${part1(puzzle_input).to_str()}\n")
	echo!("Part2 ${part2(puzzle_input).to_str()}\n")
	Ok({})
}
