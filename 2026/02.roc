
import "inputs/02.txt" as puzzle_input : Str

expect part1("obbvb") == 16
expect part1("roygbv") == 11
expect part1("vbgyor") == 30
expect part1("vvvvvv") == 35

expect part2("rybryb") == 32
expect part2("vrvbvg") == 33
expect part2("roygbvroygbvroygbv") == 103

Waypoint := [Red, Orange, Yellow, Green, Blue, Violet].{
	from_str : _ -> Waypoint
	from_str = |char| match char {
		'r' => Red
		'o' => Orange
		'y' => Yellow
		'g' => Green
		'b' => Blue
		'v' => Violet
		_ => crash "Invalid waypoint character ${char.to_str()}"
	}
	to_value : Waypoint -> I8
	to_value = |wp| match wp {
		Red => 0
		Orange => 1
		Yellow => 2
		Green => 3
		Blue => 4
		Violet => 5
	}
	distance : Waypoint, Waypoint -> I8
	distance = |a, b| {
		match b.to_value() - a.to_value() {
			positive if positive > 0 => positive
			0 => 6
			negative if negative < 0 => negative + 6
			err => crash "impossible delta ${err.to_str()}"
		}
	}
}

parse : Str -> _
parse = |input| input.trim().iter_utf8().map(Waypoint.from_str)

sum_waypoints = |waypoints| waypoints.fold(
	{ cur_pos: Waypoint.Red, sum: 0.I64 },
	|state, next| {
		dist = state.cur_pos.distance(next)
		{
			cur_pos: next,
			sum: state.sum + dist.to_i64(),
		}
	},
).sum

part1 = |input| parse(input) |> sum_waypoints

part2 = |input| parse(input).collect()
	|> List.sort_with(
		|a, b| match (a, b) {
			(Red, _) => Before # start with read
			(_, Red) => After # start with read
			(aa, bb) if aa.to_value() > bb.to_value() => Before
			(aa, bb) if aa.to_value() == bb.to_value() => Same
			(aa, bb) if aa.to_value() < bb.to_value() => After
			(aa, bb) => crash "unhandled pattern (${aa.to_value().to_str()},${bb.to_value().to_str()})"
		},
	)
	|> sum_waypoints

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
