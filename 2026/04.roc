
import "inputs/04.txt" as puzzle_input : Str

example : Str
example =
	\\rgbrgbrgbr
	\\?rv
	\\o??v???y
	\\??bg?v??
	\\??b?????
	\\???
	\\

expect part1(example) == 16

expect line_instr("rgbrgbrgbr") == 3
expect line_instr("?rv") == 2
expect line_instr("o??v???y") == 5
expect line_instr("??bg?v??") == 4
expect line_instr("??b?????") == 1
expect line_instr("???") == 1
expect line_instr("??vo") == 2

example2 =
	\\rro??
	\\?g
	\\?g???
	\\??r?????
	\\??g?
	\\??
	\\yy?v?o
	\\???v
	\\b?g??
	\\?y??v?or
	\\????r?o
	\\??
	\\?????
	\\?r??v?r
	\\

expect part2(example2) == 16

match_instr : _, _ -> Bool
match_instr = |sug, barcode_expect|
	{
		var $sug_rep = sug
		for (idx, color) in barcode_expect.iter().with_index() {
			check_char = $sug_rep.get(idx % $sug_rep.len()) ?? NoMatch
			if (color == check_char) {}
			else if (color == DontCare) {}
			else if check_char == DontCare {
				$sug_rep = $sug_rep
					.replace(idx % $sug_rep.len(), color)
					.ok_or({ list: sug, prev: DontCare }).list
			}
			else {
				return False
			}
		}
		True
	}

line_instr = |line| {
	barcode : List(_)
	barcode = line.iter_utf8().map(
		|char| match char {
			'r' => Red
			'o' => Orange
			'y' => Yellow
			'g' => Green
			'b' => Blue
			'v' => Violet
			'?' => DontCare
			_ => crash "Invalid char ${char.to_str()}"
		},
	)
		|> List.from_iter

	var $inst = []
	for required_inst in barcode {
		$inst = $inst.append(required_inst)
		found = match_instr($inst, barcode)
		if (found) return $inst.len()
	}
	0
}

part1 = |input|
	input.trim().split_on("\n")
		.map(|line| line_instr(line))
		.sum()

part2 : Str -> U64
part2 = |input|
	input.trim()
		.to_utf8()
		.drop_if(|c| c == '\n')
		|> Str.from_utf8_lossy
		|> line_instr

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
