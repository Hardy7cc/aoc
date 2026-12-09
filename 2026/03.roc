
import "inputs/03.txt" as puzzle_input : Str

example : Str
example =
	\\#...#
	\\.....
	\\.....
	\\.....
	\\#...#
	\\

expect part1(example) == 1
expect part1(
	\\.#..#
	\\.....
	\\.....
	\\.#..#
	\\.....
) == 1
expect part1(
	\\.....
	\\.....
	\\.##..
	\\.##..
	\\.....
) == 1
expect part1(
	\\#.###
	\\.##.#
	\\##.##
	\\.#.#.
	\\.##.#
) == 1
expect part1(
	\\#..#
	\\.##.
	\\.##.
	\\#..#

) == 2
expect part1(
	\\#.#.#
	\\.....
	\\#.#.#
	\\.....
	\\#.#.#
) == 5
expect part1(
	\\#####
	\\#####
	\\#####
	\\#####
	\\#####
) == 30

expect part2(
	\\.#...
	\\....#
	\\.....
	\\#....
	\\...#.
) == 1

expect part2(
	\\..#..
	\\.....
	\\#...#
	\\.....
	\\..#..
) == 1
expect part2(
	\\....#..
	\\.......
	\\#......
	\\.......
	\\......#
	\\.......
	\\..#....
) == 1

expect part2(
	\\#..#..#
	\\.......
	\\.......
	\\#..#..#
	\\.......
	\\.......
	\\#..#..#
) == 6

expect part2(
	\\..#....
	\\....#..
	\\.#....#
	\\...#...
	\\#....#.
	\\..#....
	\\....#..
) == 6

expect part2(
	\\.......
	\\.......
	\\.......
	\\#..#...
	\\.......
	\\.......
	\\#..#...
) == 1

expect part2(
	\\#.###
	\\.##.#
	\\##.##
	\\.#.#.
	\\.##.#
) == 5

expect part2(
	\\#######
	\\#######
	\\#######
	\\#######
	\\#######
	\\#######
	\\#######
) == 196

Tile := [Tree, Ground].{
	from_u8 = |char| match char {
		'#' => Tree
		'.' => Ground
		_ => crash "invalid char"
	}
}

part1 = |input| {
	# dbg input
	lines = input.trim().split_on("\n")
	first = lines.first().ok_or("")
	row_max = first.count_utf8_bytes()
	_col_max = lines.len()
	tiles = lines.fold(
		[],
		|t, line| {
			tl = line.iter_utf8()
				.map(Tile.from_u8)
				|> List.from_iter
			t.concat(tl)
		},
	)

	trees_in_row : U64 -> Iter(U64)
	trees_in_row = |row_idx| tiles.iter()
		.with_index().keep_if(
		|(t_idx, ele)|
			row_idx * row_max <= t_idx
				and t_idx < row_idx * row_max + row_max
				and ele == Tree,
	)
		.map(|(t_idx, _ele)| t_idx % row_max)

	# returns all tuples betwveen a tree and a tree at offset for row
	deltas : List(U64) -> List((U64, U64))
	deltas = |trees_in_line| {
		# dbg ("trees_in_line", trees_in_line)
		match trees_in_line {
			[] => []
			[_] => []
			[start, stop] => {
				[(start, stop - start)]
			}
			[start, stop, .. as rest] => {
				new = [(start, stop - start)]
				# dbg ("continue with start", [start].concat(rest))
				more = deltas([start].concat(rest))
				# dbg ("continue with stop", [stop].concat(rest))
				cont = deltas([stop].concat(rest))
				new.concat(more).concat(cont)
			}
		}
	}

	check_tree_at = |x, y| tiles.get(x + y * row_max) == Ok(Tree)

	# by iterating rows we already have the upper trees no check for
	# matching squre trees
	check_lower_trees = |tx, ty, d| check_tree_at(tx, ty + d)
		and check_tree_at(tx + d, ty + d)

	var $square_count = 0
	for ty in 0..<row_max {
		col_trees = List.from_iter(trees_in_row(ty))
		# dbg col_trees
		col_deltas = deltas(col_trees)
		# dbg ("deltas", col_deltas)
		col_deltas_filtered = Set.from_list(col_deltas).to_list()
		# dbg ("deltas2", col_deltas_filtered)
		row_squares = col_deltas_filtered.map(
			# rect = (
			# 	(tx, ty),
			# 	(tx, tx + dx),
			# 	(ty, ty),
			# 	(ty, ty + dx),
			# )
			|(tx, dx)| if (check_lower_trees(tx, ty, dx)) Square
			else NoRect,
		).count_if(|tag| tag == Square)
		$square_count = $square_count + row_squares
		# dbg row_trees.map2(row_deltas, |t, d| dbg (t, d))
		# dbg check_tree_at(0, row)
	}
	$square_count
}

part2 = |input| {
	lines = input.trim().split_on("\n")
	width = lines.first().ok_or("").count_utf8_bytes()
	height = lines.len()

	# Tile := [Ground, Tree({ x : I64, y : I64 })].{
	# 	is_eq : _
	# 	to_hash : _
	# 	tree = |x, y| { x, y }
	# }

	Pos : (U64, U64)

	keep_trees : [Ground, Tree(Pos)] -> Bool
	keep_trees = |tile| match tile {
		Tree(_) => True
		_ => False
	}

	trees : Set(Pos)
	trees = lines.map_with_index(
		|line, row|
			line.iter_utf8().with_index().map(
				|(col, char)|
					if (char == '#')
						Tree((col, row))
					else Ground,
			).keep_if(keep_trees)
				.map(
					|t| match t {
						Tree(p) => p
						_ => crash "Not a tree"
					},
				)
				|> List.from_iter,
	).join()
		|> Set.from_list

	# Due to usage of unsigned integeres this idea only works if the second
	# point is choosen carfully to not reach into negative tree area
	extrapolate_lower_trees = |(x1, y1), (x2, y2)| {
		# dbg ("extra", (x1, y1), (x2, y2))
		expect x1 <= x2
		expect y1 <= y2
		dx = x2 - x1
		dy = y2 - y1
		expect x1 >= dy
		expect x2 >= dy
		(x3, y3) = (x1 - dy, y1 + dx)
		(x4, y4) = (x2 - dy, y2 + dx)
		((x3, y3), (x4, y4))
	}
	expect {
		extra = extrapolate_lower_trees((1, 0), (5, 1))
		# dbg extra
		extra == ((0, 4), (4, 5))
	}

	expect extrapolate_lower_trees((1, 0), (2, 0)) == ((1, 1), (2, 1))
	expect extrapolate_lower_trees((1, 0), (3, 0)) == ((1, 2), (3, 2))
	expect extrapolate_lower_trees((1, 0), (4, 0)) == ((1, 3), (4, 3))
	expect extrapolate_lower_trees((1, 0), (5, 0)) == ((1, 4), (5, 4))
	expect extrapolate_lower_trees((1, 0), (2, 1)) == ((0, 1), (1, 2))
	expect extrapolate_lower_trees((1, 0), (3, 1)) == ((0, 2), (2, 3))
	expect extrapolate_lower_trees((1, 0), (4, 1)) == ((0, 3), (3, 4))
	expect extrapolate_lower_trees((1, 0), (5, 1)) == ((0, 4), (4, 5))

	is_square = |(x1, y1), (x2, y2)| {
		# dbg ("check1", (x1, y1), (x2, y2))
		# ((x3, y3), (x4, y4)) = extrapolate_lower_trees((x1, y1), (x2, y2))
		if ((x1, y1) == (x2, y2)) return False
		if (x2 < x1) return False
		if (y2 < y1) return False
		dx = x2 - x1
		dy = y2 - y1
		# dbg ("check2", (x1, y1), (x2, y2), dx, dy)
		if (dx == 0) return False
		if (x1 < dy) return False
		if (x2 < dy) return False
		(x3, y3) = (x1 - dy, y1 + dx)
		(x4, y4) = (x2 - dy, y2 + dx)
		# dbg ("check3", (x1, y1), (x2, y2), (x3, y3), (x4, y4))
		trees.contains((x2, y2))
			and trees.contains((x3, y3))
			and trees.contains((x4, y4))
	}

	# dbg ("trees", trees)

	# Search every tree from given tree in the right down rest of the grid
	# Max grid width/height
	# if one more is found check for two more matching spanning a rectangle
	squares_per_tree = trees.fold(
		0,
		|square_state, tree| {
			# dbg ("tree", tree)
			var $count_for_tree = 0
			for row in tree.1..<height {
				for col in (tree.0 + 1)..<width {
					# dbg ("iter", tree, col, row)
					if is_square((tree), (col, row)) {
						# dbg ("is square", tree, (col, row))
						$count_for_tree = $count_for_tree + 1
					}
				}
			}
			square_state + $count_for_tree
		},
	)
	# dbg squares_per_tree
	squares_per_tree
}

# res1 = part1(puzzle_input)

# res2 = part2(puzzle_input)

main! = |_args| {
	# comptine
	# echo!("Part1 ${res1.to_str()}\n")
	# echo!("Part2 ${res2.to_str()}\n")
	# runtime
	echo!("Part1 ${part1(puzzle_input).to_str()}\n")
	echo!("Part2 ${part2(puzzle_input).to_str()}\n")
	Ok({})
}
