#!/usr/bin/env ruby

def squares(grid)
	except_last = 0...(grid.length - 1)
	top_lefts = except_last
		.flat_map {
			|x| except_last.map { |y| [x, y] }
		}
		.filter { |x, y| grid[x][y] == '#' }
	top_lefts
		.flat_map { |x, y|
			max_sz = grid.length - [x, y].max - 1
			(1..max_sz).map { |sz| [x, y, sz] }
		}
		.filter { |x, y, sz|
			grid[x + sz][y] == '#' &&
				grid[x][y + sz] == '#' &&
				grid[x + sz][y + sz] == '#'
		}
end

grid = ARGF.read.split("\n").map(&:chars)
pp squares(grid).length
