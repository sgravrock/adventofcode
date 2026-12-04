#!/usr/bin/env ruby
require './microtest'

Square = Data.define(:top_left_x, :top_left_y, :size, :rotation) do
	def in_bounds?(grid_size)
		corners.all? { |x, y|
			x >= 0 && y >= 0 && x < grid_size && y < grid_size
		}
	end

	def corners
		[top_left, top_right, bottom_left, bottom_right]
	end

	def top_left
		[top_left_x, top_left_y]
	end

	def top_right
		[top_left_x + size - rotation, top_left_y + rotation]
	end

	def bottom_left
		[top_left_x - rotation, top_left_y + size - rotation]
	end

	def bottom_right
		[top_left_x + size - 2 * rotation, top_left_y  + size]
	end
end

def find_squares(grid)
	todo = Square.new(3, 0, 6, 3)
	except_last = 0...(grid.length - 1)
	top_lefts = except_last
		.flat_map {
			|x| except_last.map { |y| [x, y] }
		}
		.filter { |x, y| grid[y][x] == '#' }
	top_lefts
		.flat_map { |x, y| candidate_squares_from(x, y, grid.length) }
		.filter { |sq|
			sq.corners.all? { |x, y| grid[y][x] == '#' }
		}
end

def candidate_squares_from(x, y, grid_size)
	(1..grid_size).flat_map { |sz|
		max_rotation = sz - 1
		(0..max_rotation)
			.map { |rot| Square.new(x, y, sz, rot) }
			.filter { |sq| sq.in_bounds?(grid_size) }
	}
end


class Tests < Microtest::Test
	def test_square_rotated_coords
		# .#...
		# ....#
		# .....
		# #....
		# ...#.

		subject = Square.new(1, 0, 4, 1)
		assert_equal([1, 0], subject.top_left)
		assert_equal([4, 1], subject.top_right)
		assert_equal([0, 3], subject.bottom_left)
		assert_equal([3, 4], subject.bottom_right)
	end

	def test_find_squares_example_1
		input = <<~END
			#.###
			.##.#
			##.##
			.#.#.
			.##.#
		END
		grid = input.split("\n").map(&:chars)
		actual = find_squares(grid).length
		assert_equal(5, actual)
	end

	def test_find_squares_example_2
		input = <<~END
			#..#..#
			.......
			.......
			#..#..#
			.......
			.......
			#..#..#
		END
		grid = input.split("\n").map(&:chars)
		expected = [
			Square.new(0, 0, 3, 0),
			Square.new(0, 0, 6, 0),
			Square.new(0, 3, 3, 0),
			Square.new(3, 0, 3, 0),
			Square.new(3, 0, 6, 3),
			Square.new(3, 3, 3, 0)
		]
		actual = find_squares(grid)
		assert_equal(expected, actual)
	end

	def test_problematic_square
		input = <<~END
			#..#..#
			.......
			.......
			#..#..#
			.......
			.......
			#..#..#
		END
		grid = input.split("\n").map(&:chars)
		subject = Square.new(3, 0, 6, 3)
		assert_equal(true, subject.in_bounds?(grid.size))
		assert_equal(["#","#","#","#"], 
			subject.corners.map { |x, y| grid[y][x] })
	end
end


Microtest.run(Tests.new)
grid = ARGF.read.split("\n").map(&:chars)
pp find_squares(grid).length
