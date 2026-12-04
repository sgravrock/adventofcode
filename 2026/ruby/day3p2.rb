#!/usr/bin/env ruby
require './microtest'

Square = Data.define(:top_left_x, :top_left_y, :size, :rotation)

def find_squares(grid)
	result = []
	except_last = 0...(grid.length - 1)

	except_last.each do |x|
		except_last.each do |y|
			if grid[y][x] == '#'
				(1..grid.size).each do |sz|
					max_rotation = sz - 1
					(0..max_rotation).each do |rot|
						# Other corners
						trx = x + sz - rot
						try = y + rot
						blx = x - rot
						bly = y + sz - rot
						brx = x + sz - 2 * rot
						bry = y + sz

						if trx >= 0 && try >= 0 && blx >= 0 && bly >= 0 && brx >= 0 && bry >= 0 && try < grid.size && bly < grid.size && bry < grid.size && grid[try][trx] == '#' && grid[bly][blx] == '#' && grid[bry][brx] == '#'
							result.push(Square.new(x, y, sz, rot))
						end
					end
				end
			end
		end
	end

	result
end

class Tests < Microtest::Test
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
end


Microtest.run(Tests.new)
grid = ARGF.read.split("\n").map(&:chars)
pp find_squares(grid).length
