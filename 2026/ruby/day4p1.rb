#!/usr/bin/env ruby
require './microtest'

COLORS = "roygbv".chars

def solve(input)
	barcodes = input.split("\n")
	nsolved = 0

	barcodes
		.map { |barcode| shortest_program(barcode).length }
		.sum
end

def match(program, barcode)
	barcode.chars.each_with_index do |bc, i|
		if bc != "?" && bc != program[i % program.length]
			if i < program.length
				return :prefix_mismatch
			else
				return :later_mismatch
			end
		end
	end

	:match
end

def expand_to_at_least(s, min_len)
	result = s * (min_len / s.length)
	result += s if result.length < min_len
	result
end

def shortest_program(barcode)
	best_len = barcode.length
	best = nil

	COLORS.each do |start|
		m = expand_to_match(start, barcode, best_len)

		if !m.nil? && (best.nil? || m.length < best_len)
			best_len = m.length
			best = m
		end
	end

	if best.nil?
		raise "failed to solve #{barcode}"
	end

	best
end

def expand_to_match(program, barcode, max_len)
	queue = [program]

	until queue.empty?
		program = queue.shift

		case match(program, barcode)
		when :match
			return program
		when :prefix_mismatch
			# Extensions of the program also won't match
		when :later_mismatch
			if program.length < max_len
				COLORS.each do |c|
					[c + program, program + c].each do |x|
						# TOOD: O(n) lookup might be a problem here
						unless queue.include?(x)
							queue.push(x)
						end
					end
				end
			end
		else
			raise "unexpected match result"
		end
	end
end

class Tests < Microtest::Test
	def test_match_exact
		assert_equal(:match, match("rgb", "rgb"))
		assert_equal(:prefix_mismatch, match("rgx", "rgb"))
	end
	
	def test_match_fixed_repeating
		assert_equal(:match, match("rgb", "rgbrgb"))
	end

	def test_match_simple_wildcard
		assert_equal(:match, match("b", "??b?????"))
		assert_equal(:later_mismatch, match("x", "??b?????"))
	end

	def test_shortest_program_examples
		assert_equal("rgb", shortest_program("rgbrgbrgbr"), "rgbrgbrgbr")
		assert_equal("vr", shortest_program("?rv"), "?rv")
		assert_equal(5, shortest_program("o??v???y").length, "o??v???y")
	end

	def test_shortest_program_same_length
		barcode = "bbr?y"
		assert_equal(:match, match(shortest_program(barcode), barcode))
	end

	def test_shortest_program_pathological
		barcode = "gvoov?b?"
		assert_equal(:match, match(shortest_program(barcode), barcode))
	end
end

Microtest::run(Tests.new)
puts solve(ARGF.read)
