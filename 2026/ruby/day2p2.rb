#!/usr/bin/env ruby

def pessimize(program)
	sequence = "roygbv".chars

	(0...program.length - 1).each do |i|
		swapped = false
		prev = if i == 0
			"r"
		else
			program[i - 1]
		end
		j = sequence.index(prev)

		until swapped
			k = index_from(program, sequence[j % program.length], i + 1)
			if k.nil?
				j -= 1
			else
				tmp = program[i]
				program[i] = program[k]
				program[k] = tmp
				swapped = true
			end
		end
	end
end

def index_from(haystack, needle, offset)
	i = offset

	while i < haystack.length
		if haystack[i] == needle
			return i
		end

		i += 1
	end

	nil
end

def execute(program)
	sequence = "roygbv".chars
	dist = 0
	pos = 0
	
	program.each do |c|
		loop do
			dist += 1
			pos = (pos + 1) % sequence.length
			break if sequence[pos] == c
		end
	end

	dist
end


program = ARGF.read.chomp.chars
pessimize(program)
puts execute(program)
