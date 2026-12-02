#!/usr/bin/env ruby

program = ARGF.read.chomp.chars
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

puts dist
