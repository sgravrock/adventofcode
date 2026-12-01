#!/usr/bin/env ruby

stuff = Hash.new(0)
STDIN.each_line do |line|
	stuff[line.chomp.to_i] += 1
end

result = stuff
	.sort_by { |_, count| -1 * count }
	.take(3)
	.map { |id, _| id }
	.reduce(1, :*)
puts result
