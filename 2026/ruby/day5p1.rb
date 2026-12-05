#!/usr/bin/env ruby

class Oct
	def apply(current)
		current.to_s(8).to_i
	end
end

class Bksp
	def apply(current)
		current / 10
	end
end

class Append
	def initialize(s)
		@n = s.to_i
	end

	def apply(current)
		if current == 0
			@n
		else
			current * 10 + @n
		end
	end
end

class Mul
	def initialize(s)
		@n = s.to_i
	end

	def apply(current)
		current * @n
	end
end

class Div
	def initialize(s)
		@n = s.to_i
	end

	def apply(current)
		current / @n
	end
end

class Replace
	def initialize(a, b)
		@a = a
		@b = b
	end

	def apply(current)
		current.to_s.gsub(@a, @b).to_i
	end
end

def parse_button(s)
	if s == "[oct]"
		Oct.new
	elsif s == "[bksp]"
		Bksp.new
	elsif m = s.match(/\[(\d+)\]/)
		Append.new(m[1])
	elsif m = s.match(/\[\*(\d+)\]/)
		Mul.new(m[1])
	elsif m = s.match(/\[\/(\d+)\]/)
		Div.new(m[1])
	elsif m = s.match(/\[(\d+)->(\d+)\]/)
		Replace.new(m[1], m[2])
	else
		raise "Unrecognized: #{s}"
	end
end

def all_presses(buttons, n_presses, initial_value, seen)
	return if n_presses < 1
	buttons.each do |b|
		v = b.apply(initial_value)
		seen.add(v)
		all_presses(buttons, n_presses - 1, v, seen)
	end
end


buttons = ARGF.read.split(" ").map { |s| parse_button(s) }
seen = Set.new([0])
all_presses(buttons, 3, 0, seen)
puts seen.inject(&:+)
