use std::collections::HashMap;
use std::collections::hash_map;
use std::io;
use std::io::Read;

fn main() {
	let mut input = String::new();
	io::stdin().read_to_string(&mut input).unwrap();
	let instructions = parse_input(&input);
	println!("{}", solve(&instructions));
}

fn solve(instructions: &Vec<Instruction>) -> i32 {
	let mut init_val = 0;

	loop {
		if solved(&instructions, init_val) {
			return init_val;
		}

		init_val += 1;
	}
}

fn solved(instructions: &Vec<Instruction>, init_val: i32) -> bool {
	let mut c = Computer::new(instructions.clone());
	*(c.registers.get_mut('a')) = init_val;

	// Assume 10 consecutive correct outputs means success
	while c.output.len() < 10 && !c.halted() {
		c.step();
	}

	if c.output.len() < 10 {
		return false;
	}

	for i in 0..c.output.len() {
		let expected = if i % 2 == 0 { 0 } else { 1 };
		if c.output[i] != expected {
			return false;
		}
	}

	true
}

#[derive(Copy, Clone, Debug)]
enum Rvalue {
	Const(i32),
	Reg(char)
}

#[derive(Copy, Clone, Debug)]
enum Instruction {
	Inc(Rvalue),
	Dec(Rvalue),
	Cpy { src: Rvalue, dest: Rvalue },
	Jnz { criterion: Rvalue, offset: Rvalue },
	Tgl(Rvalue),
	Out(Rvalue),
}

struct Computer {
	registers: RegisterFile,
	instructions: Vec<Instruction>,
	ip: i32,
	output: Vec<i32>,
}

impl Computer {
	fn new(instructions: Vec<Instruction>) -> Computer{
		Computer {
			registers: RegisterFile::new(),
			instructions,
			ip: 0,
			output: Vec::new(),
		}
	}

	fn run(&mut self) {
		while !self.halted() {
			self.step();
		}
	}

	fn halted(&self) -> bool {
		!(self.ip >= 0 && self.ip < self.instructions.len() as i32)
	}

	fn step(&mut self) {
		let instr = self.instructions[self.ip as usize].clone();
		self.ip += 1;
	
		match instr {
			Instruction::Inc(op) => {
				if let Rvalue::Reg(reg) = op {
					*(self.registers.get_mut(reg)) += 1;
				}
			},
			Instruction::Dec(op) => {
				if let Rvalue::Reg(reg) = op {
					*(self.registers.get_mut(reg)) -= 1;
				}
			},
			Instruction::Cpy { src, dest } => {
				if let Rvalue::Reg(reg) = dest {
					*(self.registers.get_mut(reg)) =
						expand_rvalue(src, &self.registers);
				}
			},
			Instruction::Jnz { criterion, offset } => {
				let n = expand_rvalue(criterion, &self.registers);

				if n != 0 {
					self.ip += expand_rvalue(offset, &self.registers) - 1;
				}
			},
			Instruction::Tgl(offset) => {
				let n = expand_rvalue(offset, &self.registers);
				let i = (self.ip - 1 + n) as usize;

				if i < self.instructions.len() {
					self.instructions[i] = toggle(&self.instructions[i]);
				}
			},
			Instruction::Out(op) => {
				self.output.push(expand_rvalue(op, &self.registers));
			},
		}
	}
}

fn toggle(src: &Instruction) -> Instruction {
	match src {
		&Instruction::Inc(n) => Instruction::Dec(n),
		&Instruction::Dec(n) => Instruction::Inc(n),
		&Instruction::Tgl(n) => Instruction::Inc(n),
		&Instruction::Cpy { src, dest } =>
			Instruction::Jnz { criterion: src, offset: dest },
		&Instruction::Jnz { criterion, offset } =>
			Instruction::Cpy { src: criterion, dest: offset },
		&Instruction::Out(_) => panic!("can't tgl an out"),
	}
}


#[test]
fn test_compute() {
	let input = "cpy 2 a
tgl a
tgl a
tgl a
cpy 1 a
dec a
dec a";
	let mut c = Computer::new(parse_input(input));
	c.run();
	assert_eq!(3, c.registers.get('a'));

}

#[test]
fn test_jnz_reg_nope() {
	let input = "jnz a 2
inc a
inc a";
	let mut c = Computer::new(parse_input(input));
	c.run();
	assert_eq!(2, c.registers.get('a'));
}

#[test]
fn test_jnz_const_nope() {
	let input = "jnz 0 2
inc a
inc a";
	let mut c = Computer::new(parse_input(input));
	c.run();
	assert_eq!(2, c.registers.get('a'));
}

#[test]
fn test_jnz_const_yes() {
	let input = "jnz 1 2
inc a
inc a";
	let mut c = Computer::new(parse_input(input));
	c.run();
	assert_eq!(1, c.registers.get('a'));
}

#[test]
fn test_jnz_offset_is_reg() {
	let input = "cpy 2 b
jnz 1 b
inc a
inc a";
	let mut c = Computer::new(parse_input(input));
	c.run();
	assert_eq!(1, c.registers.get('a'));
}

#[test]
fn test_cpy_reg() {
	let input = "cpy 42 a
cpy a b";
	let mut c = Computer::new(parse_input(input));
	c.run();
	assert_eq!(42, c.registers.get('b'));
}

#[test]
fn test_tgl_unary() {
	let input = "tgl 2
tgl 2
inc a
dec b";
	let mut c = Computer::new(parse_input(input));
	c.run();
	assert_eq!(-1, c.registers.get('a'));
	assert_eq!(1, c.registers.get('b'));
}

#[test]
fn test_tgl_cpy() {
	let input = "cpy a 1
tgl 1
cpy a 2
inc a
inc a";
	let mut c = Computer::new(parse_input(input));
	c.run();
	assert_eq!(2, c.registers.get('a'));
}

#[test]
fn test_tgl_tgl_a() {
	// 2nd tgl becomes a nop
	let mut c = Computer::new(parse_input("tgl 1
tgl 1
dec a"));
	c.run();
	assert_eq!(-1, c.registers.get('a'));
}

#[test]
fn test_tgl_tgl_b() {
	// 2nd tgl becomes an inc
	let mut c = Computer::new(parse_input("tgl 1
tgl a"));
	c.run();
	assert_eq!(1, c.registers.get('a'));
}

#[test]
fn test_tgl_jnz() {
	let input = "tgl 1
jnz 42 a";
	let mut c = Computer::new(parse_input(input));
	c.run();
	assert_eq!(42, c.registers.get('a'));
}

#[test]
fn test_tgl_oob() {
	let input = "tgl 2
inc a";
	let mut c = Computer::new(parse_input(input));
	c.run();
	assert_eq!(1, c.registers.get('a'));
}

#[test]
fn test_out() {
	let input = "out 5
out a";
	let mut c = Computer::new(parse_input(input));
	*(c.registers.get_mut('a')) = 17;
	c.step();
	assert_eq!(c.output, vec![5]);
	c.step();
	assert_eq!(c.output, vec![5, 17]);
}

fn expand_rvalue(rvalue: Rvalue, registers: &RegisterFile) -> i32 {
	match rvalue {
		Rvalue::Const(n) => n,
		Rvalue::Reg(r) => registers.get(r)
	}
}

fn parse_input(input: &str) -> Vec<Instruction> {
	input.lines()
		.map(|s| {
			let ts: Vec<&str> = s.split(' ').collect();

			match ts[0] {
				"inc" => Instruction::Inc(parse_rvalue(ts[1])),
				"dec" => Instruction::Dec(parse_rvalue(ts[1])),
				"cpy" => Instruction::Cpy {
					src: parse_rvalue(ts[1]),
					dest: parse_rvalue(ts[2])
				},
				"jnz" => Instruction::Jnz {
					criterion: parse_rvalue(ts[1]),
					offset: parse_rvalue(ts[2])
				},
				"tgl" => Instruction::Tgl(parse_rvalue(ts[1])),
				"out" => Instruction::Out(parse_rvalue(ts[1])),
				_ => panic!("Can't decode: {}", s)
			}
		})
		.collect()
}

fn first_char(s: &str) -> char {
	s.chars().next().unwrap()
}

fn parse_rvalue(s: &str) -> Rvalue {
	match s.parse::<i32>() {
		Ok(k) => Rvalue::Const(k),
		Err(_) => Rvalue::Reg(first_char(s))
	}
}


struct RegisterFile {
	registers: HashMap<char, i32>
}

impl RegisterFile {
	fn new() -> RegisterFile {
		let mut registers: HashMap<char, i32> = HashMap::new();
		registers.insert('c', 1);

		for x in ['a', 'b', 'd'].iter() {
			registers.insert(*x, 0);
		}
		
		RegisterFile { registers: registers }
	}

	fn get(&self, reg: char) -> i32 {
		let r = self.registers.get(&reg)
			.unwrap_or_else(|| panic!("No such register {}", reg));
		*r
	}

	fn get_mut(&mut self, reg: char) -> &mut i32 {
		self.registers.get_mut(&reg)
			.unwrap_or_else(|| panic!("No such register {}", reg))
	}
}

