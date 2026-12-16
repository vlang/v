// bf.v - Brainfuck interpreter running an embedded Sierpinski program.
// Stresses: branch-heavy dispatch, tape memory, interpreter overhead.
// Usage: v -prod run bench/native/workloads/bf.v [scale]   (default 1 = 100 rounds)
module main

import os

const sierpinski = '++++++++[>+>++++<<-]>++>>+<[-[>>+<<-]+>>]>+[-<<<[->[+[-]+>++>>>-<<]<[<]>>++++++[<<+++++>>-]+<<++.[-]<<]>.>+[>>]>+]'

// size_arg reads an optional positive work scale from the command line.
// The scale multiplies the workload's base size; it is capped so that a
// silly argument cannot overflow the derived sizes.
fn size_arg() int {
	mut scale := 1
	if os.args.len > 1 {
		n := os.args[1].int()
		if n > 0 {
			scale = n
		}
	}
	if scale > 1024 {
		scale = 1024
	}
	return scale
}

// matching_brackets maps every '[' to its ']' and every ']' back.
fn matching_brackets(prog string) map[int]int {
	mut jumps := map[int]int{}
	mut stack := []int{}
	for i, c in prog.bytes() {
		if c == `[` {
			stack << i
		} else if c == `]` {
			start := stack.pop()
			jumps[start] = i
			jumps[i] = start
		}
	}
	return jumps
}

// run_once interprets prog once on a fresh tape and returns a checksum of
// the emitted bytes and the final tape contents.
fn run_once(prog string, jumps map[int]int, input []u8) u64 {
	mut tape := []u8{len: 4096}
	mut ptr := 0
	mut ip := 0
	mut in_pos := 0
	mut steps := 0
	mut h := u64(1469598103934665603)
	bytes := prog.bytes()
	for ip < bytes.len {
		steps++
		if steps > 50_000_000 {
			break
		}
		c := bytes[ip]
		if c == `>` {
			ptr++
		} else if c == `<` {
			ptr--
		} else if c == `+` {
			tape[ptr]++
		} else if c == `-` {
			tape[ptr]--
		} else if c == `.` {
			h = h * 1099511628211 + tape[ptr]
		} else if c == `,` {
			if in_pos < input.len {
				tape[ptr] = input[in_pos]
				in_pos++
			} else {
				tape[ptr] = 0
			}
		} else if c == `[` {
			if tape[ptr] == 0 {
				ip = jumps[ip]
			}
		} else if c == `]` {
			if tape[ptr] != 0 {
				ip = jumps[ip]
			}
		}
		ip++
	}
	for cell in tape {
		h ^= u64(cell) + 0x9e3779b97f4a7c15 + (h << 6) + (h >> 2)
	}
	return h
}

fn main() {
	rounds := 100 * size_arg()
	jumps := matching_brackets(sierpinski)
	input := 'abc'.bytes()
	mut h := u64(1469598103934665603)
	for r in 0 .. rounds {
		h = h * 1099511628211 + run_once(sierpinski, jumps, input) + u64(r)
	}
	println('checksum=${h}')
}
