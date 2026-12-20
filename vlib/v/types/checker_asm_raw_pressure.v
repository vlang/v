module types

import v.flat
import v.token

// InlineAsmRawRegisterSet is a set of amd64 general-purpose registers with a limit that the
// register-pressure check enforces: the registers that the `Q` and the `R` constraint letters
// allow, and all 15 general-purpose registers that an operand can use (all but `rsp`).
struct InlineAsmRawRegisterSet {
	registers []string
	shown     string
}

// inline_asm_raw_pressure_sets are the sets the register-pressure check counts, smallest first.
// Each is nested in the next, so a block over two limits is reported for the smallest set.
const inline_asm_raw_pressure_sets = [
	InlineAsmRawRegisterSet{
		registers: ['rax', 'rbx', 'rcx', 'rdx']
		shown:     'registers from `rax`, `rbx`, `rcx` and `rdx`'
	},
	InlineAsmRawRegisterSet{
		registers: ['rax', 'rbx', 'rcx', 'rdx', 'rsi', 'rdi', 'rbp']
		shown:     'registers from `rax`, `rbx`, `rcx`, `rdx`, `rsi`, `rdi` and `rbp`'
	},
	InlineAsmRawRegisterSet{
		registers: inline_asm_raw_gp_registers[..]
		shown:     'general-purpose registers other than `rsp`'
	},
]

// InlineAsmRawPressureOperand is one operand that the register-pressure check counts: an operand
// whose constraint allows only general-purpose registers.
struct InlineAsmRawPressureOperand {
	registers []string // the register families its constraint allows
	is_output bool
	is_early  bool // an early-clobber output (`&`)
	is_inout  bool // an output written with `+`, which is also read
	literal   ?u64 // the value of an input bound to an integer literal
}

// inline_asm_raw_letter_registers returns the amd64 register families that one register letter
// of an operand constraint allows. `inline_asm_raw_gpr_constraint` accepts no other letter.
fn inline_asm_raw_letter_registers(letter u8) []string {
	return match letter {
		`a` { ['rax'] }
		`b` { ['rbx'] }
		`c` { ['rcx'] }
		`d` { ['rdx'] }
		`S` { ['rsi'] }
		`D` { ['rdi'] }
		`Q` { inline_asm_raw_pressure_sets[0].registers }
		`R` { inline_asm_raw_pressure_sets[1].registers }
		`r`, `q` { inline_asm_raw_gp_registers[..] }
		else { []string{} }
	}
}

// inline_asm_raw_pressure_registers returns the register families that an amd64 operand
// constraint allows, or none when it allows anything else too, such as memory, a constant, a
// matched output or a second alternative.
fn inline_asm_raw_pressure_registers(constraint string) []string {
	if !inline_asm_raw_gpr_constraint(constraint) {
		return []
	}
	mut registers := []string{}
	for c in constraint {
		for register in inline_asm_raw_letter_registers(c) {
			if register !in registers {
				registers << register
			}
		}
	}
	return registers
}

// inline_asm_raw_int_literal_value returns the value of a V integer literal such as `5`,
// `1_000`, `0x7f`, `0o17` or `0b101`, or none for other text. A decimal literal with a leading
// zero is none too, so that two spellings are never taken for different values by mistake.
fn inline_asm_raw_int_literal_value(text string) ?u64 {
	s := text.replace('_', '').to_lower_ascii()
	mut base := u64(10)
	mut digits := s
	if s.starts_with('0x') {
		base, digits = 16, s[2..]
	} else if s.starts_with('0o') {
		base, digits = 8, s[2..]
	} else if s.starts_with('0b') {
		base, digits = 2, s[2..]
	} else if s.len > 1 && s[0] == `0` {
		return none
	}
	if digits.len == 0 {
		return none
	}
	mut value := u64(0)
	for c in digits {
		digit := if c.is_digit() {
			u64(c - `0`)
		} else if c >= `a` && c <= `f` {
			u64(c - `a` + 10)
		} else {
			return none
		}
		if digit >= base || value > (max_u64 - digit) / base {
			return none
		}
		value = value * base + digit
	}
	return value
}

// inline_asm_raw_pressure_operands returns the operands of a raw block that the register-pressure
// check counts, outputs first. An input bound to an integer literal carries its value.
fn (tc &TypeChecker) inline_asm_raw_pressure_operands(node flat.Node, block string, sections []InlineAsmRange) []InlineAsmRawPressureOperand {
	mut operands := []InlineAsmRawPressureOperand{}
	mut child_index := 0
	for s in 1 .. 3 {
		if s >= sections.len {
			break
		}
		is_output := s == 1
		for io in inline_asm_ios(block, sections[s]) {
			index := child_index
			child_index++
			// `inline_asm_ios` gives an empty constraint for `"" (x)` and for `(x)`. Only the second is
			// emitted with V's default, `+r` or `r`, and either allows every register, as `r` does.
			has_constraint := io.constraint.len > 0
				|| block[io.start..io.end].all_before('(').contains_any('"\'')
			registers := inline_asm_raw_pressure_registers(if has_constraint {
				io.constraint
			} else {
				'r'
			})
			if registers.len == 0 {
				continue
			}
			mut literal := ?u64(none)
			if !is_output {
				// `child` gives `empty_node`, which `checked_node` refuses, past the last child.
				if child := tc.checked_node(tc.a.child(&node, index)) {
					if child.kind == .int_literal {
						literal = inline_asm_raw_int_literal_value(child.value)
					}
				}
			}
			operands << InlineAsmRawPressureOperand{
				registers: registers
				is_output: is_output
				is_early:  is_output && io.constraint.contains('&')
				is_inout:  is_output && io.constraint.contains('+')
				literal:   literal
			}
		}
	}
	return operands
}

// inline_asm_raw_pressure_need returns how many registers of `set` a raw block needs at once, in
// the larger of its two phases, and which phase that is. When the template ends, every output and
// every clobber holds a register of its own. When it starts, every clobber and every early-clobber
// output does, apart from the values that are read: one register for each that an input or an
// in-out output is fixed to, or one for each distinct integer literal, whichever is more, as a
// literal may equal a value in a fixed register. An in-out output that is not fixed to a register
// may hold any of those values, so it adds nothing to what it already needs at the end. A variable
// input that is not fixed to a register is not counted, as its value may equal any other's.
// `clobbers` may repeat a register and may hold names outside `set`, such as `cc`.
fn inline_asm_raw_pressure_need(operands []InlineAsmRawPressureOperand, clobbers []string, set []string) (int, bool) {
	mut written := map[string]bool{} // held at the end: clobbers and fixed outputs
	mut blocked := map[string]bool{} // held at the start without a value that is read
	for register in clobbers {
		if register in set {
			written[register] = true
			blocked[register] = true
		}
	}
	mut outputs := 0
	mut early_outputs := 0
	mut fixed_values := map[string]bool{}
	mut literals := map[u64]bool{}
	for operand in operands {
		if !operand.registers.all(it in set) {
			continue
		}
		register := operand.registers[0]
		fixed := operand.registers.len == 1
		if operand.is_output {
			if fixed {
				written[register] = true
			} else {
				outputs++
			}
			if operand.is_early {
				if fixed {
					blocked[register] = true
				} else {
					early_outputs++
				}
			} else if operand.is_inout && fixed {
				fixed_values[register] = true
			}
		} else if fixed {
			fixed_values[register] = true
		} else if value := operand.literal {
			literals[value] = true
		}
	}
	values := if literals.len > fixed_values.len { literals.len } else { fixed_values.len }
	at_start := blocked.keys().filter(it !in fixed_values).len + early_outputs + values
	at_end := written.len + outputs
	return if at_start > at_end { at_start, false } else { at_end, true }
}

// check_inline_asm_raw_register_pressure reports a raw amd64 block whose operands and clobbers
// need more registers of a set than it has: 4 that the `Q` constraint allows, 7 that `R` allows,
// or 15 general-purpose registers. It counts only what no build of the block can share: see
// inline_asm_raw_pressure_need. It is silent on an operand whose constraint also allows memory,
// a constant or another alternative, and on `A`, `U`, `l` and braced register names. The report is
// at the block's header, `span_end` bytes from its start.
fn (mut tc TypeChecker) check_inline_asm_raw_register_pressure(id flat.NodeId, node flat.Node, block string, base int, span_end int, sections []InlineAsmRange) {
	operands := tc.inline_asm_raw_pressure_operands(node, block, sections)
	clobbers := if sections.len > 3 {
		inline_asm_words(block, sections[3]).map(inline_asm_raw_x86_family(it.text))
	} else {
		[]string{}
	}
	for set in inline_asm_raw_pressure_sets {
		need, at_end := inline_asm_raw_pressure_need(operands, clobbers, set.registers)
		if need > set.registers.len {
			what := if at_end {
				'its outputs and clobbers'
			} else {
				'its inputs, early-clobber and in-out outputs, and clobbers'
			}
			tc.record_error_at(.compile_error, 'this raw assembly block needs ${need} ${set.shown} at once for ${what}, but there are only ${set.registers.len}',
				id, token.new_span(node.pos.id, base, base + span_end))
			return
		}
	}
}
