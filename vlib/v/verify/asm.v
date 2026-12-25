module verify

import v.flat
import v.pref

// AsmOperand is one `constraint (name)` entry of an inline assembly block.
struct AsmOperand {
	constraint string
	name       string
}

fn parse_asm_operands(section string) ![]AsmOperand {
	mut operands := []AsmOperand{}
	for raw in section.split_into_lines() {
		line := raw.trim_space()
		if line == '' { continue }
		open := line.index('(') or { return error('unsupported asm operand `${line}`') }
		if !line.ends_with(')') { return error('unsupported asm operand `${line}`') }
		name := line[open + 1..line.len - 1].trim_space()
		if !is_comptime_flag_name(name) { return error('asm operands must be local variables') }
		operands << AsmOperand{ constraint: line[..open].trim_space(), name: name }
	}
	return operands
}

// is_value_barrier reports whether an asm block has no instructions and only names
// registers that it reads and writes, as `; +r (x)`. It keeps every value.
fn is_value_barrier(header []string, body string) bool {
	if header !in [['asm', 'arm64'], ['asm', 'amd64'], ['asm', 'volatile', 'arm64'],
		['asm', 'volatile', 'amd64']] {
		return false
	}
	sections := body.split(';')
	if sections.len < 2 || sections.len > 4 || sections[0].trim_space() != '' { return false }
	outputs := parse_asm_operands(sections[1]) or { return false }
	return outputs.all(it.constraint == '+r')
		&& (sections.len < 3 || sections[2].trim_space() == '')
		&& (sections.len < 4 || sections[3].fields().all(it in ['cc', 'memory']))
}

// without_asm_strings replaces the instructions of a `raw` block, which can contain `;`.
fn without_asm_strings(body string) string {
	mut out := []u8{}
	mut quote := u8(0)
	for i := 0; i < body.len; i++ {
		c := body[i]
		if quote != 0 {
			if c == `\\` {
				i++
			} else if c == quote {
				quote = 0
			}
			continue
		}
		if c in [`"`, `'`] { quote = c } else { out << c }
	}
	return out.bytestr()
}

// unseen_asm translates an `asm volatile` block as code that the proof does not see. As the
// C compiler does, it trusts the operands of the block: the block writes its outputs, and
// memory. Nothing is known about what it writes.
fn (mut g Generator) unseen_asm(node &flat.Node, body string, mut state State) ! {
	if g.in_contract || g.constant_stack.len > 0 || g.declares_checked_types() {
		return g.failure(node, 'unsupported asm block')
	}
	sections := without_asm_strings(body).split(';')
	if sections.len > 4 { return g.failure(node, 'unsupported asm block') }
	outputs := if sections.len > 1 {
		parse_asm_operands(sections[1]) or { return g.failure(node, err.msg()) }
	} else {
		[]AsmOperand{}
	}
	inputs := if sections.len > 2 {
		parse_asm_operands(sections[2]) or { return g.failure(node, err.msg()) }
	} else {
		[]AsmOperand{}
	}
	for input in inputs {
		binding := state.bindings[input.name] or {
			return g.failure(node, 'unknown asm input `${input.name}`')
		}
		g.escape_value(binding.value, state)
		if input.constraint.contains('m') { g.escape_local(input.name, state) }
	}
	for output in outputs {
		binding := state.bindings[output.name] or {
			return g.failure(node, 'unknown asm output `${output.name}`')
		}
		if !binding.is_mut || output.constraint.len == 0 || output.constraint[0] !in [
			`=`,
			`+`,
		]
			|| (!binding.value.typ.is_scalar() && !binding.value.typ.is_float()
				&& binding.value.typ != .opaque) {
			return g.failure(node, 'asm outputs must be mutable numbers or pointers')
		}
		state.bindings[output.name] = Binding{
			...binding
			value: if binding.value.typ == .opaque {
				Value{ typ: .opaque, pointer: binding.value.pointer }
			} else {
				g.havoc_value(output.name, binding.value, mut state)
			}
		}
	}
	g.unseen_effect(node, true, mut state)!
}

// inline_asm models a small, documented subset of AArch64 integer instructions
// on 64-bit general registers: `mul`, `umulh`, `adds` and `adc`, with `xzr`.
// Outputs must be early-clobber registers (`=&r`), so they never share a
// register with an input; every output must be written before it is read and
// before the block ends. Only the `cc` clobber is accepted. Any other
// instruction, constraint, operand or modifier is rejected.
fn (mut g Generator) inline_asm(node &flat.Node, mut state State) ! {
	text := node.value
	open := text.index('{') or { return g.failure(node, 'unsupported asm block') }
	close := text.last_index('}') or { return g.failure(node, 'unsupported asm block') }
	header := text[..open].fields()
	if is_value_barrier(header, text[open + 1..close]) { return }
	if header.len in [3, 4] && header[1] == 'volatile' && header[2] != 'goto'
		&& (header.len == 3 || header[3] == 'raw') {
		g.unseen_asm(node, text[open + 1..close], mut state)!
		return
	}
	if header != ['asm', 'arm64'] || pref.host_target().arch != 'arm64' {
		return g.failure(node, 'only `asm arm64` blocks on arm64 hosts are modeled')
	}
	body := text[open + 1..close]
	if body.contains('//') || body.contains('/*') || body.contains('#') || body.contains('%') {
		return g.failure(node, 'asm comments, immediates and operand modifiers are unsupported')
	}
	sections := body.split(';')
	if sections.len != 4 {
		return g.failure(node, 'asm blocks require instruction, output, input and clobber sections')
	}
	outputs := parse_asm_operands(sections[1]) or { return g.failure(node, err.msg()) }
	inputs := parse_asm_operands(sections[2]) or { return g.failure(node, err.msg()) }
	if sections[3].fields() != ['cc'] {
		return g.failure(node, 'only the `cc` asm clobber is supported')
	}
	mut registers := map[string]string{}
	mut written := map[string]bool{}
	mut names := map[string]bool{}
	for input in inputs {
		binding := state.bindings[input.name] or {
			return g.failure(node, 'unknown asm input `${input.name}`')
		}
		if input.constraint != 'r' || input.name in names
			|| binding.value.typ !in [.unsigned64, .signed64] {
			return g.failure(node, 'asm inputs must be distinct 64-bit integer registers (`r`)')
		}
		names[input.name] = true
		registers[input.name] = binding.value.term
	}
	for output in outputs {
		binding := state.bindings[output.name] or {
			return g.failure(node, 'unknown asm output `${output.name}`')
		}
		if output.constraint != '=&r' || output.name in names || !binding.is_mut
			|| binding.value.typ !in [.unsigned64, .signed64] {
			return g.failure(node, 'asm outputs must be distinct mutable 64-bit early-clobber registers (`=&r`)')
		}
		names[output.name] = true
		written[output.name] = false
	}
	mut carry := ''
	for raw in sections[0].split_into_lines() {
		line := raw.trim_space()
		if line == '' { continue }
		mnemonic := line.fields()[0]
		args := line[mnemonic.len..].split(',').map(it.trim_space())
		if args.len != 3 {
			return g.failure(node, 'unsupported asm instruction `${line}`')
		}
		mut sources := []string{}
		for arg in args[1..] {
			if arg == 'xzr' {
				sources << '(_ bv0 64)'
			} else if arg in written && !written[arg] {
				return g.failure(node, 'asm output `${arg}` is read before it is written')
			} else if term := registers[arg] {
				sources << term
			} else {
				return g.failure(node, 'unsupported asm operand `${arg}`')
			}
		}
		destination := args[0]
		if destination !in written {
			return g.failure(node, 'asm instructions may only write output operands')
		}
		a := sources[0]
		b := sources[1]
		term := match mnemonic {
			'mul' {
				'(bvmul ${a} ${b})'
			}
			'umulh' {
				'((_ extract 127 64) (bvmul ((_ zero_extend 64) ${a}) ((_ zero_extend 64) ${b})))'
			}
			'adds' {
				'(bvadd ${a} ${b})'
			}
			'adc' {
				if carry == '' {
					return g.failure(node, '`adc` requires a preceding `adds` in the block')
				}
				'(bvadd (bvadd ${a} ${b}) ${carry})'
			}
			else {
				return g.failure(node, 'unsupported asm instruction `${mnemonic}`')
			}
		}
		if mnemonic == 'adds' {
			// The carry flag is the 65th bit of the unsigned sum.
			carry = g.define('((_ zero_extend 63) ((_ extract 64 64) (bvadd ((_ zero_extend 1) ${a}) ((_ zero_extend 1) ${b}))))',
				.unsigned64).term
		}
		value := g.define(term, .unsigned64)
		registers[destination] = value.term
		written[destination] = true
	}
	for output in outputs {
		if !written[output.name] {
			return g.failure(node, 'asm output `${output.name}` is never written')
		}
		previous := state.bindings[output.name] or { continue }
		state.bindings[output.name] = Binding{
			value:  Value{ term: registers[output.name], typ: previous.value.typ }
			is_mut: true
		}
	}
}
