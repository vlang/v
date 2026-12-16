module types

import os
import v.parser
import v.pref
import v.util

struct IntelMoveCase {
	arch     string
	bits     int
	operands string
	typ      string
	expected string // Part of the only diagnostic, or empty when the block is accepted.
}

fn asm_errors(arch string, bits int, source string) []string {
	saved_bits := platform_int_bits()
	set_platform_int_bits(bits)
	defer { set_platform_int_bits(saved_bits) }
	path := os.join_path(os.vtmp_dir(), 'intel_asm_${arch}_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer { os.rm(path) or {} }
	mut prefs := pref.new_preferences()
	// Check the block for each ISA without requiring a matching host backend.
	prefs.supports_inline_asm = true
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	return tc.errors.map(it.msg)
}

fn test_intel_moves_of_control_and_debug_registers_use_the_target_width() {
	cases := [
		// Control and debug registers are 32 bits wide on i386.
		IntelMoveCase{'i386', 32, 'cr0, value', 'int', ''},
		IntelMoveCase{'i386', 32, 'CR3, value', 'int', ''},
		IntelMoveCase{'i386', 32, 'dr7, value', 'int', ''},
		IntelMoveCase{'i386', 32, 'cr0, value', 'u32', ''},
		IntelMoveCase{'i386', 32, 'cr0, value', 'i16', '16-bit signed type `i16`, but instruction `mov` consumes the wider 32-bit register'},
		IntelMoveCase{'i386', 32, 'dr7, value', 'i16', '16-bit signed type `i16`, but instruction `mov` consumes the wider 32-bit register'},
		// They are 64 bits wide on amd64, where a 32-bit signed source is not extended.
		IntelMoveCase{'amd64', 64, 'cr0, value', 'int', '32-bit signed type `int`, but instruction `mov` consumes the wider 64-bit register'},
		IntelMoveCase{'amd64', 64, 'dr7, value', 'int', '32-bit signed type `int`, but instruction `mov` consumes the wider 64-bit register'},
		IntelMoveCase{'amd64', 64, 'cr0, value', 'i64', ''},
		// Reading them selects the same width.
		IntelMoveCase{'i386', 32, 'value, cr0', 'int', ''},
		IntelMoveCase{'i386', 32, 'value, dr7', 'u32', ''},
		IntelMoveCase{'amd64', 64, 'value, cr0', 'i64', ''},
		// General registers keep the width that their name selects.
		IntelMoveCase{'i386', 32, 'eax, value', 'int', ''},
		IntelMoveCase{'i386', 32, 'eax, value', 'i16', '16-bit signed type `i16`, but instruction `mov` consumes the wider 32-bit register'},
		IntelMoveCase{'amd64', 64, 'rax, value', 'int', '32-bit signed type `int`, but instruction `mov` consumes the wider 64-bit register'},
	]
	for case in cases {
		errors := asm_errors(case.arch, case.bits, 'module main

fn main() {
	mut value := ${case.typ}(1)
	asm ${case.arch} intel {
		mov ${case.operands}
		; +r (value)
	}
}
')
		if case.expected == '' {
			assert errors.len == 0, '${case}: ${errors}'
		} else {
			assert errors.len == 1, '${case}: ${errors}'
			assert errors[0].contains(case.expected), '${case}: ${errors}'
		}
	}
}

fn test_intel_register_widths_follow_the_target_only_for_control_and_debug_registers() {
	saved_bits := platform_int_bits()
	defer { set_platform_int_bits(saved_bits) }
	for bits in [32, 64] {
		set_platform_int_bits(bits)
		for register in ['cr0', 'CR3', 'dr7'] {
			assert inline_asm_intel_register_width(register) == bits, '${register} ${bits}'
		}
		for register in ['mm0', 'rax', 'flags'] {
			assert inline_asm_intel_register_width(register) == 64, '${register} ${bits}'
		}
		assert inline_asm_intel_register_width('eax') == 32, '${bits}'
		assert inline_asm_intel_register_width('k1') == 0, '${bits}'
		assert inline_asm_intel_register_width('not_a_register') == 0, '${bits}'
	}
}

fn test_intel_symbols_named_like_registers_have_no_register_width() {
	for symbol in ['rsym', 'resultb', 'rowd', 'mmsym', 'xmmsym', 'ymmsym', 'zmmsym', 'crtsym',
		'drsym', 'xsym'] {
		assert inline_asm_intel_operand_register_width(symbol) == 0, symbol
		for arch, bits in {
			'i386':  32
			'amd64': 64
		} {
			for instruction in ['mov ${symbol}, value', 'mov value, ${symbol}',
				'movzx value, ${symbol}'] {
				errors := asm_errors(arch, bits, 'module main

fn main() {
	mut value := int(1)
	asm ${arch} intel {
		${instruction}
		; +r (value)
	}
}
')
				assert errors.len == 0, '${arch} `${instruction}`: ${errors}'
			}
		}
	}
}

fn test_intel_registers_with_a_width_prefix_keep_a_width() {
	for register in util.x86_asm_register_names() {
		if register[0] == `r` || register[..2] in ['mm', 'cr', 'dr', 'xm', 'ym', 'zm'] {
			assert inline_asm_intel_operand_register_width(register) > 0, register
			assert inline_asm_intel_operand_register_width(register.to_upper()) > 0, register
		}
	}
}

fn test_att_names_after_a_register_marker_are_not_symbols() {
	for instruction in ['movb %%al, %%r8l', 'movl %%eax, %%rfoo'] {
		errors := asm_errors('amd64', 64, 'module main

fn main() {
	asm amd64 raw {
		"${instruction}"
	}
}
')
		assert errors.len == 1, '${instruction}: ${errors}'
		assert errors[0].contains('is 64-bit'), '${instruction}: ${errors}'
	}
}

fn test_intel_double_shift_counts_use_the_width_of_the_source_register() {
	// A count that masks to 0 keeps the flags of the 16-bit `add`, so `adc` observes them.
	for arch, sources in {
		'i386':  {
			'eax': 'ebx'
			'ax':  'bx'
		}
		'amd64': {
			'rax': 'rbx'
			'eax': 'ebx'
			'ax':  'bx'
		}
	} {
		bits := if arch == 'i386' { 32 } else { 64 }
		base := if arch == 'i386' { '[edi]' } else { '[rdi]' }
		for source, register in sources {
			for destination in [register, base, 'xsym', 'rsym', 'rsymb', 'rsymd', 'mmsym', 'crtsym'] {
				for instruction in ['shld', 'shrd'] {
					for count in [1, 32, 64] {
						is_observed := count == 64 || (count == 32 && source != 'rax')
						errors := asm_errors(arch, bits, 'module main

fn main() {
	mut narrow := u16(1)
	mut wide := int(1)
	asm ${arch} intel {
		add narrow, 1
		${instruction} ${destination}, ${source}, ${count}
		adc wide, 0
		; +r (narrow)
		  +r (wide)
	}
}
')
						name := '${arch} `${instruction} ${destination}, ${source}, ${count}`: ${errors}'
						assert errors.len == int(is_observed), name
						assert errors.all(it.contains('sets ${bits}-bit flags that are observed later')), name
					}
				}
			}
		}
	}
}

fn test_intel_shifts_without_their_operands_do_not_crash_the_checker() {
	// The assembler reports the missing operands, so only a crash matters here.
	for shift in ['shl', 'shld', 'shld 32', 'shld rbx, 32'] {
		errors := asm_errors('amd64', 64, 'module main

fn main() {
	mut narrow := u16(1)
	mut wide := int(1)
	asm amd64 intel {
		add narrow, 1
		${shift}
		adc wide, 0
		; +r (narrow)
		  +r (wide)
	}
}
')
		assert errors.len <= 1, '`${shift}`: ${errors}'
	}
}

fn test_intel_single_shift_counts_use_the_width_of_the_destination() {
	for shift, is_observed in {
		'shl ebx':     false
		'shl ebx, 1':  false
		'shl ebx, 32': true
		'shl rbx, 32': false
		'shl rbx, 64': true
	} {
		errors := asm_errors('amd64', 64, 'module main

fn main() {
	mut narrow := u16(1)
	mut wide := int(1)
	asm amd64 intel {
		add narrow, 1
		${shift}
		adc wide, 0
		; +r (narrow)
		  +r (wide)
	}
}
')
		assert errors.len == int(is_observed), '`${shift}`: ${errors}'
	}
}
