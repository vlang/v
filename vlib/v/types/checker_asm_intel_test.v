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
	for shift in ['shl', 'shld', 'shld 32', 'shld rbx, 32', 'shl 5, 32'] {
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
		'shl ebx':                         false
		'shl ebx, 1':                      false
		'shl ebx, 32':                     true
		'shl rbx, 32':                     false
		'shl rbx, 64':                     true
		'shl ebx, 16':                     false
		'shl ebx, 31':                     false
		'shl EBX, 32':                     true
		'shl ebx, cl':                     true
		// A register keeps its width behind a `%` mark.
		'shl %%ebx, 32':                   true
		'shl %ebx, 32':                    true
		'shl % ebx, 32':                   true
		'shl %\tebx, 32':                  true
		'shl %%bx, 32':                    true
		'shl %%rbx, 32':                   false
		'shl %%rbx, 64':                   true
		'shld [rdi], %%ebx, 32':           true
		'shld [rdi], %%rbx, 32':           false
		// Parentheses do not change the register either.
		'shl (ebx), 31':                   false
		'shl (ebx), 32':                   true
		'shr (ebx), 32':                   true
		'shl ( %%ebx ), 32':               true
		'shl (\tebx\t), 32':               true
		'shl (rbx), 32':                   false
		'shl (rbx), 64':                   true
		// A register also goes before a suffix.
		'shrl rbx, 32':                    false
		// A segment register before an address is not the operand.
		'shlq fs:16, 32':                  false
		'shlq %%fs:16, 32':                false
		'shrl fs:16, 32':                  true
		// The size keyword selects the width of a memory operand, with or without brackets.
		'shl byte ptr [rdi], 32':          true
		'shl word ptr [rdi], 32':          true
		'shr dword ptr [rdi], 32':         true
		'SHR DWORD PTR [rdi], 32':         true
		'shr dword ptr fs:[rdi], 32':      true
		'shr fs:dword ptr [rdi], 32':      true
		'shr fs:qword ptr [rdi], 32':      false
		'shr long ptr [rdi], 32':          true
		'shr float ptr [rdi], 32':         true
		'shr dword ptr symbol, 32':        true
		'shr dword ptr symbol[rip], 32':   true
		'shr dword ptr [rdi], 33':         false
		'shr dword ptr [rdi]':             false
		'shl qword ptr [rdi], 32':         false
		'shl QWORD PTR [rdi], 32':         false
		'shl qword ptr symbol, 32':        false
		'shl qword ptr symbol[rip], 32':   false
		'shl mmword ptr symbol[rip], 32':  false
		'shl double ptr symbol[rip], 32':  false
		'shl qword ptr [rdi], 64':         true
		// `rex.w` selects 64 bits for every operand but a byte.
		'rex.w shr dword ptr [rdi], 32':   false
		'REX.W shr dword ptr [rdi], 32':   false
		'rex.wrxb shr word ptr [rdi], 32': false
		'rex.w shr dword ptr [rdi], 64':   true
		'rex.w shr ebx, 32':               false
		'rex.w shrd [rdi], ecx, 32':       false
		'rex.w shr byte ptr [rdi], 32':    true
		'rex.w shr BYTE PTR [rdi], 32':    true
		'rex.w shr bl, 32':                true
		'rex.w shrb [rdi], 32':            true
		'rex.b shr dword ptr [rdi], 32':   true
		'rex shr dword ptr [rdi], 32':     true
		// A count with a leading zero is octal.
		'shr dword ptr [rdi], 032':        false
		'shr dword ptr [rdi], 040':        true
		'shl ebx, 032':                    false
		'shl ebx, 040':                    true
		'shl rbx, 040':                    false
		'shl rbx, 0100':                   true
		'shl ebx, 00':                     true
		// A count that is no plain number is unknown.
		'shl ebx, 01 + 31':                true
		'shl ebx, 0':                      true
		// A suffix selects the width too, but the last letter of `shl` is not a suffix.
		'shlw [rdi], 32':                  true
		'shrl [rdi], 32':                  true
		'shrb symbol, 32':                 true
		'shlq [rdi], 32':                  false
		'shrq symbol, 32':                 false
		'shl value, 32':                   false
		'sal value, 32':                   false
		'shr value, 32':                   false
		'sar value, 32':                   false
		'shl value, 64':                   true
	} {
		errors := asm_errors('amd64', 64, 'module main

fn main() {
	mut narrow := u16(1)
	mut wide := int(1)
	mut value := i64(1)
	asm amd64 intel {
		add narrow, 1
		${shift}
		adc wide, 0
		; +r (narrow)
		  +r (wide)
		  +r (value)
	}
}
')
		assert errors.len == int(is_observed), '`${shift}`: ${errors}'
	}
}

fn test_intel_operands_named_like_keywords_or_registers_do_not_select_a_shift_width() {
	for shift, is_observed in {
		'shlq [word + ptr], 32':      false
		'shrq [word + ptr], 64':      true
		'shr qword ptr [ptr], 32':    false
		'shr dword ptr [ptr], 32':    true
		// A size keyword stands directly before `ptr`.
		'shl [rdi + ptr], 32':        false
		'shl [word + ptr], 32':       false
		'shl dword\tptr [rdi], 32':   true
		'shl qword  ptr [rdi], 64':   true
		'shl qword \t ptr [rdi], 32': false
		'shl dword symbol, 32':       false
		'shr ptr, 32':                false
		'shr word, 32':               false
		// An operand named like a register is that operand, but `%%dx` and `DX` are the register.
		'shl dx, 32':                 false
		'shl dx, 040':                false
		'shl dx, 64':                 true
		'shr (dx), 32':               false
		'shr (dx), 64':               true
		'shl ( dx ), 32':             false
		'shl %%dx, 32':               true
		'shl (%%dx), 32':             true
		'shl DX, 32':                 true
	} {
		errors := asm_errors('amd64', 64, 'module main

fn main() {
	mut narrow := u16(1)
	mut word := u64(1)
	mut ptr := u64(1)
	mut dx := u64(1)
	asm amd64 intel {
		add narrow, 1
		${shift}
		setc al
		; +r (narrow)
		  +r (word)
		  +r (ptr)
		  +r (dx)
	}
}
')
		assert errors.len == int(is_observed), '`${shift}`: ${errors}'
	}
}

fn test_intel_shift_and_rotate_counts_are_masked_to_the_operand_width() {
	registers := {
		'b': 'bl'
		'w': 'bx'
		'l': 'ebx'
		'q': 'rbx'
	}
	keywords := {
		'b': 'byte'
		'w': 'word'
		'l': 'dword'
		'q': 'qword'
	}
	for name in ['sal', 'sar', 'shl', 'shr', 'rol', 'ror', 'rcl', 'rcr', 'shld', 'shrd'] {
		for suffix, register in registers {
			sized := '${keywords[suffix]} ptr [rdi]'
			// The register, the suffix and the size keyword each select the width alone.
			mut operands := if name in ['shld', 'shrd'] {
				['${name} [rdi], ${register}', '${name}${suffix} [rdi], ${register}']
			} else {
				['${name} ${register}', '${name} %%${register}', '${name} ${sized}',
					'${name}${suffix} ${register}', '${name}${suffix} ${sized}',
					'${name}${suffix} [rdi]', '${name}${suffix} symbol']
			}
			if suffix == 'q' && name !in ['shld', 'shrd'] {
				operands << '${name} value'
			}
			for operand in operands {
				for count in [1, 31, 32, 33, 63, 64, 65] {
					masked := count & if suffix == 'q' { 63 } else { 31 }
					// `inc` leaves the carry that `rcl` and `rcr` read. They replace the overflow
					// flag, but only for a count of 1.
					first, reader, is_observed := if name in ['rcl', 'rcr'] {
						'inc narrow', 'seto', masked != 1
					} else {
						'add narrow, 1', 'setc', masked == 0
					}
					errors := asm_errors('amd64', 64, 'module main

fn main() {
	mut narrow := u16(1)
	mut value := i64(1)
	asm amd64 intel {
		${first}
		${operand}, ${count}
		${reader} al
		; +r (narrow)
		  +r (value)
	}
}
')
					assert errors.len == int(is_observed), '`${operand}, ${count}`: ${errors}'
				}
			}
		}
	}
}

fn test_intel_i386_shift_counts_use_the_native_width_for_named_operands() {
	for shift, is_observed in {
		'shl value, 31':           false
		'shl value, 32':           true
		'shr dword ptr [edi], 31': false
		'shr dword ptr [edi], 32': true
		// `rbx` is no register here, so the suffix selects the width of the symbol.
		// Without any size the operand has the native width.
		'shl [edi], 31':           false
		'shl [edi], 32':           true
		'rolb rbx, 32':            true
		'rolb rbx, 31':            false
		'rolb (rbx), 32':          true
		'rolb (rbx), 31':          false
	} {
		errors := asm_errors('i386', 32, 'module main

fn main() {
	mut narrow := u16(1)
	mut value := u32(1)
	asm i386 intel {
		add narrow, 1
		${shift}
		setc al
		; +r (narrow)
		  +r (value)
	}
}
')
		assert errors.len == int(is_observed), '`${shift}`: ${errors}'
	}
}

struct IntelFlagCase {
	first       string // The instruction that sets flags from the 16-bit operand.
	second      string
	reader      string
	is_observed bool
}

fn test_intel_later_instructions_replace_or_keep_the_flags_of_a_narrow_operand() {
	for case in [
		IntelFlagCase{'add narrow, 1', 'sal ebx, 5', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'sar ebx, 5', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'shl ebx, 5', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'shr ebx, 5', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'shld ebx, ecx, 5', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'shrd ebx, ecx, 5', 'setz', false},
		// Rotates replace only the carry, and by a count of 1 also the overflow flag.
		IntelFlagCase{'add narrow, 1', 'rol ebx, 5', 'setz', true},
		IntelFlagCase{'add narrow, 1', 'ror ebx, 5', 'setz', true},
		IntelFlagCase{'add narrow, 1', 'rol ebx, 5', 'setc', false},
		IntelFlagCase{'add narrow, 1', 'ror ebx, 5', 'setc', false},
		IntelFlagCase{'inc narrow', 'rol ebx, 1', 'seto', false},
		IntelFlagCase{'inc narrow', 'ror ebx, 1', 'seto', false},
		// `rcl` and `rcr` read the carry, which `inc` does not set.
		IntelFlagCase{'inc narrow', 'rcl ebx, 1', 'seto', false},
		IntelFlagCase{'inc narrow', 'rcr ebx, 1', 'seto', false},
		// A count of 33 is 1 for 32 bits only.
		IntelFlagCase{'inc narrow', 'rcl ebx, 33', 'seto', false},
		IntelFlagCase{'inc narrow', 'rcl rbx, 33', 'seto', true},
		IntelFlagCase{'inc narrow', 'rcl qword ptr [rdi], 33', 'seto', true},
		IntelFlagCase{'inc narrow', 'rcr qword ptr [rdi], 33', 'seto', true},
		// These change no flags.
		IntelFlagCase{'add narrow, 1', 'mov rbx, 5', 'setz', true},
		IntelFlagCase{'add narrow, 1', 'mov rbx, 5', 'setc', true},
		IntelFlagCase{'add narrow, 1', 'rorx rbx, rcx, 5', 'setz', true},
		IntelFlagCase{'add narrow, 1', 'rorx rbx, rcx, 5', 'setc', true},
		// These replace every flag. The mnemonic can be in upper case.
		IntelFlagCase{'add narrow, 1', 'SHL ebx, 5', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'add ecx, 1', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'div ecx', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'idiv ecx', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'popf', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'popfd', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'popfq', 'setz', false},
		// `inc` and `dec` replace every flag but the carry.
		IntelFlagCase{'add narrow, 1', 'inc ecx', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'inc ecx', 'setc', true},
		IntelFlagCase{'add narrow, 1', 'dec ecx', 'setz', false},
		IntelFlagCase{'add narrow, 1', 'dec ecx', 'setc', true},
	] {
		errors := asm_errors('amd64', 64, 'module main

fn main() {
	mut narrow := u16(1)
	asm amd64 intel {
		${case.first}
		${case.second}
		${case.reader} al
		; +r (narrow)
	}
}
')
		assert errors.len == int(case.is_observed), '${case}: ${errors}'
	}
}

fn test_intel_flags_of_a_narrow_operand_are_observed_after_a_jump() {
	for instructions, is_observed in {
		'add narrow, 1\n\t\tjmp done':                                true
		'add narrow, 1\n\t\tmov rbx, 5\n\t\tjmp done':                true
		'add narrow, 1\n\t\tloop done':                               true
		// The flags are replaced before the jump.
		'add narrow, 1\n\t\tadd ecx, 1\n\t\tjmp done':                false
		// The narrow operand is not in the first instruction.
		'mov rbx, 5\n\t\tmov rcx, 5\n\t\tadd narrow, 1\n\t\tsetc al': true
		'mov rbx, 5\n\t\tadd narrow, 1\n\t\tadd ecx, 1\n\t\tsetc al': false
	} {
		errors := asm_errors('amd64', 64, 'module main

fn main() {
	mut narrow := u16(1)
	asm amd64 intel {
		${instructions}
	done:
		nop
		; +r (narrow)
	}
}
')
		assert errors.len == int(is_observed), '`${instructions}`: ${errors}'
	}
}

fn test_intel_narrow_signed_address_operands_are_found_in_every_position() {
	for instruction, operand in {
		'mov [first], rax':                     'first'
		'mov rax, [second]':                    'second'
		// Only the first of two is reported.
		'movsq [first], [second]':              'first'
		'shld [wide], rax, 5':                  ''
		'shrx rax, [second], rbx':              'second'
		'vpblendvb xmm0, xmm1, [second], xmm2': 'second'
	} {
		errors := asm_errors('amd64', 64, 'module main

fn main() {
	mut first := i32(1)
	mut second := i32(1)
	mut wide := i64(1)
	asm amd64 intel {
		nop
		${instruction}
		; +r (first)
		  +r (second)
		  +r (wide)
	}
}
')
		if operand == '' {
			assert errors.len == 0, '`${instruction}`: ${errors}'
			continue
		}
		assert errors.len == 1, '`${instruction}`: ${errors}'
		assert errors[0].starts_with('address operand `${operand}` has 32-bit signed type'), '`${instruction}`: ${errors}'
	}
}
