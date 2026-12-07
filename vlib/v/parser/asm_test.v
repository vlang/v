module parser

import os
import v.pref

fn new_amd64_asm_parser() &Parser {
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('linux', 'amd64') or { panic(err) }
	return Parser.new(prefs)
}

fn parse_amd64_asm_diagnostics(name string, source string) []Diagnostic {
	path := os.join_path(os.temp_dir(), 'v3_asm_${name}_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	mut p := new_amd64_asm_parser()
	p.parse_file(path)
	return p.diagnostics
}

fn test_inline_asm_lock_without_instruction_reports_error() {
	mut p := new_amd64_asm_parser()
	p.parse_text('v3_asm_lock_missing_instruction.v', 'fn main() {
	asm amd64 {
		lock')
	// The fixture is deliberately truncated, so an `unexpected eof` diagnostic accompanies the
	// one under test.
	assert p.diagnostics.any(it.message == 'The lock prefix cannot be used on this instruction'), p.diagnostics.str()
}

fn test_inline_asm_lock_accepts_supported_suffixed_instruction() {
	diagnostics := parse_amd64_asm_diagnostics('lock_supported_instruction', 'fn main() {
	asm amd64 {
		retry: lock cmpxchgq [rdx], rcx
	}
}
')
	assert diagnostics.len == 0, diagnostics.str()
}

fn test_inline_asm_lock_named_operand_is_not_treated_as_prefix() {
	diagnostics := parse_amd64_asm_diagnostics('lock_named_operand', 'fn main() {
	mut value := 0
	asm amd64 {
		add lock, 1
		; +r (value) as lock
	}
}
')
	assert diagnostics.len == 0, diagnostics.str()
}

fn test_inline_asm_lock_label_is_not_treated_as_prefix() {
	diagnostics := parse_amd64_asm_diagnostics('lock_label', 'fn main() {
	asm amd64 {
		lock:
		jmp lock
	}
}
')
	assert diagnostics.len == 0, diagnostics.str()
}

fn test_inline_asm_lock_after_multiline_comment_reports_error() {
	diagnostics := parse_amd64_asm_diagnostics('lock_after_multiline_comment', 'fn main() {
	asm amd64 {
		nop /*
		comment
		*/ lock mov rax, rbx
	}
}
')
	assert diagnostics.len == 1, diagnostics.str()
	assert diagnostics[0].message == 'The lock prefix cannot be used on this instruction'
}

fn test_inline_asm_lock_before_multiline_comment_reports_error() {
	diagnostics := parse_amd64_asm_diagnostics('lock_before_multiline_comment', 'fn main() {
	asm amd64 {
		lock /*
		comment
		*/ add [rax], 1
	}
}
')
	assert diagnostics.len == 1, diagnostics.str()
	assert diagnostics[0].message == 'The lock prefix cannot be used on this instruction'
}

fn test_inline_asm_lock_label_colon_must_be_on_same_line() {
	diagnostics := parse_amd64_asm_diagnostics('lock_label_colon_after_multiline_comment', 'fn main() {
	asm amd64 {
		lock /*
		comment
		*/ :
	}
}
')
	assert diagnostics.len == 1, diagnostics.str()
	assert diagnostics[0].message == 'The lock prefix cannot be used on this instruction'
}

fn test_inline_asm_prefix_named_labels_keep_mnemonic_position() {
	mut source := ''
	for i, label in inline_asm_prefixes_before_mnemonic {
		source += 'fn check_${i}() {
	asm amd64 {
		${label}: lock mov rax, rbx
	}
}
'
	}
	mut p := new_amd64_asm_parser()
	p.parse_text('v3_asm_prefix_named_labels.v', source)
	assert p.diagnostics.len == inline_asm_prefixes_before_mnemonic.len, p.diagnostics.str()
	for i, label in inline_asm_prefixes_before_mnemonic {
		diagnostic := p.diagnostics[i]
		assert diagnostic.line == 3 + i * 5, '${label}: ${diagnostic}'
		assert diagnostic.message == 'The lock prefix cannot be used on this instruction', '${label}: ${diagnostic}'
	}
}

fn test_inline_asm_encoding_prefixes_keep_mnemonic_position() {
	mut prefixes := []string{}
	mut source := ''
	for prefix in ['rex', 'vex', 'xop'] {
		for encoding_prefix in [prefix, '${prefix}.w'] {
			source += 'fn check_${prefixes.len}() {
	asm amd64 {
		${encoding_prefix} lock push rax
	}
}
'
			prefixes << encoding_prefix
		}
	}
	mut p := new_amd64_asm_parser()
	p.parse_text('v3_asm_encoding_prefixes.v', source)
	assert p.diagnostics.len == prefixes.len, p.diagnostics.str()
	for i, prefix in prefixes {
		diagnostic := p.diagnostics[i]
		assert diagnostic.line == 3 + i * 5, '${prefix}: ${diagnostic}'
		assert diagnostic.message == 'The lock prefix cannot be used on this instruction', '${prefix}: ${diagnostic}'
	}
}
