module parser

import os
import v.pref

const powerpc_raw_modifier_required = 'PowerPC inline assembly requires the `raw` modifier'

fn new_powerpc_asm_parser(arch string, backend string) &Parser {
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('linux', arch) or { panic(err) }
	prefs.backend = backend
	return Parser.new(prefs)
}

fn powerpc_asm_diagnostics(source string, arch string, backend string) []Diagnostic {
	path := os.join_path(os.temp_dir(), 'v_powerpc_asm_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := new_powerpc_asm_parser(arch, backend)
	p.parse_file(path)
	return p.diagnostics
}

fn test_powerpc_raw_assembly_accepts_named_operands_and_top_level_entry() {
	diagnostics := powerpc_asm_diagnostics('module main
asm ppc raw {
    ".globl ppc_entry\\n"
    "ppc_entry: blr\\n"
}
fn counter() u32 {
    mut value := u32(0)
    asm volatile ppc raw {
        "mftb %[value]"
        ; [value] "=r" (value)
        ;
        ; memory
    }
    return value
}
', 'ppc', 'c')
	assert diagnostics.len == 0, diagnostics.str()
}

fn test_powerpc_structured_assembly_is_not_silently_lowered_with_another_isa() {
	bodies := ['sync', 'sync ; ; ; memory', '; ; ; r0']
	mut source := ''
	for i, body in bodies {
		source += 'fn check_${i}() { asm ppc { ${body} } }\n'
	}
	for arch in ['ppc', 'amd64'] {
		mut p := new_powerpc_asm_parser(arch, 'c')
		p.parse_text('powerpc_structured_assembly.v', source)
		for i, body in bodies {
			assert p.diagnostics.any(it.line == i + 1
				&& it.message == powerpc_raw_modifier_required), '${arch}: ${body}: ${p.diagnostics}'
		}
	}
}

fn test_powerpc_empty_assembly_is_architecture_independent() {
	for arch in ['ppc', 'amd64'] {
		mut p := new_powerpc_asm_parser(arch, 'c')
		p.parse_text('powerpc_empty_assembly.v', 'fn main() { asm ppc {} }')
		assert p.diagnostics.len == 0, '${arch}: ${p.diagnostics}'
	}
}

fn test_powerpc_memory_only_barrier_is_architecture_independent() {
	for arch in ['ppc', 'amd64'] {
		mut p := new_powerpc_asm_parser(arch, 'c')
		p.parse_text('powerpc_memory_barrier.v', 'fn main() { asm ppc { ; ; ; memory } }')
		assert p.diagnostics.len == 0, '${arch}: ${p.diagnostics}'
	}
}

fn test_powerpc_empty_assembly_requires_c_backend() {
	for arch in ['amd64', 'arm64'] {
		for body in ['', '; ; ; memory'] {
			diagnostics := powerpc_asm_diagnostics('fn main() { asm ppc { ${body} } }', arch, arch)
			assert diagnostics.len == 1, '${arch}: ${body}: ${diagnostics}'
			assert diagnostics[0].message == powerpc_raw_modifier_required, '${arch}: ${body}: ${diagnostics}'
		}
	}
}

fn test_powerpc_barriers_require_c_backend() {
	source := 'fn empty_block() { asm ppc {} }\nfn memory_barrier() { asm ppc { ; ; ; memory } }\n'
	for backend in ['wasm', 'js', 'eval', 'fastc'] {
		mut p := new_powerpc_asm_parser('amd64', backend)
		p.parse_text('powerpc_assembly_backend.v', source)
		assert p.diagnostics.len == 2, '${backend}: ${p.diagnostics}'
		for i, diagnostic in p.diagnostics {
			assert diagnostic.line == i + 1, '${backend}: ${diagnostic}'
			assert diagnostic.message == powerpc_raw_modifier_required, '${backend}: ${diagnostic}'
		}
	}
}

fn test_powerpc_raw_assembly_still_rejects_wrong_target_and_intel_modifier() {
	mut wrong_target := new_powerpc_asm_parser('arm64', 'c')
	wrong_target.parse_text('powerpc_wrong_target.v', 'fn main() { asm ppc raw { "sync" } }')
	assert wrong_target.diagnostics.any(it.message.contains('`asm ppc` block in a build for the `arm64` target'))

	mut intel := new_powerpc_asm_parser('ppc', 'c')
	intel.parse_text('powerpc_intel_modifier.v', 'fn main() { asm ppc raw intel { "sync" } }')
	assert intel.diagnostics.any(it.message.contains('`intel` assembly modifier is only supported'))
}
