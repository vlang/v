module fastc

import os
import time
import v.cmdexec
import v.flat
import v.pref

const embed_file_path_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

const fastc_emitted_c_root = os.join_path(os.vtmp_dir(),
	'fastc_emitted_c_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_emitted_c_root) or {}
}

fn fastc_literal_payload() []u8 {
	mut payload := []u8{}
	for i in 0 .. 256 {
		payload << u8(i)
	}
	payload << [u8(0), `7`, u8(1), `f`, `"`, `\\`]
	return payload
}

fn fastc_emitted_c_program(compiler string) !string {
	root := os.join_path(fastc_emitted_c_root, os.file_name(compiler))
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	mut source := '#include <stdio.h>\n#include <string.h>\ntypedef unsigned char u8;\n'
	mut flags := []string{}
	if compiler == 'cc' {
		source = c_selfhost_preamble + fastc_composite_probe_source() + fastc_owned_values_probe_source
		flags << ['-std=gnu11', '-pthread']
	}
	for index, bytes in [fastc_literal_payload(), []u8{}] {
		content := bytes.bytestr()
		prefix := 'const u8 payload_${index}[] = '
		definition := fastc_embed_c_string_value(content, prefix, ';\n')
		assert definition == '${prefix}${fastc_embed_c_string_value(content, '', '')};\n'
		source += definition
		// The C string's trailing NUL is present in the array but excluded from the file.
		source += '_Static_assert(sizeof(payload_${index}) == ${bytes.len + 1}, "literal array size");\n'
	}
	source += r'
static int write_probe_payload(const char *path, const u8 *payload, size_t length) {
	FILE *out = fopen(path, "wb");
	if (!out) return 2;
	if (fwrite(payload, 1, length, out) != length) return 3;
	return fclose(out) != 0;
}
static int write_probe_payloads(const char *full, const char *empty) {
	int result = write_probe_payload(full, payload_0, sizeof(payload_0) - 1);
	if (result != 0) return result;
	return write_probe_payload(empty, payload_1, sizeof(payload_1) - 1);
}
int main(int argc, char **argv) {
'
	if compiler == 'cc' {
		source += r'
	if (argc == 2 && strcmp(argv[1], "layout") == 0) return check_composite_order();
	if (argc == 2 && strcmp(argv[1], "ownership") == 0) return check_owned_values();
	if (argc == 4 && strcmp(argv[1], "all") == 0) {
		int result = check_composite_order();
		if (result != 0) return result;
		result = check_owned_values();
		if (result != 0) return result;
		return write_probe_payloads(argv[2], argv[3]);
	}
'
	}
	source += r'
	if (argc != 4 || strcmp(argv[1], "payloads") != 0) return 1;
	return write_probe_payloads(argv[2], argv[3]);
}
'
	c_path := os.join_path(root, 'probe.c')
	os.write_file(c_path, source)!
	built := cmdexec.run(compiler, [...flags, '-o', program, c_path])
	assert built.exit_code == 0, built.output
	return program
}

fn check_fastc_emitted_c_payloads(compiler string) ! {
	program := fastc_emitted_c_program(compiler)!
	mode := if compiler == 'cc' && os.getenv('VTEST_ONLY_FN') == '' { 'all' } else { 'payloads' }
	completed := '${program}.${mode}.passed'
	if os.is_file(completed) {
		return
	}
	full := os.join_path(os.dir(program), 'full.bin')
	empty := os.join_path(os.dir(program), 'empty.bin')
	run := cmdexec.run(program, [mode, full, empty])
	assert run.exit_code == 0, '${compiler}, ${mode}: ${run.output}'
	assert os.read_bytes(full)! == fastc_literal_payload()
	assert os.read_bytes(empty)!.len == 0
	os.write_file(completed, '')!
}

fn test_fastc_embedded_literals_roundtrip_through_c_compilers() ! {
	$if macos || linux {
		check_fastc_emitted_c_payloads('cc')!
		tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
		if os.is_file(tcc) {
			check_fastc_emitted_c_payloads(tcc)!
		}
	}
}

fn check_fastc_emitted_c_case(name string) ! {
	if os.getenv('VTEST_ONLY_FN') == '' {
		check_fastc_emitted_c_payloads('cc')!
	} else {
		run := cmdexec.run(fastc_emitted_c_program('cc')!, [name])
		assert run.exit_code == 0, run.output
	}
}

fn test_fastc_composite_order_moves_complete_inline_and_attributed_definitions() ! {
	$if macos || linux {
		check_fastc_emitted_c_case('layout')!
	}
}

fn test_fastc_hosted_owned_values_can_be_freed_independently() ! {
	$if macos || linux {
		check_fastc_emitted_c_case('ownership')!
	}
}

fn fastc_composite_probe_source() string {
	definitions := [
		r'struct Owner {
	Mode mode;
	Permission permission;
	Packet packet;
	CacheLine cache;
};',
		r'struct Mode {
	Backend backend;
};',
		r'struct Permission {
	PermissionBackend backend;
};',
		'struct Backend { void *_object; unsigned long _typ; };',
		'struct PermissionBackend { void *_object; unsigned long _typ; };',
		r'struct __attribute__((packed)) Packet {
	unsigned char tag;
	unsigned int value;
};',
		r'struct CacheLine {
	unsigned char value;
} __attribute__((aligned(64)));',
		r'struct Tail {
	union { int value; unsigned char bytes[4]; } item;
	/* An ignored } must not close this definition. */
};',
	]
	fields := {
		'Owner':      flat.TypeTextBindings.from_names({
			'mode':       'Mode'
			'permission': 'Permission'
			'packet':     'Packet'
			'cache':      'CacheLine'
		})
		'Mode':       flat.TypeTextBindings.from_names({
			'backend': 'Backend'
		})
		'Permission': flat.TypeTextBindings.from_names({
			'backend': 'PermissionBackend'
		})
	}
	mut composites := map[string]bool{}
	for name in ['Owner', 'Mode', 'Permission', 'Backend', 'PermissionBackend', 'Packet', 'CacheLine',
		'Tail'] {
		composites[name] = true
	}
	ordered := fastc_order_c_composite_definitions(definitions.join('\n\n') + '\n', fields,
		composites, flat.TypeTextBindings{})
	for definition in definitions {
		assert ordered.count(definition) == 1, ordered
	}
	return r'#include <stddef.h>
#include <stdlib.h>
typedef struct Owner Owner;
typedef struct Mode Mode;
typedef struct Permission Permission;
typedef struct Backend Backend;
typedef struct PermissionBackend PermissionBackend;
typedef struct Packet Packet;
typedef struct CacheLine CacheLine;
typedef struct Tail Tail;
' + ordered + r'
static int check_composite_order(void) {
	int payload = 42;
	Owner owner = {0};
	owner.mode.backend._object = &payload;
	owner.permission.backend._object = &payload;
	owner.packet.value = 42;
	owner.cache.value = 7;
	if (*(int *)owner.mode.backend._object != 42) abort();
	if (*(int *)owner.permission.backend._object != 42) abort();
	if (owner.packet.value != 42 || owner.cache.value != 7) abort();
	if (sizeof(Packet) != 5 || offsetof(Packet, value) != 1) abort();
	if (_Alignof(CacheLine) != 64 || sizeof(CacheLine) != 64) abort();
	return 0;
}
'
}

const fastc_owned_values_probe_source = r'
static int check_owned_values(void) {
	int input = 42;
	int *boxed = v_fastc_interface_box(&input, sizeof(input));
	int *first = v_fastc_heap_copy(&input, sizeof(input));
	int *second = v_fastc_heap_copy(&input, sizeof(input));
	if (!boxed || !first || !second) return 1;
	input = 0;
	free(first);
	int result = *boxed == 42 && *second == 42 ? 0 : 1;
	free(second);
	return result;
}
'

fn test_fastc_deferred_embedded_payloads_keep_selected_branches_and_errors() {
	root := os.join_path(os.vtmp_dir(), 'fastc_deferred_embed_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'payload.bin'), '\x00\xff') or { panic(err) }
	source := r'module main
$if false { const unused = $embed_file("missing.bin") }
$else { const resource = $embed_file("payload.bin") }
'
	sources := [FastcSourceFile{ path: os.join_path(root, 'one.v'), source: source },
		FastcSourceFile{ path: os.join_path(root, 'two.v'), source: source },
		FastcSourceFile{ path: os.join_path(root, 'three.v'), source: source },
		FastcSourceFile{ path: os.join_path(root, 'four.v'), source: source }]
	for serial in [true, false] {
		mut prefs := pref.new_preferences()
		prefs.building_v = true
		prefs.no_parallel = serial
		mut pending := fastc_start_embedded_payloads(sources, prefs)
		payloads := fastc_wait_embedded_payloads(mut pending) or { panic(err) }
		assert payloads.len == 1
		assert payloads.values()[0].contains(r'"\000\377"')
		assert fastc_wait_embedded_payloads(mut pending) or { panic(err) } == payloads
		missing := [
			FastcSourceFile{ path: os.join_path(root, 'missing.v'), source: r'const resource = $embed_file("missing.bin")' },
			FastcSourceFile{ path: os.join_path(root, 'other_missing.v'), source: r'const other = $embed_file("missing.bin")' },
			FastcSourceFile{ path: os.join_path(root, 'third_missing.v'), source: r'const third = $embed_file("missing.bin")' },
			FastcSourceFile{ path: os.join_path(root, 'fourth_missing.v'), source: r'const fourth = $embed_file("missing.bin")' },
		]
		mut failed := fastc_start_embedded_payloads(missing, prefs)
		mut message := ''
		_ := fastc_wait_embedded_payloads(mut failed) or {
			message = err.msg()
			map[string]string{}
		}
		assert message.contains('fastc cannot read embedded file'), message
		assert message.contains('missing.bin'), message
	}
}

fn test_fastc_embed_file_resolves_compiler_and_module_roots() {
	mut prefs := pref.new_preferences()
	tcc := os.join_path(prefs.vroot, 'thirdparty', 'tcc', 'tcc.exe')
	root := os.join_path(os.vtmp_dir(), 'fastc_embed_paths_${os.getpid()}')
	compiler_root := os.join_path(root, 'compiler')
	module_root := os.join_path(root, 'project')
	source_dir := os.join_path(module_root, 'src')
	os.mkdir_all(compiler_root) or { panic(err) }
	os.mkdir_all(source_dir) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(compiler_root, 'payload.txt'), 'compiler') or { panic(err) }
	os.write_file(os.join_path(module_root, 'payload.txt'), 'module') or { panic(err) }
	os.write_file(os.join_path(source_dir, 'payload.txt'), 'source') or { panic(err) }
	os.write_file(os.join_path(module_root, 'v.mod'), "Module { name: 'embed_paths' }") or {
		panic(err)
	}
	prefs.vroot = compiler_root
	c_source := generate('module main
fn identity(value string) string { return value }
fn main() {
	compiler := \$embed_file("@VEXEROOT/payload.txt").to_string()
	project := \$embed_file("@VMODROOT/payload.txt").to_string()
	source := \$embed_file("payload.txt").to_string()
	println(compiler)
	println(project)
	println(source)
	println(identity(\$embed_file("@VEXEROOT/payload.txt").to_string()))
}
', os.join_path(source_dir, 'main.v'), prefs) or { panic(err) }
	c_file := os.join_path(root, 'program.c')
	program := os.join_path(root, 'program')
	os.write_file(c_file, c_source) or { panic(err) }
	compiled := cmdexec.run(tcc, ['-std=gnu11', '-o', program, c_file])
	assert compiled.exit_code == 0, compiled.output
	executed := cmdexec.run(program, [])
	assert executed.exit_code == 0, executed.output
	assert executed.output == 'compiler\nmodule\nsource\ncompiler\n'
}
