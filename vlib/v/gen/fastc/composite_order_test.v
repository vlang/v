module fastc

import os
import v.cmdexec
import v.flat
import v.pref

fn test_fastc_composite_order_moves_complete_inline_and_attributed_definitions() {
	$if !macos && !linux {
		return
	}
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
	root := os.join_path(os.vtmp_dir(), 'fastc_composite_order_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	c_path := os.join_path(root, 'main.c')
	program := os.join_path(root, 'program')
	os.write_file(c_path, r'#include <stddef.h>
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
int main(void) {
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
') or { panic(err) }
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-o', program, c_path])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

fn test_fastc_composite_dependencies_preserve_packed_blocks_and_intervening_text() {
	head := '/* head */\n'
	first := 'struct A { B value; };\n\n'
	between := '/* between */\n'
	second := '#pragma pack(push, 1)\nstruct B { C value; };\n#pragma pack(pop)\n'
	third := 'struct C { int value; };\n'
	tail := '/* tail */\n'
	mut first_fields := flat.TypeTextBindings{}
	first_fields.set('value', 'Alias_B')
	mut second_fields := flat.TypeTextBindings{}
	second_fields.set('value', 'C')
	mut third_fields := flat.TypeTextBindings{}
	third_fields.set('value', 'int')
	mut aliases := flat.TypeTextBindings{}
	aliases.set('Alias_B', 'B')
	fields := {
		'A': first_fields
		'B': second_fields
		'C': third_fields
	}
	names := {
		'A': true
		'B': true
		'C': true
	}
	source := head + first + between + second + third + tail
	ordered := fastc_order_c_composite_definitions(source, fields, names, aliases)
	assert ordered == head + third + second + first + between + tail
	assert fastc_order_c_composite_definitions(ordered, fields, names, aliases) == ordered
}

fn test_fastc_composite_order_keeps_nested_definitions_and_noncomposite_text() {
	source := 'typedef int Number;\nstruct A { struct B { Number n; } value; };\n'
	assert fastc_order_c_composite_definitions(source, map[string]flat.TypeTextBindings{},
		map[string]bool{}, flat.TypeTextBindings{}) == source
}
