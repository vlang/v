module fastc

import os
import time
import v.cmdexec
import v.pref

const fastc_callback_probe_root = os.join_path(os.vtmp_dir(),
	'fastc_callback_probe_${os.getpid()}_${time.now().unix_nano()}')

struct FastcCallbackProbe {
	name      string
	source    string
	in_main   bool
	files     map[string]string
	c_support string
}

fn testsuite_end() {
	os.rmdir_all(fastc_callback_probe_root) or {}
}

fn fastc_callback_probes(enable_globals bool) []FastcCallbackProbe {
	if enable_globals {
		return [
			FastcCallbackProbe{
				name:    'cross_module_global_append'
				source:  fastc_callback_cross_module_global_append_source
				in_main: true
				files:   {
					'registry/registry.v': fastc_callback_cross_module_global_append_registry
				}
			},
			FastcCallbackProbe{
				name:    'grouped_global'
				source:  fastc_callback_grouped_global_source
				in_main: true
			},
			FastcCallbackProbe{
				name:      'abi_layout'
				source:    $embed_file('testdata/declaration_abi/layout.vv').to_string().replace('SECTION', $if macos { '__DATA,__fastc' } $else { '.fastc' })
				in_main:   true
				c_support: fastc_abi_layout_support()
			},
			FastcCallbackProbe{
				name:      'abi_global_callbacks'
				source:    $embed_file('testdata/declaration_abi/global_callbacks.vv').to_string()
				in_main:   true
				c_support: $embed_file('testdata/declaration_abi/global_callbacks.c').to_string()
			},
			FastcCallbackProbe{
				name:    'abi_global_iteration'
				source:  $embed_file('testdata/declaration_abi/global_iteration.vv').to_string()
				in_main: true
				files:   {
					'iteration_registry/registry.v': $embed_file('testdata/declaration_abi/iteration_registry.vv').to_string()
				}
			},
			FastcCallbackProbe{
				name:   'returned_callback'
				source: fastc_callback_returned_callback_source
				files:  {
					'handlers/handlers.v': fastc_callback_returned_callback_handlers
				}
			},
		]
	}
	return [
		FastcCallbackProbe{
			name:      'abi_exports'
			source:    $embed_file('testdata/declaration_abi/exports.vv').to_string()
			in_main:   true
			c_support: $embed_file('testdata/declaration_abi/exports.c').to_string()
		},
		FastcCallbackProbe{
			name:      'abi_volatile_field'
			source:    $embed_file('testdata/declaration_abi/volatile_field.vv').to_string()
			in_main:   true
			c_support: $embed_file('testdata/declaration_abi/volatile_field.c').to_string().replace('SECRET_TYPE', fastc_c_declared_type_name(fastc_type_key('main', 'SecretByte')))
		},
		FastcCallbackProbe{
			name:   'abi_composite_order'
			source: $embed_file('testdata/declaration_abi/composite_order.vv').to_string()
		},
		FastcCallbackProbe{
			name:      'borrowed_callback'
			source:    fastc_callback_borrowed_callback_source
			c_support: fastc_callback_borrowed_callback_c
			files:     {
				'callbacks/callbacks.v': fastc_callback_borrowed_callback_callbacks
			}
		},
		FastcCallbackProbe{
			name:    'call_recursion'
			source:  fastc_callback_call_recursion_source
			in_main: true
			files:   {
				'ports/ports.v': fastc_callback_call_recursion_ports
				'raw.h':         fastc_callback_call_recursion_raw
			}
		},
		FastcCallbackProbe{
			name:   'interface_storage'
			source: fastc_callback_interface_storage_source
			files:  {
				'probe_interface_storage/interface.h': fastc_callback_interface_storage_interface
			}
		},
		FastcCallbackProbe{
			name:   'local_attribute'
			source: fastc_callback_local_attribute_source
		},
	]
}

fn fastc_callback_probe_program(enable_globals bool) !string {
	root := os.join_path(fastc_callback_probe_root, 'globals_${enable_globals}')
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	manifest_name := if enable_globals { 'cross_module_append' } else { 'borrowed_callback' }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: '${manifest_name}' }")!
	probes := fastc_callback_probes(enable_globals)
	mut imports := []string{cap: probes.len}
	mut branches := []string{cap: probes.len}
	mut calls := []string{cap: probes.len}
	mut support := []string{}
	for probe in probes {
		support << probe.c_support
		for relative, contents in probe.files {
			path := os.join_path(root, relative)
			os.mkdir_all(os.dir(path))!
			os.write_file(path, contents)!
		}
		assert probe.source.contains('\nfn main() {'), probe.name
		call := if probe.in_main {
			// Keep main-module global lookup and the has_globals declaration under test.
			entry := 'check_${probe.name}'
			source := probe.source.replace_once('\nfn main() {', '\nfn ${entry}() {')
			os.write_file(os.join_path(root, '${probe.name}.v'), source)!
			'${entry}()'
		} else {
			mod_name := 'probe_${probe.name}'
			mod_dir := os.join_path(root, mod_name)
			os.mkdir_all(mod_dir)!
			src := probe.source.replace_once('module main\n', 'module ${mod_name}\n')
				.replace_once('\nfn main() {', '\npub fn exercise() {')
			os.write_file(os.join_path(mod_dir, '${mod_name}.v'), src)!
			imports << 'import ${mod_name}'
			'${mod_name}.exercise()'
		}
		branches << '"${probe.name}" { ${call} }'
		// The interface test runs a normal case and a separate failing process.
		if probe.name != 'interface_storage' {
			calls << '${call}\nprintln("checked ${probe.name}")'
		}
	}
	branches << '"successful_cases" {\n${calls.join('\n')}\n}'
	source := 'module main
${imports.join('\n')}

fn C.getenv(&char) &char

fn main() {
    selected := unsafe { C.getenv(c"FASTC_CALLBACK_PROBE") }
    if selected == unsafe { nil } { panic("missing FastC callback probe") }
    match unsafe { cstring_to_vstring(selected) } {
        ${branches.join('
')}
        else { panic("unknown FastC callback probe") }
    }
}
'
	os.write_file(os.join_path(root, 'main.v'), source)!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.enable_globals = enable_globals
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	c_source := generate_files([root], prefs)!
	c_path := os.join_path(root, 'main.c')
	os.write_file(c_path, c_source + support.join('\n'))!
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-Werror=incompatible-pointer-types',
		'-o', program, c_path])
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_callback_probe(name string, enable_globals bool, env map[string]string) os.Result {
	program := fastc_callback_probe_program(enable_globals) or { panic(err) }
	if os.getenv('VTEST_ONLY_FN') != '' || name == 'interface_storage' || env.len > 0 {
		return run_fastc_callback_program(program, name, env)
	}
	// Each successful probe uses its own globals and native state.
	output_path := '${program}.cases.out'
	if !os.is_file(output_path) {
		run := run_fastc_callback_program(program, 'successful_cases', {})
		if run.exit_code != 0 {
			return run
		}
		os.write_file(output_path, run.output) or { panic(err) }
	}
	output := os.read_file(output_path) or { panic(err) }
	assert 'checked ${name}' in output.split_into_lines(), output
	return os.Result{
		output: output
	}
}

fn run_fastc_callback_program(program string, name string, env map[string]string) os.Result {
	mut environment := env.clone()
	environment['FASTC_CALLBACK_PROBE'] = name
	return cmdexec.run_in_merged_with_env(program, [], os.dir(program), environment)
}

const fastc_callback_borrowed_callback_source = r'module main
import callbacks
type VoidCallback = fn ()
type ProbeCallback = fn (int) ?int
type ParseCallback = fn (bool) !int
struct State {
mut:
	value int
}
@[export: "vinix_call_void_fn"]
pub fn call_void_fn(callback voidptr) {
	unsafe { VoidCallback(callback)() }
}
fn call_score(callback voidptr, data voidptr, delta int) int {
	return unsafe { callbacks.ScoreCallback(callback)(data, delta) }
}
fn call_probe(callback voidptr, value int) ?int {
	return unsafe { ProbeCallback(callback)(value) }
}
fn call_parse(callback voidptr, fail bool) !int {
	return unsafe { ParseCallback(callback)(fail) }
}
fn score(data voidptr, delta int) int {
	mut state := unsafe { &State(data) }
	state.value += delta
	return state.value
}
fn probe(value int) ?int {
	if value < 0 { return none }
	return value + 1
}
fn parse(fail bool) !int {
	if fail { return error("borrowed callback failed") }
	return 42
}
@[c_extern]
fn C.probe_borrowed_callback()
fn main() {
	C.probe_borrowed_callback()
	mut state := State{ value: 7 }
	assert call_score(unsafe { voidptr(score) }, voidptr(&state), 35) == 42
	assert state.value == 42
	assert unsafe { (callbacks.ScoreCallback(voidptr(score)))(voidptr(&state), -7) } == 35
	assert state.value == 35
	assert (call_probe(unsafe { voidptr(probe) }, 41) or { -1 }) == 42
	assert (call_probe(unsafe { voidptr(probe) }, -1) or { -2 }) == -2
	assert (unsafe { ProbeCallback(voidptr(probe))(41) } or { -1 }) == 42
	assert (unsafe { ProbeCallback(voidptr(probe))(-1) } or { -2 }) == -2
	assert (call_parse(unsafe { voidptr(parse) }, false) or { -1 }) == 42
	mut failures := 0
	unsafe {
		ParseCallback(voidptr(parse))(true) or {
			assert err.msg() == "borrowed callback failed"
			failures++
			0
		}
	}
	assert failures == 1
}
'

const fastc_callback_borrowed_callback_callbacks = r'module callbacks
pub type ScoreCallback = fn (voidptr, int) int
'

const fastc_callback_borrowed_callback_c = r'
static int borrowed_calls;
static void native_borrowed_callback(void) { ++borrowed_calls; }
void probe_borrowed_callback(void) {
	vinix_call_void_fn((voidptr)native_borrowed_callback);
	if (borrowed_calls != 1) abort();
	vinix_call_void_fn((voidptr)native_borrowed_callback);
	if (borrowed_calls != 2) abort();
}
'

fn test_fastc_borrowed_function_alias_casts_preserve_calls_and_results() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_callback_probe('borrowed_callback', false, {})
	assert run.exit_code == 0, run.output
}

const fastc_callback_call_recursion_source = r'@[has_globals]
module main
import ports
#include "@DIR/raw.h"
struct C.RawNode { value u64 }
fn C.raw_nodes() voidptr
@[typedef]
struct C.raw_const_byte {}
fn C.raw_receive(context voidptr, data &C.raw_const_byte, length uint)
fn C.raw_received() u64
struct Ops { receive fn (voidptr, &C.raw_const_byte, uint) }
struct Words { addr [2]u64 }
struct Group { words Words }
struct Member { group Group }
struct Handle { flags u64 }
struct IntBucket { values []int }
__global global_numbers []int
fn compound_methods(mut device ports.Device) bool {
	return device.read[u8](1) == 1 && device.read[u8](2) == 2 && device.read[u16](3) == 3
}
fn compound_functions(mut device ports.Device) bool {
	return ports.port_in[u8](mut device, 1) == 1 && ports.port_in[u8](mut device, 2) == 2 && ports.port_in[u16](mut device, 3) == 3
}
fn short_circuit(mut device ports.Device) bool {
	return device.read[u8](4) == 0 && device.read[u8](5) == 5
}
fn combine(a u8, b u16, c u32) u64 { return u64(a) << 32 | u64(b) << 16 | u64(c) }
fn nested_arguments(mut device ports.Device) u64 {
	return combine(device.read[u8](1), device.read[u16](2), device.read[u32](3))
}
fn enum_compound(mut device ports.Device) bool {
	return device.bus == .pci && device.read[u32](1) == 1
}
fn mutable_calls(mut device ports.Device) bool {
	return ports.buf_u8(mut device, 3) & 1 != 0 && ports.buf_u8(mut device, 4) & 2 == 0
}
fn pointer_match(mut device ports.Device, head &ports.Device) bool {
	return head == device && device == head && head.next != device
}
fn handle_access(pointer voidptr) u64 {
	access := unsafe { &Handle(pointer).flags & u64(3) }
	return access
}
fn group_value(value u64) Group { return Group{ words: Words{ addr: [value, 2]! } } }
fn optional_device(device &ports.Device, present bool) ?&ports.Device {
	if present { return device }
	return none
}
fn typed_equalities(device &ports.Device) bool {
	group := group_value(1)
	return group == group_value(1) && group != group_value(3) && optional_device(device, true) != none && optional_device(device, false) == none
}
struct PointerHolder { device &ports.Device }
fn pointer_field_call(holder &PointerHolder) bool {
	return ports.buf_u8(mut holder.device, 3) == 3
}
fn nested_cast_call(mut device ports.Device) u64 {
	return u64(ports.buf_u8(mut device, 7))
}
fn borrowed_cast_call(mut device ports.Device) u64 {
	return u64(ports.read_plain(device, 7))
}
fn byte_mask(bitmap [2]u8, bit int) i32 {
	return i32(bitmap[bit >> 3]) & i32(u32(1) << u32(bit & 7))
}
fn main() {
	mut device := &ports.Device{ bus: .pci }
	assert compound_methods(mut device)
	assert device.calls == 3 && device.trace == 123
	device.calls = 0
	device.trace = 0
	assert compound_functions(mut device)
	assert device.calls == 3 && device.trace == 123
	device.calls = 0
	device.trace = 0
	assert !short_circuit(mut device)
	assert device.calls == 1 && device.trace == 4
	device.calls = 0
	assert nested_arguments(mut device) == u64(0x100020003)
	assert device.calls == 3
	device.calls = 0
	assert enum_compound(mut device)
	assert device.calls == 1
	device.calls = 0
	assert mutable_calls(mut device)
	assert device.calls == 2
	assert typed_equalities(device)
	holder := &PointerHolder{ device: device }
	assert pointer_field_call(holder)
	assert nested_cast_call(mut device) == 7
	assert borrowed_cast_call(mut device) == u64(device.calls + 7)
	assert byte_mask([u8(3), 1]!, 1) == 2
	assert pointer_match(mut device, device)
	other := &ports.Device{}
	assert !pointer_match(mut device, other)
	handle := &Handle{ flags: u64(0xf123456789abcdef) }
	assert handle_access(voidptr(handle)) == 3
	node := unsafe { *(&&&C.RawNode(C.raw_nodes()))[0] }
	assert node.value == u64(0xf123456789abcdef)
	ops := Ops{ receive: C.raw_receive }
	bytes := [u8(1), 2, 3]
	unsafe { ops.receive(voidptr(0), &C.raw_const_byte(bytes.data + 1), uint(2)) }
	assert C.raw_received() == 4
	group := Group{ words: Words{ addr: [u64(1), 2]! } }
	member := &Member{ group: Group{ words: Words{ addr: [u64(1), 3]! } } }
	assert !(member.group.words.addr[0] == group.words.addr[0] && member.group.words.addr[1] == group.words.addr[1])
	assert member.group.words.addr[0] == group.words.addr[0]
	assert member.group.words.addr[1] != group.words.addr[1]
	large := int(1) << 40
	global_numbers << large + 1
	global_numbers << large + 2
	assert global_numbers == [large + 1, large + 2]
	assert global_numbers.contains(large + 2)
	assert global_numbers.first() == large + 1
	assert global_numbers.last() == large + 2
	mapped := global_numbers.map(it + 3)
	assert mapped == [large + 4, large + 5]
	assert global_numbers.filter(it > large + 1) == [large + 2]
	assert global_numbers.count(it > large + 1) == 1
	assert global_numbers.any(it == large + 2)
	assert global_numbers.all(it > large)
	assert IntBucket{ values: [large + 1, large + 2] } != IntBucket{ values: [large + 1, large + 3] }
	initial := large + int(0xffffffff)
	mut counters := { "wide": initial }
	counters["wide"]++
	assert counters["wide"] == initial + 1
	mut nested := map[int]map[string][]int{}
	nested[large]["values"] << large + 3
	assert nested[large]["values"] == [large + 3]
}
'

const fastc_callback_call_recursion_ports = r'module ports
pub enum Bus { pci usb }
pub struct Device {
pub mut:
	calls int
	trace u64
	bus Bus
	next &Device = unsafe { nil }
}
pub fn (mut device Device) read[T](value u32) T {
	device.calls++
	device.trace = device.trace * 10 + value
	return T(value)
}
pub fn port_in[T](mut device Device, value u32) T {
	device.calls++
	device.trace = device.trace * 10 + value
	return T(value)
}
pub fn buf_u8(mut device Device, value u32) u8 {
	device.calls++
	return u8(value)
}
pub fn read_plain(device &Device, value u32) u32 { return value + u32(device.calls) }
'

const fastc_callback_call_recursion_raw = '#include <stdint.h>\n#include <stddef.h>\nstruct RawNode { uint64_t value; };\nstatic struct RawNode node = { UINT64_C(0xf123456789abcdef) };\nstatic struct RawNode *node_pointer = &node;\nstatic struct RawNode **node_lists[1] = { &node_pointer };\nstatic void *raw_nodes(void) { return node_lists; }\ntypedef const uint8_t raw_const_byte;\nstatic uint64_t received;\nstatic void raw_receive(void *context, raw_const_byte *data, size_t length) { received = data[0] + length; }\nstatic uint64_t raw_received(void) { return received; }\n'

fn test_fastc_compound_calls_preserve_generic_types_and_borrowed_pointer_storage() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_callback_probe('call_recursion', false, {})
	assert run.exit_code == 0, run.output
}

const fastc_callback_interface_storage_source = r'module main
#include "@DIR/interface.h"
fn C.fastc_invalid_interface() int
fn C.fastc_invalidate_interface(value voidptr)
struct TimeSpec {
	sec int
	nsec int
}
struct Stat {
mut:
	mode u64
	nlink u64
	atim TimeSpec
	mtim TimeSpec
	ctim TimeSpec
}
struct Child {
mut:
	value u64
}
interface Resource {
	label() int
mut:
	stat Stat
	refcount u64
	sequence int
	child &Child
}
interface Named { label() int }
type Packet = Named | int
struct Alpha {
mut:
	padding u8
	stat Stat
	refcount u64
	sequence int
	child &Child
}
struct Beta {
mut:
	padding [2]u64
	child &Child
	refcount u64
	sequence int
	stat Stat
}
fn (value Alpha) label() int { return 1 }
fn (value Beta) label() int { return 2 }
fn bump(mut value u64) { value += 1 }
fn advance(mut value int) { value += 3 }
fn mutate(mut value Resource) {
	value.stat.mode = u64(0xf123456789abcdef)
	bump(mut value.refcount)
	bump(mut value.stat.nlink)
	advance(mut value.sequence)
	value.child.value += 7
}
fn copy_pointer(value &Resource) Resource { return Resource(value) }
fn copy_mutable(mut value Resource) Resource { return Resource(value) }
fn as_named(mut value Resource) Named { return Named(value) }
fn packed(value Named) Packet { return value }
fn packed_mutable(mut value Named) Packet { return value }
fn packed_label(value Packet) int {
	if value is Named {
		return value.label()
	}
	return 0
}
fn missing() &Resource { return unsafe { nil } }
fn boxed(value &Alpha) &Resource { return value }
fn selected(mut calls int, value &Resource) &Resource {
	calls++
	return value
}
fn borrowed(value &Resource) u64 { return value.stat.mode }
fn borrow_mutable(mut value Alpha) u64 { return borrowed(value) }
fn mutable_pointer(mut value Alpha) &Alpha { return value }
fn optional_pointer(mut value Alpha, present bool) ?&Alpha {
	if !present { return none }
	return value
}
fn concrete_pointer(value &Resource) &Alpha {
	mut actual := unsafe { value }
	if actual != unsafe { nil } {
		if mut actual is Alpha { return actual }
	}
	return unsafe { nil }
}
fn main() {
	if C.fastc_invalid_interface() != 0 {
		invalid := Resource(Alpha{})
		C.fastc_invalidate_interface(unsafe { &invalid })
		assert invalid.refcount == 0
		return
	}
	mut alpha := &Alpha{
		stat: Stat{ mode: 1, nlink: u64(0x8000000000000000) }
		refcount: u64(0xf000000000000000)
		sequence: int(0x1234567800000000)
		child: &Child{ value: 5 }
	}
	mut resource := Resource(alpha)
	resource.stat.mode = 42
	assert alpha.stat.mode == 42
	bump(mut resource.refcount)
	assert alpha.refcount == u64(0xf000000000000001)
	mutate(mut resource)
	assert alpha.stat.mode == u64(0xf123456789abcdef)
	assert alpha.stat.nlink == u64(0x8000000000000001)
	assert alpha.refcount == u64(0xf000000000000002)
	assert alpha.sequence == int(0x1234567800000003)
	assert borrow_mutable(mut alpha) == u64(0xf123456789abcdef)
	assert mutable_pointer(mut alpha) == alpha
	unwrapped := optional_pointer(mut alpha, true) or { panic("missing pointer") }
	assert unwrapped == alpha
	assert optional_pointer(mut alpha, false) == none
	assert concrete_pointer(&resource) == alpha
	old_atim, old_mtim, old_ctim := resource.stat.atim, resource.stat.mtim, resource.stat.ctim
	resource.stat.atim, resource.stat.mtim, resource.stat.ctim = TimeSpec{ sec: 5 }, TimeSpec{ sec: 6 }, TimeSpec{ sec: 7 }
	assert alpha.stat.atim.sec == 5 && alpha.stat.mtim.sec == 6 && alpha.stat.ctim.sec == 7
	resource.stat.atim, resource.stat.mtim, resource.stat.ctim = old_atim, old_mtim, old_ctim
	assert alpha.stat.atim.sec == 0 && alpha.stat.mtim.sec == 0 && alpha.stat.ctim.sec == 0
	assert alpha.child.value == 12
	mut copied := copy_pointer(&resource)
	copied.stat.mode = 99
	assert alpha.stat.mode == 99
	mut copied_mutable := copy_mutable(mut resource)
	copied_mutable.child.value = 20
	assert alpha.child.value == 20
	assert as_named(mut resource).label() == 1
	mut named := as_named(mut resource)
	packet := packed(named)
	assert packet is Named
	assert packed_label(packet) == 1
	mutable_packet := packed_mutable(mut named)
	assert mutable_packet is Named
	assert packed_label(mutable_packet) == 1
	mut beta := &Beta{ child: &Child{ value: 9 }, refcount: 50 }
	mut other := Resource(beta)
	mutate(mut other)
	assert beta.stat.mode == u64(0xf123456789abcdef)
	assert beta.stat.nlink == 1 && beta.refcount == 51
	assert beta.sequence == 3
	assert beta.child.value == 16
	assert as_named(mut other).label() == 2
	mut calls := 0
	selected(mut calls, &resource).stat.mode = 123
	assert calls == 1 && alpha.stat.mode == 123
	bump(mut selected(mut calls, &resource).stat.nlink)
	assert calls == 2 && alpha.stat.nlink == u64(0x8000000000000002)
	assert missing() == unsafe { nil }
	pointer := boxed(alpha)
	assert pointer.label() == 1
	assert pointer.stat.mode == 123
}
'

const fastc_callback_interface_storage_interface = '#include <stdint.h>\n#include <stdlib.h>\nstatic int fastc_invalid_interface(void) { return getenv("FASTC_INVALID_INTERFACE") != NULL; }\nstatic void fastc_invalidate_interface(void *value) { struct carrier { void *object; uintptr_t tag; }; ((struct carrier *)value)->tag = UINTPTR_MAX; }\n'

fn test_fastc_interface_fields_mutate_concrete_storage_and_preserve_pointer_carriers() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_callback_probe('interface_storage', false, {})
	assert run.exit_code == 0, run.output
	invalid := run_fastc_callback_probe('interface_storage', false, {
		'FASTC_INVALID_INTERFACE': '1'
	})
	assert invalid.exit_code != 0
	assert invalid.output.contains('invalid interface type'), invalid.output
}

const fastc_callback_local_attribute_source = r'module main
struct Group {
mut:
	value int
}
struct Holder {
mut:
	items []int
}
fn main() {
	mut groups := []&Group{cap: 16} @[freed]
	groups.flags |= .noslices
	mut count := 0
	count++
	groups << &Group{ value: count }
	groups[0].value += 41
	assert groups.len == 1 && groups.cap >= 16
	assert groups.flags.has(.noslices)
	assert count == 1 && groups[0].value == 42
	mut values := []int{len: 2, cap: 4, init: 5} @[freed]
	values[1]++
	assert values.len == 2 && values.cap >= 4
	assert values[0] == 5 && values[1] == 6
	values = []int{len: 2, init: 7} @[freed]
	values[0]++
	assert values[0] == 8 && values[1] == 7
	mut holder := Holder{}
	holder.items = []int{len: 2, init: 9} @[freed]
	holder.items[1] += 3
	assert holder.items[0] == 9 && holder.items[1] == 12
}
'

fn test_fastc_local_trailing_attributes_preserve_following_array_mutations() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_callback_probe('local_attribute', false, {})
	assert run.exit_code == 0, run.output
}

const fastc_callback_cross_module_global_append_source = r'module main
import registry
fn main() {
	first := &registry.Local{ value: 1 }
	second := &registry.Local{ value: 2 }
	third := &registry.Local{ value: 3 }
	fourth := &registry.Local{ value: 4 }
	cpu_locals << first
	cpu_locals << [second, third]
	assert registry.count() == 3 && cpu_locals.len == 3
	assert registry.at(0) == first && registry.at(1) == second && registry.at(2) == third
	mut copied := cpu_locals.clone()
	assert copied.len == 3 && copied[0] == first && copied[1] == second
	copied[1].value = 22
	assert registry.at(1).value == 22 && second.value == 22
	registry.append_local(fourth)
	assert cpu_locals.len == 4 && registry.at(3) == fourth
	assert copied.len == 3
}
'

const fastc_callback_cross_module_global_append_registry = r'module registry
pub struct Local {
pub mut:
	value int
}
__global cpu_locals []&Local
pub fn count() int { return cpu_locals.len }
pub fn at(index int) &Local { return cpu_locals[index] }
pub fn append_local(item &Local) { cpu_locals << item }
'

fn test_fastc_cross_module_global_array_append_retains_pointer_storage() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_callback_probe('cross_module_global_append', true, {})
	assert run.exit_code == 0, run.output
}

const fastc_callback_grouped_global_source = r'module main
struct Lock { value int }
__global (controller_lock Lock io_epoch u64 = 1)
__global (first int = 7 second u64 = u64(9) state Lock = Lock{ value: 11 } callback fn (int) ?int = unsafe { nil } last int = 13)
__global (enabled bool = false disabled bool = !enabled computed int = first + last trailing int = 29)
__global (nested = map[int]map[string]int{} arrays = [][]int{} marker int = 31)
@[cinit]
__global (volatile static_first u64 = 17 volatile static_second u64 = 19)
fn probe(value int) ?int {
	if value < 0 { return none }
	return value + 1
}
fn main() {
	assert controller_lock.value == 0 && io_epoch == 1
	assert first == 7 && second == 9 && state.value == 11 && last == 13
	assert !enabled && disabled && computed == 20 && trailing == 29
	assert nested.len == 0 && arrays.len == 0 && marker == 31
	nested[1] = {"answer": 42}
	assert nested[1]["answer"] == 42
	arrays << [7]
	assert arrays[0][0] == 7
	assert static_first == 17 && static_second == 19
	assert callback == unsafe { nil }
	callback = probe
	assert (callback(41) or { -1 }) == 42
	assert (callback(-1) or { -2 }) == -2
	controller_lock.value = 23
	io_epoch++
	assert controller_lock.value == 23 && io_epoch == 2
}
'

fn test_fastc_same_line_grouped_globals_preserve_types_initializers_and_callbacks() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_callback_probe('grouped_global', true, {})
	assert run.exit_code == 0, run.output
}

const fastc_callback_returned_callback_source = r'module main
import handlers
fn invoke(handler fn (voidptr), data voidptr) { handler(data) }
fn main() {
	mut state := handlers.State{ value: 7 }
	timer_handler := handlers.get_timer_handler()
	timer_handler(voidptr(&state))
	assert state.value == 12
	copied := timer_handler
	copied(voidptr(&state))
	assert state.value == 17
	invoke(handlers.get_timer_handler(), voidptr(&state))
	assert state.value == 22
	score := handlers.get_scorer()
	assert score(21) == 42
	probe := handlers.get_probe()
	assert (probe(41) or { -1 }) == 42
	assert (probe(-1) or { -2 }) == -2
	parse := handlers.get_parser()
	assert (parse(false) or { -1 }) == 42
	mut failures := 0
	parse(true) or {
		assert err.msg() == "callback failed"
		failures++
		0
	}
	assert failures == 1
	slots := [handlers.slot()]
	from_value := slots[0].handler
	from_value(voidptr(&state))
	assert state.value == 27
	copied_field := from_value
	copied_field(voidptr(&state))
	assert state.value == 32
	pointer_slots := [&handlers.Slot{ handler: timer_handler, probe: probe, parse: parse }]
	from_pointer := pointer_slots[0].handler
	from_pointer(voidptr(&state))
	assert state.value == 37
	field_probe := pointer_slots[0].probe
	assert (field_probe(41) or { -1 }) == 42
	assert (field_probe(-1) or { -2 }) == -2
	field_parser := slots[0].parse
	assert (field_parser(false) or { -1 }) == 42
	field_parser(true) or {
		assert err.msg() == "callback failed"
		failures++
		0
	}
	assert failures == 2
	handlers.install_global()
	global_handler(voidptr(&state))
	global_copy := global_handler
	global_copy(voidptr(&state))
	assert state.value == 47
	assert (global_probe(41) or { -1 }) == 42
	assert (global_probe(-1) or { -2 }) == -2
}
'

const fastc_callback_returned_callback_handlers = r'module handlers
pub struct State {
pub mut:
	value int
}
pub struct Slot {
pub:
	handler fn (voidptr)
	probe fn (int) ?int
	parse fn (bool) !int
}
__global (
	global_handler fn (voidptr) = unsafe { nil }
	global_probe fn (int) ?int = unsafe { nil }
)
fn handle(data voidptr) {
	mut state := unsafe { &State(data) }
	state.value += 5
}
pub fn get_timer_handler() fn (voidptr) { return handle }
fn score(value int) int { return value * 2 }
pub fn get_scorer() fn (int) int { return score }
fn probe(value int) ?int {
	if value < 0 { return none }
	return value + 1
}
pub fn get_probe() fn (int) ?int { return probe }
fn parse(fail bool) !int {
	if fail { return error("callback failed") }
	return 42
}
pub fn get_parser() fn (bool) !int { return parse }
pub fn slot() Slot { return Slot{ handler: handle, probe: probe, parse: parse } }
pub fn install_global() {
	global_handler = handle
	global_probe = probe
}
'

fn test_fastc_returned_callbacks_preserve_arguments_and_optional_results() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_callback_probe('returned_callback', true, {})
	assert run.exit_code == 0, run.output
}

fn fastc_abi_layout_support() string {
	fastc_set_compact_v3_type_names(true)
	packet_type := fastc_c_declared_type_name(fastc_type_key('main', 'Packet'))
	cacheline_type := fastc_c_declared_type_name(fastc_type_key('main', 'Cacheline'))
	fastc_set_compact_v3_type_names(false)
	return $embed_file('testdata/declaration_abi/layout.c').to_string().replace('PACKET_TYPE', packet_type)
		.replace('CACHELINE_TYPE', cacheline_type)
}

fn fastc_callback_probe_c(enable_globals bool) string {
	program := fastc_callback_probe_program(enable_globals) or { panic(err) }
	return os.read_file(os.join_path(os.dir(program), 'main.c')) or { panic(err) }
}

fn test_fastc_exports_preserve_c_integer_abi_and_internal_v_width() {
	$if macos || linux {
		run := run_fastc_callback_probe('abi_exports', false, {})
		assert run.exit_code == 0, run.output
	}
}

fn test_fastc_cinit_grouped_volatile_exports_and_struct_layout() {
	$if macos || linux {
		source := fastc_callback_probe_c(true)
		section := $if macos { '__DATA,__fastc' } $else { '.fastc' }
		fastc_set_compact_v3_type_names(true)
		request_type := fastc_c_declared_type_name(fastc_type_key('main', 'Request'))
		fastc_set_compact_v3_type_names(false)
		assert source.contains('section("${section}")'), source
		assert source.contains('volatile ${request_type} boot_request'), source
		assert !source.contains('\tboot_request = '), source
		assert !source.contains('\trequest_magic = '), source
		run := run_fastc_callback_probe('abi_layout', true, {})
		assert run.exit_code == 0, run.output
	}
}

fn test_fastc_grouped_global_function_pointers_preserve_option_results() {
	$if macos || linux {
		source := fastc_callback_probe_c(true)
		assert source.contains('Option (*volatile abi_callback)'), source
		assert source.contains('Option (*volatile boot_callback)'), source
		run := run_fastc_callback_probe('abi_global_callbacks', true, {})
		assert run.exit_code == 0, run.output
	}
}

fn test_fastc_volatile_struct_fields_keep_qualified_storage() {
	$if macos || linux {
		source := fastc_callback_probe_c(false)
		assert source.contains('volatile u8 value;'), source
		run := run_fastc_callback_probe('abi_volatile_field', false, {})
		assert run.exit_code == 0, run.output
	}
}

fn test_fastc_generated_interface_and_packed_struct_dependencies_compile() {
	$if macos || linux {
		run := run_fastc_callback_probe('abi_composite_order', false, {})
		assert run.exit_code == 0, run.output
	}
}

fn test_fastc_global_array_iteration_mutations_reach_original_storage() {
	$if macos || linux {
		run := run_fastc_callback_probe('abi_global_iteration', true, {})
		assert run.exit_code == 0, run.output
	}
}
