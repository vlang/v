module modulecache

import crypto.sha256
import os
import time
import v.flat
import v.parser
import v.pref
import v.types

fn test_batch_headers_preserve_module_boundaries_and_implicit_imports() ! {
	root := os.join_path(os.vtmp_dir(), 'v_batch_headers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	first := os.join_path(root, 'first.v')
	second := os.join_path(root, 'second.v')
	third := os.join_path(root, 'third.v')
	os.write_file(first, 'module first
@[inline]
pub fn identity[T](x T) T { return x }
const later = earlier + 1
')!
	os.write_file(second, 'module second
@[deprecated: "old"]
pub fn value() int { return 7 }
')!
	os.write_file(third, 'module first
const earlier = 2
pub struct Marker { value int }
pub interface Reader {
\t@[unsafe]
\tread() int
}
')!
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_files([first, second, third])
	assert p.diagnostics.len == 0, p.diagnostics.str()
	// The resolver splices implicit imports into the stream, outside file children.
	a.add_node(flat.Node{ kind: .import_decl, value: 'sync', typ: flat.source_type_id('sync') })
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	names := ['first', 'second']
	order := ['first.earlier', 'first.later']
	headers := module_headers_with_const_order(a, &tc, names, root, map[string]string{}, order)
	assert headers.len == 2
	for name in names {
		assert headers[name] == module_header_with_const_order(a, &tc, name, root, map[string]string{}, order)
	}
	assert headers['first'].contains('@[inline]')
	assert headers['first'].contains('identity[T]')
	assert headers['first'].contains('Marker')
	assert headers['first'].contains('\t@[unsafe]\n\tread() int')
	assert headers['first'].contains('import sync')
	assert !headers['second'].contains('sync')
	assert !headers['first'].contains('deprecated')
	assert headers['second'].contains('deprecated')
	assert !headers['second'].contains('Marker')
	earliest := headers['first'].index('earlier') or { panic(headers['first']) }
	latest := headers['first'].index('later') or { panic(headers['first']) }
	assert earliest < latest
}

// A header is parsed again as V source: it must not contain the internal names.
fn test_header_spells_type_constants_as_the_source_does() ! {
	root := os.join_path(os.vtmp_dir(), 'v_type_constant_header_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'limits.v')
	os.write_file(path, "module limits
pub struct Limits {}
pub const Limits.max = 4
pub const Limits.half = Limits.max / 2
pub const Limits.text = 'x@of@Y'
pub fn buffer() [Limits.max]int { return [Limits.max]int{} }
")!
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_files([path])
	p.lower_imported_features()
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	header := module_header(a, &tc, 'limits', root, map[string]string{})
	assert header.contains('pub const Limits.max = 4'), header
	assert header.contains('pub const Limits.half = Limits.max / 2'), header
	assert header.contains('[Limits.max]int'), header
	assert header.contains("'x@of@Y'"), header
	assert !header.contains('@of@Limits'), header
}

fn test_header_const_order_keeps_stored_values_in_stable_declaration_slots() ! {
	root := os.join_path(os.vtmp_dir(), 'v_header_const_slots_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'stable.v')
	os.write_file(source, 'module stable
pub const startup = stored_value()
pub fn stored_value() []int { return [7] }
pub const later = read_earlier() + 1
pub fn between() {}
pub const fixed = [u8(1), 2]!
const (
	mixed_store = [u8(3), 4]!
	mixed_value = 19
)
pub const earlier = 41
pub fn read_earlier() int { return earlier }
')!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	// Rebuilding a dependency exposes helper bodies that warm headers omit.
	// Only the ranks of values whose initializers are omitted may change here.
	first_order := ['stable.startup', 'stable.earlier', 'stable.mixed_value', 'stable.fixed',
		'stable.later', 'stable.mixed_store']
	second_order := ['stable.mixed_store', 'stable.fixed', 'stable.earlier', 'stable.mixed_value',
		'stable.later', 'stable.startup']
	first := module_header_with_const_order(a, &tc, 'stable', root, map[string]string{}, first_order)
	second := module_header_with_const_order(a, &tc, 'stable', root, map[string]string{}, second_order)
	assert first == second, 'stored constant ranks changed the declaration header'
	assert header_signature(first) == header_signature(second)
	assert first.contains('pub const startup []int'), first
	assert first.contains('pub const fixed [2]u8'), first
	// A primitive expression retains its helper call in the header. Its required
	// initialization order must still survive when the helper body is omitted.
	assert first.contains('pub const later = read_earlier() + 1'), first
	earlier := first.index('pub const earlier = 41') or { panic(first) }
	later := first.index('pub const later = ') or { panic(first) }
	assert earlier < later
	assert !first.contains('return earlier'), first
	header_path := os.join_path(root, 'stable.vh')
	os.write_file(header_path, first)!
	mut warm_parser := parser.Parser.new(pref.new_preferences())
	warm_ast := warm_parser.parse_file(header_path)
	assert warm_parser.diagnostics.len == 0, warm_parser.diagnostics.str()
	mut warm_tc := types.TypeChecker.new(warm_ast)
	warm_tc.collect(warm_ast)
	warm := module_header_with_const_order(warm_ast, &warm_tc, 'stable', root,
		map[string]string{}, ['stable.earlier', 'stable.mixed_value', 'stable.later'])
	assert warm == first, 'typed cached constants changed the reserialized header'
	assert header_signature(first.replace('earlier = 41', 'earlier = 43')) != header_signature(first)
}

fn test_header_selects_a_symbol_that_two_files_import_once() ! {
	root := os.join_path(os.vtmp_dir(), 'v_header_selective_imports_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	first := os.join_path(root, 'first.v')
	second := os.join_path(root, 'second.v')
	os.write_file(first, 'module joined
import strings { new_builder }
pub fn one() string { mut b := new_builder(1) return b.str() }
')!
	os.write_file(second, 'module joined
import strings as s { new_builder, Builder }
pub fn two() Builder { return new_builder(2) }
')!
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_files([first, second])
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	header := module_header_with_const_order(a, &tc, 'joined', root, map[string]string{}, []string{})
	imports := header.split_into_lines().filter(it.starts_with('import '))
	assert imports == ['import strings { new_builder }', 'import strings as s { Builder }'], header
}

fn test_header_preserves_first_nominal_declarations_across_files() ! {
	root := os.join_path(os.vtmp_dir(), 'v_header_nominal_dedup_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	first := os.join_path(root, 'first.v')
	second := os.join_path(root, 'second.v')
	os.write_file(first, 'module joined
pub struct Record { first_field int }
pub enum Choice { first_choice }
pub type Number = int
pub interface Reader { first_method() int }
')!
	os.write_file(second, 'module joined
pub struct Record { second_field string }
pub enum Choice { second_choice }
pub type Number = string
pub interface Reader { second_method() string }
')!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_files([first, second])
	assert p.diagnostics.len == 0, p.diagnostics.str()
	tc := types.TypeChecker.new(a)
	header := module_header_with_const_order(a, &tc, 'joined', root, map[string]string{}, []string{})
	for declaration in ['struct Record', 'enum Choice', 'type Number', 'interface Reader'] {
		assert header.count(declaration) == 1, header
	}
	assert header.contains('first_field int'), header
	assert header.contains('first_choice'), header
	assert header.contains('type Number = int'), header
	assert header.contains('first_method() int'), header
	assert !header.contains('second_'), header
	assert !header.contains('type Number = string'), header
	struct_pos := header.index('struct Record') or { panic(header) }
	enum_pos := header.index('enum Choice') or { panic(header) }
	type_pos := header.index('type Number') or { panic(header) }
	interface_pos := header.index('interface Reader') or { panic(header) }
	assert struct_pos < enum_pos && enum_pos < type_pos && type_pos < interface_pos, header
}

fn test_nominal_declaration_keys_preserve_kind_and_exact_name() {
	mut seen := map[u64]bool{}
	for kind in [flat.NodeKind.struct_decl, .enum_decl, .type_decl, .interface_decl] {
		for name in ['', 'Shared', 'other.Shared'] {
			node := flat.Node{ kind: kind, value: name }
			key := nominal_decl_key(node)
			assert key != 0
			assert key !in seen
			seen[key] = true
			assert nominal_decl_key(flat.Node{ kind: kind, value: name.clone() }) == key
		}
	}
	assert nominal_decl_key(flat.Node{ kind: .fn_decl, value: 'Shared' }) == 0
	assert nominal_decl_key(flat.Node{ kind: .import_decl, value: 'Shared' }) == 0
}

fn test_headers_keep_the_implicit_imports_of_each_other() {
	declarations := 'module first\n\npub fn value() int\n\n'
	mapped := '#line 3 "/first.v"\npub fn mapped() int {\n\treturn 1\n}\n\n'
	plain := declarations + mapped
	synced := declarations + 'import sync\n\n' + mapped
	closure := '\nimport builtin.closure as __v_builtin_closure_runtime\n'
	for header in [plain, synced, plain + closure, synced + closure] {
		rest, _ := split_implicit_imports(header)
		assert rest == plain, header
		assert headers_declare_the_same(header, plain)
	}
	// The cached text stays when it has all that the build found.
	assert header_with_implicit_imports_of(synced + closure, plain) == synced + closure
	assert header_with_implicit_imports_of(synced, synced) == synced
	assert header_with_implicit_imports_of(synced + closure, synced) == synced + closure
	// The build found one that the cached header does not have.
	assert header_with_implicit_imports_of(plain, synced) == synced
	embedded := declarations + 'import v.embed_file\n\n' + mapped
	merged := header_with_implicit_imports_of(synced, embedded)
	assert merged == embedded + '\nimport sync\n'
	assert headers_declare_the_same(merged, plain)
	// What it merged is what every other build finds then.
	for header in [plain, synced, embedded] {
		assert header_with_implicit_imports_of(merged, header) == merged
	}
	assert !headers_declare_the_same(plain, declarations)
	assert !headers_declare_the_same(plain, plain.replace('value', 'other'))
}

fn test_header_names_the_types_of_its_module_in_one_way() ! {
	root := os.join_path(os.vtmp_dir(), 'v_header_own_types_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'records.v')
	os.write_file(source, 'module records
pub struct Pair { left int }
pub struct Box[T] { value T }
pub enum Kind { one }
pub type Any = Pair | int
pub const pair = Pair{}
pub const pairs = [Pair{}]!
pub const list = [Pair{}]
pub const kinds = {
	"one": Kind.one
}
pub const box = Box[Pair]{}
')!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	// What the checker looked at last decides how it spells a type.
	mut headers := []string{}
	for current in ['records', 'main', ''] {
		tc.cur_module = current
		headers << module_header_with_const_order(a, &tc, 'records', root, map[string]string{}, [])
	}
	assert headers[0].contains('pub const pair records.Pair\n'), headers[0]
	assert headers[0].contains('pub const pairs [1]records.Pair\n'), headers[0]
	assert headers[0].contains('pub const list []records.Pair\n'), headers[0]
	assert headers[1] == headers[0]
	assert headers[2] == headers[0]
	for name, expected in {
		'Pair':                    'records.Pair'
		'records.Pair':            'records.Pair'
		'?&Pair':                  '?&records.Pair'
		'map[string]Any':          'map[string]records.Any'
		'Box[Pair, other.Pair]':   'records.Box[records.Pair, other.Pair]'
		'fn (Kind, IError) !Pair': 'fn (records.Kind, IError) !records.Pair'
		'[size]Pair':              '[size]records.Pair'
		'thread Pair':             'thread records.Pair'
		'XPair':                   'XPair'
		'C.Pair':                  'C.Pair'
	} {
		assert type_name_with_module(&tc, name, 'records') == expected, name
	}
}

fn test_cached_global_source_ids_preserve_lookup_order_and_header_syntax() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.file_scope.insert_id(flat.source_type_id('value'), 'value', types.Type(types.u8_))
	tc.file_scope.insert_id(flat.source_type_id('mod.value'), 'mod.value', types.Type(types.u16_))
	tc.file_scope.insert_id(flat.source_type_id('mod.inferred'), 'mod.inferred', tc.parse_resolution_type(flat.source_type_id('[3]u16')))
	tc.file_scope.insert_id(flat.source_type_id('mod.unset'), 'mod.unset', types.Type(types.none_))
	assert cached_global_source_type_id(&tc, 'mod', 'value') == flat.source_type_u8
	assert cached_global_source_type_id(&tc, 'mod', 'missing') == 0
	assert cached_global_source_type_id(&tc, 'mod', 'unset') == flat.source_type_voidptr

	fields := [a.add_node(flat.Node{
		kind:  .field_decl
		value: 'explicit'
		typ:   flat.source_type_id('[2]u8')
	}), a.add_node(flat.Node{
		kind:  .field_decl
		value: 'inferred'
	}), a.add_node(flat.Node{
		kind:  .field_decl
		value: 'unset'
	}), a.add_node(flat.Node{
		kind:  .field_decl
		value: 'missing'
	})]
	start := a.children.len
	a.children << fields
	node_id := a.add_node(flat.Node{
		kind:           .global_decl
		children_start: i32(start)
		children_count: flat.child_count(fields.len)
	})
	text := global_text(&a, &tc, 'mod', a.nodes[int(node_id)])
	assert text == '__global (\n\texplicit [2]u8\n\tinferred [3]u16\n\tunset voidptr\n\tmissing\n)'
}

fn test_cached_expression_spelling_matches_legacy_type_operand_storage() {
	mut a := flat.FlatAst.new()
	for kind in [flat.NodeKind.struct_init, .map_init, .array_init, .sizeof_expr] {
		text := match kind {
			.struct_init { 'dep.Record' }
			.map_init { 'map[string]dep.Record' }
			.array_init { '[]dep.Record' }
			else { 'dep.Record' }
		}
		id := a.add_node(flat.Node{ kind: kind, source_value: flat.source_type_id(text) })
		canonical := expr_text(&a, id)
		assert canonical.len > 0
		a.nodes[int(id)].source_value = 0
		a.nodes[int(id)].value = text
		assert expr_text(&a, id) == canonical
	}
	id := a.add_node(flat.Node{
		kind:         .struct_init
		source_value: flat.source_type_id('dep.SourceName')
		typ:          flat.source_type_id('dep.CheckedName')
	})
	assert expr_text(&a, id) == 'dep.SourceName{}'
}

const object_lease_test_dir = 'V3_TEST_OBJECT_LEASE_DIR'

fn testsuite_begin() {
	root := os.getenv(object_lease_test_dir)
	if root == '' {
		return
	}
	manager := Manager{ dir: os.join_path(root, 'config'), enabled: true }
	mut lease := manager.begin_object_cache_build() or { exit(2) }
	os.write_file(os.join_path(root, 'reader-ready'), '') or { exit(3) }
	for _ in 0 .. 3000 {
		if os.exists(os.join_path(root, 'release-reader')) {
			lease.release()
			exit(0)
		}
		time.sleep(10 * time.millisecond)
	}
	exit(4)
}

fn test_retired_objects_are_reclaimed_after_the_last_reader_releases_them() ! {
	root := os.join_path(os.vtmp_dir(), 'v_object_variant_gc_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer { os.rmdir_all(root) or {} }
	manager := Manager{ dir: os.join_path(root, 'config'), enabled: true }
	mut writer := manager.begin_object_cache_build()!
	source := os.join_path(root, 'foo.v')
	os.write_file(source, 'module foo\n')!
	mut entries := []Entry{}
	for i in 0 .. max_object_variants + 3 {
		header := os.join_path(root, 'header_${i}.h')
		os.write_file(header, '#define VALUE ${i}\n')!
		inputs := {
			header: file_signature(header)
		}
		entry := manager.object_publish_entry('foo', [source], 'flags', inputs)
		os.write_file(entry.object, 'object ${i}')!
		os.write_file(entry.c_source, 'source ${i}')!
		manager.write_object_stamp(entry, 'foo', [source], inputs, 'flags')!
		entries << entry
	}
	assert manager.object_variant_keys('foo', [source], 'flags').len == max_object_variants

	// Retired artifacts may also have a hard link in the shared pool.
	pool := os.join_path(root, '.shared_objects')
	os.mkdir_all(pool)!
	key := sha256.hexhash('retired')
	pool_base := os.join_path(pool, key)
	os.link(entries[0].object, pool_base + '.o') or { os.cp(entries[0].object, pool_base + '.o')! }
	os.link(entries[0].c_source, pool_base + '.c') or { os.cp(entries[0].c_source, pool_base + '.c')! }
	os.write_file(pool_base + '.sha256', 'stamp')!
	os.write_file(entries[0].object + '.pool', key)!

	mut reader := os.new_process(os.executable())
	mut environment := os.environ()
	environment[object_lease_test_dir] = root
	reader.set_environment(environment)
	reader.run()
	defer {
		if reader.is_alive() {
			reader.signal_kill()
		}
		reader.close()
	}
	ready := os.join_path(root, 'reader-ready')
	reader_wait := time.new_stopwatch()
	for reader_wait.elapsed() < 5 * time.second {
		if os.exists(ready) || !reader.is_alive() {
			break
		}
		time.sleep(time.millisecond)
	}
	assert os.exists(ready)
	writer.release()
	mut next_build := manager.begin_object_cache_build()!
	assert os.exists(entries[0].object)
	assert os.exists(pool_base + '.o')
	next_build.release()

	os.write_file(os.join_path(root, 'release-reader'), '')!
	reader.wait()
	assert reader.code == 0
	mut final_build := manager.begin_object_cache_build()!
	defer { final_build.release() }
	assert !os.exists(pool_base + '.o')
	assert !os.exists(pool_base + '.c')
	assert !os.exists(pool_base + '.sha256')
	assert !os.exists(entries[0].object + '.pool')

	for entry in entries[..3] {
		assert !os.exists(entry.object)
		assert !os.exists(entry.object_stamp)
		assert !os.exists(entry.c_source)
	}
	for entry in entries[3..] {
		assert os.exists(entry.object)
		assert os.exists(entry.object_stamp)
		assert os.exists(entry.c_source)
	}
}

fn test_gnu_extension_typedefs_and_declarations_remain_replicable() ! {
	source := '__extension__ typedef struct {
    long long quot;
    long long rem;
} GnuDiv;
__extension__ /* a declaration marker */ __extension__
typedef unsigned long long GnuBuffer[22];
__extension__ extern long long gnu_result(GnuDiv value);
'
	header := declaration_header(source)
	assert header == source
	assert c_source_is_replicable(source)
	declared_types := c_source_type_declarations(source)
	assert declared_types.contains('GnuDiv')
	assert declared_types.contains('GnuBuffer')
	assert !declared_types.contains('gnu_result')
	cc := os.find_abs_path_of_executable('cc') or { return }
	dir := os.join_path(os.vtmp_dir(), 'gnu_extension_declarations_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'declarations.c')
	os.write_file(path, header + 'GnuDiv value;\nGnuBuffer buffer;\n')!
	checked := os.exec([cc, '-std=c99', '-pedantic-errors', '-fsyntax-only', path])
	assert checked.exit_code == 0, checked.output
}

fn test_gnu_extension_definitions_and_static_state_are_not_replicable() {
	for source in ['__extension__ int exported(void) { return 1; }\n', '__extension__ int state = 1;\n',
		'__extension__ static int state;\n',
		'__extension__ static inline int counter(void) { static int n; return ++n; }\n'] {
		assert !c_source_is_replicable(source), source
	}
}

fn test_gnu_extension_identifier_prefix_is_preserved() {
	source := 'typedef int __extension__type;\n__extension__type value = 1;\n'
	header := declaration_header(source)
	assert header.contains('extern __extension__type value;')
	assert !c_source_is_replicable(source)
}

fn test_c_struct_source_metadata_preserves_escaped_source_paths() {
	native_source := "C:\\project files\\quoted's\\native.c.v"
	owned_source := '/project/line\nbreak/owned.v'
	mut p := parser.Parser.new(pref.new_preferences())
	p.parse_text(native_source, 'module binding\npub struct C.Native {}\n')
	a := p.parse_text(owned_source, 'module binding\npub struct C.Owned {}\npub struct Ordinary {}\n')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	header := module_header_with_const_order(a, &tc, 'binding', '/project', map[string]string{},
		[]string{})
	sources := header_c_struct_sources(header)
	assert sources.len == 2
	assert sources['C.Native'] == native_source
	assert sources['C.Owned'] == owned_source
	assert header.split_into_lines().filter(it.starts_with(c_struct_source_marker)).len == 2
}

fn header_c_struct_sources_by_lines(header string) map[string]string {
	mut sources := map[string]string{}
	for line in header.split_into_lines() {
		if !line.starts_with(c_struct_source_marker) {
			continue
		}
		entry := line[c_struct_source_marker.len..]
		name := entry.all_before(' ')
		source := entry.all_after(' ')
		if name.starts_with('C.') && source.len > 0 && source != entry {
			sources[name] = cached_unescape_v_string(source)
		}
	}
	return sources
}

fn test_c_struct_source_metadata_is_read_from_marker_lines_only() {
	marker := c_struct_source_marker
	header := 'module m\r\n${marker}C.A ${escape_v_string('a.v')}\r\nx ${marker}C.B b.v\n' +
		'${marker}C.C ${escape_v_string('c.v')}\r${marker}Ordinary o.v\n${marker}C.E\n' +
		'${marker}${marker}C.F f.v\n\n${marker}C.D ${escape_v_string('d.v')}'
	sources := header_c_struct_sources(header)
	assert sources == header_c_struct_sources_by_lines(header)
	assert sources.keys() == ['C.A', 'C.C', 'C.D']
	assert sources['C.D'] == 'd.v'
	assert header_c_struct_sources('') == map[string]string{}
	assert header_c_struct_sources(marker) == map[string]string{}
}

// A header spells out the anonymous structs of the declarations it writes: the
// names the parser makes up for them have no declaration a dependent could read.
fn test_header_spells_out_anonymous_struct_types() ! {
	root := os.join_path(os.vtmp_dir(), 'cached_anonymous_aggregates_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'source.v')
	os.write_file(source, 'module foo

pub fn bar(params struct { name string }) string {
	return params.name
}

pub struct Holder {
pub:
	inner struct {
		count int = 3
		nested struct { flag bool }
	}
}
')!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut source_cache := map[string]string{}
	sources := anonymous_aggregate_sources(a, mut source_cache)
	mut texts := []string{}
	for node in a.nodes {
		if node.kind == .fn_decl && node.value == 'bar' {
			texts << fn_text(a, 'foo', node, false, []string{}, true)
		} else if node.kind == .struct_decl && node.value == 'Holder' {
			texts << struct_text(a, node, []string{}, true)
		}
	}
	assert texts.len == 2
	mut spelled := []string{}
	for text in texts {
		assert text.contains('AnonStruct_'), text
		spelled << spell_anonymous_aggregates(text, sources)
	}
	assert spelled[0].contains('params struct { name string }'), spelled[0]
	assert !spelled[0].contains('AnonStruct_'), spelled[0]
	assert spelled[1].contains('count int = 3'), spelled[1]
	assert spelled[1].contains('nested struct { flag bool }'), spelled[1]
	assert !spelled[1].contains('AnonStruct_'), spelled[1]
	header := os.join_path(root, 'cached.vh')
	os.write_file(header, 'module foo\n\n' + spelled.join('\n\n') + '\n')!
	mut cached_parser := parser.Parser.new(pref.new_preferences())
	cached_parser.parse_file(header)
	assert cached_parser.diagnostics.len == 0, cached_parser.diagnostics.str()
}

fn test_anonymous_aggregate_names_are_replaced_as_whole_names() {
	sources := {
		'AnonStruct_x_1': 'struct { a int }'
	}
	assert spell_anonymous_aggregates('fn f(a AnonStruct_x_1, b AnonStruct_x_10) []AnonStruct_x_1',
		sources) == 'fn f(a struct { a int }, b AnonStruct_x_10) []struct { a int }'
	assert spell_anonymous_aggregates('MyAnonStruct_x_1', sources) == 'MyAnonStruct_x_1'
}

fn test_cached_struct_fields_preserve_named_types_embeds_and_attributes() ! {
	root := os.join_path(os.vtmp_dir(), 'cached_struct_fields_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'source.v')
	os.write_file(source, 'module fields
pub struct Base { value int }
pub struct Fields {
	Base
	tagged int @[Tag("first", active: true); Tag("second", active: false)]
pub mut:
	i64 i64 @[json: "number"]
	string string @[deprecated: "use text"]
	bool bool
	u64 u64
	f32 f32
	f64 f64
	int int
	i8 i8
	u8 u8
	i16 i16
}
struct Private { string string }
')!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut headers := []string{}
	mut fields := []flat.Node{}
	for node in a.nodes {
		if node.kind == .struct_decl {
			headers << struct_text(a, node, []string{}, true)
		} else if node.kind == .field_decl {
			fields << node
		}
	}
	assert fields.len == 14
	header := os.join_path(root, 'cached.vh')
	os.write_file(header, 'module fields\n' + headers.join('\n'))!
	mut cached_parser := parser.Parser.new(pref.new_preferences())
	cached := cached_parser.parse_file(header)
	assert cached_parser.diagnostics.len == 0, cached_parser.diagnostics.str()
	mut index := 0
	for node in cached.nodes {
		if node.kind != .field_decl { continue }
		original := fields[index]
		assert node.value == original.value
		assert node.typ == original.typ
		assert node.generic_params() == original.generic_params()
		assert node.attribute_kinds_id() == original.attribute_kinds_id()
		index++
	}
	assert index == fields.len
}
