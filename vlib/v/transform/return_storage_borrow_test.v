// vtest batch: allowed
module transform

import os
import v.flat
import v.gen.c as cgen
import v.parser
import v.pref
import v.types

fn storage_borrow_fixture(mut t Transformer, name string, params []types.Type, summary []bool) {
	decl := t.a.add_node(flat.Node{ kind: .fn_decl, value: name })
	t.call_param_types_index_ready = true
	t.call_param_types_decl_index[name] = FnParamDeclRef{ idx: int(decl) }
	t.call_param_types_decl_cache[int(decl)] = params
	t.fixed_array_borrow_params[int(decl)] = summary
	t.tc.fn_param_types[name] = params
	t.tc.fn_ret_types[name] = types.Type(types.Pointer{ base_type: types.Type(types.int_) })
}

fn test_borrowed_storage_address_keeps_payload_aliases_and_self_references() {
	for proven in [false, true] {
		mut a := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&a)
		mut t := new_transformer(mut a, &tc, map[string]bool{})
		ptr := types.Type(types.Pointer{ base_type: types.Type(types.int_) })
		storage_borrow_fixture(mut t, 'borrow', [ptr], [proven])
		local := t.make_ident('local')
		tc.register_synth_type(local, types.Type(types.int_))
		address := t.make_prefix(.amp, local)
		tc.register_synth_type(address, ptr)
		call := t.make_call_typed('borrow', [address], flat.source_type_id('&int'))
		tc.register_synth_type(call, ptr)
		assert t.escape_aggregate_address_sources(call, map[string][]string{}, map[string]string{}) == if proven {
			[]string{}
		} else {
			['local']
		}
		// A copied aggregate can forward an embedded pointer despite borrowing its header.
		assert t.escape_aggregate_address_sources(call, {
			'local': ['pointee']
		}, map[string]string{}) == if proven {
			['pointee']
		} else {
			['pointee', 'local']
		}
		assert t.escape_aggregate_address_sources(call, {
			'local': ['local']
		}, map[string]string{}) == ['local']
	}
}

fn test_borrowed_storage_only_strips_the_explicit_address_layer() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	ptr := types.Type(types.Pointer{ base_type: types.Type(types.int_) })
	storage_borrow_fixture(mut t, 'borrow', [ptr], [true])
	owner := t.make_ident('owner')
	tc.register_synth_type(owner, types.Type(types.Struct{ name_id: flat.source_type_id('Owner') }))
	field := t.make_selector(owner, 'pointer', flat.source_type_id('&int'))
	tc.register_synth_type(field, ptr)
	address := t.make_prefix(.amp, field)
	tc.register_synth_type(address, types.Type(types.Pointer{ base_type: ptr }))
	call := t.make_call_typed('borrow', [address], flat.source_type_id('&int'))
	tc.register_synth_type(call, ptr)
	assert t.escape_aggregate_address_sources(call, {
		'owner': ['pointee']
	}, map[string]string{}) == ['pointee', 'owner']
	// A pointer alias is not an explicit address. Keep its existing conservative provenance.
	pointer := t.make_ident('p')
	tc.register_synth_type(pointer, ptr)
	alias_call := t.make_call_typed('borrow', [pointer], flat.source_type_id('&int'))
	tc.register_synth_type(alias_call, ptr)
	assert t.escape_aggregate_address_sources(alias_call, {
		'p': ['local']
	}, map[string]string{}) == ['local']
}

fn test_borrowed_storage_dereference_and_scalar_fields_keep_original_provenance() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	ptr := types.Type(types.Pointer{ base_type: types.Type(types.int_) })
	storage_borrow_fixture(mut t, 'borrow', [ptr], [true])
	pointer := t.make_ident('pointer')
	tc.register_synth_type(pointer, ptr)
	deref := t.make_prefix(.mul, pointer)
	tc.register_synth_type(deref, types.Type(types.int_))
	owner := t.make_ident('owner')
	tc.register_synth_type(owner, types.Type(types.Struct{ name_id: flat.source_type_id('Owner') }))
	field := t.make_selector(owner, 'encoded', flat.source_type_id('int'))
	tc.register_synth_type(field, types.Type(types.int_))
	for operand in [deref, field] {
		address := t.make_prefix(.amp, operand)
		tc.register_synth_type(address, ptr)
		call := t.make_call_typed('borrow', [address], flat.source_type_id('&int'))
		tc.register_synth_type(call, ptr)
		assert t.escape_aggregate_address_sources(call, {
			'pointer': ['stack']
			'owner':   ['stack']
		}, map[string]string{}) == if operand == deref {
			['stack']
		} else {
			['stack', 'owner']
		}
	}
	// An identifier's recorded provenance also covers pointer-encoded scalars.
	encoded := t.make_ident('encoded')
	tc.register_synth_type(encoded, types.Type(types.int_))
	address := t.make_prefix(.amp, encoded)
	tc.register_synth_type(address, ptr)
	call := t.make_call_typed('borrow', [address], flat.source_type_id('&int'))
	tc.register_synth_type(call, ptr)
	assert t.escape_aggregate_address_sources(call, {
		'encoded': ['stack']
	}, map[string]string{}) == ['stack']
}

fn test_unknown_function_values_arity_and_nested_calls_stay_conservative() {
	for mode in ['known', 'unknown', 'fn_value', 'lexical_shadow', 'arity', 'nested'] {
		mut a := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&a)
		mut t := new_transformer(mut a, &tc, map[string]bool{})
		ptr := types.Type(types.Pointer{ base_type: types.Type(types.int_) })
		if mode != 'unknown' {
			storage_borrow_fixture(mut t, 'borrow', [ptr], [true])
		}
		if mode == 'fn_value' {
			t.set_var_type('borrow', flat.source_type_id('fn (&int) &int'))
		}
		local := t.make_ident('local')
		tc.register_synth_type(local, types.Type(types.int_))
		address := t.make_prefix(.amp, local)
		tc.register_synth_type(address, ptr)
		mut args := [address]
		if mode == 'arity' { args << address }
		mut call := t.make_call_typed('borrow', args, flat.source_type_id('&int'))
		tc.register_synth_type(call, ptr)
		if mode == 'lexical_shadow' {
			shadow := t.make_decl_assign('borrow', t.make_ident('callback'))
			body := t.make_block([shadow, call])
			start := a.children.len
			a.children << body
			a.add_node(flat.Node{ kind: .fn_decl, value: 'caller', children_start: start, children_count: 1 })
		}
		if mode == 'nested' {
			call = t.make_call_typed('unknown_outer', [call], flat.source_type_id('&int'))
			tc.register_synth_type(call, ptr)
		}
		assert t.escape_aggregate_address_sources(call, map[string][]string{}, map[string]string{}) == if mode in [
			'known',
			'nested',
		] {
			[]string{}
		} else {
			['local']
		}, mode
	}
}

fn test_reference_receiver_borrows_only_its_storage_and_dynamic_interfaces_are_conservative() {
	for is_interface in [false, true] {
		mut a := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&a)
		mut t := new_transformer(mut a, &tc, map[string]bool{})
		receiver_type := if is_interface {
			types.Type(types.Interface{ name_id: flat.source_type_id('Owner') })
		} else {
			types.Type(types.Struct{ name_id: flat.source_type_id('Owner') })
		}
		ptr := types.Type(types.Pointer{ base_type: types.Type(types.int_) })
		storage_borrow_fixture(mut t, 'Owner.read', [
			types.Type(types.Pointer{ base_type: receiver_type }),
			ptr,
		], [true, true])
		receiver := t.make_ident('owner')
		t.set_var_type('owner', flat.source_type_id('Owner'))
		tc.register_synth_type(receiver, receiver_type)
		callee := t.make_selector(receiver, 'read', 0)
		local := t.make_ident('local')
		tc.register_synth_type(local, types.Type(types.int_))
		address := t.make_prefix(.amp, local)
		tc.register_synth_type(address, ptr)
		start := a.children.len
		a.children << [callee, address]
		call := a.add_node(flat.Node{ kind: .call, children_start: start, children_count: 2 })
		tc.register_synth_type(call, ptr)
		t.set_resolved_call_entry(int(call), 'Owner.read')
		assert t.escape_aggregate_address_sources(call, map[string][]string{}, map[string]string{}) == if is_interface {
			['local']
		} else {
			[]string{}
		}
		assert t.escape_aggregate_address_sources(call, {
			'owner': ['payload']
		}, map[string]string{}) == if is_interface {
			['payload', 'local']
		} else {
			['payload']
		}
	}
}

const storage_borrow_source = 'module main
struct Entry { value int }
struct Tree { entries []Entry }
struct Payload { pointer &int }
struct Holder { inner Payload }
fn extract(copy Payload) &int { return copy.pointer }
fn (holder &Holder) copy_payload() &int { return extract(holder.inner) }
fn payload_snapshot(value int) &int {
 local := value
 holder := Holder{inner: Payload{pointer: &local}}
 return holder.copy_payload()
}
fn (tree &Tree) index(node &Entry) int { return node.value }
fn (tree &Tree) child_node(node &Entry) &Entry {
 id := tree.index(node)
 return unsafe { &tree.entries[id] }
}
fn (tree &Tree) type_reference(node &Entry) &Entry {
 if node.value == 0 { return unsafe { &tree.entries[0] } }
 return unsafe { &tree.entries[1] }
}
fn (tree &Tree) copied_payload(node &Entry) &Entry {
 _ = node.value
 return tree.child_node(node)
}
fn identity(node &Entry) &Entry { return node }
fn inline_address(node &Entry) &int { return &node.value }
fn snapshot_lookup(tree &Tree, node Entry) &Entry { return tree.child_node(&node) }
fn snapshot_type(tree &Tree, node Entry) &Entry { return tree.type_reference(&node) }
fn snapshot_identity(node Entry) &Entry { return identity(&node) }
fn main() {}
'

fn test_borrowed_snapshot_pointer_results_remove_boxes_but_identity_remains_boxed() {
	path := os.join_path(os.vtmp_dir(), 'return_storage_borrow_${os.getpid()}.v')
	os.write_file(path, storage_borrow_source)!
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.skip_generics = true
	t.cur_module = 'main'
	t.cur_file = path
	t.transformed_fns = []bool{len: a.nodes.len}
	t.prepare()
	mut used := map[string]bool{}
	for i, node in a.nodes {
		if node.kind == .fn_decl {
			used[node.value] = true
			if node.value in ['Tree.child_node', 'Tree.type_reference', 'Tree.copied_payload'] {
				assert t.fixed_array_borrow_params[i] == [false, true], '${node.value}: ${t.fixed_array_borrow_params[i]}'
			}
			if node.value == 'Holder.copy_payload' {
				assert t.fixed_array_borrow_params[i] == [true]
			}
			if node.value in ['identity', 'inline_address'] {
				assert t.fixed_array_borrow_params[i].len == 0
			}
		}
	}
	t.transform_all()
	assert t.monomorph_errors.len == 0, t.monomorph_errors.str()
	mut gen := cgen.FlatGen.new()
	generated := gen.gen_with_used(a, used, &tc)
	for name in ['snapshot_lookup', 'snapshot_type'] {
		assert generated.contains('${name}(')
		body := generated.all_after_last('${name}(').all_after('{').all_before('\n}')
		assert !body.contains('memdup'), '${name}: ${body}'
		assert !body.contains('__heap_value_param'), '${name}: ${body}'
	}
	identity_body := generated.all_after_last('snapshot_identity(').all_after('{').all_before('\n}')
	assert identity_body.contains('memdup('), identity_body
	payload_body := generated.all_after_last('payload_snapshot(').all_after('{').all_before('\n}')
	assert payload_body.contains('memdup('), payload_body
}

const call_storage_borrow_result_source = 'module main
struct Row { payload []u8 }
struct Cols { n int; idx [16]int }
struct Payload { pointer &int }
struct Envelope { inner Payload }
struct Sink { mut: pointer &int = unsafe { nil } }
fn (row Row) at(i int) !u8 {
 if i < 0 || i >= row.payload.len { return error("no column") }
 return row.payload[i]
}
fn (cols &Cols) is_zero(row Row) !bool { return row.at(cols.idx[0])! == 0 }
fn zero_from_cols(cols &Cols, row Row) !bool { return row.at(cols.idx[0])! == 0 }
fn resolve_cols() !Cols { return Cols{n: 1} }
fn read_receiver(row Row) int {
 cols := Cols{n: 1}
 zero := cols.is_zero(row) or { return -1 }
 return if zero { 0 } else { 1 }
}
fn read_argument(row Row) int {
 cols := Cols{n: 1}
 zero := zero_from_cols(cols, row) or { return -1 }
 return if zero { 0 } else { 1 }
}
fn read_unwrapped(row Row) int {
 cols := resolve_cols() or { return -1 }
 zero := cols.is_zero(row) or { return -1 }
 return if zero { 0 } else { 1 }
}
fn (cols &Cols) slice(row Row) ![]u8 {
 index := cols.idx[0]
 _ = row.at(index)!
 return row.payload[index..]
}
fn read_slice(row Row) []u8 {
 cols := Cols{n: 1}
 _ = row.at(0) or { return []u8{} }
 return cols.slice(row) or { return []u8{} }
}
fn (cols &Cols) slice_direct(row Row) ![]u8 {
 _ = row.at(cols.idx[0])!
 return row.payload[cols.idx[0]..]
}
fn read_slice_direct(row Row) []u8 {
 cols := Cols{n: 1}
 _ = row.at(0) or { return []u8{} }
 return cols.slice_direct(row) or { return []u8{} }
}
fn retain_copy(copy Payload, mut sink Sink) !bool {
 sink.pointer = copy.pointer
 return true
}
fn (envelope &Envelope) retain(mut sink Sink) !bool {
 return retain_copy(envelope.inner, mut sink)
}
fn retain_payload(value int, mut sink Sink) {
 local := value
 envelope := Envelope{inner: Payload{pointer: &local}}
 _ = envelope.retain(mut sink) or { return }
}
fn retain_argument(mut envelope Envelope, mut sink Sink) !bool {
 return retain_copy(envelope.inner, mut sink)
}
fn retain_indirect_receiver(value int, mut sink Sink) {
 local := value
 envelope := Envelope{inner: Payload{pointer: &local}}
 alias := &envelope
 _ = (*alias).retain(mut sink) or { return }
}
fn retain_indirect_argument(value int, mut sink Sink) {
 local := value
 mut envelope := Envelope{inner: Payload{pointer: &local}}
 alias := &envelope
 _ = retain_argument(mut *alias, mut sink) or { return }
}
fn retain_loop_receiver(value int, mut sink Sink) {
 local := value
 mut items := [Envelope{inner: Payload{pointer: &local}}]!
 for mut item in items {
  _ = item.retain(mut sink) or { return }
 }
}
fn retain_loop_argument(value int, mut sink Sink) {
 local := value
 mut items := [Envelope{inner: Payload{pointer: &local}}]!
 for mut item in items {
  _ = retain_argument(mut item, mut sink) or { return }
 }
}
fn retain_receiver(cols &Cols) !&Cols { return cols }
fn escaping_receiver() &Cols {
 cols := Cols{n: 1}
 return retain_receiver(cols) or { panic("unreachable") }
}
fn main() {
 mut sink := Sink{}
 retain_payload(11, mut sink)
 assert *sink.pointer == 11
 retain_indirect_receiver(12, mut sink)
 assert *sink.pointer == 12
 retain_indirect_argument(13, mut sink)
 assert *sink.pointer == 13
 retain_loop_receiver(14, mut sink)
 assert *sink.pointer == 14
 retain_loop_argument(15, mut sink)
 assert *sink.pointer == 15
}
'

fn call_storage_borrow_result_function_body(generated string, name string) string {
	headers := generated.split_into_lines().filter((it.contains(' ${name}(') || it.contains(' main__${name}(')) && it.ends_with(' {'))
	assert headers.len == 1, name
	return generated.all_after(headers[0]).all_before('\n}')
}

fn test_consumed_result_keeps_proven_storage_borrows_without_losing_embedded_aliases() {
	path := os.join_path(os.vtmp_dir(), 'call_storage_borrow_result_${os.getpid()}.v')
	os.write_file(path, call_storage_borrow_result_source)!
	defer { os.rm(path) or {} }
	for parallel in [false, true] {
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.check_semantics()
		assert tc.errors.len == 0, tc.errors.str()
		mut t := new_transformer(mut a, &tc, map[string]bool{})
		t.parallel_enabled = parallel
		t.scope_parallel_workers = true
		t.skip_generics = true
		t.cur_module = 'main'
		t.cur_file = path
		t.transformed_fns = []bool{len: a.nodes.len}
		t.prepare_with_pre_scans()
		mut used := map[string]bool{}
		for i, node in a.nodes {
			if node.kind != .fn_decl { continue }
			used[node.value] = true
			if node.value in ['Cols.is_zero', 'zero_from_cols', 'Cols.slice', 'Cols.slice_direct',
				'Envelope.retain', 'retain_argument'] {
				summary := t.fixed_array_borrow_params[i] or { []bool{} }
				assert summary.len > 0, node.value
				assert summary[0], node.value
			}
		}
		t.transform_all()
		assert t.monomorph_errors.len == 0, t.monomorph_errors.str()
		mut gen := cgen.FlatGen.new()
		generated := gen.gen_with_used(a, used, &tc)
		for name in ['read_receiver', 'read_argument', 'read_unwrapped', 'read_slice',
			'read_slice_direct'] {
			body := call_storage_borrow_result_function_body(generated, name)
			assert !body.contains('memdup'), '${name}: ${body}'
		}
		for name in ['retain_payload', 'retain_indirect_receiver', 'retain_indirect_argument',
			'retain_loop_receiver', 'retain_loop_argument', 'escaping_receiver'] {
			body := call_storage_borrow_result_function_body(generated, name)
			if name.starts_with('retain_') {
				assert body.split_into_lines().any(it.contains('local =') && it.contains('memdup(')), body
			} else {
				// `Cols` holds no pointers.
				assert body.contains('memdup_noscan('), '${name}: ${body}'
			}
		}
	}
	run := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', 'run', path])
	assert run.exit_code == 0, run.output
}

fn test_imported_result_borrow_has_no_per_call_heap_allocation() {
	root := os.join_path(os.vtmp_dir(), 'imported_result_borrow_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'storagecols'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "borrow_fixture" }')!
	os.write_file(os.join_path(root, 'storagecols', 'cols.v'), 'module storagecols
pub struct Row { pub: payload []u8 }
pub struct Cols { idx [16]int }
fn (row Row) at(i int) !u8 {
 if i >= row.payload.len { return error("no column") }
 return row.payload[i]
}
pub fn (cols &Cols) is_zero(row Row) !bool { return row.at(cols.idx[0])! == 0 }
pub fn zero(cols &Cols, row Row) !bool { return row.at(cols.idx[0])! == 0 }
pub fn resolve() !Cols { return Cols{} }
')!
	os.write_file(os.join_path(root, 'main.v'), 'module main
import storagecols
@[noinline]
fn read_method(row storagecols.Row) int {
 cols := storagecols.Cols{}
 zero := cols.is_zero(row) or { return -1 }
 return if zero { 0 } else { 1 }
}
@[noinline]
fn read_parameter(row storagecols.Row) int {
 cols := storagecols.Cols{}
 zero := storagecols.zero(cols, row) or { return -1 }
 return if zero { 0 } else { 1 }
}
@[noinline]
fn read_or(row storagecols.Row) int {
 cols := storagecols.resolve() or { return -1 }
 zero := cols.is_zero(row) or { return -1 }
 return if zero { 0 } else { 1 }
}
fn main() {
 one := storagecols.Row{payload: [u8(1)]}
 zero := storagecols.Row{payload: [u8(0)]}
 empty := storagecols.Row{}
 assert read_method(one) == 1
 assert read_parameter(one) == 1
 assert read_or(one) == 1
 assert read_method(zero) == 0
 assert read_parameter(zero) == 0
 assert read_or(zero) == 0
 assert read_method(empty) == -1
 assert read_parameter(empty) == -1
 assert read_or(empty) == -1
 before := gc_heap_usage().total_bytes
 mut sum := 0
 for _ in 0 .. 2000 {
  sum += read_method(one) + read_parameter(one) + read_or(one)
 }
 assert gc_heap_usage().total_bytes == before
 assert sum == 6000
}
')!
	main := os.join_path(root, 'main.v')
	program := os.join_path(root, 'borrow')
	run := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', '-b', 'c', '-o',
		program, 'run', main])
	assert run.exit_code == 0, run.output
	generated := os.read_file('${program}.c')!
	for name in ['read_method', 'read_parameter', 'read_or'] {
		body := call_storage_borrow_result_function_body(generated, name)
		assert !body.contains('memdup'), '${name}: ${body}'
	}
}

// Issue #32124: a local is kept on the stack when it is handed, as `&local`, to
// a storage-borrowing parameter, or when its provenance reaches only callee
// parameters that relay it to narrow Result calls which retain nothing.

const storage_borrow_audit_source = 'module main
struct AuditPayload { pointer &int }
struct AuditEnvelope { inner AuditPayload }
struct AuditSink { mut: pointer &int = unsafe { nil } }
fn audit_extract(copy AuditPayload) &int { return copy.pointer }
fn audit_extract_optional(copy AuditPayload) ?&int { return copy.pointer }
fn audit_extract_result(copy AuditPayload) !&int { return copy.pointer }
fn audit_storage(input &AuditEnvelope) &int { return audit_extract(input.inner) }
fn audit_storage_optional(input &AuditEnvelope) ?&int { return audit_extract_optional(input.inner) }
fn audit_storage_result(input &AuditEnvelope) !&int { return audit_extract_result(input.inner) }
fn audit_storage_field(input &AuditEnvelope) &&int { return &input.inner.pointer }
fn audit_store_payload(input &AuditEnvelope, mut sink AuditSink) &int {
 sink.pointer = input.inner.pointer
 return sink.pointer
}
fn audit_direct(value int) &int {
 local := value
 payload := AuditEnvelope{inner: AuditPayload{pointer: &local}}
 return audit_storage(&payload)
}
fn audit_optional(value int) ?&int {
 local := value
 payload := AuditEnvelope{inner: AuditPayload{pointer: &local}}
 return audit_storage_optional(&payload)
}
fn audit_result(value int) !&int {
 local := value
 payload := AuditEnvelope{inner: AuditPayload{pointer: &local}}
 return audit_storage_result(&payload)
}
fn audit_field(value int) &&int {
 local := value
 payload := AuditEnvelope{inner: AuditPayload{pointer: &local}}
 return audit_storage_field(&payload)
}
fn audit_mutable_store(value int, mut sink AuditSink) &int {
 local := value
 payload := AuditEnvelope{inner: AuditPayload{pointer: &local}}
 return audit_store_payload(&payload, mut sink)
}
fn main() {}
'

fn test_storage_only_summary_keeps_real_embedded_aliases_through_return_wrappers() {
	path := os.join_path(os.vtmp_dir(), 'storage_borrow_audit_${os.getpid()}.v')
	os.write_file(path, storage_borrow_audit_source)!
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.skip_generics = true
	t.cur_module = 'main'
	t.cur_file = path
	t.transformed_fns = []bool{len: a.nodes.len}
	t.prepare()
	mut used := map[string]bool{}
	for i, node in a.nodes {
		if node.kind != .fn_decl {
			continue
		}
		used[node.value] = true
		if node.value in ['audit_storage', 'audit_storage_optional', 'audit_storage_result'] {
			assert t.fixed_array_borrow_params[i] == [true], '${node.value}: ${t.fixed_array_borrow_params[i]}'
		}
		if node.value in ['audit_storage_field', 'audit_store_payload'] {
			summary := t.fixed_array_borrow_params[i] or { []bool{} }
			assert summary.len == 0 || !summary[0], '${node.value}: ${summary}'
		}
	}
	t.transform_all()
	assert t.monomorph_errors.len == 0, t.monomorph_errors.str()
	mut gen := cgen.FlatGen.new()
	generated := gen.gen_with_used(a, used, &tc)
	for name in ['audit_direct', 'audit_optional', 'audit_result', 'audit_field', 'audit_mutable_store'] {
		assert generated.contains('${name}('), name
		body := generated.all_after_last('${name}(').all_after('{').all_before('\n}')
		mut local_is_boxed := false
		for line in body.split_into_lines() {
			if line.contains('local =') && line.contains('memdup(') {
				local_is_boxed = true
			}
		}
		assert local_is_boxed, '${name}: ${body}'
	}
	proof := os.getenv('STORAGE_BORROW_AUDIT_C')
	if proof.len > 0 {
		os.write_file(proof, generated)!
	}
}

fn test_storage_projection_rejects_nonidentifier_address_operands() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	value := t.make_ident('value')
	assert t.escape_storage_borrow_ident(value)
	paren := t.make_paren(value)
	assert t.escape_storage_borrow_ident(paren)
	field := t.make_selector(value, 'field', 0)
	assert !t.escape_storage_borrow_ident(field)
	deref := t.make_prefix(.mul, value)
	assert !t.escape_storage_borrow_ident(deref)
}

fn test_storage_summary_rejects_wrapped_indirect_callees() {
	for kind in [flat.NodeKind.index, .paren] {
		mut a := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&a)
		mut t := new_transformer(mut a, &tc, map[string]bool{})
		ptr := types.Type(types.Pointer{ base_type: types.Type(types.int_) })
		decl := a.add_node(flat.Node{ kind: .fn_decl, value: 'audit_borrow' })
		t.call_param_types_index_ready = true
		t.call_param_types_decl_index['audit_borrow'] = FnParamDeclRef{ idx: int(decl) }
		t.call_param_types_decl_cache[int(decl)] = [ptr]
		t.fixed_array_borrow_params[int(decl)] = [true]
		tc.fn_param_types['audit_borrow'] = [ptr]
		tc.fn_ret_types['audit_borrow'] = ptr
		callback := t.make_ident('audit_borrow')
		t.set_var_type('audit_borrow', flat.source_type_id('fn (&int) &int'))
		wrapped_start := a.children.len
		a.children << callback
		wrapped := a.add_node(flat.Node{
			kind:           kind
			children_start: wrapped_start
			children_count: 1
		})
		local := t.make_ident('local')
		tc.register_synth_type(local, types.Type(types.int_))
		address := t.make_prefix(.amp, local)
		tc.register_synth_type(address, ptr)
		call_start := a.children.len
		a.children << [wrapped, address]
		call := a.add_node(flat.Node{
			kind:           .call
			children_start: call_start
			children_count: 2
		})
		tc.register_synth_type(call, ptr)
		t.set_resolved_call_entry(int(call), 'audit_borrow')
		assert !t.escape_call_storage_borrow(call, *a.node(call)).borrows(1), kind.str()
		assert t.escape_aggregate_address_sources(call, map[string][]string{}, map[string]string{}) == ['local'], kind.str()
	}
}

fn test_fixed_array_element_storage_borrow() {
	root := os.join_path(os.vtmp_dir(), 'element_borrow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	main := os.join_path(root, 'main.v')
	os.write_file(main, 'module main
fn read_byte(p &u8) string {
 b := unsafe { p[0] }
 return if b == 0 { "zero" } else { "nonzero" }
}
fn copy_bytes(p &u8, n int) string {
 mut out := unsafe { malloc_noscan(n + 1) }
 unsafe {
  vmemcpy(out, p, n)
  out[n] = 0
  return tos(out, n)
 }
}
fn keep_byte(p &u8) &u8 { return unsafe { p } }
fn copy_pointer(p &u8) &u8 {
 mut out := unsafe { &u8(nil) }
 unsafe { vmemcpy(&out, &p, int(sizeof(voidptr))) }
 return out
}
fn move_bytes(dst voidptr, src voidptr) {
 unsafe { vmemmove(dst, src, int(sizeof(voidptr))) }
}
fn move_pointer(p &u8) &u8 {
 mut out := unsafe { &u8(nil) }
 move_bytes(&out, &p)
 return out
}
@[noinline]
fn retain_array_pointer() &u8 {
 mut buf := [128]u8{}
 buf[0] = 42
 return copy_pointer(unsafe { &buf[0] })
}
@[noinline]
fn retain_plain_pointer() &u8 {
 mut b := u8(43)
 return move_pointer(&b)
}
@[noinline]
fn read_local() string {
 mut buf := [32768]u8{}
 return read_byte(unsafe { &buf[0] })
}
@[noinline]
fn copy_local() ?string {
 mut buf := [32768]u8{}
 buf[1] = 97
 return copy_bytes(unsafe { &buf[1] }, 1)
}
@[noinline]
fn retain_local() &u8 {
 mut buf := [32768]u8{}
 buf[1] = 98
 return keep_byte(unsafe { &buf[1] })
}
fn main() {
 assert read_local() == "zero"
 s := copy_local() or { panic("missing") }
 assert s == "a"
 unsafe { s.free() }
 p := retain_local()
 assert unsafe { *p } == 98
 assert unsafe { *retain_array_pointer() } == 42
 assert unsafe { *retain_plain_pointer() } == 43
}
')!
	program := os.join_path(root, 'borrow')
	run := os.exec([@VEXE, '-cc', @CCOMPILER, '-gc', 'none', '-nocache', '-b', 'c', '-o', program,
		'run', main])
	assert run.exit_code == 0, run.output
	generated := os.read_file('${program}.c')!
	for name in ['read_local', 'copy_local', 'retain_local', 'retain_array_pointer',
		'retain_plain_pointer'] {
		body := call_storage_borrow_result_function_body(generated, name)
		assert body.contains('memdup') == name.starts_with('retain_'), '${name}: ${body}'
	}
}

fn test_borrowed_fixed_element_preserves_array_payload_aliases() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	ptr := types.Type(types.Pointer{ base_type: types.Type(types.int_) })
	fixed := types.Type(types.ArrayFixed{ elem_type: types.Type(types.int_), len: 2 })
	storage_borrow_fixture(mut t, 'borrow', [ptr], [true])
	buf := t.make_ident('buf')
	tc.register_synth_type(buf, fixed)
	element := t.make_index(buf, t.make_ident('i'), flat.source_type_int)
	tc.register_synth_type(element, types.Type(types.int_))
	address := t.make_prefix(.amp, element)
	tc.register_synth_type(address, ptr)
	call := t.make_call_typed('borrow', [address], flat.source_type_id('&int'))
	tc.register_synth_type(call, ptr)
	assert t.escape_aggregate_address_sources(call, {
		'buf': ['encoded']
	}, map[string]string{}) == ['encoded']
	indirect := t.make_ident('indirect')
	tc.register_synth_type(indirect, types.Type(types.Pointer{ base_type: fixed }))
	index := t.make_index(indirect, t.make_ident('i'), flat.source_type_int)
	assert t.escape_storage_borrow_root(index) == none
}
