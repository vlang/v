module ssa

import v.flat
import v.types

struct NativeInitializer {
	module_name string
	field       flat.NodeId
	is_const    bool
mut:
	function     int = -1
	dependencies []string
}

fn (b &Builder) native_const_key(name string, module_name string) ?string {
	if !name.contains('.') {
		key := module_name + '.' + name
		if key in b.const_exprs {
			return key
		}
	} else {
		alias := name.all_before('.')
		if imported := b.global_imports[module_name + '#' + alias] {
			key := imported + '.' + name.all_after('.')
			if key in b.const_exprs {
				return key
			}
		}
	}
	if name in b.const_exprs {
		return name
	}
	return none
}

fn (b &Builder) native_const_requires_storage(id flat.NodeId, module_name string, mut cache map[int]bool, mut visiting map[int]bool) bool {
	if cached := cache[int(id)] {
		return cached
	}
	if visiting[int(id)] {
		return false
	}
	visiting[int(id)] = true
	node := b.a.node(id)
	mut required := node.kind in [.array_literal, .array_init, .map_init, .struct_init, .string_interp]
	if node.kind == .call {
		callee := b.qualified_expr_name(b.a.child(node, 0))
		required = callee !in ['int', 'i8', 'i16', 'i32', 'i64', 'isize', 'u8', 'u16', 'u32', 'u64',
			'uint', 'rune', 'f32', 'f64', 'bool', 'voidptr', 'char']
	}
	if node.kind == .infix && b.checked_expr_type_name(id) == flat.source_type_string {
		required = true
	}
	if node.kind in [.ident, .selector] {
		name := if node.kind == .ident {
			node.value_text()
		} else {
			b.selector_qualified_name(*node)
		}
		if key := b.native_const_key(name, module_name) {
			expr := b.const_exprs[key]
			declaring_module := if key.contains('.') { key.all_before_last('.') } else { 'main' }
			required = b.native_const_requires_storage(expr, declaring_module, mut cache,
				mut visiting)
		}
	}
	if !required && node.kind !in [.sizeof_expr, .offsetof_expr] {
		for index in 0 .. node.children_count {
			if b.native_const_requires_storage(b.a.child(node, index), module_name, mut cache,
				mut visiting) {
				required = true
				break
			}
		}
	}
	visiting[int(id)] = false
	cache[int(id)] = required
	return required
}

fn (mut b Builder) register_native_initializers() {
	mut module_name := 'main'
	mut cache := map[int]bool{}
	mut visiting := map[int]bool{}
	for node in b.a.nodes {
		if node.kind == .file {
			module_name = 'main'
		} else if node.kind == .module_decl {
			module_name = node.value_text()
		}
		if node.kind !in [.const_decl, .global_decl] {
			continue
		}
		for index in 0 .. node.children_count {
			field_id := b.a.child(&node, index)
			field := b.a.node(field_id)
			if field.value.starts_with('C.') || (field.children_count == 0
				&& (node.kind != .global_decl || !flat.source_type_shape(field.typ).has(.array_type))) {
				continue
			}
			name := native_global_name(module_name, field.value)
			if name in ['g_main_argc', 'g_main_argv'] {
				continue
			}
			is_const := node.kind == .const_decl
			if is_const {
				expr_id := b.a.child(field, 0)
				if !b.native_const_requires_storage(expr_id, module_name, mut cache, mut visiting) {
					continue
				}
				b.cur_module = module_name
				type_name_source_id := b.native_const_storage_type_name(*field, expr_id, module_name)

				typ := b.resolve_struct_storage_type(type_name_source_id, module_name)
				addr := b.m.add_global('__const_' + ssa_c_name(name), typ)
				b.global_vars[name] = addr
				for _, mut template in b.var_templates {
					template.vars[name] = addr
				}
				b.global_type_names.set_id(name, type_name_source_id)
				b.global_aliases[module_name + '.' + field.value] = name
			}
			b.native_initializers[name] = NativeInitializer{
				module_name: module_name
				field:       field_id
				is_const:    is_const
				function:    -1
			}
			b.native_initializer_order << name
		}
	}
}

fn (b &Builder) native_const_storage_type_name(field flat.Node, expr_id flat.NodeId, module_name string) u32 {
	expr := b.a.node(expr_id)
	if expr.kind == .array_literal && !b.is_fixed_array_type_name(expr.typ)
		&& expr.children_count > 0 {
		mut all_int_literals := true
		for index in 0 .. expr.children_count {
			if !b.is_integer_literal_expr(b.a.child(expr, index)) {
				all_int_literals = false
				break
			}
		}
		if all_int_literals {
			return flat.source_type_id('[]int')
		}
	}
	if expr.kind == .infix && expr.children_count >= 2 {
		left_type := b.native_const_storage_type_name(flat.Node{}, b.a.child(expr, 0),
			module_name)
		if left_type == flat.source_type_f64 || left_type == flat.source_type_f32 {
			return left_type
		}
		right_type := b.native_const_storage_type_name(flat.Node{}, b.a.child(expr, 1),
			module_name)
		if right_type == flat.source_type_f64 || right_type == flat.source_type_f32 {
			return right_type
		}
	}
	checked_source_id := b.checked_expr_type_name(expr_id)
	if checked_source_id != 0 && checked_source_id != flat.source_type_unknown {
		return checked_source_id
	}
	if field.typ != 0 && field.typ != flat.source_type_unknown {
		return field.typ
	}
	if b.tc != unsafe { nil } {
		if typ := b.tc.const_types[module_name + '.' + field.value] {
			if typ !is types.Unknown && typ !is types.Void {
				return types.unalias_type(typ).source_type_id()
			}
		}
	}
	if expr.kind == .array_literal {
		if b.is_fixed_array_type_name(expr.typ) {
			return expr.typ
		}
		element := if expr.children_count > 0 {
			flat.source_type_name(b.native_const_storage_type_name(flat.Node{}, b.a.child(expr, 0), module_name))
		} else {
			'int'
		}
		return flat.source_type_id('[]' + element)
	}
	if expr.kind in [.array_init, .struct_init] {
		return expr.source_value_id()
	}
	if expr.kind == .call && expr.children_count > 0 {
		callee := b.qualified_expr_name(b.a.child(expr, 0))
		for idx, node in b.a.nodes {
			if node.kind == .fn_decl && node.value_text() == callee && node.typ != 0 {
				return b.qualify_type_ref_name(node.typ, module_name, flat.NodeId(idx))
			}
		}
	}
	return b.infer_v_type(expr_id)
}

struct NativeInitializerReference {
	target  int
	is_call bool
}

struct NativeInitializerReferenceRange {
	start int
	end   int
}

struct NativeInitializerReferenceIndex {
mut:
	ranges     []NativeInitializerReferenceRange
	references []NativeInitializerReference
}

@[direct_array_access]
fn (b &Builder) index_native_initializer_references(function int, names []string, mut index NativeInitializerReferenceIndex) {
	start := index.references.len
	for block in b.m.funcs[function].blocks {
		for value_id in b.m.blocks[block].instrs {
			instruction := unsafe { &b.m.instrs[b.m.values[value_id].index] }
			if instruction.op in [.br, .jmp, .switch_] {
				continue
			}
			for operand_index, operand in instruction.operands {
				if int(operand) >= names.len || names[int(operand)].len == 0
					|| (instruction.op == .phi && operand_index % 2 == 1) {
					continue
				}
				index.references << NativeInitializerReference{
					target: int(operand)
				}
			}
			if instruction.op in [.call, .call_sret] && instruction.operands.len > 0 {
				callee := b.m.values[instruction.operands[0]]
				if callee.kind == .func_ref {
					index.references << NativeInitializerReference{
						target:  callee.index
						is_call: true
					}
				}
			}
		}
	}
	index.ranges[function] = NativeInitializerReferenceRange{start, index.references.len}
}

@[direct_array_access]
fn (b &Builder) native_initializer_references(function int, names []string, mut index NativeInitializerReferenceIndex, mut visited map[int]bool, mut references map[string]bool) {
	if function < 0 || function >= b.m.funcs.len || visited[function] {
		return
	}
	visited[function] = true
	// An initializer can materialize bodies that were empty on the first walk.
	if b.m.funcs[function].blocks.len == 0 {
		return
	}
	if index.ranges[function].end < 0 {
		b.index_native_initializer_references(function, names, mut index)
	}
	range := index.ranges[function]
	for i in range.start .. range.end {
		reference := index.references[i]
		if reference.is_call {
			b.native_initializer_references(reference.target, names, mut index, mut visited,
				mut references)
		} else {
			references[names[reference.target]] = true
		}
	}
}

fn (mut b Builder) build_native_initializer_functions() {
	if b.native_initializer_order.len == 0 {
		return
	}
	// Indexed by SSA value ID so operand lookup is a direct array access.
	mut last_address := -1
	for name, _ in b.native_initializers {
		if addr := b.global_vars[name] {
			if int(addr) > last_address {
				last_address = int(addr)
			}
		}
	}
	// Addresses are registered before any body, so this table stays small while
	// the instruction walk below visits every value of the program.
	mut names := []string{len: last_address + 1}
	for name, _ in b.native_initializers {
		if addr := b.global_vars[name] {
			names[int(addr)] = name
		}
	}
	mut references := NativeInitializerReferenceIndex{
		ranges: []NativeInitializerReferenceRange{len: b.m.funcs.len, init: NativeInitializerReferenceRange{ end: -1 }}
	}
	// Every existing function is scanned for roots, so the union of direct
	// references is enough. Only initializer dependencies require a call walk.
	for function, f in b.m.funcs {
		if f.blocks.len > 0 {
			b.index_native_initializer_references(function, names, mut references)
		}
	}
	mut required := map[string]bool{}
	for reference in references.references {
		if !reference.is_call {
			required[names[reference.target]] = true
		}
	}
	mut visited := map[int]bool{}
	mut pending := []string{}
	for name in b.native_initializer_order {
		if !b.native_initializers[name].is_const || required[name] {
			pending << name
		}
	}
	mut index := 0
	for index < pending.len {
		name := pending[index]
		index++
		mut initializer := b.native_initializers[name]
		if initializer.function >= 0 {
			continue
		}
		initializer.function = b.register_synthetic_function('__ssa_init_' + ssa_c_name(name),
			b.void_type, [])
		b.cur_func = initializer.function
		b.cur_func_ret_type = u32(0)
		b.cur_module = initializer.module_name
		b.reset_function_state()
		b.cur_block = b.m.add_block(initializer.function, 'entry')
		b.build_native_global_initializer(*b.a.node(initializer.field))
		b.emit0(.ret, b.void_type)
		mut dependencies := map[string]bool{}
		visited.clear()
		for references.ranges.len < b.m.funcs.len {
			references.ranges << NativeInitializerReferenceRange{ end: -1 }
		}
		b.native_initializer_references(initializer.function, names, mut references, mut visited,
			mut dependencies)
		for dependency in dependencies.keys() {
			if dependency != name {
				initializer.dependencies << dependency
				pending << dependency
			}
		}
		b.native_initializers[name] = initializer
	}
}

fn (mut b Builder) emit_native_initializer(name string, mut initialized map[string]bool) {
	if initialized[name] {
		return
	}
	initialized[name] = true
	initializer := b.native_initializers[name] or { return }
	if initializer.function < 0 {
		return
	}
	for dependency in initializer.dependencies {
		b.emit_native_initializer(dependency, mut initialized)
	}
	function := b.m.funcs[initializer.function]
	callee := b.m.add_value(.func_ref, b.void_type, function.name, initializer.function)
	b.emit1(.call, b.void_type, callee)
}
