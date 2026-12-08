module types

import v.flat

// check_required_allocators requires application allocation sites to have a
// caller-supplied allocator. Library bodies remain available for transitive
// checking, while their declarations and startup code are not application roots.
// Run after check_noalloc_contracts so both passes retain source termination
// proofs for the check after lowering.
pub fn (mut tc TypeChecker) check_required_allocators(lowered bool, vlib_path string,
	unsupported_modes string) {
	if !lowered && !tc.has_noalloc_contracts() {
		tc.noalloc_terminal_functions.clear()
	}
	vlib_root := tc.memo_real_path(vlib_path).replace('\\', '/').trim_right('/')
	mut files := map[string]bool{}
	for _, source in tc.a.source_files {
		path := tc.a.real_source_path(source.name).replace('\\', '/')
		files[source.name] = tc.diagnostic_files[source.name]
			|| !required_allocator_library_file(path, vlib_root)
	}
	mut scan := NoAllocScan{
		tc:                &tc
		strict:            true
		lowered:           lowered
		require_allocator: true
	}
	// Generic specializations retain the source declaration's position even
	// when they receive a fresh node id or their template is removed.
	for index, _ in tc.declaration_attributes {
		if tc.valid_node_id(flat.NodeId(index))
			&& tc.declaration_has_attribute(flat.NodeId(index), 'allocator') {
			scan.allocator_contexts[noalloc_position_key(tc.a.nodes[index])] = true
		}
	}
	declarations := scan.index_functions()
	for decl in declarations {
		node := tc.a.node(decl.id)
		file := tc.a.source_files[node.pos.id] or { continue }
		path := tc.a.real_source_path(file.name).replace('\\', '/')
		if required_allocator_explicit_boundary(decl, *node, path, vlib_root) {
			scan.allocator_contexts[noalloc_position_key(*node)] = true
		}
	}
	for decl in declarations {
		node := tc.a.node(decl.id)
		file := tc.a.source_files[node.pos.id] or { continue }
		if !files[file.name] || noalloc_foreign(*node) || node.generic_params().len > 0 {
			continue
		}
		scan.root = decl
		scan.visited.clear()
		if unsupported_modes != '' {
			scan.report(decl.id, [decl.name], flat.empty_node,
				'compiler-generated ${unsupported_modes} operations cannot be proven to use the supplied allocator')
			continue
		}
		scan.walk_function(decl, [decl.name], flat.empty_node)
	}
	// Top-level initializers execute before an ordinary function can establish
	// a context. Check them too, rather than allowing a global allocation to
	// bypass the requirement. Calls with an explicit allocator remain valid.
	for index, node in tc.a.nodes {
		if node.kind !in [.const_decl, .global_decl] {
			continue
		}
		file := tc.a.source_files[node.pos.id] or { continue }
		if !files[file.name] {
			continue
		}
		raw_module := tc.file_modules[file.name] or { 'main' }
		module_name := if raw_module == '' { 'main' } else { raw_module }
		decl := NoAllocFunction{
			id:     flat.NodeId(index)
			module: module_name
			name:   '${module_name}.initialization'
		}
		scan.root = decl
		scan.visited.clear()
		old_module := tc.cur_module
		old_file := tc.cur_file
		tc.cur_module = module_name
		tc.cur_file = file.name
		if node.kind == .global_decl {
			for i in 0 .. node.children_count {
				field_id := tc.a.child(&node, i)
				field := tc.a.node(field_id)
				if field.children_count > 0 || field.typ == 0 {
					continue
				}
				mut seen := map[u32]bool{}
				if scan.executable_defaults(tc.parse_type(field.typ), mut seen) {
					scan.report(field_id, [decl.name], flat.empty_node,
						'global default initialization cannot be proven nonallocating')
				}
			}
		}
		scan.walk(decl.id, decl, [decl.name], flat.empty_node, map[string]u32{},
			map[string]bool{}, false, false)
		tc.cur_module = old_module
		tc.cur_file = old_file
	}
}

fn required_allocator_library_file(path string, vlib_root string) bool {
	return vlib_root != '' && path.starts_with(vlib_root + '/')
}

fn required_allocator_explicit_boundary(decl NoAllocFunction, node flat.Node,
	path string, vlib_root string) bool {
	if decl.module != 'arena' || vlib_root == '' || path != vlib_root + '/arena/allocator.c.v' {
		return false
	}
	// These methods select their receiver's allocator without relying on the
	// caller's context. Verify the actual standard-library declaration, so an
	// application method with a matching name cannot assert this contract.
	return node.value in ['Allocator.calloc', 'Allocator.try_calloc', 'Allocator.run']
		|| node.value.starts_with('Allocator.run[')
		|| (node.value.starts_with('Allocator[') && node.value.ends_with('].run'))
}
