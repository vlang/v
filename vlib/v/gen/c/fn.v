module c

import os
import strings
import v.flat
import v.gen.c.naming { sum_field_name }
import v.token
import v.types { unalias_type }

const builtin_map_set_fn_key = fn_decl_module_key('builtin', 'map.set')

struct TestHarnessFn {
	node_id      flat.NodeId
	name         string
	c_name       string
	ret          types.Type
	file         string
	failure_file string
	failure_line int
}

// TestFileGroup is the contiguous run of harness tests that came from one test
// file, used to report a single OK/FAIL line per file.
struct TestFileGroup {
	file string
mut:
	first int
	last  int
}

struct TestHarnessHooks {
mut:
	testsuite_begin string
	testsuite_end   string
	before_each     string
	after_each      string
	// the test file that declared each suite hook. A hook runs outside every per-file
	// range, so its failures have to be charged back to the file that owns it, or that
	// file reports `OK` while the process exits nonzero.
	testsuite_begin_file string
	testsuite_end_file   string
	// the suite hooks of the files of a test batch, in the order of the files (see
	// batch_suite_hook_kind).
	file_suite_hooks []TestFileSuiteHooks
}

// TestFileSuiteHooks are the suite hooks of one file of a test batch, which run before the
// first and after the last test of that file.
struct TestFileSuiteHooks {
	file string
mut:
	begin string
	end   string
}

// batch_suite_hook_kind returns `testsuite_begin` or `testsuite_end` for the name that the
// driver gives that hook of a file of a test batch (`testsuite_begin__batch_file_2`), and ''
// for any other name.
fn batch_suite_hook_kind(name string) string {
	for kind in ['testsuite_begin', 'testsuite_end'] {
		if name.starts_with(kind) && name[kind.len..].starts_with('__batch_file_') {
			return kind
		}
	}
	return ''
}

struct TopLevelStmt {
	id     flat.NodeId
	file   string
	module string
}

struct GenericMethodCandidate {
	name                string
	ret                 types.Type
	params              []types.Type
	receiver_id         u32
	receiver_base_id    u32
	receiver_is_generic bool
}

struct GenericMethodReceiverQuery {
	receiver_id         u32
	short_receiver_id   u32
	base_id             u32
	short_base_id       u32
	lookup_receiver_ids []u32
}

struct SpawnPackedArg {
	field_ct    string
	assign_expr string
	call_expr   string
	copy_array  bool
}

struct SpawnClosureCapture {
	global_cname string
	field_ct     string
	copy_array   bool
}

struct GuardedAnonSelfCall {
	callee    string
	callee_ct string
}

// FlatFnGenItem represents one top-level function selected for C emission.
struct FlatFnGenItem {
	node_id                   flat.NodeId
	file                      string
	module                    string
	c_name                    string
	is_program_specialization bool
	is_program                bool
	direct_array_access       bool
	ignore_overflow           bool
mut:
	cost    int
	prelude FnPreludePlan
}

struct FlatFnGenCandidate {
	item FlatFnGenItem
}

// The moved_flat_fn_gen_* helpers return their argument: pushing a call result
// does not deep-copy its strings. Selection passes every function through three
// lists; the names stay owned by the AST and by the selection's arenas, which
// outlive the lists.
@[inline]
fn moved_flat_fn_gen_candidate(candidate FlatFnGenCandidate) FlatFnGenCandidate {
	return candidate
}

@[inline]
fn moved_flat_fn_gen_item(item FlatFnGenItem) FlatFnGenItem {
	return item
}

@[inline]
fn moved_flat_fn_gen_sort_key(key FlatFnGenItemSortKey) FlatFnGenItemSortKey {
	return key
}

struct PreferredFlatFnCandidate {
mut:
	node_id                     int = -1
	rank                        int
	has_program_specialization  bool
	preferred_is_specialization bool
}

struct DirectArrayAccessFns {
	node_ids         map[int]bool
	source_positions map[u64]bool
}

@[inline]
fn (attrs &DirectArrayAccessFns) contains(node_idx int, node flat.Node) bool {
	if node.pos.is_valid() {
		return attrs.source_positions[flat_fn_source_position_key(node)]
	}
	return attrs.node_ids[node_idx]
}

@[inline]
fn flat_fn_source_position_key(node flat.Node) u64 {
	return (u64(node.pos.id) << 32) | u64(node.pos.offset)
}

// gen_fns emits fns output for c.
fn (mut g FlatGen) gen_fns() {
	g.gen_fn_items(g.ensure_fn_gen_items())
}

fn (g &FlatGen) test_failure_jump_prefix() string {
	// TSan's Linux longjmp interceptor cannot decode glibc 2.44's pointer guard.
	return if g.race && g.target.os == 'linux' { '_' } else { '' }
}

fn (mut g FlatGen) gen_test_failure_global() {
	if g.test_files.len > 0 {
		if g.cache_split {
			g.writeln('/* V3CACHE_MODULE main */')
		}
		g.writeln('#include <setjmp.h>')
		g.writeln('static int __test_failures = 0;')
		g.needs_pthread_header = true
		g.emit_thread_local_storage('__v_test_option_propagation_pending', 'int', '', '', 'static ')
		g.writeln('static int __v_test_option_propagation_reported;')
		g.writeln('static jmp_buf __v_test_jump_buffer;')
		g.writeln('static int __v_test_jump_active = 0;')
		g.writeln('void __v_test_fail_transfer(void) {')
		g.writeln('\t__test_failures++;')
		g.writeln('\tif (__v_test_jump_active) { ${g.test_failure_jump_prefix()}longjmp(__v_test_jump_buffer, 1); }')
		g.writeln('\texit(1);')
		g.writeln('}')
		if g.show_test_stats {
			g.writeln('static int __v_test_assertions = 0;')
		}
	}
}

fn (mut g FlatGen) ensure_fn_gen_items() []FlatFnGenItem {
	if g.fn_gen_items.len == 0 {
		g.fn_gen_items = g.collect_fn_gen_items()
	}
	return g.fn_gen_items
}

// collect_fn_gen_items updates collect fn gen items state for c.
fn (mut g FlatGen) collect_fn_gen_items() []FlatFnGenItem {
	direct_array_access_fns, ignore_overflow_fns, program_modules := g.fn_gen_selection_info()
	// Defer cost/prep until after preferred-file and emission filtering. When
	// the parallel path asks for prep, that walk also collects C-extern refs.
	prep := g.want_parallel_prep
	mut candidates := if prep && g.scope_parallel_workers && par_cgen_prep_enabled() {
		g.collect_fn_gen_candidates_parallel(direct_array_access_fns, ignore_overflow_fns, program_modules)
	} else {
		nodes := g.top_level_nodes()
		g.collect_fn_gen_candidates_range(nodes, 0, nodes.len, '', '', direct_array_access_fns, ignore_overflow_fns, program_modules)
	}
	// Sorting by C name groups competing declarations in source order. Keep
	// only their destinations so preparation still runs in declaration order.
	mut keys := []FlatFnGenItemSortKey{cap: candidates.len}
	for i, candidate in candidates {
		keys << moved_flat_fn_gen_sort_key(FlatFnGenItemSortKey{
			c_name: candidate.item.c_name
			idx:    i
		})
	}
	sorted_keys := g.sorted_fn_gen_item_keys(keys)
	mut destinations := []FnGenDestination{len: candidates.len}
	count := select_fn_gen_destinations(candidates, sorted_keys, mut destinations)
	mut items := []FlatFnGenItem{len: count}
	mut prep_stack := []flat.NodeId{cap: 256}
	mut prep_type_text_cache := map[u32]bool{}
	// In parallel-prep mode the exact-cost pass (or its serial fallback) also
	// computes costs and fn-ptr preseeds after selection; see refine_fn_item_costs.
	par_prep := prep && par_cgen_prep_enabled()
	if prep {
		// The prep walk no longer collects per-body C-extern refs; the exact-cost
		// pass that follows it does (or its serial fallback).
		g.prep_externs_pending = true
		g.prep_costs_pending = par_prep
		g.prep_typ_text_cache = &PrepTypTextCache{}
		g.preseed_type_seen = &PreseedTypeSeen{}
	}
	for ci, candidate in candidates {
		dest := destinations[ci]
		if dest.index == 0 {
			continue
		}
		item := candidate.item
		qfn := item.c_name
		if qfn.len > 0 {
			node := g.a.nodes[int(item.node_id)]
			if node.value.contains('[') && node.value.contains('].') {
				qualified := if item.module !in ['', 'main', 'builtin']
					&& !has_module_prefix(node.value, item.module) {
					'${item.module}.${node.value}'
				} else {
					node.value
				}
				g.specialized_method_c_names[qualified] = qfn
			}
		}
		cost := if par_prep {
			// The parallel exact-cost pass overwrites this value before cgen
			// dispatch. Retain the O(1) source-span estimate meanwhile so that
			// pass can split its own uneven function bodies by work, not count.
			flat_fn_gen_item_cost(g.a, item.node_id)
		} else if prep {
			if item.file != g.tc.cur_file || item.module != g.tc.cur_module {
				prep_type_text_cache.clear()
				if !isnil(g.prep_typ_text_cache) {
					g.prep_typ_text_cache.generation++
				}
			}
			g.tc.cur_file = item.file
			g.tc.cur_module = item.module
			g.fn_item_cost_and_prep(item.node_id, mut prep_stack, mut prep_type_text_cache)
		} else {
			flat_fn_gen_item_cost(g.a, item.node_id)
		}
		items[dest.index - 1] = moved_flat_fn_gen_item(FlatFnGenItem{
			node_id:                   item.node_id
			file:                      item.file
			module:                    item.module
			c_name:                    item.c_name
			cost:                      cost
			is_program_specialization: dest.specialization
			is_program:                item.is_program
			direct_array_access:       item.direct_array_access
			ignore_overflow:           item.ignore_overflow
		})
	}
	// Only the list storage is temporary. The names belong to longer-lived arenas.
	unsafe {
		candidates.free()
		keys.free()
		destinations.free()
	}
	return items
}

struct FnGenDestination {
	index          int // one-based, zero for a discarded declaration
	specialization bool
}

fn select_fn_gen_destinations(candidates []FlatFnGenCandidate, keys []FlatFnGenItemSortKey, mut destinations []FnGenDestination) int {
	mut count := 0
	mut start := 0
	for start < keys.len {
		first := keys[start]
		mut end := start + 1
		for end < keys.len && keys[end].c_name == first.c_name {
			end++
		}
		if end == start + 1 {
			count++
			destinations[first.idx] = FnGenDestination{count, candidates[first.idx].item.is_program_specialization}
		} else {
			mut preferred := PreferredFlatFnCandidate{}
			for pos in start .. end {
				item := candidates[keys[pos].idx].item
				if item.is_program_specialization {
					preferred.has_program_specialization = true
				}
				rank := c_backend_fn_file_rank(item.file)
				if preferred.node_id < 0 || rank > preferred.rank || (rank == preferred.rank
					&& preferred.has_program_specialization && !preferred.preferred_is_specialization) {
					preferred.node_id = int(item.node_id)
					preferred.rank = rank
					preferred.preferred_is_specialization = preferred.has_program_specialization
				}
			}
			for pos in start .. end {
				idx := keys[pos].idx
				if int(candidates[idx].item.node_id) == preferred.node_id {
					count++
					destinations[idx] = FnGenDestination{count, preferred.has_program_specialization}
					if first.c_name.len > 0 {
						break
					}
				}
			}
		}
		start = end
	}
	return count
}

struct FlatFnGenItemSortKey {
	c_name string
	idx    int
}

fn (mut g FlatGen) collect_fn_gen_candidates_range(nodes []i32, start int, end int, first_file string, first_module string, direct_array_access_fns DirectArrayAccessFns, ignore_overflow_fns DirectArrayAccessFns, program_modules map[string]bool) []FlatFnGenCandidate {
	mut candidates := []FlatFnGenCandidate{cap: end - start}
	mut cur_module := first_module
	mut cur_file := first_file
	for pos in start .. end {
		i := nodes[pos]
		node := g.a.nodes[i]
		kind_id := node_kind_id(node)
		if kind_id == 77 {
			cur_file = node.value
			g.tc.cur_file = cur_file
			cur_module = ''
			g.tc.cur_module = cur_module
			continue
		}
		if kind_id == 73 {
			cur_module = node.value
			g.tc.cur_file = cur_file
			g.tc.cur_module = cur_module
			continue
		}
		if kind_id != 61 {
			continue
		}
		is_specialization := g.a.specialized_fn_nodes[i]
		item_module := g.a.specialized_fn_modules[i] or { cur_module }
		item_file := g.a.specialized_fn_files[i] or {
			if is_specialization {
				g.tc.fn_type_files[node.value] or { cur_file }
			} else {
				cur_file
			}
		}
		if g.program_body_only && !is_specialization && !g.cache_program_files[item_file]
			&& item_module !in ['', 'main'] && !is_auto_str_helper_name(node.value) {
			continue
		}
		if g.incremental_fn_names.len > 0 {
			qname := if item_module in ['', 'main', 'builtin'] {
				node.value
			} else {
				'${item_module}.${node.value}'
			}
			if !g.incremental_fn_names[qname] && !g.incremental_fn_names[node.value] {
				continue
			}
		}
		qfn := g.qualified_fn_name_in_module_c(item_module, node.value)
		is_program_specialization := g.is_program_specialization_fn_node_with_qfn(node,
			i, qfn, item_file)
		if !g.should_emit_fn_node_in_module_known(node, i, item_module, item_file, qfn,
			is_program_specialization) {
			continue
		}
		preferred_name := g.fn_c_name_in_module_known(item_module, node.value, qfn)
		candidates << moved_flat_fn_gen_candidate(FlatFnGenCandidate{
			item: FlatFnGenItem{
				node_id:                   flat.NodeId(i)
				file:                      item_file
				module:                    item_module
				c_name:                    preferred_name
				is_program_specialization: is_program_specialization
				is_program:                g.cache_program_files[item_file]
					|| program_modules[item_module]
				direct_array_access:       direct_array_access_fns.contains(i, node)
				ignore_overflow:           ignore_overflow_fns.contains(i, node)
					|| item_module == 'builtin.overflow'
			}
		})
	}
	return candidates
}

struct FnSelectionAttrs {
	direct   DirectArrayAccessFns
	overflow DirectArrayAccessFns
}

fn (g &FlatGen) fn_gen_selection_info() (DirectArrayAccessFns, DirectArrayAccessFns, map[string]bool) {
	if !isnil(g.prepared_selection) && g.cache_program_files.len == 0 {
		return g.prepared_selection.direct, g.prepared_selection.overflow, map[string]bool{}
	}
	mut direct_node_ids := map[int]bool{}
	mut direct_source_positions := map[u64]bool{}
	mut overflow_node_ids := map[int]bool{}
	mut overflow_source_positions := map[u64]bool{}
	mut program_modules := map[string]bool{}
	mut non_program_modules := map[string]bool{}
	mut scan_file_is_program := false
	// Resolving a path is a syscall per file; there is nothing to match when no
	// program files are cached, and each file is resolved once for both passes.
	mut program_file_flags := map[string]bool{}
	if g.cache_program_files.len > 0 {
		for directive_idx in g.top_level_nodes() {
			directive := g.a.nodes[directive_idx]
			if directive.kind == .file {
				scan_file_is_program = g.file_is_cache_program_file(directive.value, mut program_file_flags)
				continue
			}
			if directive.kind == .module_decl && !scan_file_is_program {
				non_program_modules[directive.value] = true
			}
		}
	}
	mut cur_file_is_program := false
	for directive_idx in g.top_level_nodes() {
		directive := g.a.nodes[directive_idx]
		if directive.kind == .file {
			cur_file_is_program = g.file_is_cache_program_file(directive.value, mut program_file_flags)
			continue
		}
		if directive.kind == .module_decl {
			if cur_file_is_program && !non_program_modules[directive.value] {
				program_modules[directive.value] = true
			}
			continue
		}
		if directive.kind != .directive || !directive.value.starts_with('@attributes:') {
			continue
		}
		mut has_direct_array_access := false
		mut has_ignore_overflow := false
		for raw_attr in directive.generic_params() {
			attr_name := cgen_attr_name_view(raw_attr)
			if attr_name == 'direct_array_access' && !g.force_bounds_checking {
				has_direct_array_access = true
			} else if attr_name == 'ignore_overflow' {
				has_ignore_overflow = true
			}
		}
		if !has_direct_array_access && !has_ignore_overflow {
			continue
		}
		target_idx := directive.value['@attributes:'.len..].int()
		if target_idx < 0 || target_idx >= g.a.nodes.len {
			continue
		}
		target := g.a.nodes[target_idx]
		// Generic templates can be replaced with an empty node after their
		// concrete declarations are cloned. The directive keeps targeting the
		// template id, and both nodes retain its source position.
		if has_direct_array_access {
			direct_node_ids[target_idx] = true
			if target.pos.is_valid() {
				direct_source_positions[flat_fn_source_position_key(target)] = true
			}
		}
		if has_ignore_overflow {
			overflow_node_ids[target_idx] = true
			if target.pos.is_valid() {
				overflow_source_positions[flat_fn_source_position_key(target)] = true
			}
		}
	}
	return DirectArrayAccessFns{
		node_ids:         direct_node_ids
		source_positions: direct_source_positions
	}, DirectArrayAccessFns{
		node_ids:         overflow_node_ids
		source_positions: overflow_source_positions
	}, program_modules
}

fn flat_fn_gen_item_cost(a &flat.FlatAst, node_id flat.NodeId) int {
	idx := int(node_id)
	if idx < 0 || idx >= a.nodes.len {
		return 1
	}
	node := a.nodes[idx]
	// Source span is an O(1) and sufficiently accurate proxy for generated work.
	// Walking every selected subtree just to balance chunks repeats the entire
	// function-body traversal immediately before cgen does the real work.
	span := node.pos.end - node.pos.offset
	return if span > 0 { span + 64 } else { int(node.children_count) + 65 }
}

// c_call_needs_prelude_scan keeps C function names available to local-name protection.
// The prelude collector uses checker metadata to distinguish an implicit C selector
// from another empty-base selector, so the planner must conservatively retain both.
@[inline]
fn c_call_needs_prelude_scan(a &flat.FlatAst, node &flat.Node) bool {
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	callee := a.child_node(node, 0)
	if callee.kind == .ident {
		return callee.value.starts_with('C.')
	}
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	base := a.child_node(callee, 0)
	return base.kind == .empty || (base.kind == .ident && base.value == 'C')
}

@[direct_array_access]
fn exact_flat_fn_gen_item_cost(a &flat.FlatAst, node_id flat.NodeId, windows_target bool, mut c_extern_refs map[string]bool, mut stack []flat.NodeId) (int, bool) {
	mut cost := 0
	mut needs_prelude_scan := false
	// `stack` is a reusable buffer: `top` is the live depth, entries below the
	// array length are overwritten in place and only a deeper tree appends, so no
	// per-node push/pop bookkeeping runs. The visiting order is unchanged.
	mut top := 0
	if stack.len == 0 {
		stack << node_id
	} else {
		stack[0] = node_id
	}
	top = 1
	for top > 0 {
		top--
		id := stack[top]
		idx := int(id)
		if idx < 0 || idx >= a.nodes.len {
			continue
		}
		node := unsafe { &a.nodes[idx] }
		cost += flat_cgen_node_cost(node.kind)
		if node.kind == .lock_expr || node.kind == .label_stmt
			|| (node.kind == .defer_stmt && node.value == 'function')
			|| c_call_needs_prelude_scan(a, node) {
			needs_prelude_scan = true
		}
		// A C function taken as a value can be a single qualified ident, not a selector.
		if node.kind == .ident && node.value.starts_with('C.') {
			raw_cfn := naming.c_name(node.value)
			c_extern_refs[node.value] = true
			c_extern_refs[raw_cfn] = true
			if windows_target {
				c_extern_refs[c_winapi_wide_export_name(raw_cfn)] = true
			}
		}
		if node.kind == .selector && node.children_count > 0 && node.value.len > 0 {
			base_id := a.children[node.children_start]
			if int(base_id) >= 0 {
				base := unsafe { &a.nodes[int(base_id)] }
				if base.kind == .ident && base.value == 'C' {
					raw_name := 'C.${node.value}'
					raw_cfn := naming.c_name(raw_name)
					c_extern_refs[raw_name] = true
					c_extern_refs[raw_cfn] = true
					if windows_target {
						c_extern_refs[c_winapi_wide_export_name(raw_cfn)] = true
					}
				}
			}
		}
		for i in 0 .. node.children_count {
			child_id := a.children[node.children_start + i]
			if int(child_id) >= 0 {
				if top < stack.len {
					stack[top] = child_id
				} else {
					stack << child_id
				}
				top++
			}
		}
	}
	return cost, needs_prelude_scan
}

@[inline]
fn flat_cgen_node_cost(kind flat.NodeKind) int {
	return match kind {
		.call, .struct_init { 8 }
		.selector { 6 }
		.assign, .decl_assign, .selector_assign, .index_assign { 5 }
		.array_literal, .array_init, .map_init, .fn_literal, .lambda_expr, .string_interp { 4 }
		.index, .if_expr, .match_stmt, .for_stmt, .for_in_stmt, .select_stmt { 3 }
		.infix, .cast_expr, .as_expr, .or_expr, .return_stmt { 2 }
		else { 1 }
	}
}

fn cache_fn_marker_key(file string, module_name string, name string) string {
	mut hash := u64(1469598103934665603)
	for part in [file, module_name, name] {
		for byte in part.bytes() {
			hash = (hash ^ u64(byte)) * u64(1099511628211)
		}
		hash = (hash ^ u64(0xff)) * u64(1099511628211)
	}
	return hash.hex()
}

// gen_fn_items emits fn items output for c.
fn (mut g FlatGen) gen_fn_items(items []FlatFnGenItem) {
	g.reset_body_name_memo()
	for item in items {
		if int(item.node_id) < 0 || int(item.node_id) >= g.a.nodes.len {
			continue
		}
		g.tc.cur_file = item.file
		g.tc.cur_module = item.module
		node := g.a.nodes[int(item.node_id)]
		is_anon_fn := node.value.starts_with('__anon_fn_') || node.value.contains('.__anon_fn_')
		is_program_fn := item.is_program_specialization
			|| g.is_program_specialization_fn_node(node, int(item.node_id), item.module)
			|| (is_anon_fn && item.module in ['', 'main']) || g.test_files[item.file]
			|| g.cache_program_files[item.file] || item.is_program
		if node.is_mut && item.file.ends_with('.vh') && !is_program_fn {
			continue
		}
		if g.cache_split {
			// Generic templates are source-parsed even when their module object is
			// cached. Program-specific concrete specializations are separated from
			// both source-stable module objects and the frequently edited program
			// translation unit, so the dev dylib can retain them across body edits.
			module_name := if item.is_program_specialization && item.module !in ['', 'main'] {
				'__v_program_specializations'
			} else if is_program_fn || item.module.len == 0 {
				'main'
			} else {
				item.module
			}
			g.writeln('/* V3CACHE_MODULE ${module_name} */')
			g.writeln('/* V3CACHE_FN_BEGIN ${cache_fn_marker_key(item.file, item.module, node.value)} */')
		}
		old_direct_array_access := g.direct_array_access
		g.direct_array_access = item.direct_array_access
		old_ignore_overflow := g.ignore_overflow
		g.ignore_overflow = item.ignore_overflow
		old_user_code_checks := g.user_code_checks
		g.user_code_checks = (g.check_overflow || g.check_casts) && !item.ignore_overflow
			&& g.file_gets_user_code_checks(item.file)
		old_cur_fn_is_specialized := g.cur_fn_is_specialized
		g.cur_fn_is_specialized = g.a.specialized_fn_nodes[int(item.node_id)]
			|| g.is_program_specialization_fn_node(node, int(item.node_id), item.module)
		g.gen_fn_in_module(item.node_id, node, item.module, item.prelude)
		g.cur_fn_is_specialized = old_cur_fn_is_specialized
		g.user_code_checks = old_user_code_checks
		g.ignore_overflow = old_ignore_overflow
		g.direct_array_access = old_direct_array_access
		if g.cache_split {
			g.writeln('/* V3CACHE_FN_END ${cache_fn_marker_key(item.file, item.module, node.value)} */')
		}
	}
}

// file_gets_user_code_checks reports whether functions from `file` get the
// `-check-overflow` negation and shift-count checks, and the `-check-casts` checks.
// The standard library relies on V's defined semantics for these (`-x` wraps,
// `x >> 64` is `0`, `u8(x)` truncates), so only the program's own files and
// modules outside `vlib/` get them.
fn (g &FlatGen) file_gets_user_code_checks(file string) bool {
	if g.cache_program_files[file] || g.test_files[file] {
		return true
	}
	if file.len == 0 || file.ends_with('.vh') {
		// Cached module headers stand in for imported modules.
		return false
	}
	for raw_path in [file, g.a.real_source_path(file)] {
		mut path := raw_path.replace('\\', '/')
		if g.check_scope_vlib_prefixes.len == 0 {
			if path.contains('/vlib/') || path.starts_with('vlib/') {
				return false
			}
			continue
		}
		if !os.is_abs_path(path) {
			path = os.abs_path(path).replace('\\', '/')
		}
		if g.check_scope_vlib_prefixes.any(path.starts_with(it)) {
			return false
		}
	}
	return true
}

// file_is_cache_program_file reports whether `file`, as written or resolved,
// is one of the cached program files, memoizing the answer per file.
fn (g &FlatGen) file_is_cache_program_file(file string, mut memo map[string]bool) bool {
	return cache_program_file_matches(g.a, g.cache_program_files, file, mut memo)
}

// cache_program_file_matches reports whether `file`, as written or resolved, is
// one of `program_files`. It resolves each written path at most once per memo,
// through the AST's table of resolved source paths.
fn cache_program_file_matches(a &flat.FlatAst, program_files map[string]bool, file string, mut memo map[string]bool) bool {
	if program_files.len == 0 {
		return false
	}
	if known := memo[file] {
		return known
	}
	is_program := program_files[file] || program_files[a.real_source_path(file)]
	memo[file] = is_program
	return is_program
}

fn c_backend_fn_file_rank(file string) int {
	if file.ends_with('.c.v') {
		return 1
	}
	return 0
}

fn (g &FlatGen) is_gui_app(force_main_console bool) bool {
	match g.subsystem {
		.windows {
			return true
		}
		.console {
			return false
		}
		.auto {}
	}
	if g.target.os != 'windows' || force_main_console {
		return false
	}
	for flag in g.c_flags {
		clean := flag.trim_space().to_lower_ascii()
		if clean in ['gdi32', '-lgdi32', 'gdi32.lib'] {
			return true
		}
	}
	return false
}

fn windows_gui_stdio_setup(force_console bool) string {
	console_setup := if force_console {
		'\tcon_valid = AllocConsole();\n'
	} else {
		'\tcon_valid = AttachConsole(ATTACH_PARENT_PROCESS);\n'
	}
	return '\tBOOL con_valid = FALSE;\n' + console_setup + '\tFILE* res_fp = 0;\n' + '\terrno_t err;\n' + '\tif (con_valid) {\n' + '\t\terr = freopen_s(&res_fp, "CON", "w", stdout);\n' + '\t\terr = freopen_s(&res_fp, "CON", "w", stderr);\n' + '\t} else {\n' + '\t\terr = freopen_s(&res_fp, "NUL", "w", stdout);\n' + '\t\terr = freopen_s(&res_fp, "NUL", "w", stderr);\n' + '\t}\n' + '\t(void)err;'
}

fn (mut g FlatGen) c_main_declaration(force_main_console bool) string {
	if g.target.os != 'windows' {
		return 'int main(int argc, char** argv) {'
	}
	g.windows_entry_point_generated = true
	g.windows_gui_entry_point = g.is_gui_app(force_main_console)
	if !g.windows_gui_entry_point {
		return 'int wmain(int argc, wchar_t** argv) {'
	}
	return 'int WINAPI wWinMain(HINSTANCE instance, HINSTANCE prev_instance, LPWSTR cmd_line, int show_cmd) {\n' + '\tLPWSTR full_cmd_line = GetCommandLineW(); /* do not use cmd_line */\n' + '\ttypedef LPWSTR*(WINAPI *cmd_line_to_argv)(LPCWSTR, int*);\n' + '\tHMODULE shell32_module = LoadLibrary(L"shell32.dll");\n' + '\tcmd_line_to_argv CommandLineToArgvW = (cmd_line_to_argv)GetProcAddress(shell32_module, "CommandLineToArgvW");\n' + '\tint argc;\n' + '\twchar_t** argv = CommandLineToArgvW(full_cmd_line, &argc);\n' + windows_gui_stdio_setup(force_main_console)
}

fn (mut g FlatGen) gen_synthetic_main_after_fns() {
	g.gen_startup_entry()
	if g.suppress_main {
		if g.needs_no_main_runtime_init_caller() {
			g.gen_no_main_runtime_init_caller()
		}
		return
	}
	if g.test_files.len > 0 {
		if g.cache_split {
			g.writeln('/* V3CACHE_MODULE main */')
		}
		g.gen_test_main()
		return
	}
	if g.has_entry_main() {
		if g.needs_no_main_runtime_init_caller() {
			g.gen_no_main_runtime_init_caller()
		}
		return
	}
	if g.is_shared {
		g.gen_shared_runtime_callers()
		if g.needs_no_main_runtime_init_caller() {
			g.gen_no_main_runtime_init_caller()
		}
		return
	}
	top_level_stmts := g.top_level_stmts()
	if top_level_stmts.len == 0 {
		needs_runtime_init_caller := g.needs_no_main_runtime_init_caller()
		if needs_runtime_init_caller {
			g.gen_no_main_runtime_init_caller()
		}
		if g.object_file_mode || g.suppress_main || g.has_no_main_module()
			|| g.postinclude_directives.len > 0 {
			return
		}
		if g.cache_split && !needs_runtime_init_caller {
			g.writeln('/* V3CACHE_MODULE main */')
		}
		g.gen_top_level_main([]TopLevelStmt{})
		return
	}
	needs_runtime_init_caller := g.needs_no_main_runtime_init_caller()
	if needs_runtime_init_caller {
		g.gen_no_main_runtime_init_caller()
	}
	if g.cache_split && !needs_runtime_init_caller {
		g.writeln('/* V3CACHE_MODULE main */')
	}
	g.gen_top_level_main(top_level_stmts)
}

fn (g &FlatGen) has_no_main_module() bool {
	for node_idx in g.top_level_nodes() {
		node := g.a.nodes[node_idx]
		if node.kind == .module_decl && node.value == 'no_main' {
			return true
		}
	}
	return false
}

fn (mut g FlatGen) gen_executable_cleanup_registration() {
	// Unchanged cleanup bodies live in the cached prefix, outside the selected
	// incremental function set. An edited main must still register that hook.
	if g.module_cleanup_fns.len > 0 || g.is_trace_calls
		|| (g.program_body_only && g.cached_program_cleanup) {
		g.writeln('atexit(_vcleanup);')
	}
}

fn (g &FlatGen) needs_no_main_runtime_init_caller() bool {
	// A native consumer can call an object's exports without entering its V main.
	// Cached exports must use the same protocol for scripts and explicit mains:
	// their object can be reused by either, while the guard belongs to the program.
	return g.test_files.len == 0
		&& (g.cache_split || g.object_file_mode || g.suppress_main || !g.has_entry_main())
		&& (g.a.export_fn_names.len > 0 || g.is_shared)
}

fn (g &FlatGen) export_needs_no_main_runtime_init(module_name string) bool {
	// Builtin exports implement the runtime itself: allocation and startup can
	// reach them before initialization is possible, or from inside _vinit.
	// Application/module exports remain native entry points that initialize V.
	return module_name != 'builtin' && g.needs_no_main_runtime_init_caller()
}

fn (g &FlatGen) needs_closure_runtime_init() bool {
	name := g.tc.closure_runtime_name('closure.closure_init')
	if !g.used_fn_contains(name) && !g.used_fn_contains(g.cname(name)) {
		return false
	}
	return g.has_closure_module()
}

// needs_closure_runtime_state reports whether the program reaches the state of the
// closure runtime, `g_closure`, whose maps only its initializer in `_vinit` creates.
// Every runtime entry point, `closure_init` as well as the public `closure.Lifetime`
// API, goes through `closure_ensure_initialized`, but a program that uses lifetimes
// without creating a closure never calls `closure_init`.
fn (g &FlatGen) needs_closure_runtime_state() bool {
	if g.needs_closure_runtime_init() {
		return true
	}
	name := g.tc.closure_runtime_name('closure.closure_ensure_initialized')
	if !g.used_fn_contains(name) && !g.used_fn_contains(g.cname(name)) {
		return false
	}
	return g.has_closure_module()
}

fn (g &FlatGen) has_closure_module() bool {
	closure_module := g.tc.closure_runtime_name('closure')
	for file, module_name in g.tc.file_modules {
		if module_name != closure_module {
			continue
		}
		// A user module can have this name without loading the builtin runtime.
		source := if !isnil(g.a) {
			g.a.cached_header_sources[file] or { file }
		} else {
			file
		}
		if is_builtin_closure_runtime_file(source) {
			return true
		}
	}
	return false
}

fn (g &FlatGen) needs_gc_runtime_init() bool {
	return g.uses_gc(.boehm) || g.uses_gc(.vgc)
}

fn (g &FlatGen) runtime_init_is_needed() bool {
	return g.const_runtime_inits.len > 0 || g.runtime_inits.len > 0 || g.module_init_fns.len > 0
		|| g.global_inits.len > 0 || g.needs_closure_runtime_init() || g.needs_gc_runtime_init()
}

fn (mut g FlatGen) gen_vinit_call(argc string, argv string) {
	if g.is_shared {
		g.writeln('\t_vinit(${argc}, ${argv});')
	} else {
		g.writeln('\t_vinit();')
	}
}

fn (mut g FlatGen) gen_no_main_runtime_init_caller() {
	if g.cache_split {
		g.writeln('/* V3CACHE_MODULE main */')
	}
	// Keep the guard translation-unit-local, but not function-local. Clang's
	// `internal_linkage` pragma for `-is_o` otherwise gives a local static both a
	// private definition and an external relocation on macOS.
	g.writeln('static bool _v_no_main_initialized = false;')
	// Export wrappers in cached module units share the program's initializer.
	storage := if g.cache_split { '' } else { 'static ' }
	g.writeln('${storage}void _vno_main_init_caller(void) {')
	g.writeln('\tif (_v_no_main_initialized) { return; }')
	// Native constructors can reach an export before main supplies argv. Leave
	// executable initialization for main; libraries must still initialize on call.
	if g.has_builtins && !g.object_file_mode && !g.suppress_main && !g.is_shared {
		has_main := g.has_entry_main() || g.top_level_stmts().len > 0
			|| (!g.has_no_main_module() && g.postinclude_directives.len == 0)
		if has_main {
			g.writeln('\tif (g_main_argv == 0) { return; }')
		}
	}
	g.writeln('\t_v_no_main_initialized = true;')
	// The argument globals stay zero-initialized for library callers.
	// An executable main reaches this helper after setting its process arguments.
	g.gen_trace_startup()
	g.gen_profile_startup_enable()
	if g.runtime_init_is_needed() {
		g.gen_vinit_call('0', '0')
	}
	g.gen_profile_registration()
	if !g.is_shared {
		g.gen_executable_cleanup_registration()
	}
	g.writeln('}')
	if 'vlibc_shim_object' in g.compile_defines {
		// The separate C ABI object must initialize its own private V constants
		// before the consuming program starts its regular runtime and collector.
		g.writeln('__attribute__((constructor(101))) static void _vlibc_shim_initialize(void) {')
		g.writeln('\t_vno_main_init_caller();')
		g.writeln('}')
	}
	g.writeln('')
}

fn (mut g FlatGen) gen_shared_runtime_callers() {
	if g.cache_split {
		g.writeln('/* V3CACHE_MODULE main */')
	}
	if g.target.os != 'windows' {
		g.writeln('__attribute__((constructor))')
	}
	g.writeln('void _vinit_caller(void) {')
	if g.uses_gc(.boehm) {
		// A private collector's marker threads cannot outlive the shared image.
		// An initialized host collector keeps its existing configuration.
		g.writeln('#if (defined(_VGCBOEHM) || defined(CUSTOM_DEFINE_gcboehm)) && defined(GC_THREADS)')
		g.writeln('\tif (GC_is_init_called() == 0) {')
		g.writeln('\t\tGC_set_markers_count(1);')
		g.writeln('\t}')
		g.writeln('#endif')
	}
	g.writeln('\t_vno_main_init_caller();')
	g.writeln('}')
	g.writeln('')
	if g.target.os != 'windows' {
		g.writeln('__attribute__((destructor))')
	}
	g.writeln('void _vcleanup_caller(void) {')
	g.writeln('\tstatic bool once = false;')
	g.writeln('\tif (once) { return; }')
	g.writeln('\tonce = true;')
	g.writeln('\t_vcleanup();')
	if g.coverage_dir.len > 0 {
		g.writeln('\tv_write_coverage_stats();')
	}
	if g.target.os == 'windows' {
		// FlsFree invokes the destructors while their code still belongs to this image.
		g.writeln('#if defined(__TINYC__)')
		g.writeln('\t_v_tinyc_windows_thread_local_cleanup();')
		g.writeln('#endif')
	}
	g.writeln('}')
	g.writeln('')
	if g.target.os == 'windows' && !g.has_exported_dll_main() {
		g.writeln('BOOL WINAPI DllMain(HINSTANCE instance, DWORD reason, LPVOID reserved) {')
		g.writeln('\t(void)instance;')
		g.writeln('\tif (reason == DLL_PROCESS_ATTACH) {')
		g.writeln('\t\t_vinit_caller();')
		g.writeln('\t} else if (reason == DLL_PROCESS_DETACH && reserved == NULL) {')
		// At process termination, other threads have already gone away and the
		// image stays mapped. Run teardown only for an explicit FreeLibrary.
		g.writeln('\t\t_vcleanup_caller();')
		g.writeln('\t}')
		g.writeln('\treturn TRUE;')
		g.writeln('}')
		g.writeln('')
	}
}

fn (g &FlatGen) has_exported_dll_main() bool {
	for _, name in g.a.export_fn_names {
		if name == 'DllMain' {
			return true
		}
	}
	return false
}

fn (g &FlatGen) has_entry_main() bool {
	mut cur_module := ''
	for node_idx in g.top_level_nodes() {
		node := g.a.nodes[node_idx]
		kind_id := node_kind_id(node)
		if kind_id == 77 {
			cur_module = ''
			continue
		}
		if kind_id == 73 {
			cur_module = node.value
			continue
		}
		if kind_id == 61 && node.value == 'main' && (cur_module.len == 0 || cur_module == 'main') {
			return true
		}
	}
	return false
}

fn (g &FlatGen) top_level_stmts() []TopLevelStmt {
	mut stmts := []TopLevelStmt{}
	for file_idx in g.top_level_nodes() {
		file_node := g.a.nodes[file_idx]
		if !g.should_emit_top_level_file(file_idx, file_node) {
			continue
		}
		module_name := g.top_level_file_module_name(file_node)
		for i in 0 .. file_node.children_count {
			child_id := g.a.child(&file_node, i)
			if int(child_id) < g.a.user_code_start {
				continue
			}
			if g.cgen_is_top_level_stmt(child_id) {
				stmts << TopLevelStmt{
					id:     child_id
					file:   file_node.value
					module: if module_name.len == 0 { 'main' } else { module_name }
				}
			}
		}
	}
	return stmts
}

fn (g &FlatGen) should_emit_top_level_file(file_idx int, file_node flat.Node) bool {
	if file_idx < g.a.user_code_start || file_node.kind != .file || file_node.children_count == 0 {
		return false
	}
	module_name := g.top_level_file_module_name(file_node)
	return module_name.len == 0 || module_name == 'main'
}

fn (g &FlatGen) top_level_file_module_name(file_node flat.Node) string {
	for i in 0 .. file_node.children_count {
		child := g.a.child_node(&file_node, i)
		if child.kind == .module_decl {
			return child.value
		}
	}
	return ''
}

fn (mut g FlatGen) gen_top_level_asm() {
	mut program_files := map[string]bool{}
	for file_idx in g.top_level_nodes() {
		// Nearly every top-level node is no file: test the kind before copying it.
		if g.a.nodes[file_idx].kind != .file {
			continue
		}
		file_node := g.a.nodes[file_idx]
		if g.cache_split {
			if !g.has_top_level_asm(flat.NodeId(file_idx)) {
				continue
			}
			module_name := g.top_level_file_module_name(file_node)
			is_program := module_name in ['', 'main'] || g.test_files[file_node.value]
				|| g.file_is_cache_program_file(file_node.value, mut program_files)
			if g.program_body_only && !is_program {
				continue
			}
			owner := if is_program { 'main' } else { module_name }
			// Keep conditional wrappers and their assembly in the same owning unit.
			g.writeln('/* V3CACHE_MODULE ${owner} */')
		}
		for i in 0 .. file_node.children_count {
			g.gen_top_level_asm_node(g.a.child(&file_node, i))
		}
	}
}

fn (g &FlatGen) has_top_level_asm(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind == .asm_stmt {
		return true
	}
	if node.kind in [.file, .block, .comptime_if] {
		for i in 0 .. node.children_count {
			if g.has_top_level_asm(g.a.child(&node, i)) {
				return true
			}
		}
	}
	return false
}

fn (mut g FlatGen) gen_top_level_asm_node(id flat.NodeId) {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return
	}
	// Nearly every child of a file is a declaration: test the kind before
	// copying the node.
	if g.a.nodes[int(id)].kind !in [.asm_stmt, .block, .comptime_if] {
		return
	}
	node := g.a.nodes[int(id)]
	if node.kind == .asm_stmt {
		g.gen_c_inline_asm_stmt(node)
		return
	}
	if node.kind !in [.block, .comptime_if] {
		return
	}
	if node.kind == .comptime_if && g.output_cross_c {
		g.writeln('#if ${g.cross_c_condition(node.value)}')
		if node.children_count > 0 {
			g.gen_top_level_asm_node(g.a.child(&node, 0))
		}
		if node.children_count > 1 {
			g.writeln('#else')
			g.gen_top_level_asm_node(g.a.child(&node, 1))
		}
		g.writeln('#endif')
		return
	}
	for i in 0 .. node.children_count {
		g.gen_top_level_asm_node(g.a.child(&node, i))
	}
}

fn (g &FlatGen) cgen_is_top_level_stmt(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := g.a.nodes[int(id)]
	return match node.kind {
		.expr_stmt, .assign, .decl_assign, .selector_assign, .index_assign, .for_stmt,
		.for_in_stmt, .if_expr, .assert_stmt, .defer_stmt, .label_stmt {
			true
		}
		.block, .comptime_if {
			for i in 0 .. node.children_count {
				if g.cgen_is_top_level_stmt(g.a.child(&node, i)) {
					return true
				}
			}
			false
		}
		else {
			false
		}
	}
}

// should_emit_fn_node reports whether should emit fn node applies in c.
fn (mut g FlatGen) should_emit_fn_node(node flat.Node, node_index int) bool {
	return g.should_emit_fn_node_in_module(node, node_index, g.tc.cur_module, g.tc.cur_file)
}

// should_emit_fn_node_in_module reports whether should emit fn node in module applies in c.
fn (mut g FlatGen) should_emit_fn_node_in_module(node flat.Node, node_index int, module_name string, file_name string) bool {
	qfn := g.qualified_fn_name_in_module_c(module_name, node.value)
	is_program_specialization := g.is_program_specialization_fn_node_with_qfn(node, node_index,
		qfn, file_name)
	return g.should_emit_fn_node_in_module_known(node, node_index, module_name, file_name,
		qfn, is_program_specialization)
}

fn (mut g FlatGen) should_emit_fn_node_in_module_known(node flat.Node, node_index int, module_name string, file_name string, qfn string, is_program_specialization bool) bool {
	if g.should_rename_user_main_for_tests(module_name, node.value) {
		return true
	}
	if module_name == 'builtin' && node.value == 'exit' {
		return true
	}
	if module_name == 'sync' && g.needs_shared_runtime
		&& node.value in ['cpanic', 'cpanic_errno', 'should_be_zero', 'RwMutex.init',
			'RwMutex.lazy_init', 'RwMutex.lock', 'RwMutex.unlock', 'RwMutex.rlock', 'RwMutex.runlock'] {
		return true
	}
	// `array.pointers` is emitted as an intrinsic at call sites; the raw
	// builtin body has an erased `array` receiver and generates invalid C.
	if module_name == 'builtin' && node.value == 'array.pointers' {
		return false
	}
	// The concrete error types are program-specific, including with cached builtins.
	// Emit IError.free beside the interface dispatchers instead of its erased body.
	if module_name == 'builtin' && node.value == 'IError.free' {
		return false
	}
	// Concrete drop_owned calls are emitted as ownership intrinsics at every call
	// site. Their generic bodies retain erased recursive calls and must not be
	// emitted as ordinary C helpers.
	if module_name == 'builtin' && node.value.starts_with('drop_owned_T_') {
		return false
	}
	// `&u8.vbytes` call sites are canonicalized to `byteptr.vbytes`; emitting the
	// raw helper would duplicate the ABI under a misleading `u8__vbytes` name.
	if module_name == 'builtin' && node.value == 'u8.vbytes' {
		return false
	}
	is_anon_fn := node.value.starts_with('__anon_fn_') || qfn.contains('__anon_fn_')
	if is_anon_fn {
		if !g.has_used_fn_filter() || module_name in ['', 'main'] || g.test_files[file_name]
			|| g.cache_program_files[file_name]
			|| g.used_fn_contains_in_module(node.value, module_name) {
			return true
		}
		return false
	}
	if node.generic_params().len == 0 && naming.is_operator_method_name(node.value)
		&& g.test_files[file_name] {
		return true
	}
	if g.should_emit_ierror_method(node.value, qfn) {
		return true
	}
	if is_program_specialization
		&& g.specialization_signature_has_missing_nominal(node, module_name) {
		return false
	}
	if g.fn_node_is_open_generic_template(node, node_index, module_name) {
		return false
	}
	// Every concrete specialization materialized from the combined
	// program/module-cache graph is needed by either main or a cached object.
	// Check for an open template first: cache-wide reachability can retain a raw
	// generic receiver declaration in `specialized_generic_fns`, but it still has
	// no valid C ABI until monomorphization replaces its type parameters.
	if is_program_specialization {
		return true
	}
	if g.has_used_fn_filter() {
		// `qfn` is qualified_fn_name_in_module_c(module_name, node.value).
		dfn := dotted_fn_name_in_module(module_name, node.value)
		if g.used_fn_contains_in_module_known(node.value, module_name, dfn, qfn) {
			return true
		}
		return g.interface_dispatch_method_is_required(node.value)
			|| g.interface_dispatch_method_is_required(dfn)
			|| g.interface_dispatch_method_is_required(qfn)
	}
	return true
}

fn (mut g FlatGen) specialization_signature_has_missing_nominal(node flat.Node, module_name string) bool {
	if g.type_has_missing_qualified_nominal(g.fn_node_return_type(node, module_name)) {
		return true
	}
	for param_type in g.fn_node_param_types(node, module_name) {
		if g.type_has_missing_qualified_nominal(param_type) {
			return true
		}
	}
	return false
}

fn (g &FlatGen) type_has_missing_qualified_nominal(t &types.Type) bool {
	return match t {
		types.Array {
			g.type_has_missing_qualified_nominal(t.elem_type)
		}
		types.ArrayFixed {
			g.type_has_missing_qualified_nominal(t.elem_type)
		}
		types.Channel {
			g.type_has_missing_qualified_nominal(t.elem_type)
		}
		types.Map {
			g.type_has_missing_qualified_nominal(t.key_type)
				|| g.type_has_missing_qualified_nominal(t.value_type)
		}
		types.Pointer {
			g.type_has_missing_qualified_nominal(t.base_type)
		}
		types.FnType {
			if g.type_has_missing_qualified_nominal(t.return_type) {
				return true
			}
			for parameter in t.params {
				param := parameter.typ
				if g.type_has_missing_qualified_nominal(param) {
					return true
				}
			}
			false
		}
		types.OptionType {
			g.type_has_missing_qualified_nominal(t.base_type)
		}
		types.ResultType {
			g.type_has_missing_qualified_nominal(t.base_type)
		}
		types.Struct {
			shape := flat.source_type_shape(t.source_type_id())
			shape.has(.dotted) && !flat.source_type_query(t.source_type_id()).has(.c_prefix)
				&& !shape.has(.bracketed) && !shape.has(.thread_type)
				&& t.source_type_id() !in g.tc.structs
		}
		types.Interface {
			flat.source_type_shape(t.source_type_id()).has(.dotted) && !flat.source_type_shape(t.source_type_id()).has(.bracketed) && t.source_type_id() !in g.tc.interface_names
		}
		types.Enum {
			flat.source_type_shape(t.source_type_id()).has(.dotted) && !flat.source_type_shape(t.source_type_id()).has(.bracketed) && t.source_type_id() !in g.tc.enum_names
		}
		types.SumType {
			flat.source_type_shape(t.source_type_id()).has(.dotted) && !flat.source_type_shape(t.source_type_id()).has(.bracketed) && t.source_type_id() !in g.tc.sum_types.ids
		}
		types.Alias {
			g.type_has_missing_qualified_nominal(t.base_type)
		}
		types.MultiReturn {
			for part in t.types {
				if g.type_has_missing_qualified_nominal(part) {
					return true
				}
			}
			false
		}
		else {
			false
		}
	}
}

fn (g &FlatGen) fn_node_is_open_generic_template(node flat.Node, node_index int, module_name string) bool {
	if node.generic_params().len > 0 {
		return true
	}
	if node.value.index_u8(`.`) < 0 {
		return false
	}
	// A monomorphized clone substitutes every type parameter, so its receiver
	// arguments are concrete even when a type is spelled with one capital letter
	// (`Encoder[F].encode`, specialized for a user `struct F`).
	if g.a.specialized_fn_nodes[node_index] {
		return false
	}
	receiver := node.value.all_before_last('.')
	// This declaration gate must inspect the source spelling authoritatively. The
	// shared expression cache can already contain a negative result for the same
	// string from a different resolution context during cache-wide generation.
	base, args, ok := parse_shared_generic_app_parts(receiver)
	if !ok || args.len == 0 {
		return false
	}
	// Receiver declarations encode their own generic parameters in the receiver
	// text. During cache-wide self-host generation the declaration can outlive
	// the short-name generic-struct index, so recognize the canonical V generic
	// parameter spelling directly as well.
	for arg in args {
		clean := arg.trim_space()
		if clean.len == 1 && clean[0] >= `A` && clean[0] <= `Z` {
			return true
		}
	}
	mut candidates := [base]
	if !base.contains('.') && module_name.len > 0 && module_name !in ['main', 'builtin'] {
		candidates << '${module_name}.${base}'
	}
	for candidate in candidates {
		candidate_id := flat.source_type_existing_id(candidate) or { continue }
		params := g.tc.struct_generic_params[candidate_id] or { continue }
		for arg in args {
			arg_id := flat.source_type_existing_id(arg.trim_space()) or { continue }
			if arg_id in params {
				return true
			}
		}
	}
	return false
}

fn (g &FlatGen) is_program_specialization_fn_node(node flat.Node, node_index int, module_name string) bool {
	if g.a.specialized_fn_nodes[node_index] {
		return true
	}
	if g.tc.specialized_generic_fns.len == 0 {
		return false
	}
	qfn := g.qualified_fn_name_in_module_c(module_name, node.value)
	return g.is_program_specialization_fn_node_with_qfn(node, node_index, qfn, g.tc.cur_file)
}

fn (g &FlatGen) is_program_specialization_fn_node_with_qfn(node flat.Node, node_index int, qfn string, file_name string) bool {
	if g.a.specialized_fn_nodes[node_index] {
		return true
	}
	synthetic_name := c_short_name_view(node.value)
	// The program unit defines every auto-str helper, whichever code asked for it
	// first. A module object only calls them: the cache records which ones it
	// calls, so that a program that reads the module from its header defines them
	// too, and an object never has a helper that a program defines as well.
	if synthetic_name.starts_with('__v_autostr_') {
		return true
	}
	if synthetic_name.starts_with('__v_sum_eq_') || synthetic_name.starts_with('__v_struct_eq_')
		|| synthetic_name.starts_with('__v_default_clone_') {
		return g.cache_program_files[file_name]
			|| g.cache_program_files[g.a.real_source_path(file_name)]
	}
	if g.tc.specialized_generic_fns.len == 0 {
		return false
	}
	return node.value in g.tc.specialized_generic_fns || qfn in g.tc.specialized_generic_fns
		|| g.cname(node.value) in g.tc.specialized_generic_fns
}

// is_auto_str_helper_name reports whether `name` is a synthesized auto-str helper.
fn is_auto_str_helper_name(name string) bool {
	return c_short_name_view(name).starts_with('__v_autostr_')
}

fn is_generated_fn_after_markused(name string) bool {
	return name.starts_with('__anon_fn_')
}

// used_fn_contains reports whether used fn contains applies in c.
fn (g &FlatGen) used_fn_contains(name string) bool {
	if name.len == 0 || isnil(g.used_fns) {
		return false
	}
	return (*g.used_fns)[name]
}

fn (g &FlatGen) used_fn_contains_in_module(name string, module_name string) bool {
	return g.used_fn_contains_in_module_known(name, module_name, dotted_fn_name_in_module(module_name,
		name), '')
}

// used_fn_contains_in_module_known is used_fn_contains_in_module for a caller
// that already built `dfn` (dotted_fn_name_in_module) and possibly `qfn`
// (qualified_fn_name_in_module_c; empty: not computed yet).
fn (g &FlatGen) used_fn_contains_in_module_known(name string, module_name string, dfn string, known_qfn string) bool {
	if module_name.len > 0 && module_name != 'main' && module_name != 'builtin'
		&& has_module_prefix(name, module_name) {
		if g.used_fn_contains(name) {
			return true
		}
		cfn := g.cname(name)
		if cfn != name && g.used_fn_contains(cfn) {
			return true
		}
	}
	if g.used_fn_contains(dfn) {
		return true
	}
	qfn := if known_qfn.len > 0 {
		known_qfn
	} else {
		g.qualified_fn_name_in_module_c(module_name, name)
	}
	if g.used_fn_contains(qfn) {
		return true
	}
	if module_name.len == 0 || module_name == 'main' || module_name == 'builtin' {
		// A spelling equal to `dfn` or `qfn` was looked up above. Here `dfn` is
		// usually `name` itself and the C name usually `qfn`.
		if name != dfn && name != qfn && g.used_fn_contains(name) {
			return true
		}
		cfn := g.cname(name)
		return cfn != dfn && cfn != qfn && g.used_fn_contains(cfn)
	}
	return false
}

// has_used_fn_filter reports whether has used fn filter applies in c.
fn (g &FlatGen) has_used_fn_filter() bool {
	return !isnil(g.used_fns) && g.used_fns.len > 0 && g.used_fn_contains('main')
}

// Candidate names are declaration keys; only their receiver component is a source type.
fn generic_method_candidate_for_decl(name string, ret types.Type, params []types.Type) GenericMethodCandidate {
	receiver := name.all_before_last('.')
	base, _, is_generic := parse_shared_generic_app_parts(receiver)
	return GenericMethodCandidate{
		name:                name
		ret:                 ret
		params:              params
		receiver_id:         flat.source_type_id(receiver)
		receiver_base_id:    if is_generic { flat.source_type_id(base) } else { 0 }
		receiver_is_generic: is_generic
	}
}

fn (mut g FlatGen) precompute_generic_method_candidate_index() {
	g.generic_method_candidates.clear()
	for name, ret in g.tc.fn_ret_types {
		if !name.contains('[') || !name.contains('.') {
			continue
		}
		method := name.all_after_last('.')
		receiver := name.all_before_last('.')
		if method.len == 0 || !receiver.contains('[') {
			continue
		}
		base_receiver := receiver.all_before('[')
		if base_receiver.len == 0 {
			continue
		}
		candidate := generic_method_candidate_for_decl(name, ret,
			g.tc.fn_param_types[name] or { []types.Type{} })
		g.add_generic_method_candidate(flat.source_type_id(base_receiver), method, candidate)
		short_receiver := base_receiver.all_after_last('.')
		if short_receiver != base_receiver {
			g.add_generic_method_candidate(flat.source_type_id(short_receiver), method, candidate)
		}
	}
}

fn (mut g FlatGen) add_generic_method_candidate(receiver_id u32, method string, candidate GenericMethodCandidate) {
	g.generic_method_candidates[receiver_id][method] << candidate
}

// qualified_fn_name supports qualified fn name handling for FlatGen.
fn (g &FlatGen) qualified_fn_name(name string) string {
	return g.qualified_fn_name_in_module_c(g.tc.cur_module, name)
}

fn (g &FlatGen) export_fn_name_in_module(module_name string, name string) ?string {
	qname := dotted_fn_name_in_module(module_name, name)
	if export_name := g.a.export_fn_names[qname] {
		return export_name
	}
	if (module_name.len == 0 || module_name == 'main' || module_name == 'builtin')
		&& name in g.a.export_fn_names {
		return g.a.export_fn_names[name]
	}
	return none
}

fn (g &FlatGen) export_fn_c_abi_key(module_name string, name string) ?string {
	export_name := g.export_fn_name_in_module(module_name, name) or { return none }
	mut owners := [module_name]
	if module_name == 'main' {
		owners << ''
	} else if module_name == '' {
		owners << 'main'
	}
	for owner in owners {
		key := '${owner}\x01C.${export_name}'
		if key in g.tc.c_fn_module_ret_types {
			return key
		}
	}
	suffix := '\x01C.${export_name}'
	for key, _ in g.tc.c_fn_module_ret_types {
		if key.ends_with(suffix) {
			return key
		}
	}
	return none
}

fn export_lookup_module(module_name string) string {
	return if module_name in ['', 'main'] { 'main' } else { module_name }
}

fn export_c_abi_lookup_key(module_name string, export_name string) string {
	return '${export_lookup_module(module_name)}\x01${export_name}'
}

fn (mut g FlatGen) precompute_export_lookups() {
	g.export_c_abi_decls.clear()
	g.main_export_owners.clear()
	if g.a.export_fn_names.len == 0 {
		return
	}
	for qname, export_name in g.a.export_fn_names {
		mut owners := g.main_export_owners[export_name] or { []string{} }
		if qname !in owners {
			owners << qname
			g.main_export_owners[export_name] = owners
		}
	}
	old_tc_file := if isnil(g.tc) { '' } else { g.tc.cur_file }
	old_tc_module := if isnil(g.tc) { '' } else { g.tc.cur_module }
	mut cur_file := ''
	mut cur_module := ''
	mut file_c_abi_decls := map[string]flat.NodeId{}
	mut file_exports := map[string]bool{}
	for idx in g.top_level_nodes() {
		node := g.a.nodes[idx]
		if node.kind == .file {
			cur_file = node.value
			cur_module = ''
			file_c_abi_decls.clear()
			file_exports.clear()
			continue
		}
		if node.kind == .module_decl {
			cur_module = node.value
			continue
		}
		if node.kind == .fn_decl {
			if g.a.export_fn_names.len > 0 {
				if export_name := g.export_fn_name_in_module(cur_module, node.value) {
					key := export_c_abi_lookup_key(cur_module, export_name)
					file_exports[key] = true
					if local_decl := file_c_abi_decls[key] {
						g.export_c_abi_decls[key] = local_decl
					}
				}
			}
			if g.a.export_fn_names.len > 0 && cur_module in ['', 'main'] && !isnil(g.tc) {
				g.tc.cur_file = cur_file
				g.tc.cur_module = if cur_module.len == 0 { 'main' } else { cur_module }
				g.note_main_export_c_abi_wrapper(node, cur_module)
			}
			continue
		}
		if node.kind != .c_fn_decl {
			continue
		}
		export_name := node.value.trim_string_left('C.')
		key := export_c_abi_lookup_key(cur_module, export_name)
		if key !in g.export_c_abi_decls {
			g.export_c_abi_decls[key] = flat.NodeId(idx)
		}
		if export_name in g.main_export_owners && key !in file_c_abi_decls {
			// A declaration next to the V definition is its explicit ABI contract.
			// Keep the first such declaration regardless of whether it precedes
			// or follows the definition; other files retain first-decl fallback.
			file_c_abi_decls[key] = flat.NodeId(idx)
			if file_exports[key] {
				g.export_c_abi_decls[key] = flat.NodeId(idx)
			}
		}
	}
	if !isnil(g.tc) {
		g.tc.cur_file = old_tc_file
		g.tc.cur_module = old_tc_module
	}
}

// note_main_export_c_abi_wrapper records a main-module function exported under
// its own C name whose C ABI signature differs from its V one. An export presents
// the C ABI (the platform `int` stays C `int`, as V1 emitted it), so such a
// function gets an internal name and its export becomes a wrapper, like every
// export under another name. Otherwise C callers would pass and read 32-bit ints
// where the function uses V's 64-bit `int`.
fn (mut g FlatGen) note_main_export_c_abi_wrapper(node flat.Node, module_name string) {
	name := node.value.trim_string_left('main.')
	export_name := g.export_fn_name_in_module(module_name, node.value) or { return }
	if export_name != g.cname(name) || node.generic_params().len > 0 {
		return
	}
	mut differs := c_abi_spells_platform_int(g.tc.parse_resolution_type(node.typ))
	for i in 0 .. node.children_count {
		if differs {
			break
		}
		param := g.a.child_node(&node, i)
		if param.kind != .param || param.typ == 0 || param.typ == flat.source_type_id('...') {
			continue
		}
		differs = c_abi_spells_platform_int(g.tc.parse_resolution_type(param.typ))
	}
	if differs {
		g.main_export_c_abi_wrappers[name] = true
	}
}

// c_abi_spells_platform_int reports whether a type is spelled differently in a C
// ABI signature than in V's own: c_extern_interop_type_name keeps the platform
// `int` as C `int`, also behind pointers, aliases and function types.
fn c_abi_spells_platform_int(t types.Type) bool {
	match t {
		types.Primitive {
			return t.size == 0 && t.props.has(.integer) && !t.props.has(.unsigned)
		}
		types.Pointer {
			return c_abi_spells_platform_int(t.base_type)
		}
		types.Alias {
			return c_abi_spells_platform_int(t.base_type)
		}
		types.FnType {
			if c_abi_spells_platform_int(t.return_type) {
				return true
			}
			for param in t.params {
				if c_abi_spells_platform_int(param.typ) {
					return true
				}
			}
			return false
		}
		else {
			return false
		}
	}
}

fn (g &FlatGen) export_fn_c_abi_decl(module_name string, name string) ?flat.Node {
	export_name := g.export_fn_name_in_module(module_name, name) or { return none }
	key := export_c_abi_lookup_key(module_name, export_name)
	if idx := g.export_c_abi_decls[key] {
		return g.a.nodes[int(idx)]
	}
	return none
}

// export_fn_c_abi_decl_of_other_module returns the `fn C.name()` declaration that
// export_fn_c_abi_key found, when a module other than the exporting one has it.
fn (g &FlatGen) export_fn_c_abi_decl_of_other_module(module_name string, name string) ?flat.Node {
	key := g.export_fn_c_abi_key(module_name, name) or { return none }
	owner, c_name := key.split_once('\x01') or { return none }
	idx := g.export_c_abi_decls[export_c_abi_lookup_key(owner, c_name.trim_string_left('C.'))] or {
		return none
	}
	return g.a.nodes[int(idx)]
}

fn (g &FlatGen) export_fn_uses_c_abi(module_name string, name string) bool {
	if _ := g.export_fn_c_abi_decl(module_name, name) {
		return true
	}
	if _ := g.export_fn_c_abi_key(module_name, name) {
		return true
	}
	export_name := g.export_fn_name_in_module(module_name, name) or { return false }
	return export_name in g.inlined_c_declared_fns
}

fn (g &FlatGen) main_export_needs_internal_name(module_name string, name string) bool {
	if module_name !in ['', 'main'] {
		return false
	}
	if !(g.main_export_c_abi_wrappers.len > 0
		&& g.main_export_c_abi_wrappers[name.trim_string_left('main.')])
		&& !g.export_fn_uses_c_abi(module_name, name) {
		return false
	}
	export_name := g.export_fn_name_in_module(module_name, name) or { return false }
	return export_name == g.cname(name.trim_string_left('main.'))
}

// qualified_fn_name_in_module supports qualified fn name in module handling for c.
// qualified_fn_name_in_module_c is the memoizing FlatGen variant of
// qualified_fn_name_in_module (the c_name cache absorbs the sanitize cost;
// asked ~46k times per build on the call-emission path).
fn (g &FlatGen) qualified_fn_name_in_module_c(module_name string, name string) string {
	if module_name in ['', 'main', 'builtin'] && name in ['free', 'main.free', 'builtin.free'] {
		return 'v_free'
	}
	if name == 'panic'
		&& (module_name.len == 0 || module_name == 'main' || module_name == 'builtin') {
		return 'v_panic'
	}
	synthetic_name := c_short_name_view(name)
	if synthetic_name.starts_with('__v_sum_eq_') || synthetic_name.starts_with('__v_autostr_')
		|| synthetic_name.starts_with('__v_struct_eq_')
		|| synthetic_name.starts_with('__v_default_clone_') {
		return g.cname(synthetic_name)
	}
	// Vinix links directly to `main__kmain`, the long-standing C symbol for a
	// function in the main module. Keep that freestanding ABI even though V3
	// normally shortens main-module symbols.
	if (g.tc.autofree_mode || g.target.os == 'vinix') && module_name in ['', 'main'] {
		clean_name := name.trim_string_left('main.')
		// Keep the receiver and operator together. Sanitizing the operator
		// alone loses its spelling and disagrees with indexed assignments.
		if naming.is_operator_method_name(clean_name) {
			return g.cname(clean_name)
		}
		if clean_name.contains('.') {
			receiver := clean_name.all_before_last('.')
			method := c_short_name_view(clean_name)
			return 'main__${g.cname(receiver)}_${g.cname(method)}'
		}
		return 'main__${g.cname(clean_name)}'
	}
	if module_name.len > 0 && module_name != 'main' && module_name != 'builtin' {
		return g.cname('${module_name}.${name}')
	}
	if name == 'free' {
		return 'v_free'
	}
	if name == 'new_map' && (module_name.len == 0 || module_name == 'main') {
		return 'main__new_map'
	}
	return g.cname(name)
}

fn qualified_fn_name_in_module(module_name string, name string) string {
	if module_name == 'builtin' && name == 'free' {
		return 'v_free'
	}
	if name == 'panic'
		&& (module_name.len == 0 || module_name == 'main' || module_name == 'builtin') {
		return 'v_panic'
	}
	synthetic_name := c_short_name_view(name)
	if synthetic_name.starts_with('__v_sum_eq_') || synthetic_name.starts_with('__v_autostr_')
		|| synthetic_name.starts_with('__v_struct_eq_')
		|| synthetic_name.starts_with('__v_default_clone_') {
		return c_name(synthetic_name)
	}
	if module_name.len > 0 && module_name != 'main' && module_name != 'builtin' {
		return c_name('${module_name}.${name}')
	}
	if name == 'free' {
		return 'v_free'
	}
	if name == 'new_map' && (module_name.len == 0 || module_name == 'main') {
		return 'main__new_map'
	}
	return c_name(name)
}

fn is_main_fn_in_main_module(module_name string, name string) bool {
	return name == 'main' && (module_name.len == 0 || module_name == 'main')
}

fn (g &FlatGen) should_rename_user_main_for_tests(module_name string, name string) bool {
	return g.test_files.len > 0 && is_main_fn_in_main_module(module_name, name)
}

fn (g &FlatGen) fn_c_name_in_module(module_name string, name string) string {
	return g.fn_c_name_in_module_known(module_name, name, '')
}

// fn_c_name_in_module_known is fn_c_name_in_module for a caller that already
// computed `qualified_fn_name_in_module_c(module_name, name)` (empty: not yet).
fn (g &FlatGen) fn_c_name_in_module_known(module_name string, name string, qualified_c_name string) string {
	if enum_method_name := g.enum_method_c_name_in_module(module_name, name) {
		return enum_method_name
	}
	if g.suppress_main && is_main_fn_in_main_module(module_name, name) {
		return g.cname('main.main')
	}
	if g.should_rename_user_main_for_tests(module_name, name) {
		return g.test_user_main_c_name()
	}
	if shadow_name := g.main_runtime_shadow_fn_c_name(module_name, name) {
		return shadow_name
	}
	if g.main_export_needs_internal_name(module_name, name) {
		return g.cname('main.${name}')
	}
	if qualified_c_name.len > 0 {
		return qualified_c_name
	}
	return g.qualified_fn_name_in_module_c(module_name, name)
}

const c_main_runtime_shadow_fn_names = {
	'new_map': true
	'accept':  true
	'perror':  true
	'sync':    true
	'syncfs':  true
	'id':      true
	// The C preamble keeps `typedef uint8_t byte;`.
	'byte':    true
}

fn (g &FlatGen) main_runtime_shadow_fn_c_name(module_name string, name string) ?string {
	if module_name.len != 0 && module_name != 'main' && !name.starts_with('main.') {
		// Every rule below needs a function of `main`, by module or by name.
		return none
	}
	// Use the reserved namespace so source names such as main__sync stay distinct.
	if name in ['main.sync', 'main.syncfs'] {
		return '__internal_symbol_libc_${name[5..]}'
	}
	// System headers define these names as macros. Keep main__near etc. available to V.
	if name in ['main.near', 'main.far', 'main.pascal', 'main.cdecl', 'main.small', 'main.hyper',
		'main.h_addr', 'main.s6_addr', 'main.s_addr', 'main.s_host', 'main.s_net', 'main.s_imp',
		'main.s_impno', 'main.s_lh'] {
		return '__internal_symbol_macro_${name[5..]}'
	}
	short_name := name.trim_string_left('main.')
	if (module_name in ['', 'main'] || name.len > short_name.len) && c_libc_fn_names[short_name]
		&& g.main_declares_fn(short_name) {
		// `main__time` can be the name of a const or of another function of main.
		return '__internal_symbol_libc_${short_name}'
	}
	if module_name !in ['', 'main'] || name.starts_with('C.') {
		return none
	}
	if name in ['sync', 'syncfs'] {
		return '__internal_symbol_libc_${name}'
	}
	if name in ['near', 'far', 'pascal', 'cdecl', 'small', 'hyper', 'h_addr', 's6_addr', 's_addr',
		's_host', 's_net', 's_imp', 's_impno', 's_lh'] {
		return '__internal_symbol_macro_${name}'
	}
	mut c_type_name := false
	if !isnil(g.tc) {
		if type_id := cgen_existing_qualified_type_id('C', name) {
			c_type_name = type_id in g.tc.structs || type_id in g.tc.c_typedef_structs
		}
	}
	main_fn_decl := g.main_declares_fn(name)
	c_fn_name := !isnil(g.tc)
		&& ('C.${name}' in g.tc.fn_ret_types || 'C.${name}' in g.tc.fn_param_types)
		&& main_fn_decl
	// A function defined (or declared `static`) by an included C/Objective-C source
	// owns its bare name in the translation unit. V1 always named main functions
	// `main__name`, so such a V function must keep that name instead of conflicting.
	c_source_fn_name := name != 'main' && main_fn_decl && g.inlined_c_fns[name]
	needs_export_wrapper := g.main_export_needs_internal_name(module_name, name)
	export_name_owned := g.main_export_name_owned_by_other_fn(module_name, name)
	if !c_main_runtime_shadow_fn_names[name] && !g.inlined_c_typedef_names[name] && !c_type_name
		&& !c_fn_name && !c_source_fn_name && !needs_export_wrapper && !export_name_owned {
		return none
	}
	return g.cname('main.${name}')
}

fn (g &FlatGen) main_declares_fn(name string) bool {
	return fn_decl_module_key('main', name) in g.fn_decl_ret_types
		|| fn_decl_module_key('', name) in g.fn_decl_ret_types
}

fn (g &FlatGen) main_export_name_owned_by_other_fn(module_name string, name string) bool {
	if module_name !in ['', 'main'] {
		return false
	}
	natural_name := g.cname(name.trim_string_left('main.'))
	for qname in g.main_export_owners[natural_name] {
		if qname != name && qname != 'main.${name}' {
			return true
		}
	}
	return false
}

fn (g &FlatGen) test_user_main_c_name() string {
	base := 'main__user_main'
	if !g.c_fn_symbol_exists(base) {
		return base
	}
	limit := g.a.nodes.len + 2
	for idx in 1 .. limit {
		candidate := '${base}_${idx}'
		if !g.c_fn_symbol_exists(candidate) {
			return candidate
		}
	}
	return '${base}_${limit}'
}

fn (g &FlatGen) c_fn_symbol_exists(candidate string) bool {
	mut cur_module := ''
	for node_idx in g.top_level_nodes() {
		node := g.a.nodes[node_idx]
		kind_id := node_kind_id(node)
		if kind_id == 77 {
			cur_module = ''
			continue
		}
		if kind_id == 73 {
			cur_module = node.value
			continue
		}
		if kind_id != 61 {
			continue
		}
		if g.qualified_fn_name_in_module_c(cur_module, node.value) == candidate {
			return true
		}
		if export_name := g.export_fn_name_in_module(cur_module, node.value) {
			if export_name == candidate {
				return true
			}
		}
	}
	return false
}

// Concrete calls must use the symbol selected for the declaration, even when
// checker metadata also registers a short spelling of its generic arguments.
fn (g &FlatGen) selected_specialized_method_c_name(name string) ?string {
	if !name.contains('].') || g.specialized_method_c_names.len == 0 {
		return none
	}
	if selected := g.specialized_method_c_names[name] {
		return selected
	}
	receiver := name.all_before_last('.')
	method := name.all_after_last('.')
	base_source_id, args_source_ids, ok := g.shared_generic_app_parts(flat.source_type_id(receiver))
	base := flat.source_type_name(base_source_id)

	if !ok || args_source_ids.len == 0 { return none }
	qualified_base := if !flat.source_type_shape(base_source_id).has(.dotted) && g.tc.cur_module !in ['',
		'main', 'builtin'] {
		'${g.tc.cur_module}.${base}'
	} else {
		base
	}
	mut canonical_args := []string{cap: args_source_ids.len}
	for arg_source_id in args_source_ids {
		arg_source_id_2 := arg_source_id

		resolved := g.tc.parse_type(arg_source_id_2)
		if resolved is types.Unknown { return none }
		canonical_args << resolved.name()
	}
	canonical := '${qualified_base}[${canonical_args.join(', ')}].${method}'
	return g.specialized_method_c_names[canonical] or { none }
}

// direct_call_name supports direct call name handling for FlatGen.
// direct_call_name is direct_call_name_uncached memoized per callee name. The C
// name depends on the name, the current module and file, and tables that are
// fixed while bodies are generated. `C.` names stay uncached: they can register a
// libc compatibility helper. So do the entry point names, whose answer can scan
// for a free symbol.
@[direct_array_access]
fn (mut g FlatGen) direct_call_name(name string) string {
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.call_names.len == 0 || !call_name_is_memoizable(name) {
		return g.direct_call_name_uncached(name)
	}
	slot := c_name_recent_slot(name) & (body_call_name_slots - 1)
	// The masked slot is in bounds; borrow the entry without copying it.
	mut entry := unsafe { &memo.call_names[slot] }
	if entry.generation == memo.name_generation && entry.has_direct && entry.name == name {
		return entry.value
	}
	result := g.direct_call_name_uncached(name)
	// The uncached lookup can replace this slot with another name's entry.
	if entry.generation == memo.name_generation && entry.name == name {
		entry.has_direct = true
		entry.value = result
	} else {
		memo.call_names[slot] = BodyCallNameQuery{
			name:       name
			generation: memo.name_generation
			has_direct: true
			value:      result
		}
	}
	return result
}

@[direct_array_access; inline]
fn call_name_is_memoizable(name string) bool {
	if name.len < 2 || (name[0] == `C` && name[1] == `.`) {
		return false
	}
	return !(name.len == 4 && name == 'main') && !(name.len == 9 && name == 'main.main')
}

// call_node_name_takes_declared_rule reports whether direct_call_name_for_call_node
// answers `name` with direct_call_name(name) through its rule for a declared,
// non-generic function: no bracketed exact specialization, no specialized generic
// of that name, and a registered signature. The answer depends on the name, the
// current module and tables that are fixed while bodies are generated.
@[direct_array_access]
fn (mut g FlatGen) call_node_name_takes_declared_rule(name string) bool {
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.call_names.len == 0 {
		return g.call_node_name_takes_declared_rule_uncached(name)
	}
	slot := c_name_recent_slot(name) & (body_call_name_slots - 1)
	mut entry := unsafe { &memo.call_names[slot] }
	if entry.generation == memo.name_generation && entry.node_rule != 0 && entry.name == name {
		return entry.node_rule == 1
	}
	takes := g.call_node_name_takes_declared_rule_uncached(name)
	rule := if takes { u8(1) } else { u8(2) }
	// The uncached lookup can replace this slot with another name's entry.
	if entry.generation == memo.name_generation && entry.name == name {
		entry.node_rule = rule
	} else {
		memo.call_names[slot] = BodyCallNameQuery{
			name:       name
			generation: memo.name_generation
			node_rule:  rule
		}
	}
	return takes
}

fn (mut g FlatGen) call_node_name_takes_declared_rule_uncached(name string) bool {
	if name.contains('[') && name.contains(']') && (name in g.tc.fn_ret_types
		|| name in g.tc.fn_param_types
		|| g.cname(name) in g.tc.specialized_generic_fns) {
		return false
	}
	if _ := g.exact_specialized_generic_call_name(name) {
		return false
	}
	return (name in g.tc.fn_ret_types || name in g.tc.fn_param_types)
		&& name !in g.tc.fn_generic_params
}

fn (mut g FlatGen) direct_call_name_uncached(name string) string {
	if selected := g.selected_specialized_method_c_name(name) {
		return selected
	}
	synthetic_name := c_short_name_view(name)
	// The length and first-byte guards below only skip comparisons that cannot match; this
	// runs for every direct call, and most names match none of the special cases.
	if synthetic_name.len > 5 && synthetic_name[0] == `_` && (synthetic_name.starts_with('__v_sum_eq_')
		|| synthetic_name.starts_with('__v_autostr_')
		|| synthetic_name.starts_with('__v_struct_eq_')
		|| synthetic_name.starts_with('__v_default_clone_')) {
		return g.cname(synthetic_name)
	}
	if (name.len == 16 || name.len == 17 || name.len == builtin_map_set_fn_key.len)
		&& (name in ['builtin.map__set', 'builtin_map__set', 'builtin__map__set']
			|| name == builtin_map_set_fn_key) {
		return 'map__set'
	}
	if g.c_decl_abi_names.len > 0 {
		if abi_name := g.c_decl_abi_names[name] {
			return abi_name
		}
		if abi_name := g.c_decl_abi_names[g.cname(name)] {
			return abi_name
		}
	}
	if enum_method_name := g.enum_method_c_name_in_module('', name) {
		return enum_method_name
	}
	if compat_name := g.libc_compat_call_name(name) {
		return compat_name
	}
	if g.test_files.len > 0 && (name == 'main' || name == 'main.main') {
		return g.test_user_main_c_name()
	}
	if g.suppress_main && (name == 'main' || name == 'main.main') {
		// `-d no_main` renames the entry `main` to `main__main`; a call to it must use
		// the renamed symbol rather than the bare `main`.
		return g.cname('main.main')
	}
	if (name.len == 4 || name.len == 9 || name.len == 12)
		&& name in ['free', 'main.free', 'builtin.free'] {
		return 'v_free'
	}
	if shadow_name := g.main_runtime_shadow_fn_c_name(g.tc.cur_module, name) {
		return shadow_name
	}
	match name.len {
		7 {
			if name == 'new_map' {
				if g.tc.cur_module == 'builtin' {
					return 'new_map'
				}
				return 'main__new_map'
			}
			if name == 'int_str' {
				return 'int__str'
			}
		}
		8 {
			if name == 'bool_str' {
				return 'bool__str'
			}
		}
		12 {
			if name == 'char.vstring' {
				return 'charptr__vstring'
			}
		}
		21 {
			if name == 'char.vstring_with_len' {
				return 'charptr__vstring_with_len'
			}
		}
		else {}
	}
	if (g.tc.autofree_mode || g.target.os == 'vinix') && g.tc.cur_module in ['', 'main'] {
		legacy_name := name.trim_string_left('main.')
		legacy_c_name := g.qualified_fn_name_in_module_c('main', legacy_name)
		if 'main\x01${legacy_name}' in g.non_generic_fn_names_by_module
			|| 'main\x01main.${legacy_name}' in g.non_generic_fn_names_by_module
			|| '\x01${legacy_name}' in g.non_generic_fn_names_by_module
			|| '\x01main.${legacy_name}' in g.non_generic_fn_names_by_module
			|| g.c_fn_symbol_exists(legacy_c_name) {
			return legacy_c_name
		}
	}
	// The default of a field of a main struct is a function of main, which is also called where a
	// generic function of another module creates the struct.
	if (g.tc.autofree_mode || g.target.os == 'vinix') && name.starts_with('__anon_fn_') {
		candidate := g.qualified_fn_name_in_module_c('main', name)
		if g.c_fn_symbol_exists(candidate) {
			return candidate
		}
	}
	// Comptime-expanded calls in a library module can name a method of a
	// main-module type without the `main.` qualifier (e.g. `Name.from_json_string`).
	// Under -autofree its definition is `main__Name_from_json_string`.
	if g.tc.autofree_mode && g.tc.cur_module !in ['', 'main'] {
		legacy_name := name.trim_string_left('main.')
		if legacy_name.count('.') == 1
			&& flat.source_type_id(legacy_name.all_before('.')) in g.tc.structs {
			candidate := g.qualified_fn_name_in_module_c('main', legacy_name)
			if candidate != g.cname(name) && g.c_fn_symbol_exists(candidate) {
				return candidate
			}
		}
	}
	return g.cname(name)
}

fn (g &FlatGen) enum_method_c_name_in_module(module_name string, name string) ?string {
	// Most direct calls are plain functions. Reject them before selecting a
	// context or probing a cache; self-host cgen reaches this path hundreds of
	// thousands of times.
	if !name.contains('.') {
		return none
	}
	// The receiver of an enum method resolves through enum_selector_base_name,
	// which needs an enum or type alias with the receiver's last component.
	if !g.name_may_reach_enum(c_owner_name_view(name)) {
		return none
	}
	mut cache := if module_name.len == 0 {
		g.enum_method_cache
	} else {
		g.qualified_enum_method_cache
	}
	if !isnil(cache) {
		context_module := if module_name.len == 0 { g.tc.cur_module } else { module_name }
		cache.select_context(g.tc.cur_file, context_module)
		if cache.last_valid && cache.last_name.len == name.len
			&& (unsafe { cache.last_name.str == name.str } || cache.last_name == name) {
			if cache.last_value.len > 0 {
				return cache.last_value
			}
			return none
		}
		if cached := cache.entries[name] {
			cache.last_name = name
			cache.last_value = cached
			cache.last_valid = true
			if cached.len > 0 {
				return cached
			}
			return none
		}
	}
	result := g.enum_method_c_name_in_module_uncached(module_name, name) or {
		if !isnil(cache) {
			cache.entries[name] = ''
			cache.last_name = name
			cache.last_value = ''
			cache.last_valid = true
		}
		return none
	}
	if !isnil(cache) {
		cache.entries[name] = result
		cache.last_name = name
		cache.last_value = result
		cache.last_valid = true
	}
	return result
}

fn (g &FlatGen) enum_method_c_name_in_module_uncached(module_name string, name string) ?string {
	qualified := if module_name !in ['', 'main', 'builtin'] && !has_module_prefix(name, module_name) {
		'${module_name}.${name}'
	} else {
		name
	}
	dot := qualified.last_index_u8(`.`)
	if dot <= 0 || dot + 1 >= qualified.len {
		return none
	}
	receiver := unsafe { qualified.substr_unsafe(0, dot) }
	method := unsafe { qualified.substr_unsafe(dot + 1, qualified.len) }
	if _ := g.enum_selector_base_name(flat.source_type_id(receiver)) {
		// An operator overload of an enum alias gets its C name in the internal
		// namespace, as other operator overloads do. `g.cname(method)` spells no
		// operator (`Pitch.+` and `Pitch.<` were both `Pitch__`).
		if naming.is_operator_method_name(qualified) {
			return g.cname('${g.enum_type_codegen_name(receiver)}.${method}')
		}
		return '${g.enum_type_c_name(receiver)}_${g.cname(method)}'
	}
	return none
}

fn (mut g FlatGen) direct_call_name_for_call(id flat.NodeId, name string) string {
	if selected := g.selected_specialized_method_c_name(name) {
		return selected
	}
	if int(id) >= 0 && int(id) < g.a.nodes.len {
		call_node_ref := g.a.node(id)
		call_node := g.a.nodes[int(id)]
		if call_node.kind == .call && call_node.children_count > 0 {
			fn_node := g.a.child_node(call_node_ref, 0)
			if shadow_name := g.main_runtime_shadow_call_c_name(call_node, fn_node) {
				return shadow_name
			}
		}
	}
	if enum_method := g.enum_method_c_name_in_module('', name) {
		return enum_method
	}
	// Synthesized helpers carry their complete, globally unique C symbol in the
	// source name. Their owning module only controls cache-object placement; it
	// must not be prepended to calls made from that same module.
	if name.starts_with('__v_sum_eq_') || name.starts_with('__v_autostr_')
		|| name.starts_with('__v_struct_eq_') || name.starts_with('__v_default_clone_') {
		return g.direct_call_name(name)
	}
	if !name.contains('.') && g.tc.cur_module.len > 0 && g.tc.cur_module !in ['main', 'builtin'] {
		qname := '${g.tc.cur_module}.${name}'
		qcname := g.qualified_fn_name_in_module_c(g.tc.cur_module, name)
		if qname in g.tc.specialized_generic_fns || qcname in g.tc.specialized_generic_fns
			|| qname in g.tc.fn_generic_params
			|| g.non_generic_fn_decl_exists_in_module(name, g.tc.cur_module) {
			return qcname
		}
	}
	if g.test_files.len > 0 && (name == 'main' || name == 'main.main') {
		if resolved := g.resolved_call_name(id) {
			if resolved == 'main' || resolved == 'main.main' {
				return g.test_user_main_c_name()
			}
		}
		return g.c_extern_export_name(g.cname(name))
	}
	// Monomorphization has already selected this exact concrete method. Do not
	// run overload-style candidate matching again: same-named types from two
	// modules can have indistinguishable container arguments at C ABI level.
	if specialized := g.exact_specialized_generic_call_name(name) {
		return g.direct_call_name(specialized)
	}
	if alias := g.flattened_generic_method_short_alias(name) {
		return g.cname(alias)
	}
	if specialized := g.specialized_generic_method_name_for_call_with_arg_count(id, name, -1) {
		// In autofree mode main-module methods are declared with the `main__`
		// prefix. Route through direct_call_name so the call uses the same symbol.
		return g.direct_call_name(specialized)
	}
	return g.direct_call_name(name)
}

fn (mut g FlatGen) direct_call_name_for_call_node(id flat.NodeId, node &flat.Node, name string) string {
	if node.children_count > 0 {
		fn_node := g.a.child_node(node, 0)
		if shadow_name := g.main_runtime_shadow_call_c_name(node, fn_node) {
			return shadow_name
		}
	}
	// Most callees are declared, non-generic functions: the rules below reach
	// direct_call_name(name) for them, and that outcome is remembered per name.
	if g.call_node_name_takes_declared_rule(name) {
		return g.direct_call_name(name)
	}
	// A bracketed callee is the exact specialization selected by monomorphization.
	// Its runtime arguments may expose only the alias target (`string` for a
	// `MyString` alias), so re-inferring here would silently select another body.
	if name.contains('[') && name.contains(']') && (name in g.tc.fn_ret_types
		|| name in g.tc.fn_param_types
		|| g.cname(name) in g.tc.specialized_generic_fns) {
		// Keep the exact type arguments, while still allowing the ordinary direct-call
		// path to select the current module's concrete receiver specialization.
		return g.direct_call_name_for_call(id, name)
	}
	if specialized := g.exact_specialized_generic_call_name(name) {
		// A comptime-expanded call node can retain the first clone's specialization.
		// Prefer the specialization inferred from this clone's concrete arguments.
		if specialized.contains('_T_') {
			// Rewritten explicit calls retain their semantic type arguments in the call
			// node. They are authoritative even when a surrounding selector/index has
			// installed its result type as the current C-generation expectation.
			if node.call_type_args().len > 0 {
				return g.direct_call_name(specialized)
			}
			// The type that the context expects can be the one of an outer expression: in
			// `println(same(x).str())`, `same(x)` is not a `string`. In `return vec(1.0, 1.0)`
			// it is the type of the call, and the literals alone do not give it.
			old_expected := g.expected_expr_type
			if !g.expr_gives_value_of(g.expected_expr_node, id) {
				g.expected_expr_type = cgen_void_type
			}
			defer {
				g.expected_expr_type = old_expected
			}
			call_ret := g.call_default_return_type(id)
			if declared_ret := g.tc.fn_ret_types[specialized] {
				// Transformed explicit generic calls already carry the correct concrete
				// callee. Preserve it when its signature agrees with the call node; literal
				// arguments alone are insufficient to recover `new_tls[i8](-3)`.
				if declared_ret.source_type_id() != 0
					&& cgen_types_equal_after_alias_erasure(declared_ret, call_ret) {
					return g.direct_call_name(specialized)
				}
			}
			base := specialized.all_before('_T_')
			if inferred := g.inferred_generic_plain_fn_name_for_call(id, node, base) {
				return g.direct_call_name(inferred)
			}
		}
		return g.direct_call_name(specialized)
	}
	// A transformed method call already carries the exact non-generic declaration
	// selected by the checker/transformer. Do not reinterpret it as a same-spelled
	// generic receiver method from another module (for example,
	// decoder2.Decoder.decode_string vs json2.Decoder[T].decode_string).
	if (name in g.tc.fn_ret_types || name in g.tc.fn_param_types) && name !in g.tc.fn_generic_params {
		return g.direct_call_name(name)
	}
	if specialized := g.specialized_generic_method_name_for_call_args(node, name, int(node.children_count) - 1) {
		return g.cname(specialized)
	}
	return g.direct_call_name_for_call(id, name)
}

// expr_gives_value_of reports whether the value of the expression `outer` is the value of `id`:
// they are the same node, or `id` is inside `( )` or the last expression of an `unsafe` block.
fn (g &FlatGen) expr_gives_value_of(outer flat.NodeId, id flat.NodeId) bool {
	if outer == id {
		return true
	}
	if !g.valid_node_id(outer) {
		return false
	}
	node := unsafe { &g.a.nodes[int(outer)] }
	if node.kind !in [.paren, .block, .expr_stmt] || node.children_count == 0 {
		return false
	}
	return g.expr_gives_value_of(g.a.child(node, int(node.children_count) - 1), id)
}

fn (g &FlatGen) exact_specialized_generic_call_name(name string) ?string {
	if g.skip_generics {
		return none
	}
	if name !in g.tc.specialized_generic_fns {
		return none
	}
	if g.tc.cur_module.len > 0 && g.tc.cur_module !in ['main', 'builtin'] {
		qualified := '${g.tc.cur_module}.${name}'
		if qualified in g.tc.specialized_generic_fns {
			return qualified
		}
	}
	return name
}

fn (g &FlatGen) flattened_generic_method_short_alias(name string) ?string {
	if g.skip_generics {
		return none
	}
	if !name.contains('.') {
		return none
	}
	receiver := name.all_before_last('.')
	method := name.all_after_last('.')
	if receiver.len == 0 || method.len == 0 {
		return none
	}
	for short_receiver in cgen_flattened_generic_receiver_short_variants(receiver) {
		candidate := '${short_receiver}.${method}'
		if candidate in g.tc.fn_param_types || candidate in g.tc.fn_ret_types {
			return candidate
		}
	}
	return none
}

fn (mut g FlatGen) libc_compat_call_name(name string) ?string {
	if name.starts_with('C.') {
		cfn := g.cname(name)
		wide_cfn := g.c_extern_export_name(cfn)
		if wide_cfn != cfn {
			return wide_cfn
		}
	}
	// `builtin.v_gettid()` reaches libc through `C.gettid()` on Linux/glibc, but
	// that symbol is not declared by all usable C header sets. Route it through a
	// tiny runtime compatibility helper instead of emitting an undeclared call.
	if name == 'C.gettid' {
		g.libc_compat_fns['gettid'] = true
		return 'v_runtime_gettid'
	}
	if name in ['C.v_filelock_lock', 'C.v_filelock_unlock'] {
		g.libc_compat_fns['filelock'] = true
		return g.cname(name)
	}
	return none
}

fn (mut g FlatGen) preseed_libc_compat_fns() {
	refs := g.c_extern_referenced_symbols()
	if refs['C.syscall'] || refs['syscall'] {
		g.libc_compat_fns[c_libc_compat_syscall_decl_key] = true
	}
	if refs['C.gettid'] || refs['gettid'] || g.used_fn_contains_in_module('v_gettid', 'builtin') {
		g.libc_compat_fns['gettid'] = true
	}
	if refs['C.v_filelock_lock'] || refs['C.v_filelock_unlock']
		|| g.used_fn_contains_in_module('FileLock.lock_handle', 'filelock')
		|| g.used_fn_contains_in_module('FileLock.lock_fd', 'filelock')
		|| g.used_fn_contains_in_module('FileLock.close_lock', 'filelock') {
		g.libc_compat_fns['filelock'] = true
	}
}

fn (g &FlatGen) test_user_main_fn_value_c_name(id flat.NodeId, node flat.Node) ?string {
	if g.test_files.len == 0 || node.kind != .ident || node.value != 'main' {
		return none
	}
	looked_up := g.tc.cur_scope.lookup_id(node.name_id()) or { cgen_void_type }
	if looked_up !is types.Void {
		return none
	}
	if resolved := g.tc.resolved_fn_value_name(id) {
		if resolved == 'main' || resolved == 'main.main' {
			return g.test_user_main_c_name()
		}
		return none
	}
	if g.usable_expr_type(id) is types.FnType {
		return g.test_user_main_c_name()
	}
	return none
}

fn (g &FlatGen) import_alias_module(alias string) ?string {
	if alias.len == 0 {
		return none
	}
	mut cache := g.import_alias_cache
	if !isnil(cache) {
		cur_file := if g.tc == unsafe { nil } { '' } else { g.tc.cur_file }
		cache.select_context(cur_file, '')
		if cache.last_valid && cache.last_name.len == alias.len
			&& (unsafe { cache.last_name.str == alias.str } || cache.last_name == alias) {
			if cache.last_value.len > 0 {
				return cache.last_value
			}
			return none
		}
		if cached := cache.entries[alias] {
			cache.last_name = alias
			cache.last_value = cached
			cache.last_valid = true
			if cached.len > 0 {
				return cached
			}
			return none
		}
	}
	result := g.import_alias_module_uncached(alias) or {
		if !isnil(cache) {
			cache.entries[alias] = ''
			cache.last_name = alias
			cache.last_value = ''
			cache.last_valid = true
		}
		return none
	}
	if !isnil(cache) {
		cache.entries[alias] = result
		cache.last_name = alias
		cache.last_value = result
		cache.last_valid = true
	}
	return result
}

fn (g &FlatGen) import_alias_module_uncached(alias string) ?string {
	if g.tc != unsafe { nil } && g.tc.cur_file.len > 0 {
		key := g.tc.cur_file + '\n' + alias
		if mod := g.tc.file_imports[key] {
			return mod
		}
	}
	if mod := g.modules[alias] {
		if !mod.contains('.') && mod == alias {
			return none
		}
		return mod
	}
	return none
}

fn (g &FlatGen) import_alias_module_for_file(alias string, file string) ?string {
	if alias.len == 0 || g.tc == unsafe { nil } {
		return none
	}
	if file.len > 0 {
		if mod := g.cached_file_import(file, alias) {
			return mod
		}
	}
	return none
}

fn (g &FlatGen) selector_base_module(name string) ?string {
	if name.len == 0 {
		return none
	}
	if g.tc != unsafe { nil } {
		current := if g.tc.cur_module.len > 0 { g.tc.cur_module } else { 'main' }
		short := current.all_after_last('.')
		if name == current || name == short || name == g.const_storage_name(current, short) {
			if g.current_module_const_ref_name(short) != none {
				return none
			}
			return current
		}
	}
	if g.tc != unsafe { nil } && g.tc.cur_file.len > 0 {
		key := g.tc.cur_file + '\n' + name
		if mod := g.tc.file_imports[key] {
			return mod
		}
	}
	if mod := g.modules[name] {
		return mod
	}
	if mod := g.tc.imports[name] {
		return mod
	}
	// A file can qualify a symbol with the name of its own module (`m.f` written inside
	// `m`). No import statement records that, so without this check the qualified name
	// reaches the C output verbatim and the C compiler reports the module name itself as
	// an undeclared identifier.
	if g.tc != unsafe { nil } && name == g.tc.cur_module {
		return g.tc.cur_module
	}
	return none
}

fn (g &FlatGen) selector_base_is_module(name string, member string, selector &flat.Node) bool {
	if _ := g.selector_base_module_for_member(name, member, selector) {
		return true
	}
	return false
}

// selector_base_module_for_member returns the module that `name` means before `member` in
// `selector`, or in the node that was made from it.
fn (g &FlatGen) selector_base_module_for_member(name string, member string, selector &flat.Node) ?string {
	if g.tc != unsafe { nil } {
		current := if g.tc.cur_module.len > 0 { g.tc.cur_module } else { 'main' }
		// As in the checker, an import comes before the own module of the same name. The file
		// that wrote the selector decides: a function also gets the field defaults that another
		// file wrote.
		if selector_base_names_module(name, current) {
			if mod := g.import_alias_module_for_file(name, g.node_source_file(selector)) {
				if mod != current { return mod }
			}
		}
		short := current.all_after_last('.')
		if name == current || name == short || name == g.const_storage_name(current, short)
			|| name == '${current}.${short}' {
			if g.current_module_const_ref_name(short) != none {
				storage := g.const_storage_name(current, member)
				if storage in g.const_vals || storage in g.tc.const_types {
					return current
				}
			}
		}
	}
	return g.selector_base_module(name)
}

// selector_base_names_module reports whether `base` is `current`, its last
// segment, or `current.<last segment>`, without building those strings.
fn selector_base_names_module(base string, current string) bool {
	if base == current {
		return true
	}
	short_start := current.last_index_u8(`.`) + 1
	short_len := current.len - short_start
	if base.len == short_len {
		return current.ends_with(base)
	}
	if base.len != current.len + 1 + short_len || !base.starts_with(current)
		|| base[current.len] != `.` {
		return false
	}
	for i in 0 .. short_len {
		if base[current.len + 1 + i] != current[short_start + i] {
			return false
		}
	}
	return true
}

fn (g &FlatGen) current_module_selector_const_name(base string, member string, selector &flat.Node) ?string {
	current := if g.tc.cur_module.len > 0 { g.tc.cur_module } else { 'main' }
	if !selector_base_names_module(base, current) {
		return none
	}
	if g.selector_base_is_local_value(base) || g.current_module_global_type_for_ident(base) != none {
		return none
	}
	mod := g.selector_base_module_for_member(base, member, selector) or { return none }
	if mod != current {
		return none
	}
	storage := g.const_storage_name(mod, member)
	if storage !in g.const_vals {
		return none
	}
	return storage
}

fn (g &FlatGen) current_module_global_type_for_ident(name string) ?types.Type {
	current := if g.tc.cur_module.len > 0 { g.tc.cur_module } else { 'main' }
	qualified := qualify_name_in_module(current, name)
	// main and builtin use bare global keys; an imported global can overwrite
	// their bare owner entry without replacing the direct global type.
	if current !in ['main', 'builtin'] && (g.global_modules[qualified] or { '' }) != current {
		return none
	}
	return g.global_types[qualified] or { none }
}

fn (g &FlatGen) selector_base_is_value(name string) bool {
	if name.len == 0 {
		return false
	}
	if g.tc != unsafe { nil } && g.tc.cur_scope != unsafe { nil } {
		if typ := g.tc.cur_scope.lookup_id(flat.source_type_id(name)) {
			if typ !is types.Void {
				return true
			}
		}
	}
	if _ := g.current_param_type(name) {
		return true
	}
	if _ := g.global_type_for_ident(name) {
		return true
	}
	return false
}

fn (g &FlatGen) selector_base_is_local_value(name string) bool {
	if name.len == 0 {
		return false
	}
	if _ := g.current_param_type(name) {
		return true
	}
	if g.cur_scope_has_local_name(name) {
		if _ := g.global_type_for_ident(name) {
			return g.local_shadows_global(name)
		}
		return true
	}
	return false
}

// selector_base_names_import reports whether the ident is the module in `mod.name`, although a
// constant may have that name too. As in gen_selector, the imports of the file come first.
fn (g &FlatGen) selector_base_names_import(id flat.NodeId, node &flat.Node) bool {
	if g.const_call_name_is_absent(node) {
		return false
	}
	if g.import_alias_module_for_file(node.value, g.cur_fn_source_file) == none
		&& g.import_alias_module_for_file(node.value, g.tc.cur_file) == none {
		return false
	}
	parent_id := g.a.parent(id)
	if int(parent_id) < 0 {
		return false
	}
	parent := g.a.node(parent_id)
	return parent.kind == .selector && g.a.child(parent, 0) == id
}

fn (g &FlatGen) has_import_alias(alias string) bool {
	if _ := g.import_alias_module(alias) {
		return true
	}
	return false
}

// dotted_fn_name supports dotted fn name handling for FlatGen.
fn (g &FlatGen) dotted_fn_name(name string) string {
	return dotted_fn_name_in_module(g.tc.cur_module, name)
}

// dotted_fn_name_in_module supports dotted fn name in module handling for c.
// has_module_prefix reports whether `name` starts with `module_name` followed by
// a dot, like `name.starts_with('${module_name}.')` without building the prefix.
@[inline]
fn has_module_prefix(name string, module_name string) bool {
	return name.len > module_name.len && name[module_name.len] == `.`
		&& name.starts_with(module_name)
}

fn dotted_fn_name_in_module(module_name string, name string) string {
	if module_name.len > 0 && module_name != 'main' && module_name != 'builtin' {
		return '${module_name}.${name}'
	}
	return name
}

// qualify_name_in_module supports qualify name in module handling for c.
fn qualify_name_in_module(module_name string, name string) string {
	if module_name.len == 0 || module_name == 'main' || module_name == 'builtin' {
		return name
	}
	if name.contains('.') {
		return name
	}
	return '${module_name}.${name}'
}

// ownership_cleanup_fn_name is the name that the checker records the drops of a
// function under (TypeChecker.qualify_fn_name always adds the module). A method
// name such as `Row.total` has a dot, but it does not have the module yet.
fn ownership_cleanup_fn_name(module_name string, name string) string {
	if module_name.len == 0 || module_name == 'main' || module_name == 'builtin'
		|| name.starts_with('${module_name}.') {
		return name
	}
	return '${module_name}.${name}'
}

// gen_fn emits fn output for c.
fn (mut g FlatGen) gen_fn(node flat.Node) {
	g.reset_body_name_memo()
	g.gen_fn_in_module(flat.empty_node, node, g.tc.cur_module, FnPreludePlan{})
}

fn (g &FlatGen) fn_decl_attributes(node_id flat.NodeId) []string {
	if int(node_id) < 0 {
		return []string{}
	}
	if attrs := g.decl_attrs[int(node_id)] {
		return attrs
	}
	if g.a.specialized_fn_nodes[int(node_id)] {
		node := g.a.nodes[int(node_id)]
		if node.pos.is_valid() {
			return g.decl_attrs_by_source_position[flat_fn_source_position_key(node)] or {
				[]string{}
			}
		}
	}
	return []string{}
}

// fn_decl_section_c_attribute returns the `section("...")` C attribute of a
// function, used by ISRs and vector tables that the linker must place at a
// fixed address. MSVC has no equivalent, so it gets nothing.
fn (g &FlatGen) fn_decl_section_c_attribute(node_id flat.NodeId) ?string {
	if int(node_id) < 0 || g.ccompiler == 'msvc' {
		return none
	}
	section := cgen_decl_attr_arg(g.fn_decl_attributes(node_id), 'section') or { return none }
	return 'section("${c_escape(section)}")'
}

fn (g &FlatGen) fn_node_callconv_prefix(node flat.Node) string {
	attrs := g.decl_attrs_by_source_position[flat_fn_source_position_key(node)] or {
		return ''
	}
	callconv := cgen_decl_attr_arg(attrs, 'callconv') or { return '' }
	return 'VCALLCONV(${callconv}) '
}

// GCC requires function definition attributes to precede the declarator.
fn (g &FlatGen) fn_decl_c_attribute(node_id flat.NodeId) string {
	if int(node_id) < 0 || g.ccompiler == 'msvc' {
		return ''
	}
	attrs := g.fn_decl_attributes(node_id)
	mut c_attrs := []string{}
	for raw_attr in attrs {
		match cgen_attr_name_view(raw_attr) {
			'_constructor' { c_attrs << 'constructor' }
			'_destructor' { c_attrs << 'destructor' }
			else {}
		}
	}
	if section := g.fn_decl_section_c_attribute(node_id) {
		c_attrs << section
	}
	if c_attrs.len == 0 {
		return ''
	}
	return '__attribute__((${c_attrs.join(', ')})) '
}

// Keep the external declaration and let the C optimizer choose which hinted
// calls to inline. In particular, cached modules still need a callable symbol.
fn (g &FlatGen) fn_decl_inlining_prefix(node_id flat.NodeId) string {
	mut inline_hint := false
	for raw_attr in g.fn_decl_attributes(node_id) {
		attr := cgen_attr_name_view(raw_attr)
		if attr == 'noinline' {
			return if g.ccompiler == 'msvc' {
				'__declspec(noinline) '
			} else {
				'V_NOINLINE '
			}
		}
		inline_hint = inline_hint || attr == 'inline'
	}
	if inline_hint {
		return if g.ccompiler == 'msvc' { '__inline ' } else { 'inline ' }
	}
	return ''
}

fn (g &FlatGen) fn_decl_noreturn_prefix(node_id flat.NodeId) string {
	if int(node_id) >= 0 && g.tc.declaration_has_attribute(node_id, 'noreturn') {
		return 'VNORETURN '
	}
	return ''
}

// Earlier callers and users of cached modules see only the prototype.
// For a live function the public name belongs to a generated dispatch
// wrapper. The attribute belongs to its separately named implementation.
fn (mut g FlatGen) write_forward_noreturn(id flat.NodeId, module_name string) {
	prefix := g.fn_decl_noreturn_prefix(id)
	if prefix != '' && !g.is_live_function(id, module_name) {
		g.write(prefix)
	}
}

// A `@[naked]` (or the older `@[_naked]`) body is the whole function: the
// compiler must not wrap it in a prologue and epilogue, or the hand-written
// `ret` returns through a frame it never set up. Keep it separate from
// fn_decl_c_attribute so body generation can detect naked functions. MSVC is
// left out: its `__declspec(naked)` is x86-only, and it has no inline assembly
// for the body to begin with.
fn (g &FlatGen) fn_decl_naked_prefix(node_id flat.NodeId) string {
	if g.ccompiler == 'msvc' {
		return ''
	}
	for raw_attr in g.fn_decl_attributes(node_id) {
		if cgen_attr_name_view(raw_attr) in ['naked', '_naked'] {
			return '__attribute__((naked)) '
		}
	}
	return ''
}

fn (mut g FlatGen) write_method_c_name(id flat.NodeId, node flat.Node, method_name string) {
	call_name := g.method_call_name_for_call(id, node, method_name)
	if call_name in ['builtin.map__set', 'builtin_map__set', 'builtin__map__set']
		|| call_name == builtin_map_set_fn_key {
		g.write('map__set')
		return
	}
	if node.children_count > 0 {
		fn_node := g.a.child_node(&node, 0)
		if fn_node.children_count > 0 {
			receiver_type := concrete_receiver_type(g.usable_expr_type(g.a.child(fn_node, 0)))
			if receiver_type is types.Enum {
				g.write_macro_safe_v_function_name(g.direct_call_name(call_name))
				return
			}
			if receiver_type !is types.Unknown && receiver_type !is types.Void {
				cname := g.method_call_c_name(call_name, receiver_type)
				g.write_macro_safe_v_function_name(cname)
				return
			}
		}
	}
	// Keep the name-based fallback for synthetic or partially typed calls.
	g.write_macro_safe_v_function_name(g.direct_call_name(call_name))
}

// method_call_c_name resolves a concrete method call to the C symbol of its
// definition. Under -autofree, methods of main-module types are emitted as
// `main__Recv_method` rather than `Recv__method`.
fn (g &FlatGen) method_call_c_name(call_name string, receiver_type types.Type) string {
	plain := g.cname(call_name)
	if !g.tc.autofree_mode || !(receiver_type is types.Struct) {
		return plain
	}
	receiver := flat.source_type_name(receiver_type.source_type_id())
	if receiver.len == 0 || receiver.contains('.') {
		return plain
	}
	clean := call_name.trim_string_left('main.')
	if !clean.contains('.') || clean.all_before_last('.') != receiver {
		return plain
	}
	return g.qualified_fn_name_in_module_c('main', clean)
}

fn (mut g FlatGen) gen_channel_close_call(base_id flat.NodeId, node flat.Node) {
	g.write('sync__Channel__close(')
	if g.channel_close_receiver_needs_deref(base_id) {
		g.write('*(')
		g.gen_expr(base_id)
		g.write(')')
	} else {
		g.write('(sync__Channel*)(')
		g.gen_expr(base_id)
		g.write(')')
	}
	g.write(', ')
	g.gen_channel_close_errors(node)
	g.write(')')
}

fn (mut g FlatGen) gen_channel_close_errors(node flat.Node) {
	if node.children_count <= 1 {
		g.write('array_new(sizeof(IError), 0, 0)')
		return
	}
	count := node.children_count - 1
	ierror_type := g.tc.parse_type(flat.source_type_id('IError'))
	g.write('new_array_from_c_array(${count}, ${count}, sizeof(IError), ${g.cpp_copy_source_prefix()}(IError[]){')
	for i in 1 .. node.children_count {
		if i > 1 {
			g.write(', ')
		}
		g.gen_expr_with_expected_type(g.a.child(&node, i), ierror_type)
	}
	g.write('}${g.cpp_copy_source_suffix()})')
}

fn (mut g FlatGen) gen_channel_try_call(node flat.Node, fn_node flat.Node) bool {
	if fn_node.kind != .selector || fn_node.children_count == 0
		|| fn_node.value !in ['try_push', 'try_pop'] || node.children_count < 2 {
		return false
	}
	base_id := g.a.child(&fn_node, 0)
	base_type := concrete_receiver_type(g.usable_expr_type(base_id))
	if base_type !is types.Channel {
		return false
	}
	channel_type := base_type as types.Channel
	arg_id := g.channel_try_push_source_arg(g.a.child(&node, 1))
	if fn_node.value == 'try_push' {
		elem_ct := g.value_c_type(channel_type.elem_type)
		if fixed := array_fixed_type(channel_type.elem_type) {
			tmp := g.tmp_count
			g.tmp_count++
			tmp_name := '_try_push_${tmp}'
			src := g.fixed_array_copy_source_string(arg_id, types.Type(fixed))
			g.write('({ ${elem_ct} ${tmp_name}; memmove(${tmp_name}, ${src}, sizeof(${tmp_name})); sync__Channel__try_push(')
			g.gen_channel_try_receiver(base_id)
			g.write(', &${tmp_name}); })')
			return true
		}
		g.write('sync__Channel__try_push(')
		g.gen_channel_try_receiver(base_id)
		g.write(', &(${elem_ct}[]){')
		g.gen_expr_with_expected_type(arg_id, channel_type.elem_type)
		g.write('})')
		return true
	}
	g.write('sync__Channel__try_pop(')
	g.gen_channel_try_receiver(base_id)
	g.write(', ')
	g.gen_channel_try_pop_arg(arg_id, channel_type.elem_type)
	g.write(')')
	return true
}

fn (g &FlatGen) channel_try_push_source_arg(arg_id flat.NodeId) flat.NodeId {
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return arg_id
	}
	cast := g.a.nodes[int(arg_id)]
	if cast.kind != .cast_expr || cast.children_count == 0
		|| !type_is_void_pointer(g.tc.parse_type(cast.source_value_id())) || cast.pos.is_valid() {
		return arg_id
	}
	addr_id := g.a.child(&cast, 0)
	addr := g.a.nodes[int(addr_id)]
	if addr.kind != .prefix || addr.op != .amp || addr.children_count == 0 {
		return arg_id
	}
	value_id := g.a.child(&addr, 0)
	// A synthetic cast has no source position. The transform wrapped this
	// non-pointer channel value as `voidptr(&value)` solely for the runtime
	// method's opaque parameter. The channel C lowering supplies that address
	// itself, so recover the original value here. Preserve explicit source casts.
	return value_id
}

fn (mut g FlatGen) gen_channel_try_receiver(base_id flat.NodeId) {
	if g.channel_close_receiver_needs_deref(base_id) {
		g.write('*(')
		g.gen_expr(base_id)
		g.write(')')
		return
	}
	g.gen_expr(base_id)
}

fn (mut g FlatGen) gen_channel_try_pop_arg(arg_id flat.NodeId, elem_type &types.Type) {
	arg_node := g.a.nodes[int(arg_id)]
	if arg_node.kind == .paren && arg_node.children_count > 0 {
		g.gen_channel_try_pop_arg(g.a.child(&arg_node, 0), elem_type)
		return
	}
	if arg_node.kind == .prefix && arg_node.op == .amp {
		g.gen_expr(arg_id)
		return
	}
	actual := unalias_type(g.usable_expr_type(arg_id))
	if actual is types.Pointer && !types.channel_element_storage_matches(actual, elem_type) {
		g.gen_expr(arg_id)
		return
	}
	// A pointer element is received into its own slot, not into its pointee.
	g.write('&(')
	gen_expr_lvalue(mut g, arg_id)
	g.write(')')
}

fn (mut g FlatGen) gen_compiler_default_free_call(fn_node flat.Node, resolved_target_name string) bool {
	if fn_node.kind != .selector || fn_node.value != 'free' || fn_node.children_count == 0 {
		return false
	}
	if resolved_target_name.len > 0 && resolved_target_name !in ['free', 'builtin.free'] {
		return false
	}
	base_id := g.a.child(&fn_node, 0)
	base_type := g.usable_expr_type(base_id)
	if base_type is types.Void || base_type is types.Unknown {
		return false
	}
	if resolved_target_name in ['free', 'builtin.free'] && cgen_type_is_pointer_like(base_type) {
		if g.pointer_free_needs_aligned_free(base_type) {
			g.write('v_aligned_free(')
		} else {
			g.write('free(')
		}
		g.gen_expr(base_id)
		g.write(')')
		return true
	}
	clean := concrete_receiver_type(base_type)
	if _ := array_like_type(clean) {
		return false
	}
	if clean is types.Map || clean is types.String {
		return false
	}
	if g.receiver_has_method(base_type, 'free') {
		return false
	}
	g.write('((void)0)')
	return true
}

fn cgen_type_is_pointer_like(t &types.Type) bool {
	if t is types.Pointer {
		return true
	}
	if t is types.Alias {
		if t.source_type_id() in [flat.source_type_charptr, flat.source_type_byteptr,
			flat.source_type_voidptr] {
			return true
		}
		return cgen_type_is_pointer_like(t.base_type)
	}
	return false
}

fn pointer_free_base_type(t types.Type) ?types.Type {
	clean := unalias_type(t)
	if clean is types.Pointer {
		return *unalias_type(clean.base_type)
	}
	return none
}

fn (g &FlatGen) pointer_free_needs_aligned_free(t &types.Type) bool {
	base_type := pointer_free_base_type(t) or { return false }
	mut seen := map[u32]bool{}
	// Windows manual builtin malloc and memdup also use _aligned_malloc. Only C.free
	// releases pointers from the C allocator; it bypasses this builtin free path.
	return g.tc.requires_aligned_allocation(base_type) || g.global_fixed_array_type_has_aligned_struct(base_type, mut seen)
}

fn (g &FlatGen) receiver_has_method(base_type &types.Type, method string) bool {
	mut names := []u32{}
	raw := types.unwrap_pointer(base_type)
	if raw_name := receiver_method_type_name(raw) {
		names << raw_name
	}
	clean := concrete_receiver_type(base_type)
	if clean_name := receiver_method_type_name(clean) {
		if clean_name !in names {
			names << clean_name
		}
	}
	for name in names {
		if g.receiver_method_registered(name, method) {
			return true
		}
		for registry_alias_id, target_id in g.tc.type_aliases.ids {
			if target_id == name {
				alias := flat.source_type_name(registry_alias_id)
				alias_method := '${alias}.${method}'
				if g.fn_key_registered(alias_method) {
					return true
				}
			}
		}
	}
	return false
}

fn (g &FlatGen) receiver_method_registered(type_name_id u32, method string) bool {
	type_name := flat.source_type_name(type_name_id)
	if type_name_id == 0 {
		return false
	}
	mut receivers := []string{}
	for receiver in [type_name,
		flat.source_type_name(flat.source_type_syntax(type_name_id).unqualified()),
		flat.source_type_name(g.tc.qualify_type_name(type_name_id))] {
		if receiver.len > 0 && receiver !in receivers {
			receivers << receiver
		}
	}
	for receiver in receivers {
		if resolved := g.tc.concrete_method_signature_key(flat.source_type_id(receiver), method) {
			if g.fn_key_registered(resolved) {
				return true
			}
		}
		resolved := g.resolve_method_name(flat.source_type_id(receiver), method)
		if resolved.len > 0 && g.fn_key_registered(resolved) {
			return true
		}
		if g.fn_key_registered('${receiver}.${method}') {
			return true
		}
	}
	return false
}

fn (g &FlatGen) fn_key_registered(name string) bool {
	if name.len == 0 {
		return false
	}
	if name in g.tc.fn_param_types || name in g.tc.fn_ret_types || name in g.fn_decl_param_types
		|| name in g.fn_decl_ret_types || name in g.fn_decl_mut_receivers {
		return true
	}
	cname := g.cname(name)
	return cname in g.tc.fn_param_types || cname in g.tc.fn_ret_types
		|| cname in g.fn_decl_param_types || cname in g.fn_decl_ret_types
		|| cname in g.fn_decl_mut_receivers
}

fn receiver_method_type_name(t &types.Type) ?u32 {
	name_id := t.source_type_id()
	if name_id == 0 { return none }
	return name_id
}

fn (g &FlatGen) channel_close_receiver_needs_deref(base_id flat.NodeId) bool {
	base_type := g.tc.resolve_type(base_id)
	return base_type is types.Pointer
		&& cgen_is_channel_close_receiver_type(types.unwrap_pointer(base_type))
}

fn (g &FlatGen) method_call_name_for_call(id flat.NodeId, node flat.Node, method_name string) string {
	if explicit := g.explicit_generic_method_name_from_call(node, method_name) {
		return explicit
	}
	if concrete := g.concrete_generic_method_name_from_call_receiver(node, method_name) {
		return concrete
	}
	if specialized := g.specialized_generic_method_name_for_call_args(node, method_name, int(node.children_count)) {
		return specialized
	}
	if specialized := g.specialized_generic_method_name_for_call_with_arg_count(id, method_name, int(node.children_count)) {
		return specialized
	}
	return method_name
}

fn (g &FlatGen) explicit_generic_method_name_from_call(node flat.Node, method_name string) ?string {
	if !method_name.contains('.') || node.children_count == 0 {
		return none
	}
	fn_node := g.a.child_node(&node, 0)
	return g.explicit_generic_method_name_from_index(fn_node, method_name)
}

fn (g &FlatGen) explicit_generic_method_name_from_index(fn_node flat.Node, method_name string) ?string {
	if fn_node.kind != .index || fn_node.children_count < 2 || fn_node.value == 'range' {
		return none
	}
	receiver := method_name.all_before_last('.')
	method := method_name.all_after_last('.')
	if receiver.len == 0 || method.len == 0 {
		return none
	}
	mut args := []u32{cap: int(fn_node.children_count) - 1}
	for i in 1 .. fn_node.children_count {
		arg := g.type_arg_source_id(g.a.child(fn_node, i))
		if arg == 0 {
			return none
		}
		args << arg
	}
	for suffix in generic_receiver_type_suffix_variants(args) {
		mut candidates := ['${receiver}_${suffix}.${method}']
		if receiver.contains('.') {
			receiver_mod := receiver.all_before_last('.')
			receiver_short := receiver.all_after_last('.')
			candidates << '${receiver_short}_${suffix}.${method}'
			candidates << '${receiver_mod}.${receiver_short}_${suffix}.${method}'
		}
		for candidate in candidates {
			if candidate in g.tc.fn_param_types || candidate in g.tc.fn_ret_types {
				return candidate
			}
		}
	}
	return none
}

fn (mut g FlatGen) gen_explicit_generic_callee_index(node flat.Node) bool {
	explicit, _, _ := g.explicit_generic_method_callee_from_index(node) or { return false }
	g.write(g.cname(explicit))
	return true
}

fn (g &FlatGen) explicit_generic_method_callee_from_index(node flat.Node) ?(string, flat.NodeId, string) {
	if node.children_count < 2 || node.value == 'range' {
		return none
	}
	base := g.a.child_node(&node, 0)
	if base.kind != .selector || base.children_count == 0 {
		return none
	}
	receiver_id := g.a.child(base, 0)
	receiver_type := concrete_receiver_type(g.usable_expr_type(receiver_id))
	receiver_name_id := receiver_type.source_type_id()
	receiver_name := flat.source_type_name(receiver_name_id)
	if receiver_name.len == 0 {
		return none
	}
	mut method_name := g.resolve_method_name(receiver_name_id, base.value)
	if method_name.len == 0 {
		method_name = '${receiver_name}.${base.value}'
	}
	explicit := g.explicit_generic_method_name_from_index(node, method_name) or { return none }
	return explicit, receiver_id, explicit
}

fn (g &FlatGen) concrete_generic_method_name_from_call_receiver(node flat.Node, method_name string) ?string {
	if !method_name.contains('.') || node.children_count == 0 {
		return none
	}
	mut fn_node := g.a.child_node(&node, 0)
	if fn_node.kind == .index && fn_node.children_count > 0 {
		fn_node = g.a.child_node(fn_node, 0)
	}
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return none
	}
	method := method_name.all_after_last('.')
	if method.len == 0 {
		return none
	}
	receiver_type := types.unwrap_pointer(g.usable_expr_type(g.a.child(fn_node, 0)))
	receiver_name_id := receiver_type.source_type_id()
	receiver_name := flat.source_type_name(receiver_name_id)
	if flat.source_type_shape(receiver_name_id).has(.bracketed) && flat.source_type_syntax(receiver_name_id).contains_closing_bracket() {
		if resolved := g.resolve_concrete_generic_method_name(receiver_name_id, method) {
			return resolved
		}
		// A receiver can retain a source alias in its semantic spelling
		// (`FixedBox[Pair]`) while its emitted specialization uses the alias target's
		// storage ABI (`FixedBox_string_2`). Match the registered receiver parameter
		// after ordinary source-name resolution fails so the call reaches that body.
		if resolved := g.method_name_by_receiver_param_type(receiver_type, method) {
			return resolved
		}
	}
	for receiver in cgen_flattened_generic_receiver_short_variants(receiver_name) {
		candidate := '${receiver}.${method}'
		if candidate in g.tc.fn_param_types || candidate in g.tc.fn_ret_types {
			return candidate
		}
	}
	if flat.source_type_syntax(receiver_name_id).underscored() {
		return g.method_name_by_receiver_param_type(receiver_type, method)
	}
	return none
}

// index_callee_is_local_value reports whether the callee `name[i]` indexes a local
// array, map, or raw pointer of functions; such a local shadows a generic function `name`.
fn (g &FlatGen) index_callee_is_local_value(fn_node &flat.Node) bool {
	if fn_node.children_count == 0 {
		return false
	}
	base := g.a.child_node(fn_node, 0)
	if base.kind != .ident {
		return false
	}
	typ := g.local_ident_type(base.value) or { return false }
	return cgen_type_is_indexable_container(typ)
}

// cgen_type_is_indexable_container reports whether `typ` is a container value that
// `x[i]` indexes into. A selector of such a type cannot be a generic method name.
fn cgen_type_is_indexable_container(typ &types.Type) bool {
	cur := unalias_type(typ)
	// A pointer is itself indexed; stripping it loses pointer-to-function tables.
	return cur is types.Pointer || cur is types.Array || cur is types.ArrayFixed || cur is types.Map
}

fn (g &FlatGen) is_explicit_generic_method_call_selector(fn_node &flat.Node, resolved_target_name string, target_name string) bool {
	if fn_node.kind != .index || fn_node.children_count < 2 {
		return false
	}
	selector_id := g.a.child(fn_node, 0)
	selector := g.a.child_node(fn_node, 0)
	if selector.kind != .selector || selector.children_count == 0 {
		return false
	}
	for i in 1 .. fn_node.children_count {
		arg := g.a.child_node(fn_node, i)
		if arg.kind in [.ident, .selector] {
			continue
		}
		if arg.kind == .index && arg.value != 'range' {
			continue
		}
		return false
	}
	if cgen_type_is_indexable_container(g.usable_expr_type(selector_id)) {
		// `recv.field[i]()` calls the function value stored at `i` in an array or
		// map field, so the brackets are an index and not explicit type arguments.
		return false
	}
	if resolved_target_name.contains('.') || target_name.contains('.') {
		return true
	}
	receiver_type := types.unwrap_pointer(g.usable_expr_type(g.a.child(selector, 0)))
	if g.resolve_method_name(receiver_type.source_type_id(), selector.value).len > 0 {
		return true
	}
	return false
}

fn (g &FlatGen) method_name_by_receiver_param_type(receiver_type &types.Type, method string) ?string {
	if method.contains('.') {
		return none
	}
	suffix := '.${method}'
	clean_receiver := concrete_receiver_type(receiver_type)
	receiver_ct := g.tc.c_type(clean_receiver)
	mut candidates := []string{}
	for name, params in g.fn_decl_param_types {
		if params.len == 0 || !name.ends_with(suffix) || name.contains('__') {
			continue
		}
		param_receiver := concrete_receiver_type(params[0])
		if g.tc.c_type(param_receiver) != receiver_ct
			&& !g.type_names_match(param_receiver, clean_receiver) {
			continue
		}
		candidates << name
	}
	if candidates.len == 0 {
		return none
	}
	candidates.sort()
	mut best := candidates[0]
	mut best_score := g.receiver_param_method_candidate_score(best)
	for candidate in candidates[1..] {
		score := g.receiver_param_method_candidate_score(candidate)
		if score > best_score {
			best = candidate
			best_score = score
		}
	}
	return best
}

fn (g &FlatGen) receiver_param_method_candidate_score(name string) int {
	mut score := 0
	if g.tc.cur_module.len > 0 && g.tc.cur_module != 'main' && g.tc.cur_module != 'builtin'
		&& has_module_prefix(name, g.tc.cur_module) {
		score += 100
	}
	if name.contains('_') {
		score += 10
	}
	if !name.contains('[') {
		score += 5
	}
	return score
}

fn (g &FlatGen) specialized_generic_method_name_for_call_with_arg_count(id flat.NodeId, method_name string, arg_count int) ?string {
	if g.skip_generics {
		return none
	}
	if !method_name.contains('.') {
		return none
	}
	receiver := method_name.all_before_last('.')
	method := method_name.all_after_last('.')
	if receiver.len == 0 || method.len == 0 {
		return none
	}
	// Array and fixed-array receivers use brackets as part of their ordinary type
	// spelling. They are not generic applications, and their checker-selected
	// method must not be replaced with an unrelated generic candidate that happens
	// to have the same return type and method name.
	receiver_bracket := receiver.index_u8(`[`)
	if receiver_bracket == 0 || (receiver_bracket > 0 && receiver[receiver_bracket - 1] == `.`) {
		return none
	}
	mut call_ret := g.call_default_return_type(id)
	if g.type_contains_generic_placeholder(call_ret) && g.expected_expr_type !is types.Void
		&& g.expected_expr_type !is types.Unknown {
		call_ret = g.expected_expr_type
	}
	if type_arg_id := generic_method_type_arg_from_return(call_ret) {
		type_arg := flat.source_type_name(type_arg_id)
		for arg in [type_arg,
			flat.source_type_name(flat.source_type_syntax(type_arg_id).unqualified())] {
			for candidate in ['${receiver}[${arg}].${method}',
				'${receiver.all_after_last('.')}[${arg}].${method}'] {
				if candidate in g.tc.fn_param_types || candidate in g.tc.fn_ret_types {
					return candidate
				}
			}
		}
	}
	receiver_query := generic_method_receiver_query(flat.source_type_id(receiver))
	for lookup_receiver_id in receiver_query.lookup_receiver_ids {
		candidates := g.generic_method_candidates[lookup_receiver_id][method] or { continue }
		for candidate in candidates {
			if arg_count >= 0 && candidate.params.len != arg_count {
				continue
			}
			if g.type_names_match(call_ret, candidate.ret)
				|| call_ret.source_type_id() == candidate.ret.source_type_id() {
				return candidate.name
			}
		}
	}
	return none
}

fn (g &FlatGen) specialized_generic_method_name_for_call_args(node flat.Node, method_name string, arg_count int) ?string {
	if g.skip_generics {
		return none
	}
	if !method_name.contains('.') {
		return none
	}
	receiver := method_name.all_before_last('.')
	method := method_name.all_after_last('.')
	if receiver.len == 0 || method.len == 0 {
		return none
	}
	mut best := ''
	mut best_score := 0
	mut best_preference := -1
	mut ambiguous := false
	receiver_query := generic_method_receiver_query(flat.source_type_id(receiver))
	for lookup_receiver_id in receiver_query.lookup_receiver_ids {
		candidates := g.generic_method_candidates[lookup_receiver_id][method] or { continue }
		for candidate in candidates {
			if arg_count >= 0 && candidate.params.len != arg_count {
				continue
			}
			score := g.generic_method_candidate_arg_score(node, candidate)
			if score <= 0 {
				continue
			}
			preference := generic_method_candidate_receiver_preference(candidate, receiver_query)
			if score > best_score || (score == best_score && preference > best_preference) {
				best = candidate.name
				best_score = score
				best_preference = preference
				ambiguous = false
			} else if score == best_score && preference == best_preference && candidate.name != best {
				ambiguous = true
			}
		}
	}
	if best_score > 0 && !ambiguous {
		return best
	}
	return none
}

// Keep the raw parser and literal last-dot slices: dots inside type arguments and
// whitespace are part of these legacy receiver alternatives, not normalization.
fn generic_method_receiver_query(receiver_id u32) GenericMethodReceiverQuery {
	syntax := flat.source_type_syntax(receiver_id)
	short_receiver_id := syntax.unqualified()
	is_generic := syntax.cgen_raw_app_valid()
	base_id := if is_generic { syntax.cgen_raw_app_base() } else { receiver_id }
	short_base_id := if is_generic {
		flat.source_type_syntax(base_id).unqualified()
	} else {
		short_receiver_id
	}
	mut lookup_receiver_ids := []u32{}
	for name_id in [receiver_id, short_receiver_id] {
		if name_id != 0 && name_id !in lookup_receiver_ids {
			lookup_receiver_ids << name_id
		}
	}
	if is_generic && base_id != 0 {
		for name_id in [base_id, short_base_id] {
			if name_id != 0 && name_id !in lookup_receiver_ids {
				lookup_receiver_ids << name_id
			}
		}
	}
	return GenericMethodReceiverQuery{
		receiver_id:         receiver_id
		short_receiver_id:   short_receiver_id
		base_id:             base_id
		short_base_id:       short_base_id
		lookup_receiver_ids: lookup_receiver_ids
	}
}

fn generic_method_candidate_receiver_preference(candidate GenericMethodCandidate, receiver GenericMethodReceiverQuery) int {
	if candidate.receiver_id == 0 {
		return 0
	}
	if candidate.receiver_id == receiver.receiver_id {
		return 30
	}
	if candidate.receiver_is_generic {
		if candidate.receiver_base_id == receiver.base_id {
			return 25
		}
		if candidate.receiver_base_id == receiver.short_base_id {
			return 15
		}
	}
	if candidate.receiver_id == receiver.short_receiver_id {
		return 10
	}
	return 0
}

fn (g &FlatGen) generic_method_candidate_arg_score(node flat.Node, candidate GenericMethodCandidate) int {
	params := candidate.params
	explicit_start := g.generic_method_candidate_explicit_arg_start(node, params.len) or {
		return -1
	}
	mut score := 0
	// The receiver usually does not carry method-level generic arguments. Concrete
	// generic receivers are handled before this fallback.
	for i in 1 .. params.len {
		arg_child_idx := explicit_start + i - 1
		if arg_child_idx >= int(node.children_count) {
			return -1
		}
		arg_id := g.a.child(&node, arg_child_idx)
		arg_node := g.a.nodes[int(arg_id)]
		arg_type := g.const_type_for_arg_node(arg_node) or { *g.usable_expr_type(arg_id) }
		arg_score := g.generic_method_param_arg_score(params[i], arg_type, arg_node)
		if arg_score < 0 {
			return -1
		}
		score += arg_score
	}
	score += g.generic_method_candidate_type_arg_score(node, candidate.receiver_id, explicit_start)
	return score
}

fn (g &FlatGen) generic_method_candidate_explicit_arg_start(node flat.Node, params_len int) ?int {
	if node.children_count == 0 || params_len == 0 {
		return none
	}
	if params_len == int(node.children_count) {
		return 1
	}
	if params_len == int(node.children_count) - 1 {
		return 2
	}
	return none
}

fn (g &FlatGen) generic_method_candidate_type_arg_score(node flat.Node, receiver_id u32, explicit_start int) int {
	if receiver_id == 0 {
		return 0
	}
	_, type_args_source_ids, ok := g.shared_generic_app_parts(receiver_id)

	if !ok || type_args_source_ids.len == 0 {
		return 0
	}
	mut score := 0
	for i in explicit_start .. node.children_count {
		arg_id := g.a.child(&node, i)
		arg_node := g.a.nodes[int(arg_id)]
		actual := types.unwrap_pointer(g.const_type_for_arg_node(arg_node) or {
			*g.usable_expr_type(arg_id)
		})
		for type_arg_source_id in type_args_source_ids {
			if g.generic_method_type_arg_matches_actual(type_arg_source_id, actual) {
				score += 30
			}
		}
	}
	return score
}

fn (g &FlatGen) generic_method_type_arg_matches_actual(type_arg_id u32, actual &types.Type) bool {
	clean_id := flat.source_type_syntax(type_arg_id).trimmed()
	if clean_id == 0 || actual is types.Unknown || actual is types.Void {
		return false
	}
	expected := g.tc.parse_type(clean_id)
	if !decl_annotation_is_unusable(expected, clean_id)
		&& g.generic_method_arg_types_match(actual, expected) {
		return true
	}
	actual_name_id := actual.source_type_id()
	return actual_name_id == clean_id
		|| flat.source_type_syntax(actual_name_id).unqualified() == flat.source_type_syntax(clean_id).unqualified()
}

fn (g &FlatGen) generic_method_param_arg_score(param types.Type, actual types.Type, arg_node flat.Node) int {
	if param is types.Unknown || actual is types.Unknown || param is types.Void
		|| actual is types.Void {
		return 0
	}
	if g.generic_method_arg_types_match(actual, param) {
		return 20
	}
	if param is types.Pointer {
		if actual is types.Pointer {
			if g.generic_method_arg_types_match(actual.base_type, param.base_type) {
				return 20
			}
		} else if g.generic_method_arg_types_match(actual, param.base_type) {
			return 20
		}
	}
	if actual is types.Pointer && g.generic_method_arg_types_match(actual.base_type, param) {
		return 12
	}
	clean_param := types.unwrap_pointer(param)
	if (arg_node.kind == .int_literal || arg_node.kind == .float_literal)
		&& g.types_numeric_compatible(actual, clean_param) {
		return 1
	}
	if actual is types.Primitive && clean_param is types.Primitive
		&& g.types_numeric_compatible(actual, clean_param) {
		return 1
	}
	return 0
}

fn (g &FlatGen) generic_method_arg_types_match(actual &types.Type, expected &types.Type) bool {
	if g.type_names_match(actual, expected) {
		return true
	}
	if actual is types.Alias && g.generic_method_arg_types_match(actual.base_type, expected) {
		return true
	}
	if expected is types.Alias && g.generic_method_arg_types_match(actual, expected.base_type) {
		return true
	}
	return false
}

fn generic_method_type_arg_from_return(ret &types.Type) ?u32 {
	if ret is types.Pointer {
		base_name_id := ret.base_type.source_type_id()
		if base_name_id != 0 && base_name_id != flat.source_type_void {
			return flat.source_type_composition_one(.pointer, base_name_id)
		}
	}
	if ret is types.ResultType {
		name_id := ret.base_type.source_type_id()
		if name_id != 0 && name_id != flat.source_type_void { return name_id }
	}
	if ret is types.OptionType {
		name_id := ret.base_type.source_type_id()
		if name_id != 0 && name_id != flat.source_type_void { return name_id }
	}
	return none
}

// static_method_fn_name resolves `Type.method(...)` static calls where `Type` is a
// named type, struct, enum, sum type or type alias (e.g. `SimdFloat4.new` for
// `type SimdFloat4 = vec.Vec4[f32]`). Returns the fn key, or none if `type_ident`
// is not a type or has no such static method.
fn (g &FlatGen) static_method_fn_name(type_ident_id u32, method string) ?string {
	qtype_id := g.tc.qualify_type_name(type_ident_id)
	mut type_candidates := []u32{cap: 4}
	if !flat.source_type_shape(type_ident_id).has(.dotted) {
		for candidate_id in g.tc.file_selective_import_ids(g.tc.cur_file, type_ident_id) or {
			[]u32{}
		} {
			if candidate_id !in type_candidates {
				type_candidates << candidate_id
			}
		}
	}
	for candidate_id in [qtype_id, type_ident_id] {
		if candidate_id !in type_candidates {
			type_candidates << candidate_id
		}
	}
	for candidate_id in type_candidates {
		candidate := flat.source_type_name(candidate_id)
		is_type := g.tc.type_aliases.contains(candidate_id) || candidate_id in g.tc.structs
			|| candidate_id in g.tc.enum_names || g.tc.sum_types.contains(candidate_id)
		if !is_type {
			continue
		}
		// Prefer module-qualified keys. Static methods are emitted under the type's
		// qualified C name even when the source uses a selectively imported short name.
		encoded := flat.encode_static_type_method_name(candidate, method)
		if encoded in g.tc.fn_ret_types || encoded in g.tc.fn_param_types {
			return encoded
		}
		legacy := '${candidate}.${method}'
		if legacy in g.tc.fn_ret_types || legacy in g.tc.fn_param_types {
			return legacy
		}
	}
	return none
}

fn (g &FlatGen) resolve_method_name(type_name_id u32, method string) string {
	type_name_comparison_type_id_2 := type_name_id
	type_name := flat.source_type_name(type_name_comparison_type_id_2)
	direct := '${type_name}.${method}'
	if direct in g.tc.fn_param_types || direct in g.tc.fn_ret_types {
		return direct
	}
	if generic_method := g.resolve_concrete_generic_method_name(type_name_id, method) {
		return generic_method
	}
	for receiver in cgen_flattened_generic_receiver_short_variants(type_name) {
		candidate := '${receiver}.${method}'
		if candidate in g.tc.fn_param_types || candidate in g.tc.fn_ret_types {
			return candidate
		}
	}
	if g.tc.cur_module.len > 0 && g.tc.cur_module != 'main' && g.tc.cur_module != 'builtin'
		&& !flat.source_type_shape(type_name_comparison_type_id_2).has(.dotted) {
		qualified := '${g.tc.cur_module}.${type_name}.${method}'
		if qualified in g.tc.fn_param_types || qualified in g.tc.fn_ret_types {
			return qualified
		}
		lowered := g.cname(qualified)
		if lowered in g.tc.fn_param_types || lowered in g.tc.fn_ret_types {
			return lowered
		}
	}
	// A receiver type parsed in an importing module may carry only the
	// import-local qualifier (`pool.PoolProcessor`) rather than the full module
	// path (`sync.pool.PoolProcessor`) that the method was registered under.
	// Canonicalize via the unique short-name index so the C method name matches
	// the emitted definition.
	if flat.source_type_shape(type_name_comparison_type_id_2).has(.dotted) {
		if full_source_id := g.tc.canonical_qualified_type_name(type_name_id) {
			full_comparison_type_id := full_source_id
			full := flat.source_type_name(full_comparison_type_id)

			if full_comparison_type_id != type_name_comparison_type_id_2 {
				canonical := '${full}.${method}'
				if canonical in g.tc.fn_param_types || canonical in g.tc.fn_ret_types {
					return canonical
				}
			}
		}
	}
	return ''
}

fn (g &FlatGen) resolve_concrete_generic_method_name(type_name_id u32, method string) ?string {
	base_source_id, args_source_ids, ok := g.shared_generic_app_parts(type_name_id)
	base := flat.source_type_name(base_source_id)
	if !ok || args_source_ids.len == 0 {
		return none
	}
	for suffix in generic_receiver_type_suffix_variants(args_source_ids) {
		mut candidates := ['${base}_${suffix}.${method}']
		if flat.source_type_shape(base_source_id).has(.dotted) {
			base_syntax := flat.source_type_syntax(base_source_id)
			base_mod := flat.source_type_name(base_syntax.qualifier())
			base_short := flat.source_type_name(base_syntax.unqualified())
			candidates << '${base_short}_${suffix}.${method}'
			candidates << '${base_mod}.${base_short}_${suffix}.${method}'
		}
		for candidate in candidates {
			if candidate in g.tc.fn_param_types || candidate in g.tc.fn_ret_types {
				return candidate
			}
			lowered := g.cname(candidate)
			if lowered in g.tc.fn_param_types || lowered in g.tc.fn_ret_types {
				return lowered
			}
		}
	}
	return none
}

// A generic receiver emitted for a qualified argument retains the argument's
// module in its specialized method name.
fn (g &FlatGen) resolve_qualified_generic_method_name(type_name_id u32, method string) ?string {
	base_id, args, ok := g.shared_generic_app_parts(type_name_id)
	if !ok || args.len == 0 || !args.any(flat.source_type_shape(it).has(.dotted)) {
		return none
	}
	base := flat.source_type_name(base_id)
	parts := args.map(generic_receiver_type_arg_fragment(flat.source_type_name(it), true).replace('.', '__'))
	for suffix in [parts.join('__'), parts.join('_')] {
		candidate := '${base}_${suffix}.${method}'
		if candidate in g.tc.fn_param_types || candidate in g.tc.fn_ret_types {
			return candidate
		}
		lowered := g.cname(candidate)
		if lowered in g.tc.fn_param_types || lowered in g.tc.fn_ret_types {
			return lowered
		}
	}
	return none
}

fn generic_receiver_type_suffixes(args []u32) string {
	variants := generic_receiver_type_suffix_variants(args)
	if variants.len > 0 {
		return variants[0]
	}
	return ''
}

fn generic_receiver_type_suffix_variants(args []u32) []string {
	mut raw_parts := []string{cap: args.len}
	mut parts := []string{cap: args.len}
	for arg in args {
		raw := generic_receiver_type_arg_short(flat.source_type_name(arg)).replace('[]', 'Array_').replace('&', 'ptr_')
		raw_parts << raw
		parts << c_name(raw)
	}
	mut variants := []string{}
	codegen_push_unique(mut variants, raw_parts.join('__'))
	codegen_push_unique(mut variants, parts.join('__'))
	codegen_push_unique(mut variants, raw_parts.join('_'))
	codegen_push_unique(mut variants, parts.join('_'))
	return variants
}

fn generic_receiver_type_arg_short(type_arg string) string {
	return generic_receiver_type_arg_fragment(type_arg, false)
}

fn generic_receiver_type_arg_fragment(type_arg string, qualified bool) string {
	clean := trimmed_space(type_arg)
	if clean.starts_with('[]') {
		return 'Array_${generic_receiver_type_arg_fragment(clean[2..], qualified)}'
	}
	if clean.starts_with('&') {
		return 'ptr_${generic_receiver_type_arg_fragment(clean[1..], qualified)}'
	}
	if clean.starts_with('map[') {
		bracket_end := shared_generic_matching_bracket(clean, 3)
		if bracket_end < clean.len - 1 {
			key := generic_receiver_type_arg_fragment(clean[4..bracket_end], qualified)
			value := generic_receiver_type_arg_fragment(clean[bracket_end + 1..], qualified)
			return 'Map_${key}_${value}'
		}
	}
	if clean.starts_with('?') {
		return 'Option_${generic_receiver_type_arg_fragment(clean[1..], qualified)}'
	}
	if clean.starts_with('!') {
		return 'Result_${generic_receiver_type_arg_fragment(clean[1..], qualified)}'
	}
	if fixed := generic_receiver_fixed_array_type_arg_fragment(clean, qualified) {
		return fixed
	}
	if clean.contains('(') || clean.contains(' ') {
		return sanitize_generic_receiver_type_fragment(clean)
	}
	base, args, ok := parse_shared_generic_app_parts(clean)
	if ok {
		mut parts := [generic_receiver_type_arg_fragment(base, qualified)]
		for arg in args {
			parts << generic_receiver_type_arg_fragment(arg, qualified)
		}
		return parts.join('_')
	}
	if !qualified && clean.contains('.') {
		return clean.all_after_last('.')
	}
	return clean
}

fn generic_receiver_fixed_array_type_arg_fragment(type_arg string, qualified bool) ?string {
	clean := trimmed_space(type_arg)
	if !clean.starts_with('[') {
		return none
	}
	close_idx := clean.index_u8(`]`)
	if close_idx <= 1 || close_idx + 1 >= clean.len {
		return none
	}
	len_text := trimmed_space(clean[1..close_idx])
	elem_text := clean[close_idx + 1..].trim_space()
	if len_text.len == 0 || elem_text.len == 0 {
		return none
	}
	elem := generic_receiver_type_arg_fragment(elem_text, qualified)
	return '${elem}_${len_text}'
}

fn sanitize_generic_receiver_type_fragment(typ string) string {
	mut out := []u8{}
	mut prev_us := false
	mut i := 0
	for i < typ.len {
		c := typ[i]
		if (c >= `A` && c <= `Z`) || (c >= `a` && c <= `z`) || (c >= `0` && c <= `9`) {
			out << c
			prev_us = false
			i++
		} else if c == `[` && i + 1 < typ.len && typ[i + 1] == `]` {
			for ch in 'Array_'.bytes() {
				out << ch
			}
			prev_us = false
			i += 2
		} else if c == `&` {
			for ch in 'ptr_'.bytes() {
				out << ch
			}
			prev_us = false
			i++
		} else if c == `.` {
			for out.len > 0 {
				last := out[out.len - 1]
				if (last >= `A` && last <= `Z`) || (last >= `a` && last <= `z`)
					|| (last >= `0` && last <= `9`) {
					out.delete_last()
				} else {
					break
				}
			}
			i++
		} else {
			if !prev_us {
				out << `_`
				prev_us = true
			}
			i++
		}
	}
	mut s := out.bytestr()
	for s.starts_with('_') {
		s = s[1..]
	}
	for s.ends_with('_') {
		s = s[..s.len - 1]
	}
	return s
}

fn cgen_flattened_generic_receiver_short_variants(receiver_type string) []string {
	clean := trimmed_space(receiver_type)
	if clean.len == 0 || !clean.contains('__') || !clean.contains('_') {
		return []string{}
	}
	module_name := if clean.contains('.') { clean.all_before_last('.') } else { '' }
	leaf := if clean.contains('.') { clean.all_after_last('.') } else { clean }
	parts := cgen_flattened_generic_receiver_leaf_parts(leaf)
	mut changed := false
	mut short_parts := []string{cap: parts.len}
	for part in parts {
		if part.contains('__') {
			short_parts << part.all_after_last('__')
			changed = true
		} else {
			short_parts << part
		}
	}
	if !changed {
		return []string{}
	}
	short_leaf := short_parts.join('_')
	mut variants := [short_leaf]
	if module_name.len > 0 {
		variants << '${module_name}.${short_leaf}'
	}
	return variants
}

fn cgen_flattened_generic_receiver_leaf_parts(leaf string) []string {
	mut parts := []string{}
	mut start := 0
	mut i := 0
	for i < leaf.len {
		if leaf[i] == `_` {
			if i + 1 < leaf.len && leaf[i + 1] == `_` {
				i += 2
				continue
			}
			parts << leaf[start..i]
			i++
			start = i
			continue
		}
		i++
	}
	parts << leaf[start..]
	return parts
}

fn c_string_pointer_base_arg(base &types.Type) bool {
	clean := if base is types.Alias { base.base_type } else { base }
	if clean is types.Char {
		return true
	}
	return clean is types.Primitive && types.Type(clean).source_type_id() == flat.source_type_u8
}

fn c_type_is_pointer_like(typ &types.Type) bool {
	mut clean := *typ
	for {
		if clean is types.Alias {
			clean = clean.base_type
			continue
		}
		return clean is types.Pointer
	}
	return false
}

// voidptr_value_arg_needs_address mirrors the checker rules that let a voidptr
// parameter borrow an addressable value. C calls restrict the implicit borrow
// to struct values; V calls also accept other addressable runtime values.
fn (g &FlatGen) voidptr_value_arg_needs_address(arg_id flat.NodeId, arg_node flat.Node, actual &types.Type, expected &types.Type, is_c_call bool) bool {
	if !type_is_void_pointer(expected) || c_type_is_pointer_like(actual)
		|| g.arg_is_null_pointer_literal(arg_id, arg_node)
		|| g.fn_value_arg_passes_direct_to_voidptr(arg_id, arg_node, actual, expected)
		|| g.voidptr_method_value_arg(arg_id, expected) || !g.expr_is_addressable(arg_id) {
		return false
	}
	if is_c_call && unalias_type(actual) !is types.Struct {
		return false
	}
	if arg_node.kind == .ident {
		if g.local_storage_is_pointer(arg_node.value) {
			return false
		}
		if global_type := g.global_type_for_ident(arg_node.value) {
			if c_type_is_pointer_like(global_type) {
				return false
			}
		}
	}
	return true
}

fn (g &FlatGen) addressed_const_arg_value_type(arg_id flat.NodeId, expected types.Type) types.Type {
	if type_is_void_pointer(expected) {
		actual := g.usable_expr_type(arg_id)
		if actual !is types.Unknown && actual !is types.Void {
			return *actual
		}
	}
	return types.unwrap_pointer(expected)
}

fn (g &FlatGen) c_char_literal_arg(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind == .paren && node.children_count > 0 {
		return g.c_char_literal_arg(g.a.child(&node, 0))
	}
	return node.kind == .char_literal && node.value.starts_with('c:')
}

fn (g &FlatGen) c_string_pointer_arg(arg_node flat.Node, expected &types.Type) bool {
	if expected !is types.Pointer {
		return false
	}
	if !c_string_pointer_base_arg(types.unwrap_pointer(expected)) {
		return false
	}
	if arg_node.kind == .char_literal {
		return arg_node.value.starts_with('c:')
	}
	if arg_node.kind == .ident {
		const_name := g.const_ref_name_for_ident(arg_node)
		if const_name.len == 0 {
			return false
		}
		if const_id := g.const_vals[const_name] {
			const_node := g.a.nodes[int(const_id)]
			return const_node.kind == .char_literal && const_node.value.starts_with('c:')
		}
	}
	return false
}

fn (g &FlatGen) arg_is_null_pointer_literal(arg_id flat.NodeId, arg_node flat.Node) bool {
	return g.expr_is_nil_value(arg_id)
		|| (arg_node.kind == .int_literal && (arg_node.value == '0' || arg_node.value.len == 0))
		|| (arg_node.kind == .selector && arg_node.value == 'NULL' && arg_node.children_count > 0
			&& g.a.child_node(&arg_node, 0).kind == .ident && g.a.child_node(&arg_node, 0).value == 'C')
}

fn (g &FlatGen) arg_is_untyped_nil_literal(arg_id flat.NodeId) bool {
	node := g.a.node(arg_id)
	if node.kind == .nil_literal {
		return true
	}
	if node.kind in [.expr_stmt, .paren] && node.children_count > 0 {
		return g.arg_is_untyped_nil_literal(g.a.child(node, 0))
	}
	if node.kind == .block && node.children_count > 0 {
		return g.arg_is_untyped_nil_literal(g.a.child(node, node.children_count - 1))
	}
	return false
}

fn (mut g FlatGen) gen_pointer_builtin_method_call(node flat.Node, fn_node &flat.Node, base_type types.Type) bool {
	receiver := pointer_builtin_receiver_type_for_c(base_type)
	if receiver == 0 {
		return false
	}
	method := fn_node.value
	if receiver in [flat.source_type_charptr, flat.source_type_byteptr] && method in [
		'vstring',
		'vstring_with_len',
	] {
		g.write(g.cname('${flat.source_type_name(receiver)}.${method}'))
		g.write('(')
		g.gen_expr(g.a.child(fn_node, 0))
		for i in 1 .. node.children_count {
			g.write(', ')
			g.gen_expr(g.a.child(&node, i))
		}
		g.write(')')
		return true
	}
	if receiver in [flat.source_type_byteptr, flat.source_type_voidptr] && method == 'vbytes' {
		g.write(g.cname('${flat.source_type_name(receiver)}.${method}'))
		g.write('(')
		g.gen_expr(g.a.child(fn_node, 0))
		for i in 1 .. node.children_count {
			g.write(', ')
			g.gen_expr(g.a.child(&node, i))
		}
		g.write(')')
		return true
	}
	return false
}

fn pointer_builtin_receiver_type_for_c(typ &types.Type) u32 {
	if typ is types.Alias {
		if typ.source_type_id() in [flat.source_type_charptr, flat.source_type_byteptr,
			flat.source_type_voidptr] {
			return typ.source_type_id()
		}
		return pointer_builtin_receiver_type_for_c(typ.base_type)
	}
	if typ is types.Pointer {
		base := *typ.base_type
		if base is types.Alias {
			return pointer_builtin_receiver_type_for_c(base)
		}
		if base is types.Char {
			return flat.source_type_charptr
		}
		if base is types.Void {
			return flat.source_type_voidptr
		}
		if base is types.Primitive && types.Type(base).source_type_id() == flat.source_type_u8 {
			return flat.source_type_byteptr
		}
	}
	if typ is types.Char {
		return flat.source_type_charptr
	}
	if typ is types.Void {
		return flat.source_type_voidptr
	}
	if typ is types.Primitive && types.Type(typ).source_type_id() == flat.source_type_u8 {
		return flat.source_type_byteptr
	}
	return 0
}

fn (mut g FlatGen) gen_special_c_callback_arg(fn_name string, arg_idx int, arg_id flat.NodeId, expected_param types.Type) bool {
	// Only a name that ends like this one can be it: most arguments skip the cut.
	if arg_idx == 1 && fn_name.ends_with('mbedtls_ssl_conf_sni')
		&& fn_name.trim_string_left('C.').all_after_last('.') == 'mbedtls_ssl_conf_sni' {
		g.write('(int (*)(void *, mbedtls_ssl_context *, const unsigned char *, size_t))')
		if !g.gen_c_callback_closure_abi_adapter(arg_id, expected_param, false) {
			g.gen_expr(arg_id)
		}
		return true
	}
	// Only convert to `(void*)` for an actual C-callback slot. A V `fn (...) ...`
	// parameter is generated as a `_fn_ptr_*` typedef and must receive the function
	// pointer directly: `(void*)foo` is an object-pointer-to-function-pointer cast that
	// strict C rejects and that is not portable across ABIs. C functions (and loosely
	// typed `voidptr` slots) still need it, because C uses the header prototype.
	// `fn_type_from` is alias-aware, so a `type Cb = fn ()` parameter is recognised too.
	if _ := fn_type_from(expected_param) {
		return false
	}
	if expected_param !is types.Pointer {
		return false
	}
	if _ := g.sum_type_for_expected_value(expected_param) {
		return false
	}
	// A V function passed by name to a C function (a callback) must be cast: the V
	// declaration's parameter type (often `voidptr`) is ignored by C in favour of the
	// real header prototype, so the bare name trips -Wincompatible-function-pointer-types.
	// `(void*)` converts cleanly to any function-pointer parameter.
	if int(arg_id) >= 0 {
		arg_node := g.a.nodes[int(arg_id)]
		if arg_node.kind == .ident {
			looked_up := g.tc.cur_scope.lookup_id(arg_node.name_id()) or { cgen_void_type }
			if looked_up is types.Void {
				call_name := g.call_key(arg_id, arg_node.value)
				fn_key := if call_name in g.tc.fn_ret_types {
					call_name
				} else if arg_node.value in g.tc.fn_ret_types {
					arg_node.value
				} else {
					''
				}
				if fn_key.len > 0 && !fn_key.starts_with('C.') {
					g.write('(void*)')
					g.write(g.cname(fn_key))
					return true
				}
			}
		}
	}
	return false
}

fn (mut g FlatGen) spawn_wrapper_decls() {
	mut seen := map[string]bool{}
	if g.cache_split && g.spawn_wrapper_defs.len > 0 {
		// Cached module objects retain these static definitions. Mark the program-
		// specific prefix so the driver does not reuse those objects for a program
		// with a different wrapper set.
		g.writeln('/* V3CACHE_PROGRAM_WRAPPERS */')
	}
	for def in g.spawn_wrapper_defs {
		if def in seen {
			continue
		}
		seen[def] = true
		g.writeln(def)
	}
	if g.cache_split && g.spawn_wrapper_defs.len > 0 {
		g.writeln('/* V3CACHE_PROGRAM_WRAPPERS_END */')
	}
	if g.spawn_wrapper_defs.len > 0 {
		g.writeln('')
	}
}

fn (mut g FlatGen) add_spawn_wrapper_def(def string) {
	if g.parallel_chunk_wrapper_capture >= 0 {
		g.parallel_chunk_wrapper_defs[g.parallel_chunk_wrapper_capture].spawn << def.clone()
	}
	// Regenerating a capture expression can change its drop loop temporaries,
	// while the helper's node-based C symbol remains the same.
	key := if def.starts_with('static void _flctxdrop_') { def.all_before('(') } else { def }
	if g.spawn_wrapper_defs_seen[key] {
		return
	}
	g.spawn_wrapper_defs_seen[key] = true
	g.spawn_wrapper_defs << def
}

fn (mut g FlatGen) add_callback_wrapper_def(def string) {
	if g.parallel_chunk_wrapper_capture >= 0 {
		g.parallel_chunk_wrapper_defs[g.parallel_chunk_wrapper_capture].callback << def.clone()
	}
	if g.callback_wrapper_defs_seen[def] {
		return
	}
	g.callback_wrapper_defs_seen[def] = true
	g.callback_wrapper_defs << def
}

// expr_is_addressable reports whether an expression denotes a stable lvalue whose address
// outlives the enclosing statement expression — a variable, a field/index access reaching one,
// or a dereference. Rvalues (struct literals, calls, ...) only have temporary storage, so their
// address must not be captured in a method value's static receiver slot.
fn (g &FlatGen) expr_is_addressable(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := g.a.nodes[int(id)]
	return match node.kind {
		.ident {
			true
		}
		.index {
			node.value != 'range' && node.children_count > 0
				&& g.expr_is_addressable(g.a.child(&node, 0))
		}
		.selector {
			node.children_count > 0 && g.expr_is_addressable(g.a.child(&node, 0))
		}
		.prefix {
			node.op == .mul
		}
		.paren {
			node.children_count > 0 && g.expr_is_addressable(g.a.child(&node, 0))
		}
		else {
			false
		}
	}
}

// receiver_is_lvalue reports whether C can take the address of a method receiver.
// Besides the addressable expressions, that is a field read through a reference, as
// the embedded `Counter` in `(app.me())->Counter`, whatever gives the reference.
fn (g &FlatGen) receiver_is_lvalue(id flat.NodeId) bool {
	if g.expr_is_addressable(id) {
		return true
	}
	mut node := g.a.node(id)
	for node.kind == .selector && node.children_count > 0 {
		base_id := g.a.child(node, 0)
		if cgen_unalias_type(g.usable_expr_type(base_id)) is types.Pointer {
			return true
		}
		node = g.a.node(base_id)
	}
	return false
}

// transparent_receiver_lvalue_id strips no-op alias casts (and parentheses)
// from a method receiver down to the underlying expression. A generic method
// called through a cross-module type alias reaches cgen with its receiver
// wrapped in a cast to the parent type (e.g. `(inner__Ctx)(d)`). The cast is
// a C no-op, but it hides the lvalue from expr_is_addressable, so a `mut`
// receiver is materialized into a temporary and its writes are lost.
// See https://github.com/vlang/v/issues/32402.
fn (g &FlatGen) transparent_receiver_lvalue_id(id flat.NodeId) flat.NodeId {
	mut cur := id
	mut depth := 0
	for depth < 32 && int(cur) >= 0 && int(cur) < g.a.nodes.len {
		node := g.a.nodes[int(cur)]
		if node.kind == .paren && node.children_count == 1 {
			cur = g.a.child(&node, 0)
			depth++
			continue
		}
		if node.kind != .cast_expr || node.children_count == 0 {
			break
		}
		child_id := g.a.child(&node, 0)
		target_type := g.tc.parse_type(g.generic_default_type_id(node.source_value_id()))
		operand_type := g.usable_expr_type(child_id)
		if unalias_type(target_type).source_type_id() != unalias_type(operand_type).source_type_id()
			|| g.tc.c_type(target_type) != g.tc.c_type(operand_type) {
			break
		}
		child := g.a.nodes[int(child_id)]
		if child.kind == .ident && g.receiver_ident_storage_is_pointer(child_id) {
			// The storage already holds a pointer; leave the cast alone so the
			// existing pointer-storage handling keeps emitting it directly.
			break
		}
		cur = child_id
		depth++
	}
	return cur
}

// gen_transparent_alias_receiver_addr emits `&lvalue` for a call argument
// hidden behind a no-op alias cast (e.g. `(inner__Ctx)(d)` for a generic
// method called through a cross-module type alias). Materializing such an
// argument into a compound literal would lose `mut` writes.
// See https://github.com/vlang/v/issues/32402.
fn (mut g FlatGen) gen_transparent_alias_receiver_addr(arg_id flat.NodeId) bool {
	stripped := g.transparent_receiver_lvalue_id(arg_id)
	if stripped == arg_id || !g.expr_is_addressable(stripped) {
		return false
	}
	g.write('&')
	g.gen_expr(stripped)
	return true
}

// expr_is_stable_for_reuse reports whether evaluating an expression repeatedly is free of
// observable side effects. This is intentionally narrower than addressability: `xs[next()]`
// is an lvalue, but the index must still be evaluated exactly once.
fn (g &FlatGen) expr_is_stable_for_reuse(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := g.a.nodes[int(id)]
	return match node.kind {
		.ident, .int_literal, .float_literal, .bool_literal, .char_literal, .string_literal,
		.nil_literal, .none_expr, .enum_val, .sizeof_expr, .typeof_expr {
			true
		}
		.selector, .paren, .cast_expr {
			node.children_count > 0 && g.expr_is_stable_for_reuse(g.a.child(&node, 0))
		}
		.prefix {
			node.children_count > 0 && g.expr_is_stable_for_reuse(g.a.child(&node, 0))
		}
		.index {
			node.children_count >= 2 && !g.assert_index_is_overloaded(node)
				&& g.expr_is_stable_for_reuse(g.a.child(&node, 0))
				&& g.expr_is_stable_for_reuse(g.a.child(&node, 1))
		}
		else {
			false
		}
	}
}

fn (mut g FlatGen) gen_mut_sum_lvalue_arg(arg_id flat.NodeId, expected types.Type) bool {
	mut lvalue_id := arg_id
	if int(arg_id) >= 0 && int(arg_id) < g.a.nodes.len {
		arg_node := g.a.nodes[int(arg_id)]
		// Interface values use the sum-value ABI, and some call paths reach this
		// helper before the general argument handling below.
		if g.gen_lowered_mut_value_storage_arg(arg_id, arg_node, expected) {
			return true
		}
		if arg_node.kind == .prefix && arg_node.op == .amp && arg_node.children_count > 0 {
			lvalue_id = g.a.child(&arg_node, 0)
		}
	}
	base0 := if expected is types.Pointer {
		*expected.base_type
	} else {
		return false
	}
	base := if base0 is types.Alias { *base0.base_type } else { base0 }
	if base !is types.SumType {
		return false
	}
	// A `mut value SumType` parameter is already lowered to `SumType* value`.
	// Forward that pointer directly; taking its address would pass a `SumType**`
	// and leave the caller's sum value unchanged.
	lvalue_node := g.a.nodes[int(lvalue_id)]
	if lvalue_node.kind == .ident && g.current_param_is_mut(lvalue_node.value) {
		g.write(g.current_param_use_cname(lvalue_node.value))
		return true
	}
	if !g.expr_is_addressable(lvalue_id) {
		return false
	}
	actual0 := g.tc.resolve_type(lvalue_id)
	if actual0 is types.Pointer {
		return false
	}
	storage0 := if declared := g.selector_declared_type(lvalue_id) { declared } else { actual0 }
	storage := if storage0 is types.Alias { *storage0.base_type } else { storage0 }
	if storage !is types.SumType || !g.type_names_match(storage, base) {
		return false
	}
	g.write('&')
	if !g.gen_sum_storage_lvalue_arg(lvalue_id) {
		g.gen_expr(lvalue_id)
	}
	return true
}

fn (mut g FlatGen) gen_sum_storage_lvalue_arg(arg_id flat.NodeId) bool {
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(arg_id)]
	if node.kind != .selector || node.children_count == 0 {
		return false
	}
	if _ := g.selector_declared_type(arg_id) {
		// handled below
	} else {
		return false
	}
	base_id := g.a.child(&node, 0)
	base := g.a.nodes[int(base_id)]
	needs_paren := base.kind !in [.ident, .selector]
	if needs_paren {
		g.write('(')
	}
	g.gen_expr(base_id)
	if needs_paren {
		g.write(')')
	}
	mut is_ptr := false
	if base.kind == .ident {
		if typ := g.tc.cur_scope.lookup_id(base.name_id()) {
			is_ptr = typ is types.Pointer
		}
	} else if base.kind == .selector {
		if declared := g.selector_declared_type(base_id) {
			is_ptr = declared is types.Pointer
		} else {
			resolved := g.tc.resolve_type(base_id)
			is_ptr = resolved is types.Pointer
		}
	} else {
		resolved := g.tc.resolve_type(base_id)
		is_ptr = resolved is types.Pointer
	}
	if node.op == .arrow || is_ptr {
		g.write('->')
	} else {
		g.write('.')
	}
	g.write(g.cname(node.value))
	return true
}

// selector_has_builtin_value_type recognizes exact scalar annotations, including
// freshly lowered storage selectors that have no entry in the checker cache.
// Function values, aliases, wrappers, and absent annotations retain full lookup.
@[inline]
fn selector_has_builtin_value_type(type_id u32) bool {
	return type_id == flat.source_type_char
		|| (type_id != flat.source_type_void
			&& flat.source_type_shape(type_id).has(.builtin_alias))
}

// gen_method_value_closure handles a method used as a *value* (e.g. `game.draw`
// passed where a `fn ()` callback is expected) rather than called. A plain struct
// field access can't represent the bound receiver, so it stores the receiver in a
// per-instance closure context and yields a wrapper function that invokes the method.
// Returns false when the selector is an ordinary field access (handled normally).
fn (mut g FlatGen) gen_method_value_closure(selector_id flat.NodeId, base_id flat.NodeId, base_type types.Type, method string, borrow_receiver bool, clone_receiver_fn string) bool {
	// Vinix emits without the closure runtime. Its lowered tree retains the
	// selector's exact type, so do not infer a method value from a same-named
	// builtin field such as a map key's `name.str`.
	if g.target.os == 'vinix' {
		if _ := fn_type_from(g.usable_expr_type(selector_id)) {
		} else {
			return false
		}
	}
	clean := types.unwrap_all_pointers(base_type)
	// Transformed aggregate initializers can contain a fresh interface-method
	// selector whose checker type is no longer attached to that exact node. The
	// same can happen to a concrete receiver selector after aggregate lowering.
	// Field checks below take precedence, and the method lookup must still succeed,
	// so the receiver and method declaration identify either case unambiguously.
	mut receiver_name_id := u32(0)
	mut is_interface_receiver := false
	if clean is types.Struct {
		receiver_name_id = clean.source_type_id()
	} else if clean is types.Interface {
		receiver_name_id = clean.source_type_id()
		is_interface_receiver = true
	} else if clean is types.Alias {
		// The field rule below does not depend on the receiver: apply it before
		// the method lookups that only name the receiver.
		if _ := g.selector_declared_type(selector_id) {
			return false
		}
		receiver_name_id = clean.source_type_id()
		base_receiver_name_id := clean.base_type.source_type_id()
		if g.resolve_method_name(receiver_name_id, method).len == 0 {
			underlying := types.unalias_type(clean.base_type)
			if g.resolve_method_name(base_receiver_name_id, method).len > 0 {
				// A true alias (`type A = S`) inherits methods declared on its
				// underlying type. Use that declaration's receiver/signature for
				// the method-value wrapper when the alias has no method of its own.
				receiver_name_id = base_receiver_name_id
			} else if underlying is types.Array
				&& g.resolve_method_name(flat.source_type_id('array'), method).len > 0 {
				receiver_name_id = flat.source_type_id('array')
			} else if underlying is types.Map
				&& g.resolve_method_name(flat.source_type_id('map'), method).len > 0 {
				receiver_name_id = flat.source_type_id('map')
			} else if alias_method := g.find_alias_method(base_receiver_name_id, method) {
				receiver_name_id = flat.source_type_id(alias_method.all_before_last('.'))
			}
		}
	} else if clean is types.Array {
		receiver_name_id = clean.source_type_id()
		if g.resolve_method_name(receiver_name_id, method).len == 0 {
			receiver_name_id = flat.source_type_id('array')
		}
	} else if clean is types.Map {
		receiver_name_id = clean.source_type_id()
		if g.resolve_method_name(receiver_name_id, method).len == 0 {
			receiver_name_id = flat.source_type_id('map')
		}
	} else if clean is types.String || clean is types.Primitive || clean is types.Char
		|| clean is types.Rune {
		// As for an alias: `s.len` is a field access, whatever methods exist.
		if _ := g.selector_declared_type(selector_id) {
			return false
		}
		receiver_name_id = clean.source_type_id()
		if g.resolve_method_name(receiver_name_id, method).len == 0 {
			if alias_method := g.find_alias_method(receiver_name_id, method) {
				receiver_name_id = flat.source_type_id(alias_method.all_before_last('.'))
			}
		}
	} else {
		alias_method := g.find_alias_method(clean.source_type_id(), method) or { return false }
		receiver_name_id = flat.source_type_id(alias_method.all_before_last('.'))
	}
	// A real field shadows any same-named method: that's a field access, not a value.
	if _ := g.selector_declared_type(selector_id) {
		return false
	}
	if _ := g.field_type(base_type, method) {
		return false
	}
	// So does a field promoted from an embedded struct (`env.status` reads
	// `env.Base.status` even when `env`'s own type has a `status()` method).
	if _ := g.embedded_field_path_for_promoted_selector(base_type, method) {
		return false
	}
	// Builtin storage types are not structs in the type algebra, but their fields
	// are registered on the corresponding builtin structs. They follow the same
	// field-before-method rule (`s.str` is string storage, not the bound `str()`
	// method).
	underlying_builtin := types.unalias_type(clean)
	builtin_storage_id := match underlying_builtin {
		types.String { flat.source_type_string }
		types.Array { flat.source_type_id('array') }
		types.Map { flat.source_type_id('map') }
		else { u32(0) }
	}
	if builtin_storage_id != 0 {
		if _ := g.usable_struct_field_type(builtin_storage_id, method) {
			return false
		}
	}
	receiver_name := flat.source_type_name(receiver_name_id)
	method_key := if is_interface_receiver {
		'${receiver_name}.${method}'
	} else {
		g.resolved_call_name(selector_id) or { g.resolve_method_name(receiver_name_id, method) }
	}
	mut params := []types.Type{}
	mut ret := cgen_void_type
	mut cname := ''
	if is_interface_receiver {
		if actual_params := g.fn_decl_param_types[method_key] {
			params = actual_params.clone()
			ret = if declared := g.fn_decl_ret_types[method_key] {
				*declared
			} else {
				g.tc.fn_ret_types[method_key] or { cgen_void_type }
			}
		} else {
			params = g.interface_method_param_types(method_key) or { return false }
			decl_key := g.interface_method_signature_key(receiver_name_id, method) or { method_key }
			// A generic interface (`Shelf[User]`) returns its type arguments where its
			// declaration returns its parameters, as interface_method_param_types does.
			_, ret = g.tc.specialized_interface_method_signature(receiver_name_id, decl_key)
			g.add_spawn_wrapper_def('${g.interface_dispatch_signature(receiver_name_id, g.cname(receiver_name), method)};')
			if !g.should_emit_interface_dispatch(receiver_name_id, method) {
				g.add_spawn_wrapper_def(g.interface_dispatch_def_string(receiver_name_id, g.cname(receiver_name), method))
			}
		}
		cname = g.cname(method_key)
	} else if method_key.len > 0 {
		params = g.tc.fn_param_types[method_key] or { return false }
		ret = g.tc.fn_ret_types[method_key] or { cgen_void_type }
		cname = g.direct_call_name(method_key)
	} else if ci := g.tc.generic_method_value_info[receiver_name_id][method] {
		// Generic receiver (`Box[int]`): the open `Box[T].get` registration is gone by
		// cgen, so use the substituted params/return the checker stashed, plus the
		// monomorphised C name `g.cname('Box[int].get')` == `Box_int__get`.
		params = ci.params.clone()
		// The receiver param is the un-substituted open `Box[T]`; replace it with the
		// concrete receiver type (keeping the method's pointer-ness) so its C name
		// resolves to `Box_int` rather than the template `Box`.
		if params.len > 0 {
			recv_concrete := types.unwrap_pointer(base_type)
			params[0] = if params[0] is types.Pointer {
				types.Type(types.Pointer{
					base_type: types.new_type_reference(types.Type(recv_concrete))
				})
			} else {
				recv_concrete
			}
		}
		ret = ci.return_type
		cname = g.direct_call_name('${receiver_name}.${method}')
	} else {
		return false
	}
	if params.len == 0 {
		return false
	}
	recv_ct := g.tc.c_type(params[0])
	// Use the method's ABI return type (matching `cname`'s signature and the callback
	// fn-pointer typedef): an option/result is `__Vo_T`, a fixed array its
	// `_v_ret_*` wrapper — not the bare `c_type` (`__v_option`/`Array_fixed_*`).
	ret_ct := g.fn_return_type_name(ret)
	base_pointer_depth := cgen_type_pointer_depth(base_type)
	receiver_pointer_depth := cgen_type_pointer_depth(params[0])
	base_node := g.a.node(base_id)
	pointer_alias_to_local := base_node.kind == .ident && base_pointer_depth > 0
		&& g.local_pointer_alias_source(base_node.value) != none
	// Pointer-receiver method values still backed by addressable stack values need
	// durable context storage. The transform heap-promotes callback-argument locals,
	// so those arrive here as pointers and preserve receiver identity. A method value
	// proven local uses the borrow marker for the same identity-preserving behavior.
	receiver_value_copy := (receiver_pointer_depth > base_pointer_depth
		&& (!g.expr_is_addressable(base_id) || !borrow_receiver))
		|| (pointer_alias_to_local && !borrow_receiver)
	ctx_receiver_ct := if receiver_value_copy {
		g.tc.c_type(types.unwrap_pointer(params[0]))
	} else {
		recv_ct
	}
	ctx_receiver_type := if receiver_value_copy {
		types.unwrap_pointer(params[0])
	} else {
		params[0]
	}
	ctx_receiver_needs_drop := g.tc.ownership_type_requires_destruction(ctx_receiver_type)
	// The wrapper has translation-unit scope, so name it from the stable selector
	// site and signature instead of the function-local temporary counter. Comptime
	// expansion can reuse one selector node for methods with different concrete
	// signatures, so the node id alone is not unique.
	wrapper_key := '${method_key}|${ctx_receiver_ct}|${ret_ct}|${params.map(it.name()).join(',')}'
	idx := '${int(selector_id)}_${callback_stable_key_hash(wrapper_key)}'
	ctx_name := '_mvctx_${idx}'
	wrap_name := '_mvwrap_${idx}'
	drop_name := '_mvdrop_${idx}'
	mut wparams := []string{}
	mut receiver_arg := if indirect_value_parameter(params[0]) {
		'&(${recv_ct}[]){ctx->receiver}[0]'
	} else if receiver_value_copy {
		'&ctx->receiver'
	} else {
		'ctx->receiver'
	}
	clone_fn_cname := if clone_receiver_fn.len > 0 {
		g.direct_call_name(clone_receiver_fn)
	} else {
		''
	}
	if clone_receiver_fn.len > 0 {
		receiver_arg = '${clone_fn_cname}(&ctx->receiver)'
	}
	mut call_args := [receiver_arg]
	mut wparam_types := []string{cap: params.len}
	for i in 1 .. params.len {
		pt := g.parameter_c_type(params[i])
		wparam_types << pt
		wparams << '${pt} a${i}'
		call_args << 'a${i}'
	}
	wparam_str := if wparams.len == 0 { 'void' } else { wparams.join(', ') }
	if !is_interface_receiver {
		mut method_param_types := []string{cap: params.len}
		for param in params {
			method_param_types << g.parameter_c_type(param)
		}
		g.add_spawn_wrapper_def('${ret_ct} ${cname}(${method_param_types.join(', ')});')
	}
	g.add_spawn_wrapper_def('typedef struct { ${ctx_receiver_ct} receiver; } ${ctx_name};')
	if ctx_receiver_needs_drop {
		drop_body := g.ownership_drop_value_to_string(ctx_receiver_type, 'ctx->receiver')
		g.add_spawn_wrapper_def('static void ${drop_name}(void* data) { ${ctx_name}* ctx = (${ctx_name}*)data;\n${drop_body}}')
	}
	ret_prefix := if ret_ct == 'void' { '' } else { 'return ' }
	closure_state := g.closure_runtime_state_c_name()
	g.add_spawn_wrapper_def('static ${ret_ct} ${wrap_name}(${wparam_str}) { ${ctx_name}* ctx = (${ctx_name}*)${closure_state}.closure_get_data(); ${ret_prefix}${cname}(${call_args.join(', ')}); }')
	fnptr_ct := if fnt := fn_type_from(g.expected_expr_type) {
		g.value_c_type(types.Type(fnt))
	} else {
		'void*'
	}
	wasm_pool := if g.closure_wasm_target() {
		g.closure_wasm_pool(ret_ct, wparam_types)
	} else {
		''
	}
	create_fn := if wasm_pool.len > 0 {
		'${g.closure_runtime_fn_c_name('closure_create_in_pool')}(&${wasm_pool}, '
	} else if ctx_receiver_needs_drop {
		'${g.closure_runtime_fn_c_name('closure_create_with_data_and_drop')}('
	} else {
		'${g.closure_runtime_fn_c_name('closure_create_with_data')}('
	}
	g.write('(${fnptr_ct})${create_fn}(void*)${wrap_name}, (void*)memdup(&(${ctx_name}){.receiver = ')
	if clone_receiver_fn.len > 0 {
		if g.expr_is_addressable(base_id) {
			g.write('${clone_fn_cname}((void*)&(')
			g.gen_expr(base_id)
			g.write('))')
		} else {
			tmp := g.tmp_count
			g.tmp_count++
			receiver_tmp := '__method_receiver_${tmp}'
			clone_tmp := '__method_receiver_clone_${tmp}'
			g.write('({${ctx_receiver_ct} ${receiver_tmp} = ')
			g.gen_expr(base_id)
			g.write('; ${ctx_receiver_ct} ${clone_tmp} = ${clone_fn_cname}((void*)&${receiver_tmp}); ')
			g.write(g.ownership_drop_value_to_string(ctx_receiver_type, receiver_tmp))
			g.write('${clone_tmp};})')
		}
	} else if receiver_value_copy {
		// Store the receiver value directly in the context; the wrapper passes its
		// durable field address instead of retaining `&local`.
		if pointer_alias_to_local {
			g.write('*')
		}
		g.gen_expr(base_id)
	} else {
		if receiver_pointer_depth > base_pointer_depth {
			for _ in base_pointer_depth .. receiver_pointer_depth {
				g.write('&(')
			}
			g.gen_expr(base_id)
			for _ in base_pointer_depth .. receiver_pointer_depth {
				g.write(')')
			}
		} else if base_pointer_depth > receiver_pointer_depth {
			for _ in receiver_pointer_depth .. base_pointer_depth {
				g.write('*(')
			}
			g.gen_expr(base_id)
			for _ in receiver_pointer_depth .. base_pointer_depth {
				g.write(')')
			}
		} else {
			g.gen_expr(base_id)
		}
	}
	g.write('}, sizeof(${ctx_name})), true')
	if ctx_receiver_needs_drop {
		g.write(', (void*)${drop_name}')
	} else if wasm_pool.len > 0 {
		g.write(', NULL')
	}
	g.write(')')
	return true
}

fn (mut g FlatGen) callback_wrapper_decls() {
	has_callback_support := g.callback_wrapper_defs.len > 0 || g.callback_identity_used
	if g.cache_split && has_callback_support {
		g.writeln('/* V3CACHE_PROGRAM_WRAPPERS */')
	}
	for def in g.callback_wrapper_defs {
		g.writeln(def)
	}
	if g.callback_identity_used {
		g.writeln('typedef void (*__v_callback_identity_fn)(void);')
		g.writeln('static __v_callback_identity_fn __v_callback_identity(__v_callback_identity_fn __v_identity_candidate) {')
		mut keys := g.callback_wrapper_names.keys()
		keys.sort()
		for key in keys {
			wrapper_name := g.callback_wrapper_names[key]
			actual_name := key.all_before('|')
			g.writeln('\tif (__v_identity_candidate == (__v_callback_identity_fn)${wrapper_name}) { return (__v_callback_identity_fn)${actual_name}; }')
		}
		g.writeln('\treturn __v_identity_candidate;')
		g.writeln('}')
	}
	if g.cache_split && has_callback_support {
		g.writeln('/* V3CACHE_PROGRAM_WRAPPERS_END */')
	}
	if has_callback_support {
		g.writeln('')
	}
}

// spawn_start_fn names the runtime call that starts the spawn being emitted. A detached
// spawn goes through `__v_thread_spawn_detached`, which also frees the thread's context
// and result when it exits; nothing can join it.
fn (g &FlatGen) spawn_start_fn() string {
	if g.spawn_comparable {
		return '__v_thread_spawn_comparable'
	}
	if g.spawn_coroutine {
		return '__v_coroutine_spawn'
	}
	return if g.spawn_detached { '__v_thread_spawn_detached' } else { '__v_thread_spawn' }
}

// empty_spawn_value is emitted for a spawn that starts no thread, such as one of an
// elided `@[if flag]` fn. Discarded aggregates still need a typed empty handle.
fn (g &FlatGen) empty_spawn_value() string {
	return '(__v_thread){0}'
}

fn (mut g FlatGen) gen_spawn_expr(node flat.Node) {
	g.needs_thread_runtime = true
	// The transformer marks a spawn whose handle is discarded; start its thread
	// detached. A spawn nested in its arguments has its own mode, so restore this one
	// after emitting it.
	outer_detached := g.spawn_detached
	outer_comparable := g.spawn_comparable
	outer_coroutine := g.spawn_coroutine
	g.spawn_detached = node.is_detached_spawn()
	g.spawn_comparable = outer_comparable && g.spawn_detached
	g.spawn_coroutine = g.spawn_detached && !g.spawn_comparable && node.value_text() == 'go'
		&& g.allows_coroutine_spawns()
	defer {
		g.spawn_detached = outer_detached
		g.spawn_comparable = outer_comparable
		g.spawn_coroutine = outer_coroutine
	}
	if node.children_count == 0 {
		g.write(g.empty_spawn_value())
		return
	}
	call_id := g.a.child(&node, 0)
	call_node := g.a.nodes[int(call_id)]
	if call_node.kind != .call || call_node.children_count == 0 {
		g.write(g.empty_spawn_value())
		return
	}
	fn_node := g.a.child_node(&call_node, 0)
	// The spawned call's return type: heap-captured by the wrapper so a later
	// `[]thread T .wait()` can recover the value (void callees just return NULL).
	// Use the callee's ABI return type, not the bare value type: an option/result
	// return is `__Vo_T` (not the generic `__v_option`, whose payload is `int`) and a
	// fixed-array return is its `_v_ret_*` wrapper struct. The wrapper mallocs and
	// assigns this type, and `[]thread T.wait()` must read back the same layout.
	mut ret_type := g.tc.resolve_type(call_id)
	// The call expression can lose the element type of `thread []T`; the
	// registered callee return keeps the concrete thread result type.
	if ret_type.source_type_id() == cgen_thread_array_source_type {
		call_name := g.resolved_call_name(call_id) or { fn_node.value }
		if declared := g.tc.fn_ret_types[call_name] {
			ret_type = declared
		}
	}
	outer_return_type := g.spawn_return_type
	g.spawn_return_type = ret_type
	defer {
		g.spawn_return_type = outer_return_type
	}
	ret_ct := g.fn_return_type_name(ret_type)
	mut wrapper := ''
	mut arg_expr := 'NULL'
	if fn_node.kind == .ident {
		call_key := g.call_key(call_id, fn_node.value)
		looked_up := g.tc.cur_scope.lookup_id(fn_node.name_id()) or { cgen_void_type }
		if fn_type := fn_type_from(looked_up) {
			if fn_type.params.len == int(call_node.children_count) - 1 {
				mut packed_args := []SpawnPackedArg{}
				for i, parameter in fn_type.params {
					pt := parameter.typ
					arg_id := g.a.child(&call_node, i + 1)
					packed_args << g.spawn_packed_arg_for_call_param(call_key, arg_id, pt, i)
				}
				g.emit_fn_value_spawn_expr(call_id, fn_node, fn_type, packed_args, ret_ct)
				return
			}
		}
		mut cfn := if looked_up !is types.Void && fn_type_from(looked_up) != none {
			g.cname(fn_node.value)
		} else if call_key in g.tc.fn_ret_types || call_key in g.tc.fn_param_types {
			g.direct_call_name_for_call(call_id, call_key)
		} else {
			g.direct_call_name(fn_node.value)
		}
		if shadow_name := g.main_runtime_shadow_call_c_name(call_node, fn_node) {
			cfn = shadow_name
		}
		if call_node.children_count == 1 {
			if g.spawn_fn_literal_captures(cfn).len > 0 {
				g.emit_args_spawn_expr(cfn, []SpawnPackedArg{}, ret_ct)
				return
			}
			wrapper = g.ensure_noarg_spawn_wrapper(cfn, ret_ct)
		} else {
			// `spawn work(a, b)` packs the arguments into a heap struct so the
			// spawned thread receives them, instead of silently dropping them.
			param_types := g.param_types_for(call_key, fn_node.value)
			if param_types.len > 0 && param_types.len == int(call_node.children_count) - 1 {
				mut packed_args := []SpawnPackedArg{}
				for i, pt in param_types {
					arg_id := g.a.child(&call_node, i + 1)
					packed_args << g.spawn_packed_arg_for_call_param(call_key, arg_id, pt, i)
				}
				g.emit_args_spawn_expr(cfn, packed_args, ret_ct)
				return
			}
		}
	} else if fn_type := g.spawn_selector_fn_value_type(g.a.child(&call_node, 0), fn_node) {
		if fn_type.params.len == int(call_node.children_count) - 1 {
			mut packed_args := []SpawnPackedArg{}
			for i, parameter in fn_type.params {
				pt := parameter.typ
				arg_id := g.a.child(&call_node, i + 1)
				mut expected_ct := g.tc.c_type(pt)
				if expected_ct.starts_with('fn_ptr:') {
					expected_ct = g.resolve_fn_ptr_type(expected_ct)
				}
				packed_args << g.spawn_packed_arg_for_param(arg_id, pt, expected_ct, i)
			}
			g.emit_fn_value_spawn_expr(call_id, fn_node, fn_type, packed_args, ret_ct)
			return
		}
	} else if module_call := g.selector_module_call_name(call_id, fn_node, call_node) {
		// `spawn mod.fn(...)` is a module-qualified free function, not a method: its
		// selector base is a module name. Pack and dispatch it like the `.ident` path
		// above; the receiver-method branch below cannot resolve it and would
		// otherwise fall through to a bogus `(void*)0` thread value.
		cfn := g.direct_call_name_for_call(call_id, module_call)
		if call_node.children_count == 1 {
			wrapper = g.ensure_noarg_spawn_wrapper(cfn, ret_ct)
		} else {
			param_types := g.param_types_for(module_call, fn_node.value)
			if param_types.len > 0 && param_types.len == int(call_node.children_count) - 1 {
				mut packed_args := []SpawnPackedArg{}
				for i, pt in param_types {
					arg_id := g.a.child(&call_node, i + 1)
					packed_args << g.spawn_packed_arg_for_call_param(module_call, arg_id, pt, i)
				}
				g.emit_args_spawn_expr(cfn, packed_args, ret_ct)
				return
			}
		}
	} else if fn_node.kind == .selector && fn_node.children_count > 0 {
		base_id := g.a.child(fn_node, 0)
		base_type := g.receiver_base_type(base_id)
		clean_type := concrete_receiver_type(base_type)
		method_name := g.resolved_method_name_for_spawn(clean_type, fn_node.value)
		if method_name.len > 0 {
			param_types := g.param_types_for(method_name, fn_node.value)
			if param_types.len > 0 {
				receiver_type := param_types[0]
				receiver_ct := g.tc.c_type(receiver_type)
				if call_node.children_count == 1 {
					if receiver_type is types.Pointer {
						if base_type is types.Pointer {
							wrapper = g.ensure_receiver_spawn_wrapper(g.cname(method_name), receiver_ct, ret_ct)
							base_expr := g.expr_to_string(base_id)
							arg_expr = '(${receiver_ct})(${base_expr})'
						} else if g.expr_is_addressable(base_id) {
							wrapper = g.ensure_receiver_spawn_wrapper(g.cname(method_name), receiver_ct, ret_ct)
							base_expr := g.expr_to_string(base_id)
							arg_expr = '(${receiver_ct})(&(${base_expr}))'
						} else {
							receiver_value := g.spawn_packed_arg_for_call_param(method_name, base_id, receiver_type, 0)
							g.emit_args_spawn_expr(g.cname(method_name), [
								receiver_value,
							], ret_ct)
							return
						}
					} else {
						// Casting the void* thread argument straight to a struct type
						// is invalid C, so copy the value receiver into the heap arg
						// struct and dispatch through the argument-packing path.
						receiver_value := g.spawn_packed_arg_for_call_param(method_name, base_id, receiver_type, 0)
						g.emit_args_spawn_expr(g.cname(method_name), [receiver_value], ret_ct)
						return
					}
				} else if param_types.len == int(call_node.children_count) {
					// `spawn recv.method(a, b)` packs the receiver and arguments
					// into a heap struct rather than dropping the call.
					receiver_arg := g.spawn_packed_arg_for_call_param(method_name, base_id, receiver_type, 0)
					mut packed_args := [receiver_arg]
					for i in 1 .. param_types.len {
						arg_id := g.a.child(&call_node, i)
						packed_args << g.spawn_packed_arg_for_call_param(method_name, arg_id, param_types[i], i)
					}
					g.emit_args_spawn_expr(g.cname(method_name), packed_args, ret_ct)
					return
				}
			}
		}
	} else if fn_type := fn_type_from(g.tc.resolve_type(g.a.child(&call_node, 0))) {
		if fn_type.params.len == int(call_node.children_count) - 1 {
			mut packed_args := []SpawnPackedArg{}
			for i, parameter in fn_type.params {
				pt := parameter.typ
				arg_id := g.a.child(&call_node, i + 1)
				mut expected_ct := g.tc.c_type(pt)
				if expected_ct.starts_with('fn_ptr:') {
					expected_ct = g.resolve_fn_ptr_type(expected_ct)
				}
				packed_args << g.spawn_packed_arg_for_param(arg_id, pt, expected_ct, i)
			}
			g.emit_fn_value_spawn_expr(call_id, g.a.child_node(&call_node, 0), fn_type, packed_args, ret_ct)
			return
		}
	}
	if wrapper.len == 0 {
		g.write(g.empty_spawn_value())
		return
	}
	g.write('${g.spawn_start_fn()}(${wrapper}, (void*)(${arg_expr}), NULL)')
}

fn (g &FlatGen) spawn_selector_fn_value_type(callee_id flat.NodeId, fn_node flat.Node) ?types.FnType {
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return none
	}
	declared := g.selector_declared_type(callee_id) or { return none }
	return fn_type_from(declared)
}

// detached_spawn_aggregate_cleanup keeps recursive helpers separate from ordinary drops.
fn (mut g FlatGen) detached_spawn_aggregate_cleanup(typ types.Type, expr string) string {
	mut names := map[u32]bool{}
	mut seen := map[u32]bool{}
	g.ownership_collect_drop_struct_names(typ, 0, mut names, mut seen)
	mut helpers := map[u64]u32{}
	mut sorted_names := names.keys()
	sorted_names.sort_with_compare(compare_ownership_source_type_ids)
	for name_id in sorted_names {
		name := flat.source_type_name(name_id)
		parsed := g.tc.parse_canonical_type_cached(name_id)
		if flat.source_type_query(name_id).has(.c_prefix) || name_id in g.tc.unions || name_id == cgen_thread_source_type
			|| flat.source_type_query(name_id).has(.thread_suffix) || flat.source_type_shape(name_id).has(.thread_type)
			|| g.is_generic_struct(name) || g.type_contains_generic_placeholder(parsed)
			|| g.type_name_contains_generic_placeholder(name_id) || g.skip_builtin_struct(name)
			|| g.ownership_struct_destructor_method(name_id).len > 0 {
			continue
		}
		key := ownership_drop_expansion_key(parsed)
		helpers[key] = name_id
	}
	mut old_helpers := g.recursive_drop_helpers.move()
	g.recursive_drop_helpers = helpers.move()
	defer {
		g.recursive_drop_helpers = old_helpers.move()
	}
	representatives := g.ownership_recursive_drop_helper_types()
	mut helper_names := representatives.keys()
	helper_names.sort()
	mut new_names := []u32{}
	for helper_name in helper_names {
		registry_key := 'detached_drop|${helper_name}'
		if registry_key !in g.spawn_wrapper_names {
			g.spawn_wrapper_names[registry_key] = helper_name
			new_names << representatives[helper_name]
		}
	}
	if new_names.len > 0 {
		linkage_attr := g.object_file_variable_linkage()
		g.add_spawn_wrapper_def('${linkage_attr}extern IError builtin__none__;')
		g.add_spawn_wrapper_def('${linkage_attr}extern IError builtin__error_sentinel;')
	}
	for name_id in new_names {
		helper_name := g.ownership_recursive_drop_helper_name(name_id)
		g.add_spawn_wrapper_def('static void ${helper_name}(${g.ownership_recursive_drop_helper_c_type(name_id)}* _value);')
	}
	for name_id in new_names {
		old_module := g.tc.cur_module
		old_file := g.tc.cur_file
		old_tmp_count := g.tmp_count
		g.tc.cur_module = g.tc.struct_modules[name_id] or {
			module_from_source_type_name(flat.source_type_syntax(name_id).generic_base())
		}
		g.tc.cur_file = g.tc.struct_files[name_id] or { old_file }
		g.tmp_count = 0
		body := g.ownership_drop_value_string(g.tc.parse_canonical_type_cached(name_id), '*_value', true)
		g.tmp_count = old_tmp_count
		g.tc.cur_module = old_module
		g.tc.cur_file = old_file
		helper_name := g.ownership_recursive_drop_helper_name(name_id)
		g.add_spawn_wrapper_def('static void ${helper_name}(${g.ownership_recursive_drop_helper_c_type(name_id)}* _value) { ${body} }')
	}
	return g.ownership_drop_value_to_string(typ, expr)
}

fn (mut g FlatGen) detached_spawn_result_cleanup(typ types.Type, expr string, depth int) string {
	if depth > 64 {
		return ''
	}
	clean_type := unalias_type(typ)
	if clean_type is types.FnType {
		return '${g.closure_runtime_fn_c_name('closure_try_destroy')}((void*)(${expr})); '
	}
	if clean_type is types.Struct {
		thread_name := flat.source_type_syntax(clean_type.source_type_id()).trimmed()
		if thread_name == flat.source_type_id('thread') || flat.source_type_query(thread_name).has(.thread_suffix)
			|| flat.source_type_shape(thread_name).has(.thread_type) {
			idx := g.tmp_count
			g.tmp_count++
			result := '__tr_result${idx}'
			mut cleanup := '__v_thread_free(${result}); '
			if flat.source_type_shape(thread_name).has(.thread_type) {
				inner_type := g.tc.parse_type(flat.source_type_syntax(flat.source_type_syntax(thread_name).raw_base()).trimmed())
				inner_ct := g.fn_return_type_name(inner_type)
				inner := '__tr_inner${idx}'
				inner_value := if unalias_type(inner_type) is types.ArrayFixed {
					'${inner}.ret_arr'
				} else {
					inner
				}
				inner_drop := g.detached_spawn_result_cleanup(inner_type, inner_value, depth + 1)
				if inner_drop.len > 0 {
					cleanup = '${inner_ct} ${inner} = *((${inner_ct}*)${result}); ${inner_drop}${cleanup}'
				}
			}
			return 'if ((${expr}).handle) { void* ${result} = __v_thread_join(${expr}); if (${result}) { ${cleanup} } } '
		}
	}
	old_detached_spawn_drop := g.detached_spawn_drop
	g.detached_spawn_drop = true
	defer {
		g.detached_spawn_drop = old_detached_spawn_drop
	}
	if g.ownership_type_requires_destruction(typ, 0) {
		return g.detached_spawn_aggregate_cleanup(typ, expr)
	}
	return ''
}

// spawn_wrapper_body builds the thread-wrapper statement that invokes the spawned
// call and returns its result as a `void*`. When the callee returns a value, the
// result is heap-copied so `[]thread T .wait()` can recover it (the wait fn frees
// it); a void callee returns NULL. `post` runs after the call.
fn (mut g FlatGen) spawn_wrapper_body(call_expr string, ret_ct string, post string) string {
	return g.spawn_wrapper_body_with_pre(call_expr, ret_ct, '', post)
}

fn (mut g FlatGen) spawn_wrapper_body_with_pre(call_expr string, ret_ct string, user_pre string, user_post string) string {
	mut pre := user_pre
	mut post := user_post
	if g.target.os == 'windows' && g.has_builtins && !g.target_libc_headers
		&& 'no_segfault_handler' !in g.compile_defines && 'freestanding' !in g.compile_defines
		&& 'v2_native_windows_pe_minimal' !in g.compile_defines {
		// SetThreadStackGuarantee applies to the calling thread, so reserve space
		// before invoking the user's spawned function as well as during main startup.
		pre = 'v_windows_set_stack_guarantee(); ${pre}'
	}
	if g.uses_thread_signal_stack() {
		// The wrapper is the first V frame of a spawned thread. Give the thread an
		// alternate signal stack, so that the segfault handler can still report a
		// stack overflow. `&arg` marks the top of the thread stack, for the handler.
		pre = 'void* __v_signal_stack = __v_thread_signal_stack_enter(&arg); ${pre}'
		post = '${post}__v_thread_signal_stack_leave(__v_signal_stack); '
	}
	if ret_ct == 'void' || ret_ct.len == 0 {
		return '${pre}${call_expr}; ${post}return NULL;'
	}
	if g.spawn_detached {
		old_detached_spawn_drop := g.detached_spawn_drop
		g.detached_spawn_drop = true
		needs_cleanup := g.ownership_type_requires_destruction(g.spawn_return_type, 0)
		g.detached_spawn_drop = old_detached_spawn_drop
		if needs_cleanup
			|| unalias_type(g.spawn_return_type) is types.FnType
			|| ret_ct == '__v_thread' {
			clean_type := unalias_type(g.spawn_return_type)
			value := if clean_type is types.ArrayFixed { '__tr.ret_arr' } else { '__tr' }
			drop := g.detached_spawn_result_cleanup(g.spawn_return_type, value, 0)
			return '${pre}${ret_ct} __tr = ${call_expr}; ${drop}${post}return NULL;'
		}
		return '${pre}${call_expr}; ${post}return NULL;'
	}
	return '${pre}${ret_ct}* __tr = (${ret_ct}*)__v_thread_alloc(sizeof(${ret_ct})); *__tr = ${call_expr}; ${post}return (void*)__tr;'
}

fn (mut g FlatGen) ensure_noarg_spawn_wrapper(cfn string, ret_ct string) string {
	key := 'noarg|${cfn}|detached:${g.spawn_detached}'
	if name := g.spawn_wrapper_names[key] {
		return name
	}
	suffix := if g.spawn_detached { '_detached' } else { '' }
	name := g.cname('${cfn}_thread_wrapper${suffix}')
	g.spawn_wrapper_names[key] = name
	body := g.spawn_wrapper_body('${cfn}()', ret_ct, '')
	g.add_spawn_wrapper_def('static void* ${name}(void* arg) { (void)arg; ${body} }')
	return name
}

fn (mut g FlatGen) ensure_receiver_spawn_wrapper(cfn string, receiver_ct string, ret_ct string) string {
	key := 'receiver|${cfn}|${receiver_ct}|detached:${g.spawn_detached}'
	if name := g.spawn_wrapper_names[key] {
		return name
	}
	suffix := if g.spawn_detached { '_detached' } else { '' }
	name := g.cname('${cfn}_thread_wrapper${suffix}')
	g.spawn_wrapper_names[key] = name
	body := g.spawn_wrapper_body('${cfn}((${receiver_ct})arg)', ret_ct, '')
	g.add_spawn_wrapper_def('static void* ${name}(void* arg) { ${body} }')
	return name
}

// ensure_args_spawn_wrapper registers a heap-arg struct plus a thread wrapper
// that unpacks the struct, calls the function with all arguments, and frees the
// struct. Pointer rvalues are stored by value in the heap struct and passed as
// `&p->field`, so the wrapper shape is part of the cache key.
fn (mut g FlatGen) ensure_args_spawn_wrapper(cfn string, args []SpawnPackedArg, ret_ct string) (string, string) {
	signature := spawn_packed_args_signature(args)
	captures := g.spawn_fn_literal_captures(cfn)
	capture_signature := spawn_closure_capture_signature(captures)
	detached_suffix := if g.spawn_detached { '_detached' } else { '' }
	mut struct_name := g.cname('${cfn}_thread_args')
	mut wrapper_name := g.cname('${cfn}_args_thread_wrapper${detached_suffix}')
	if !spawn_packed_args_are_direct(args) {
		suffix := spawn_packed_args_name_suffix(args)
		struct_name = g.cname('${cfn}_thread_args_${suffix}')
		wrapper_name = g.cname('${cfn}_args_thread_wrapper_${suffix}${detached_suffix}')
	}
	key := 'args|${cfn}|${signature}|captures:${capture_signature}|detached:${g.spawn_detached}'
	if name := g.spawn_wrapper_names[key] {
		return name, struct_name
	}
	g.spawn_wrapper_names[key] = wrapper_name
	mut fields := ''
	mut call_args := []string{}
	for i, arg in args {
		fields += '${arg.field_ct} a${i}; '
		call_args << arg.call_expr.replace_once('p->', '__v_spawn_args->')
	}
	for i, capture in captures {
		fields += '${capture.field_ct} c${i}; '
	}
	g.add_spawn_wrapper_def('typedef struct { ${fields}} ${struct_name};')
	mut pre := ''
	// Fn-literal capture globals are declared as per-thread lvalues by global_decls(),
	// so restoring them here writes into this spawned thread's environment.
	for i, capture in captures {
		if capture.copy_array {
			pre += 'memmove(${capture.global_cname}, __v_spawn_args->c${i}, sizeof(${capture.global_cname})); '
		} else {
			pre += '${capture.global_cname} = __v_spawn_args->c${i}; '
		}
	}
	body := g.spawn_wrapper_body_with_pre('${cfn}(${call_args.join(', ')})', ret_ct, pre,
		'__v_thread_free(__v_spawn_args); ')
	g.add_spawn_wrapper_def('static void* ${wrapper_name}(void* arg) { ${struct_name}* __v_spawn_args = (${struct_name}*)arg; ${body} }')
	return wrapper_name, struct_name
}

// emit_args_spawn_expr writes a statement-expression that heap-allocates the arg
// struct, populates it, and starts the thread on the packing wrapper.
fn (mut g FlatGen) emit_args_spawn_expr(cfn string, args []SpawnPackedArg, ret_ct string) {
	wrapper, struct_name := g.ensure_args_spawn_wrapper(cfn, args, ret_ct)
	captures := g.spawn_fn_literal_captures(cfn)
	// These captures live in OS-thread-local slots across the user call.
	if captures.len > 0 {
		g.spawn_coroutine = false
	}
	tmp := g.tmp_count
	g.tmp_count++
	g.write('({ ${struct_name}* _sa${tmp} = (${struct_name}*)__v_thread_alloc(sizeof(${struct_name})); ')
	for i, arg in args {
		g.write_spawn_packed_arg_init(tmp, i, arg)
	}
	for i, capture in captures {
		g.write_spawn_capture_init(tmp, i, capture)
	}
	g.write('${g.spawn_start_fn()}(${wrapper}, (void*)_sa${tmp}, __v_thread_free); })')
}

fn (mut g FlatGen) ensure_fn_value_spawn_wrapper(fn_ct string, args []SpawnPackedArg, ret_ct string, captures []SpawnClosureCapture, destroys_fn bool) (string, string) {
	signature := spawn_packed_args_signature(args)
	capture_signature := spawn_closure_capture_signature(captures)
	mut suffix := '${fn_ct}_${spawn_packed_args_name_suffix(args)}'
	capture_suffix := spawn_closure_capture_name_suffix(captures)
	if capture_suffix.len > 0 {
		suffix += '_captures_${capture_suffix}'
	}
	suffix = suffix.replace('*', 'ptr').replace(' ', '_')
	detached_suffix := if g.spawn_detached { '_detached' } else { '' }
	struct_name := g.cname('fn_value_thread_args_${suffix}')
	wrapper_name := g.cname('fn_value_args_thread_wrapper_${suffix}${if destroys_fn {
		'_destroy'
	} else {
		''
	}}${detached_suffix}')
	key := 'fnvalue|${fn_ct}|${ret_ct}|${signature}|captures:${capture_signature}|destroy:${destroys_fn}|detached:${g.spawn_detached}'
	if name := g.spawn_wrapper_names[key] {
		return name, struct_name
	}
	g.spawn_wrapper_names[key] = wrapper_name
	mut fields := '${fn_ct} f; '
	mut call_args := []string{}
	for i, arg in args {
		fields += '${arg.field_ct} a${i}; '
		call_args << arg.call_expr.replace_once('p->', '__v_spawn_args->')
	}
	for i, capture in captures {
		fields += '${capture.field_ct} c${i}; '
	}
	g.add_spawn_wrapper_def('typedef struct { ${fields}} ${struct_name};')
	mut pre := ''
	for i, capture in captures {
		if capture.copy_array {
			pre += 'memmove(${capture.global_cname}, __v_spawn_args->c${i}, sizeof(${capture.global_cname})); '
		} else {
			pre += '${capture.global_cname} = __v_spawn_args->c${i}; '
		}
	}
	destroy := if destroys_fn {
		'${g.closure_runtime_fn_c_name('closure_try_destroy')}((void*)__v_spawn_args->f); '
	} else {
		''
	}
	body := g.spawn_wrapper_body_with_pre('__v_spawn_args->f(${call_args.join(', ')})',
		ret_ct, pre, '${destroy}__v_thread_free(__v_spawn_args); ')
	g.add_spawn_wrapper_def('static void* ${wrapper_name}(void* arg) { ${struct_name}* __v_spawn_args = (${struct_name}*)arg; ${body} }')
	return wrapper_name, struct_name
}

fn (mut g FlatGen) emit_fn_value_spawn_expr(call_id flat.NodeId, fn_node flat.Node, fn_type types.FnType, args []SpawnPackedArg, ret_ct string) {
	fn_ct := g.value_c_type(types.Type(fn_type))
	captures := g.spawn_fn_value_captures(fn_node)
	// These captures live in OS-thread-local slots across the user call.
	if captures.len > 0 {
		g.spawn_coroutine = false
	}
	mut callable := fn_node
	for callable.kind == .paren && callable.children_count > 0 {
		callable = g.a.nodes[int(g.a.child(&callable, 0))]
	}
	// Only compiler-created immediate closures are consumed by spawn. A named local
	// remains owned by the caller and may be invoked again after the worker joins.
	destroys_fn := callable.kind == .ident && callable.value.starts_with('__immediate_closure_')
	wrapper, struct_name := g.ensure_fn_value_spawn_wrapper(fn_ct, args, ret_ct, captures, destroys_fn)
	tmp := g.tmp_count
	g.tmp_count++
	g.write('({ ${struct_name}* _sa${tmp} = (${struct_name}*)__v_thread_alloc(sizeof(${struct_name})); ')
	g.write('_sa${tmp}->f = ')
	g.gen_expr_with_expected_type(g.a.child(&g.a.nodes[int(call_id)], 0), types.Type(fn_type))
	g.write('; ')
	for i, arg in args {
		g.write_spawn_packed_arg_init(tmp, i, arg)
	}
	for i, capture in captures {
		g.write_spawn_capture_init(tmp, i, capture)
	}
	g.write('${g.spawn_start_fn()}(${wrapper}, (void*)_sa${tmp}, __v_thread_free); })')
}

fn (mut g FlatGen) write_spawn_packed_arg_init(tmp int, idx int, arg SpawnPackedArg) {
	if arg.copy_array {
		g.write('memmove(_sa${tmp}->a${idx}, ${arg.assign_expr}, sizeof(_sa${tmp}->a${idx})); ')
		return
	}
	g.write('_sa${tmp}->a${idx} = ${arg.assign_expr}; ')
}

fn (mut g FlatGen) write_spawn_capture_init(tmp int, idx int, capture SpawnClosureCapture) {
	if capture.copy_array {
		g.write('memmove(_sa${tmp}->c${idx}, ${capture.global_cname}, sizeof(_sa${tmp}->c${idx})); ')
		return
	}
	g.write('_sa${tmp}->c${idx} = ${capture.global_cname}; ')
}

fn (mut g FlatGen) spawn_fn_value_captures(fn_node flat.Node) []SpawnClosureCapture {
	if fn_node.kind == .paren && fn_node.children_count > 0 {
		return g.spawn_fn_value_captures(g.a.child_node(&fn_node, 0))
	}
	if fn_node.kind != .ident {
		return []SpawnClosureCapture{}
	}
	cfn := g.local_fn_value_c_name(fn_node.value) or { return []SpawnClosureCapture{} }
	return g.spawn_fn_literal_captures(cfn)
}

fn (mut g FlatGen) spawn_fn_literal_captures(cfn string) []SpawnClosureCapture {
	mut names := []string{}
	for name, _ in g.global_types {
		// Capture slots form the closure environment available to the current
		// thread. A spawned closure can itself hold another capturing callback,
		// so copying only slots whose prefix matches the immediate function loses
		// that nested callback's environment in the worker thread. Keep the
		// environment module-local: an imported module's spawned literal must not
		// capture program-owned slots merely because both are anonymous functions.
		if g.cname(name).contains('__anon_fn_')
			&& g.spawn_capture_global_matches_fn_module(name, cfn) {
			names << name
		}
	}
	if names.len == 0 {
		return []SpawnClosureCapture{}
	}
	names.sort()
	mut captures := []SpawnClosureCapture{cap: names.len}
	for name in names {
		typ := g.global_types[name] or { continue }
		decl_typ := g.global_storage_type(name, typ)
		mut ct := g.value_c_type(decl_typ)
		if ct in ['__v_option', '__v_result'] {
			if concrete_ct := g.global_init_optional_c_type(name) {
				ct = concrete_ct
			}
		}
		if ct == 'void' {
			continue
		}
		captures << SpawnClosureCapture{
			global_cname: g.cname(name)
			field_ct:     ct
			copy_array:   decl_typ is types.ArrayFixed
		}
	}
	return captures
}

fn (g &FlatGen) spawn_capture_global_matches_fn_module(name string, cfn string) bool {
	capture_module := g.global_modules[name] or { '' }
	if cfn.starts_with('__anon_fn_') {
		return capture_module in ['', 'main']
	}
	if capture_module in ['', 'main'] {
		return false
	}
	return cfn.starts_with(g.cname('${capture_module}.__anon_fn_'))
}

fn (g &FlatGen) shared_local_arg_c_expr(arg_id flat.NodeId) ?string {
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return none
	}
	arg := g.a.nodes[int(arg_id)]
	if arg.kind == .paren && arg.children_count > 0 {
		return g.shared_local_arg_c_expr(g.a.child(&arg, 0))
	}
	if arg.kind == .prefix && (arg.value == 'shared' || arg.value.starts_with('shared:'))
		&& arg.children_count > 0 {
		return g.shared_local_arg_c_expr(g.a.child(&arg, 0))
	}
	if arg.kind == .prefix && arg.op == .mul && arg.children_count > 0 {
		if expr := g.shared_payload_deref_storage_c_expr(g.a.child(&arg, 0)) {
			return expr
		}
	}
	if arg.kind == .ident && g.local_storage_is_shared(arg.value) {
		return g.shared_storage_ident_c_name(arg.value)
	}
	return none
}

fn (g &FlatGen) shared_payload_deref_storage_c_expr(id flat.NodeId) ?string {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind == .paren && node.children_count > 0 {
		return g.shared_payload_deref_storage_c_expr(g.a.child(&node, 0))
	}
	if node.kind == .ident && g.local_ident_is_shared_wrapper(node.value) {
		return g.shared_storage_ident_c_name(node.value)
	}
	if node.kind != .selector || node.value != 'val' || node.children_count == 0 {
		return none
	}
	base_id := g.a.child(&node, 0)
	base := g.a.nodes[int(base_id)]
	if base.kind == .ident && g.local_ident_is_shared_wrapper(base.value) {
		return g.shared_storage_ident_c_name(base.value)
	}
	return none
}

fn (mut g FlatGen) shared_arg_storage_c_expr(arg_id flat.NodeId) ?string {
	if expr := g.shared_local_arg_c_expr(arg_id) {
		return expr
	}
	orig := g.sb
	orig_line_start := g.line_start
	g.sb = strings.new_builder(64)
	g.line_start = false
	ok := g.gen_shared_storage_expr(arg_id)
	result := g.sb.str()
	g.sb = orig
	g.line_start = orig_line_start
	if !ok || result.len == 0 {
		return none
	}
	return result
}

fn (mut g FlatGen) spawn_packed_arg_for_call_param(fn_name string, arg_id flat.NodeId, expected types.Type, field_idx int) SpawnPackedArg {
	if g.fn_param_is_shared_for_call(field_idx, fn_name, '', '', '')
		|| g.spawn_arg_has_shared_marker(arg_id) || g.spawn_arg_is_shared_local(arg_id) {
		if expr := g.shared_arg_storage_c_expr(arg_id) {
			wrapper_ct := g.shared_spawn_wrapper_c_type(expected)
			return SpawnPackedArg{
				field_ct:    wrapper_ct
				assign_expr: expr
				call_expr:   'p->a${field_idx}'
			}
		}
	}
	expected_ct := g.spawn_arg_c_type(expected)
	return g.spawn_packed_arg_for_param(arg_id, expected, expected_ct, field_idx)
}

fn (g &FlatGen) spawn_arg_has_shared_marker(arg_id flat.NodeId) bool {
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return false
	}
	arg := g.a.nodes[int(arg_id)]
	if arg.kind == .paren && arg.children_count > 0 {
		return g.spawn_arg_has_shared_marker(g.a.child(&arg, 0))
	}
	return arg.kind == .prefix && (arg.value == 'shared' || arg.value.starts_with('shared:'))
		&& arg.children_count > 0
}

fn (g &FlatGen) spawn_arg_is_shared_local(arg_id flat.NodeId) bool {
	if _ := g.shared_local_arg_c_expr(arg_id) {
		return true
	}
	return false
}

fn (mut g FlatGen) spawn_arg_c_type(expected types.Type) string {
	return g.value_c_type(expected)
}

fn (mut g FlatGen) shared_spawn_wrapper_c_type(expected types.Type) string {
	value_type := shared_local_value_type(expected)
	inner := g.shared_qualify_type_text(value_type.source_type_id(), g.tc.cur_module)
	return '${g.shared_wrapper_c_name(inner)}*'
}

fn (mut g FlatGen) spawn_packed_arg_for_param(arg_id flat.NodeId, expected types.Type, expected_ct string, field_idx int) SpawnPackedArg {
	if indirect_value_parameter(expected) {
		return SpawnPackedArg{
			field_ct:    expected_ct
			assign_expr: g.expr_to_string_with_expected_type(arg_id, expected)
			call_expr:   '&p->a${field_idx}'
		}
	}
	if expr := g.shared_lowered_spawn_arg_storage_c_expr(arg_id) {
		wrapper_ct := g.shared_spawn_wrapper_c_type(expected)
		return SpawnPackedArg{
			field_ct:    wrapper_ct
			assign_expr: expr
			call_expr:   'p->a${field_idx}'
		}
	}
	if fixed := array_fixed_type(expected) {
		return SpawnPackedArg{
			field_ct:    expected_ct
			assign_expr: g.fixed_array_copy_source_string(arg_id, types.Type(fixed))
			call_expr:   'p->a${field_idx}'
			copy_array:  true
		}
	}
	if spawn_c_type_is_pointer(expected_ct) {
		arg_node := g.a.nodes[int(arg_id)]
		if storage := g.spawn_shared_value_arg_storage(arg_id) {
			wrapper_ct := g.shared_spawn_wrapper_c_type(expected)
			return SpawnPackedArg{
				field_ct:    wrapper_ct
				assign_expr: storage
				call_expr:   'p->a${field_idx}'
			}
		}
		if child_id := g.spawn_materialized_pointer_rvalue_arg(arg_node) {
			value_type := types.unwrap_pointer(expected)
			return SpawnPackedArg{
				field_ct:    g.tc.c_type(value_type)
				assign_expr: g.expr_to_string_with_expected_type(child_id, value_type)
				call_expr:   '&p->a${field_idx}'
			}
		}
		if child_id := g.addressed_rvalue_arg(arg_node) {
			value_type := types.unwrap_pointer(expected)
			return SpawnPackedArg{
				field_ct:    g.tc.c_type(value_type)
				assign_expr: g.expr_to_string_with_expected_type(child_id, value_type)
				call_expr:   '&p->a${field_idx}'
			}
		}
		if child_id := g.spawn_stack_address_value(arg_id) {
			value_type := types.unwrap_pointer(expected)
			return SpawnPackedArg{
				field_ct:    g.tc.c_type(value_type)
				assign_expr: g.expr_to_string_with_expected_type(child_id, value_type)
				call_expr:   '&p->a${field_idx}'
			}
		}
		if g.spawn_arg_expr_is_pointer_value(arg_id) {
			return SpawnPackedArg{
				field_ct:    expected_ct
				assign_expr: g.spawn_pointer_arg_to_string(arg_id, expected)
				call_expr:   'p->a${field_idx}'
			}
		}
		if g.expr_is_addressable(arg_id) {
			expr := g.expr_to_string(arg_id)
			return SpawnPackedArg{
				field_ct:    expected_ct
				assign_expr: '&${expr}'
				call_expr:   'p->a${field_idx}'
			}
		}
		value_type := types.unwrap_pointer(expected)
		return SpawnPackedArg{
			field_ct:    g.tc.c_type(value_type)
			assign_expr: g.expr_to_string_with_expected_type(arg_id, value_type)
			call_expr:   '&p->a${field_idx}'
		}
	}
	assign_expr := g.expr_to_string_with_expected_type(arg_id, expected)
	if storage_expr := shared_storage_from_payload_value_expr(assign_expr) {
		wrapper_ct := g.shared_spawn_wrapper_c_type(expected)
		return SpawnPackedArg{
			field_ct:    wrapper_ct
			assign_expr: storage_expr
			call_expr:   'p->a${field_idx}'
		}
	}
	return SpawnPackedArg{
		field_ct:    expected_ct
		assign_expr: assign_expr
		call_expr:   'p->a${field_idx}'
	}
}

// spawn_pointer_arg_to_string preserves the caller's slot for mutable pointer arguments.
fn (mut g FlatGen) spawn_pointer_arg_to_string(arg_id flat.NodeId, expected types.Type) string {
	orig := g.sb
	orig_line_start := g.line_start
	g.sb = strings.new_builder(64)
	g.line_start = false
	if !g.gen_mut_pointer_slot_arg(arg_id, g.a.nodes[int(arg_id)], expected) {
		g.gen_expr(arg_id)
	}
	result := g.sb.str()
	g.sb = orig
	g.line_start = orig_line_start
	return result
}

fn shared_storage_from_payload_value_expr(expr string) ?string {
	clean := expr.trim_space()
	if !clean.starts_with('*') || !clean.ends_with('->val') {
		return none
	}
	storage := clean[1..clean.len - 5].trim_space()
	if storage.len == 0 || storage.contains(' ') || storage.contains('(') || storage.contains(')') {
		return none
	}
	return storage
}

fn (mut g FlatGen) gen_shared_array_push_arg(marker string, target_id flat.NodeId, arg_id flat.NodeId) bool {
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return false
	}
	mut qualified := u32(0)
	mut wrapper := ''
	if marker.starts_with('shared_array_push:') {
		inner := marker['shared_array_push:'.len..].trim_space()
		if inner.len == 0 {
			return false
		}
		qualified = g.shared_qualify_type_text(flat.source_type_id(inner), g.tc.cur_module)
		wrapper = g.shared_wrapper_c_name(qualified)
	} else {
		info := g.shared_array_info_for_expr(target_id) or { return false }
		qualified = info.inner
		wrapper = info.wrapper
	}
	mut value_id := arg_id
	arg := g.a.nodes[int(arg_id)]
	if arg.kind == .prefix && arg.op == .amp && arg.children_count > 0 {
		value_id = g.a.child(&arg, 0)
	}
	value_type := g.tc.parse_type(qualified)
	g.write('&(${wrapper}*[]){(${wrapper}*)__dup${wrapper}(&(${wrapper}){.mtx = {0}, .val = ')
	g.gen_expr_with_expected_type(value_id, value_type)
	g.write('}, sizeof(${wrapper}))}')
	return true
}

fn (g &FlatGen) shared_lowered_spawn_arg_storage_c_expr(arg_id flat.NodeId) ?string {
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return none
	}
	arg := g.a.nodes[int(arg_id)]
	if arg.kind == .paren && arg.children_count > 0 {
		return g.shared_lowered_spawn_arg_storage_c_expr(g.a.child(&arg, 0))
	}
	if arg.kind == .prefix && arg.value == 'shared' && arg.children_count > 0 {
		return g.shared_local_arg_c_expr(g.a.child(&arg, 0))
	}
	if arg.kind == .prefix && arg.op == .mul && arg.children_count > 0 {
		return g.shared_payload_deref_storage_c_expr(g.a.child(&arg, 0))
	}
	return none
}

fn (g &FlatGen) spawn_shared_value_arg_storage(arg_id flat.NodeId) ?string {
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(arg_id)]
	if node.kind == .paren && node.children_count > 0 {
		return g.spawn_shared_value_arg_storage(g.a.child(&node, 0))
	}
	if node.kind == .selector {
		return g.spawn_shared_value_selector_storage(node)
	}
	if node.kind != .prefix || node.op != .mul || node.children_count == 0 {
		return none
	}
	child_id := g.a.child(&node, 0)
	if int(child_id) < 0 || int(child_id) >= g.a.nodes.len {
		return none
	}
	child := g.a.nodes[int(child_id)]
	if child.kind == .prefix && (child.value == 'shared' || child.value.starts_with('shared:'))
		&& child.children_count > 0 {
		return g.shared_local_arg_c_expr(child_id)
	}
	return g.spawn_shared_value_selector_storage(child)
}

fn (g &FlatGen) spawn_shared_value_selector_storage(child flat.Node) ?string {
	if child.kind != .selector || child.value != 'val' || child.children_count == 0 {
		return none
	}
	base_id := g.a.child(&child, 0)
	if int(base_id) < 0 || int(base_id) >= g.a.nodes.len {
		return none
	}
	base := g.a.nodes[int(base_id)]
	if base.kind != .ident || !g.local_ident_is_shared_wrapper(base.value) {
		return none
	}
	return g.shared_storage_ident_c_name(base.value)
}

fn (g &FlatGen) local_ident_is_shared_wrapper(name string) bool {
	if name.len == 0 {
		return false
	}
	owner := g.local_storage_owner(name) or { return false }
	if g.binding_storage_is_shared(name, owner) {
		return true
	}
	if type_id := g.local_c_type_by_owner.type_id(owner.storage_key()) {
		return flat.source_type_capture(type_id, flat.source_type_id('__shared__'), 0) != none
			&& flat.source_type_query(type_id).has(.c_pointer_suffix)
	}
	return false
}

// spawn_stack_address_value finds `&local` (also through parentheses) when local is a value
// binding. The spawned wrapper must own a copy in its heap argument block; storing the stack
// address itself lets loop iterations reuse the slot before the thread reads it.
fn (g &FlatGen) spawn_stack_address_value(id flat.NodeId) ?flat.NodeId {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.node(id)
	if node.kind == .paren && node.children_count > 0 {
		return g.spawn_stack_address_value(g.a.child(node, 0))
	}
	if node.kind != .prefix || node.op != .amp || node.children_count == 0 {
		return none
	}
	child_id := g.a.child(node, 0)
	child := g.a.node(child_id)
	if child.kind != .ident || node.is_mut || child.is_mut {
		return none
	}
	local_type := g.local_ident_type(child.value) or { return none }
	if local_type is types.Pointer {
		return none
	}
	return child_id
}

fn spawn_packed_args_signature(args []SpawnPackedArg) string {
	mut parts := []string{}
	for i, arg in args {
		parts << '${i}:${arg.field_ct}:${arg.call_expr}'
	}
	return parts.join('|')
}

fn spawn_closure_capture_signature(captures []SpawnClosureCapture) string {
	mut parts := []string{}
	for i, capture in captures {
		copy_mode := if capture.copy_array { 'array' } else { 'value' }
		parts << '${i}:${capture.global_cname}:${capture.field_ct}:${copy_mode}'
	}
	return parts.join('|')
}

fn spawn_closure_capture_name_suffix(captures []SpawnClosureCapture) string {
	mut parts := []string{}
	for i, capture in captures {
		copy_mode := if capture.copy_array { 'array' } else { 'value' }
		parts << '${i}_${capture.global_cname}_${copy_mode}'
	}
	return parts.join('_')
}

fn spawn_packed_args_are_direct(args []SpawnPackedArg) bool {
	for i, arg in args {
		if arg.call_expr != 'p->a${i}' {
			return false
		}
	}
	return true
}

fn spawn_packed_args_name_suffix(args []SpawnPackedArg) string {
	mut parts := []string{}
	for i, arg in args {
		field := arg.field_ct.replace('*', 'ptr').replace(' ', '_')
		mode := if arg.call_expr == 'p->a${i}' { 'value' } else { 'addr' }
		parts << '${field}_${mode}'
	}
	return parts.join('_')
}

fn spawn_c_type_is_pointer(ct string) bool {
	return trimmed_space(ct).ends_with('*')
}

fn (mut g FlatGen) shared_param_c_type(raw_typ_id u32) ?string {
	inner := shared_inner_type_text(raw_typ_id) or { return none }
	qualified := g.shared_qualify_type_text(inner, g.tc.cur_module)
	return '${g.shared_wrapper_c_name(qualified)}*'
}

fn (g &FlatGen) spawn_arg_expr_is_pointer_value(arg_id flat.NodeId) bool {
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(arg_id)]
	if node.kind == .prefix && node.op == .amp {
		if node.children_count == 0 {
			return false
		}
		return g.expr_is_addressable(g.a.child(&node, 0))
	}
	if node.kind == .ident {
		if typ := g.current_param_type(node.value) {
			return typ is types.Pointer
		}
	}
	if node.kind == .call {
		if fname := g.resolved_call_name(arg_id) {
			ret_type := g.tc.fn_ret_types[fname] or { return false }
			return ret_type is types.Pointer
		}
		return false
	}
	return g.tc.resolve_type(arg_id) is types.Pointer
}

fn (g &FlatGen) spawn_materialized_pointer_rvalue_arg(arg_node flat.Node) ?flat.NodeId {
	if arg_node.kind != .prefix || arg_node.op != .amp || arg_node.children_count == 0 {
		return none
	}
	child_id := g.a.child(&arg_node, 0)
	if int(child_id) < 0 || int(child_id) >= g.a.nodes.len {
		return none
	}
	child := g.a.nodes[int(child_id)]
	if child.kind == .ident && child.value.starts_with('__ptr_arg_') {
		return child_id
	}
	return none
}

fn (mut g FlatGen) gen_thread_wait_call(fn_node &flat.Node) bool {
	if fn_node.value != 'wait' || fn_node.children_count == 0 {
		return false
	}
	base_id := g.a.child(fn_node, 0)
	base_type0 := g.usable_expr_type(base_id)
	base_type := if base_type0 is types.Unknown || base_type0 is types.Void {
		g.tc.resolve_type(base_id)
	} else {
		*base_type0
	}
	clean_type := types.unwrap_pointer(base_type)
	if clean_type !is types.Struct {
		return false
	}
	thread_struct := clean_type as types.Struct
	thread_name := flat.source_type_syntax(thread_struct.source_type_id()).trimmed()
	mut ret_name := u32(0)
	if thread_name == flat.source_type_id('thread') || flat.source_type_query(thread_name).has(.thread_suffix) {
		ret_name = 0
	} else if flat.source_type_shape(thread_name).has(.thread_type) {
		ret_name = flat.source_type_syntax(flat.source_type_syntax(thread_name).raw_base()).trimmed()
	} else {
		return false
	}
	g.needs_thread_runtime = true
	tmp := g.tmp_count
	g.tmp_count++
	thread_tmp_name := '__twthread${tmp}'
	res_name := '__twres${tmp}'
	g.write('({ __v_thread ${thread_tmp_name} = ')
	g.gen_expr(base_id)
	g.write('; if (!${thread_tmp_name}.handle) v_panic(_S("unable to join thread")); void* ${res_name} = __v_thread_join(${thread_tmp_name}); ')
	if ret_name == 0 {
		g.write('if (${res_name}) __v_thread_free(${res_name}); })')
		return true
	}
	ret_type := g.tc.parse_type(ret_name)
	ret_ct := g.fn_return_type_name(ret_type)
	val_name := '__twval${tmp}'
	g.write('${ret_ct} ${val_name}; if (${res_name}) { ${val_name} = *((${ret_ct}*)${res_name}); __v_thread_free(${res_name}); } else { memset(&${val_name}, 0, sizeof(${val_name})); } ${val_name}; })')
	if unalias_type(ret_type) is types.ArrayFixed {
		// The thread stores a fixed array in its return wrapper; like a direct call
		// to the function, `wait()` yields the array itself.
		g.write('.ret_arr')
	}
	return true
}

fn (g &FlatGen) resolved_method_name_for_spawn(clean_type &types.Type, method string) string {
	type_name_id := clean_type.source_type_id()
	type_name := flat.source_type_name(type_name_id)
	method_name := '${type_name}.${method}'
	if method_name in g.tc.fn_param_types {
		return method_name
	}
	for registry_alias_id, target_id in g.tc.type_aliases.ids {
		if target_id == type_name_id {
			alias := flat.source_type_name(registry_alias_id)
			alias_method := '${alias}.${method}'
			if alias_method in g.tc.fn_param_types {
				return alias_method
			}
		}
	}
	return ''
}

fn (g &FlatGen) print_fn_selector_matches(c_name string, module_name string, source_name string) bool {
	if c_name in g.print_fn_names {
		return true
	}
	if module_name in ['', 'main'] && 'main__${source_name}' in g.print_fn_names {
		return true
	}
	return false
}

// gen_fn_in_module emits fn in module output for c.
fn (mut g FlatGen) gen_fn_in_module(node_id flat.NodeId, node flat.Node, module_name string, prelude FnPreludePlan) {
	g.tc.cur_module = module_name
	g.cur_fn_name = node.value
	g.cur_fn_source_file = if source_file := g.a.source_files[node.pos.id] {
		source_file.name
	} else {
		g.tc.cur_file
	}
	g.cur_fn_assert_continues = g.tc.declaration_has_attribute(node_id, 'assert_continues')
	g.cur_fn_manualfree = node.skip_ownership_drops()
		|| g.tc.declaration_has_attribute(node_id, 'manualfree')
		|| g.tc.ownership_fn_keeps_value_semantics(node)
	g.begin_usable_expr_type_memo()
	g.known_expr_type_id = -1
	g.ownership_return_index = 0
	g.ownership_seen_return_sources.clear()
	g.ownership_propagation_index = 0
	g.ownership_loop_control_index = 0
	g.ownership_loop_iteration_index = 0
	g.ownership_scope_index = 0
	g.comptime_for_iteration_depth = 0
	g.cur_return_drops.clear()
	g.loop_depth = 0
	g.loop_label_depths.clear()
	g.map_loop_copyback_guards.clear()
	g.emitted_loop_break_labels.clear()
	g.goto_label_c_names.clear()
	g.goto_label_count = 0
	mut prelude_scan := g.fn_prelude_scan(node, prelude)
	g.goto_label_lock_scopes = prelude_scan.goto_label_lock_scopes.move()
	g.cur_c_fn_calls = prelude_scan.c_fn_calls.move()
	g.pending_loop_label = ''
	g.ierror_stack_pointer_aliases.clear()
	g.ierror_owned_pointer_by_owner.clear()
	g.local_pointer_storage_by_owner.clear()
	g.local_c_type_by_owner.clear()
	g.local_pointer_alias_by_owner.clear()
	g.local_pointer_alias_mut_param.clear()
	g.local_indirect_value_by_owner.clear()
	g.local_implicit_deref_by_owner.clear()
	g.local_shared_storage_by_owner.clear()
	g.shadowed_global_locals.clear()
	g.owned_interp_part_temps.clear()
	g.local_fn_value_c_name_by_owner.clear()
	g.defers.clear()
	g.defer_err_owners.clear()
	g.renamed_err_by_owner.clear()
	g.or_err_owners.clear()
	g.scope_defer_starts.clear()
	g.push_scope()
	g.fn_defers.clear()
	g.fn_defer_counts.clear()
	g.defer_capture_names.clear()
	g.defer_capture_types.clear()
	g.set_cur_fn_ret(cgen_void_type)
	g.cur_param_names.clear()
	g.cur_param_type_values.clear()
	g.cur_param_types.clear()
	g.cur_param_name_bits = 0
	g.cur_concrete_optional_params.clear()
	g.cur_mut_params.clear()
	g.cur_mut_param_name_bits = 0
	g.cur_first_mut_param_name = ''
	g.cur_mut_pointer_params.clear()
	g.cur_explicit_mut_pointer_params.clear()
	g.cur_mut_param_owners.clear()
	typed_params := g.fn_node_param_types(node, module_name)
	concrete_optional_params := g.is_specialized_generic_fn_node(node)
	mut param_idx := 0
	for i in 0 .. node.children_count {
		param_id := g.a.child(&node, i)
		p := g.a.node(param_id)
		if p.kind == .param {
			decl_param_type := g.canonical_import_alias_type_in_file(p.typ, g.node_source_file(p))
			param_type := if p.is_mut && p.op == .amp && param_idx < typed_params.len {
				g.fn_node_effective_param_type(p, typed_params[param_idx])
			} else if shared_alias_ptr := g.shared_alias_pointer_type_from_text(p.typ) {
				shared_alias_ptr
			} else if !concrete_optional_params && p.typ != 0
				&& !decl_annotation_is_unusable(decl_param_type, p.typ) {
				decl_param_type
			} else if param_idx < typed_params.len {
				typed_params[param_idx]
			} else {
				decl_param_type
			}
			param_idx++
			if p.value.len > 0 {
				g.cur_param_names << p.value
				parameter := g.tc.intern_type_reference(param_type)
				g.cur_param_type_values << parameter
				g.cur_param_types[p.value] = parameter
				g.cur_param_name_bits |= current_param_name_bit(p.value)
				param_name_id := p.name_id()
				owner := g.tc.cur_scope.insert_with_owner_id(param_name_id, p.value, param_type)
				if indirect_value_parameter(param_type) {
					g.declare_local_implicit_deref(owner, true)
				}
				if shared_ct := g.shared_param_c_type(p.typ) {
					g.declare_local_c_type(owner, shared_ct)
					g.declare_local_pointer_storage(owner, true)
					g.declare_local_shared_storage(owner, true)
				}
				if p.is_mut {
					g.cur_mut_params[p.value] = true
					g.cur_mut_param_name_bits |= current_param_name_bit(p.value)
					builtin_pointer_value := mut_param_has_builtin_pointer_value(p)
					if p.op == .amp || builtin_pointer_value {
						g.cur_mut_pointer_params[p.value] = true
						if builtin_pointer_value || decl_param_type is types.Pointer {
							g.cur_explicit_mut_pointer_params[p.value] = true
						}
					}
					g.cur_mut_param_owners[p.value] = owner
					// A later parameter of the same name replaces the binding, as in the map.
					if g.cur_first_mut_param_name.len == 0 || g.cur_first_mut_param_name == p.value {
						g.cur_first_mut_param_name = p.value
						g.cur_first_mut_param_id = param_name_id
						g.cur_first_mut_param_owner = owner
					}
				}
				if concrete_optional_params && type_is_optional_result(param_type) {
					g.cur_concrete_optional_params[p.value] = true
				}
			}
		}
	}
	g.insert_cur_implicit_veb_ctx_param(node)
	g.prepare_function_defers(prelude_scan.defer_ids)
	if 'err' in g.defer_capture_types {
		mut visible_err := flat.empty_node
		for i in 0 .. node.children_count {
			visible_err = g.collect_fn_defer_err_decls(g.a.child(&node, i), visible_err)
		}
	}
	is_entry_main := is_main_fn_in_main_module(module_name, node.value) && g.test_files.len == 0
		&& !g.suppress_main
	generated_fn_name := g.fn_c_name_in_module(module_name, node.value)
	should_print_fn := g.print_fn_selector_matches(generated_fn_name, module_name, node.value)
		|| (is_entry_main && 'main' in g.print_fn_names)
	fn_start_pos := g.sb.len
	mut is_direct_no_main_export := false
	// Whether this declarator actually received the naked C attribute below --
	// never true for entry main, which does not go through fn_decl_naked_prefix
	// at all. Read back from what was written rather than re-deriving it from
	// the node's own attribute list: a specialized generic instantiation's
	// node_id has no entry in the checker's declaration_attributes map (only
	// its original, unspecialized declaration does), but fn_decl_naked_prefix
	// already resolves that through fn_decl_attributes's source-position
	// fallback -- reusing its result keeps this check exactly as accurate.
	mut is_naked_fn := false
	object_export_linkage := g.begin_object_export_linkage(generated_fn_name)
	g.write_fn_line_directive(node)
	if is_entry_main {
		force_main_console := g.tc.declaration_has_attribute(node_id, 'console')
		g.writeln(g.c_main_declaration(force_main_console))
		if g.has_builtins {
			g.writeln('\tg_main_argc = argc;')
			g.writeln('\tg_main_argv = argv;')
		}
		g.gen_compiler_vexe_env_setup()
		g.gen_coverage_registration()
		if g.needs_no_main_runtime_init_caller() {
			// Share the guard with native callers when this main is linked from
			// an object, so an exported callback cannot initialize globals twice.
			g.writeln('\t_vno_main_init_caller();')
		} else {
			g.gen_trace_startup()
			g.gen_profile_startup_enable()
			if g.runtime_init_is_needed() {
				g.gen_vinit_call('argc', 'argv')
			}
			g.gen_profile_registration()
			g.gen_executable_cleanup_registration()
		}
		g.gen_live_initialization()
	} else {
		ret_type := g.fn_node_return_type(node, module_name)
		g.set_cur_fn_ret(ret_type)
		g.write(g.fn_decl_inlining_prefix(node_id))
		if export_name := g.export_fn_name_in_module(module_name, node.value) {
			if export_name == generated_fn_name {
				g.write(g.exported_symbol_attribute())
				// Natural-name application exports have no wrapper to run the
				// guarded initializer, so insert it into their bodies instead.
				is_direct_no_main_export = g.export_needs_no_main_runtime_init(module_name)
			}
		}
		g.write(g.fn_decl_noreturn_prefix(node_id))
		naked_prefix := g.fn_decl_naked_prefix(node_id)
		is_naked_fn = naked_prefix.len > 0
		g.cur_fn_is_naked = is_naked_fn
		g.write(naked_prefix)
		g.write(g.fn_decl_c_attribute(node_id))
		g.write(g.fn_return_type_name(ret_type))
		g.write(' ')
		g.write(g.fn_node_callconv_prefix(node))
		if g.is_live_function(node_id, module_name) {
			if 'sharedlive' in g.compile_defines { g.write(g.exported_symbol_attribute()) }
			g.write(if 'livemain' in g.compile_defines { 'no_impl_' } else { 'impl_live_' })
			g.write(generated_fn_name)
		} else {
			g.write_macro_safe_v_function_name(generated_fn_name)
		}
		g.write('(')
		g.write_fn_node_params(node)
		g.writeln(') {')
	}
	// All generated temporary identifiers are function-local. Reset immediately
	// before emitting the body so lookup/preparation work cannot affect spelling.
	g.tmp_count = 0
	g.indent++
	// Naked bodies may contain only the user's assembly, never a generated call.
	if is_direct_no_main_export && !is_naked_fn {
		g.writeln('_vno_main_init_caller();')
	}
	// The entry counter must be the first thing in the body: a function whose
	// statements are all covered still needs its own point, and one with none
	// at all would otherwise never appear in the report. A `@[_naked]` body is
	// the one exception: nothing may run before the user's hand-written code, so
	// such a function is not instrumented at all.
	if !is_naked_fn {
		g.write_coverage_function_entry(node, generated_fn_name)
	}
	if g.is_current_option_test_fn() {
		// Consume the harness entry marker. Recursive and other nested calls
		// have their own activation and must return an Option as usual.
		g.writeln('int __v_test_option_propagation_active = __v_test_option_propagation_pending;')
		g.writeln('__v_test_option_propagation_pending = 0; (void)__v_test_option_propagation_active;')
	}
	g.gen_panic_owner_decl(g.uses_recover && g.node_defers(node_id))
	g.gen_function_defer_prelude()
	// A `@[_naked]` body has no compiler-generated frame for its own `ret` to
	// unwind through, so nothing may run before the user's hand-written code:
	// entry tracing's call, and profiling's timer read and two `double` locals,
	// both write to stack slots relative to a frame that does not exist yet.
	// `gen_profile_fn_begin` is called regardless of `is_naked_fn` -- it is the
	// only place that resets `profile_fn_active`/`profile_fn_restore_enabled`,
	// and those must not keep leaking a PRECEDING function's profiled state
	// into a later naked function's explicit `return` (handled independently
	// by `gen_return_cleanup` in stmt.v, via `gen_profile_fn_exit`).
	// Query instrumentation-only attributes only when the mode is enabled. Keep the
	// begin call for excluded functions too: it resets the previous body's state.
	mut profile_inline := false
	mut skip_profile := is_naked_fn
	mut skip_trace := is_naked_fn
	if g.profile_file.len > 0 || g.is_trace_calls {
		// Specializations inherit the original declaration's attributes through
		// fn_decl_attributes, just as inline/naked C declarators do.
		for raw_attr in g.fn_decl_attributes(node_id) {
			match cgen_attr_name_view(raw_attr) {
				'inline' { profile_inline = true }
				'no_profile' { skip_profile = true }
				'no_trace' { skip_trace = true }
				else {}
			}
		}
	}
	if !skip_trace {
		g.gen_trace_fn_begin(node, module_name)
	}
	g.gen_profile_fn_begin(generated_fn_name, module_name, node.value, profile_inline,
		skip_profile)

	fn_drops := g.tc.ownership_drop_entries_at_fn_exit(ownership_cleanup_fn_name(module_name, node.value), g.cur_fn_source_file)
	for i in 0 .. node.children_count {
		id := g.a.child(&node, i)
		child := g.a.node(id)
		if child.kind != .param {
			g.tc.cur_module = module_name
			g.gen_node(id)
			if child.kind == .defer_stmt && !is_entry_main && fn_drops.len == 0
				&& g.can_share_return_defers(node, i) {
				g.shared_defer_depth = g.defers.len
				if g.cur_fn_ret !is types.Void {
					g.shared_defer_tmp = g.tmp_name()
					g.writeln('${g.return_c_type()} ${g.shared_defer_tmp};')
				}
			}
		}
	}
	g.cur_fn_is_naked = false
	// Keep later locals alive until the deferred blocks finish.
	g.shared_defer_depth = 0
	if g.shared_defer_used {
		g.writeln('__v_defer_return: ;')
		g.gen_return_cleanup_with_result(g.shared_defer_tmp)
		if g.shared_defer_tmp != '' {
			g.writeln('return ${g.shared_defer_tmp};')
		}
		g.shared_defer_used = false
	} else {
		g.gen_all_defers()
		if !is_naked_fn {
			g.gen_profile_fn_exit()
		}
	}
	g.shared_defer_tmp = ''
	g.gen_ownership_drops(fn_drops)
	if is_entry_main {
		g.writeln('return 0;')
	} else if g.cur_fn_ret_is_optional {
		ct := g.optional_type_name(g.cur_fn_ret)
		g.writeln('return (${ct}){.ok = true};')
	}
	g.indent--
	g.writeln('}')
	g.writeln('')
	g.end_fn_line_directives()
	if g.is_live_function(node_id, module_name) {
		g.gen_live_wrapper(node, module_name, generated_fn_name)
	}
	if should_print_fn {
		println(g.sb.after(fn_start_pos))
	}
	if !is_entry_main && !g.object_file_mode {
		g.gen_export_wrapper_for_fn(node, module_name)
	}
	g.end_object_export_linkage(object_export_linkage)
	g.loop_depth = 0
	g.pending_loop_label = ''
	g.pop_scope()
	g.end_usable_expr_type_memo()
}

fn (mut g FlatGen) gen_export_wrapper_for_fn(node flat.Node, module_name string) {
	export_name := g.export_fn_name_in_module(module_name, node.value) or { return }
	canonical_name := g.fn_c_name_in_module(module_name, node.value)
	if export_name == canonical_name {
		return
	}
	ret_type := g.fn_node_return_type(node, module_name)
	ret_ct := g.export_wrapper_return_c_type(node, module_name, ret_type)
	g.write(g.exported_symbol_attribute())
	g.write(ret_ct)
	g.write(' ')
	g.write(g.fn_node_callconv_prefix(node))
	g.write_macro_safe_v_function_name(export_name)
	g.write('(')
	g.write_export_wrapper_params(node, module_name)
	g.writeln(') {')
	g.indent++
	args := g.export_wrapper_call_args(node, module_name)
	call_name := if canonical_name in g.main_export_owners {
		'(${canonical_name})'
	} else {
		canonical_name
	}
	call := '${call_name}(${args.join(', ')})'
	if g.export_needs_no_main_runtime_init(module_name) {
		g.writeln('_vno_main_init_caller();')
	}
	if ret_type is types.Void {
		g.writeln('${call};')
	} else {
		g.writeln('return ${call};')
	}
	g.indent--
	g.writeln('}')
	g.writeln('')
}

fn (mut g FlatGen) emit_object_file_export_wrappers() {
	mut emitted := map[string]bool{}
	for item in g.ensure_fn_gen_items() {
		node := g.a.nodes[int(item.node_id)]
		if export_name := g.export_fn_name_in_module(item.module, node.value) {
			canonical_name := g.fn_c_name_in_module(item.module, node.value)
			if export_name != canonical_name && !emitted[export_name] {
				emitted[export_name] = true
				g.tc.cur_file = item.file
				g.tc.cur_module = item.module
				ret_type := g.fn_node_return_type(node, item.module)
				g.write(g.exported_symbol_attribute())
				g.write(g.export_wrapper_return_c_type(node, item.module, ret_type))
				g.write(' ')
				g.write(g.fn_node_callconv_prefix(node))
				g.write_macro_safe_v_function_name(export_name)
				g.write('(')
				g.write_export_wrapper_params(node, item.module)
				g.writeln(') {')
				g.indent++
				if g.export_needs_no_main_runtime_init(item.module) {
					g.writeln('_vno_main_init_caller();')
				}
				call := '${canonical_name}(${g.export_wrapper_call_args(node, item.module).join(', ')})'
				if ret_type is types.Void {
					g.writeln('${call};')
				} else {
					g.writeln('return ${call};')
				}
				g.indent--
				g.writeln('}')
				g.writeln('')
			}
		}
		if item.module !in ['', 'main'] || item.file !in g.cache_program_files || node.op != .arrow
			|| node.value == 'main' || node.value.contains('.') {
			continue
		}
		export_name := g.cname('main.${node.value}')
		// A main function behind an export wrapper already has this internal name.
		if emitted[export_name] || export_name == item.c_name {
			continue
		}
		emitted[export_name] = true
		g.tc.cur_file = item.file
		g.tc.cur_module = item.module
		ret_type := g.fn_node_return_type(node, item.module)
		g.write(g.fn_return_type_name(ret_type))
		g.write(' ')
		g.write(g.fn_node_callconv_prefix(node))
		g.write_macro_safe_v_function_name(export_name)
		g.write('(')
		g.write_fn_node_params(node)
		g.writeln(') {')
		g.indent++
		call_name := if item.c_name in g.main_export_owners {
			'(${item.c_name})'
		} else {
			item.c_name
		}
		call := '${call_name}(${g.export_wrapper_arg_names(node).join(', ')})'
		if ret_type is types.Void {
			g.writeln('${call};')
		} else {
			g.writeln('return ${call};')
		}
		g.indent--
		g.writeln('}')
		g.writeln('')
	}
}

// Parenthesized C function names are immune to function-like SDK macros.
// Keep symbol lookup keys unchanged and apply this only when writing V symbols;
// explicit C calls must retain the SDK's macro semantics.
@[inline]
fn (mut g FlatGen) write_macro_safe_v_function_name(name string) {
	if g.main_export_owners.len > 0 && name in g.main_export_owners {
		g.write('(')
		g.write(name)
		g.write(')')
	} else {
		g.write(name)
	}
}

// Object output keeps implementation functions private with a Clang pragma.
// A natural export is its public C definition, so both its first declaration
// and body must be outside that scope, just like separately emitted wrappers.
fn (mut g FlatGen) begin_object_export_linkage(name string) bool {
	if !g.object_file_mode || g.main_export_owners.len == 0 || name !in g.main_export_owners {
		return false
	}
	g.writeln('#if defined(__clang__)')
	g.writeln('#pragma clang attribute pop')
	g.writeln('#endif')
	return true
}

fn (mut g FlatGen) end_object_export_linkage(suspended bool) {
	if !suspended { return }
	g.writeln('#if defined(__clang__)')
	g.writeln('#pragma clang attribute push(__attribute__((internal_linkage)), apply_to = function)')
	g.writeln('#endif')
}

fn (g &FlatGen) exported_symbol_attribute() string {
	if !g.is_shared {
		return ''
	}
	// Windows DLL exports use the PE attribute. The MinGW link still
	// auto-exports its other symbols through the driver's linker flags.
	if g.ccompiler == 'msvc' || g.target.os == 'windows' {
		return '__declspec(dllexport) '
	}
	return '__attribute__((visibility("default"))) '
}

fn (mut g FlatGen) export_wrapper_arg_names(node flat.Node) []string {
	mut args := []string{}
	needs_implicit_ctx := g.fn_needs_implicit_veb_ctx(node)
	insert_implicit_ctx_after_first := needs_implicit_ctx && g.fn_has_receiver_param(node)
	mut written := 0
	mut implicit_ctx_written := false
	for i in 0 .. node.children_count {
		param_id := g.a.child(&node, i)
		p := g.a.node(param_id)
		if p.kind != .param {
			continue
		}
		param_name := if p.value == '_' {
			'_${written}'
		} else {
			g.current_param_use_cname(p.value)
		}
		args << param_name
		written++
		if insert_implicit_ctx_after_first && !implicit_ctx_written {
			args << 'ctx'
			written++
			implicit_ctx_written = true
		}
	}
	if needs_implicit_ctx && !implicit_ctx_written {
		args << 'ctx'
	}
	return args
}

// C prototypes can qualify pointer targets through const_ parameters, while
// V pointer parameters have no equivalent qualifier. Adapt that declared ABI
// explicitly when forwarding into the V implementation; keep the public C type.
fn (mut g FlatGen) export_wrapper_call_args(node flat.Node, module_name string) []string {
	mut args := g.export_wrapper_arg_names(node)
	abi_decl := g.export_fn_c_abi_decl(module_name, node.value) or {
		g.export_fn_c_abi_decl_of_other_module(module_name, node.value) or { return args }
	}
	mut parameters := []types.Type{}
	mut parameters_ready := false
	mut index := 0
	for i in 0 .. abi_decl.children_count {
		param := g.a.child_node(&abi_decl, i)
		if param.kind != .param { continue }
		if index >= args.len { break }
		if !param.value.starts_with('const_') {
			index++
			continue
		}
		raw_type_id := if param.typ != 0 { param.typ } else { param.source_value_id() }
		raw_type := flat.source_type_name(raw_type_id)
		abi_type := g.tc.parse_type(raw_type_id)
		if c_extern_param_needs_const_prefix(param.value, raw_type, abi_type) {
			// Ordinary exports need no extra parameter array or signature lookup.
			if !parameters_ready {
				typed := g.fn_node_param_types(node, module_name)
				mut effective := []types.Type{cap: typed.len}
				mut parameter := 0
				for j in 0 .. node.children_count {
					value_param := g.a.child_node(&node, j)
					if value_param.kind != .param { continue }
					if parameter >= typed.len { break }
					effective << g.fn_node_effective_param_type(value_param, typed[parameter])
					parameter++
				}
				parameters = g.fn_param_types_with_implicit_veb_ctx(node, effective)
				parameters_ready = true
			}
			if index < parameters.len && unalias_type(parameters[index]) is types.Pointer {
				ct := g.tc.c_type(parameters[index])
				abi_ct := g.c_extern_interop_type_name(abi_type) or {
					g.c_extern_param_c_type(abi_type)
				}
				// A V voidptr also accepts typed object pointers, as in the
				// bare strlen wrapper. Keep mismatched typed pointees visible
				// to the C compiler, such as C int* versus V i64*.
				if ct == abi_ct || (ct == 'void*' && abi_ct.ends_with('*')) {
					args[index] = '(${ct})${args[index]}'
				}
			}
		}
		index++
	}
	return args
}

fn (mut g FlatGen) export_wrapper_return_c_type(node flat.Node, module_name string, fallback types.Type) string {
	if abi_decl := g.export_fn_c_abi_decl(module_name, node.value) {
		return g.export_c_abi_return_type_name(g.parse_node_type(&abi_decl))
	}
	if key := g.export_fn_c_abi_key(module_name, node.value) {
		if abi_type := g.tc.c_fn_module_ret_types[key] {
			return g.export_c_abi_return_type_name(abi_type)
		}
	}
	return g.export_c_abi_return_type_name(fallback)
}

// export_c_abi_return_type_name spells the return type of an export wrapper. The
// platform `int` stays C `int`, but C cannot return an array, so a fixed array
// keeps the `_v_ret_` struct that the wrapped V function itself returns.
fn (mut g FlatGen) export_c_abi_return_type_name(t types.Type) string {
	if _ := array_fixed_type(t) {
		return g.fn_return_type_name(t)
	}
	return g.c_extern_interop_type_name(t) or { g.fn_return_type_name(t) }
}

fn (mut g FlatGen) write_export_wrapper_params(node flat.Node, module_name string) {
	if abi_decl := g.export_fn_c_abi_decl(module_name, node.value) {
		g.write_export_wrapper_c_abi_params(node, abi_decl)
		return
	}
	key := g.export_fn_c_abi_key(module_name, node.value) or {
		g.write_export_wrapper_v_c_abi_params(node, module_name)
		return
	}
	params := g.tc.c_fn_module_param_types[key] or {
		g.write_export_wrapper_v_c_abi_params(node, module_name)
		return
	}
	is_variadic := g.tc.c_fn_module_variadic[key] or { false }
	if params.len == 0 && !is_variadic {
		g.write('void')
		return
	}
	names := g.export_wrapper_arg_names(node)
	mut declared := []flat.Node{cap: params.len}
	if abi_decl := g.export_fn_c_abi_decl_of_other_module(module_name, node.value) {
		for i in 0 .. abi_decl.children_count {
			child := g.a.child_node(&abi_decl, i)
			if child.kind == .param {
				declared << *child
			}
		}
	}
	for i, param in params {
		raw_type_id := if i >= declared.len {
			u32(0)
		} else if declared[i].typ != 0 {
			declared[i].typ
		} else {
			declared[i].source_value_id()
		}
		mut value_type := types.Type(*unalias_type(param))
		if raw_type_id != 0 {
			// The prototype comes from this declaration, `param` from the module's last one.
			declared_type := g.tc.parse_resolution_type(raw_type_id)
			if declared_type is types.Primitive {
				value_type = declared_type
			}
		}
		mut ct := g.tc.c_type(param)
		if value_type is types.Primitive {
			// An `int` value converts between C `int` and V's `int`. What a pointer or a
			// callback refers to does not, so the C compiler still reports those.
			ct = g.c_extern_interop_type_name(value_type) or { g.tc.c_type(value_type) }
		}
		if ct.starts_with('fn_ptr:') {
			ct = g.resolve_fn_ptr_type(ct)
		}
		if raw_type_id != 0 {
			if c_extern_param_needs_const_prefix(declared[i].value, flat.source_type_name(raw_type_id), param) {
				ct = 'const ${ct}'
			}
		}
		g.write(ct)
		g.write(' ')
		if i < names.len {
			g.write(names[i])
		} else {
			g.write('_${i}')
		}
		if i + 1 < params.len || is_variadic {
			g.write(', ')
		}
	}
	if is_variadic {
		g.write('...')
	}
}

fn (mut g FlatGen) write_export_wrapper_v_c_abi_params(node flat.Node, module_name string) {
	typed_params := g.fn_node_param_types(node, module_name)
	// The wrapper forwards a veb handler's implicit `ctx` (see export_wrapper_arg_names),
	// so it must also receive it, at the position the wrapped function declares it.
	needs_implicit_ctx := g.fn_needs_implicit_veb_ctx(node)
	insert_implicit_ctx_after_first := needs_implicit_ctx && g.fn_has_receiver_param(node)
	mut implicit_ctx_written := false
	mut param_idx := 0
	mut written := 0
	for i in 0 .. node.children_count {
		param := g.a.child_node(&node, i)
		if param.kind != .param {
			continue
		}
		if param.typ == flat.source_type_id('...') {
			if written > 0 {
				g.write(', ')
			}
			g.write('...')
			written++
			continue
		}
		raw_type := if param_idx < typed_params.len {
			typed_params[param_idx]
		} else {
			g.tc.parse_resolution_type(param.typ)
		}
		param_type := g.fn_node_effective_param_type(param, raw_type)
		param_idx++
		mut ct := g.c_extern_interop_type_name(param_type) or {
			g.c_extern_param_c_type(param_type)
		}
		if ct.starts_with('fn_ptr:') {
			ct = g.resolve_fn_ptr_type(ct)
		}
		if written > 0 {
			g.write(', ')
		}
		g.write(ct)
		if param.value.len > 0 {
			g.write(' ')
			g.write(if param.value == '_' {
				'_${written}'
			} else {
				g.current_param_use_cname(param.value)
			})
		}
		written++
		if insert_implicit_ctx_after_first && !implicit_ctx_written {
			g.write(', ')
			g.write_implicit_veb_ctx_param()
			written++
			implicit_ctx_written = true
		}
	}
	if needs_implicit_ctx && !implicit_ctx_written {
		if written > 0 {
			g.write(', ')
		}
		g.write_implicit_veb_ctx_param()
		written++
	}
	if written == 0 {
		g.write('void')
	}
}

fn (mut g FlatGen) write_export_wrapper_c_abi_params(node flat.Node, abi_decl flat.Node) {
	names := g.export_wrapper_arg_names(node)
	mut written := 0
	for i in 0 .. abi_decl.children_count {
		param := g.a.child_node(&abi_decl, i)
		if param.kind != .param {
			continue
		}
		raw_type_id := if param.typ != 0 { param.typ } else { param.source_value_id() }
		raw_type := flat.source_type_name(raw_type_id)
		if flat.source_type_shape(raw_type_id).has(.variadic) {
			if written > 0 {
				g.write(', ')
			}
			g.write('...')
			written++
			continue
		}
		param_type := g.tc.parse_type(raw_type_id)
		mut ct := g.c_extern_interop_type_name(param_type) or {
			g.c_extern_param_c_type(param_type)
		}
		if ct.starts_with('fn_ptr:') {
			ct = g.resolve_fn_ptr_type(ct)
		}
		// Match the prototype that `c_extern_decl_params` emits for the same
		// declaration, or a V definition of e.g. `memcpy` conflicts with it.
		if c_extern_param_needs_const_prefix(param.value, raw_type, param_type) {
			ct = 'const ${ct}'
		}
		if written > 0 {
			g.write(', ')
		}
		g.write(ct)
		g.write(' ')
		if written < names.len {
			g.write(names[written])
		} else {
			g.write('_${written}')
		}
		written++
	}
	if written == 0 {
		g.write('void')
	}
}

fn (mut g FlatGen) gen_top_level_main(stmts []TopLevelStmt) {
	old_tc_file := g.tc.cur_file
	old_tc_module := g.tc.cur_module
	g.tc.cur_module = 'main'
	old_fn_name := g.cur_fn_name
	g.cur_fn_name = 'main'
	g.line_directive_fn_start = 0
	g.loop_depth = 0
	g.loop_label_depths = map[string]int{}
	g.map_loop_copyback_guards = []MapLoopCopybackGuard{}
	g.emitted_loop_break_labels = map[string]bool{}
	mut prelude_scan := g.collect_top_level_prelude_scan(stmts)
	g.goto_label_lock_scopes = prelude_scan.goto_label_lock_scopes.move()
	g.pending_loop_label = ''
	old_ierror_stack_pointer_aliases := g.ierror_stack_pointer_aliases
	g.ierror_stack_pointer_aliases = []map[string]bool{}
	mut old_ierror_owned_pointer_by_owner := g.ierror_owned_pointer_by_owner.move()
	g.ierror_owned_pointer_by_owner = map[string]bool{}
	mut old_local_pointer_storage_by_owner := g.local_pointer_storage_by_owner.move()
	g.local_pointer_storage_by_owner = map[string]bool{}
	mut old_local_c_type_by_owner := g.local_c_type_by_owner.move()
	g.local_c_type_by_owner = flat.TypeTextBindings{}
	mut old_local_indirect_value_by_owner := g.local_indirect_value_by_owner.move()
	g.local_indirect_value_by_owner = map[string]types.Type{}
	mut old_local_implicit_deref_by_owner := g.local_implicit_deref_by_owner.move()
	g.local_implicit_deref_by_owner = map[string]bool{}
	mut old_local_pointer_alias_by_owner := g.local_pointer_alias_by_owner.move()
	g.local_pointer_alias_by_owner = map[string]string{}
	mut old_local_pointer_alias_mut_param := g.local_pointer_alias_mut_param.move()
	g.local_pointer_alias_mut_param = map[string]bool{}
	mut old_local_shared_storage_by_owner := g.local_shared_storage_by_owner.move()
	g.local_shared_storage_by_owner = map[string]bool{}
	mut old_local_fn_value_c_name_by_owner := g.local_fn_value_c_name_by_owner.move()
	g.local_fn_value_c_name_by_owner = map[string]string{}
	g.defers = []flat.NodeId{}
	g.scope_defer_starts = []int{}
	g.push_scope()
	g.fn_defers = []flat.NodeId{}
	g.fn_defer_counts = map[int]string{}
	g.defer_capture_names = []string{}
	g.defer_capture_types = map[string]types.Type{}
	g.defer_err_owners.clear()
	g.renamed_err_by_owner.clear()
	g.or_err_owners.clear()
	g.set_cur_fn_ret(cgen_void_type)
	old_param_names := g.cur_param_names
	old_param_type_values := g.cur_param_type_values
	old_param_name_bits := g.cur_param_name_bits
	old_mut_param_name_bits := g.cur_mut_param_name_bits
	old_first_mut_param_name := g.cur_first_mut_param_name
	old_first_mut_param_id := g.cur_first_mut_param_id
	old_first_mut_param_owner := g.cur_first_mut_param_owner
	mut old_param_types := g.cur_param_types.move()
	mut old_concrete_optional_params := g.cur_concrete_optional_params.move()
	mut old_mut_params := g.cur_mut_params.move()
	mut old_mut_pointer_params := g.cur_mut_pointer_params.move()
	mut old_explicit_mut_pointer_params := g.cur_explicit_mut_pointer_params.move()
	mut old_mut_param_owners := g.cur_mut_param_owners.move()
	g.cur_param_names = []string{}
	g.cur_param_type_values = []&types.Type{}
	g.cur_param_name_bits = 0
	g.cur_param_types = map[string]&types.Type{}
	g.cur_concrete_optional_params = map[string]bool{}
	g.cur_mut_params = map[string]bool{}
	g.cur_mut_param_name_bits = 0
	g.cur_first_mut_param_name = ''
	g.cur_mut_pointer_params = map[string]bool{}
	g.cur_explicit_mut_pointer_params = map[string]bool{}
	g.cur_mut_param_owners = map[string]types.ScopeBindingOwner{}
	g.prepare_function_defers(prelude_scan.defer_ids)
	if 'err' in g.defer_capture_types {
		mut visible_err := flat.empty_node
		for stmt in stmts {
			visible_err = g.collect_fn_defer_err_decls(stmt.id, visible_err)
		}
	}
	g.goto_label_c_names.clear()
	g.goto_label_count = 0
	fn_start_pos := g.sb.len
	g.writeln(g.c_main_declaration(false))
	if g.has_builtins {
		g.writeln('\tg_main_argc = argc;')
		g.writeln('\tg_main_argv = argv;')
	}
	g.gen_compiler_vexe_env_setup()
	g.gen_coverage_registration()
	g.gen_trace_startup()
	g.gen_profile_startup_enable()
	needs_no_main_runtime_init_caller := g.needs_no_main_runtime_init_caller()
	if needs_no_main_runtime_init_caller {
		// Exported callbacks can be invoked without main. Share their guarded
		// initializer so main and callback startup cannot initialize twice.
		g.writeln('\t_vno_main_init_caller();')
	} else {
		if g.runtime_init_is_needed() {
			g.gen_vinit_call('argc', 'argv')
		}
		g.gen_executable_cleanup_registration()
	}
	if !needs_no_main_runtime_init_caller {
		g.gen_profile_registration()
	}
	g.indent++
	g.gen_panic_owner_decl(g.uses_recover && stmts.any(g.node_defers(it.id)))
	g.gen_function_defer_prelude()
	g.gen_trace_call('main main.main/0', 'main', 'main.main')
	g.gen_profile_fn_begin('main', 'main', 'main', false, false)
	for stmt in stmts {
		g.tc.cur_file = stmt.file
		g.tc.cur_module = stmt.module
		g.gen_top_level_main_stmt(stmt.id)
	}
	g.gen_all_defers()
	g.gen_profile_fn_exit()
	g.writeln('return 0;')
	g.indent--
	g.writeln('}')
	g.writeln('')
	g.end_fn_line_directives()
	if 'main' in g.print_fn_names || 'main__main' in g.print_fn_names {
		println(g.sb.after(fn_start_pos))
	}
	g.cur_param_names = old_param_names
	g.cur_param_type_values = old_param_type_values
	g.cur_param_name_bits = old_param_name_bits
	g.cur_param_types = old_param_types.move()
	g.cur_concrete_optional_params = old_concrete_optional_params.move()
	g.cur_mut_params = old_mut_params.move()
	g.cur_mut_param_name_bits = old_mut_param_name_bits
	g.cur_first_mut_param_name = old_first_mut_param_name
	g.cur_first_mut_param_id = old_first_mut_param_id
	g.cur_first_mut_param_owner = old_first_mut_param_owner
	g.cur_mut_pointer_params = old_mut_pointer_params.move()
	g.cur_explicit_mut_pointer_params = old_explicit_mut_pointer_params.move()
	g.cur_mut_param_owners = old_mut_param_owners.move()
	g.cur_fn_name = old_fn_name
	g.loop_depth = 0
	g.loop_label_depths = map[string]int{}
	g.map_loop_copyback_guards = []MapLoopCopybackGuard{}
	g.goto_label_lock_scopes = map[string][]int{}
	g.pending_loop_label = ''
	g.tc.cur_file = old_tc_file
	g.tc.cur_module = old_tc_module
	g.pop_scope()
	g.ierror_stack_pointer_aliases = old_ierror_stack_pointer_aliases
	g.ierror_owned_pointer_by_owner = old_ierror_owned_pointer_by_owner.move()
	g.local_pointer_storage_by_owner = old_local_pointer_storage_by_owner.move()
	g.local_c_type_by_owner = old_local_c_type_by_owner.move()
	g.local_indirect_value_by_owner = old_local_indirect_value_by_owner.move()
	g.local_implicit_deref_by_owner = old_local_implicit_deref_by_owner.move()
	g.local_pointer_alias_by_owner = old_local_pointer_alias_by_owner.move()
	g.local_pointer_alias_mut_param = old_local_pointer_alias_mut_param.move()
	g.local_shared_storage_by_owner = old_local_shared_storage_by_owner.move()
	g.local_fn_value_c_name_by_owner = old_local_fn_value_c_name_by_owner.move()
}

fn (mut g FlatGen) gen_top_level_main_stmt(id flat.NodeId) {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return
	}
	node := g.a.nodes[int(id)]
	// Compile-time-selected branches join main's scope; written blocks keep theirs.
	if node.kind in [.block, .comptime_if] && !node.opens_top_level_scope() {
		for i in 0 .. node.children_count {
			child_id := g.a.child(&node, i)
			if g.cgen_is_top_level_stmt(child_id) {
				g.gen_top_level_main_stmt(child_id)
			}
		}
		return
	}
	g.gen_node(id)
}

fn (mut g FlatGen) gen_test_main() {
	tests, hooks := g.test_harness_fns()
	g.tc.cur_module = 'main'
	fn_start_pos := g.sb.len
	if g.show_test_stats && tests.len > 0 {
		g.emit_windows_monotonic_clock()
		g.writeln('static double __v_test_now_ms(void) {')
		g.writeln('#if defined(_WIN32)')
		g.writeln('\treturn (double)__v_windows_now_ms();')
		g.writeln('#else')
		g.writeln('\tstruct timespec ts;')
		g.writeln('\tclock_gettime(CLOCK_MONOTONIC, &ts);')
		g.writeln('\treturn ((double)ts.tv_sec * 1000.0) + ((double)ts.tv_nsec / 1000000.0);')
		g.writeln('#endif')
		g.writeln('}')
		g.writeln('')
	}
	// Keep test diagnostics on the runner's inherited pipes when graphics
	// libraries would otherwise select a GUI entry point. Honor an explicit GUI.
	g.writeln(g.c_main_declaration(g.subsystem != .windows))
	if g.has_builtins {
		g.writeln('\tg_main_argc = argc;')
		g.writeln('\tg_main_argv = argv;')
	}
	g.gen_compiler_vexe_env_setup()
	g.gen_coverage_registration()
	g.gen_trace_startup()
	g.gen_profile_startup_enable()
	if g.runtime_init_is_needed() {
		g.gen_vinit_call('argc', 'argv')
	}
	g.gen_profile_registration()
	g.gen_executable_cleanup_registration()
	g.indent++
	if g.show_test_stats && tests.len > 0 {
		g.writeln('double __v_test_suite_start_ms = __v_test_now_ms();')
	}
	if hooks.testsuite_begin.len > 0 {
		// `testsuite_begin` runs before the first per-file baseline is taken, so a failing
		// assertion inside it belongs to no file range. Measure it separately and charge it
		// to the file that declared the hook.
		g.writeln('int __v_test_suite_begin_before = __test_failures;')
		g.writeln('${hooks.testsuite_begin}();')
		g.writeln('int __v_test_suite_begin_failures = __test_failures - __v_test_suite_begin_before;')
	}
	if g.show_test_stats && tests.len > 0 {
		g.writeln('printf("running tests in: %s\\n", "${c_escape(tests[0].file)}");')
	}
	track_test_results := g.show_test_stats || g.show_test_summary
	if track_test_results {
		g.writeln('int __test_passes = 0;')
	}
	// `v test` reports one OK/FAIL line per test file, the way the standalone test
	// runner does. Harness tests are collected file by file, so each file owns one
	// contiguous run of test indexes.
	mut file_groups := []TestFileGroup{}
	if g.show_test_file_results {
		for idx, test_fn in tests {
			if file_groups.len > 0 && file_groups[file_groups.len - 1].file == test_fn.file {
				file_groups[file_groups.len - 1].last = idx
				continue
			}
			file_groups << TestFileGroup{
				file:  test_fn.file
				first: idx
				last:  idx
			}
		}
	}
	// The suite hooks of the files of a batch run around the tests of their file, inside
	// its range of results; those of a file without a test to run, at its place.
	mut next_file_hooks := 0
	for idx, test_fn in tests {
		if idx == 0 || tests[idx - 1].file != test_fn.file {
			for next_file_hooks < hooks.file_suite_hooks.len
				&& hooks.file_suite_hooks[next_file_hooks].file != test_fn.file
				&& !tests[idx..].any(it.file == hooks.file_suite_hooks[next_file_hooks].file) {
				g.gen_test_file_suite_hook(hooks.file_suite_hooks[next_file_hooks].begin)
				g.gen_test_file_suite_hook(hooks.file_suite_hooks[next_file_hooks].end)
				next_file_hooks++
			}
		}
		for group_idx, group in file_groups {
			if group.first == idx {
				g.writeln('int __v_test_file_failures_${group_idx} = __test_failures;')
				break
			}
		}
		file_hooks_index := if next_file_hooks < hooks.file_suite_hooks.len
			&& hooks.file_suite_hooks[next_file_hooks].file == test_fn.file {
			next_file_hooks
		} else {
			-1
		}
		if file_hooks_index >= 0 && (idx == 0 || tests[idx - 1].file != test_fn.file) {
			g.gen_test_file_suite_hook(hooks.file_suite_hooks[file_hooks_index].begin)
		}
		if g.show_test_stats {
			g.writeln('double __v_test_start_ms_${idx} = __v_test_now_ms();')
			g.writeln('int __v_test_assertions_before_${idx} = __v_test_assertions;')
		}
		g.writeln('int __test_failures_before_${idx} = __test_failures;')
		g.writeln('__v_test_jump_active = 1;')
		g.writeln('if (${g.test_failure_jump_prefix()}setjmp(__v_test_jump_buffer) == 0) {')
		g.indent++
		if hooks.before_each.len > 0 {
			g.writeln('${hooks.before_each}();')
		}
		g.writeln('if (__test_failures == __test_failures_before_${idx}) {')
		g.indent++
		g.gen_test_fn_call(test_fn, idx)
		g.indent--
		g.writeln('}')
		g.indent--
		g.writeln('}')
		g.writeln('__v_test_jump_active = 0;')
		if test_fn.ret is types.OptionType {
			g.writeln('__v_test_option_propagation_pending = 0;')
		}
		g.gen_test_panic_frames_reset()
		if hooks.after_each.len > 0 {
			g.writeln('__v_test_jump_active = 1;')
			g.writeln('if (${g.test_failure_jump_prefix()}setjmp(__v_test_jump_buffer) == 0) {')
			g.indent++
			g.writeln('${hooks.after_each}();')
			g.indent--
			g.writeln('}')
			g.writeln('__v_test_jump_active = 0;')
			g.gen_test_panic_frames_reset()
		}
		if g.show_test_stats {
			g.writeln('double __v_test_elapsed_ms_${idx} = __v_test_now_ms() - __v_test_start_ms_${idx};')
			g.writeln('int __v_test_assertions_run_${idx} = __v_test_assertions - __v_test_assertions_before_${idx};')
		}
		if track_test_results {
			g.writeln('if (__test_failures == __test_failures_before_${idx}) {')
			g.indent++
			g.writeln('__test_passes++;')
		}
		if g.show_test_stats {
			g.writeln('printf("     OK    [${idx + 1}/${tests.len}] %9.3f ms     %d assert%s | main.${c_escape(test_fn.name)}()\\n", __v_test_elapsed_ms_${idx}, __v_test_assertions_run_${idx}, __v_test_assertions_run_${idx} == 1 ? "" : "s");')
			g.indent--
			g.writeln('} else {')
			g.indent++
			g.writeln('printf("     FAIL  [${idx + 1}/${tests.len}] %9.3f ms     %d assert%s | main.${c_escape(test_fn.name)}()\\n", __v_test_elapsed_ms_${idx}, __v_test_assertions_run_${idx}, __v_test_assertions_run_${idx} == 1 ? "" : "s");')
		}
		if track_test_results {
			g.indent--
			g.writeln('}')
		}
		if file_hooks_index >= 0 && (idx == tests.len - 1 || tests[idx + 1].file != test_fn.file) {
			g.gen_test_file_suite_hook(hooks.file_suite_hooks[file_hooks_index].end)
			next_file_hooks++
		}
		for group_idx, group in file_groups {
			if group.last == idx {
				g.writeln('int __v_test_file_result_${group_idx} = __test_failures - __v_test_file_failures_${group_idx};')
				break
			}
		}
	}
	for file_hooks in hooks.file_suite_hooks[next_file_hooks..] {
		g.gen_test_file_suite_hook(file_hooks.begin)
		g.gen_test_file_suite_hook(file_hooks.end)
	}
	if hooks.testsuite_end.len > 0 {
		// The same holds at the other end: every per-file result was finalized before this
		// call, so a failure here would otherwise be invisible in the per-file lines.
		g.writeln('int __v_test_suite_end_before = __test_failures;')
		g.writeln('${hooks.testsuite_end}();')
		g.writeln('int __v_test_suite_end_failures = __test_failures - __v_test_suite_end_before;')
	}
	if g.show_test_stats && tests.len > 0 {
		file_name := os.file_name(tests[0].file)
		g.writeln('double __v_test_suite_elapsed_ms = __v_test_now_ms() - __v_test_suite_start_ms;')
		g.writeln('if (__test_failures > 0) {')
		g.indent++
		g.writeln('printf("     Summary for running V tests in \\"%s\\": %d failed, %d passed, ${tests.len} total. Elapsed time: %.3f ms.\\n", "${c_escape(file_name)}", ${tests.len} - __test_passes, __test_passes, __v_test_suite_elapsed_ms);')
		g.indent--
		g.writeln('} else {')
		g.indent++
		g.writeln('printf("     Summary for running V tests in \\"%s\\": %d passed, ${tests.len} total. Elapsed time: %.3f ms.\\n", "${c_escape(file_name)}", __test_passes, __v_test_suite_elapsed_ms);')
		g.indent--
		g.writeln('}')
	}
	if file_groups.len > 0 {
		// Charge the suite hooks to the file that declared them, before anything is
		// reported. When that file contributed no test function it has no range of its own;
		// a single-file run is still unambiguous, and beyond that the failure is left to the
		// summary and the exit status rather than blamed on an unrelated file.
		for hook_file, counter in {
			hooks.testsuite_begin_file: '__v_test_suite_begin_failures'
			hooks.testsuite_end_file:   '__v_test_suite_end_failures'
		} {
			if hook_file.len == 0 {
				continue
			}
			mut owner := -1
			for group_idx, group in file_groups {
				if group.file == hook_file {
					owner = group_idx
					break
				}
			}
			if owner < 0 && file_groups.len == 1 {
				owner = 0
			}
			if owner >= 0 {
				g.writeln('__v_test_file_result_${owner} += ${counter};')
			}
		}
		// The standalone test runner hides passing files on CI unless VTEST_HIDE_OK
		// asks for them explicitly; failing files are always reported.
		g.writeln('{')
		g.indent++
		g.writeln('const char* __v_hide_ok = getenv("VTEST_HIDE_OK");')
		g.writeln('const char* __v_ci = getenv("CI");')
		g.writeln('const char* __v_gh_job = getenv("GITHUB_JOB");')
		g.writeln('int __v_show_ok = 1;')
		g.writeln('if (__v_hide_ok && strcmp(__v_hide_ok, "1") == 0) {')
		g.writeln('\t__v_show_ok = 0;')
		g.writeln('} else if (!(__v_hide_ok && strcmp(__v_hide_ok, "0") == 0)) {')
		g.writeln('\t__v_show_ok = !((__v_ci && __v_ci[0]) || (__v_gh_job && __v_gh_job[0]));')
		g.writeln('}')
		for group_idx, group in file_groups {
			g.writeln('if (__v_test_file_result_${group_idx} == 0) {')
			g.writeln('\tif (__v_show_ok) { printf("OK    %s\\n", "${c_escape(group.file)}"); }')
			g.writeln('} else {')
			g.writeln('\tprintf("FAIL  %s\\n", "${c_escape(group.file)}");')
			g.writeln('}')
		}
		g.indent--
		g.writeln('}')
	}
	if g.show_test_summary {
		g.writeln('if (__test_failures > 0) {')
		g.indent++
		g.writeln('printf("Summary for all V _test.v files: %d failed, %d passed, ${tests.len} total.\\n", ${tests.len} - __test_passes, __test_passes);')
		g.indent--
		g.writeln('} else {')
		g.indent++
		g.writeln('printf("Summary for all V _test.v files: %d passed, ${tests.len} total.\\n", __test_passes);')
		g.indent--
		g.writeln('}')
	}
	g.writeln('return __test_failures > 0;')
	g.indent--
	g.writeln('}')
	g.writeln('')
	if 'main' in g.print_fn_names {
		println(g.sb.after(fn_start_pos))
	}
}

// gen_test_file_suite_hook calls the suite hook `c_name` of a file of a test batch, if it
// has one.
fn (mut g FlatGen) gen_test_file_suite_hook(c_name string) {
	if c_name.len > 0 {
		g.writeln('${c_name}();')
	}
}

// test_error_printf_args supplies the C int precision and pointer for %.*s.
// A negative precision is ignored, so cap long messages before narrowing.
fn test_error_printf_args(message string) string {
	return '${message}.len > 2147483647 ? 2147483647 : (int)${message}.len, (char*)${message}.str'
}

fn (mut g FlatGen) gen_test_fn_call(test_fn TestHarnessFn, idx int) {
	if test_fn.ret is types.OptionType || test_fn.ret is types.ResultType {
		ct := g.optional_type_name(test_fn.ret)
		tmp_name := '__test_opt_${idx}'
		if test_fn.ret is types.OptionType {
			g.writeln('__v_test_option_propagation_reported = 0;')
			g.writeln('__v_test_option_propagation_pending = 1;')
		}
		g.writeln('${ct} ${tmp_name} = ${test_fn.c_name}();')
		unreported := if test_fn.ret is types.OptionType {
			' && !__v_test_option_propagation_reported'
		} else {
			''
		}
		g.writeln('if (!${tmp_name}.ok${unreported}) {')
		g.indent++
		message := if test_fn.ret is types.ResultType {
			'IError__msg(&${tmp_name}.err)'
		} else {
			g.interface_str_lit('none')
		}
		g.writeln('string __test_err_msg_${idx} = ${message};')
		g.writeln('v_eprintf("%s:%d: fn %s failed propagation with error: %.*s\\n", "${c_escape(test_fn.failure_file)}", ${test_fn.failure_line}, "${c_escape(test_fn.name)}", ${test_error_printf_args('__test_err_msg_${idx}')});')
		g.writeln('__test_failures++;')
		g.indent--
		g.writeln('}')
		return
	}
	g.writeln('${test_fn.c_name}();')
}

fn (g &FlatGen) test_harness_fns() ([]TestHarnessFn, TestHarnessHooks) {
	mut tests := []TestHarnessFn{}
	mut hooks := TestHarnessHooks{}
	for file_idx in g.top_level_nodes() {
		file_node := g.a.nodes[file_idx]
		if !g.is_user_test_file_node(file_idx, file_node) {
			continue
		}
		module_name := g.test_file_module_name(file_node)
		mut decl_ids := []flat.NodeId{}
		g.collect_test_harness_decl_ids(file_node, mut decl_ids)
		for child_id in decl_ids {
			child := g.a.nodes[int(child_id)]
			cname := g.qualified_fn_name_in_module_c(module_name, child.value)
			match child.value {
				'testsuite_begin' {
					if hooks.testsuite_begin.len == 0 && g.is_supported_test_hook_decl(child) {
						hooks.testsuite_begin = cname
						hooks.testsuite_begin_file = file_node.value
					}
				}
				'testsuite_end' {
					if hooks.testsuite_end.len == 0 && g.is_supported_test_hook_decl(child) {
						hooks.testsuite_end = cname
						hooks.testsuite_end_file = file_node.value
					}
				}
				'before_each' {
					if hooks.before_each.len == 0 && g.is_supported_test_hook_decl(child) {
						hooks.before_each = cname
					}
				}
				'after_each' {
					if hooks.after_each.len == 0 && g.is_supported_test_hook_decl(child) {
						hooks.after_each = cname
					}
				}
				else {
					kind := batch_suite_hook_kind(child.value)
					if kind != '' {
						if g.is_supported_test_hook_decl(child) {
							if hooks.file_suite_hooks.len == 0
								|| hooks.file_suite_hooks[hooks.file_suite_hooks.len - 1].file != file_node.value {
								hooks.file_suite_hooks << TestFileSuiteHooks{
									file: file_node.value
								}
							}
							last := hooks.file_suite_hooks.len - 1
							if kind == 'testsuite_begin' {
								hooks.file_suite_hooks[last].begin = cname
							} else {
								hooks.file_suite_hooks[last].end = cname
							}
						}
						continue
					}
					if child.value.starts_with('test_') && g.is_supported_test_fn_decl(child) {
						if !g.test_fn_matches_run_only(module_name, child.value) {
							continue
						}
						failure := g.test_fn_failure_position(child_id) or {
							token.Position{
								filename: file_node.value
								line:     1
							}
						}
						tests << TestHarnessFn{
							node_id:      child_id
							name:         child.value
							c_name:       cname
							ret:          g.parse_node_type(&child)
							file:         file_node.value
							failure_file: failure.filename
							failure_line: failure.line
						}
					}
				}
			}
		}
	}
	return tests, hooks
}

fn (g &FlatGen) test_fn_matches_run_only(module_name string, name string) bool {
	if g.test_run_only.len == 0 {
		return true
	}
	qualified_name := '${module_name}.${name}'
	for pattern in g.test_run_only {
		if name.match_glob(pattern) || qualified_name.match_glob(pattern) {
			return true
		}
	}
	return false
}

// test_fn_failure_position returns the location reported when the test function `id`
// fails with an error that it propagates.
fn (g &FlatGen) test_fn_failure_position(id flat.NodeId) ?token.Position {
	if position := g.test_fn_propagation_position(id) {
		return position
	}
	if position := g.test_fn_source_failure_position(id) {
		return position
	}
	if int(id) >= 0 && int(id) < g.a.nodes.len {
		return g.a.source_position(g.a.nodes[int(id)].pos)
	}
	return none
}

fn (g &FlatGen) test_fn_source_failure_position(id flat.NodeId) ?token.Position {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	file := g.a.source_files[node.pos.id] or { return none }
	lines := os.read_lines(file.name) or { return none }
	start_line := file.position(node.pos).line
	for line_index in start_line .. lines.len {
		trimmed := lines[line_index].trim_space()
		if trimmed.starts_with('fn ') {
			break
		}
		if trimmed.contains(' or {') || trimmed.contains(')!') || trimmed.contains(']!')
			|| trimmed.ends_with('!') || trimmed.starts_with('return error(') {
			filename, line := file.logical_line(line_index + 1)
			return token.Position{
				filename: filename
				line:     line
			}
		}
	}
	return none
}

fn (g &FlatGen) test_fn_propagation_position(id flat.NodeId) ?token.Position {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind in [.or_expr, .return_stmt] {
		if position := g.a.source_position(node.pos) {
			return position
		}
	}
	for i in 0 .. node.children_count {
		child_id := g.a.child(&node, i)
		if int(child_id) < 0 || int(child_id) >= g.a.nodes.len {
			continue
		}
		child := g.a.nodes[int(child_id)]
		if child.kind in [.fn_decl, .c_fn_decl, .fn_literal] {
			continue
		}
		if position := g.test_fn_propagation_position(child_id) {
			return position
		}
	}
	return none
}

fn (g &FlatGen) collect_test_harness_decl_ids(node flat.Node, mut ids []flat.NodeId) {
	if node.kind != .file && node.kind != .block {
		return
	}
	for i in 0 .. node.children_count {
		child_id := g.a.child(&node, i)
		if int(child_id) < g.a.user_code_start {
			continue
		}
		child := g.a.nodes[int(child_id)]
		if child.kind == .fn_decl {
			ids << child_id
		} else if child.kind == .block {
			g.collect_test_harness_decl_ids(child, mut ids)
		}
	}
}

fn (g &FlatGen) is_supported_test_fn_decl(node flat.Node) bool {
	if node.generic_params().len > 0 {
		return false
	}
	if g.test_fn_param_count(node) != 0 {
		return false
	}
	return test_harness_fn_return_supported(g.parse_node_type(&node))
}

fn (g &FlatGen) is_supported_test_hook_decl(node flat.Node) bool {
	if node.generic_params().len > 0 {
		return false
	}
	return g.test_fn_param_count(node) == 0 && g.parse_node_type(&node) is types.Void
}

fn (g &FlatGen) test_fn_param_count(node flat.Node) int {
	mut count := 0
	for i in 0 .. node.children_count {
		child := g.a.child_node(&node, i)
		if child.kind != .param {
			if g.prefix_param_scan {
				break
			}
			continue
		}
		count++
	}
	return count
}

fn test_harness_fn_return_supported(ret &types.Type) bool {
	return ret is types.Void || ret is types.OptionType || ret is types.ResultType
}

fn (g &FlatGen) is_user_test_file_node(file_idx int, file_node flat.Node) bool {
	if file_idx < g.a.user_code_start || file_node.kind != .file || file_node.children_count == 0 {
		return false
	}
	return g.test_files[file_node.value]
}

fn (g &FlatGen) test_file_module_name(file_node flat.Node) string {
	for i in 0 .. file_node.children_count {
		child := g.a.child_node(&file_node, i)
		if child.kind == .module_decl {
			return child.value
		}
	}
	return ''
}

// collect_function_defer_ids updates collect function defer ids state for c.
fn (mut g FlatGen) collect_function_defer_ids(node flat.Node) []flat.NodeId {
	mut ids := []flat.NodeId{}
	for i in 0 .. node.children_count {
		g.collect_function_defer_ids_from(g.a.child(&node, i), mut ids)
	}
	return ids
}

// collect_function_defer_ids_from updates collect function defer ids from state for c.
fn (mut g FlatGen) collect_function_defer_ids_from(id flat.NodeId, mut ids []flat.NodeId) {
	if !g.valid_node_id(id) {
		return
	}
	node := g.a.nodes[int(id)]
	if node.kind == .fn_decl || node.kind == .c_fn_decl || node.kind == .fn_literal {
		return
	}
	if node.kind == .defer_stmt && node.value == 'function' {
		ids << id
		return
	}
	for i in 0 .. node.children_count {
		g.collect_function_defer_ids_from(g.a.child(&node, i), mut ids)
	}
}

// prepare_function_defers supports prepare function defers handling for FlatGen.
fn (mut g FlatGen) prepare_function_defers(fn_defer_ids []flat.NodeId) {
	g.fn_defer_err_decls.clear()
	for idx, defer_id in fn_defer_ids {
		g.fn_defer_counts[int(defer_id)] = '${g.cname(g.cur_fn_name)}_defer_${idx}_count'
		defer_node := g.a.nodes[int(defer_id)]
		if defer_node.children_count > 0 {
			g.collect_function_defer_captures(g.a.child(&defer_node, 0))
		}
	}
}

// collect_function_defer_captures updates collect function defer captures state for c.
fn (mut g FlatGen) collect_function_defer_captures(id flat.NodeId) {
	if !g.valid_node_id(id) {
		return
	}
	node := g.a.nodes[int(id)]
	if node.kind == .fn_decl || node.kind == .c_fn_decl || node.kind == .fn_literal {
		return
	}
	if node.kind == .ident {
		g.add_function_defer_capture(id, node.value)
	}
	for i in 0 .. node.children_count {
		g.collect_function_defer_captures(g.a.child(&node, i))
	}
}

// add_function_defer_capture updates add function defer capture state for FlatGen.
fn (mut g FlatGen) add_function_defer_capture(id flat.NodeId, name string) {
	if name.len == 0 || name == '_' || name in g.cur_param_names || g.has_import_alias(name)
		|| name in g.global_modules || name in g.defer_capture_types {
		return
	}
	typ := g.usable_expr_type(id)
	if typ is types.Void || typ is types.Unknown || typ is types.FnType {
		return
	}
	ct := g.value_c_type(typ)
	if ct.len == 0 || ct == 'void' || ct.starts_with('fn_ptr:') {
		return
	}
	g.defer_capture_names << name
	g.defer_capture_types[name] = typ
}

// gen_function_defer_prelude emits function defer prelude output for c.
fn (mut g FlatGen) gen_function_defer_prelude() {
	for defer_id, count_name in g.fn_defer_counts {
		g.writeln('int ${count_name} = 0;')
		if g.cur_fn_panic_owner {
			g.writeln('v_unwind_frame ${g.panic_frame_name(defer_id)};')
		}
	}
	for name in g.defer_capture_names {
		typ := g.defer_capture_types[name] or { continue }
		ct := g.value_c_type(typ)
		// The slot a deferred closure reads through is the local itself, so it is
		// declared under the name every read of that local uses.
		g.write('${ct} ${g.local_decl_cname(name)} = ')
		g.gen_default_value_for_type(typ)
		g.writeln(';')
		g.tc.cur_scope.insert_id(flat.source_type_id(name), name, typ)
	}
}

// set_cur_fn_ret updates set cur fn ret state for c.
fn (mut g FlatGen) set_cur_fn_ret(ret_type types.Type) {
	ret_abi_type := optional_result_unalias_type(ret_type)
	g.cur_fn_ret = ret_abi_type
	g.cur_fn_ret_is_optional = false
	g.cur_fn_ret_base = cgen_void_type
	if ret_abi_type is types.OptionType {
		g.cur_fn_ret_is_optional = true
		g.cur_fn_ret_base = ret_abi_type.base_type
	} else if ret_abi_type is types.ResultType {
		g.cur_fn_ret_is_optional = true
		g.cur_fn_ret_base = ret_abi_type.base_type
	}
}

// gen_compiler_vexe_env_setup emits compiler vexe env setup output for c.
fn (mut g FlatGen) gen_compiler_vexe_env_setup() {
	if !g.compiler_vexe_env_setup || (g.compiler_vexe.len == 0 && g.compiler_vroot.len == 0) {
		return
	}
	// A `-freestanding` program has no environment (no getenv/setenv) to set it in.
	if 'freestanding' in g.compile_defines {
		return
	}
	root := c_escape(g.compiler_vroot)
	mut runtime_vexe := g.compiler_vexe
	if runtime_vexe.len > 0 && g.compiler_vroot.len > 0 {
		clean_root := g.compiler_vroot.replace('\\', '/').trim_right('/')
		clean_vexe := runtime_vexe.replace('\\', '/')
		if clean_root.len > 0 && !(clean_vexe == '${clean_root}/v'
			|| clean_vexe.starts_with('${clean_root}/')) {
			runtime_vexe = '${g.compiler_vroot}/v'
		}
	}
	g.writeln('\tif (getenv("VEXE") == NULL || getenv("VEXE")[0] == 0) {')
	if runtime_vexe.len > 0 {
		vexe := c_escape(runtime_vexe)
		g.writeln('\t\tconst char* v_vexe = "${vexe}";')
	} else {
		g.writeln('\t\tconst char* v_arg0 = argc > 0 ? argv[0] : "v";')
		g.writeln("\t\tconst char* v_base = strrchr(v_arg0, '/');")
		g.writeln('\t\tv_base = v_base == NULL ? v_arg0 : v_base + 1;')
		g.writeln('\t\tif (v_base[0] == 0) v_base = "v";')
		g.writeln('\t\tconst char* v_checkout_root = "${root}";')
		g.writeln('\t\tchar v_checkout_vexe[4096];')
		g.writeln('\t\tsnprintf(v_checkout_vexe, sizeof(v_checkout_vexe), "%s/%s", v_checkout_root, v_base);')
		g.writeln('\t\tif (access(v_checkout_vexe, F_OK) != 0) snprintf(v_checkout_vexe, sizeof(v_checkout_vexe), "%s/v", v_checkout_root);')
		g.writeln('\t\tchar v_src_real[4096];')
		g.writeln('\t\tchar* v_src_real_result = realpath(v_arg0, v_src_real);')
		g.writeln('\t\tconst char* v_vexe = v_src_real_result != NULL ? v_src_real : v_arg0;')
		g.writeln('\t\tif (access(v_checkout_vexe, F_OK) == 0) v_vexe = v_checkout_vexe;')
	}
	g.writeln('\t\tif (v_vexe[0] != 0) {')
	g.writeln('#ifdef _WIN32')
	g.writeln('\t\t\t_putenv_s("VEXE", v_vexe);')
	g.writeln('#else')
	g.writeln('\t\t\tsetenv("VEXE", v_vexe, 1);')
	g.writeln('#endif')
	g.writeln('\t\t}')
	g.writeln('\t}')
}

// Only share the final function-level defer stack. A value-returning function
// must end in an explicit return so fallthrough cannot read an unset result.
fn (g &FlatGen) can_share_return_defers(node flat.Node, start int) bool {
	// C++ forbids jumps past the initialization of later locals.
	if g.ccompiler == 'cplusplus' || g.defers.len == 0 || g.fn_defer_counts.len != 0 || g.cur_fn_panic_owner
		|| g.tc.autofree_mode || g.cur_fn_is_naked || fixed_array_is_return_wrapped(g.cur_fn_ret)
		|| start + 1 >= node.children_count {
		return false
	}
	if g.cur_fn_ret !is types.Void && g.a.child_node(&node, node.children_count - 1).kind != .return_stmt {
		return false
	}
	mut returns := 0
	for i in start + 1 .. node.children_count {
		child := g.a.child_node(&node, i)
		if child.kind == .defer_stmt { return false }
		if returns < 2 {
			returns += g.count_defer_returns(child)
		}
	}
	return returns >= 2
}

fn (g &FlatGen) count_defer_returns(node &flat.Node) int {
	if node.kind == .return_stmt { return 1 }
	if node.kind in [.fn_decl, .fn_literal, .defer_stmt] { return 0 }
	mut n := 0
	for i in 0 .. node.children_count {
		id := g.a.child(node, i)
		if g.valid_node_id(id) {
			n += g.count_defer_returns(g.a.node(id))
			if n >= 2 { break }
		}
	}
	return n
}

// gen_defers emits defers output for c.
fn (mut g FlatGen) gen_defers() {
	g.gen_defers_from(0)
}

// gen_all_defers emits all defers output for c.
fn (mut g FlatGen) gen_all_defers() {
	was_contract_return := g.in_contract_return_cleanup
	g.in_contract_return_cleanup = g.cur_fn_ret is types.Void
	g.gen_all_defers_range(0, g.defers.len, false)
	g.in_contract_return_cleanup = was_contract_return
}

fn (mut g FlatGen) begin_defer_cleanup(id flat.NodeId) bool {
	if id in g.defer_cleanup_stack {
		return false
	}
	g.defer_cleanup_stack << id
	return true
}

fn (mut g FlatGen) gen_all_defers_range(start int, end int, assert_failure bool) {
	cleanup_start := g.defer_cleanup_stack.len
	defer {
		g.defer_cleanup_stack.trim(cleanup_start)
	}
	mut defer_start := start
	if defer_start < 0 {
		defer_start = 0
	}
	mut defer_index := if end < g.defers.len { end } else { g.defers.len }
	mut fn_defer_index := g.fn_defers.len
	for defer_index > defer_start || fn_defer_index > 0 {
		if defer_index <= defer_start {
			fn_defer_index--
			defer_id := g.fn_defers[fn_defer_index]
			if g.begin_defer_cleanup(defer_id) {
				g.gen_fn_defer_at(fn_defer_index)
			}
			continue
		}
		if fn_defer_index <= 0 {
			defer_index--
			defer_id := g.defers[defer_index]
			if g.begin_defer_cleanup(defer_id) {
				g.gen_defer_at(defer_index)
			}
			continue
		}
		// Assertion cleanup uses the declaration position even if lowering rebuilt
		// the block. Ordinary exits keep the original block ordering.
		body := g.defers[defer_index - 1]
		position_id := if assert_failure {
			g.assert_defer_stmts[int(body)] or { body }
		} else {
			body
		}
		defer_node := g.a.nodes[int(position_id)]
		fn_defer_node := g.a.nodes[int(g.fn_defers[fn_defer_index - 1])]
		if defer_node.pos.id == fn_defer_node.pos.id
			&& defer_node.pos.offset > fn_defer_node.pos.offset {
			defer_index--
			defer_id := g.defers[defer_index]
			if g.begin_defer_cleanup(defer_id) {
				g.gen_defer_at(defer_index)
			}
		} else {
			fn_defer_index--
			defer_id := g.fn_defers[fn_defer_index]
			if g.begin_defer_cleanup(defer_id) {
				g.gen_fn_defer_at(fn_defer_index)
			}
		}
	}
}

// gen_defers_from emits defers from output for c.
fn (mut g FlatGen) gen_defers_from(start int) {
	g.gen_defers_range(start, g.defers.len)
}

// gen_block_expr_value_then_defers ends a GNU statement expression whose block registered
// defers from `defer_start`: it computes the value into a temporary, runs the defers, then
// yields the temporary, so a defer can neither drop the value nor run before it. A fixed
// array can be neither initialised from another array nor yielded by value, so it is
// copied into the one member of a struct temporary; the caller then writes the returned
// suffix (`.v`) after the closing `})` to read that member. A value whose type has no C
// spelling cannot be held, so it is an error, returned before anything is written.
fn (mut g FlatGen) gen_block_expr_value_then_defers(value_id flat.NodeId, defer_start int) !string {
	if none_id := g.block_expr_none_value(value_id) {
		// A `none` reads nothing and has no effect, so the defers may run before it. Its own
		// type is the generic Option, not the one the context writes it as (`(?int, int)`
		// writes `__Vo_i64`), so it gets no temporary. A nested block ending in `none`
		// is run for its statements and defers first.
		if none_id != value_id {
			g.gen_expr(value_id)
			g.writeln(';')
		}
		g.gen_defers_from(defer_start)
		g.gen_expr(none_id)
		return ''
	}
	value_type := g.usable_expr_type(value_id)
	c_type := g.value_c_type(value_type)
	if c_type == 'void' {
		g.gen_expr(value_id)
		g.writeln(';')
		g.gen_defers_from(defer_start)
		return ''
	}
	if c_type.len == 0 {
		return error('no C type for the value of a block expression with a defer in ${g.cur_fn_name} (${g.cur_fn_source_file})')
	}
	if fixed := array_fixed_type(*value_type) {
		holder := g.tmp_name()
		g.write('struct { ${c_type} v; } ${holder}; memcpy(${holder}.v, ')
		g.gen_fixed_array_copy_source(value_id, types.Type(fixed))
		g.writeln(', sizeof(${holder}.v));')
		g.gen_defers_from(defer_start)
		g.write(holder)
		return '.v'
	}
	tmp := g.tmp_name()
	g.write('${c_type} ${tmp} = ')
	g.gen_expr(value_id)
	g.writeln(';')
	g.gen_defers_from(defer_start)
	g.write(tmp)
	return ''
}

// block_expr_none_value returns the `none` that `id` yields, when `id` is a `none` or a
// block whose last value is one, directly or through nested blocks.
fn (g &FlatGen) block_expr_none_value(id flat.NodeId) ?flat.NodeId {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind == .none_expr {
		return id
	}
	if node.kind != .block || node.children_count == 0 {
		return none
	}
	last_id := g.a.child(&node, node.children_count - 1)
	last := g.a.nodes[int(last_id)]
	if last.kind == .expr_stmt && last.children_count == 1 {
		return g.block_expr_none_value(g.a.child(&last, 0))
	}
	return g.block_expr_none_value(last_id)
}

fn (mut g FlatGen) gen_defers_range(start int, end int) {
	if g.defers.len == 0 {
		return
	}
	mut defer_start := start
	if defer_start < 0 {
		defer_start = 0
	}
	mut defer_end := end
	if defer_end > g.defers.len {
		defer_end = g.defers.len
	}
	if defer_start >= defer_end {
		return
	}
	cleanup_start := g.defer_cleanup_stack.len
	defer {
		g.defer_cleanup_stack.trim(cleanup_start)
	}
	mut i := defer_end
	for i > defer_start {
		i--
		defer_id := g.defers[i]
		if g.begin_defer_cleanup(defer_id) {
			g.gen_defer_at(i)
		}
	}
}

fn (mut g FlatGen) gen_defer_at(index int) {
	body_id := g.defers[index]
	is_contract := g.a.nodes[int(body_id)].value == flat.fn_contract_runtime_marker
	if is_contract && !g.in_contract_return_cleanup {
		return
	}
	mut frame := ''
	if g.cur_fn_panic_owner && !is_contract {
		frame = g.panic_frame_name(int(body_id))
		g.writeln('panic_frame_pop(&${frame});')
	}
	g.gen_defer_block(body_id, frame)
}

// note_defer_err remembers the binding of `err` that a deferred block uses. The block is
// emitted at each exit, and an `or` block there has its own `err`, which must not hide
// that binding (vlang/v#35469).
fn (mut g FlatGen) note_defer_err(body_id flat.NodeId) {
	if !g.node_contains_ident(body_id, 'err') {
		return
	}
	owner := g.local_storage_owner('err') or { return }
	g.defer_err_owners[int(body_id)] = owner.storage_key()
}

// err_decl_needs_rename reports whether the `err` declared by `decl_id` needs a C name of
// its own, because a deferred block uses another `err`.
fn (g &FlatGen) err_decl_needs_rename(decl_id flat.NodeId) bool {
	if 'err' in g.defer_capture_types {
		// The C variable `err` belongs to the declarations that a `defer(fn)` uses.
		return int(decl_id) !in g.fn_defer_err_decls
	}
	if g.defer_err_owners.len == 0 {
		return false
	}
	for body_id in g.defers {
		if int(body_id) in g.defer_err_owners {
			return true
		}
	}
	for defer_id in g.fn_defers {
		if int(g.a.child(g.a.node(defer_id), 0)) in g.defer_err_owners {
			return true
		}
	}
	return false
}

// bind_renamed_err gives the visible binding of `err` the C name `c_name`. `is_or_err` marks
// the error that an `or` block or an `if` guard declares implicitly.
fn (mut g FlatGen) bind_renamed_err(c_name string, is_or_err bool) {
	if owner := g.local_storage_owner('err') {
		g.renamed_err_by_owner[owner.storage_key()] = c_name
		if is_or_err {
			g.or_err_owners[owner.storage_key()] = true
		}
	}
}

// declare_or_err binds the `err` of an `or` block and returns its C name.
fn (mut g FlatGen) declare_or_err() string {
	g.tc.cur_scope.insert_id(flat.source_type_id('err'), 'err', g.tc.parse_type(flat.source_type_id('IError')))
	if g.err_decl_needs_rename(flat.empty_node) {
		g.bind_renamed_err(g.renamed_err_cname(), true)
	}
	return g.local_decl_cname('err')
}

// begin_err_decl binds the `err` that a declaration introduces before it is emitted, when it
// needs a C name of its own, and returns that name.
fn (mut g FlatGen) begin_err_decl(decl_id flat.NodeId, decl &flat.Node) string {
	if (g.defer_err_owners.len == 0 && g.defer_capture_types.len == 0) || decl.children_count != 2 {
		return ''
	}
	lhs_id := g.a.child(decl, 0)
	if !g.valid_node_id(lhs_id) {
		return ''
	}
	lhs := g.a.nodes[int(lhs_id)]
	if lhs.kind != .ident || lhs.value != 'err' || !g.err_decl_needs_rename(decl_id) {
		return ''
	}
	typ := if lhs.typ != 0 {
		g.parse_node_type(&lhs)
	} else {
		*g.usable_expr_type(g.a.child(decl, 1))
	}
	g.tc.cur_scope.insert_id(flat.source_type_id('err'), 'err', typ)
	c_name := g.renamed_err_cname()
	g.bind_renamed_err(c_name, decl.flags & flat.node_flag_implicit_result_error_decl != 0)
	return c_name
}

// renamed_err_cname returns a new C name for a local `err`. The number is joined to the
// renamed local, since a literal `err${...}` reads as the pattern of a function name, as
// `error`, for `cached_declarations_test.v`.
fn (mut g FlatGen) renamed_err_cname() string {
	return naming.local_rename('err') + g.tmp_name()
}

// renamed_local_cname returns the C name of an `err` that was renamed to keep the `err`
// of a deferred block visible.
@[inline]
fn (g &FlatGen) renamed_local_cname(name string) ?string {
	if g.renamed_err_by_owner.len == 0 || name != 'err' {
		return none
	}
	owner := g.local_storage_owner(name) or { return none }
	return g.renamed_err_by_owner[owner.storage_key()] or { none }
}

// collect_fn_defer_err_decls collects the declarations of `err` that a `defer(fn)` under
// `id` uses. `visible` is the declaration in effect before `id`; the result is the one in
// effect after it.
fn (mut g FlatGen) collect_fn_defer_err_decls(id flat.NodeId, visible flat.NodeId) flat.NodeId {
	if !g.valid_node_id(id) {
		return visible
	}
	node := g.a.nodes[int(id)]
	if node.kind in [.fn_decl, .c_fn_decl, .fn_literal] {
		return visible
	}
	if node.kind == .defer_stmt && node.value == 'function' {
		if visible != flat.empty_node && g.node_contains_ident(id, 'err') {
			g.fn_defer_err_decls[int(visible)] = true
		}
		return visible
	}
	mut current := visible
	for i in 0 .. node.children_count {
		current = g.collect_fn_defer_err_decls(g.a.child(&node, i), current)
	}
	if node.kind == .decl_assign {
		for i := 0; i < node.children_count; i += 2 {
			lhs_id := g.a.child(&node, i)
			if g.valid_node_id(lhs_id) && g.a.node(lhs_id).kind == .ident
				&& g.a.node(lhs_id).value == 'err' {
				return id
			}
		}
	}
	return visible
}

// deferred_err_scope returns the scope in which a deferred block has to be emitted: the
// nearest one that is outside every renamed `err` that hides the `err` of the block.
fn (g &FlatGen) deferred_err_scope(body_id flat.NodeId) &types.Scope {
	mut scope := unsafe { g.tc.cur_scope }
	key := g.defer_err_owners[int(body_id)] or { return scope }
	if g.renamed_err_by_owner.len == 0 {
		return scope
	}
	id := flat.source_type_id('err')
	for {
		owner := scope.lookup_owner_id(id) or { break }
		owner_key := owner.storage_key()
		if owner_key == key || owner_key !in g.renamed_err_by_owner {
			break
		}
		for !scope.binds_own_id(id) {
			scope = scope.parent
		}
		scope = scope.parent
	}
	return scope
}

// scope_outside_or_errs returns the nearest scope in which `err` is not the renamed error of
// an `or` block. The cleanup of a local named `err` never means that error.
fn (g &FlatGen) scope_outside_or_errs() &types.Scope {
	mut scope := unsafe { g.tc.cur_scope }
	id := flat.source_type_id('err')
	for {
		owner := scope.lookup_owner_id(id) or { break }
		if owner.storage_key() !in g.or_err_owners {
			break
		}
		for !scope.binds_own_id(id) {
			scope = scope.parent
		}
		scope = scope.parent
	}
	return scope
}

fn (mut g FlatGen) gen_deferred_stmts(body_id flat.NodeId) {
	body := g.a.nodes[int(body_id)]
	exit_scope := g.tc.cur_scope
	g.tc.cur_scope = g.deferred_err_scope(body_id)
	for i in 0 .. body.children_count {
		g.gen_node(g.a.child(&body, i))
	}
	g.tc.cur_scope = exit_scope
}

fn (mut g FlatGen) gen_defer_block(body_id flat.NodeId, frame string) {
	old_panic_frame := g.cur_panic_frame
	g.cur_panic_frame = frame
	g.writeln('{')
	g.indent++
	g.gen_deferred_stmts(body_id)
	g.indent--
	g.writeln('}')
	g.cur_panic_frame = old_panic_frame
}

// gen_fn_defers emits fn defers output for c.
fn (mut g FlatGen) gen_fn_defers() {
	if g.fn_defers.len == 0 {
		return
	}
	cleanup_start := g.defer_cleanup_stack.len
	defer {
		g.defer_cleanup_stack.trim(cleanup_start)
	}
	mut i := g.fn_defers.len
	for i > 0 {
		i--
		defer_id := g.fn_defers[i]
		if g.begin_defer_cleanup(defer_id) {
			g.gen_fn_defer_at(i)
		}
	}
}

fn (mut g FlatGen) gen_fn_defer_at(index int) {
	defer_id := g.fn_defers[index]
	defer_node := g.a.nodes[int(defer_id)]
	count_name := g.fn_defer_counts[int(defer_id)] or { '0' }
	if g.cur_fn_panic_owner && count_name != '0' {
		// One frame stands for all pending runs of the block. It stays linked
		// until the last run, so a panic in one run still runs the others.
		frame := g.panic_frame_name(int(defer_id))
		g.writeln('while (${count_name} > 0) {')
		g.indent++
		g.writeln('${count_name}--;')
		g.writeln('if (${count_name} == 0) panic_frame_pop(&${frame});')
		g.gen_defer_block(g.a.child(&defer_node, 0), frame)
		g.indent--
		g.writeln('}')
		return
	}
	iter_name := '${count_name}_i'
	g.writeln('for (int ${iter_name} = 0; ${iter_name} < ${count_name}; ${iter_name}++) {')
	g.indent++
	g.gen_deferred_stmts(g.a.child(&defer_node, 0))
	g.indent--
	g.writeln('}')
}

// gen_test_panic_frames_reset forgets the panic frames that a failed assert left
// behind, when it jumped out of a test or a hook past their deferred blocks.
fn (mut g FlatGen) gen_test_panic_frames_reset() {
	if g.uses_recover {
		g.writeln('panic_frames_reset();')
	}
}

// panic_frame_name returns the name of the panic frame of the deferred block `id` of the current
// function. The numbers count the frames of the function: node ids depend on the rest of the
// program, and gave a module with a `defer` another C text, and object, in every program.
fn (mut g FlatGen) panic_frame_name(id int) string {
	number := g.panic_frame_numbers[id] or {
		next := g.panic_frame_numbers.len
		g.panic_frame_numbers[id] = next
		next
	}
	return '_v_pf_${number}'
}

// gen_panic_owner_decl declares the local whose address tells the panic frames of
// one call of the current function apart from those of other calls. Only a
// function that defers something, in a program that calls `recover()`, has one.
fn (mut g FlatGen) gen_panic_owner_decl(defers bool) {
	g.cur_panic_frame = ''
	g.panic_frame_numbers.clear()
	g.cur_fn_panic_owner = g.uses_recover && defers
	if g.cur_fn_panic_owner {
		g.writeln('char _v_unwind_owner;')
	}
}

// node_defers reports whether the statements under `id` defer a block, not
// counting nested functions.
@[direct_array_access]
fn (g &FlatGen) node_defers(id flat.NodeId) bool {
	mut stack := [id]
	for stack.len > 0 {
		cur := stack.pop()
		if !g.valid_node_id(cur) {
			continue
		}
		node := unsafe { &g.a.nodes[int(cur)] }
		if node.kind == .defer_stmt {
			return true
		}
		if cur != id && node.kind in [.fn_decl, .c_fn_decl, .fn_literal] {
			continue
		}
		for i in 0 .. node.children_count {
			stack << g.a.child(node, i)
		}
	}
	return false
}

// gen_block_defer_panic_frame links the frame of a `defer` block that was just
// reached. Its landing pad runs the block when a panic unwinds through it.
fn (mut g FlatGen) gen_block_defer_panic_frame(body_id flat.NodeId) {
	frame := g.panic_frame_name(int(body_id))
	g.writeln('v_unwind_frame ${frame};')
	g.gen_panic_frame_link(frame, body_id, '')
	g.writeln('if (v_unwind_setjmp(${frame}.buf)) {')
	g.indent++
	g.writeln('v_unwind_reload();')
	g.gen_landing_defer_block(body_id, frame)
	g.gen_panic_landing_return(frame)
	g.indent--
	g.writeln('}')
}

// gen_fn_defer_panic_frame links the frame of a `defer(fn)` block the first
// time it is reached. The frame itself is declared at the top of the function.
// Its landing pad does one pending run of the block, and links the frame again
// while others are left, so that the unwinding comes back for each of them.
fn (mut g FlatGen) gen_fn_defer_panic_frame(defer_id flat.NodeId) {
	count_name := g.fn_defer_counts[int(defer_id)] or { return }
	frame := g.panic_frame_name(int(defer_id))
	defer_node := g.a.nodes[int(defer_id)]
	body_id := g.a.child(&defer_node, 0)
	g.writeln('if (${count_name} == 0) {')
	g.indent++
	g.gen_panic_frame_link(frame, body_id, count_name)
	g.writeln('if (v_unwind_setjmp(${frame}.buf)) {')
	g.indent++
	g.writeln('v_unwind_reload();')
	g.writeln('${count_name}--;')
	g.writeln('if (${count_name} > 0) panic_frame_relink(&${frame});')
	g.gen_landing_defer_block(body_id, frame)
	g.gen_panic_landing_return(frame)
	g.indent--
	g.writeln('}')
	g.indent--
	g.writeln('}')
}

// gen_landing_defer_block emits the landing pad's copy of a deferred block. The
// copy takes no cleanup slots: the checker records them only for the runs at
// each exit, so taking them here would shift every later block's cleanup.
fn (mut g FlatGen) gen_landing_defer_block(body_id flat.NodeId, frame string) {
	paused := g.ownership_slots_paused
	g.ownership_slots_paused = true
	g.gen_defer_block(body_id, frame)
	g.ownership_slots_paused = paused
}

fn (mut g FlatGen) gen_panic_frame_link(frame string, body_id flat.NodeId, count_name string) {
	g.writeln('${frame}.owner = &_v_unwind_owner;')
	g.writeln('${frame}.jump = v_unwind_jump;')
	g.writeln('panic_frame_push(&${frame});')
	if count_name.len > 0 {
		g.writeln('v_unwind_keep(&${count_name});')
	}
	for name in g.defer_block_locals(body_id) {
		g.writeln('v_unwind_keep(&${name});')
	}
}

// gen_panic_landing_return ends a landing pad. The unwinding goes on from
// panic_frame_done unless the panic was recovered and this was the last frame
// of the call, which then returns the zero value of its result type.
fn (mut g FlatGen) gen_panic_landing_return(frame string) {
	g.writeln('panic_frame_done(&${frame});')
	g.gen_noreturn_default_return_stmt()
}

// defer_block_locals returns the C storage of the locals that a deferred block
// reads. The landing pad of the block runs after a longjmp(), so they have to
// be kept in memory, or an optimizing C compiler may restore stale registers.
@[direct_array_access]
fn (g &FlatGen) defer_block_locals(body_id flat.NodeId) []string {
	mut names := []string{}
	mut seen := map[string]bool{}
	mut stack := [body_id]
	for stack.len > 0 {
		id := stack.pop()
		if !g.valid_node_id(id) {
			continue
		}
		node := unsafe { &g.a.nodes[int(id)] }
		if node.kind == .ident && node.value.len > 0 && node.value !in seen {
			seen[node.value] = true
			if g.ident_names_local(node.value) {
				names << g.local_storage_cname(node.value)
			}
		}
		for i in 0 .. node.children_count {
			stack << g.a.child(node, i)
		}
	}
	return names
}

// ident_names_local reports whether `name` is a parameter or a local of the
// function being emitted, the way the identifier expression decides it.
fn (g &FlatGen) ident_names_local(name string) bool {
	if g.current_param_type(name) != none {
		return true
	}
	if owner := g.tc.cur_scope.lookup_owner_id(flat.source_type_id(name)) {
		return !owner.belongs_to_scope(g.tc.file_scope)
	}
	return false
}

// local_storage_cname is the C variable that holds local `name`; for a pointer
// to the value, that is the pointer.
fn (g &FlatGen) local_storage_cname(name string) string {
	if g.local_storage_is_shared(name) {
		return g.local_cname(name)
	}
	if g.local_storage_needs_implicit_deref(name) || g.local_name_needs_global_suffix(name) {
		return g.local_decl_cname(name)
	}
	return g.local_cname(name)
}

// trim_defers transforms trim defers data for c.
fn (mut g FlatGen) trim_defers(start int) {
	if start >= g.defers.len {
		return
	}
	g.defers = g.defers[..start].clone()
	for i, scope_start in g.scope_defer_starts {
		if scope_start > start {
			g.scope_defer_starts[i] = start
		}
	}
}

// gen_ierror_from_error_call converts gen ierror from error call data for c.
fn (mut g FlatGen) gen_ierror_from_error_call(node flat.Node) {
	cpp_start := g.sb.len
	fn_node := g.a.child_node(&node, 0)
	type_id := g.ierror_type_id_for_pattern(flat.source_type_id('MessageError'))
	g.write('(IError){._typ = ${type_id}, ._object = (MessageError*)memdup(&(MessageError){.msg = ')
	if node.children_count > 1 {
		g.gen_expr(g.a.child(&node, 1))
	} else {
		g.write('_S("")')
	}
	g.write(', .code = ')
	if fn_node.value == 'error_with_code' && node.children_count > 2 {
		g.gen_expr(g.a.child(&node, 2))
	} else {
		g.write('0')
	}
	// The boxed MessageError owns the payload; semantic consumers use dynamic dispatch.
	g.write('}, sizeof(MessageError)), ._object_is_boxed = true')
	g.write('}')
	g.cpp_order_struct_initializer(cpp_start, 'IError', flat.source_type_id('IError'))
}

// gen_optional_error_from_call converts gen optional error from call data for c.
fn (mut g FlatGen) gen_optional_error_from_call(ct string, node flat.Node) {
	g.write('(${ct}){.ok = false, .err = ')
	g.gen_ierror_from_error_call(node)
	g.write('}')
}

fn (g &FlatGen) is_runtime_new_map_call(node &flat.Node) bool {
	if node.children_count < 3 {
		return false
	}
	key_size := g.a.child_node(node, 1)
	value_size := g.a.child_node(node, 2)
	return key_size.kind == .sizeof_expr && value_size.kind == .sizeof_expr
}

fn (g &FlatGen) main_runtime_shadow_call_c_name(node &flat.Node, fn_node &flat.Node) ?string {
	if fn_node.kind != .ident || g.is_runtime_new_map_call(node) {
		return none
	}
	shadow_name := g.main_runtime_shadow_fn_c_name(g.tc.cur_module, fn_node.value) or {
		return none
	}
	supplied_args := int(node.children_count) - 1
	if g.tc.cur_module.len == 0 || g.tc.cur_module == 'main' {
		if g.main_fn_decl_arg_count_matches(fn_node.value, supplied_args) {
			return shadow_name
		}
		for module_name in ['main', ''] {
			if params := g.fn_decl_param_types[fn_decl_module_key(module_name, fn_node.value)] {
				if params.len == supplied_args {
					return shadow_name
				}
			}
		}
	}
	return none
}

fn (g &FlatGen) main_fn_decl_arg_count_matches(name string, supplied_args int) bool {
	mut cur_module := ''
	for node_idx in g.top_level_nodes() {
		node := g.a.nodes[node_idx]
		match node.kind {
			.file {
				cur_module = ''
			}
			.module_decl {
				cur_module = node.value
			}
			.fn_decl {
				if cur_module !in ['', 'main'] || node.value != name {
					continue
				}
				mut param_count := 0
				for child_idx in 0 .. node.children_count {
					if g.a.child_node(&node, child_idx).kind == .param {
						param_count++
					}
				}
				if param_count == supplied_args {
					return true
				}
			}
			else {}
		}
	}
	return false
}

fn (mut g FlatGen) gen_map_mutation_call_with_loop_copyback_guard(node flat.Node, fn_name string, target_name string, resolved_target_name string) bool {
	if g.map_loop_copyback_guards.len == 0 {
		return false
	}
	is_map_delete := fn_name == 'map__delete' || target_name == 'map__delete'
		|| resolved_target_name == 'map__delete'
	is_map_set := fn_name == 'map__set' || target_name == 'map__set'
		|| resolved_target_name == 'map__set'
	if (!is_map_delete && !is_map_set) || (is_map_delete && node.children_count != 3)
		|| (is_map_set && node.children_count != 4) {
		return false
	}
	map_tmp := '__map_mut_target_${g.tmp_count}'
	g.tmp_count++
	key_tmp := '__map_mut_key_${g.tmp_count}'
	g.tmp_count++
	g.write('({ map* ${map_tmp} = ')
	g.gen_expr(g.a.child(&node, 1))
	g.write('; void* ${key_tmp} = ')
	g.gen_expr(g.a.child(&node, 2))
	mut val_tmp := ''
	if is_map_set {
		val_tmp = '__map_mut_val_${g.tmp_count}'
		g.tmp_count++
		g.write('; void* ${val_tmp} = ')
		g.gen_expr(g.a.child(&node, 3))
	}
	g.writeln(';')
	g.gen_map_loop_copyback_dirty_checks(map_tmp, key_tmp)
	if is_map_set {
		g.write('map__set(${map_tmp}, ${key_tmp}, ${val_tmp}); })')
	} else {
		g.write('map__delete(${map_tmp}, ${key_tmp}); })')
	}
	return true
}

fn (g &FlatGen) owned_capture_context_type(data_id flat.NodeId) ?types.Type {
	mut current := data_id
	for _ in 0 .. 8 {
		if int(current) < 0 || int(current) >= g.a.nodes.len {
			return none
		}
		node := g.a.nodes[int(current)]
		if node.kind in [.cast_expr, .paren] && node.children_count == 1 {
			current = g.a.child(&node, 0)
			continue
		}
		if node.kind == .prefix && node.op == .amp && node.children_count == 1 {
			context_type := types.unwrap_pointer(g.tc.resolve_type(g.a.child(&node, 0)))
			if context_type is types.Struct && flat.source_type_query(context_type.source_type_id()).has(.ctx_suffix)
				&& g.tc.ownership_type_requires_destruction(context_type) {
				return context_type
			}
		}
		return none
	}
	return none
}

fn (mut g FlatGen) gen_owned_capture_closure_create(id flat.NodeId, node flat.Node, fn_name string, target_name string, resolved_target_name string) bool {
	if node.children_count != 4
		|| !(g.is_closure_create_with_data_name(fn_name)
			|| g.is_closure_create_with_data_name(target_name)
			|| g.is_closure_create_with_data_name(resolved_target_name)) {
		return false
	}
	context_type := g.owned_capture_context_type(g.a.child(&node, 2)) or { return false }
	context_ct := g.tc.c_type(context_type)
	drop_name := '_flctxdrop_${int(id)}'
	drop_body := g.ownership_drop_value_to_string(context_type, '*ctx')
	g.add_spawn_wrapper_def('static void ${drop_name}(void* data) { ${context_ct}* ctx = (${context_ct}*)data;\n${drop_body}}')
	if g.gen_closure_wasm_create(id, node, drop_name) {
		return true
	}
	g.write('${g.closure_runtime_fn_c_name('closure_create_with_data_and_drop')}(')
	for i in 1 .. node.children_count {
		if i > 1 {
			g.write(', ')
		}
		g.gen_expr(g.a.child(&node, i))
	}
	g.write(', (void*)${drop_name})')
	return true
}

fn (g &FlatGen) trace_hook_module_name() string {
	if fn_decl_module_key('v.debug', 'before_call_hook') in g.fn_decl_ret_types {
		return 'v.debug'
	}
	return 'debug'
}

fn (g &FlatGen) trace_call_name(fn_node &flat.Node, fn_name string, target_name string, resolved_target_name string, is_fn_value bool) ?string {
	if !g.trace_calls || g.inside_trace_call {
		return none
	}
	hook_module := g.trace_hook_module_name()
	if fn_decl_module_key(hook_module, 'before_call_hook') !in g.fn_decl_ret_types
		|| fn_decl_module_key(hook_module, 'after_call_hook') !in g.fn_decl_ret_types {
		return none
	}
	if g.tc.cur_module in ['builtin', hook_module] {
		return none
	}
	if target_name.starts_with('C.') || resolved_target_name.starts_with('C.') {
		return none
	}
	if is_fn_value && fn_node.kind == .ident {
		// Function values have no declaration to qualify. Report the binding
		// used at the call site, including anonymous functions and callbacks.
		return fn_node.value
	}
	mut name := if resolved_target_name.len > 0 { resolved_target_name } else { target_name }
	if name.len == 0 && fn_node.kind == .ident
		&& g.non_generic_fn_decl_exists_in_module(fn_name, g.tc.cur_module) {
		name = qualify_name_in_module(g.tc.cur_module, fn_name)
	}
	if name.len == 0 || name.starts_with('builtin.') || name.starts_with('builtin__')
		|| name.starts_with('debug.') || name.starts_with('debug__') || name.starts_with('v.debug.')
		|| name.starts_with('v__debug__') || name.starts_with('closure.')
		|| name.starts_with('closure__') {
		return none
	}
	for candidate in [name, target_name, fn_name] {
		clean := if candidate.starts_with('builtin.') {
			candidate['builtin.'.len..]
		} else {
			candidate
		}
		// The signature index also contains C declarations from builtin/cfns.c.v.
		// Those must not hide a same-named V function from call-site tracing.
		if fn_decl_module_key('builtin', clean) in g.non_generic_fn_names_by_module {
			return none
		}
	}
	if !name.contains('.') && fn_decl_module_key(g.tc.cur_module, name) !in g.fn_decl_ret_types {
		return none
	}
	// Compiler intrinsics and unresolved function values do not have the stable
	// V function declaration needed by the tracing ABI.
	if name.starts_with('__v_')
		|| (resolved_target_name.len == 0 && fn_node.kind !in [.ident, .selector]) {
		return none
	}
	// The same holds for `value.member()` left as a selector: a builtin intrinsic
	// such as `arr.pop()`, or an fn-valued field.
	if resolved_target_name.len == 0 && fn_node.kind == .selector
		&& !g.selector_names_fn_decl(fn_node) {
		return none
	}
	return name
}

// selector_names_fn_decl reports whether an unresolved selector callee is
// `module.fn` or `Type.static_fn`, rather than a member of a value.
fn (g &FlatGen) selector_names_fn_decl(fn_node flat.Node) bool {
	if fn_node.children_count == 0 {
		return false
	}
	base := g.a.nodes[int(g.a.child(&fn_node, 0))]
	if base.kind != .ident || base.value.len == 0 {
		return false
	}
	if _ := g.local_ident_type(base.value) {
		return false
	}
	if _ := g.import_alias_module(base.value) {
		return true
	}
	if _ := g.static_method_fn_name(base.source_value_id(), fn_node.value) {
		return true
	}
	return false
}

fn (mut g FlatGen) gen_traced_call(id flat.NodeId, trace_name string) bool {
	mut ret_type := g.declared_call_return_type(id)
	if ret_type is types.Unknown {
		ret_type = g.usable_expr_type(id)
	}
	if ret_type is types.Unknown {
		return false
	}
	if ret_type is types.Void {
		// declared_call_return_type also answers void for a callee it cannot find;
		// a value-producing call must not be emitted as a void statement.
		expr_type := g.usable_expr_type(id)
		if expr_type !is types.Void && expr_type !is types.Unknown {
			return false
		}
	}
	if _ := array_fixed_type(ret_type) {
		// Fixed-array calls use a generated ABI wrapper that the surrounding
		// expression unwraps. Leave those calls direct until that wrapper is
		// represented in the semantic type.
		return false
	}
	g.inside_trace_call = true
	call_expr := g.expr_to_string(id)
	g.inside_trace_call = false
	if call_expr.len == 0 {
		return false
	}
	trace_sid := g.intern_string(trace_name)
	hook_module := g.trace_hook_module_name()
	trace_global := g.cname('${hook_module}.g_trace')
	before_hook := g.cname('${hook_module}.before_call_hook')
	after_hook := g.cname('${hook_module}.after_call_hook')
	g.write('({ if (!${trace_global}.in_hook) { ${before_hook}(_s${trace_sid}); } ')
	if ret_type is types.Void {
		g.write('${call_expr}; ')
		g.write('if (!${trace_global}.in_hook) { ${after_hook}(_s${trace_sid}); } })')
		return true
	}
	tmp := g.tmp_count
	g.tmp_count++
	g.write('${g.value_c_type(ret_type)} _trace_ret_${tmp} = ${call_expr}; ')
	g.write('if (!${trace_global}.in_hook) { ${after_hook}(_s${trace_sid}); } ')
	g.write('_trace_ret_${tmp}; })')
	return true
}

struct CIntArrayStorage {
	address string
	values  string
	length  string
}

fn (mut g FlatGen) gen_c_int_array_storage(arrays []CIntArrayStorage) {
	if arrays.len == 0 {
		return
	}
	n := g.tmp_count
	g.tmp_count++
	storage := '_cabi_array_storage_${n}'
	if arrays.len == 1 {
		item := arrays[0]
		g.write('int ${storage}[${item.length}]; int* ${item.values} = ${storage}; ')
		g.write('for (i64 i = 0; i < ${item.length}; ++i) { ${storage}[i] = (int)${item.address}[i]; } ')
		return
	}
	mut starts := []string{}
	mut ends := []string{}
	mut groups := []string{}
	mut lengths := []string{}
	for i, item in arrays {
		starts << '(uintptr_t)${item.address}'
		ends << '(uintptr_t)(${item.address} + ${item.length})'
		groups << i.str()
		lengths << item.length
	}
	prefix := '_cabi_array_${n}'
	count := arrays.len
	g.write('uintptr_t ${prefix}_starts[${count}] = {${starts.join(', ')}}; ')
	g.write('uintptr_t ${prefix}_ends[${count}] = {${ends.join(', ')}}; ')
	g.write('i64 ${prefix}_groups[${count}] = {${groups.join(', ')}}; ')
	// Capture every argument before grouping overlapping source ranges. A later
	// whole-array argument can join several earlier, disjoint row arguments.
	g.write('for (i64 i = 0; i < ${count}; ++i) { for (i64 j = 0; j < i; ++j) { ')
	g.write('if (${prefix}_starts[i] < ${prefix}_ends[j] && ${prefix}_starts[j] < ${prefix}_ends[i]) { ')
	g.write('i64 from = ${prefix}_groups[i], to = ${prefix}_groups[j]; ')
	g.write('for (i64 k = 0; k < ${count}; ++k) { if (${prefix}_groups[k] == from) ${prefix}_groups[k] = to; } } } } ')
	g.write('for (i64 i = 0; i < ${count}; ++i) { i64 group = ${prefix}_groups[i]; ')
	g.write('if (${prefix}_starts[i] < ${prefix}_starts[group]) ${prefix}_starts[group] = ${prefix}_starts[i]; ')
	g.write('if (${prefix}_ends[i] > ${prefix}_ends[group]) ${prefix}_ends[group] = ${prefix}_ends[i]; } ')
	// The union of the ranges never needs more space than their combined lengths.
	g.write('int ${storage}[${lengths.join(' + ')}]; int* ${prefix}_values[${count}]; i64 ${prefix}_used = 0; ')
	g.write('for (i64 i = 0; i < ${count}; ++i) { if (${prefix}_groups[i] != i) continue; ')
	g.write('i64 length = (${prefix}_ends[i] - ${prefix}_starts[i]) / sizeof(i64); ')
	g.write('${prefix}_values[i] = ${storage} + ${prefix}_used; ${prefix}_used += length; ')
	g.write('for (i64 j = 0; j < length; ++j) { ${prefix}_values[i][j] = (int)((i64*)${prefix}_starts[i])[j]; } } ')
	for i, item in arrays {
		g.write('int* ${item.values} = ${prefix}_values[${prefix}_groups[${i}]] + ((uintptr_t)${item.address} - ${prefix}_starts[${prefix}_groups[${i}]]) / sizeof(i64); ')
	}
}

// gen_c_call_int_out_wrap wraps a C call that passes the address of a V `int`
// (`&someint`) into a fixed `&int` parameter or a C-variadic slot. A V `int` is
// 64-bit while the C ABI expects a 32-bit `int*`, so casting the pointer would let C
// write only the low 4 bytes and leave the high bytes stale (e.g. `sscanf("%d", &a)`
// or `fonsGetAtlasSize(&w, &h)`). Instead it emits a statement-expression that copies
// the value into a temporary C `int`, passes its address, and copies the
// (sign-extended) result back after the call:
//   ({ i64* _a = &x; int _v = (int)(*_a); C_fn(&_v); *_a = _v; })
// The scalar path only rewrites `&<lvalue>` arguments (a bare pointer value may be
// null). Fixed-array arguments retain all dimensions and share converted storage
// when their source ranges overlap. Returns false — falling through to normal
// emission — when there is nothing to wrap, including the re-entrant emission where
// the out-arguments are already scheduled.
fn (mut g FlatGen) gen_c_call_int_out_wrap(id flat.NodeId, node flat.Node, callee_name string) bool {
	if node.children_count == 0 {
		return false
	}
	fn_node := g.a.child_node(&node, 0)
	is_c_call := callee_name.starts_with('C.') || fn_node.value.starts_with('C.')
	if !is_c_call {
		return false
	}
	lookup_name := if fn_node.value.starts_with('C.') { fn_node.value } else { callee_name }
	param_types := g.param_types_for(lookup_name, lookup_name.all_after_last('.'))
	c_variadic_prefix := g.c_fn_abi_variadic_prefix(callee_name, fn_node.value, param_types)
	is_c_variadic_fn := c_variadic_prefix >= 0
	is_variadic_fn := is_c_variadic_fn || (g.tc.fn_variadic[callee_name] or { false })
		|| g.fn_decl_is_variadic(callee_name, fn_node.value)
	is_untyped_variadic := is_variadic_fn && param_types.len > 0
		&& variadic_array_is_native(param_types[param_types.len - 1])
	is_native_variadic := is_c_variadic_fn || is_untyped_variadic
	typed_param_count := if is_c_variadic_fn {
		c_variadic_prefix
	} else if is_native_variadic && param_types.len > 0
		&& param_types[param_types.len - 1] is types.Array {
		param_types.len - 1
	} else {
		param_types.len
	}
	mut out_args := []flat.NodeId{}
	mut array_out_args := []flat.NodeId{}
	for i in 1 .. node.children_count {
		arg_id := g.a.child(&node, i)
		if arg_id in g.cabi_int_out_args {
			continue
		}
		if g.c_call_is_int_out_arg(arg_id, i - 1, param_types, typed_param_count, is_native_variadic) {
			out_args << arg_id
		} else if g.c_call_is_int_array_data_arg(arg_id, i - 1, param_types, typed_param_count, is_native_variadic)
			|| g.c_call_is_int_fixed_array_arg(arg_id, i - 1, param_types, typed_param_count) {
			array_out_args << arg_id
		}
	}
	if out_args.len == 0 && array_out_args.len == 0 {
		return false
	}
	mut ret_type := g.declared_call_return_type(id)
	if ret_type is types.Unknown {
		ret_type = g.usable_expr_type(id)
	}
	if ret_type is types.Unknown {
		return false
	}
	if _ := array_fixed_type(ret_type) {
		return false
	}
	g.write('({ ')
	mut copybacks := []string{}
	mut fixed_array_storage := []CIntArrayStorage{}
	for arg_id in out_args {
		n := g.tmp_count
		g.tmp_count++
		addr_tmp := '_cabi_out_addr_${n}'
		val_tmp := '_cabi_out_val_${n}'
		ptr_ct := g.value_c_type(g.usable_expr_type(arg_id))
		// Only `&<scalar lvalue>` reaches here (see c_call_is_int_out_arg), so the
		// address is a single, non-null `int` slot: copy it into a C `int`, pass its
		// address, and copy the sign-extended result back.
		g.write('${ptr_ct} ${addr_tmp} = ')
		g.gen_expr(arg_id)
		g.write('; int ${val_tmp} = (int)(*${addr_tmp}); ')
		g.cabi_int_out_args[arg_id] = '&${val_tmp}'
		copybacks << '*${addr_tmp} = ${val_tmp};'
	}
	for arg_id in array_out_args {
		n := g.tmp_count
		g.tmp_count++
		addr_tmp := '_cabi_out_array_${n}'
		val_tmp := '_cabi_out_values_${n}'
		idx_tmp := '_cabi_out_idx_${n}'
		if fixed := g.c_call_fixed_array_arg_type(arg_id) {
			dimensions := g.c_call_int_array_dimensions(types.Type(fixed))
			length := '(' + dimensions.join(') * (') + ')'
			elem_ct := g.value_c_type(types.Type(types.int_))
			addressable := g.expr_is_addressable(arg_id)
			if addressable {
				g.write('${elem_ct}* ${addr_tmp} = (${elem_ct}*)(')
				g.gen_fixed_array_data_arg(arg_id, fixed)
				g.write('); ')
			} else {
				// Copy a returned wrapper's array before its full expression ends.
				g.write('${elem_ct} ${addr_tmp}[${length}]; memmove(${addr_tmp}, ')
				g.gen_fixed_array_data_arg(arg_id, fixed)
				g.write(', sizeof(${addr_tmp})); ')
			}
			mut row_dims := ''
			for dimension in dimensions[1..] {
				row_dims += '[${dimension}]'
			}
			g.cabi_int_out_args[arg_id] = if row_dims.len > 0 {
				'(int (*)${row_dims})${val_tmp}'
			} else {
				val_tmp
			}
			if addressable {
				copybacks << 'for (i64 ${idx_tmp} = 0; ${idx_tmp} < ${length}; ++${idx_tmp}) { ${addr_tmp}[${idx_tmp}] = (${elem_ct})${val_tmp}[${idx_tmp}]; }'
			}
			fixed_array_storage << CIntArrayStorage{addr_tmp, val_tmp, length}
			continue
		}
		base_id := g.c_call_int_array_data_base(arg_id) or { continue }
		g.write('Array* ${addr_tmp} = &(')
		g.gen_expr(base_id)
		g.write('); int* ${val_tmp} = (int*)calloc(${addr_tmp}->cap, sizeof(int)); ')
		g.write('for (i64 ${idx_tmp} = 0; ${idx_tmp} < ${addr_tmp}->len; ++${idx_tmp}) { ${val_tmp}[${idx_tmp}] = (int)(((i64*)${addr_tmp}->data)[${idx_tmp}]); } ')
		g.cabi_int_out_args[arg_id] = val_tmp
		copybacks << 'for (i64 ${idx_tmp} = 0; ${idx_tmp} < ${addr_tmp}->len; ++${idx_tmp}) { ((i64*)${addr_tmp}->data)[${idx_tmp}] = (i64)${val_tmp}[${idx_tmp}]; } free(${val_tmp});'
	}
	g.gen_c_int_array_storage(fixed_array_storage)
	if ret_type is types.Void {
		g.gen_call(id, node)
		g.write('; ')
		for cb in copybacks {
			g.write('${cb} ')
		}
	} else {
		rt := g.tmp_count
		g.tmp_count++
		ret_ct := g.value_c_type(ret_type)
		g.write('${ret_ct} _cabi_out_ret_${rt} = ')
		g.gen_call(id, node)
		g.write('; ')
		for cb in copybacks {
			g.write('${cb} ')
		}
		g.write('_cabi_out_ret_${rt}; ')
	}
	g.write('})')
	for arg_id in out_args {
		g.cabi_int_out_args.delete(arg_id)
	}
	for arg_id in array_out_args {
		g.cabi_int_out_args.delete(arg_id)
	}
	return true
}

// c_call_is_int_out_arg reports whether argument `arg_id` is the address of a single
// scalar `int` lvalue targeting a C `int` out-parameter (a fixed `&int` parameter, or
// a C-variadic-tail address such as scanf's `&a`). Only `&x` / `&s.field` qualify:
// `&arr[i]`, an `[]int`.data pointer, or a forwarded pointer value may point into a
// multi-element C `int` buffer that a single temporary cannot represent — those must
// use ABI-correct `i32`/`u32` storage (a V `[N]int` no longer matches C `int[N]`).
fn (mut g FlatGen) c_call_is_int_out_arg(arg_id flat.NodeId, arg_idx int, param_types []types.Type, typed_param_count int, is_native_variadic bool) bool {
	arg_node := g.a.nodes[int(arg_id)]
	if arg_node.kind != .prefix || arg_node.op != .amp || arg_node.children_count == 0 {
		return false
	}
	if g.a.child_node(&arg_node, 0).kind == .index {
		return false
	}
	if !c_type_is_pointer_to_platform_int(unalias_type(g.usable_expr_type(arg_id))) {
		return false
	}
	if arg_idx < typed_param_count {
		return arg_idx < param_types.len
			&& c_type_is_pointer_to_platform_int(unalias_type(param_types[arg_idx]))
	}
	return is_native_variadic
}

fn c_type_is_pointer_to_platform_int(t &types.Type) bool {
	if t is types.Pointer {
		// Only V's own platform `int` (not a C typedef alias such as
		// C.ptrdiff_t / C.intptr_t / C.ssize_t / C.SQLLEN, which are pointer-
		// width on the C side) needs the 4-byte int-out copy. An alias to int
		// (e.g. `type C.x = C.ptrdiff_t`) keeps its C width, so passing its
		// address directly is correct; wrapping it in a C `int` truncates the
		// value and can corrupt memory (see issue #31429).
		if t.base_type is types.Alias {
			return false
		}
		base := unalias_type(t.base_type)
		if base is types.Primitive {
			return base.size == 0 && base.props.has(.integer) && !base.props.has(.unsigned)
		}
	}
	return false
}

fn (mut g FlatGen) c_call_is_int_fixed_array_arg(arg_id flat.NodeId, arg_idx int, param_types []types.Type, typed_param_count int) bool {
	if arg_idx >= typed_param_count || arg_idx >= param_types.len {
		return false
	}
	expected := unalias_type(param_types[arg_idx])
	if expected is types.Pointer {
		if !c_type_is_platform_int_array_storage(expected.base_type) {
			return false
		}
	} else {
		return false
	}
	fixed := g.c_call_fixed_array_arg_type(arg_id) or { return false }
	if !c_type_is_platform_int_array_storage(fixed.elem_type) {
		return false
	}
	return g.value_c_type(types.Type(types.int_)) != 'int'
}

fn (mut g FlatGen) c_call_fixed_array_arg_type(arg_id flat.NodeId) ?types.ArrayFixed {
	node := g.a.node(arg_id)
	if node.kind in [.paren, .expr_stmt] && node.children_count == 1 {
		return g.c_call_fixed_array_arg_type(g.a.child(node, 0))
	}
	if node.kind == .call {
		// A pointer parameter can annotate the call with its contextual type;
		// the declared return type still describes the array's source storage.
		if fixed := array_fixed_type(unalias_type(g.declared_call_return_type(arg_id))) {
			return fixed
		}
	}
	return array_fixed_type(unalias_type(g.usable_expr_type(arg_id)))
}

fn c_type_is_platform_int_array_storage(typ &types.Type) bool {
	clean := unalias_type(typ)
	if clean is types.ArrayFixed {
		return c_type_is_platform_int_array_storage(clean.elem_type)
	}
	if clean is types.Primitive {
		return clean.size == 0 && clean.props.has(.integer) && !clean.props.has(.unsigned)
	}
	return false
}

fn (mut g FlatGen) c_call_int_array_dimensions(typ types.Type) []string {
	mut dimensions := []string{}
	mut current := unalias_type(typ)
	for {
		if fixed := array_fixed_type(current) {
			dimensions << g.fixed_array_len_value(fixed)
			current = unalias_type(fixed.elem_type)
		} else {
			break
		}
	}
	return dimensions
}

fn (g &FlatGen) c_call_int_array_data_base(arg_id flat.NodeId) ?flat.NodeId {
	mut data_id := arg_id
	for {
		node := g.a.node(data_id)
		if node.kind in [.cast_expr, .paren] && node.children_count == 1 {
			data_id = g.a.child(node, 0)
			continue
		}
		if node.kind == .selector && node.value == 'data' && node.children_count > 0 {
			return g.a.child(node, 0)
		}
		return none
	}
	return none
}

// c_call_is_int_array_data_arg reports whether an `[]int.data` argument needs a
// temporary C `int` buffer at a C ABI boundary. The selector base must be a stable,
// addressable dynamic array so the wrapper can copy values back after the call.
fn (mut g FlatGen) c_call_is_int_array_data_arg(arg_id flat.NodeId, arg_idx int, param_types []types.Type, typed_param_count int, is_native_variadic bool) bool {
	base_id := g.c_call_int_array_data_base(arg_id) or { return false }
	if !g.expr_is_addressable(base_id) || !g.expr_is_stable_for_reuse(base_id) {
		return false
	}
	base_type := unalias_type(g.usable_expr_type(base_id))
	if base_type is types.Array {
		elem_type := unalias_type(base_type.elem_type)
		if elem_type !is types.Primitive || elem_type.size != 0
			|| !elem_type.props.has(.integer) || elem_type.props.has(.unsigned) {
			return false
		}
	} else {
		return false
	}
	if arg_idx < typed_param_count {
		return arg_idx < param_types.len
			&& c_type_is_pointer_to_platform_int(unalias_type(param_types[arg_idx]))
	}
	return is_native_variadic
}

// panic_call_reports_position reports whether a `panic()` call passes its V source
// position to the runtime. `-g` builds report every call. Other non-prod builds report
// calls outside the compiler's vlib (and vlib's own `_test.v` files), so that a panic
// names the user's .v line without debug info; `-prod` binaries keep no source paths.
fn (g &FlatGen) panic_call_reports_position(filename string) bool {
	if g.is_debug {
		return true
	}
	return filename.ends_with('_test.v') || !g.c_source_file_is_in_vlib(filename)
}

fn (mut g FlatGen) gen_builtin_panic_call(node flat.Node) {
	mut reported := false
	if g.is_debug || !g.is_prod {
		if position := g.a.source_position(node.pos) {
			if g.panic_call_reports_position(position.filename) {
				module_name := if g.tc.cur_module.len > 0 { g.tc.cur_module } else { 'main' }
				fn_name := g.cur_fn_name.all_after_last('.')
				g.write('panic_debug(${position.line}, _S("${c_escape(position.filename.replace('\\', '/'))}"), _S("${c_escape(module_name)}"), _S("${c_escape(fn_name)}"), ')
				reported = true
			}
		}
	}
	if !reported {
		g.write('v_panic(')
	}
	if node.children_count > 1 {
		arg_id := g.a.child(&node, 1)
		arg_type := g.tc.resolve_type(arg_id)
		clean_arg_type := types.unwrap_pointer(arg_type)
		if g.is_ierror_type_name(clean_arg_type.source_type_id()) {
			g.write('IError__str(')
			arg_expr := g.expr_to_string(arg_id)
			if arg_expr.starts_with('&') {
				g.write(arg_expr[1..])
			} else {
				g.write(arg_expr)
			}
			g.write(')')
		} else {
			g.gen_expr(arg_id)
		}
	}
	g.write(')')
}

// call_ident_cast_type_name preserves bare-type priority without repeating its
// declaration probes or qualifying local function values.
@[inline]
fn (g &FlatGen) call_ident_cast_type_name(name string, is_local_fn_value bool) ?string {
	if is_local_fn_value || !g.ident_may_name_type(name) {
		return none
	}
	name_id := flat.source_type_id(name)
	if g.tc.type_aliases.contains(name_id) || name_id in g.tc.structs || name_id in g.tc.enum_names
		|| g.tc.sum_types.contains(name_id) || name_id in g.tc.interface_names {
		return name
	}
	qualified_qname_id := g.tc.qualify_type_name(name_id)
	qname := flat.source_type_name(qualified_qname_id)
	if qname != name && (g.tc.type_aliases.contains(qualified_qname_id) || qualified_qname_id in g.tc.structs
		|| qualified_qname_id in g.tc.enum_names || g.tc.sum_types.contains(qualified_qname_id)
		|| qualified_qname_id in g.tc.interface_names) {
		return qname
	}
	return none
}

// gen_call emits call output for c.
@[direct_array_access]
fn (mut g FlatGen) gen_call(id flat.NodeId, node &flat.Node) {
	old_expected := g.expected_expr_type
	if old_expected is types.MultiReturn {
		// The enclosing tuple describes the call's result, not its receiver or arguments.
		g.expected_expr_type = types.void_
	}
	defer {
		g.expected_expr_type = old_expected
	}
	mut fn_node := g.a.child_node(node, 0)
	callee_name := g.call_target_name(g.a.child(node, 0))
	if callee_name == '__v3_packed_array_str' && node.children_count == 2 {
		arg := g.a.child(node, 1)
		if arr := array_fixed_type(g.usable_expr_type(arg)) {
			mut visits := []InterfaceStringifyVisit{}
			if result := g.interface_fixed_array_str_expr(arr, g.expr_to_string(arg), mut visits) {
				g.write(result)
				return
			}
		}
	}
	if fn_node.kind == .ident && node.children_count in [2, 3]
		&& callee_name.len > 6 && callee_name[0] in [`i`, `u`]
		&& callee_name[1].is_digit() && callee_name.contains('__') {
		// Width-specific printers are generated with the carrier types. Their
		// receivers have no ordinary V method declaration to infer arguments from.
		if flat.is_custom_integer_name(callee_name.all_before('__'))
			&& callee_name.all_after('__') in ['str', 'str_base', 'hex', 'bin'] {
			g.write(callee_name + '(')
			g.gen_expr(g.a.child(node, 1))
			if node.children_count == 3 {
				g.write(', ')
				g.gen_expr(g.a.child(node, 2))
			}
			g.write(')')
			return
		}
	}
	mut target_name := callee_name
	checker_resolved_name := g.resolved_call_name(id)
	mut resolved_target_name := checker_resolved_name or { '' }
	if fn_node.kind == .ident && node.pos.is_valid() && g.tc.cur_module == 'main'
		&& g.tc.cur_file.ends_with('.vsh') {
		if g.file_declares_fn(id, fn_node.value) {
			target_name = fn_node.value
			resolved_target_name = fn_node.value
		} else if selected := g.selective_import_call_key_in_file(fn_node.value, g.tc.cur_file) {
			target_name = selected
			resolved_target_name = selected
		}
	}
	fn_name := if fn_node.kind == .selector && fn_node.value in ['error', 'error_with_code'] {
		target_name
	} else {
		fn_node.value
	}
	callee_fn_value_params := g.fn_value_call_param_types(g.a.child(node, 0))
	callee_is_fn_value := callee_fn_value_params != none
	if node.children_count == 2 && target_name.len in [12, 13] && !callee_is_fn_value
		&& target_name in ['string.bytes', 'string__bytes']
		&& g.gen_temporary_bytes_chain(node, resolved_target_name) {
		return
	}
	if !callee_is_fn_value && g.gen_builder_interpolation_call(node, target_name, resolved_target_name) {
		return
	}
	// An unqualified panic() in a module that declares its own panic (such as
	// a log.panic() Logger) resolves to that function, not to the builtin.
	calls_module_panic := fn_name == 'panic' && ((resolved_target_name.contains('.')
		&& resolved_target_name != 'builtin.panic')
		|| g.tc.module_declares_fn(g.tc.cur_module, fn_name))
	if fn_node.kind == .ident && !callee_is_fn_value && !calls_module_panic
		&& (fn_name == 'panic' || target_name == 'builtin.panic'
			|| resolved_target_name == 'builtin.panic') {
		g.gen_builtin_panic_call(node)
		return
	}
	// `recover()` directly in a deferred block asks whether the panic runs that block.
	if fn_node.kind == .ident && !callee_is_fn_value && fn_name == 'recover'
		&& node.children_count == 1 && g.cur_panic_frame.len > 0
		&& resolved_target_name in ['recover', 'builtin.recover'] {
		g.write('panic_recover_frame(&${g.cur_panic_frame})')
		return
	}
	if g.gen_lowered_enum_autostr_pointer_call(id, node, fn_node) {
		return
	}
	if fn_node.kind == .selector && node.children_count == 2 && target_name.starts_with('C.') {
		if target_type_id := flat.source_type_existing_id(target_name) {
			if g.tc.c_type_cast_name_known(target_type_id) {
				arg_id := g.a.child(node, 1)
				arg_type := unalias_type(g.usable_expr_type(arg_id))
				if target_type_id in g.tc.c_fn_referenced_types && target_type_id !in g.tc.structs
					&& arg_type is types.Struct && flat.source_type_query(arg_type.source_type_id()).has(.c_prefix) {
					// The header may make both native names aliases of one struct.
					// Initialization is valid for that case and still converts scalar
					// typedefs; a C cast to a struct is a nonportable extension.
					g.write('((${g.direct_call_name(target_name)}[1]){')
					g.gen_expr(arg_id)
					g.write('})[0]')
				} else {
					g.write('(${g.direct_call_name(target_name)})(')
					g.gen_expr(arg_id)
					g.write(')')
				}
				return
			}
		}
	}
	if g.gen_c_va_macro_call(node, target_name, resolved_target_name) {
		return
	}
	if g.callstack && g.gen_callstack_call(id, node, fn_node, target_name, resolved_target_name) {
		return
	}
	if trace_name := g.trace_call_name(fn_node, fn_name, target_name, resolved_target_name, callee_is_fn_value) {
		if g.gen_traced_call(id, trace_name) {
			return
		}
	}
	if g.gen_c_call_int_out_wrap(id, node, callee_name) {
		return
	}
	if fn_node.kind == .ident && fn_name == '__alignof__' && node.children_count == 2 {
		arg := g.a.child_node(node, 1)
		if arg.kind == .sizeof_expr && arg.children_count == 0 {
			g.write('V_ALIGNOF(${g.sizeof_target(arg.source_value_id())})')
			return
		}
	}
	if fn_node.kind == .ident && fn_name == 'v_heap_array' && node.children_count == 2 {
		arg_id := g.a.child(node, 1)
		arg_type := types.unwrap_pointer(g.usable_expr_type(arg_id))
		if arg_type is types.Array {
			g.write('v_heap_array(')
			g.gen_expr_with_expected_type(arg_id, arg_type)
			g.write(')')
			return
		}
	}
	if fn_node.kind == .ident && fn_name == '__v_closure_current_data' {
		g.write('${g.closure_runtime_state_c_name()}.closure_get_data()')
		return
	}
	if fn_node.kind == .ident && fn_name.starts_with('fn_ptr:') && node.children_count == 2 {
		g.write('(${g.resolve_fn_ptr_type(fn_name)})(')
		g.gen_expr(g.a.child(node, 1))
		g.write(')')
		return
	}
	if fn_node.kind == .selector && fn_node.value == 'value'
		&& !g.call_callee_is_module_selector(node) {
		if fn_type := fn_type_from(g.usable_expr_type(g.a.child(node, 0))) {
			g.gen_expr(g.a.child(node, 0))
			g.write('(')
			for i in 1 .. node.children_count {
				if i > 1 {
					g.write(', ')
				}
				arg_id := g.a.child(node, i)
				if i - 1 < fn_type.params.len {
					g.gen_arg_for_expected_type(arg_id, fn_type_effective_param(fn_type, i - 1))
				} else {
					g.gen_expr(arg_id)
				}
			}
			g.write(')')
			return
		}
	}
	if node.children_count == 3 && (target_name == 'string__eq' || fn_name == 'string__eq') {
		lhs_id := g.a.child(node, 1)
		rhs_id := g.a.child(node, 2)
		if g.expr_is_non_string_scalar_value(lhs_id) || g.expr_is_non_string_scalar_value(rhs_id) {
			g.write('(')
			g.gen_expr(lhs_id)
			g.write(' == ')
			g.gen_expr(rhs_id)
			g.write(')')
			return
		}
	}
	if target_name in ['array.pointers', '__v_fixed_array_pointers']
		|| fn_name in ['array.pointers', '__v_fixed_array_pointers'] {
		if node.children_count > 1 {
			arg_id := g.a.child(node, 1)
			g.gen_array_pointers_expr(arg_id, g.usable_expr_type(arg_id) is types.Pointer)
		} else {
			g.write('array_new(sizeof(voidptr), 0, 0)')
		}
		return
	}
	if g.gen_fixed_array_get_call(node, fn_name, target_name) {
		return
	}
	if fn_name == '__v_isreftype' || target_name == '__v_isreftype' {
		g.write(if g.isreftype_call(node) { 'true' } else { 'false' })
		return
	}
	if target_name.starts_with('C.') || resolved_target_name.starts_with('C.') {
		if shadow_name := g.main_runtime_shadow_call_c_name(node, fn_node) {
			g.write(shadow_name)
			g.write('(')
			g.gen_call_args_for_callee('main.${fn_name}', node, 1, callee_name, callee_fn_value_params)
			g.write(')')
			return
		}
	}
	if g.gen_owned_capture_closure_create(id, node, fn_name, target_name, resolved_target_name) {
		return
	}
	if g.closure_wasm_pool_calls.len > 0 && g.gen_closure_wasm_create(id, node, '') {
		return
	}
	// Generic templates are transformed before their concrete type arguments are
	// known. A builtin print call can therefore reach cgen with an unconverted `T`
	// argument that monomorphization has since made concrete. Stringify that final
	// value here, using the same recursive conversion used by implicit interface
	// stringification, instead of passing a scalar directly to `println(string)`.
	if node.children_count == 2 && fn_name in ['println', 'eprintln', 'print', 'eprint']
		&& (resolved_target_name.len == 0 || resolved_target_name == fn_name
			|| resolved_target_name == 'builtin.${fn_name}') {
		arg_id := g.a.child(node, 1)
		arg_type := g.usable_expr_type(arg_id)
		if g.interface_unaliased_type(arg_type) !is types.String {
			arg_expr := g.expr_to_string(arg_id)
			mut stringify_stack := []InterfaceStringifyVisit{}
			if str_expr := g.interface_implicit_str_expr(arg_type, arg_expr, false, mut stringify_stack) {
				g.write(fn_name)
				g.write('(')
				g.write(str_expr)
				g.write(')')
				return
			}
		}
	}
	// Ownership lowering appends calls after checking, while a generic builtin
	// drop specialized inside another module can retain its original source
	// position. Recognize both forms by their resolved/synthetic names.
	if node.children_count == 3 && !node.pos.is_valid()
		&& fn_name == '__v_replace_pointer_sum' && g.gen_sum_pointer_replacement(node) {
		return
	}
	mut is_ownership_drop := false
	if !callee_is_fn_value {
		is_ownership_drop = (!node.pos.is_valid() && ownership_synthetic_drop_name(fn_name))
			|| g.ownership_drop_intrinsic_name(fn_name)
			|| (target_name.len > 0 && g.ownership_drop_intrinsic_name(target_name))
			|| (g.tc.cur_module == 'builtin' && ownership_synthetic_drop_name(fn_name))
			|| (resolved_target_name.len > 0
				&& g.ownership_drop_intrinsic_name(resolved_target_name))
	}
	if node.children_count == 2 && is_ownership_drop {
		arg_id := g.a.child(node, 1)
		arg_type := g.usable_expr_type(arg_id)
		g.writeln('({')
		g.indent++
		mut expr := ''
		if g.expr_is_addressable(arg_id) {
			if g.expr_is_stable_for_reuse(arg_id) {
				expr = g.expr_to_string(arg_id)
			} else {
				tmp := g.tmp_count
				g.tmp_count++
				ct := g.value_c_type(arg_type)
				g.write('${ct}* _drop_owned_ref${tmp} = &(')
				g.gen_expr(arg_id)
				g.writeln(');')
				expr = '*_drop_owned_ref${tmp}'
			}
		} else {
			tmp := g.tmp_count
			g.tmp_count++
			ct := g.value_c_type(arg_type)
			g.write('${ct} _drop_owned_value${tmp} = ')
			g.gen_expr(arg_id)
			g.writeln(';')
			expr = '_drop_owned_value${tmp}'
		}
		g.gen_ownership_drop_value(arg_type, expr, 0)
		g.indent--
		g.write('})')
		return
	}
	if node.children_count == 2 && resolved_target_name.len == 0
		&& target_name == '__v_clone_owned_ierror' {
		g.gen_ownership_clone_ierror(g.a.child(node, 1))
		return
	}
	if g.gen_map_mutation_call_with_loop_copyback_guard(node, fn_name, target_name, resolved_target_name) {
		return
	}
	if fn_node.kind == .index && fn_node.value != 'range' && !g.index_callee_is_local_value(fn_node) {
		runtime_start := 1
		arg_count := int(node.children_count) - runtime_start
		mut specialized_name := ''
		if target_name.contains('.') {
			if specialized := g.specialized_generic_method_name_for_call_with_arg_count(id, target_name, arg_count) {
				specialized_name = specialized
			}
		}
		if specialized_name.len == 0 {
			if specialized := g.specialized_generic_plain_fn_name_for_explicit_call(id, fn_node, target_name) {
				specialized_name = specialized
			}
		}
		if specialized_name.len == 0 {
			if specialized := g.specialized_generic_plain_fn_name_for_call(id, node, target_name) {
				specialized_name = specialized
			}
		}
		if specialized_name.len > 0 {
			g.write_macro_safe_v_function_name(g.direct_call_name(specialized_name))
			g.write('(')
			g.gen_call_args_for_callee(specialized_name, node, runtime_start, callee_name, callee_fn_value_params)
			g.write(')')
			return
		}
		// `cb[T]()` calls a local closure with explicit type arguments: the arguments
		// only typed the closure, so call the value itself (not `(cb[T])()`).
		base_id := g.a.child(fn_node, 0)
		base := g.a.nodes[int(base_id)]
		if base.kind == .ident && !base.value.contains('.') {
			if local_type := g.local_ident_type(base.value) {
				if _ := fn_type_from(unalias_type(local_type)) {
					g.gen_expr(base_id)
					g.write('(')
					g.gen_call_args_for_callee(fn_name, node, runtime_start, callee_name, callee_fn_value_params)
					g.write(')')
					return
				}
			}
		}
	}
	if node.children_count == 2 && (call_name_is_isnil(fn_name, target_name)
		|| call_name_is_isnil(resolved_target_name, '')) {
		// ARC forbids passing an Objective-C pointer through isnil's void* parameter.
		// Compare the original pointer directly without changing its ownership.
		arc_nil_check := '-fobjc-arc' in g.c_flags
		g.write(if arc_nil_check { '((' } else { 'isnil(' })
		arg_id := g.a.child(node, 1)
		arg_node := g.a.nodes[int(arg_id)]
		if !g.gen_isnil_fn_value_arg(arg_id, arg_node) {
			if arg_node.kind == .ident || cgen_type_is_pointer_like(g.body_resolve_type(arg_id)) {
				g.gen_expr(arg_id)
			} else {
				g.gen_call_args_for_callee('isnil', node, 1, callee_name, callee_fn_value_params)
			}
		}
		g.write(if arc_nil_check { ') == 0)' } else { ')' })
		return
	}
	if node.children_count >= 2 && (fn_name == 'sync__Channel__close'
		|| target_name == 'sync__Channel__close'
		|| target_name == 'C.sync__Channel__close'
		|| resolved_target_name == 'sync__Channel__close') {
		g.write('sync__Channel__close(')
		g.gen_expr(g.a.child(node, 1))
		if node.children_count > 2 {
			g.write(', ')
			g.gen_expr(g.a.child(node, 2))
		} else {
			g.write(', array_new(sizeof(IError), 0, 0)')
		}
		g.write(')')
		return
	}
	if resolved_target_name == 'chan.close' && fn_node.kind == .selector {
		g.gen_channel_close_call(g.a.child(fn_node, 0), node)
		return
	}
	if fn_node.kind == .selector && g.gen_channel_try_call(node, fn_node) {
		return
	}
	if fn_node.kind == .selector && g.gen_compiler_default_free_call(fn_node, resolved_target_name) {
		return
	}
	// C.free must keep the C allocation family even after an aligned pointer cast.
	// A bare `free` can also be another module's selectively imported function
	// (`import m { free }`): only a call the checker resolved to the builtin is
	// rewritten.
	calls_builtin_free := if resolved_target_name.len > 0 {
		resolved_target_name in ['free', 'builtin.free']
	} else {
		target_name in ['free', 'builtin.free']
	}
	if calls_builtin_free && node.children_count == 2 {
		arg_id := g.a.child(node, 1)
		arg_type := g.usable_expr_type(arg_id)
		clean_type := types.unwrap_pointer(arg_type)
		if _ := array_like_type(clean_type) {
			g.write('array__free(')
			if arg_type !is types.Pointer {
				g.write('&')
			}
			g.gen_expr(arg_id)
			g.write(')')
			return
		}
		if g.pointer_free_needs_aligned_free(arg_type) {
			g.write('v_aligned_free(')
			g.gen_expr(arg_id)
			g.write(')')
			return
		}
	}
	if g.is_veb_json_result_call(fn_node) {
		g.gen_default_value_for_type(g.call_default_return_type(id))
		return
	}
	if g.is_missing_middleware_use_call(fn_node) {
		g.write('0')
		return
	}
	if fn_node.kind == .selector && fn_node.value == 'str' {
		base_id := g.a.child(fn_node, 0)
		base_node := g.a.node(base_id)
		raw_base_type := g.usable_expr_type(base_id)
		base_type := if base_node.kind == .ident && raw_base_type !is types.Pointer
			&& g.local_pointer_alias_source(base_node.value) != none {
			types.Type(types.Pointer{
				base_type: raw_base_type
			})
		} else {
			*raw_base_type
		}
		clean_type := concrete_receiver_type(base_type)
		if base_type is types.Pointer && clean_type is types.Struct {
			method_name := g.resolve_method_name(clean_type.source_type_id(), fn_node.value)
			if method_name.len > 0
				&& !g.method_decl_receiver_wants_ptr(method_name, method_name, method_name) {
				mut stack := []InterfaceStringifyVisit{}
				base_expr := g.expr_to_string(base_id)
				if pointer_str := g.interface_pointer_str_expr(base_type.base_type, base_expr, true, mut stack) {
					g.write(pointer_str)
					return
				}
			}
		}
		if clean_type is types.Enum {
			if _ := g.enum_receiver_method_name(clean_type, fn_node.value) {
				// Let normal method call generation handle custom enum str methods.
			} else {
				g.gen_enum_str_call(fn_node, clean_type)
				return
			}
		}
	}
	if fn_node.kind == .selector && fn_node.value == 'close' {
		base_id := g.a.child(fn_node, 0)
		base_type := g.body_resolve_type(base_id)
		if cgen_is_channel_close_receiver_type(base_type) {
			g.gen_channel_close_call(base_id, node)
			return
		}
	}
	if fn_node.kind == .selector {
		if g.gen_flag_enum_zero_call(id, fn_node, node) {
			return
		}
		if g.gen_flag_enum_from_call(id, fn_node, node) {
			return
		}
	}
	if target_name.starts_with('C.') {
		if shadow_name := g.main_runtime_shadow_call_c_name(node, fn_node) {
			g.write(shadow_name)
			g.write('(')
			g.gen_call_args_for_callee('main.${fn_name}', node, 1, callee_name, callee_fn_value_params)
			g.write(')')
			return
		}
		g.write(g.direct_call_name_for_call(id, target_name))
		g.write('(')
		g.gen_call_args_for_callee(target_name, node, 1, callee_name, callee_fn_value_params)
		g.write(')')
		return
	}
	if g.gen_transformed_method_ident_call(id, node, fn_node) {
		return
	}
	if const_target := g.const_fn_call_target_name(fn_node) {
		emitted_target := g.direct_call_name_for_call(id, const_target)
		g.write_macro_safe_v_function_name(emitted_target)
		g.write('(')
		g.gen_call_args_for_callee(emitted_target, node, 1, callee_name, callee_fn_value_params)
		g.write(')')
		return
	}
	if resolved_module_call := g.selector_module_call_name(id, fn_node, node) {
		call_args_name := if specialized := g.specialized_generic_plain_fn_name_for_call(id, node, resolved_module_call) {
			specialized
		} else {
			resolved_module_call
		}
		emitted_name := g.direct_call_name_for_call_node(id, node, call_args_name)
		g.write_macro_safe_v_function_name(emitted_name)
		g.write('(')
		g.gen_call_args_for_callee(call_args_name, node, g.selector_module_call_arg_start(fn_node, node), callee_name, callee_fn_value_params)
		g.write(')')
		return
	}
	if resolved_module_call := g.target_module_call_name(target_name, node) {
		call_args_name := if specialized := g.specialized_generic_plain_fn_name_for_call(id, node, resolved_module_call) {
			specialized
		} else {
			resolved_module_call
		}
		emitted_name := g.direct_call_name_for_call_node(id, node, call_args_name)
		g.write_macro_safe_v_function_name(emitted_name)
		g.write('(')
		g.gen_call_args_for_callee(call_args_name, node, g.target_module_call_arg_start(target_name, node), callee_name, callee_fn_value_params)
		g.write(')')
		return
	}
	// Monomorphization's concrete callee is authoritative. A transformed clone can
	// retain the template's resolved-call entry, whose alias-erased specialization
	// (`Bar`) must not replace an explicit alias specialization (`BarAlias`).
	if fn_node.kind == .ident && fn_name in g.tc.specialized_generic_fns && !callee_is_fn_value {
		emitted_name := g.direct_call_name_for_call_node(id, node, fn_name)
		g.write_macro_safe_v_function_name(emitted_name)
		g.write('(')
		g.gen_call_args_for_callee(fn_name, node, 1, callee_name, callee_fn_value_params)
		g.write(')')
		return
	}
	if resolved := checker_resolved_name {
		if arg_start := g.resolved_selector_module_arg_start(resolved, node) {
			emitted_resolved := g.direct_call_name_for_call_node(id, node, resolved)
			g.write_macro_safe_v_function_name(emitted_resolved)
			g.write('(')
			g.gen_call_args_for_callee(resolved, node, arg_start, callee_name, callee_fn_value_params)
			g.write(')')
			return
		}
		if !(fn_node.kind == .ident && g.resolved_name_is_generic_plain(resolved)
			&& g.plain_concrete_fn_name_shadows_generic(fn_node.value) && resolved != fn_node.value)
			&& !callee_is_fn_value && g.selector_call_can_emit_direct(resolved, node) {
			// Comptime expansion can clone one generic call site for fields of different
			// concrete types while retaining the first clone's resolved name. Re-infer a
			// plain generic from the current clone's arguments before trusting that name.
			resolved_for_call := if fn_node.kind == .ident {
				g.specialized_generic_plain_fn_name_for_call(id, node, fn_node.value) or {
					resolved
				}
			} else {
				resolved
			}
			emitted_resolved := g.direct_call_name_for_call_node(id, node, resolved_for_call)
			g.write_macro_safe_v_function_name(emitted_resolved)
			g.write('(')
			g.gen_call_args_for_callee(resolved_for_call, node, 1, callee_name, callee_fn_value_params)
			g.write(')')
			return
		}
	}
	dispatch_name := if callee_is_fn_value || calls_module_panic
		|| (fn_name in ['error', 'error_with_code'] && !g.expr_is_error_call(id)) {
		// User modules can declare ordinary functions with the builtin error
		// and panic names. Only a call resolved to builtin gets builtin lowering.
		''
	} else {
		fn_name
	}
	match dispatch_name {
		'array_new' {
			g.write('array_new(')
			source_file := g.node_source_file(node)
			for i in 1 .. node.children_count {
				if i > 1 {
					g.write(', ')
				}
				arg_id := g.a.child(node, i)
				arg_node := g.a.nodes[int(arg_id)]
				if i == 1 {
					arg_expr := g.expr_to_string(arg_id)
					if raw_sizeof := raw_sizeof_arg_value(arg_expr) {
						if alias_target := g.import_alias_sizeof_target_in_file(flat.source_type_id(raw_sizeof), g.node_source_file(&arg_node)) {
							g.write('sizeof(${alias_target})')
						} else if raw_sizeof_needs_normalization(raw_sizeof) {
							g.write('sizeof(${g.sizeof_target_in_file(flat.source_type_id(raw_sizeof), source_file)})')
						} else {
							g.write(arg_expr)
						}
					} else {
						g.write(arg_expr)
					}
				} else if arg_node.kind == .sizeof_expr {
					g.gen_expr(arg_id)
				} else if raw_sizeof := raw_sizeof_arg_value(arg_node.value_text()) {
					if raw_sizeof_needs_normalization(raw_sizeof) {
						g.write('sizeof(${g.sizeof_target_in_file(flat.source_type_id(raw_sizeof), source_file)})')
					} else {
						g.gen_expr(arg_id)
					}
				} else {
					g.gen_expr(arg_id)
				}
			}
			g.write(')')
			return
		}
		'new_map' {
			if g.is_runtime_new_map_call(node) {
				if flat.source_type_shape(node.typ).has(.map_type) {
					map_type := g.parse_node_type(node)
					if map_type is types.Map {
						g.write_new_map(map_type.key_type, map_type.value_type)
						return
					}
				}
				// Alias map types do not expose their underlying map type here. Keep the
				// synthesized runtime call instead of resolving it as a user `new_map`.
				g.write('new_map(')
				for i in 1 .. node.children_count {
					if i > 1 {
						g.write(', ')
					}
					g.gen_expr(g.a.child(node, i))
				}
				g.write(')')
				return
			}
			mut call_args_name := fn_name
			call_name := if user_name := g.main_runtime_shadow_call_c_name(node, fn_node) {
				call_args_name = 'main.${fn_name}'
				user_name
			} else if resolved_target_name.len > 0 && resolved_target_name != fn_name {
				call_args_name = resolved_target_name
				g.direct_call_name_for_call_node(id, node, resolved_target_name)
			} else {
				g.direct_call_name_for_call_node(id, node, fn_name)
			}
			g.write_macro_safe_v_function_name(call_name)
			g.write('(')
			g.gen_call_args_for_callee(call_args_name, node, 1, callee_name, callee_fn_value_params)
			g.write(')')
			return
		}
		'panic' {
			g.gen_builtin_panic_call(node)
			return
		}
		'error' {
			if g.is_ierror_type_name(g.expected_expr_type.source_type_id()) {
				g.gen_ierror_from_error_call(node)
			} else if unalias_type(g.cur_fn_ret) is types.ResultType {
				ct := g.optional_type_name(g.cur_fn_ret)
				g.gen_optional_error_from_call(ct, node)
			} else {
				g.gen_ierror_from_error_call(node)
			}
			return
		}
		'error_with_code' {
			if g.is_ierror_type_name(g.expected_expr_type.source_type_id()) {
				g.gen_ierror_from_error_call(node)
			} else if unalias_type(g.cur_fn_ret) is types.ResultType {
				ct := g.optional_type_name(g.cur_fn_ret)
				g.gen_optional_error_from_call(ct, node)
			} else {
				g.gen_ierror_from_error_call(node)
			}
			return
		}
		else {
			mut is_method := false
			mut is_c_call := false
			mut method_name := ''
			mut base_id := flat.NodeId(0)
			mut emitted_callee_name := ''
			mut emitted_param_name := ''
			if g.is_explicit_generic_method_call_selector(fn_node, resolved_target_name, target_name) {
				fn_node = g.a.child_node(fn_node, 0)
			}
			if fn_node.kind == .selector {
				base := g.a.child_node(fn_node, 0)
				base_is_local := if base.kind == .ident {
					g.selector_base_is_value(base.value)
				} else {
					false
				}
				if base.kind == .ident && base.value == 'C' {
					g.write(g.direct_call_name('C.${fn_node.value}'))
					is_c_call = true
				} else if g.is_flag_enum_method(fn_node) {
					g.gen_flag_enum_call(node)
					return
				} else if base.kind == .ident && !base_is_local && g.has_import_alias(base.value) {
					mod := g.import_alias_module(base.value) or { '' }
					full_name := '${mod}.${fn_node.value}'
					full_type_id := flat.source_type_existing_id(full_name) or { u32(0) }
					if full_type_id != 0 && (g.tc.type_aliases.contains(full_type_id) || full_type_id in g.tc.structs
						|| full_type_id in g.tc.enum_names || g.tc.sum_types.contains(full_type_id)
						|| full_type_id in g.tc.interface_names) {
						target_type := g.tc.parse_type(full_type_id)
						if target_type is types.Interface && node.children_count > 1 {
							g.gen_expr_with_expected_type(g.a.child(node, 1), target_type)
						} else if target_type is types.SumType && node.children_count > 1 {
							g.gen_sum_cast_expr(target_type, g.a.child(node, 1))
						} else {
							mut ct := g.tc.c_type(target_type)
							if ct.starts_with('fn_ptr:') {
								ct = g.resolve_fn_ptr_type(ct)
							}
							g.write('(${ct})(')
							for i in 1 .. node.children_count {
								if i > 1 {
									g.write(', ')
								}
								g.gen_expr(g.a.child(node, i))
							}
							g.write(')')
						}
						return
					}
					g.write_macro_safe_v_function_name(g.cname(full_name))
					g.write('(')
					g.gen_call_args_for_callee(full_name, node, 1, callee_name, callee_fn_value_params)
					g.write(')')
					return
				} else if base.kind == .ident && !base_is_local
					&& g.static_method_fn_name(base.source_value_id(), fn_node.value) != none {
					// `Type.method(...)` where the base ident names a (possibly
					// imported) type, not a value — e.g. `Animation.load(path)` inside
					// the type's own module. Resolve to the module-qualified static fn.
					static_fn := g.static_method_fn_name(base.source_value_id(), fn_node.value) or { '' }
					g.write_macro_safe_v_function_name(g.direct_call_name(static_fn))
					g.write('(')
					// Lower the arguments through the ordinary call path so a static method
					// parameter that needs coercion — option/result wrapping, fn-pointer alias
					// callbacks, sum variants, fixed-array decay, variadic/`@[params]` handling —
					// is emitted against its expected type, not as the raw expression.
					g.gen_call_args_for_callee(static_fn, node, 1, callee_name, callee_fn_value_params)
					g.write(')')
					return
				} else if base.kind == .selector {
					inner := g.a.child_node(base, 0)
					base_is_declared_value := g.tc.selector_value_type(base) != none
					inner_is_local := if inner.kind == .ident {
						(g.tc.cur_scope.lookup_id(inner.name_id()) or { cgen_void_type }) !is types.Void
					} else {
						false
					}
					if inner.kind == .ident && !inner_is_local && !base_is_declared_value {
						if mod := g.import_alias_module(inner.value) {
							// `mod.Type.method(...)` is a static method of an imported type. Its
							// declaration is emitted under the static fn key, not `mod__Type__method`.
							// Cgen meets the raw selector form in imported struct field defaults.
							mut full_name := '${mod}.${base.value}.${fn_node.value}'
							if static_fn := g.static_method_fn_name(flat.source_type_id('${mod}.${base.value}'),
								fn_node.value)
							{
								full_name = static_fn
								g.write_macro_safe_v_function_name(g.direct_call_name(static_fn))
							} else {
								g.write_macro_safe_v_function_name(g.cname(full_name))
							}
							g.write('(')
							g.gen_call_args_for_callee(full_name, node, 1, callee_name, callee_fn_value_params)
							g.write(')')
							return
						}
					}
					{
						base_type := g.receiver_base_type(g.a.child(fn_node, 0))
						clean_type := concrete_receiver_type(base_type)
						if g.gen_thread_wait_call(fn_node) {
							return
						}
						if g.gen_interface_method_call(node, fn_node, base_type) {
							return
						}
						if g.gen_fn_field_call(node, fn_node, base_type) {
							return
						}
						if arr := array_like_type(clean_type) {
							g.gen_array_method_call(node, fn_node, arr)
							return
						}
						if clean_type is types.ArrayFixed && fn_node.value == 'bytestr' {
							g.write('u8__vstring_with_len((u8*)')
							g.gen_expr(g.a.child(fn_node, 0))
							len_expr := g.fixed_array_len_value(clean_type)
							g.write(', ${len_expr})')
							return
						}
						if g.gen_pointer_builtin_method_call(node, fn_node, base_type) {
							return
						}
						if clean_type is types.Map {
							if fn_node.value == 'str' {
								g.gen_map_str_expr(g.a.child(fn_node, 0), base_type)
								return
							} else if fn_node.value == 'clone' {
								g.write('map__clone(')
								g.gen_map_ref_arg(g.a.child(fn_node, 0), base_type)
								g.write(')')
								return
							} else if fn_node.value in ['keys', 'values', 'delete', 'clear', 'free',
								'move', 'reserve'] {
								panic('map method `${fn_node.value}` should be lowered by v3 transform')
							}
						}
						if clean_type is types.String {
							if fn_node.value == 'to_owned' {
								g.write('string__clone(')
								g.gen_expr(g.a.child(fn_node, 0))
								g.write(')')
								return
							}
							method_name = 'string.${fn_node.value}'
							if method_name in g.tc.fn_param_types {
								is_method = true
								base_id = g.a.child(fn_node, 0)
								g.write_method_c_name(id, node, method_name)
							} else {
								g.write('string__${fn_node.value}(')
								g.gen_expr(g.a.child(fn_node, 0))
								for i in 1 .. node.children_count {
									g.write(', ')
									g.gen_expr(g.a.child(node, i))
								}
								g.write(')')
								return
							}
						}
						if !is_method && (clean_type is types.Primitive
							|| clean_type is types.ISize || clean_type is types.USize
							|| clean_type is types.Rune) {
							tname := clean_type.name()
							prim_method := '${tname}.${fn_node.value}'
							if prim_method in g.tc.fn_param_types {
								is_method = true
								base_id = g.a.child(fn_node, 0)
								g.write(g.cname(prim_method))
							} else {
								mut prim_found := false
								if alias_method := g.find_alias_method(clean_type.source_type_id(), fn_node.value) {
									is_method = true
									prim_found = true
									base_id = g.a.child(fn_node, 0)
									g.write(g.cname(alias_method))
								}
								if !prim_found {
									alt_name := g.find_prim_method(fn_node.value)
									if alt_name.len > 0 {
										is_method = true
										base_id = g.a.child(fn_node, 0)
										g.write(alt_name)
									}
								}
							}
						}
						if !is_method {
							struct_name_id := clean_type.source_type_id()
							struct_name := flat.source_type_name(struct_name_id)
							method_name = g.resolved_receiver_method_for_call(resolved_target_name, node, fn_node.value) or {
								g.resolve_method_name(struct_name_id, fn_node.value)
							}
							if method_name.len == 0 {
								for registry_alias_id, target_id in g.tc.type_aliases.ids {
									if target_id == struct_name_id {
										alias := flat.source_type_name(registry_alias_id)
										alias_method := '${alias}.${fn_node.value}'
										if alias_method in g.tc.fn_param_types {
											method_name = alias_method
											break
										}
									}
								}
							}
							if method_name.len > 0 && method_name in g.tc.fn_param_types {
								is_method = true
								base_id = g.a.child(fn_node, 0)
								g.write_method_c_name(id, node, method_name)
							} else {
								str_method := 'string.${fn_node.value}'
								if str_method in g.tc.fn_param_types {
									is_method = true
									method_name = str_method
									base_id = g.a.child(fn_node, 0)
									g.write(g.cname(str_method))
								} else if embedded_method := g.embedded_method_name_for_type(clean_type, fn_node.value) {
									is_method = true
									method_name = embedded_method
									base_id = g.a.child(fn_node, 0)
									g.write(g.cname(embedded_method))
								} else if struct_name.len > 0 {
									is_method = true
									base_id = g.a.child(fn_node, 0)
									fallback_method := '${struct_name}.${fn_node.value}'
									method_name = fallback_method
									g.write_method_c_name(id, node, fallback_method)
								} else {
									g.gen_expr(g.a.child(node, 0))
								}
							}
						}
					}
				} else if qname := g.static_call_base_type_name(base) {
					static_name := '${qname}.${fn_node.value}'
					g.write(g.cname(static_name))
					g.write('(')
					for i in 1 .. node.children_count {
						if i > 1 {
							g.write(', ')
						}
						g.gen_expr(g.a.child(node, i))
					}
					g.write(')')
					return
				} else {
					base_type := g.receiver_base_type(g.a.child(fn_node, 0))
					clean_type := concrete_receiver_type(base_type)
					if cgen_is_channel_close_receiver_type(clean_type) && fn_node.value == 'close' {
						g.gen_channel_close_call(g.a.child(fn_node, 0), node)
						return
					}
					if g.gen_thread_wait_call(fn_node) {
						return
					}
					if g.gen_interface_method_call(node, fn_node, base_type) {
						return
					}
					if g.gen_fn_field_call(node, fn_node, base_type) {
						return
					}
					if arr := array_like_type(clean_type) {
						g.gen_array_method_call(node, fn_node, arr)
						return
					}
					if clean_type is types.ArrayFixed && fn_node.value == 'bytestr' {
						g.write('u8__vstring_with_len((u8*)')
						g.gen_expr(g.a.child(fn_node, 0))
						len_expr := g.fixed_array_len_value(clean_type)
						g.write(', ${len_expr})')
						return
					}
					if g.gen_pointer_builtin_method_call(node, fn_node, base_type) {
						return
					}
					if clean_type is types.Map {
						if fn_node.value == 'str' {
							g.gen_map_str_expr(g.a.child(fn_node, 0), base_type)
							return
						} else if fn_node.value == 'clone' {
							g.write('map__clone(')
							g.gen_map_ref_arg(g.a.child(fn_node, 0), base_type)
							g.write(')')
							return
						} else if fn_node.value in ['keys', 'values', 'delete', 'clear', 'free',
							'move', 'reserve'] {
							panic('map method `${fn_node.value}` should be lowered by v3 transform')
						}
					}
					if clean_type is types.String {
						if fn_node.value == 'to_owned' {
							g.write('string__clone(')
							g.gen_expr(g.a.child(fn_node, 0))
							g.write(')')
							return
						}
						method_name = 'string.${fn_node.value}'
						if method_name in g.tc.fn_param_types {
							is_method = true
							base_id = g.a.child(fn_node, 0)
							g.write_method_c_name(id, node, method_name)
						} else {
							g.write('string__${fn_node.value}(')
							g.gen_expr(g.a.child(fn_node, 0))
							for i in 1 .. node.children_count {
								g.write(', ')
								g.gen_expr(g.a.child(node, i))
							}
							g.write(')')
							return
						}
					}
					if !is_method && (clean_type is types.Void || clean_type is types.Primitive)
						&& fn_node.value in ['vstring', 'vstring_with_len'] {
						g.write('u8__${fn_node.value}((u8*)')
						g.gen_expr(g.a.child(fn_node, 0))
						for i in 1 .. node.children_count {
							g.write(', ')
							g.gen_expr(g.a.child(node, i))
						}
						g.write(')')
						return
					}
					if !is_method && clean_type is types.Struct && clean_type.source_type_id() == cgen_ierror_type_name_id {
						if fn_node.value == 'msg' {
							g.gen_ierror_dynamic_method_expr(g.a.child(fn_node, 0), base_type, 'msg')
							return
						} else if fn_node.value == 'code' {
							g.gen_ierror_dynamic_method_expr(g.a.child(fn_node, 0), base_type, 'code')
							return
						}
					}
					if !is_method && clean_type is types.Struct && clean_type.source_type_id() == cgen_array_source_type
						&& fn_node.value == 'free' {
						g.write('array__free(')
						if base_type is types.Pointer {
							g.gen_expr(g.a.child(fn_node, 0))
						} else {
							g.write('&')
							g.gen_expr(g.a.child(fn_node, 0))
						}
						g.write(')')
						return
					}
					if !is_method && (clean_type is types.Primitive
						|| clean_type is types.ISize || clean_type is types.USize
						|| clean_type is types.Rune) {
						tname := clean_type.name()
						prim_method := '${tname}.${fn_node.value}'
						if prim_method in g.tc.fn_param_types {
							is_method = true
							base_id = g.a.child(fn_node, 0)
							g.write(g.cname(prim_method))
						} else {
							mut prim_found := false
							if alias_method := g.find_alias_method(clean_type.source_type_id(), fn_node.value) {
								is_method = true
								prim_found = true
								base_id = g.a.child(fn_node, 0)
								g.write(g.cname(alias_method))
							}
							if !prim_found {
								alt_name := g.find_prim_method(fn_node.value)
								if alt_name.len > 0 {
									is_method = true
									base_id = g.a.child(fn_node, 0)
									g.write(alt_name)
								}
							}
						}
					}
					if !is_method {
						// Static method on a named type / type alias (e.g. `SimdFloat4.new(...)`,
						// where `SimdFloat4` names a type, not a value). The base ident resolves to
						// no value type, so handle it before the instance-method fallback.
						base_node_s := g.a.child_node(fn_node, 0)
						if base_node_s.kind == .ident {
							if static_fn := g.static_method_fn_name(base_node_s.source_value_id(), fn_node.value) {
								g.write_macro_safe_v_function_name(g.direct_call_name(static_fn))
								g.write('(')
								for i in 1 .. node.children_count {
									if i > 1 {
										g.write(', ')
									}
									g.gen_expr(g.a.child(node, i))
								}
								g.write(')')
								return
							}
						}
					}
					if !is_method {
						struct_name_id := clean_type.source_type_id()
						struct_name := flat.source_type_name(struct_name_id)
						method_name = g.resolved_receiver_method_for_call(resolved_target_name, node, fn_node.value) or {
							g.resolve_method_name(struct_name_id, fn_node.value)
						}
						if method_name.len == 0 {
							for registry_alias_id, target_id in g.tc.type_aliases.ids {
								if target_id == struct_name_id {
									alias := flat.source_type_name(registry_alias_id)
									alias_method := '${alias}.${fn_node.value}'
									if alias_method in g.tc.fn_param_types {
										method_name = alias_method
										break
									}
								}
							}
						}
						if method_name.len > 0 && method_name in g.tc.fn_param_types {
							is_method = true
							base_id = g.a.child(fn_node, 0)
							g.write_method_c_name(id, node, method_name)
						} else {
							str_method := 'string.${fn_node.value}'
							if str_method in g.tc.fn_param_types {
								is_method = true
								method_name = str_method
								base_id = g.a.child(fn_node, 0)
								g.write(g.cname(str_method))
							} else if embedded_method := g.embedded_method_name_for_type(clean_type, fn_node.value) {
								is_method = true
								method_name = embedded_method
								base_id = g.a.child(fn_node, 0)
								g.write(g.cname(embedded_method))
							} else if struct_name.len > 0 {
								is_method = true
								base_id = g.a.child(fn_node, 0)
								fallback_method := '${struct_name}.${fn_node.value}'
								method_name = fallback_method
								g.write_method_c_name(id, node, fallback_method)
							} else {
								g.gen_expr(g.a.child(node, 0))
							}
						}
					}
					// !is_method
				}
			} else {
				fn_id := g.a.child(node, 0)
				fn_ident := g.a.nodes[int(fn_id)]
				if fn_ident.kind == .ident {
					is_local_fn_value := g.current_param_type(fn_ident.value) != none
						|| g.cur_scope_has_local_name(fn_ident.value)
					if type_name := g.call_ident_cast_type_name(fn_ident.value, is_local_fn_value) {
						target_type := g.tc.parse_type(flat.source_type_id(type_name))
						if target_type is types.Interface && node.children_count > 1 {
							g.gen_expr_with_expected_type(g.a.child(node, 1), target_type)
						} else if target_type is types.SumType && node.children_count > 1 {
							g.gen_sum_cast_expr(target_type, g.a.child(node, 1))
						} else {
							mut ct := g.tc.c_type(target_type)
							if ct.starts_with('fn_ptr:') {
								ct = g.resolve_fn_ptr_type(ct)
							}
							g.write('(${ct})(')
							for i in 1 .. node.children_count {
								if i > 1 {
									g.write(', ')
								}
								g.gen_expr(g.a.child(node, i))
							}
							g.write(')')
						}
						return
					}
					call_key := g.call_key(id, fn_ident.value)
					looked_up := g.tc.cur_scope.lookup_id(fn_ident.name_id()) or {
						cgen_void_type
					}
					if !is_local_fn_value && fn_type_from(g.global_type_for_ident(fn_ident.value) or {
						cgen_void_type
					}) != none {
						global_name := g.global_name_for_ident(fn_ident.value) or { fn_ident.value }
						emitted_callee_name = g.global_c_name(global_name)
						g.write_macro_safe_v_function_name(emitted_callee_name)
					} else if looked_up !is types.Void && fn_type_from(looked_up) != none {
						emitted_callee_name = g.local_decl_cname(fn_ident.value)
						g.write_macro_safe_v_function_name(emitted_callee_name)
					} else if specialized := g.specialized_generic_plain_fn_name_for_call(id, node, fn_ident.value) {
						emitted_callee_name = g.direct_call_name_for_call_node(id, node, specialized)
						g.write_macro_safe_v_function_name(emitted_callee_name)
					} else if g.resolved_name_is_generic_plain(call_key)
						&& g.plain_concrete_fn_name_shadows_generic(fn_ident.value) {
						emitted_callee_name = g.cname(fn_ident.value)
						g.write_macro_safe_v_function_name(emitted_callee_name)
					} else if call_key in g.tc.fn_ret_types || call_key in g.tc.fn_param_types {
						emitted_callee_name = g.direct_call_name_for_call_node(id, node, call_key)
						g.write_macro_safe_v_function_name(emitted_callee_name)
					} else if specialized := g.specialized_generic_method_name_for_call_with_arg_count(id, fn_ident.value, -1) {
						emitted_param_name = specialized
						emitted_callee_name = g.cname(specialized)
						g.write_macro_safe_v_function_name(emitted_callee_name)
					} else {
						local_name := if g.tc.cur_module !in ['', 'main', 'builtin'] {
							'${g.tc.cur_module}.${fn_ident.value}'
						} else {
							fn_ident.value
						}
						emitted_callee_name = if local_name in g.tc.fn_ret_types
							|| local_name in g.tc.fn_param_types {
							g.direct_call_name(local_name)
						} else {
							g.direct_call_name_for_call(id, fn_ident.value)
						}
						g.write_macro_safe_v_function_name(emitted_callee_name)
					}
				} else {
					if explicit, receiver_id, explicit_method := g.explicit_generic_method_callee_from_index(fn_ident) {
						is_method = true
						base_id = receiver_id
						method_name = explicit_method
						emitted_callee_name = g.cname(explicit)
						g.write_macro_safe_v_function_name(emitted_callee_name)
					} else {
						needs_callee_parens := fn_ident.kind !in [.ident, .selector]
						if needs_callee_parens {
							g.write('(')
						}
						g.gen_expr(fn_id)
						if needs_callee_parens {
							g.write(')')
						}
					}
				}
			}
			g.write('(')
			actual_fn := if is_method {
				g.method_call_name_for_call(id, node, method_name)
			} else if target_name.contains('.') {
				g.call_key(id, target_name)
			} else {
				g.call_key(id, fn_name)
			}
			mut param_types := g.param_types_for(actual_fn, fn_name)
			if emitted_param_name.len > 0 && (emitted_param_name in g.tc.fn_param_types
				|| emitted_param_name in g.tc.fn_ret_types) {
				param_types = g.param_types_for(emitted_param_name, emitted_param_name)
			}
			if emitted_callee_name.len > 0 {
				emitted_param_types := g.param_types_for(emitted_callee_name, emitted_callee_name)
				if emitted_param_types.len > 0 {
					// Parameter metadata stays immutable throughout argument emission.
					unsafe { param_types = emitted_param_types }
				}
			}
			mut uses_fn_value_param_types := false
			if !is_method {
				if fn_value_params := callee_fn_value_params {
					// Argument emission only reads the retained function signature.
					unsafe { param_types = fn_value_params }
					uses_fn_value_param_types = true
				}
			}
			callee_is_local_fn_value := uses_fn_value_param_types
				&& g.local_fn_value_callee(g.a.child(node, 0))
			may_need_fn_value_params := !uses_fn_value_param_types && param_types.len == 0
				&& !is_method
			callee_has_named_decl := may_need_fn_value_params && fn_node.kind == .ident
				&& (fn_decl_module_key(g.tc.cur_module, fn_node.value) in g.fn_decl_param_types
					|| actual_fn in g.fn_decl_param_types
					|| emitted_callee_name in g.fn_decl_param_types)
			may_recover_fn_value_params := may_need_fn_value_params && !callee_has_named_decl
			has_optional_params := params_have_optional_result(param_types)
			// Only optional arguments consume this ABI choice. Preserve the lookup
			// when an unresolved function value can still supply its parameters below.
			concrete_optional_args := (has_optional_params || may_recover_fn_value_params)
				&& (g.call_uses_concrete_optional_params(actual_fn)
					|| g.call_uses_concrete_optional_params(fn_name)
					|| g.call_uses_concrete_optional_params(target_name)
					|| g.call_uses_concrete_optional_params(emitted_callee_name)
					|| (has_optional_params
						&& g.call_callee_uses_specialized_generic_abi(g.a.child(node, 0))))
			if may_recover_fn_value_params {
				// Calling through a function-typed value (a generic `f F` parameter or a
				// local fn variable): the callee is not a named function, so recover the
				// parameter types from the value's own function type. This lets `mut` /
				// pointer arguments receive their `&` exactly as a direct call would.
				if ft := fn_type_from(g.body_resolve_type(g.a.child(node, 0))) {
					param_types = ft.params.map(*it.typ)
				}
			}
			mut arg_start := 1
			if is_method {
				base_type := g.receiver_base_type(base_id)
				wants_ptr := (param_types.len > 0 && param_types[0] is types.Pointer)
					|| g.method_decl_receiver_wants_ptr(actual_fn, method_name, fn_name)
					|| g.method_receiver_is_mut(actual_fn)
					|| g.method_receiver_is_mut(g.cname(actual_fn))
					|| g.method_receiver_is_mut(method_name)
					|| g.method_receiver_is_mut(g.cname(method_name))
					|| g.mut_receiver_arg_wants_addr(actual_fn, base_id)
				receiver_type_name_id := g.type_lookup_name(base_type)
				receiver_type_name := flat.source_type_name(receiver_type_name_id)
				method_short := method_name.all_after_last('.').all_after_last('__')
				base_method_name := '${receiver_type_name}.${method_short}'
				base_local_method_name := if flat.source_type_query(receiver_type_name_id).has(.main_prefix) {
					'${flat.source_type_name(flat.source_type_syntax(receiver_type_name_id).main_base())}.${method_short}'
				} else {
					base_method_name
				}
				base_declares_method := base_method_name in g.tc.fn_param_types
					|| base_method_name in g.tc.fn_ret_types
					|| base_local_method_name in g.tc.fn_param_types
					|| base_local_method_name in g.tc.fn_ret_types
					|| g.emitted_method_belongs_to_receiver(base_type, method_short, emitted_callee_name)
				atomic_receiver_wants_ptr := method_name.starts_with('stdatomic.AtomicVal_')
					|| method_name.starts_with('stdatomic.AtomicVal.')
					|| method_name.starts_with('AtomicVal_')
					|| method_name.starts_with('AtomicVal.')
					|| (flat.source_type_syntax(receiver_type_name_id).atomic_val_fragment()
						&& method_short in ['load', 'store', 'add', 'sub', 'swap', 'compare_and_swap'])
				receiver_wants_ptr := wants_ptr || atomic_receiver_wants_ptr
					|| g.method_receiver_is_mut(method_name)
					|| g.fn_first_param_is_mut_receiver(base_method_name)
					|| g.fn_first_param_is_mut_receiver(base_local_method_name)
				receiver_wants_shared :=
					g.fn_param_is_shared_for_call(0, actual_fn, emitted_callee_name, method_name, fn_name)
						|| g.fn_param_is_shared_for_call(0, base_method_name, g.cname(base_method_name), '', '')
				if receiver_wants_ptr && base_declares_method
					&& g.gen_stack_value_free_receiver(base_id, method_name) {
					// handled
				} else if param_types.len > 0 && g.gen_indirect_value_argument(base_id, param_types[0]) {
				} else if receiver_wants_shared && (g.gen_shared_local_receiver_arg(base_id)
					|| g.gen_shared_storage_expr(base_id)) {
					arg_start = 1
				} else if param_types.len > 0
					&& g.gen_embedded_interface_receiver(base_id, base_type, param_types[0], receiver_wants_ptr) {
					arg_start = 1
				} else if !base_declares_method
					&& g.gen_embedded_named_method_receiver(base_id, base_type, method_short, method_name, emitted_callee_name, receiver_wants_ptr) {
					arg_start = 1
				} else if !base_declares_method && param_types.len > 0
					&& g.gen_embedded_method_receiver(base_id, base_type, param_types[0], receiver_wants_ptr) {
					arg_start = 1
				} else if g.gen_current_mut_param_method_receiver(base_id, receiver_wants_ptr) {
					arg_start = 1
				} else {
					base_node := g.a.nodes[int(base_id)]
					if receiver_wants_ptr && param_types.len > 0
						&& g.gen_deref_method_receiver(base_id, param_types[0]) {
						// handled
					} else if receiver_wants_ptr && base_node.kind == .prefix
						&& base_node.op == .mul && base_node.children_count > 0 {
						g.gen_expr(g.a.child(&base_node, 0))
					} else {
						mut is_ptr_base := base_type is types.Pointer
							|| g.usable_expr_type(base_id) is types.Pointer
							|| g.receiver_ident_storage_is_pointer(base_id)
						if base_node.kind == .ident
							&& g.local_ident_is_shared_wrapper(base_node.value)
							&& !receiver_wants_shared {
							is_ptr_base = false
						}
						if receiver_wants_ptr && base_node.kind == .ident
							&& base_type !is types.Pointer
							&& !g.receiver_ident_storage_is_pointer(base_id) {
							is_ptr_base = false
						}
						// A `string.*` method always takes its receiver by value. If the
						// receiver mis-resolves to a char pointer (e.g. a `const x =
						// os.getenv(..)` whose type was inferred as `&char`), the actual
						// storage is still a `string`, so do not dereference it.
						if is_ptr_base && method_name.starts_with('string.')
							&& base_type is types.Pointer && base_type.base_type is types.Char {
							is_ptr_base = false
						}
						// Any receiver that is not an lvalue has to be materialized: `&`
						// applied to a call result (`err.msg()` on `f()`, possibly behind
						// parentheses) is not valid C.
						// A no-op alias cast around the receiver hides an lvalue without
						// changing it; take the address of the underlying expression
						// instead of copying it. See transparent_receiver_lvalue_id.
						mut receiver_expr_id := base_id
						if receiver_wants_ptr && !is_ptr_base {
							receiver_expr_id = g.transparent_receiver_lvalue_id(base_id)
						}
						materialize_receiver := receiver_wants_ptr && !is_ptr_base
							&& !g.receiver_is_lvalue(receiver_expr_id)
						if materialize_receiver {
							receiver_ct := g.tc.c_type(types.unwrap_pointer(base_type))
							g.write('&((${receiver_ct}[]){')
						} else if receiver_wants_ptr && !is_ptr_base {
							g.write('&')
						} else if !receiver_wants_ptr && is_ptr_base {
							g.write('*')
						}
						g.gen_expr(receiver_expr_id)
						if materialize_receiver {
							g.write('})[0]')
						}
					}
					arg_start = 1
				}
			} else if node.children_count == param_types.len + 2 {
				resolved_call := checker_resolved_name or { '' }
				if resolved_call.contains('.') {
					resolved_base := resolved_call.all_before_last('.')
					first_arg := g.a.child_node(node, 1)
					if first_arg.kind == .ident && (first_arg.value == resolved_base
						|| resolved_base.ends_with('.${first_arg.value}')) {
						arg_start = 2
					}
				}
			}
			num_call_args := node.children_count - arg_start
			c_variadic_prefix := if is_c_call {
				g.c_fn_abi_variadic_prefix(actual_fn, fn_name, param_types)
			} else {
				-1
			}
			is_c_variadic_fn := c_variadic_prefix >= 0
			is_variadic_fn := !is_method && !is_c_variadic_fn && ((g.tc.fn_variadic[actual_fn] or {
				false
			}) || g.fn_decl_is_variadic(actual_fn, fn_name))
			is_untyped_variadic_fn := is_variadic_fn && param_types.len > 0
				&& variadic_array_is_native(param_types[param_types.len - 1])
			is_native_variadic_fn := is_c_variadic_fn || is_untyped_variadic_fn
			variadic_idx := if is_variadic_fn && !is_untyped_variadic_fn && param_types.len > 0
				&& param_types[param_types.len - 1] is types.Array {
				param_types.len - 1
			} else {
				-1
			}
			typed_param_count := if is_c_variadic_fn {
				c_variadic_prefix
			} else if is_native_variadic_fn && param_types.len > 0
				&& param_types[param_types.len - 1] is types.Array {
				param_types.len - 1
			} else {
				param_types.len
			}
			callee_has_implicit_ctx := g.tc.fn_implicit_veb_ctx.len > 0 && g.call_has_implicit_veb_ctx([
				actual_fn,
				emitted_param_name,
				emitted_callee_name,
				fn_name,
				target_name,
				method_name,
			])
			// A veb handler whose hidden `Context` parameter (param index 1, right
			// after the receiver) was omitted by the caller forwards the enclosing
			// handler's context in that slot so the remaining explicit arguments
			// still line up with their parameters.
			expected_non_ctx := if is_method { param_types.len - 1 } else { param_types.len }
			may_forward_ctx := callee_has_implicit_ctx && param_types.len > 1
				&& num_call_args < expected_non_ctx && g.is_implicit_veb_ctx_param(param_types[1])
			mut current_ctx_name := if may_forward_ctx {
				g.cur_veb_ctx_name() or { '' }
			} else {
				''
			}
			forward_ctx := may_forward_ctx && current_ctx_name.len > 0
			if forward_ctx && is_method {
				g.write(', ${g.current_param_use_cname(current_ctx_name)}')
			}
			mut emitted_arg_count := 0
			for i in arg_start .. node.children_count {
				mut arg_idx := if is_method { i } else { i - 1 }
				if forward_ctx && (is_method || i - arg_start >= 1) {
					arg_idx++
				}
				arg_id := g.a.child(node, i)
				if int(arg_id) < 0 {
					continue
				}
				arg_node := g.a.nodes[int(arg_id)]
				if (param_types.len > 0 || uses_fn_value_param_types) && !is_native_variadic_fn
					&& variadic_idx < 0 && arg_idx >= typed_param_count {
					continue
				}
				if is_method || emitted_arg_count > 0 {
					g.write(', ')
				}
				emitted_arg_count++
				if !is_c_call && arg_idx < typed_param_count
					&& g.gen_indirect_value_argument(arg_id, param_types[arg_idx]) {
					continue
				}
				if arg_node.kind == .field_init && variadic_idx >= 0 && arg_idx == variadic_idx {
					variadic_type := param_types[variadic_idx]
					if variadic_type is types.Array {
						if variadic_type.elem_type is types.Struct {
							c_elem := g.tc.c_type(variadic_type.elem_type)
							g.write('new_array_from_c_array(1, 1, sizeof(${c_elem}), ${g.cpp_copy_source_prefix()}(${c_elem}[]){')
							g.gen_params_struct_arg(variadic_type.elem_type, node, i)
							g.write('}${g.cpp_copy_source_suffix()})')
							break
						}
					}
				}
				if arg_node.kind == .field_init {
					// `@[params]` struct argument: trailing `key: value` args form a struct literal
					ptyp := if arg_idx < typed_param_count {
						param_types[arg_idx]
					} else {
						cgen_void_type
					}
					g.gen_params_struct_arg(ptyp, node, i)
					break
				}
				if arg_node.kind == .sizeof_expr {
					g.gen_expr(arg_id)
					continue
				}
				if arg_node.kind == .array_literal && arg_idx in [0, 1]
					&& g.gen_array_equality_literal_arg([emitted_callee_name, actual_fn, fn_name], arg_idx, arg_id, arg_node) {
					continue
				}
				if !is_c_call && arg_idx < typed_param_count {
					arg_param_is_shared := g.fn_param_is_shared_for_call(arg_idx, actual_fn, target_name, emitted_callee_name, fn_name)
					if arg_param_is_shared && (g.gen_shared_local_receiver_arg(arg_id)
						|| g.gen_shared_storage_expr(arg_id)) {
						continue
					}
				}
				if arg_idx == 0 && emitted_callee_name in ['array_push', 'array__push'] {
					if target := g.shared_array_payload_lvalue(arg_id) {
						g.write('&${target}')
						continue
					}
					arg_expr := g.expr_to_string(arg_id).trim_space()
					if arg_expr.ends_with('->val') {
						if arg_expr.starts_with('&') {
							g.write(arg_expr)
							continue
						}
						g.write('&${arg_expr}')
						continue
					}
				}
				if arg_idx == 0 && emitted_callee_name in ['array_get', 'array__get'] {
					arg_expr := g.expr_to_string(arg_id).trim_space()
					if storage_expr := shared_storage_from_payload_value_expr(arg_expr) {
						g.write('${storage_expr}->val')
						continue
					}
				}
				if arg_idx == 1 && emitted_callee_name in ['array_push', 'array__push']
					&& g.gen_shared_array_push_arg(node.value, g.a.child(node, arg_start), arg_id) {
					continue
				}
				if !is_c_call && arg_idx < typed_param_count
					&& param_types[arg_idx] !is types.Pointer
					&& g.gen_addressed_byvalue_arg(arg_node, param_types[arg_idx]) {
					continue
				}
				if !is_c_call && arg_idx < param_types.len
					&& g.gen_fixed_array_pointer_lvalue_arg(arg_id, param_types[arg_idx]) {
					continue
				}
				if g.gen_new_array_fixed_data_arg(node, arg_start, arg_idx, arg_id, emitted_callee_name, actual_fn) {
					continue
				}
				if is_c_call && arg_idx < typed_param_count {
					if fixed := array_fixed_type(param_types[arg_idx]) {
						if _ := array_fixed_type(g.body_resolve_type(arg_id)) {
							if g.gen_cabi_fixed_array_data_arg(arg_id, fixed, callee_name) {
								continue
							}
						}
					}
				}
				if fixed := array_fixed_type(g.body_resolve_type(arg_id)) {
					g.gen_fixed_array_data_arg(arg_id, fixed)
					continue
				}
				if !is_c_call && arg_idx < typed_param_count {
					if fixed := array_fixed_type(param_types[arg_idx]) {
						g.gen_fixed_array_data_arg(arg_id, fixed)
						continue
					}
				}
				if !is_c_call && arg_idx < typed_param_count
					&& g.gen_pointer_arg_from_array_literal(arg_node, param_types[arg_idx]) {
					continue
				}
				cb_param := if arg_idx >= 0 && arg_idx < typed_param_count {
					param_types[arg_idx]
				} else {
					cgen_void_type
				}
				is_storage_pointer_arg := g.call_arg_is_storage_pointer_arg(arg_idx, actual_fn, fn_name, emitted_callee_name)
				if g.gen_special_c_callback_arg(target_name, arg_idx, arg_id, cb_param) {
					continue
				}
				if is_c_call
					&& g.gen_c_callback_closure_abi_adapter(arg_id, cb_param, true) {
					continue
				}
				if is_c_call
					&& g.gen_c_va_list_macro_arg_direct(arg_idx, arg_id, target_name, actual_fn, fn_name, emitted_callee_name) {
					continue
				}
				if !is_c_call && arg_idx < typed_param_count
					&& g.gen_callback_fn_value_for_expected_type(arg_id, param_types[arg_idx]) {
					continue
				}
				if is_storage_pointer_arg
					&& g.gen_generated_storage_pointer_arg(arg_idx, arg_id, arg_node) {
					continue
				}
				if !is_storage_pointer_arg && type_is_void_pointer(cb_param)
					&& arg_node.kind == .ident && g.node_is_fn_value_for_voidptr(arg_id, arg_node) {
					g.gen_expr(arg_id)
					continue
				}
				if !is_storage_pointer_arg && type_is_void_pointer(cb_param)
					&& g.gen_voidptr_fn_value_arg(arg_id, arg_node) {
					continue
				}
				if variadic_idx >= 0 && arg_idx == variadic_idx {
					variadic_type := param_types[variadic_idx]
					if variadic_type is types.Array {
						if spread_id := g.spread_arg_child(arg_node) {
							g.gen_expr_with_expected_type(spread_id, variadic_type)
							continue
						}
						if num_call_args > param_types.len {
							g.gen_variadic_array_args(node, i, variadic_type.elem_type)
							break
						}
						arg_type := cgen_unalias_type(g.body_resolve_type(arg_id))
						if arg_type !is types.Array || arg_node.kind == .struct_init {
							c_elem := g.tc.c_type(variadic_type.elem_type)
							g.write('new_array_from_c_array(1, 1, sizeof(${c_elem}), ${g.cpp_copy_source_prefix()}(${c_elem}[]){')
							if variadic_elem_is_voidptr(variadic_type.elem_type) {
								g.gen_voidptr_variadic_arg(arg_id)
							} else {
								g.gen_expr_with_expected_type(arg_id, variadic_type.elem_type)
							}
							g.write('}${g.cpp_copy_source_suffix()})')
							continue
						}
					}
				}
				arg_type := if arg_idx >= 0 && arg_idx < typed_param_count {
					g.usable_expr_type(arg_id)
				} else {
					types.empty_type
				}
				expected_param_type := if arg_idx >= 0 && arg_idx < typed_param_count {
					param_types[arg_idx]
				} else {
					cgen_void_type
				}
				mut needs_addr := false
				if !is_c_call && arg_idx < typed_param_count
					&& expected_param_type is types.Pointer && !(arg_node.kind == .prefix
					&& arg_node.op == .amp) && !g.arg_is_null_pointer_literal(arg_id, arg_node) {
					arg_is_pointer_param := arg_node.kind == .ident && c_type_is_pointer_like(g.current_param_type(arg_node.value) or {
						types.empty_type
					})
					arg_is_pointer_global := arg_node.kind == .ident && c_type_is_pointer_like(g.global_type_for_ident(arg_node.value) or {
						cgen_void_type
					})
					value_local_mut_receiver := arg_idx == 0 && (g.method_receiver_is_mut(fn_name)
						|| g.method_receiver_is_mut(g.direct_call_name(fn_name)))
						&& arg_node.kind == .ident && !g.local_storage_is_pointer(arg_node.value)
						&& !arg_is_pointer_param && !arg_is_pointer_global
						&& !c_type_is_pointer_like(arg_type)
					if !g.fn_value_arg_passes_direct_to_voidptr(arg_id, arg_node, arg_type, expected_param_type)
						&& (!c_type_is_pointer_like(arg_type) || value_local_mut_receiver)
						&& !g.c_string_pointer_arg(arg_node, expected_param_type) {
						needs_addr = !(arg_node.kind == .ident
							&& (g.local_storage_is_pointer(arg_node.value) || arg_is_pointer_global))
					}
					if needs_addr && g.voidptr_method_value_arg(arg_id, expected_param_type) {
						needs_addr = false
					}
				}
				if arg_idx < typed_param_count
					&& g.voidptr_value_arg_needs_address(arg_id, arg_node, arg_type, param_types[arg_idx], is_c_call) {
					needs_addr = true
				}
				if !is_c_call && !needs_addr && arg_idx == 0 && !callee_is_local_fn_value
					&& (g.mut_receiver_arg_wants_addr(actual_fn, arg_id)
						|| g.mut_receiver_arg_wants_addr(emitted_callee_name, arg_id)
						|| g.mut_receiver_arg_wants_addr(fn_name, arg_id)) {
					needs_addr = true
				}
				if !is_c_call && arg_idx < typed_param_count {
					pt := param_types[arg_idx]
					if pt is types.Enum {
						g.expected_enum = pt.source_type_id()
					}
				}
				if !is_c_call && arg_idx < typed_param_count
					&& g.gen_mut_sum_lvalue_arg(arg_id, param_types[arg_idx]) {
					g.expected_enum = 0
					continue
				}
				if !is_c_call && arg_idx < typed_param_count
					&& g.gen_lowered_mut_value_storage_arg(arg_id, arg_node, param_types[arg_idx]) {
					g.expected_enum = 0
					continue
				}
				if !is_c_call && arg_idx < typed_param_count
					&& g.gen_mut_pointer_slot_arg(arg_id, arg_node, param_types[arg_idx]) {
					g.expected_enum = 0
					continue
				}
				if !is_c_call && arg_idx < typed_param_count {
					if child_id := g.addressed_rvalue_arg(arg_node) {
						pt := param_types[arg_idx]
						if g.gen_addressed_rvalue_arg(child_id, pt) {
							g.expected_enum = 0
							continue
						}
					}
				}
				if needs_addr && g.arg_is_const_ident(arg_node) {
					value_type := g.addressed_const_arg_value_type(arg_id, param_types[arg_idx])
					ct := g.tc.c_type(value_type)
					g.write('(${ct}[]){')
					g.gen_expr_with_expected_type(arg_id, value_type)
					g.write('}')
				} else if needs_addr && g.gen_transparent_alias_receiver_addr(arg_id) {
					// handled
				} else if needs_addr && (arg_node.kind in [.call, .struct_init, .cast_expr, .assoc]
					|| (arg_node.kind == .index && arg_node.value == 'range')) {
					pt := param_types[arg_idx]
					ct := g.tc.c_type(types.unwrap_pointer(pt))
					if g.c_typedef_nil_call(arg_id) {
						g.write('V_NULL')
					} else {
						g.write('&((${ct}[]){')
						g.gen_expr_with_expected_type(arg_id, types.unwrap_pointer(pt))
						g.write('})[0]')
					}
				} else if needs_addr && g.gen_mut_sum_lvalue_arg(arg_id, param_types[arg_idx]) {
					// handled
				} else {
					if needs_addr && arg_node.kind == .prefix && arg_node.op == .mul
						&& arg_node.children_count > 0 {
						g.gen_expr(g.a.child(&arg_node, 0))
						g.expected_enum = 0
						continue
					}
					if needs_addr {
						g.write('&')
					}
					emitted_variant := !needs_addr && !is_c_call && arg_idx < typed_param_count
						&& g.gen_sum_variant_arg(arg_id, param_types[arg_idx])
					if !emitted_variant {
						if !is_c_call && arg_idx < typed_param_count
							&& g.gen_optional_arg_with_abi(arg_id, param_types[arg_idx], concrete_optional_args) {
							// handled
						} else if !is_c_call && arg_idx < typed_param_count
							&& g.gen_pointer_backed_param_arg(arg_id, param_types[arg_idx]) {
							// handled
						} else if !is_c_call && arg_idx < typed_param_count
							&& g.gen_embedded_interface_receiver(arg_id, arg_type, param_types[arg_idx], param_types[arg_idx] is types.Pointer) {
							// handled
						} else if !is_c_call && arg_idx < typed_param_count
							&& g.gen_embedded_method_receiver(arg_id, g.receiver_base_type(arg_id), param_types[arg_idx], param_types[arg_idx] is types.Pointer) {
							// handled
						} else if !is_c_call && arg_idx < typed_param_count {
							g.known_expr_type_id = int(arg_id)
							g.known_expr_type = arg_type
							g.gen_expr_with_expected_type(arg_id, param_types[arg_idx])
						} else if is_c_call && !needs_addr {
							// Lower the argument to the C ABI: platform `int` stays C `int`
							// (value and callback-pointer args), matching the extern signature.
							if cabi := g.c_call_arg_cabi_cast(arg_idx, typed_param_count, param_types, arg_id, is_native_variadic_fn) {
								g.write('(${cabi})(')
								g.gen_expr(arg_id)
								g.write(')')
							} else {
								g.gen_expr(arg_id)
							}
						} else {
							g.gen_expr(arg_id)
						}
					}
				}
				g.expected_enum = 0
				// A no-arg delegation leaves the forwarded ctx as the final argument;
				// emit it here, right after the receiver, for the lowered free call.
				if forward_ctx && !is_method && i - arg_start == 0 {
					g.write(', ${g.current_param_use_cname(current_ctx_name)}')
				}
			}
			// Count the forwarded ctx (if any) as already supplied.
			actual_args := emitted_arg_count + (if forward_ctx { 1 } else { 0 })
			// A C-style `...` tail is not a V array parameter: omitted variadic
			// args must not be defaulted to an empty array.
			expected_args := if is_method {
				typed_param_count - 1
			} else {
				typed_param_count
			}
			if !is_c_call && expected_args > 0 && actual_args < expected_args {
				mut emitted_defaults := 0
				for pi in actual_args .. expected_args {
					pidx := if is_method { pi + 1 } else { pi }
					pt := param_types[pidx]
					if g.type_contains_generic_placeholder(pt) {
						continue
					}
					if is_method || actual_args > 0 || emitted_defaults > 0 {
						g.write(', ')
					}
					// The implicit veb `Context` parameter is supplied from the
					// enclosing handler's context, not a zero/default value.
					implicit_ctx := callee_has_implicit_ctx && g.is_implicit_veb_ctx_param(pt)
					if implicit_ctx && current_ctx_name.len == 0 {
						current_ctx_name = g.cur_veb_ctx_name() or { '' }
					}
					if implicit_ctx && current_ctx_name.len > 0 {
						g.write(g.current_param_use_cname(current_ctx_name))
					} else {
						g.gen_default_value_for_type(pt)
					}
					emitted_defaults++
				}
			}
			g.write(')')
		}
	}
}

fn (mut g FlatGen) gen_c_va_macro_call(node &flat.Node, target_name string, resolved_name string) bool {
	name := if resolved_name in ['C.va_arg', 'C.va_start', 'C.va_end', 'C.va_copy'] {
		resolved_name
	} else {
		target_name
	}
	if name !in ['C.va_arg', 'C.va_start', 'C.va_end', 'C.va_copy'] {
		return false
	}
	macro_name := name.all_after_last('.')
	if name == 'C.va_arg' {
		if node.children_count != 3 {
			g.write('0')
			return true
		}
		type_arg_name_source_id := g.generic_call_type_arg_name(g.a.child(node, 1))

		target_type := g.tc.parse_type(type_arg_name_source_id)
		mut target_ct := g.tc.c_type(target_type)
		if target_ct.starts_with('fn_ptr:') {
			target_ct = g.resolve_fn_ptr_type(target_ct)
		}
		g.write('${macro_name}(')
		arg_id := g.a.child(node, 2)
		if !g.gen_c_va_list_macro_arg_direct(1, arg_id, name) {
			g.gen_expr(arg_id)
		}
		g.write(', ${target_ct})')
		return true
	}
	g.write('${macro_name}(')
	for i in 1 .. node.children_count {
		if i > 1 {
			g.write(', ')
		}
		arg_id := g.a.child(node, i)
		if !g.gen_c_va_list_macro_arg_direct(i - 1, arg_id, name) {
			g.gen_expr(arg_id)
		}
	}
	g.write(')')
	return true
}

fn (g &FlatGen) expr_is_non_string_scalar_value(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return g.expr_is_non_string_scalar_value(g.a.child(&node, 0))
	}
	if node.kind in [.string_literal, .string_interp] {
		return false
	}
	usable := unalias_type(g.usable_expr_type(id))
	if usable is types.String || flat.source_type_syntax(usable.source_type_id()).unqualified() == flat.source_type_string {
		return false
	}
	if node.kind in [.char_literal, .int_literal, .float_literal, .bool_literal] {
		return true
	}
	if node.kind == .ident {
		if c_type := g.local_storage_c_type(node.value) {
			return c_type in ['bool', 'char', 'i8', 'i16', 'int', 'i64', 'isize', 'u8', 'u16',
				'u32', 'u64', 'uint', 'f32', 'f64', 'rune', types.portable_int_c_type]
		}
		if raw_type_source_id := g.local_storage_raw_type(node.value) {
			raw_type_source_id_2 := raw_type_source_id

			clean := unalias_type(g.tc.parse_type(raw_type_source_id_2))
			if clean is types.String || clean.source_type_id() == flat.source_type_string {
				return false
			}
			if clean is types.Primitive || clean is types.Char || clean is types.Rune
				|| clean is types.ISize || clean is types.USize || clean is types.Enum {
				return true
			}
		}
	}
	const_name := g.const_ref_name_from_node(node)
	if const_name.len > 0 {
		if const_id := g.const_vals[const_name] {
			if const_id != id {
				return g.expr_is_non_string_scalar_value(const_id)
			}
		}
	}
	clean := unalias_type(g.usable_expr_type(id))
	if clean is types.String || clean.source_type_id() == flat.source_type_string {
		return false
	}
	return clean is types.Primitive || clean is types.Char || clean is types.Rune
		|| clean is types.ISize || clean is types.USize || clean is types.Enum
}

// Every synthetic drop spelling starts with `drop_owned`; one byte test rejects
// the ordinary call names that reach these checks.
@[direct_array_access; inline]
fn ownership_synthetic_drop_name(name string) bool {
	if name.len < 10 || name[0] != `d` || !name.starts_with('drop_owned') {
		return false
	}
	return name == 'drop_owned' || name.starts_with('drop_owned_T_')
		|| name == 'drop_owned_v_interface' || name.starts_with('drop_owned_v_interface_T_')
}

@[direct_array_access]
fn (g &FlatGen) ownership_drop_intrinsic_name(name string) bool {
	if name.len < 10 {
		return false
	}
	if name[0] == `b` {
		// Only a builtin-qualified drop spelling is accepted here; the synthetic
		// spellings below all start with `drop_owned`.
		return (name.starts_with('builtin.drop_owned') || name.starts_with('builtin__drop_owned'))
			&& (name in ['builtin.drop_owned', 'builtin__drop_owned']
				|| name.starts_with('builtin.drop_owned_T_') || name.starts_with('builtin__drop_owned_T_')
				|| name in ['builtin.drop_owned_v_interface', 'builtin__drop_owned_v_interface']
				|| name.starts_with('builtin.drop_owned_v_interface_T_')
				|| name.starts_with('builtin__drop_owned_v_interface_T_'))
	}
	if name[0] != `d` || !ownership_synthetic_drop_name(name) {
		return false
	}
	if module_name := g.tc.fn_type_modules[name] {
		return module_name == 'builtin'
	}
	// A generic builtin drop can be specialized while transforming another
	// module (for example `sync.arc.Arc[[]string].drop`). Its concrete name is
	// synthesized after signature collection, so only the generic declaration
	// is present in `fn_type_modules`.
	base_name := if name.starts_with('drop_owned_v_interface_T_') {
		'drop_owned_v_interface'
	} else if name.starts_with('drop_owned_T_') {
		'drop_owned'
	} else {
		name
	}
	for candidate in [base_name, 'builtin.${base_name}', 'builtin__${base_name}'] {
		if module_name := g.tc.fn_type_modules[candidate] {
			if module_name == 'builtin' {
				return true
			}
		}
	}
	// Unqualified `drop_owned_T_*` names are reserved for these generated
	// specializations. User functions resolve with their module prefix.
	return name.starts_with('drop_owned_T_') || name.starts_with('drop_owned_v_interface_T_')
}

fn (mut g FlatGen) gen_fixed_array_get_call(node flat.Node, fn_name string, target_name string) bool {
	if node.children_count != 3
		|| (fn_name !in ['array_get', 'array__get'] && target_name !in ['array_get', 'array__get']) {
		return false
	}
	base_id := g.a.child(&node, 1)
	if _ := g.fixed_array_type_for_expr(base_id) {
		// `array_get` returns a pointer to the element. A fixed array already has
		// addressable C storage, so take the address of the indexed slot directly.
		is_ptr := g.usable_expr_type(base_id) is types.Pointer
		g.write('(void*)(&')
		if is_ptr {
			g.write('(*')
			g.gen_expr(base_id)
			g.write(')')
		} else {
			g.gen_expr(base_id)
		}
		g.write('[')
		g.gen_expr(g.a.child(&node, 2))
		g.write('])')
		return true
	}
	return false
}

fn (mut g FlatGen) fixed_array_type_for_expr(id flat.NodeId) ?types.ArrayFixed {
	typ := g.usable_expr_type(id)
	if fixed := array_fixed_type(types.unwrap_pointer(typ)) {
		return fixed
	}
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind != .ident || node.value.len == 0 {
		return none
	}
	if g.current_param_type(node.value) != none || g.cur_scope_has_local_name(node.value) {
		return none
	}
	mut candidates := []string{cap: 4}
	if g.tc.cur_module.len > 0 && g.tc.cur_module != 'main' && g.tc.cur_module != 'builtin' {
		candidates << '${g.tc.cur_module}.${node.value}'
	}
	candidates << node.value
	qualified_qname_id := g.tc.qualify_type_name(flat.source_type_id(node.value))
	qname := flat.source_type_name(qualified_qname_id)
	if qname != node.value {
		candidates << qname
	}
	cname := g.cname(node.value)
	if cname != node.value {
		candidates << cname
	}
	for candidate in candidates {
		if global_type := g.global_types[candidate] {
			if fixed := array_fixed_type(types.unwrap_pointer(global_type)) {
				return fixed
			}
		}
		if const_type := g.tc.const_types[candidate] {
			if fixed := array_fixed_type(types.unwrap_pointer(const_type)) {
				return fixed
			}
		}
	}
	return none
}

fn (g &FlatGen) voidptr_method_value_arg(arg_id flat.NodeId, expected &types.Type) bool {
	expected_ptr := unalias_type(expected) as types.Pointer
	if expected_ptr.base_type !is types.Void {
		return false
	}
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(arg_id)]
	if node.kind != .selector || node.children_count == 0 {
		return false
	}
	base_id := g.a.child(&node, 0)
	base_type := g.usable_expr_type(base_id)
	clean := types.unwrap_pointer(base_type)
	mut receiver_name := ''
	if clean is types.Struct {
		receiver_name = clean.name()
	} else if clean is types.Interface {
		receiver_name = clean.name()
	} else {
		return false
	}
	if _ := g.field_type(base_type, node.value) {
		return false
	}
	if clean is types.Interface {
		method_key := '${receiver_name}.${node.value}'
		if method_key in g.fn_decl_param_types || method_key in g.tc.fn_param_types {
			return true
		}
		if _ := g.interface_method_param_types(method_key) {
			return true
		}
		return false
	}
	return g.resolve_method_name(clean.source_type_id(), node.value).len > 0
}

// receiver_base_type supports receiver base type handling for FlatGen.
fn (g &FlatGen) receiver_base_type(base_id flat.NodeId) types.Type {
	if int(base_id) < 0 {
		return cgen_void_type
	}
	base_ref := g.a.node(base_id)
	base := g.a.nodes[int(base_id)]
	if base.kind == .paren && base.typ != 0 {
		declared := g.parse_node_type(base_ref)
		if declared !is types.Unknown && declared !is types.Void {
			return declared
		}
	}
	if base.kind == .selector {
		if typ := g.selector_declared_type(base_id) {
			return typ
		}
	}
	if base.kind == .index && base.value != 'range' && base.children_count > 0 {
		container_type := unalias_type(g.receiver_base_type(g.a.child(&base, 0)))
		is_fixed, _, fixed := fixed_array_index_info(container_type)
		if is_fixed {
			return *fixed.elem_type
		}
		is_array, _, array_type := array_index_info(container_type)
		if is_array {
			return *array_type.elem_type
		}
		clean_container := types.unwrap_pointer(container_type)
		if clean_container is types.Map {
			return *clean_container.value_type
		}
		if clean_container is types.String {
			return types.Type(types.u8_)
		}
	}
	if base.kind == .ident {
		if typ := g.current_param_type(base.value) {
			if base.typ != 0 {
				declared := g.parse_node_type(base_ref)
				if declared !is types.Unknown && declared !is types.Void
					&& declared.source_type_id() != typ.source_type_id() && flat.source_type_shape(base.typ).has(.dotted) {
					return declared
				}
			}
			return *typ
		}
		if typ := g.tc.expr_type(base_id) {
			if typ !is types.Unknown && typ !is types.Void
				&& !g.type_contains_generic_placeholder(typ) {
				// C generation does not walk the checker scope for each function. Use
				// the semantic type recorded for this receiver node before consulting
				// a possibly unrelated same-named local in the checker's final scope.
				return typ
			}
		}
		if typ := g.tc.cur_scope.lookup_id(base.name_id()) {
			return typ
		}
		if typ := g.global_type_for_ident(base.value) {
			return typ
		}
	}
	resolved := g.body_resolve_type(base_id)
	// Generic specialization can cache the runtime helper's erased array
	// result. The lowered call still records the concrete element type.
	if base.kind == .call && runtime_array_struct_type(resolved)
		&& flat.source_type_shape(base.typ).has(.array_type) {
		declared := g.parse_node_type(base_ref)
		if declared is types.Array && !cgen_type_contains_unknown(declared) {
			return declared
		}
	}
	return resolved
}

fn (g &FlatGen) global_type_for_ident(name string) ?types.Type {
	if g.global_types.len == 0 {
		return none
	}
	if !isnil(g.local_name_exceptions) {
		slot := global_name_filter_slot(name)
		if g.local_name_exceptions.global_name_bits[slot >> 6] & (u64(1) << (slot & 63)) == 0 {
			return none
		}
	}
	// qualify_name_in_module(cur_module, name), joined on the stack for the read.
	module_name := g.tc.cur_module
	if module_name.len > 0 && module_name != 'main' && module_name != 'builtin'
		&& !name.contains('.') {
		if module_name.len + 1 + name.len <= module_key_view_cap {
			mut buf := [module_key_view_cap]u8{}
			qname := unsafe { joined_key_view(&buf[0], module_name, `.`, name, 0, '') }
			if typ := g.global_types[qname] {
				return typ
			}
		} else if typ := g.global_types['${module_name}.${name}'] {
			return typ
		}
	}
	if typ := g.global_types[name] {
		return typ
	}
	if mod := g.global_modules[name] {
		module_qname := qualify_name_in_module(mod, name)
		if typ := g.global_types[module_qname] {
			return typ
		}
	}
	return none
}

fn (g &FlatGen) global_name_for_ident(name string) ?string {
	if name.starts_with('main.') || name.starts_with('builtin.') {
		bare := name.all_after('.')
		if bare in g.global_types {
			return bare
		}
	}
	qname := qualify_name_in_module(g.tc.cur_module, name)
	if qname != name && qname in g.global_types {
		return qname
	}
	if name in g.global_types {
		return name
	}
	if mod := g.global_modules[name] {
		module_qname := qualify_name_in_module(mod, name)
		if module_qname in g.global_types {
			return module_qname
		}
	}
	return none
}

// const_ident_type returns the type of the constant that an identifier names.
fn (g &FlatGen) const_ident_type(node &flat.Node) ?types.Type {
	key := g.tc.const_key_for_ident(node)?
	return g.tc.const_types[key] or { return none }
}

fn (g &FlatGen) const_type_for_arg_node(node flat.Node) ?types.Type {
	if node.kind == .ident {
		return g.const_ident_type(node)
	}
	if node.kind == .selector && node.children_count > 0 {
		base := g.a.child_node(&node, 0)
		if base.kind != .ident {
			return none
		}
		mod := g.import_alias_module(base.value) or { base.value }
		for key in ['${mod}.${node.value}', '${base.value}.${node.value}'] {
			if typ := g.tc.const_types[key] {
				return typ
			}
		}
	}
	return none
}

fn (mut g FlatGen) gen_current_mut_param_method_receiver(base_id flat.NodeId, wants_ptr bool) bool {
	if !wants_ptr {
		return false
	}
	if int(base_id) < 0 || int(base_id) >= g.a.nodes.len {
		return false
	}
	base := g.a.nodes[int(base_id)]
	if base.kind != .ident || !g.current_param_is_mut(base.value) {
		return false
	}
	if g.current_param_is_mut_pointer(base.value) {
		g.gen_expr(base_id)
	} else {
		g.write(g.current_param_use_cname(base.value))
	}
	return true
}

fn (mut g FlatGen) gen_stack_value_free_receiver(base_id flat.NodeId, method_name string) bool {
	if !method_name.ends_with('.free') || int(base_id) < 0 || int(base_id) >= g.a.nodes.len {
		return false
	}
	mut value_id := base_id
	mut base := g.a.node(value_id)
	// Lowered method calls have already added the receiver's address. An
	// explicit source pointer expression keeps its normal pointer semantics.
	if base.kind == .prefix && base.op == .amp && base.children_count == 1
		&& !base.pos.is_valid() {
		value_id = g.a.child(base, 0)
		base = g.a.node(value_id)
	}
	if base.kind != .ident || g.receiver_ident_storage_is_pointer(value_id)
		|| g.current_param_is_mut(base.value) {
		return false
	}
	base_type := g.receiver_base_type(value_id)
	if cgen_type_is_pointer_like(base_type) || cgen_type_is_pointer_like(g.usable_expr_type(value_id)) {
		return false
	}
	decl_id := g.fn_decl_nodes_by_name[fn_decl_module_key(g.tc.cur_module, method_name)] or {
		g.fn_decl_nodes_by_name[method_name] or { return false }
	}
	mut releases_receiver := false
	for call_id in g.a.free_method_receiver_calls(decl_id) {
		resolved := g.resolved_call_name(call_id) or { '' }
		if resolved.len == 0 {
			call := g.a.node(call_id)
			callee := g.a.child_node(call, 0)
			if callee.value == 'free' {
				// An unchanged cached method may not have been checked in an
				// incremental build. Resolve shadowing in its own lexical scope.
				if source_file := g.a.source_files[callee.pos.id] {
					module_name := g.tc.file_modules[source_file.name] or { '' }
					if g.tc.module_declares_fn(module_name, 'free')
						|| g.selective_import_call_key_in_file('free', source_file.name) != none {
						continue
					}
				}
			}
		}
		if resolved.len == 0 || resolved in ['free', 'builtin.free'] {
			releases_receiver = true
			break
		}
	}
	if !releases_receiver {
		return false
	}
	// A value's self-deallocating free method must receive a heap copy, not its
	// stack address. Keep child-only cleanup and existing heap receivers in place.
	base_ct := g.tc.c_type(base_type)
	g.write(g.heap_local_memdup_expr(g.expr_to_string(value_id).trim_space(), base_type, base_ct, false))
	return true
}

fn (mut g FlatGen) gen_deref_method_receiver(receiver_id flat.NodeId, expected types.Type) bool {
	if int(receiver_id) < 0 || int(receiver_id) >= g.a.nodes.len {
		return false
	}
	receiver := g.a.nodes[int(receiver_id)]
	if receiver.kind != .prefix || receiver.op != .mul || receiver.children_count == 0 {
		return false
	}
	child_id := g.a.child(&receiver, 0)
	child_type := g.usable_expr_type(child_id)
	if cgen_type_pointer_depth(child_type) > cgen_type_pointer_depth(expected) {
		g.gen_expr(receiver_id)
	} else {
		g.gen_expr(child_id)
	}
	return true
}

fn (mut g FlatGen) gen_pointer_backed_param_arg(arg_id flat.NodeId, expected types.Type) bool {
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return false
	}
	arg := g.a.nodes[int(arg_id)]
	if arg.kind != .ident {
		return false
	}
	param_type := g.current_param_type(arg.value) or { return false }
	if expected is types.Pointer {
		expected_ptr := expected as types.Pointer
		if param_type is types.Pointer {
			if !g.type_names_match(param_type.base_type, expected_ptr.base_type) {
				return false
			}
			g.write(g.local_decl_cname(arg.value))
			return true
		}
	}
	return false
}

fn (mut g FlatGen) method_decl_receiver_wants_ptr(actual_fn string, method_name string, fallback string) bool {
	for name in [actual_fn, g.cname(actual_fn), method_name, g.cname(method_name), fallback,
		g.cname(fallback)] {
		params := g.param_types_from_decl(name, fallback)
		if params.len > 0 {
			return params[0] is types.Pointer
		}
	}
	return false
}

fn (g &FlatGen) method_receiver_is_mut(method_name string) bool {
	return g.fn_decl_mut_receivers[method_name] or { false }
}

fn (mut g FlatGen) mut_receiver_arg_wants_addr(fn_name string, arg_id flat.NodeId) bool {
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return false
	}
	arg_node := g.a.nodes[int(arg_id)]
	if arg_node.kind != .ident {
		return false
	}
	if g.local_storage_is_shared(arg_node.value) {
		return !g.fn_param_is_shared_for_call(0, fn_name, '', '', '')
			&& g.fn_first_param_is_mut_receiver(fn_name)
	}
	if g.local_storage_is_pointer(arg_node.value) {
		return false
	}
	arg_is_pointer_param := (g.current_param_type(arg_node.value) or { types.empty_type }) is types.Pointer
	if arg_is_pointer_param {
		return false
	}
	arg_type := g.usable_expr_type(arg_id)
	if arg_type is types.Pointer {
		return false
	}
	return g.fn_first_param_is_mut_receiver(fn_name)
}

// fn_first_param_is_mut_receiver reports whether a call target's first
// parameter is a mut receiver/pointer. Pure per fn name given the fixed
// signature tables, and asked once per call site — memoized.
fn (mut g FlatGen) fn_first_param_is_mut_receiver(fn_name string) bool {
	if !isnil(g.mut_recv_facts) {
		mut cache := g.mut_recv_facts
		cached := cache.get(fn_name)
		if cached != 0 {
			return cached > 0
		}
	}
	result := g.fn_first_param_is_mut_receiver_uncached(fn_name)
	if !isnil(g.mut_recv_facts) {
		mut cache := g.mut_recv_facts
		cache.put(fn_name, if result { i8(1) } else { i8(-1) })
	}
	return result
}

fn (mut g FlatGen) fn_first_param_is_mut_receiver_uncached(fn_name string) bool {
	mut names := []string{}
	if fn_name.contains('.') || fn_name.contains('__') {
		names << fn_name
		names << g.cname(fn_name)
	}
	direct_name := g.direct_call_name(fn_name)
	if direct_name != fn_name && direct_name != g.cname(fn_name) {
		names << direct_name
		names << g.cname(direct_name)
	}
	for name in names {
		if params := g.fn_decl_param_types[name] {
			if params.len > 0 {
				return params[0] is types.Pointer
			}
		}
	}
	for name in names {
		if g.method_receiver_is_mut(name) {
			return true
		}
	}
	return false
}

fn (g &FlatGen) c_style_mut_receiver_arg_wants_addr(fn_name string, arg_id flat.NodeId) bool {
	if !fn_name.contains('__') {
		return false
	}
	arg_node := g.a.nodes[int(arg_id)]
	if arg_node.kind != .ident || g.local_storage_is_pointer(arg_node.value) {
		return false
	}
	arg_is_pointer_param := (g.current_param_type(arg_node.value) or { types.empty_type }) is types.Pointer
	if arg_is_pointer_param {
		return false
	}
	arg_type := g.usable_expr_type(arg_id)
	if arg_type is types.Pointer {
		return false
	}
	receiver_ct := g.tc.c_type(types.unwrap_pointer(arg_type))
	short_receiver := g.flattened_generic_struct_c_type_short_name(receiver_ct)
	if short_receiver.len == 0 || !fn_name.contains(short_receiver) {
		return false
	}
	method := fn_name.all_after_last('__')
	if method.len == 0 {
		return false
	}
	dot_method := '.${method}'
	underscore_method := '__${method}'
	for name, is_mut in g.fn_decl_mut_receivers {
		if !is_mut {
			continue
		}
		if !name.contains(short_receiver) {
			continue
		}
		if name == method || name.ends_with(dot_method) || name.ends_with(underscore_method) {
			return true
		}
	}
	return false
}

fn concrete_receiver_type(base_type types.Type) types.Type {
	clean_type := types.unwrap_pointer(base_type)
	if clean_type is types.Alias {
		return *clean_type.base_type
	}
	return clean_type
}

fn cgen_is_channel_close_receiver_type(base_type &types.Type) bool {
	clean_type := concrete_receiver_type(base_type)
	if clean_type is types.Channel {
		return true
	}
	name_id := flat.source_type_syntax(clean_type.source_type_id()).pointer_base()
	return name_id == flat.source_type_id('chan') || flat.source_type_shape(name_id).has(.channel_type)
}

fn (g &FlatGen) receiver_storage_type(base_id flat.NodeId) ?types.Type {
	if int(base_id) < 0 || int(base_id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(base_id)]
	if node.kind == .selector && node.children_count > 0 {
		parent_type := g.tc.resolve_type(g.a.child(&node, 0))
		return g.field_type(parent_type, node.value)
	}
	return none
}

fn (g &FlatGen) receiver_ident_storage_is_pointer(base_id flat.NodeId) bool {
	mut id := base_id
	mut depth := 0
	// `(ctrl)` emits the same C value as `ctrl`, so a parenthesized receiver has
	// to answer the storage question for the ident it wraps.
	for depth < 32 && int(id) >= 0 && int(id) < g.a.nodes.len {
		node := g.a.nodes[int(id)]
		if node.kind != .paren || node.children_count != 1 {
			break
		}
		id = g.a.child(&node, 0)
		depth++
	}
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind != .ident {
		return false
	}
	if g.local_storage_is_pointer(node.value) {
		return true
	}
	if typ := g.tc.cur_scope.lookup_id(node.name_id()) {
		return typ is types.Pointer
	}
	return false
}

fn (g &FlatGen) receiver_needs_address(base_id flat.NodeId, base_type &types.Type) bool {
	if int(base_id) >= 0 && int(base_id) < g.a.nodes.len {
		node := g.a.nodes[int(base_id)]
		if node.kind == .ident && g.local_storage_is_pointer(node.value) {
			return false
		}
		if node.kind == .selector {
			if storage_type := g.receiver_storage_type(base_id) {
				return storage_type !is types.Pointer
			}
		}
	}
	return base_type !is types.Pointer
}

fn (g &FlatGen) interface_receiver_needs_address(base_id flat.NodeId, base_type &types.Type) bool {
	if int(base_id) >= 0 && int(base_id) < g.a.nodes.len {
		node := g.a.nodes[int(base_id)]
		if node.kind == .ident {
			if typ := g.tc.cur_scope.lookup_id(node.name_id()) {
				if typ is types.Pointer {
					clean := types.unwrap_pointer(typ)
					if clean is types.Interface {
						return false
					}
				}
			}
		}
	}
	actual := g.usable_expr_type(base_id)
	if actual is types.Pointer {
		clean := types.unwrap_pointer(actual)
		if clean is types.Interface {
			return false
		}
	}
	return g.receiver_needs_address(base_id, base_type)
}

fn (mut g FlatGen) gen_interface_method_call(node flat.Node, fn_node flat.Node, base_type types.Type) bool {
	clean0 := types.unwrap_all_pointers(base_type)
	mut clean := clean0
	if clean0 is types.Alias {
		clean = clean0.base_type
	}
	if clean !is types.Interface {
		return false
	}
	iface := clean as types.Interface
	base_id := g.a.child(fn_node, 0)
	receiver_name_id := g.interface_receiver_application_name(base_id, iface.source_type_id())
	iface_name_id := g.specialized_interface_name_for_method_call(node, receiver_name_id, fn_node.value)
	if g.is_ierror_type_name(iface_name_id) {
		return false
	}
	if iface_name_id !in g.interfaces {
		iface_base_id, _, iface_is_specialized := parse_shared_generic_app_parts_id(iface_name_id)
		if !iface_is_specialized || iface_base_id !in g.interfaces {
			return false
		}
	}
	if _ := g.field_type(base_type, fn_node.value) {
		return false
	}
	iface_name := flat.source_type_name(iface_name_id)
	method_name := '${iface_name}.${fn_node.value}'
	param_types := g.interface_method_param_types(method_name) or { []types.Type{} }
	g.write(g.cname(method_name))
	g.write('(')
	pointer_depth := cgen_type_pointer_depth(base_type)
	if pointer_depth > 1 {
		// A `for mut item in []&Iface` variable is stored as `Iface**`, while the
		// dispatcher takes the `Iface*` that the array element holds.
		g.write('*'.repeat(pointer_depth - 1))
		g.write('(')
		g.gen_expr(base_id)
		g.write(')')
	} else {
		needs_address := g.interface_receiver_needs_address(base_id, base_type)
		wrap_rvalue := needs_address && !g.receiver_is_lvalue(base_id)
		if wrap_rvalue {
			g.write('&((${g.value_c_type(base_type)}[]){')
		} else if needs_address {
			g.write('&')
		}
		g.gen_expr(base_id)
		if wrap_rvalue {
			g.write('})[0]')
		}
	}
	mut emitted_arg_count := 0
	for i in 1 .. node.children_count {
		arg_id := g.a.child(&node, i)
		if int(arg_id) < 0 {
			continue
		}
		arg_node := g.a.nodes[int(arg_id)]
		g.write(', ')
		emitted_arg_count++
		param_idx := i
		if param_idx < param_types.len {
			if g.gen_indirect_value_argument(arg_id, param_types[param_idx]) {
				continue
			}
			if g.gen_fixed_array_pointer_lvalue_arg(arg_id, param_types[param_idx]) {
				continue
			}
			if fixed := array_fixed_type(param_types[param_idx]) {
				g.gen_fixed_array_data_arg(arg_id, fixed)
				continue
			}
			if g.gen_pointer_arg_from_array_literal(arg_node, param_types[param_idx]) {
				continue
			}
			if g.gen_mut_sum_lvalue_arg(arg_id, param_types[param_idx]) {
				continue
			}
			if child_id := g.addressed_rvalue_arg(arg_node) {
				pt := param_types[param_idx]
				if g.gen_addressed_rvalue_arg(child_id, pt) {
					continue
				}
			}
			emitted_variant := g.gen_sum_variant_arg(arg_id, param_types[param_idx])
			if !emitted_variant {
				if g.gen_optional_arg(arg_id, param_types[param_idx]) {
					// handled
				} else if g.gen_embedded_interface_receiver(arg_id, g.usable_expr_type(arg_id), param_types[param_idx], param_types[param_idx] is types.Pointer) {
					// handled
				} else {
					g.gen_arg_for_expected_type(arg_id, param_types[param_idx])
				}
			}
		} else {
			g.gen_expr(arg_id)
		}
	}
	expected_args := if param_types.len > 0 { param_types.len - 1 } else { 0 }
	if emitted_arg_count < expected_args {
		for pi in emitted_arg_count .. expected_args {
			g.write(', ')
			g.gen_default_value_for_type(param_types[pi + 1])
		}
	}
	g.write(')')
	return true
}

// A specialized receiver annotation preserves collision-locked main arguments
// that a semantic type name can render without its main qualifier.
fn (g &FlatGen) interface_receiver_application_name(id flat.NodeId, fallback_id u32) u32 {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return fallback_id }
	mut type_id := flat.source_type_syntax(g.a.nodes[int(id)].typ).trimmed()
	for flat.source_type_shape(type_id).has(.pointer) {
		type_id = flat.source_type_syntax(flat.source_type_syntax(type_id).raw_base()).trimmed()
	}
	syntax := flat.source_type_syntax(type_id)
	if !syntax.cgen_raw_app_valid() || g.tc.interface_metadata_name(syntax.cgen_raw_app_base()) != g.tc.interface_metadata_name(fallback_id) {
		return fallback_id
	}
	for arg in syntax.cgen_raw_app_args() {
		if codegen_generic_arg_is_unresolved(arg) { return fallback_id }
	}
	return type_id
}

// specialized_interface_name_for_method_call resolves the receiver application spelling ID.
fn (g &FlatGen) specialized_interface_name_for_method_call(node flat.Node, iface_name_id u32, method string) u32 {
	syntax := flat.source_type_syntax(iface_name_id)
	is_generic := syntax.cgen_raw_app_valid()
	iface_args := syntax.cgen_raw_app_args()
	raw_base_id := if is_generic { syntax.cgen_raw_app_base() } else { iface_name_id }
	base_id := g.tc.interface_metadata_name(raw_base_id)
	params := g.tc.interface_generic_params[base_id] or { return iface_name_id }
	if params.len == 0 {
		return iface_name_id
	}
	mut inferred := map[u32]u32{}
	if is_generic && iface_args.len == params.len {
		mut all_concrete := true
		for i, arg in iface_args {
			if codegen_generic_arg_is_unresolved(arg) {
				all_concrete = false
				continue
			}
			inferred[params[i]] = arg
		}
		if all_concrete {
			return iface_name_id
		}
	}
	decl_key := g.interface_method_signature_key(base_id, method) or { return iface_name_id }
	param_types := g.tc.fn_param_type_texts.type_ids(decl_key) or {
		semantic := g.tc.fn_param_types[decl_key] or { return iface_name_id }
		semantic.map(it.source_type_id())
	}
	arg_count := node.children_count - 1
	param_offset := if param_types.len == arg_count { -1 } else { 0 }
	for i in 1 .. node.children_count {
		param_idx := i + param_offset
		if param_idx < 0 || param_idx >= param_types.len {
			break
		}
		arg_id := g.a.child(&node, i)
		arg_node := g.a.nodes[int(arg_id)]
		mut arg_type := arg_node.typ
		if arg_type == 0 || flat.source_type_syntax(arg_type).cgen_generic_placeholder() {
			arg_type = g.generic_call_arg_type_text(arg_id)
		}
		if flat.source_type_syntax(arg_type).cgen_generic_placeholder() {
			resolved_arg := g.usable_expr_type(arg_id).source_type_id()
			if resolved_arg != 0 { arg_type = resolved_arg }
		}
		if arg_type != 0 {
			infer_codegen_generic_type_args(param_types[param_idx], arg_type, mut inferred)
		}
	}
	mut args := []u32{cap: params.len}
	for param in params {
		arg := inferred[param] or { return iface_name_id }
		if arg == 0 || flat.source_type_syntax(arg).cgen_generic_placeholder() {
			return iface_name_id
		}
		args << flat.source_type_syntax(arg).main_removed()
	}
	application_base := if raw_base_id in g.interfaces {
		raw_base_id
	} else {
		base_id
	}
	mut parts := [application_base]
	parts << args
	return flat.source_type_composition(.generic, parts)
}

@[direct_array_access]
fn (g &FlatGen) call_target_name(id flat.NodeId) string {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return ''
	}
	node_ref := g.a.node(id)
	node := g.a.nodes[int(id)]
	match node.kind {
		.ident {
			if g.const_call_name_is_absent(node) {
				return node.value
			}
			// A bare call target resolves to a function in the current module before a
			// same-spelled imported or module constant. For example, builtin.f32_max()
			// must not be rewritten to the math.internal.f32_max constant.
			if node.value in g.tc.fn_ret_types || node.value in g.tc.fn_param_types
				|| g.non_generic_fn_decl_exists_in_module(node.value, g.tc.cur_module) {
				return node.value
			}
			if target := g.const_fn_call_target_name(node) {
				return target
			}
			return node.value
		}
		.selector {
			if target := g.const_fn_call_target_name(node) {
				return target
			}
			if node.children_count == 0 {
				return node.value
			}
			base := g.a.child_node(node_ref, 0)
			if base.kind == .ident {
				if mod := g.import_alias_module(base.value) {
					return '${mod}.${node.value}'
				}
				return '${base.value}.${node.value}'
			}
			return node.value
		}
		.index {
			if node.children_count > 0 {
				return g.call_target_name(g.a.child(&node, 0))
			}
			return node.value
		}
		else {
			return node.value
		}
	}
}

// Match replace('__', '.').all_after_last('.') without allocating transformed names.
// Consume underscore pairs from the left so an odd trailing underscore is preserved.
// The result is a view into `name`; callers only hash it or read it.
@[direct_array_access; inline]
fn const_call_name_suffix(name string) string {
	for i := name.len - 1; i >= 0; i-- {
		if name[i] == `.` {
			return name.substr_unsafe(i + 1, name.len)
		}
		if name[i] == `_` && i > 0 && name[i - 1] == `_` {
			mut start := i - 1
			for start > 0 && name[start - 1] == `_` {
				start--
			}
			// An odd run leaves its last underscore after the last pair.
			return name.substr_unsafe(i + 1 - ((i + 1 - start) & 1), name.len)
		}
	}
	return name
}

@[direct_array_access]
fn (mut idx ConstShortIndex) mark_call_name(name string) {
	suffix := const_call_name_suffix(name)
	slot := global_name_filter_slot(suffix)
	idx.call_names[slot >> 6] |= u64(1) << u32(slot & 63)
	bit := const_call_name_bit(suffix)
	idx.call_name_bits[bit >> 6] |= u64(1) << (bit & 63)
}

// Normal generation freezes the const tables before sharing this index with workers.
// Focused helpers and newly registered constants keep the complete lookup path.
@[inline]
fn (g &FlatGen) const_call_name_is_absent(node &flat.Node) bool {
	if node.kind !in [.ident, .selector] || isnil(g.const_short_index) {
		return false
	}
	idx := g.const_short_index
	if !idx.call_names_ready || idx.call_const_vals_count != g.const_vals.len
		|| idx.call_const_exprs_count != g.tc.const_exprs.len
		|| idx.call_const_types_count != g.tc.const_types.len
		|| idx.call_const_suffixes_count != g.tc.const_suffixes.len {
		return false
	}
	suffix := const_call_name_suffix(node.value)
	// Rightmost overlapping underscore pairs can strip this leading underscore.
	if suffix.len > 0 && suffix[0] == `_` {
		return false
	}
	slot := global_name_filter_slot(suffix)
	if idx.call_names[slot >> 6] & (u64(1) << u32(slot & 63)) != 0 {
		// Marked names set both filters, so a clear bit here proves a miss too.
		bit := const_call_name_bit(suffix)
		return idx.call_name_bits[bit >> 6] & (u64(1) << (bit & 63)) == 0
	}
	return true
}

@[direct_array_access]
fn (g &FlatGen) const_fn_call_target_name(node &flat.Node) ?string {
	if g.const_call_name_is_absent(node) {
		return none
	}
	// Parameters and local callbacks keep their lexical binding, even if another
	// module publishes a function constant with the same name.
	if node.kind == .ident && g.selector_base_is_local_value(node.value) {
		return none
	}
	key := g.const_key_for_call_target(node) or { g.const_ref_name_from_node(node) }
	if key.len == 0 {
		return none
	}
	expr_id := g.tc.const_exprs[key] or { g.const_vals[key] or { return none } }
	if int(expr_id) < 0 || int(expr_id) >= g.a.nodes.len {
		return none
	}
	expr := g.a.nodes[int(expr_id)]
	match expr.kind {
		.ident, .selector, .index {
			target := g.call_target_name(expr_id)
			if target in g.tc.fn_ret_types || target in g.tc.fn_param_types
				|| g.cname(target) in g.tc.fn_ret_types || g.cname(target) in g.tc.fn_param_types {
				return target
			}
			typ := g.const_fn_call_type(node, key, expr_id)
			if flat.source_type_syntax(typ.source_type_id()).function_space_prefix() {
				return target
			}
			return none
		}
		else {
			typ := g.const_fn_call_type(node, key, expr_id)
			if _ := fn_type_from(typ) {
				return g.const_ident_c_name(key)
			}
			return none
		}
	}
}

fn (g &FlatGen) const_fn_call_type(node flat.Node, key string, expr_id flat.NodeId) types.Type {
	if node.kind == .selector {
		if typ := g.tc.selector_const_type(node) {
			return typ
		}
	}
	return g.tc.const_types[key] or { g.tc.resolve_type(expr_id) }
}

fn (g &FlatGen) const_key_for_call_target(node &flat.Node) ?string {
	if node.kind == .index && node.children_count > 0 {
		return g.const_key_for_call_target(g.a.child_node(node, 0))
	}
	if node.kind == .ident && !node.value.contains('.') {
		return g.tc.const_key_for_ident(node)
	}
	name := g.call_target_key(node)
	if name.len == 0 {
		return none
	}
	if name in g.tc.const_types {
		return name
	}
	if key := g.tc.const_suffixes[name] {
		if key.len > 0 {
			return key
		}
	}
	return none
}

fn (g &FlatGen) call_target_key(node &flat.Node) string {
	match node.kind {
		.ident {
			if node.value.len == 0 {
				return ''
			}
			if g.tc.cur_module.len > 0 && g.tc.cur_module != 'main' && g.tc.cur_module != 'builtin' {
				qname := '${g.tc.cur_module}.${node.value}'
				if qname in g.tc.const_types {
					return qname
				}
			}
			return node.value
		}
		.selector {
			if node.children_count == 0 {
				return node.value
			}
			base := g.a.child_node(node, 0)
			if base.kind != .ident {
				return ''
			}
			mod := g.import_alias_module(base.value) or { base.value }
			qname := '${mod}.${node.value}'
			if qname in g.tc.const_types {
				return qname
			}
			return '${base.value}.${node.value}'
		}
		.index {
			if node.children_count > 0 {
				return g.call_target_key(g.a.child_node(node, 0))
			}
			return node.value
		}
		else {
			return ''
		}
	}
}

fn (g &FlatGen) call_has_selector_name(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind == .selector && node.value == name {
		return true
	}
	for i in 0 .. node.children_count {
		if g.call_has_selector_name(g.a.child(&node, i), name) {
			return true
		}
	}
	return false
}

fn json_string_content_escape(value string) string {
	mut out := strings.new_builder(value.len)
	for i in 0 .. value.len {
		c := value[i]
		match c {
			`"` {
				out.write_string('\\"')
			}
			`\\` {
				out.write_string('\\\\')
			}
			8 {
				out.write_string('\\b')
			}
			12 {
				out.write_string('\\f')
			}
			`\n` {
				out.write_string('\\n')
			}
			`\r` {
				out.write_string('\\r')
			}
			`\t` {
				out.write_string('\\t')
			}
			else {
				if c < 32 {
					out.write_string('\\u00')
					out.write_u8('0123456789abcdef'[int((c >> 4) & 15)])
					out.write_u8('0123456789abcdef'[int(c & 15)])
				} else {
					out.write_u8(c)
				}
			}
		}
	}
	return out.str()
}

fn decode_attribute_string(raw_value string) string {
	mut value := raw_value.trim_space()
	mut is_raw := false
	if value.len >= 3 && value[0] == `r` && value[1] in [`'`, `"`]
		&& value[value.len - 1] == value[1] {
		is_raw = true
		value = value[1..]
	}
	if value.len < 2 || value[0] !in [`'`, `"`] || value[value.len - 1] != value[0] {
		return value
	}
	inner := value[1..value.len - 1]
	if is_raw || !inner.contains('\\') {
		return inner
	}
	mut out := strings.new_builder(inner.len)
	mut i := 0
	for i < inner.len {
		if inner[i] != `\\` || i + 1 >= inner.len {
			out.write_u8(inner[i])
			i++
			continue
		}
		next := inner[i + 1]
		hex_len := match next {
			`x` { 2 }
			`u` { 4 }
			`U` { 8 }
			else { 0 }
		}

		if hex_len > 0 && i + 2 + hex_len <= inner.len {
			if code := attribute_string_hex(inner, i + 2, hex_len) {
				if next == `x` {
					out.write_u8(u8(code))
				} else {
					out.write_rune(rune(code))
				}
				i += 2 + hex_len
				continue
			}
		}
		match next {
			`n` {
				out.write_u8(`\n`)
			}
			`t` {
				out.write_u8(`\t`)
			}
			`r` {
				out.write_u8(`\r`)
			}
			`\\` {
				out.write_u8(`\\`)
			}
			`'` {
				out.write_u8(`'`)
			}
			`"` {
				out.write_u8(`"`)
			}
			`$` {
				out.write_u8(`$`)
			}
			`0` {
				out.write_u8(0)
			}
			`a` {
				out.write_u8(7)
			}
			`b` {
				out.write_u8(8)
			}
			`f` {
				out.write_u8(12)
			}
			`v` {
				out.write_u8(11)
			}
			else {
				out.write_u8(`\\`)
				out.write_u8(next)
			}
		}

		i += 2
	}
	return out.str()
}

fn attribute_string_hex(value string, start int, count int) ?u32 {
	mut code := u32(0)
	for i in 0 .. count {
		ch := value[start + i]
		digit := if ch >= `0` && ch <= `9` {
			int(ch - `0`)
		} else if ch >= `a` && ch <= `f` {
			int(ch - `a`) + 10
		} else if ch >= `A` && ch <= `F` {
			int(ch - `A`) + 10
		} else {
			return none
		}
		code = (code << 4) | u32(digit)
	}
	return code
}

fn (g &FlatGen) is_veb_json_result_call(fn_node &flat.Node) bool {
	if fn_node.kind == .ident {
		if fn_node.value in ['veb.Context.json', 'veb.Context.json_pretty'] {
			return true
		}
		if fn_node.value !in ['Context.json', 'Context.json_pretty'] {
			return false
		}
		if fn_node.value in g.tc.fn_param_types || fn_node.value in g.tc.fn_ret_types {
			return false
		}
		return g.type_name_known_in_current_module('Context')
			&& g.type_embeds_veb_context(g.tc.parse_type(flat.source_type_id('Context')))
	}
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return false
	}
	if fn_node.value !in ['json', 'json_pretty'] {
		return false
	}
	receiver_id := g.a.child(fn_node, 0)
	receiver_type := types.unwrap_pointer(g.tc.resolve_type(receiver_id))
	if receiver_type is types.Struct {
		if receiver_type.source_type_id() != cgen_veb_context_source_type {
			method_name := '${receiver_type.name()}.${fn_node.value}'
			if method_name in g.tc.fn_param_types || method_name in g.tc.fn_ret_types {
				return false
			}
		}
	}
	if embedded_method := g.embedded_method_name_for_type(receiver_type, fn_node.value) {
		return embedded_method in ['veb.Context.json', 'veb.Context.json_pretty']
	}
	return g.is_veb_context_receiver(receiver_id)
}

fn (g &FlatGen) is_veb_context_receiver(id flat.NodeId) bool {
	typ := g.tc.resolve_type(id)
	return g.type_embeds_veb_context(typ)
}

fn (g &FlatGen) type_embeds_veb_context(typ &types.Type) bool {
	clean := types.unwrap_pointer(typ)
	if clean is types.Alias {
		return g.type_embeds_veb_context(clean.base_type)
	}
	if clean !is types.Struct {
		return false
	}
	if clean.source_type_id() == cgen_veb_context_source_type {
		return true
	}
	fields := g.struct_fields_for_type(clean.source_type_id()) or { return false }
	for field in fields {
		embedded_type_id := g.embedded_field_type_name(field)
		if embedded_type_id == cgen_veb_context_source_type {
			return true
		}
		if embedded_type_id != 0
			&& g.type_embeds_veb_context(g.tc.parse_type(embedded_type_id)) {
			return true
		}
	}
	return false
}

fn (g &FlatGen) is_missing_middleware_use_call(fn_node &flat.Node) bool {
	if fn_node.kind == .ident {
		if !fn_node.value.ends_with('.use') {
			return false
		}
		if fn_node.value in g.tc.fn_param_types || fn_node.value in g.tc.fn_ret_types {
			return false
		}
		receiver := fn_node.value.all_before_last('.')
		return g.struct_has_middleware_receiver(flat.source_type_id(receiver))
	}
	if fn_node.kind != .selector || fn_node.value != 'use' || fn_node.children_count == 0 {
		return false
	}
	base_type := g.tc.resolve_type(g.a.child(fn_node, 0))
	clean_type := types.unwrap_pointer(base_type)
	if clean_type !is types.Struct {
		return false
	}
	clean_name := types.Type(clean_type).name()
	method_name := '${clean_name}.use'
	if method_name in g.tc.fn_param_types || method_name in g.tc.fn_ret_types {
		return false
	}
	return g.struct_has_middleware_receiver(clean_type.source_type_id())
}

fn (g &FlatGen) struct_has_middleware_receiver(type_name_id u32) bool {
	if is_middleware_type_name(type_name_id) {
		return true
	}
	fields := g.struct_fields_for_type(type_name_id) or { return false }
	for field in fields {
		embedded_type_name := g.embedded_field_type_name(field)
		if is_middleware_type_name(embedded_type_name) {
			return true
		}
	}
	return false
}

fn is_middleware_type_name(name_id u32) bool {
	return flat.source_type_syntax(name_id).generic_base() == flat.source_type_id('veb.Middleware')
}

fn (g &FlatGen) call_default_return_type(id flat.NodeId) types.Type {
	if g.expected_expr_type is types.OptionType || g.expected_expr_type is types.ResultType {
		return g.expected_expr_type
	}
	if g.expected_expr_is_optional_struct() {
		return g.expected_expr_type
	}
	if g.expected_expr_type is types.Pointer {
		return g.expected_expr_type
	}
	if g.expected_expr_type is types.String {
		return g.expected_expr_type
	}
	if typ := g.tc.expr_type(id) {
		if typ !is types.Unknown && typ !is types.Void {
			return typ
		}
	}
	if int(id) >= 0 && int(id) < g.a.nodes.len {
		node_ref := g.a.node(id)
		node := g.a.nodes[int(id)]
		if node.typ != 0 && node.typ != flat.source_type_unknown {
			typ := g.parse_node_type(node_ref)
			if typ !is types.Unknown && typ !is types.Void {
				return typ
			}
		}
	}
	return g.tc.resolve_type(id)
}

// type_arg_source_id returns the source spelling of an expression node naming a type,
// such as the generic arguments of `Box[Foo, []int]`, or zero when it is not a type.
fn (g &FlatGen) type_arg_source_id(id flat.NodeId) u32 {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return 0
	}
	node := g.a.nodes[int(id)]
	match node.kind {
		.ident, .map_init, .struct_decl, .struct_init {
			return node.source_value_id()
		}
		.selector {
			if node.children_count == 0 {
				return node.source_value_id()
			}
			base := g.type_arg_source_id(g.a.child(&node, 0))
			if base == 0 {
				return node.source_value_id()
			}
			return flat.source_type_composition_two(.qualified, base, node.source_value_id())
		}
		.index {
			if node.children_count < 2 || node.value == 'range' {
				return 0
			}
			base := g.type_arg_source_id(g.a.child(&node, 0))
			if base == 0 {
				return 0
			}
			mut parts := [base]
			for i in 1 .. node.children_count {
				arg := g.type_arg_source_id(g.a.child(&node, i))
				if arg == 0 {
					return 0
				}
				parts << arg
			}
			return flat.source_type_composition(.generic, parts)
		}
		.array_init {
			if node.source_value_id() != 0 {
				return flat.source_type_composition_one(.array, node.source_value_id())
			}
			return 0
		}
		.prefix {
			if node.children_count == 0 {
				return 0
			}
			child := g.type_arg_source_id(g.a.child(&node, 0))
			if child == 0 {
				return 0
			}
			if node.op == .amp {
				return flat.source_type_composition_one(.pointer, child)
			}
			return child
		}
		else {
			return 0
		}
	}
}

fn (g &FlatGen) embedded_method_name_for_type(base_type &types.Type, method string) ?string {
	type_name := g.type_lookup_name(base_type)
	if type_name == 0 || method.len == 0 {
		return none
	}
	return g.embedded_method_name_for_struct(type_name, method)
}

fn (g &FlatGen) embedded_method_name_for_struct(type_name_id u32, method string) ?string {
	fields := g.struct_fields_for_type(type_name_id) or { return none }
	for field in fields {
		embedded_type_name := g.embedded_field_type_name(field)
		if embedded_type_name == 0 {
			continue
		}
		method_name := '${flat.source_type_name(embedded_type_name)}.${method}'
		if method_name in g.tc.fn_param_types {
			return method_name
		}
		if found := g.embedded_method_name_for_struct(embedded_type_name, method) {
			return found
		}
	}
	return none
}

fn (mut g FlatGen) gen_embedded_method_receiver(base_id flat.NodeId, base_type types.Type, expected_type types.Type, wants_ptr bool) bool {
	path := g.embedded_receiver_path_for_expected(base_type, expected_type) or { return false }
	target_is_ptr := path[path.len - 1].typ is types.Pointer
	if wants_ptr && !target_is_ptr {
		g.write('&')
	} else if !wants_ptr && target_is_ptr {
		g.write('*')
	}
	needs_paren := g.a.nodes[int(base_id)].kind !in [.ident, .selector]
	if needs_paren {
		g.write('(')
	}
	g.gen_expr(base_id)
	if needs_paren {
		g.write(')')
	}
	// A `mut` parameter is passed as a pointer in C even when its V type is a
	// value, so ask the codegen about the ident's storage before choosing the
	// first accessor. Without this, a promoted method reached through an embedded
	// field of such a parameter emits `base.field` instead of `base->field`.
	mut access_is_ptr := cgen_type_is_pointer_like(base_type)
		|| g.receiver_ident_storage_is_pointer(base_id)
	for field in path {
		op := if access_is_ptr { '->' } else { '.' }
		g.write('${op}${c_field_name(field.name)}')
		access_is_ptr = field.typ is types.Pointer
	}
	return true
}

// gen_promoted_receiver_of_reference_call emits the address of the embedded struct
// in the value that a call returns a reference to: `&(app.me())->Counter` for a
// `mut` method that `App` has from its embedded `Counter`.
fn (mut g FlatGen) gen_promoted_receiver_of_reference_call(call_id flat.NodeId, param_type types.Type) bool {
	call_type := cgen_unalias_type(g.usable_expr_type(call_id))
	return call_type is types.Pointer
		&& g.gen_embedded_method_receiver(call_id, call_type, param_type, true)
}

fn (mut g FlatGen) gen_embedded_named_method_receiver(base_id flat.NodeId, base_type types.Type, method string, resolved_method_name string, emitted_callee_name string, wants_ptr bool) bool {
	embedded_name := g.embedded_method_name_for_type(base_type, method) or { return false }
	if embedded_name != resolved_method_name
		&& (emitted_callee_name.len == 0 || g.cname(embedded_name) != emitted_callee_name) {
		return false
	}
	params := g.tc.fn_param_types[embedded_name] or { return false }
	if params.len == 0 {
		return false
	}
	return g.gen_embedded_method_receiver(base_id, base_type, params[0], wants_ptr)
}

fn (mut g FlatGen) gen_embedded_interface_receiver(base_id flat.NodeId, base_type types.Type, expected_type types.Type, wants_ptr bool) bool {
	if wants_ptr {
		return false
	}
	source_iface := g.interface_receiver_name(base_type)
	target_iface := g.interface_receiver_name(expected_type)
	if source_iface == 0 || target_iface == 0 || source_iface == target_iface {
		return false
	}
	if !g.tc.interface_implements_interface(source_iface, target_iface) {
		return false
	}
	mappings := g.interface_receiver_type_id_mappings(source_iface, target_iface)
	if mappings.len == 0 {
		return false
	}
	target_ct := g.tc.c_type(types.unwrap_pointer(expected_type))
	base_is_ptr := cgen_type_is_pointer_like(base_type)
	if !g.interface_receiver_base_expr_is_reusable(base_id) {
		source_ct := g.tc.c_type(base_type)
		tmp := g.tmp_name()
		g.write('({ ${source_ct} ${tmp} = ')
		g.gen_expr(base_id)
		g.write('; ')
		g.gen_embedded_interface_receiver_from_expr(tmp, base_is_ptr, target_ct, target_iface, mappings)
		g.write('; })')
		return true
	}
	op := if base_is_ptr { '->' } else { '.' }
	g.write('(${target_ct}){._typ = ')
	for mapping in mappings {
		g.write('(')
		g.gen_interface_receiver_base_expr(base_id, base_is_ptr)
		g.write('${op}_typ == ${mapping.source_id} ? ${mapping.target_id} : ')
	}
	g.write('0')
	for _ in mappings {
		g.write(')')
	}
	g.write(', ._object = ')
	g.gen_interface_receiver_base_expr(base_id, base_is_ptr)
	g.write('${op}_object')
	for field in g.tc.interface_fields[target_iface] or { []types.StructField{} } {
		if interface_field_type_contains_self_by_value(field.typ, target_iface) {
			continue
		}
		field_ct := g.tc.c_type(field.typ)
		g.write(', .${g.cname(field.name)} = ')
		for mapping in mappings {
			impl_ct := g.tc.c_type(g.tc.parse_type(mapping.impl))
			g.write('(')
			g.gen_interface_receiver_base_expr(base_id, base_is_ptr)
			g.write('${op}_typ == ${mapping.source_id} ? ((${impl_ct}*)')
			g.gen_interface_receiver_base_expr(base_id, base_is_ptr)
			g.write('${op}_object)${g.interface_impl_field_access_suffix(mapping.impl, field.name)} : ')
		}
		g.write('(${field_ct}){0}')
		for _ in mappings {
			g.write(')')
		}
	}
	g.write('}')
	return true
}

fn (g &FlatGen) interface_receiver_base_expr_is_reusable(base_id flat.NodeId) bool {
	if int(base_id) < 0 || int(base_id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(base_id)]
	if node.kind == .ident {
		return true
	}
	if node.kind != .selector || node.children_count == 0 {
		return false
	}
	return g.interface_receiver_base_expr_is_reusable(g.a.child(&node, 0))
}

fn (mut g FlatGen) gen_embedded_interface_receiver_from_expr(base_expr string, base_is_ptr bool, target_ct string, target_iface_id u32, mappings []InterfaceReceiverIdMapping) {
	op := if base_is_ptr { '->' } else { '.' }
	g.write('(${target_ct}){._typ = ')
	for mapping in mappings {
		g.write('(${base_expr}${op}_typ == ${mapping.source_id} ? ${mapping.target_id} : ')
	}
	g.write('0')
	for _ in mappings {
		g.write(')')
	}
	g.write(', ._object = ${base_expr}${op}_object')
	for field in g.tc.interface_fields[target_iface_id] or { []types.StructField{} } {
		if interface_field_type_contains_self_by_value(field.typ, target_iface_id) {
			continue
		}
		field_ct := g.tc.c_type(field.typ)
		g.write(', .${g.cname(field.name)} = ')
		for mapping in mappings {
			impl_ct := g.tc.c_type(g.tc.parse_type(mapping.impl))
			field_suffix := g.interface_impl_field_access_suffix(mapping.impl, field.name)
			g.write('(${base_expr}${op}_typ == ${mapping.source_id} ? ((${impl_ct}*)${base_expr}${op}_object)${field_suffix} : ')
		}
		g.write('(${field_ct}){0}')
		for _ in mappings {
			g.write(')')
		}
	}
	g.write('}')
}

fn (g &FlatGen) interface_impl_field_access_suffix(impl_name_id u32, field_name string) string {
	if field_name == 'len' && unalias_type(g.tc.parse_type(impl_name_id)) is types.Map {
		return '->data->count'
	}
	if g.direct_struct_field_exists(impl_name_id, field_name) {
		return '->${g.cname(field_name)}'
	}
	if suffix := g.struct_promoted_field_suffix(impl_name_id, field_name, true) {
		return suffix
	}
	return '->${g.cname(field_name)}'
}

fn (g &FlatGen) interface_impl_field_access_expr(object_expr string, impl_name_id u32, field_name string) string {
	impl_ct := g.tc.c_type(g.tc.parse_type(impl_name_id))
	return '((${impl_ct}*)${object_expr})${g.interface_impl_field_access_suffix(impl_name_id, field_name)}'
}

struct InterfaceReceiverIdMapping {
	source_id int
	target_id int
	impl      u32
}

fn (g &FlatGen) interface_receiver_type_id_mappings(source_iface_id u32, target_iface_id u32) []InterfaceReceiverIdMapping {
	mut mappings := []InterfaceReceiverIdMapping{}
	for impl_id in g.iface_impls[source_iface_id] or { []u32{} } {
		source_id := g.iface_type_id(source_iface_id, impl_id)
		target_id := g.iface_type_id(target_iface_id, impl_id)
		if source_id == 0 || target_id == 0 {
			continue
		}
		mappings << InterfaceReceiverIdMapping{
			source_id: source_id
			target_id: target_id
			impl:      impl_id
		}
	}
	return mappings
}

// interface_receiver_name returns the resolved interface receiver source spelling ID.
fn (g &FlatGen) interface_receiver_name(typ &types.Type) u32 {
	clean_type := types.unwrap_pointer(typ)
	if clean_type !is types.Interface && clean_type !is types.Struct && clean_type !is types.Alias {
		return 0
	}
	mut name_id := g.type_lookup_name(clean_type)
	if name_id == 0 {
		return 0
	}
	base_id, _, is_generic := g.shared_generic_app_parts(name_id)
	if is_generic {
		name_id = base_id
	}
	if !isnil(g.interface_receiver_cache) {
		mut cache := g.interface_receiver_cache
		if cached := cache.get_id(name_id) {
			return cached
		}
	}
	mut result_id := u32(0)
	if name_id in g.tc.interface_names {
		result_id = name_id
	} else {
		metadata_name_id := g.tc.interface_metadata_name(name_id)
		if metadata_name_id in g.tc.interface_names {
			result_id = metadata_name_id
		}
	}
	if !isnil(g.interface_receiver_cache) {
		mut cache := g.interface_receiver_cache
		cache.put_id(name_id, result_id)
	}
	return result_id
}

fn (mut g FlatGen) gen_interface_receiver_base_expr(base_id flat.NodeId, is_ptr bool) {
	needs_paren := !is_ptr && g.a.nodes[int(base_id)].kind != .ident
	if needs_paren {
		g.write('(')
	}
	g.gen_expr(base_id)
	if needs_paren {
		g.write(')')
	}
}

fn (g &FlatGen) embedded_receiver_field_for_expected(base_type types.Type, expected_type types.Type) ?types.StructField {
	path := g.embedded_receiver_path_for_expected(base_type, expected_type) or { return none }
	if path.len == 0 {
		return none
	}
	return path[0]
}

fn (g &FlatGen) embedded_receiver_path_for_expected(base_type types.Type, expected_type types.Type) ?[]types.StructField {
	base_name := g.type_lookup_name(base_type)
	expected_name := g.embedded_receiver_expected_name(expected_type)
	if base_name == 0 || expected_name == 0 {
		return none
	}
	if base_name == expected_name
		|| flat.source_type_syntax(base_name).unqualified() == flat.source_type_syntax(expected_name).unqualified() {
		return none
	}
	mut seen := map[u32]bool{}
	return g.embedded_receiver_path_for_expected_name(base_name, expected_name, mut seen)
}

fn (g &FlatGen) emitted_method_belongs_to_receiver(receiver_type &types.Type, method string, emitted_name string) bool {
	if method.len == 0 || emitted_name.len == 0 {
		return false
	}
	receiver_name_id := g.type_lookup_name(types.unwrap_pointer(receiver_type))
	receiver_name := flat.source_type_name(receiver_name_id)
	qualified_method := '${receiver_name}.${method}'
	local_method := if flat.source_type_query(receiver_name_id).has(.main_prefix) {
		'${flat.source_type_name(flat.source_type_syntax(receiver_name_id).main_base())}.${method}'
	} else {
		qualified_method
	}
	return g.cname(qualified_method) == emitted_name || g.cname(local_method) == emitted_name
}

fn (g &FlatGen) embedded_receiver_expected_name(expected_type &types.Type) u32 {
	clean_type := types.unwrap_pointer(expected_type)
	if clean_type is types.Alias {
		return g.struct_init_import_alias_type_name(clean_type.source_type_id())
	}
	return g.type_lookup_name(expected_type)
}

fn (g &FlatGen) embedded_receiver_path_for_expected_name(base_name_id u32, expected_name_id u32, mut seen map[u32]bool) ?[]types.StructField {
	if seen[base_name_id] {
		return none
	}
	seen[base_name_id] = true
	for field in g.struct_embedded_fields(base_name_id) {
		embedded_type_name := g.embedded_field_type_name(field)
		if g.embedded_receiver_type_names_match(embedded_type_name, expected_name_id) {
			return [field]
		}
		if nested := g.embedded_receiver_path_for_expected_name(embedded_type_name, expected_name_id, mut seen) {
			mut path := [field]
			path << nested
			return path
		}
	}
	return none
}

fn (g &FlatGen) embedded_receiver_type_names_match(actual_id u32, expected_id u32) bool {
	if actual_id == expected_id { return true }
	actual_dotted := flat.source_type_shape(actual_id).has(.dotted)
	if actual_dotted && flat.source_type_shape(expected_id).has(.dotted) { return false }
	qualified_id := if actual_dotted { actual_id } else { expected_id }
	bare_id := if actual_dotted { expected_id } else { actual_id }
	syntax := flat.source_type_syntax(qualified_id)
	return syntax.qualifier() == flat.source_type_id(g.tc.cur_module) && syntax.unqualified() == bare_id
}

// current_param_type returns current param type data for FlatGen.
@[inline]
fn (g &FlatGen) current_param_type(name string) ?&types.Type {
	if g.cur_param_types.len == 0 {
		return none
	}
	if g.cur_param_name_bits != 0 && g.cur_param_name_bits & current_param_name_bit(name) == 0 {
		return none
	}
	return g.current_param_type_present(name)
}

fn (g &FlatGen) current_param_type_present(name string) ?&types.Type {
	typ := g.current_param_type_value(name)?
	if g.renamed_local_cname(name) != none {
		return none
	}
	if g.cur_mut_params.len > 0 && g.current_mut_param_binding_is_shadowed(name) {
		return none
	}
	return typ
}

// current_param_type_value reads cur_param_types[name]. A body has a few
// parameters, kept in order in cur_param_names/cur_param_type_values, and a
// short scan is cheaper than hashing the name; a repeated name (`_`) and an
// out-of-sync list fall back to the map, whose latest assignment wins.
@[direct_array_access]
fn (g &FlatGen) current_param_type_value(name string) ?&types.Type {
	names := g.cur_param_names
	if names.len != g.cur_param_type_values.len || names.len != g.cur_param_types.len {
		return g.cur_param_types[name] or { return none }
	}
	for i := names.len - 1; i >= 0; i-- {
		if names[i].len == name.len && names[i] == name {
			for j := i - 1; j >= 0; j-- {
				if names[j].len == name.len && names[j] == name {
					return g.cur_param_types[name] or { return none }
				}
			}
			return g.cur_param_type_values[i]
		}
	}
	return none
}

@[direct_array_access; inline]
fn current_param_name_bit(name string) u64 {
	if name.len == 0 {
		return 1
	}
	idx := (name.len * 17 + int(name[0]) * 5 + int(name[name.len - 1]) * 3) & 63
	return u64(1) << idx
}

fn (g &FlatGen) call_uses_concrete_optional_params(name string) bool {
	if name in g.concrete_optional_abi_fns {
		return true
	}
	return g.name_uses_specialized_generic_abi(name)
}

fn (g &FlatGen) name_uses_specialized_generic_abi(name string) bool {
	if g.skip_generics {
		return false
	}
	// Only an application spelling ending in `]` can qualify; do not intern
	// every plain function name just to parse it.
	if name.ends_with(']') {
		generic_base, generic_args, is_generic := parse_shared_generic_app_parts(name)
		if is_generic && !generic_base.ends_with('.') && generic_args.len > 0
			&& generic_args[0].len > 0 {
			return true
		}
	}
	// The registry lookup is cheap and answers for almost every specialized
	// method declaration; resolving the receiver method only decides the rest.
	if name in g.tc.specialized_generic_fns {
		return true
	}
	if _ := g.generic_receiver_method_call_info(name) {
		return true
	}
	return false
}

fn (g &FlatGen) call_callee_uses_specialized_generic_abi(callee_id flat.NodeId) bool {
	if g.skip_generics {
		return false
	}
	if int(callee_id) < 0 || int(callee_id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(callee_id)]
	if node.kind == .index && node.children_count > 0 {
		base_id := g.a.child(&node, 0)
		base_name := g.call_target_name(base_id)
		return g.name_uses_specialized_generic_abi(base_name) || g.generic_fn_base_known(base_name)
	}
	name := g.call_target_name(callee_id)
	return g.name_uses_specialized_generic_abi(name)
}

fn (g &FlatGen) generic_fn_base_known(base string) bool {
	mut candidates := []string{cap: 8}
	candidates << base
	if base.starts_with('main.') {
		candidates << base.all_after('main.')
	}
	if !base.contains('.') {
		candidates << 'main.${base}'
	}
	if !base.contains('.') && g.tc.cur_module.len > 0 && g.tc.cur_module !in ['', 'main', 'builtin'] {
		candidates << '${g.tc.cur_module}.${base}'
	}
	short := base.all_after_last('.')
	if short != base {
		candidates << short
	}
	if base.contains('__') {
		dotted := base.replace('__', '.')
		candidates << dotted
		candidates << dotted.all_after_last('.')
		if !dotted.contains('.') {
			candidates << 'main.${dotted}'
		}
	}
	for candidate in candidates {
		if candidate.len == 0 {
			continue
		}
		if candidate in g.tc.fn_generic_params || g.tc.fn_param_type_texts.contains(candidate)
			|| g.tc.fn_ret_type_texts.contains(candidate) {
			return true
		}
	}
	return false
}

fn type_is_optional_result(t &types.Type) bool {
	clean := optional_result_unalias_type(t)
	return clean is types.OptionType || clean is types.ResultType
}

fn params_have_optional_result(params []types.Type) bool {
	for param in params {
		if type_is_optional_result(param) {
			return true
		}
	}
	return false
}

fn (mut g FlatGen) precompute_concrete_optional_abi_fns() {
	mut cur_module := ''
	mut cur_file := ''
	for node_idx in g.top_level_nodes() {
		node := g.a.nodes[node_idx]
		kind_id := node_kind_id(node)
		if kind_id == 77 {
			cur_file = node.value
			g.tc.cur_file = cur_file
			cur_module = ''
			g.tc.cur_module = cur_module
			continue
		}
		if kind_id == 73 {
			cur_module = node.value
			g.tc.cur_file = cur_file
			g.tc.cur_module = cur_module
			continue
		}
		if kind_id != 61
			|| (!g.a.specialized_fn_nodes[node_idx] && !g.is_specialized_generic_fn_node(node)) {
			continue
		}
		params := g.fn_node_param_types_or_decl(node, cur_module)
		ret_type := g.fn_node_return_type(node, cur_module)
		if g.type_has_missing_qualified_nominal(ret_type) {
			continue
		}
		mut has_missing_param_type := false
		for param in params {
			if g.type_has_missing_qualified_nominal(param) {
				has_missing_param_type = true
				break
			}
		}
		if has_missing_param_type {
			continue
		}
		if !params_have_optional_result(params) && !type_is_optional_result(ret_type) {
			continue
		}
		g.register_concrete_optional_abi_fn(cur_module, node.value)
		for param in params {
			if type_is_optional_result(param) {
				g.optional_type_name(param)
			}
		}
		if type_is_optional_result(ret_type) {
			g.optional_type_name(ret_type)
		}
	}
}

fn (mut g FlatGen) fn_node_param_types_or_decl(node flat.Node, module_name string) []types.Type {
	params := g.fn_node_param_types(node, module_name)
	if params.len > 0 {
		return params
	}
	mut result := []types.Type{}
	for i in 0 .. node.children_count {
		child := g.a.child_node(&node, i)
		if child.kind != .param {
			if g.prefix_param_scan {
				break
			}
			continue
		}
		result << g.unregistered_fn_param_type(child)
	}
	return result
}

// unregistered_fn_param_type returns the type of a parameter of a declaration the checker
// has no signature for, such as a lifted fn literal. Like a named fn's (see
// `types.mut_param_semantic_type`), a `mut a ?T` is `&?&T`.
fn (g &FlatGen) unregistered_fn_param_type(param flat.Node) types.Type {
	typ := g.tc.parse_resolution_type(param.typ)
	if param.is_mut && param.op != .amp {
		return types.mut_param_semantic_type(typ)
	}
	return typ
}

fn (mut g FlatGen) register_concrete_optional_abi_fn(module_name string, name string) {
	for candidate in concrete_optional_abi_fn_name_candidates(module_name, name, g.fn_c_name_in_module(module_name, name)) {
		if candidate.len > 0 {
			g.concrete_optional_abi_fns[candidate] = true
		}
	}
}

fn concrete_optional_abi_fn_name_candidates(module_name string, name string, emitted string) []string {
	qname := qualify_name_in_module(module_name, name)
	mut candidates := []string{cap: 8}
	candidates << name
	candidates << c_name(name)
	candidates << qname
	candidates << c_name(qname)
	candidates << emitted
	mut deduped := []string{cap: candidates.len}
	for candidate in candidates {
		if candidate.len > 0 && candidate !in deduped {
			deduped << candidate
		}
	}
	return deduped
}

fn (g &FlatGen) concrete_optional_param_type_for_expr(id flat.NodeId) ?types.Type {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind == .paren && node.children_count > 0 {
		return g.concrete_optional_param_type_for_expr(g.a.child(&node, 0))
	}
	if node.kind != .ident || node.value.len == 0 {
		return none
	}
	if !(g.cur_concrete_optional_params[node.value] or { false }) {
		return none
	}
	param_type := g.current_param_type(node.value) or { return none }
	if type_is_optional_result(param_type) {
		return *param_type
	}
	return none
}

fn (g &FlatGen) optional_source_type_for_expr(id flat.NodeId, typ types.Type) types.Type {
	if type_is_optional_result(typ) {
		if param_type := g.concrete_optional_param_type_for_expr(id) {
			return param_type
		}
	}
	return typ
}

fn (mut g FlatGen) optional_type_name_for_expr(id flat.NodeId, typ types.Type) string {
	if param_type := g.concrete_optional_param_type_for_expr(id) {
		return g.optional_type_name(param_type)
	}
	if int(id) >= 0 && int(id) < g.a.nodes.len {
		node_ref := g.a.node(id)
		node := g.a.nodes[int(id)]
		if g.cur_fn_is_specialized && node.kind == .struct_init && type_is_optional_result(typ) {
			return g.optional_type_name(typ)
		}
		if node.kind == .ident {
			if local_ct := g.local_storage_c_type(node.value) {
				if is_wrapped_c_type(local_ct) {
					return local_ct
				}
			}
		}
		if node.kind == .call && node.children_count > 0 {
			callee := g.a.child_node(node_ref, 0)
			// `mod.fn()` is a module function, not a method on a const whose bare
			// name collides with the imported module name.
			if !g.call_callee_is_module_selector(node) {
				if specialized_ret := g.specialized_selector_method_call_return_type(node, callee) {
					if specialized_ret is types.OptionType || specialized_ret is types.ResultType {
						return g.optional_type_name(specialized_ret)
					}
				}
			}
			// A callee with a concrete optional ABI names its declared return type
			// (or `typ`) first; any other call prefers a shared payload return, then
			// the declared type. Those orders only disagree when a shared return
			// exists, so the costly ABI check runs only then. All three lookups are
			// memoized queries.
			declared := g.declared_call_return_type(id)
			declared_optional := type_is_optional_result(declared)
			declared_direct := declared is types.OptionType || declared is types.ResultType
			if declared_optional && !declared_direct {
				if g.call_returns_concrete_optional(id, node) {
					return g.optional_type_name(declared)
				}
				if shared_return := g.shared_optional_call_type(id, node) {
					return g.optional_type_name(shared_return)
				}
				return g.optional_type_name(typ)
			}
			shared_return := g.shared_optional_call_type(id, node) or {
				if declared_optional {
					return g.optional_type_name(declared)
				}
				return g.optional_type_name(typ)
			}
			if declared_optional {
				if g.call_returns_concrete_optional(id, node) {
					return g.optional_type_name(declared)
				}
				return g.optional_type_name(shared_return)
			}
			if type_is_optional_result(typ) && g.call_returns_concrete_optional(id, node) {
				return g.optional_type_name(typ)
			}
			return g.optional_type_name(shared_return)
		}
	}
	return g.optional_type_name(typ)
}

// call_returns_concrete_optional reports whether the callee of call `id` uses the
// concrete optional ABI of a specialized generic or a concrete optional parameter.
fn (mut g FlatGen) call_returns_concrete_optional(id flat.NodeId, node flat.Node) bool {
	if resolved := g.resolved_call_name(id) {
		if g.call_uses_concrete_optional_params(resolved) {
			return true
		}
	}
	target := g.call_target_name(g.a.child(&node, 0))
	return g.call_uses_concrete_optional_params(target)
		|| g.call_uses_concrete_optional_params(g.normalize_call_key(target))
		|| g.call_uses_concrete_optional_params(g.direct_call_name_for_call(id, target))
}

fn (g &FlatGen) call_declared_return_type_text(id flat.NodeId, node flat.Node) ?u32 {
	// The candidates in order: the resolved name, the target, its normalized
	// key and its C name. The first one usually answers, so derive the later
	// ones only when they are needed.
	if resolved := g.resolved_call_name(id) {
		if ret_source_id := g.fn_ret_type_text_for_candidate(resolved) {
			return ret_source_id
		}
	}
	target := g.call_target_name(g.a.child(&node, 0))
	if ret_source_id := g.fn_ret_type_text_for_candidate(target) {
		return ret_source_id
	}
	if ret_source_id := g.fn_ret_type_text_for_candidate(g.normalize_call_key(target)) {
		return ret_source_id
	}
	return g.fn_ret_type_text_for_candidate(g.cname(target))
}

fn (g &FlatGen) fn_ret_type_text_for_candidate(candidate string) ?u32 {
	if candidate.len == 0 {
		return none
	}
	if ret_source_id := g.tc.fn_ret_type_texts.type_id(candidate) {
		return ret_source_id
	}
	if !candidate.contains('.') {
		if ret_source_id := g.tc.fn_ret_type_texts.type_id('main.${candidate}') {
			return ret_source_id
		}
	}
	return none
}

// mut_param_name_may_match answers the name filter in front of `cur_mut_params`.
// Every registered parameter sets a bit, so an empty filter over a non-empty map
// means the filter was never built (tests and helpers fill the map directly),
// not that no name can match.
@[inline]
fn (g &FlatGen) mut_param_name_may_match(name string) bool {
	return g.cur_mut_param_name_bits == 0
		|| g.cur_mut_param_name_bits & current_param_name_bit(name) != 0
}

// is_first_mut_param_name reports that `name` is the function's first mut
// parameter. cur_mut_params and cur_mut_param_owners hold the binding kept in
// cur_first_mut_param_owner for it, and cur_first_mut_param_id is the id of the
// name: a method asks about its receiver far more often than about any other
// name, and this answers without hashing the name three times.
@[inline]
fn (g &FlatGen) is_first_mut_param_name(name string) bool {
	return name.len > 0 && g.cur_first_mut_param_name.len == name.len
		&& g.cur_first_mut_param_name == name
}

// current_param_is_mut returns true when a current param originated from `mut name T`
// and the identifier still resolves to that parameter (not a shadowing local).
fn (g &FlatGen) current_param_is_mut(name string) bool {
	if g.cur_mut_params.len == 0 || !g.mut_param_name_may_match(name) {
		return false
	}
	if g.is_first_mut_param_name(name) {
		if g.tc == unsafe { nil } || g.tc.cur_scope == unsafe { nil } {
			return false
		}
		if g.cur_first_mut_param_owner.belongs_to_scope(g.tc.cur_scope) {
			return true
		}
		return g.tc.cur_scope.nearest_binding_owned_by_id(g.cur_first_mut_param_id, g.cur_first_mut_param_owner)
	}
	if !(g.cur_mut_params[name] or { false }) {
		return false
	}
	owner := g.cur_mut_param_owners[name] or { return false }
	if g.tc == unsafe { nil } || g.tc.cur_scope == unsafe { nil } {
		return false
	}
	if owner.belongs_to_scope(g.tc.cur_scope) {
		return true
	}
	return g.tc.cur_scope.nearest_binding_owned_by_id(flat.source_type_id(name), owner)
}

fn (g &FlatGen) current_param_is_mut_pointer(name string) bool {
	return g.current_param_is_mut(name) && (g.cur_mut_pointer_params[name] or { false })
}

fn (g &FlatGen) current_mut_param_binding_is_shadowed(name string) bool {
	if g.cur_mut_params.len == 0 || !g.mut_param_name_may_match(name) {
		return false
	}
	if g.is_first_mut_param_name(name) {
		if g.tc == unsafe { nil } || g.tc.cur_scope == unsafe { nil } {
			return false
		}
		if g.cur_first_mut_param_owner.belongs_to_scope(g.tc.cur_scope) {
			return false
		}
		return !g.tc.cur_scope.nearest_binding_owned_by_id(g.cur_first_mut_param_id, g.cur_first_mut_param_owner)
	}
	if !(g.cur_mut_params[name] or { false }) {
		return false
	}
	owner := g.cur_mut_param_owners[name] or { return false }
	if g.tc == unsafe { nil } || g.tc.cur_scope == unsafe { nil } {
		return false
	}
	if owner.belongs_to_scope(g.tc.cur_scope) {
		return false
	}
	return !g.tc.cur_scope.nearest_binding_owned_by_id(flat.source_type_id(name), owner)
}

// gen_enum_str_call emits an explicit `enum_val.str()` (with no user-defined `str`)
// by routing to the compiler-synthesized `<Enum>__autostr`, so it matches `${enum}`
// interpolation exactly — including `[flag]` enums' `Enum{.a | .b}` form, which the
// old inline single-value ternary chain could not render.
fn (mut g FlatGen) gen_enum_str_call(fn_node &flat.Node, enum_type types.Enum) {
	mut name_id := enum_type.source_type_id()
	if flat.source_type_query(name_id).has(.main_prefix) {
		name_id = flat.source_type_syntax(name_id).main_base()
	}
	g.write('${g.enum_autostr_c_name(name_id)}__autostr(')
	g.gen_expr(g.a.child(fn_node, 0))
	g.write(')')
}

// gen_lowered_enum_autostr_pointer_call emits the value expected by an enum's
// synthesized `str` helper when the source receiver is backed by pointer storage.
fn (mut g FlatGen) gen_lowered_enum_autostr_pointer_call(id flat.NodeId, node flat.Node, fn_node flat.Node) bool {
	if fn_node.kind != .ident || !fn_node.value.ends_with('__autostr')
		|| node.children_count != 2 {
		return false
	}
	arg_id := g.a.child(&node, 1)
	arg_type := unalias_type(g.usable_expr_type(arg_id))
	pointer_type := if arg_type is types.Pointer {
		arg_type
	} else {
		return false
	}
	enum_base_type := unalias_type(pointer_type.base_type)
	enum_type := if enum_base_type is types.Enum {
		enum_base_type
	} else {
		return false
	}
	if fn_node.value != '${g.enum_autostr_c_name(enum_type.source_type_id())}__autostr' {
		return false
	}
	g.write_macro_safe_v_function_name(g.direct_call_name_for_call(id, fn_node.value))
	g.write('(*(')
	g.gen_expr(arg_id)
	g.write('))')
	return true
}

// enum_receiver_method_name supports enum receiver method name handling for FlatGen.
fn (g &FlatGen) enum_receiver_method_name(enum_type types.Enum, method string) ?string {
	name := enum_type.name()
	direct := '${name}.${method}'
	if direct in g.tc.fn_param_types {
		return direct
	}
	if flat.source_type_shape(enum_type.source_type_id()).has(.dotted) {
		return none
	}
	dot_direct := '.${direct}'
	for candidate, _ in g.tc.fn_param_types {
		if candidate.ends_with(dot_direct) {
			return candidate
		}
	}
	return none
}

// gen_fn_field_call emits fn field call output for c.
fn (mut g FlatGen) gen_fn_field_call(node flat.Node, fn_node &flat.Node, base_type types.Type) bool {
	field_type := g.field_type(base_type, fn_node.value) or { return false }
	fn_type := fn_type_from(field_type) or { return false }
	field_is_ptr := fn_type_is_pointer(field_type)
	if field_is_ptr {
		g.write('(*')
	}
	g.gen_expr(g.a.child(&node, 0))
	if field_is_ptr {
		g.write(')')
	}
	g.write('(')
	for i in 1 .. node.children_count {
		if i > 1 {
			g.write(', ')
		}
		arg_id := g.a.child(&node, i)
		arg_idx := i - 1
		if arg_idx < fn_type.params.len {
			g.gen_arg_for_expected_type(arg_id, *fn_type.params[arg_idx].typ)
		} else {
			g.gen_expr(arg_id)
		}
	}
	g.write(')')
	return true
}

fn (g &FlatGen) file_declares_fn(id flat.NodeId, name string) bool {
	declared_file := g.tc.fn_type_files[name] or { return false }
	source_file := g.a.source_files[g.a.node(id).pos.id] or { return false }
	return declared_file == source_file.name
}

// call_key updates call key state for FlatGen.
fn (g &FlatGen) call_key(id flat.NodeId, name string) string {
	dotted := name.contains('.')
	if !dotted && g.tc.cur_file.ends_with('.vsh') && g.file_declares_fn(id, name) {
		return name
	}
	if dotted {
		normalized := g.normalize_call_key(name)
		if normalized in g.tc.fn_param_types || normalized in g.tc.fn_ret_types {
			return normalized
		}
	}
	if resolved := g.resolved_call_name(id) {
		if !dotted && resolved == name
			&& (name in g.tc.fn_param_types || name in g.tc.fn_ret_types) {
			return name
		}
		if g.resolved_call_matches_target(resolved, name) {
			return g.normalize_call_key(resolved)
		}
	}
	return g.normalize_call_key(name)
}

// resolved_call_matches_target reports whether the checker's resolved call name
// denotes `target`, directly, by C name, or by short name.
fn (g &FlatGen) resolved_call_matches_target(resolved string, target string) bool {
	if resolved.len == 0 || target.len == 0 {
		return false
	}
	if resolved == target || g.cname(resolved) == target || resolved == g.cname(target) {
		return true
	}
	resolved_short := c_short_name_view(resolved)
	target_short := c_short_name_view(target)
	return resolved_short == target_short || g.cname(resolved_short) == target_short
		|| resolved_short == g.cname(target_short)
}

// cgen_runtime_macro_helpers are the array helpers that the C prelude defines as
// macros (builtin_abi_decls in cleanc.v) for the calls that transform makes.
const cgen_runtime_macro_helpers = ['array_new', 'array_push', 'array_push_many_ptr', 'array_get',
	'array_set', 'array_slice', 'array_delete', 'array_ensure_cap']

// normalize_call_key transforms normalize call key data for c.
fn (g &FlatGen) normalize_call_key(name string) string {
	if !isnil(g.normalize_call_cache) {
		mut cache := g.normalize_call_cache
		cache.select_context(g.tc.cur_file, g.tc.cur_module)
		if cached := cache.get(name) {
			return cached
		}
	}
	result := g.normalize_call_key_uncached(name)
	if !isnil(g.normalize_call_cache) {
		mut cache := g.normalize_call_cache
		cache.put(name, result)
	}
	return result
}

fn (g &FlatGen) normalize_call_key_uncached(name string) string {
	if name.starts_with('main.') {
		short_name := name.all_after_last('.')
		if short_name in g.tc.fn_param_types || short_name in g.tc.fn_ret_types {
			return short_name
		}
	}
	if !name.contains('.') && g.tc.cur_module.len > 0 && g.tc.cur_module != 'main'
		&& g.tc.cur_module != 'builtin' {
		local := '${g.tc.cur_module}.${name}'
		if local in g.tc.fn_param_types || local in g.tc.fn_ret_types {
			return local
		}
	}
	if !name.contains('.') && g.non_generic_fn_decl_exists_in_module(name, g.tc.cur_module)
		&& (name in g.tc.fn_param_types || name in g.tc.fn_ret_types) {
		return name
	}
	// A selected import belongs to the current source file and must win over a
	// same-spelled short signature retained from another imported module. A real
	// declaration in the current module still has normal lexical priority.
	if imported := g.selective_import_call_key_in_file(name, g.tc.cur_file) {
		return imported
	}
	if name in g.tc.fn_param_types || name in g.tc.fn_ret_types {
		return name
	}
	qname := g.tc.qualify_fn_name(name)
	if qname in g.tc.fn_param_types || qname in g.tc.fn_ret_types {
		return qname
	}
	// The runtime helpers that transform calls by these names are C macros of the
	// prelude, with no V declaration: an imported module's function of the same
	// short name must not take their calls.
	if name in cgen_runtime_macro_helpers {
		return name
	}
	// Most names reaching this loop are found under no import. Probe each
	// `module.name` spelling from a scratch buffer and copy only a hit.
	mut probe_buf := [256]u8{}
	for _, mod_name in g.tc.imports {
		probe_len := mod_name.len + 1 + name.len
		if probe_len > probe_buf.len {
			imported := '${mod_name}.${name}'
			if imported in g.tc.fn_param_types || imported in g.tc.fn_ret_types {
				return imported
			}
			continue
		}
		unsafe {
			vmemcpy(&probe_buf[0], mod_name.str, mod_name.len)
			vmemcpy(&probe_buf[mod_name.len + 1], name.str, name.len)
		}
		probe_buf[mod_name.len] = `.`
		// The probe borrows the buffer only for these map lookups.
		probe := unsafe { tos(&probe_buf[0], probe_len) }
		if probe in g.tc.fn_param_types || probe in g.tc.fn_ret_types {
			return probe.clone()
		}
	}
	return qname
}

fn (g &FlatGen) selective_import_call_key_in_file(name string, file string) ?string {
	if name.contains('.') || file.len == 0 {
		return none
	}
	mut resolved := ''
	for candidate_id in g.tc.file_selective_import_ids_by_name(file, name) or { return none } {
		// Function tables are keyed by declaration names.
		candidate := flat.source_type_name(candidate_id)
		if candidate !in g.tc.fn_param_types && candidate !in g.tc.fn_ret_types {
			continue
		}
		if resolved.len > 0 && resolved != candidate {
			return none
		}
		resolved = candidate
	}
	if resolved.len > 0 {
		return resolved
	}
	return none
}

// param_types_for supports param types for handling for FlatGen.
// param_types_for resolves the parameter types of a called function. It is invoked once
// per call site during codegen, and the slow path below scans every known function, so
// results are memoized: without this, generic/monomorphized call names that miss the
// direct lookups re-scan (and copy) the whole function table on every call (O(n^2)).
// fn_decl_is_variadic resolves the variadic flag for a call target using the
// same key candidates as param_types_for, so import-alias and C-name call
// sites (e.g. `http.new_header` for module `net.http`) resolve consistently.
// fn_decl_is_variadic is fn_decl_is_variadic_uncached memoized per name and
// fallback. The answer depends on those, the current module and file, and the
// declaration tables that are fixed while bodies are generated.
@[direct_array_access]
fn (g &FlatGen) fn_decl_is_variadic(name string, fallback string) bool {
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.variadic_queries.len == 0 {
		return g.fn_decl_is_variadic_uncached(name, fallback)
	}
	slot := (c_name_recent_slot(name) ^ (fallback.len * 131)) & (body_variadic_query_slots - 1)
	// The masked slot is in bounds; borrow the entry without copying it.
	entry := unsafe { &memo.variadic_queries[slot] }
	if entry.generation == memo.name_generation && entry.name == name && entry.fallback == fallback {
		return entry.value
	}
	value := g.fn_decl_is_variadic_uncached(name, fallback)
	memo.variadic_queries[slot] = BodyVariadicQuery{
		name:       name
		fallback:   fallback
		generation: memo.name_generation
		value:      value
	}
	return value
}

fn (g &FlatGen) fn_decl_is_variadic_uncached(name string, fallback string) bool {
	if name.contains('__') {
		dotted_name := name.replace('__', '.')
		if v := g.fn_decl_variadic_entry(dotted_name) {
			return v
		}
		if v := g.import_resolved_fn_decl_variadic(dotted_name) {
			return v
		}
		if v := g.unique_short_fn_decl_variadic(dotted_name) {
			return v
		}
	}
	for candidate in [name, fallback] {
		if !candidate.contains('.') && !candidate.contains('__') {
			if v := g.local_or_unique_short_fn_decl_variadic(candidate) {
				return v
			}
			continue
		}
		if v := g.import_resolved_fn_decl_variadic(candidate) {
			return v
		}
		if v := g.fn_decl_variadic_entry(candidate) {
			return v
		}
		if candidate.starts_with('main.') {
			if v := g.unique_short_fn_decl_variadic(candidate) {
				return v
			}
		}
	}
	if name.contains('.') {
		if v := g.unique_short_fn_decl_variadic(name) {
			return v
		}
	}
	return false
}

fn c_fn_semantic_name(name string) string {
	if name.starts_with('C.') {
		return name
	}
	if name.contains('C__') {
		return 'C.${name.all_after('C__')}'
	}
	return 'C.${name.all_after_last('.')}'
}

fn c_fn_lookup_has_explicit_name(name string, fallback string) bool {
	return name.starts_with('C.') || fallback.starts_with('C.') || name.contains('C__')
		|| fallback.contains('C__')
}

fn (g &FlatGen) module_c_fn_param_types(name string, fallback string) ?[]types.Type {
	if g.tc == unsafe { nil } || !c_fn_lookup_has_explicit_name(name, fallback) {
		return none
	}
	mut previous := ''
	for candidate in [name, fallback] {
		semantic_name := c_fn_semantic_name(candidate)
		if semantic_name == previous {
			continue
		}
		previous = semantic_name
		module_key := fn_decl_module_key(g.tc.cur_module, semantic_name)
		if module_key in g.tc.c_fn_module_ret_types {
			return g.tc.c_fn_module_param_types[module_key] or { []types.Type{} }
		}
	}
	return none
}

fn (g &FlatGen) module_c_fn_variadic(name string, fallback string) ?bool {
	if g.tc == unsafe { nil } {
		return none
	}
	mut previous := ''
	for candidate in [name, fallback] {
		semantic_name := c_fn_semantic_name(candidate)
		if semantic_name == previous {
			continue
		}
		previous = semantic_name
		module_key := fn_decl_module_key(g.tc.cur_module, semantic_name)
		if module_key in g.tc.c_fn_module_ret_types {
			return g.tc.c_fn_module_variadic[module_key] or { false }
		}
	}
	return none
}

fn c_fn_variadic_prefix_from_params(param_types []types.Type) int {
	if param_types.len > 0 && param_types[param_types.len - 1] is types.Array {
		return param_types.len - 1
	}
	return param_types.len
}

fn (g &FlatGen) c_fn_abi_variadic_prefix(name string, fallback string, param_types []types.Type) int {
	for candidate in [name, fallback] {
		semantic_name := c_fn_semantic_name(candidate)
		if prefix := g.tc.c_fn_abi_variadic_prefixes[semantic_name] {
			return prefix
		}
	}
	if is_variadic := g.module_c_fn_variadic(name, fallback) {
		if is_variadic {
			return c_fn_variadic_prefix_from_params(param_types)
		}
	}
	for candidate in [name, fallback] {
		if g.tc.c_variadic_fns[candidate] or { false } {
			return c_fn_variadic_prefix_from_params(param_types)
		}
		semantic_name := c_fn_semantic_name(candidate)
		if g.tc.c_variadic_fns[semantic_name] or { false } {
			return c_fn_variadic_prefix_from_params(param_types)
		}
	}
	if g.fn_decl_is_variadic(name, fallback) {
		return c_fn_variadic_prefix_from_params(param_types)
	}
	return -1
}

fn (g &FlatGen) fn_decl_variadic_entry(name string) ?bool {
	if value := g.fn_decl_variadic[name] {
		return value
	}
	if name in g.fn_decl_param_types {
		return false
	}
	return none
}

fn (g &FlatGen) import_resolved_fn_decl_variadic(name string) ?bool {
	if !name.contains('.') {
		return none
	}
	alias := name.all_before('.')
	module_name := if g.tc != unsafe { nil } {
		if g.tc.cur_file.len == 0 {
			return none
		}
		g.cached_file_import(g.tc.cur_file, alias) or { return none }
	} else {
		g.import_alias_module(alias) or { return none }
	}
	resolved_name := '${module_name}.${name.all_after('.')}'
	if v := g.fn_decl_variadic_entry(resolved_name) {
		return v
	}
	return none
}

fn (g &FlatGen) local_or_unique_short_fn_decl_variadic(name string) ?bool {
	if g.tc != unsafe { nil } {
		module_key := fn_decl_module_key(g.tc.cur_module, name)
		if v := g.fn_decl_variadic_entry(module_key) {
			return v
		}
	}
	return g.unique_short_fn_decl_variadic(name)
}

fn (g &FlatGen) unique_short_fn_decl_variadic(name string) ?bool {
	short_name := name.all_after_last('.')
	if g.fn_decl_variadic_short_counts[short_name] != 1 {
		return none
	}
	if v := g.fn_decl_variadic_entry(short_name) {
		return v
	}
	return none
}

// param_types_for answers from the body memo before the module-keyed cache:
// a body asks for the same few callees again and again, and the memo probe
// needs neither the joined key nor its hash.
@[direct_array_access]
fn (mut g FlatGen) param_types_for(name string, fallback string) []types.Type {
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.param_queries.len == 0 {
		return g.param_types_for_module_cached(name, fallback)
	}
	slot := (c_name_recent_slot(name) ^ (fallback.len * 131)) & (body_param_types_query_slots - 1)
	// The masked slot is in bounds; borrow the entry without copying it.
	entry := unsafe { &memo.param_queries[slot] }
	if entry.generation == memo.name_generation && entry.name == name && entry.fallback == fallback {
		return entry.value
	}
	result := g.param_types_for_module_cached(name, fallback)
	memo.param_queries[slot] = BodyParamTypesQuery{
		name:       name
		fallback:   fallback
		generation: memo.name_generation
		value:      result
	}
	return result
}

fn (mut g FlatGen) param_types_for_module_cached(name string, fallback string) []types.Type {
	// The cache key is `module\x01name[\x01fallback]`. Join it on the stack: the
	// lookup does not keep it and an insert clones it.
	has_fallback := name != fallback
	key_len := g.tc.cur_module.len + 1 + name.len + if has_fallback { 1 + fallback.len } else { 0 }
	if key_len <= module_key_view_cap {
		mut buf := [module_key_view_cap]u8{}
		view_key := unsafe {
			joined_key_view(&buf[0], g.tc.cur_module, 1, name, if has_fallback {
				u8(1)
			} else {
				u8(0)
			}, if has_fallback { fallback } else { '' })
		}
		if cached := g.param_types_cache[view_key] {
			return cached
		}
		result := g.param_types_for_uncached(name, fallback)
		g.param_types_cache[view_key] = result
		return result
	}
	call_key := if name == fallback { name } else { '${name}\x01${fallback}' }
	// Unqualified V declarations are resolved in the current module. The same
	// short name can therefore have different signatures in builtin, main, and
	// imported modules; do not let one module's memoized result leak into another.
	cache_key := '${g.tc.cur_module}\x01${call_key}'
	if cached := g.param_types_cache[cache_key] {
		return cached
	}
	result := g.param_types_for_uncached(name, fallback)
	g.param_types_cache[cache_key] = result
	return result
}

fn (mut g FlatGen) param_types_for_uncached(name string, fallback string) []types.Type {
	if params := g.module_c_fn_param_types(name, fallback) {
		return params
	}
	if name == 'Array_string__join' || fallback == 'Array_string__join' {
		if params := g.tc.fn_param_types['[]string.join'] {
			return params
		}
	}
	if name.contains('__') {
		exact_decl_types := g.fn_decl_param_types[name] or {
			// Ownership builds can emit an explicit main__ prefix. Main functions
			// register their ABI under the source name in the main module.
			if name.starts_with('main__') {
				g.fn_decl_param_types[fn_decl_module_key('main', name[6..])] or { []types.Type{} }
			} else {
				[]types.Type{}
			}
		}
		if params := g.tc.fn_param_types[name] {
			return g.merge_decl_pointer_param_abi(params, exact_decl_types)
		}
		if exact_decl_types.len > 0 {
			return exact_decl_types
		}
		// Static type methods carry `__static__` in their C spelling. Decode it
		// back to the source marker before probing declarations, so a static
		// method such as `Conn.open` cannot fall through to a same-named short
		// declaration like `C.open`.
		is_static_method_name := name.contains('__static__')
		dotted_name := if is_static_method_name {
			name.replace('__static__', '@static@').replace('__', '.')
		} else {
			name.replace('__', '.')
		}
		dotted_decl_types := g.param_types_from_decl(dotted_name, dotted_name)
		mut dotted_candidates := [dotted_name]
		if !is_static_method_name {
			dotted_candidates << dotted_name.all_after_last('.')
		}
		for candidate in dotted_candidates {
			if params := g.tc.fn_param_types[candidate] {
				return g.merge_decl_pointer_param_abi(params, dotted_decl_types)
			}
		}
		if dotted_decl_types.len > 0 {
			return dotted_decl_types
		}
	}
	decl_types := g.param_types_from_decl(name, fallback)
	for candidate in [name, fallback] {
		if params := g.tc.fn_param_types[candidate] {
			return g.merge_decl_pointer_param_abi(params, decl_types)
		}
		if candidate.starts_with('main.') {
			short_name := candidate.all_after_last('.')
			if params := g.tc.fn_param_types[short_name] {
				return g.merge_decl_pointer_param_abi(params, decl_types)
			}
		}
	}
	if decl_types.len > 0 {
		return decl_types
	}
	if name.contains('__') && !name.contains('__static__') {
		short_name := name.all_after_last('__')
		if params := g.param_types_by_short[short_name] {
			return g.merge_decl_pointer_param_abi(params, decl_types)
		}
	}
	if generic_params := g.generic_receiver_method_param_types(name) {
		return generic_params
	}
	if interface_types := g.interface_method_param_types(name) {
		return interface_types
	}
	if name.contains('.') {
		// O(1) lookup via the precomputed short-name index instead of scanning the whole
		// function table on every (cache-missing) call — this fallback ran ~3000× and was
		// a top cgen self-time cost (each scan is O(functions)).
		short_name := name.all_after_last('.')
		if params := g.param_types_by_short[short_name] {
			return params
		}
	}
	return []types.Type{}
}

@[direct_array_access]
fn (g &FlatGen) merge_decl_pointer_param_abi(params []types.Type, decl_types []types.Type) []types.Type {
	if params.len == 0 {
		return params
	}
	if params.len != decl_types.len {
		return if decl_types.len > params.len { decl_types } else { params }
	}
	if !g.lazy_param_abi_merge {
		mut merged := params.clone()
		mut changed := false
		for i, decl_type in decl_types {
			if decl_type is types.Unknown || decl_type is types.Void {
				continue
			}
			if types.semantic_types_equal(decl_type, merged[i]) {
				continue
			}
			if decl_type.source_type_id() != merged[i].source_type_id() {
				merged[i] = decl_type
				changed = true
			}
		}
		return if changed { merged } else { params }
	}
	for i, decl_type in decl_types {
		if decl_type is types.Unknown || decl_type is types.Void {
			continue
		}
		// Equal semantic types have equal names without formatting composite types.
		if types.semantic_types_equal(decl_type, params[i]) {
			continue
		}
		if decl_type.source_type_id() != params[i].source_type_id() {
			mut merged := params.clone()
			merged[i] = decl_type
			for j := i + 1; j < decl_types.len; j++ {
				later := decl_types[j]
				if later is types.Unknown || later is types.Void {
					continue
				}
				if types.semantic_types_equal(later, merged[j]) {
					continue
				}
				if later.source_type_id() != merged[j].source_type_id() {
					merged[j] = later
				}
			}
			return merged
		}
	}
	return params
}

fn (g &FlatGen) generic_receiver_method_param_types(name string) ?[]types.Type {
	if !name.contains('.') || !name.contains('[') || !name.contains(']') {
		return none
	}
	receiver := name.all_before_last('.')
	method := name.all_after_last('.')
	info := g.tc.resolve_generic_struct_method(flat.source_type_id(receiver), method) or { return none }
	return info.params.clone()
}

// precompute_param_type_index builds short-name -> param-types, preserving the fallback's
// priority (fn_decl_param_types first, then the checker's fn_param_types; first match wins).
fn (mut g FlatGen) precompute_param_type_index() {
	add_param_types_by_short(mut g.param_types_by_short, g.fn_decl_param_types)
	add_param_types_by_short(mut g.param_types_by_short, g.tc.fn_param_types)
}

// cgen_param_types_by_short builds the index of precompute_param_type_index:
// the first parameter list of every short method/function name.
fn cgen_param_types_by_short(decl_params map[string][]types.Type, checker_params map[string][]types.Type) map[string][]types.Type {
	mut index := map[string][]types.Type{}
	add_param_types_by_short(mut index, decl_params)
	add_param_types_by_short(mut index, checker_params)
	return index
}

fn add_param_types_by_short(mut index map[string][]types.Type, params_by_name map[string][]types.Type) {
	for name, params in params_by_name {
		// A borrowed suffix: the map insert copies a new key.
		short := c_short_name_view(name)
		if short.len < name.len && short !in index {
			index[short] = params
		}
	}
}

fn (g &FlatGen) interface_method_param_types(name string) ?[]types.Type {
	if !name.contains('.') {
		return none
	}
	iface_name := name.all_before_last('.')
	iface_name_id := flat.source_type_existing_id(iface_name) or { return none }
	if iface_name_id !in g.interfaces {
		return none
	}
	method := name.all_after_last('.')
	if iface_name == 'IError' && method == 'str' {
		return none
	}
	decl_key := g.interface_method_signature_key(iface_name_id, method) or { return none }
	decl_params, _ := g.tc.specialized_interface_method_signature(iface_name_id, decl_key)
	if decl_params.len == 0 {
		return none
	}
	mut params := []types.Type{cap: decl_params.len}
	params << types.Type(types.Pointer{
		base_type: types.new_type_reference(types.Type(types.Interface{
			name_id: iface_name_id
		}))
	})
	if decl_params.len > 1 {
		for i in 1 .. decl_params.len {
			params << decl_params[i]
		}
	}
	return params
}

// param_types_from_decl converts param types from decl data for c.
fn (mut g FlatGen) param_types_from_decl(name string, fallback string) []types.Type {
	if name.contains('.') {
		if ptypes := g.fn_decl_param_types[name] {
			return ptypes
		}
		if ptypes := g.tc.fn_param_types[name] {
			return ptypes
		}
	} else {
		for candidate in [fallback, name] {
			if ptypes := g.fn_decl_param_types[fn_decl_module_key(g.tc.cur_module, candidate)] {
				return ptypes
			}
			if ptypes := g.tc.fn_param_types[fn_decl_module_key(g.tc.cur_module, candidate)] {
				return ptypes
			}
		}
		for candidate in [fallback, name] {
			if ptypes := g.fn_decl_param_types[candidate] {
				return ptypes
			}
			if ptypes := g.tc.fn_param_types[candidate] {
				return ptypes
			}
		}
	}
	return []types.Type{}
}

// short_receiver_method_name supports short receiver method name handling for c.
fn short_receiver_method_name(name string) string {
	if !name.contains('.') {
		return ''
	}
	receiver := name.all_before_last('.')
	if !receiver.contains('.') {
		return ''
	}
	return '${receiver.all_after_last('.')}.${name.all_after_last('.')}'
}

// gen_arg_for_expected_type emits arg for expected type output for c.
fn (mut g FlatGen) gen_arg_for_expected_type(arg_id flat.NodeId, expected types.Type) {
	if g.gen_indirect_value_argument(arg_id, expected) {
		return
	}
	arg_node := g.a.nodes[int(arg_id)]
	if g.gen_mut_sum_lvalue_arg(arg_id, expected) {
		return
	}
	if g.gen_local_fn_value_address_arg(arg_node, expected) {
		return
	}
	// A `mut e &T` param is `T**` in C. Transformed method calls reach here
	// instead of gen_call_args, so pass the caller's slot the same way.
	if g.gen_mut_pointer_slot_arg(arg_id, arg_node, expected) {
		return
	}
	mut needs_addr := false
	if expected is types.Pointer && !(arg_node.kind == .prefix && arg_node.op == .amp)
		&& !g.arg_is_null_pointer_literal(arg_id, arg_node) {
		arg_type := g.usable_expr_type(arg_id)
		value_local := arg_node.kind == .ident && !g.local_storage_is_pointer(arg_node.value) && (g.current_param_type(arg_node.value) or {
			types.empty_type
		}) !is types.Pointer && (g.global_type_for_ident(arg_node.value) or {
			cgen_void_type
		}) !is types.Pointer && !g.arg_is_pointer_const_for(arg_node, arg_type, expected)
		if arg_type !is types.Pointer || value_local {
			needs_addr = true
		}
	}
	if g.gen_interface_pointer_arg(arg_id, expected) {
		return
	}
	if needs_addr {
		if g.arg_is_const_ident(arg_node) {
			ct := g.tc.c_type(types.unwrap_pointer(expected))
			g.write('(${ct}[]){')
			g.gen_expr_with_expected_type(arg_id, types.unwrap_pointer(expected))
			g.write('}')
			return
		}
		is_rvalue := arg_node.kind in [.call, .struct_init, .cast_expr, .assoc]
			|| (arg_node.kind == .index && arg_node.value == 'range')
			|| (!arg_node.is_mut && g.map_index_value_is_rvalue(arg_id))
		if is_rvalue {
			ct := g.tc.c_type(types.unwrap_pointer(expected))
			g.write('&((${ct}[]){')
			g.gen_expr_with_expected_type(arg_id, types.unwrap_pointer(expected))
			g.write('})[0]')
			return
		}
		if g.gen_mut_sum_lvalue_arg(arg_id, expected) {
			return
		}
		g.write('&')
	}
	if !needs_addr && g.gen_sum_variant_arg(arg_id, expected) {
		return
	}
	if !needs_addr && g.gen_optional_arg(arg_id, expected) {
		return
	}
	if !needs_addr && g.gen_interface_pointer_arg(arg_id, expected) {
		return
	}
	g.gen_expr_with_expected_type(arg_id, expected)
}

fn (mut g FlatGen) gen_interface_pointer_arg(arg_id flat.NodeId, expected types.Type) bool {
	ptr_type := if expected is types.Pointer {
		expected
	} else {
		return false
	}
	node := g.a.nodes[int(arg_id)]
	mut iface_type := *ptr_type.base_type
	if iface_type is types.Alias {
		iface_type = iface_type.base_type
	}
	if iface_type !is types.Interface {
		return false
	}
	if g.arg_is_null_pointer_literal(arg_id, node) {
		g.write('(${g.tc.c_type(iface_type)}*)')
		g.gen_expr(arg_id)
		return true
	}
	mut actual := *g.usable_expr_type(arg_id)
	if node.kind == .ident {
		if param_type := g.current_param_type(node.value) {
			actual = param_type
		}
	}
	actual_unaliased := unalias_type(actual)
	if actual_unaliased is types.Nil || actual_unaliased is types.Void
		|| (actual_unaliased is types.Pointer
			&& unalias_type(actual_unaliased.base_type) is types.Void) {
		g.write('(${g.tc.c_type(iface_type)}*)')
		g.gen_expr(arg_id)
		return true
	}
	actual_depth := cgen_type_pointer_depth(actual)
	expected_depth := cgen_type_pointer_depth(expected)
	if actual_depth > expected_depth {
		actual_root := cgen_unalias_unwrap_all_pointers(actual)
		expected_root := cgen_unalias_unwrap_all_pointers(expected)
		if actual_root is types.Interface && expected_root is types.Interface
			&& g.tc.c_type(actual_root) == g.tc.c_type(expected_root) {
			for _ in expected_depth .. actual_depth {
				g.write('*')
			}
			g.gen_expr(arg_id)
			return true
		}
	}
	if actual is types.Pointer {
		mut actual_base := *actual.base_type
		if actual_base is types.Alias {
			actual_base = actual_base.base_type
		}
		if actual_base is types.Interface {
			return false
		}
	}
	mut actual_base := actual
	if actual_base is types.Alias {
		actual_base = actual_base.base_type
	}
	if actual_base is types.Interface && g.tc.c_type(actual_base) == g.tc.c_type(iface_type)
		&& g.expr_is_addressable(arg_id) {
		g.write('&')
		gen_expr_lvalue(mut g, arg_id)
		return true
	}
	ct := g.tc.c_type(iface_type)
	iface_value := g.interface_value_to_string(arg_id, iface_type)
	if iface_value.len == 0 {
		return false
	}
	g.write('&((${ct}[]){')
	g.write(iface_value)
	g.write('})[0]')
	return true
}

fn (mut g FlatGen) gen_callback_fn_value_for_expected_type(arg_id flat.NodeId, expected types.Type) bool {
	return g.gen_callback_fn_value_for_expected_c_abi(arg_id, expected, '')
}

fn (mut g FlatGen) callback_fn_value_is_direct(id flat.NodeId, expected types.Type) bool {
	if name := g.callback_fn_value_name(id, expected) {
		return name.len > 0
	}
	if name := g.direct_callback_ident_name(id) {
		return name.len > 0
	}
	return false
}

fn (mut g FlatGen) gen_callback_infix_direct_operand(id flat.NodeId, expected types.Type, expected_id flat.NodeId) {
	if expected_c_abi := g.expr_c_abi_fn_ptr_type(expected_id) {
		if g.gen_callback_fn_value_for_expected_c_abi(id, expected, expected_c_abi) {
			return
		}
	}
	g.gen_expr_with_expected_type(id, expected)
}

fn (mut g FlatGen) gen_callback_identity_operand(id flat.NodeId) {
	g.write('__v_callback_identity((__v_callback_identity_fn)(')
	g.gen_expr(id)
	g.write('))')
}

fn (mut g FlatGen) gen_callback_infix_equality(lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type types.Type, rhs_type types.Type, op flat.Op) bool {
	if op !in [.eq, .ne] || fn_type_from(lhs_type) == none || fn_type_from(rhs_type) == none {
		return false
	}
	lhs_direct := g.callback_fn_value_is_direct(lhs_id, rhs_type)
	rhs_direct := g.callback_fn_value_is_direct(rhs_id, lhs_type)
	if lhs_direct != rhs_direct {
		if lhs_direct {
			g.gen_callback_infix_direct_operand(lhs_id, rhs_type, rhs_id)
		} else {
			g.gen_expr(lhs_id)
		}
		g.write(' ${g.op_str(op)} ')
		if rhs_direct {
			g.gen_callback_infix_direct_operand(rhs_id, lhs_type, lhs_id)
		} else {
			g.gen_expr(rhs_id)
		}
		return true
	}
	if lhs_direct {
		return false
	}
	lhs_c_abi := g.expr_c_abi_fn_ptr_type(lhs_id) or { '' }
	rhs_c_abi := g.expr_c_abi_fn_ptr_type(rhs_id) or { '' }
	if lhs_c_abi == rhs_c_abi {
		return false
	}
	g.callback_identity_used = true
	g.gen_callback_identity_operand(lhs_id)
	g.write(' ${g.op_str(op)} ')
	g.gen_callback_identity_operand(rhs_id)
	return true
}

fn (mut g FlatGen) gen_callback_fn_value_for_expected_c_abi(arg_id flat.NodeId, expected types.Type, expected_c_abi string) bool {
	expected_fn := fn_type_from(expected) or { return false }
	wrapper_abi := if expected_c_abi.len > 0 {
		expected_c_abi
	} else {
		g.callback_callconv_encoding(expected)
	}
	actual_name := g.callback_fn_value_name(arg_id, expected) or {
		g.direct_callback_ident_name(arg_id) or { '' }
	}
	if actual_name.len > 0 {
		actual_fn := g.callback_fn_value_type(actual_name) or { return false }
		if wrapper := g.ensure_callback_userdata_wrapper(actual_name, actual_fn, expected_fn, wrapper_abi) {
			g.write(wrapper)
			return true
		}
	} else if expected_c_abi.len == 0
		&& g.gen_callback_closure_abi_adapter(arg_id, expected, false, true) {
		return true
	}
	actual_fn := fn_type_from(g.usable_expr_type(arg_id)) or { return false }
	if g.callback_fn_types_direct_compatible(actual_fn, expected_fn, expected_c_abi) {
		if actual_name.len > 0 {
			// A cast's result can match the slot while its named function has a
			// different signature. Keep the conversion in that case.
			source_fn := g.callback_fn_value_type(actual_name) or { return false }
			if g.callback_fn_types_direct_compatible(source_fn, expected_fn, expected_c_abi) {
				g.write(g.callback_c_fn_name(actual_name))
			} else {
				g.gen_expr(arg_id)
			}
		} else {
			g.gen_expr(arg_id)
		}
		return true
	}
	if !g.callback_fn_types_cast_compatible(actual_fn, expected_fn, expected_c_abi) {
		return false
	}
	mut expected_ct := if expected_c_abi.len > 0 {
		expected_c_abi
	} else {
		g.tc.c_type(expected)
	}
	if expected_ct.starts_with('fn_ptr:') {
		expected_ct = g.resolve_fn_ptr_type(expected_ct)
	}
	g.write('(${expected_ct})')
	if actual_name.len > 0 {
		g.write(g.callback_c_fn_name(actual_name))
	} else {
		g.gen_expr(arg_id)
	}
	return true
}

// c_call_callback_abi_thunk returns the name of an ABI-adapter thunk for a V
// function passed directly as a C callback argument, when the callback's C ABI
// differs from the V function's emitted ABI (e.g. C `int` params vs V i64), or none
// when no adapter is needed (widths already match) or the argument is not a directly
// resolvable V function (a forwarded/dynamic fn-pointer value falls through to the
// plain C-ABI cast).
fn (mut g FlatGen) c_call_callback_abi_thunk(arg_id flat.NodeId, expected types.Type) ?string {
	expected_fn := fn_type_from(expected) or { return none }
	actual_name := g.callback_fn_value_name(arg_id, expected) or {
		g.direct_callback_ident_name(arg_id) or { return none }
	}
	if actual_name.len == 0 {
		return none
	}
	actual_fn := g.callback_fn_value_type(actual_name) or { return none }
	encoded := g.c_extern_fn_ptr_encoded_for_type(expected, expected_fn)
	return g.ensure_callback_userdata_wrapper(actual_name, actual_fn, expected_fn, encoded)
}

struct CallbackClosureTarget {
	id   flat.NodeId
	name string
}

fn (g &FlatGen) callback_closure_target(id flat.NodeId) ?CallbackClosureTarget {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind in [.cast_expr, .paren, .expr_stmt] && node.children_count > 0 {
		return g.callback_closure_target(g.a.child(&node, 0))
	}
	if node.kind != .call || node.children_count != 4 {
		return none
	}
	callee := g.call_target_name(g.a.child(&node, 0))
	resolved := g.resolved_call_name(id) or { '' }
	if !g.is_closure_create_with_data_name(callee)
		&& !g.is_closure_create_with_data_name(resolved) {
		return none
	}
	mut target_id := g.a.child(&node, 1)
	for _ in 0 .. 4 {
		target := g.a.nodes[int(target_id)]
		if target.kind !in [.cast_expr, .paren, .expr_stmt] || target.children_count == 0 {
			break
		}
		target_id = g.a.child(&target, 0)
	}
	target := g.a.nodes[int(target_id)]
	if target.kind != .ident || !target.value.contains('__anon_fn_') {
		return none
	}
	return CallbackClosureTarget{
		id:   target_id
		name: target.value
	}
}

// gen_c_callback_closure_abi_adapter preserves a direct literal's capture context
// while replacing its generated target with a C-ABI adapter. The executable closure
// still carries the original context; only its jump target changes.
fn (mut g FlatGen) gen_c_callback_closure_abi_adapter(arg_id flat.NodeId, expected types.Type, emit_cast bool) bool {
	return g.gen_callback_closure_abi_adapter(arg_id, expected, true, emit_cast)
}

// gen_callback_closure_abi_adapter is gen_c_callback_closure_abi_adapter for a V
// callback type when `c_abi` is false: a capturing literal that returns nothing,
// passed where `fn (...) !` is expected, must be called through an adapter that
// returns the result. A bare cast lets the caller read a result the literal never
// wrote, and on x86-64 the caller's hidden result pointer becomes the first argument.
fn (mut g FlatGen) gen_callback_closure_abi_adapter(arg_id flat.NodeId, expected types.Type, c_abi bool, emit_cast bool) bool {
	expected_fn := fn_type_from(expected) or { return false }
	target := g.callback_closure_target(arg_id) or { return false }
	actual_fn := g.callback_fn_value_type(target.name) or { return false }
	encoded := if c_abi {
		g.c_extern_fn_ptr_encoded_for_type(expected, expected_fn)
	} else {
		g.callback_callconv_encoding(expected)
	}
	wrapper := g.ensure_callback_userdata_wrapper(target.name, actual_fn, expected_fn, encoded) or {
		return false
	}
	if emit_cast {
		mut expected_ct := if c_abi { encoded } else { g.tc.c_type(expected) }
		if expected_ct.starts_with('fn_ptr:') {
			expected_ct = g.resolve_fn_ptr_type(expected_ct)
		}
		g.write('(${expected_ct})(')
	}
	g.callback_target_overrides[int(target.id)] = wrapper
	g.gen_expr(arg_id)
	g.callback_target_overrides.delete(int(target.id))
	if emit_cast {
		g.write(')')
	}
	return true
}

fn (mut g FlatGen) gen_callback_fn_value_for_field_c_abi(arg_id flat.NodeId, expected types.Type, expected_c_abi string) bool {
	if expected_c_abi.len == 0 {
		return false
	}
	if g.gen_callback_fn_value_for_expected_c_abi(arg_id, expected, expected_c_abi) {
		return true
	}
	if call_name := g.callback_direct_fn_value_name_for_c_abi(arg_id, expected, expected_c_abi) {
		g.write(g.callback_c_fn_name(call_name))
		return true
	}
	if _ := g.callback_fn_value_name(arg_id, expected) {
		g.gen_expr(arg_id)
		return true
	}
	return false
}

fn (mut g FlatGen) callback_fn_value_name(id flat.NodeId, expected types.Type) ?string {
	if name := g.tc.resolved_fn_value_name(id) {
		return name
	}
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind in [.cast_expr, .paren, .expr_stmt] && node.children_count > 0 {
		return g.callback_fn_value_name(g.a.child(&node, 0), expected)
	}
	return none
}

fn (mut g FlatGen) callback_direct_fn_value_name(id flat.NodeId, expected types.Type) ?string {
	return g.callback_direct_fn_value_name_for_c_abi(id, expected, '')
}

fn (mut g FlatGen) callback_direct_fn_value_name_for_c_abi(id flat.NodeId, expected types.Type, expected_c_abi string) ?string {
	expected_fn := fn_type_from(expected) or { return none }
	actual_name := g.callback_fn_value_name(id, expected) or {
		g.direct_callback_ident_name(id) or { return none }
	}
	actual_fn := g.callback_fn_value_type(actual_name) or { return none }
	if !g.callback_fn_types_direct_compatible(actual_fn, expected_fn, expected_c_abi) {
		return none
	}
	return actual_name
}

fn (g &FlatGen) direct_callback_ident_name(id flat.NodeId) ?string {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind in [.cast_expr, .paren, .expr_stmt] && node.children_count > 0 {
		return g.direct_callback_ident_name(g.a.child(&node, 0))
	}
	if node.kind == .selector && node.children_count > 0 {
		if g.tc.selector_value_type(node) != none {
			return none
		}
		base := g.a.child_node(&node, 0)
		if base.kind == .ident {
			looked_up := g.tc.cur_scope.lookup_id(base.name_id()) or { cgen_void_type }
			if looked_up !is types.Void {
				return none
			}
			name := '${base.value}.${node.value}'
			if name in g.tc.fn_param_types && name in g.tc.fn_ret_types {
				return name
			}
			qname := '${g.tc.cur_module}.${name}'
			if qname in g.tc.fn_param_types && qname in g.tc.fn_ret_types {
				return qname
			}
		}
	}
	if node.kind != .ident || node.value.len == 0 {
		return none
	}
	looked_up := g.tc.cur_scope.lookup_id(node.name_id()) or { cgen_void_type }
	if looked_up !is types.Void {
		return none
	}
	call_key := g.call_key(id, node.value)
	if call_key in g.tc.fn_param_types && call_key in g.tc.fn_ret_types {
		return call_key
	}
	if node.value in g.tc.fn_param_types && node.value in g.tc.fn_ret_types {
		return node.value
	}
	if call_key in g.fn_decl_param_types && call_key in g.fn_decl_ret_types {
		return call_key
	}
	if node.value in g.fn_decl_param_types && node.value in g.fn_decl_ret_types {
		return node.value
	}
	return none
}

fn (mut g FlatGen) ident_fn_value_c_name(id flat.NodeId, node flat.Node, owner types.ScopeBindingOwner) ?string {
	if node.kind != .ident || node.value.len == 0 {
		return none
	}
	looked_up := if typ := owner.bound_type() {
		typ
	} else {
		g.tc.cur_scope.lookup_id(node.name_id()) or { cgen_void_type }
	}
	if looked_up !is types.Void {
		return none
	}
	call_key := g.call_key(id, node.value)
	if call_key in g.tc.fn_param_types && call_key in g.tc.fn_ret_types {
		return g.direct_call_name_for_call(id, call_key)
	}
	if node.value in g.tc.fn_param_types && node.value in g.tc.fn_ret_types {
		return g.direct_call_name_for_call(id, node.value)
	}
	if call_key in g.fn_decl_param_types && call_key in g.fn_decl_ret_types {
		return g.direct_call_name_for_call(id, call_key)
	}
	if node.value in g.fn_decl_param_types && node.value in g.fn_decl_ret_types {
		return g.direct_call_name_for_call(id, node.value)
	}
	return none
}

fn (mut g FlatGen) callback_fn_value_type(name string) ?types.FnType {
	semantic_params := if p := g.tc.fn_param_types[name] {
		p
	} else if p := g.fn_decl_param_types[name] {
		p
	} else {
		return none
	}
	params := g.callback_fn_emitted_param_types(name, semantic_params)
	ret := if r := g.tc.fn_ret_types[name] {
		r
	} else if r := g.fn_decl_ret_types[name] {
		*r
	} else {
		cgen_void_type
	}
	is_variadic := if name in g.tc.fn_param_types {
		g.tc.fn_variadic[name] or { false }
	} else {
		g.fn_decl_variadic[name] or { false }
	}
	return g.tc.variadic_fn_type(params, &ret, []bool{}, is_variadic)
}

fn (mut g FlatGen) callback_fn_emitted_param_types(name string, semantic []types.Type) []types.Type {
	actual_c_name := g.callback_c_fn_name(name)
	items := g.ensure_fn_gen_items()
	item_idx := fn_gen_item_index_by_c_name(items, actual_c_name)
	if item_idx >= 0 {
		item := items[item_idx]
		node := g.a.nodes[int(item.node_id)]
		typed := g.fn_node_param_types(node, item.module)
		if typed.len != semantic.len {
			return semantic
		}
		mut result := []types.Type{cap: typed.len}
		mut param_idx := 0
		for i in 0 .. node.children_count {
			param := g.a.child_node(&node, i)
			if param.kind != .param {
				if g.prefix_param_scan {
					break
				}
				continue
			}
			result << g.fn_node_effective_param_type(param, typed[param_idx])
			param_idx++
		}
		if result.len == semantic.len {
			return result
		}
		return semantic
	}
	return semantic
}

// fn_gen_item_index_by_c_name returns the index of the first item emitted as
// `c_name`, or -1. It compares lengths before bytes and does not copy items.
@[direct_array_access]
fn fn_gen_item_index_by_c_name(items []FlatFnGenItem, c_name string) int {
	for i in 0 .. items.len {
		item_name := items[i].c_name
		if item_name.len == c_name.len && item_name == c_name {
			return i
		}
	}
	return -1
}

fn (mut g FlatGen) callback_fn_types_direct_compatible(actual types.FnType, expected types.FnType, expected_c_abi string) bool {
	if actual.params.len != expected.params.len {
		return false
	}
	if g.callback_c_type(actual.return_type) != g.callback_expected_return_c_type(expected.return_type, expected_c_abi) {
		return false
	}
	for i in 0 .. expected.params.len {
		if g.callback_c_type(fn_type_effective_param(actual, i)) != g.callback_expected_param_c_type(expected, i, expected_c_abi) {
			return false
		}
	}
	return true
}

fn (mut g FlatGen) callback_fn_types_cast_compatible(actual types.FnType, expected types.FnType, expected_c_abi string) bool {
	if actual.params.len != expected.params.len
		|| g.callback_c_type(actual.return_type) != g.callback_expected_return_c_type(expected.return_type, expected_c_abi) {
		return false
	}
	for i in 0 .. expected.params.len {
		actual_param := fn_type_effective_param(actual, i)
		expected_param := fn_type_effective_param(expected, i)
		actual_ct := g.parameter_c_type(actual_param)
		expected_ct := g.callback_expected_param_c_type(expected, i, expected_c_abi)
		if actual_ct == expected_ct
			|| g.callback_can_cast_userdata_pointer(actual_param, expected_param)
			|| callback_can_cast_const_abi_param(actual_ct, expected_ct) {
			continue
		}
		return false
	}
	return true
}

fn (mut g FlatGen) callback_callconv_encoding(expected types.Type) string {
	encoded := g.fn_ptr_signature_type(expected) or { return '' }
	return if naming.fn_ptr_callconv(encoded).len > 0 { encoded } else { '' }
}

fn (mut g FlatGen) ensure_callback_userdata_wrapper(actual_name string, actual types.FnType, expected types.FnType, expected_c_abi string) ?string {
	if actual.params.len != expected.params.len {
		return none
	}
	actual_ret_ct := g.callback_c_type(actual.return_type)
	expected_ret_ct := g.callback_expected_return_c_type(expected.return_type, expected_c_abi)
	expected_callconv := naming.fn_ptr_callconv(expected_c_abi)
	mut actual_callconv := ''
	if actual_name.starts_with('C.') {
		actual_callconv = g.c_decl_callconvs[actual_name] or { expected_callconv }
	} else {
		module_name := if actual_name.contains('.') {
			actual_name.all_before_last('.')
		} else {
			g.tc.cur_module
		}
		if declaration := g.const_fn_decl_node(actual_name, module_name) {
			actual_callconv = cgen_decl_attr_arg(g.fn_decl_attributes(declaration), 'callconv') or { '' }
		}
	}
	mut needs_wrapper := (if actual_callconv == '' { 'cdecl' } else { actual_callconv }) !=
		(if expected_callconv == '' { 'cdecl' } else { expected_callconv })
	mut cast_return := false
	expected_return := unalias_type(expected.return_type)
	promote_void_result := actual.return_type is types.Void
		&& expected_return is types.ResultType
		&& unalias_type(expected_return.base_type) is types.Void
		&& (expected_c_abi.len == 0 || expected_ret_ct == g.callback_c_type(expected.return_type))
	if actual_ret_ct != expected_ret_ct {
		if !promote_void_result && !callback_can_cast_scalar_int_param(actual_ret_ct, expected_ret_ct)
			&& !g.callback_can_cast_userdata_pointer(actual.return_type, expected.return_type) {
			return none
		}
		needs_wrapper = true
		cast_return = !promote_void_result
	}
	mut param_decls := []string{}
	mut call_args := []string{}
	mut setup_lines := []string{}
	for i in 0 .. expected.params.len {
		expected_param := fn_type_effective_param(expected, i)
		actual_param := fn_type_effective_param(actual, i)
		expected_ct := g.callback_expected_param_c_type(expected, i, expected_c_abi)
		actual_ct := g.parameter_c_type(actual_param)
		param_decls << '${expected_ct} arg${i}'
		if actual_ct == expected_ct {
			call_args << 'arg${i}'
			continue
		}
		if g.callback_can_cast_userdata_pointer(actual_param, expected_param) {
			call_args << '(${actual_ct})arg${i}'
			needs_wrapper = true
			continue
		}
		if callback_can_cast_const_abi_param(actual_ct, expected_ct) {
			call_args << '(${actual_ct})arg${i}'
			needs_wrapper = true
			continue
		}
		if slot_ct := callback_mut_pointer_slot_value_c_type(actual_ct, expected_ct) {
			setup_lines << '${slot_ct} arg${i}_slot = (${slot_ct})arg${i};'
			call_args << '&arg${i}_slot'
			needs_wrapper = true
			continue
		}
		if callback_can_cast_scalar_int_param(actual_ct, expected_ct) {
			// The C caller passes this argument in the C-ABI width (e.g. a 32-bit
			// `int`) while the V function was generated with V's width (i64). Receive
			// the C-ABI value and convert it before forwarding, so a callback invoked
			// by C with `-1` reaches the V body as -1 (not 0xffffffff).
			call_args << '(${actual_ct})arg${i}'
			needs_wrapper = true
			continue
		}
		return none
	}
	if !needs_wrapper {
		return none
	}
	actual_c_name := g.callback_c_fn_name(actual_name)
	expected_key := if expected_c_abi.len > 0 {
		expected_c_abi
	} else {
		g.callback_fn_type_key(expected)
	}
	key := '${actual_c_name}|${g.callback_fn_type_key(actual)}|${expected_key}'
	if name := g.callback_wrapper_names[key] {
		return name
	}
	name := g.cname('${actual_c_name}_callback_adapter_${callback_stable_key_hash(key)}')
	g.callback_wrapper_names[key] = name
	params := if param_decls.len == 0 { 'void' } else { param_decls.join(', ') }
	call := '${actual_c_name}(${call_args.join(', ')})'
	return_expr := if cast_return { '(${expected_ret_ct})(${call})' } else { call }
	setup := if setup_lines.len == 0 { '' } else { setup_lines.join(' ') + ' ' }
	callconv := naming.fn_ptr_callconv(expected_c_abi)
	prefix := if callconv.len > 0 { 'VCALLCONV(${callconv}) ' } else { '' }
	body := if promote_void_result {
		'static ${expected_ret_ct} ${prefix}${name}(${params}) { ${setup}${call}; return (${expected_ret_ct}){.ok = true}; }'
	} else if expected_ret_ct == 'void' {
		'static void ${prefix}${name}(${params}) { ${setup}${call}; }'
	} else {
		'static ${expected_ret_ct} ${prefix}${name}(${params}) { ${setup}return ${return_expr}; }'
	}
	g.add_callback_wrapper_def(body)
	return name
}

fn (mut g FlatGen) callback_expected_return_c_type(typ types.Type, expected_c_abi string) string {
	if expected_c_abi.len > 0 {
		ret, _ := fn_ptr_typedef_parts(expected_c_abi)
		return g.callback_c_abi_part_c_type(ret)
	}
	return g.callback_c_type(typ)
}

fn (mut g FlatGen) callback_expected_param_c_type(expected types.FnType, idx int, expected_c_abi string) string {
	if expected_c_abi.len > 0 {
		params := callback_fn_ptr_param_c_types(expected_c_abi)
		if idx < params.len {
			return g.callback_c_abi_part_c_type(params[idx])
		}
	}
	return g.parameter_c_type(fn_type_effective_param(expected, idx))
}

// callback_c_abi_part_c_type spells one return or parameter part of a retained C-ABI
// `fn_ptr:` key as C: a nested function type is keyed as `fn_ptr:...` there, and is
// named by its typedef like callback_c_type does.
fn (mut g FlatGen) callback_c_abi_part_c_type(part string) string {
	clean := trimmed_space(part)
	if clean.starts_with('fn_ptr:') {
		return g.resolve_fn_ptr_type(clean)
	}
	return clean
}

fn callback_fn_ptr_param_c_types(encoded string) []string {
	_, params := fn_ptr_typedef_parts(encoded)
	return naming.fn_ptr_encoded_params(params)
}

fn callback_can_cast_const_abi_param(actual_ct string, expected_ct string) bool {
	actual := trimmed_space(actual_ct)
	expected := trimmed_space(expected_ct)
	if !expected.starts_with('const ') || !expected.ends_with('*') {
		return false
	}
	return actual == expected['const '.len..].trim_space()
}

fn callback_mut_pointer_slot_value_c_type(actual_ct string, expected_ct string) ?string {
	actual := trimmed_space(actual_ct)
	expected := trimmed_space(expected_ct)
	if !actual.ends_with('*') {
		return none
	}
	value_ct := trimmed_space(actual[..actual.len - 1])
	if value_ct != expected || !expected.ends_with('*') {
		return none
	}
	return value_ct
}

// callback_can_cast_scalar_int_param reports whether a callback parameter can bridge
// the C ABI to the V ABI with a scalar integer cast. This handles V's platform `int`
// (emitted as i64) received through a C callback slot declared with C `int` (or the
// reverse). Only reached after the checker has accepted the two function types as
// compatible, so both spellings originate from the same V parameter type.
fn callback_can_cast_scalar_int_param(actual_ct string, expected_ct string) bool {
	return callback_is_scalar_int_c_type(actual_ct) && callback_is_scalar_int_c_type(expected_ct)
}

fn callback_is_scalar_int_c_type(ct string) bool {
	return trimmed_space(ct) in ['int', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64', 'char',
		'bool', 'isize', 'uint', 'ptrdiff_t', 'size_t', types.portable_int_c_type]
}

fn (mut g FlatGen) callback_c_type(typ types.Type) string {
	if typ is types.Void {
		return 'void'
	}
	if slot_type := g.sum_pointer_slot_c_type(typ) { return slot_type }
	mut ct := if typ is types.OptionType || typ is types.ResultType {
		g.optional_type_name(typ)
	} else {
		g.fn_ptr_signature_type(typ) or { g.tc.c_type(typ) }
	}
	if ct.starts_with('fn_ptr:') {
		ct = g.resolve_fn_ptr_type(ct)
	}
	return ct
}

fn (mut g FlatGen) callback_fn_type_key(typ types.FnType) string {
	mut parts := []string{}
	for i in 0 .. typ.params.len {
		parts << g.callback_c_type(fn_type_effective_param(typ, i))
	}
	return '${g.callback_c_type(typ.return_type)}|${parts.join(',')}'
}

fn callback_stable_key_hash(key string) string {
	mut hash := u64(1469598103934665603)
	for b in key.bytes() {
		hash ^= u64(b)
		hash *= u64(1099511628211)
	}
	return '${hash}'
}

fn (g &FlatGen) callback_can_cast_userdata_pointer(actual &types.Type, expected &types.Type) bool {
	return (callback_is_voidptr_type(expected) && callback_is_nonvoid_pointer_type(actual))
		|| (callback_is_nonvoid_pointer_type(expected) && callback_is_voidptr_type(actual))
}

fn callback_is_voidptr_type(typ &types.Type) bool {
	clean := unalias_type(typ)
	if clean is types.Pointer {
		base := unalias_type(clean.base_type)
		return base is types.Void
	}
	return false
}

fn callback_is_nonvoid_pointer_type(typ &types.Type) bool {
	clean := unalias_type(typ)
	if clean is types.Pointer {
		base := unalias_type(clean.base_type)
		return base !is types.Void
	}
	return false
}

fn (mut g FlatGen) callback_c_fn_name(name string) string {
	if name.starts_with('C.') {
		return g.c_extern_export_name(g.cname(name))
	}
	if g.test_files.len > 0 && (name == 'main' || name == 'main.main') {
		return g.test_user_main_c_name()
	}
	if name.starts_with('main.') {
		fn_name := name.all_after_last('.')
		if shadow_name := g.main_runtime_shadow_fn_c_name('main', fn_name) {
			return shadow_name
		}
		return g.fn_c_name_in_module('main', fn_name)
	}
	if shadow_name := g.main_runtime_shadow_fn_c_name(g.tc.cur_module, name) {
		return shadow_name
	}
	return g.direct_call_name(name)
}

fn fn_type_effective_param(typ &types.FnType, idx int) types.Type {
	param := typ.params[idx].typ
	if idx >= 0 && idx < typ.params.len && typ.params[idx].is_mut && param !is types.Pointer {
		return types.Type(types.Pointer{
			base_type: param
		})
	}
	return *param
}

fn fn_type_effective_params(typ &types.FnType) []types.Type {
	mut params := []types.Type{cap: typ.params.len}
	for i in 0 .. typ.params.len {
		params << fn_type_effective_param(typ, i)
	}
	return params
}

// gen_optional_arg emits optional arg output for c.
fn (mut g FlatGen) gen_optional_arg(arg_id flat.NodeId, expected types.Type) bool {
	return g.gen_optional_arg_with_abi(arg_id, expected, false)
}

fn (mut g FlatGen) gen_optional_arg_with_abi(arg_id flat.NodeId, expected types.Type, concrete_abi bool) bool {
	mut base_type := cgen_void_type
	if expected is types.OptionType {
		base_type = expected.base_type
	} else if expected is types.ResultType {
		base_type = expected.base_type
	} else {
		return false
	}
	if g.gen_current_mut_param_value_read(arg_id, unalias_type(expected)) {
		return true
	}
	if g.expr_is_optional_literal(arg_id, expected) {
		collapsed := g.collapsed_optional_literal(arg_id, expected)
		if concrete_abi {
			ct := g.optional_type_name(expected)
			if value_id := g.optional_literal_value_id(collapsed) {
				if base_type is types.Void {
					g.write('(${ct}){.ok = true}')
				} else {
					g.gen_optional_success_value(ct, value_id, base_type)
				}
				return true
			}
			g.write('(${ct}){.ok = false')
			if err_id := g.optional_literal_err_id(collapsed) {
				g.write(', .err = ')
				g.gen_expr(err_id)
			}
			g.write('}')
			return true
		}
		g.gen_expr_with_expected_type(collapsed, expected)
		return true
	}
	arg_node := g.a.nodes[int(arg_id)]
	if arg_node.kind == .selector && arg_node.typ != 0
		&& (flat.source_type_shape(arg_node.typ).has(.option_type) || flat.source_type_shape(arg_node.typ).has(.result_type)) {
		g.gen_expr(arg_id)
		return true
	}
	if !concrete_abi && arg_node.kind in [.call, .selector, .paren, .expr_stmt] {
		declared := optional_result_unalias_type(g.or_expr_source_type(arg_id, arg_node))
		if declared is types.OptionType || declared is types.ResultType {
			if g.optional_type_name(declared) == g.optional_type_name(expected) {
				g.gen_expr(arg_id)
				return true
			}
		}
	}
	if arg_node.kind == .selector {
		if declared_type := g.selector_declared_type(arg_id) {
			declared := optional_result_unalias_type(declared_type)
			if declared is types.OptionType || declared is types.ResultType {
				g.gen_expr(arg_id)
				return true
			}
		}
	}
	// The checker can contextually type a plain call as `?T` when it is used
	// where an option is expected. The callee's declared return type remains
	// authoritative: only treat a call as an already materialized option when
	// that function actually returns one.
	plain_call_in_optional_context := arg_node.kind == .call
		&& !g.expr_really_returns_optional(arg_id)
	if concrete_abi && arg_node.kind == .none_expr {
		ct := g.optional_type_name(expected)
		g.write('(${ct}){.ok = false}')
		return true
	}
	if arg_node.typ != 0 && !plain_call_in_optional_context {
		raw_arg_type := g.parse_node_type(&arg_node)
		if raw_arg_type is types.OptionType || raw_arg_type is types.ResultType {
			if concrete_abi {
				g.gen_concrete_optional_arg_from_optional_expr(arg_id, raw_arg_type, expected, base_type)
				return true
			}
			if g.type_names_match(raw_arg_type, expected) || g.expr_really_returns_optional(arg_id) {
				g.gen_expr(arg_id)
				return true
			}
		}
	}
	if arg_node.kind == .ident {
		if local_ct := g.local_storage_c_type(arg_node.value) {
			expected_ct := g.optional_type_name(expected)
			if local_ct == expected_ct {
				g.gen_expr(arg_id)
				return true
			}
		}
	}
	mut arg_type := *g.usable_expr_type(arg_id)
	if arg_node.kind == .selector {
		if arg_node.typ != 0 && (flat.source_type_shape(arg_node.typ).has(.option_type) || flat.source_type_shape(arg_node.typ).has(.result_type)) {
			arg_type = g.tc.parse_resolution_type(arg_node.typ)
		} else if declared_type := g.selector_declared_type(arg_id) {
			arg_type = declared_type
		}
	}
	arg_optional_type := optional_result_unalias_type(arg_type)
	if !plain_call_in_optional_context
		&& (arg_optional_type is types.OptionType || arg_optional_type is types.ResultType) {
		if concrete_abi {
			g.gen_concrete_optional_arg_from_optional_expr(arg_id, arg_optional_type, expected, base_type)
			return true
		}
		if g.type_names_match(arg_optional_type, expected)
			|| g.optional_type_name(arg_type) == g.optional_type_name(expected) {
			g.gen_expr(arg_id)
			return true
		}
		if arg_node.kind == .none_expr {
			// A `none` has no payload and takes its wrapper type from the
			// destination. Cgen-emitted field defaults (imported or nested structs)
			// have no checker-recorded type for it.
			g.gen_expr_with_expected_type(arg_id, expected)
			return true
		}
		if g.expr_really_returns_optional(arg_id) {
			g.gen_expr(arg_id)
			return true
		}
	}
	ct := g.optional_type_name(expected)
	if base_type is types.Void {
		g.write('(${ct}){.ok = true}')
		return true
	}
	if fixed := array_fixed_type(base_type) {
		g.write('({ ${ct} __opt = {.ok = true}; memcpy(__opt.value, ')
		g.gen_fixed_array_copy_source(arg_id, types.Type(fixed))
		g.write(', sizeof(__opt.value)); __opt; })')
		return true
	}
	g.write('(${ct}){.ok = true, .value = ')
	g.gen_expr_with_expected_type(arg_id, base_type)
	g.write('}')
	return true
}

fn (mut g FlatGen) gen_optional_success_value(ct string, value_id flat.NodeId, base_type types.Type) {
	if fixed := array_fixed_type(base_type) {
		initializer := g.fixed_array_initializer_string(value_id, fixed)
		if trimmed_space(initializer).len > 0 {
			g.write('(${ct}){.ok = true, .value = ${initializer}}')
			return
		}
		tmp := g.tmp_name()
		g.write('({ ${ct} ${tmp} = {.ok = true}; memcpy(${tmp}.value, ')
		g.gen_fixed_array_copy_source(value_id, base_type)
		g.write(', sizeof(${tmp}.value)); ${tmp}; })')
		return
	}
	g.write('(${ct}){.ok = true, .value = ')
	g.gen_expr_with_expected_type(value_id, base_type)
	g.write('}')
}

fn (mut g FlatGen) gen_optional_payload_value(value_id flat.NodeId, base_type types.Type) {
	if fixed := array_fixed_type(base_type) {
		initializer := g.fixed_array_initializer_string(value_id, fixed)
		if trimmed_space(initializer).len > 0 {
			g.write(initializer)
			return
		}
	}
	g.gen_expr_with_expected_type(value_id, base_type)
}

fn (mut g FlatGen) gen_concrete_optional_arg_from_optional_expr(arg_id flat.NodeId, arg_type types.Type, expected types.Type, base_type types.Type) {
	dest_ct := g.optional_type_name(expected)
	source_ct := g.optional_type_name_for_expr(arg_id, arg_type)
	if source_ct == dest_ct {
		g.gen_expr_with_expected_type(arg_id, expected)
		return
	}
	tmp := g.tmp_count
	g.tmp_count++
	g.write('({ ${source_ct} _opt${tmp} = ')
	g.gen_expr_with_expected_type(arg_id, arg_type)
	g.write('; _opt${tmp}.ok ? (${dest_ct}){.ok = true')
	if base_type !is types.Void {
		g.write(', .value = _opt${tmp}.value')
	}
	g.write('} : (${dest_ct}){.ok = false${g.optional_error_field(dest_ct, '_opt${tmp}')}}; })')
}

// expr_is_optional_literal supports expr is optional literal handling for FlatGen.
fn (mut g FlatGen) expr_is_optional_literal(id flat.NodeId, expected types.Type) bool {
	if int(id) < 0 {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind != .struct_init && node.kind != .cast_expr {
		return false
	}
	expected_name := g.optional_type_name(expected)
	return node.value_text().starts_with('?') || node.value_text().starts_with('!') || node.value_text() == expected_name
		|| g.cname(node.value_text()) == expected_name
}

fn (mut g FlatGen) optional_literal_wrapped_expr(id flat.NodeId, expected types.Type) ?flat.NodeId {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	if g.expr_is_optional_literal(id, expected) {
		return id
	}
	node := g.a.nodes[int(id)]
	if node.kind in [.cast_expr, .as_expr, .paren, .expr_stmt] && node.children_count > 0 {
		child_id := g.a.child(&node, 0)
		if wrapped := g.optional_literal_wrapped_expr(child_id, expected) {
			return wrapped
		}
	}
	return none
}

fn (g &FlatGen) optional_error_payload_err_expr(id flat.NodeId) ?flat.NodeId {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind in [.cast_expr, .as_expr, .paren, .expr_stmt] && node.children_count > 0 {
		return g.optional_error_payload_err_expr(g.a.child(&node, 0))
	}
	if node.kind != .struct_init
		|| unalias_type(g.parse_node_type(&node)) !is types.ResultType {
		return none
	}
	mut has_false_ok := false
	mut err_id := flat.empty_node
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		value_id := g.a.child(field, 0)
		if field.value == 'ok' {
			value := g.a.nodes[int(value_id)]
			if value.kind == .bool_literal && value.value == 'false' {
				has_false_ok = true
			}
		} else if field.value == 'err' {
			err_id = value_id
		}
	}
	if has_false_ok && int(err_id) >= 0 {
		if nested := g.optional_error_payload_err_expr(err_id) {
			return nested
		}
		return err_id
	}
	return none
}

// collapsed_optional_literal supports collapsed optional literal handling for FlatGen.
fn (mut g FlatGen) collapsed_optional_literal(id flat.NodeId, expected types.Type) flat.NodeId {
	mut current := id
	for _ in 0 .. 4 {
		value_id := g.optional_literal_value_id(current) or { break }
		if !g.expr_is_optional_literal(value_id, expected) {
			break
		}
		current = value_id
	}
	return current
}

// optional_literal_value_id supports optional literal value id handling for FlatGen.
fn (g &FlatGen) optional_literal_value_id(id flat.NodeId) ?flat.NodeId {
	if int(id) < 0 {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind != .struct_init && node.kind != .cast_expr {
		return none
	}
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind == .field_init && field.value == 'value' && field.children_count > 0 {
			return g.a.child(field, 0)
		}
	}
	return none
}

fn (g &FlatGen) optional_literal_err_id(id flat.NodeId) ?flat.NodeId {
	if int(id) < 0 {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind != .struct_init && node.kind != .cast_expr {
		return none
	}
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.kind == .field_init && field.value == 'err' && field.children_count > 0 {
			return g.a.child(field, 0)
		}
	}
	return none
}

// fn_field_type supports fn field type handling for FlatGen.
fn (g &FlatGen) fn_field_type(base_type types.Type, field_name string) ?types.FnType {
	field_type := g.field_type(base_type, field_name) or { return none }
	return fn_type_from(field_type)
}

// field_type supports field type handling for FlatGen.
fn (g &FlatGen) field_type(base_type types.Type, field_name string) ?types.Type {
	clean0 := types.unwrap_pointer(base_type)
	mut clean := clean0
	if clean0 is types.Alias {
		clean = clean0.base_type
	}
	mut struct_name := ''
	if clean is types.Struct {
		struct_name = clean.name()
	} else if clean is types.Array {
		struct_name = 'array'
	} else if clean is types.Map {
		struct_name = 'map'
	} else if clean is types.String {
		struct_name = 'string'
	} else if clean is types.SumType {
		for variant in g.tc.sum_types.type_ids(g.resolve_sum_name(clean.name_id)) or { []u32{} } {
			if sum_field_name(flat.source_type_name(variant)) == field_name {
				return g.tc.parse_canonical_type(variant)
			}
		}
		return none
	} else if clean is types.Interface {
		for field in g.tc.interface_field_list(clean.source_type_id()) {
			if field.name == field_name {
				return field.typ
			}
		}
		return none
	}
	if struct_name.len == 0 {
		return none
	}
	fields := g.tc.structs[flat.source_type_id(struct_name)] or {
		// Checked generic arguments can retain `main.` to distinguish the caller's
		// type from an imported namesake; materialized structs use bare main names.
		unqualified := if clean is types.Struct {
			flat.source_type_name(flat.source_type_syntax(clean.source_type_id()).main_unlocked())
		} else {
			struct_name
		}
		g.tc.structs[flat.source_type_id(unqualified)] or { return none }
	}
	for field in fields {
		if field.name == field_name {
			return field.typ
		}
	}
	return none
}

// fn_type_from supports fn type from handling for c.
fn fn_type_from(t types.Type) ?types.FnType {
	if t is types.FnType {
		return t
	}
	if t is types.Alias {
		return fn_type_from(t.base_type)
	}
	if t is types.Pointer {
		return fn_type_from(t.base_type)
	}
	return none
}

fn fn_type_is_pointer(t &types.Type) bool {
	if t is types.Alias {
		return fn_type_is_pointer(t.base_type)
	}
	if t is types.Pointer {
		return fn_type_from(t.base_type) != none
	}
	return false
}

fn (mut g FlatGen) specialized_generic_plain_fn_name_for_call(id flat.NodeId, node flat.Node, name string) ?string {
	if g.skip_generics {
		return none
	}
	if name.len == 0 || name.contains('[') || node.children_count == 0 {
		return none
	}
	if specialized := g.existing_specialized_generic_plain_fn_name(name) {
		return specialized
	}
	// A transformed `_T_` callee already carries its explicit specialization.
	// Do not replace it by re-inferring from default-typed literals (`i8(-3)`
	// would otherwise be retargeted to the `int` specialization during cgen).
	if name.contains('_T_') && g.resolved_name_is_generic_plain(name) {
		return name
	}
	return g.inferred_generic_plain_fn_name_for_call(id, node, name)
}

fn (mut g FlatGen) inferred_generic_plain_fn_name_for_call(id flat.NodeId, node flat.Node, name string) ?string {
	if g.skip_generics { return none }
	if name.len == 0 || name.contains('[') || node.children_count == 0 { return none }
	// A transformed receiver call is an already-resolved qualified concrete
	// function. Do not reinterpret its short method name as an unrelated plain
	// generic (for example `sync.WaitGroup.add` versus a user `add[T]`).
	if name.contains('.') && g.concrete_fn_return_known(name) { return none }
	if g.plain_concrete_fn_name_shadows_generic(name) { return none }
	base := g.generic_plain_fn_base_for_call(id, name) or { return none }
	generic_params := g.tc.fn_generic_params[base] or { return none }
	if generic_params.len == 0 { return none }
	param_types := g.tc.fn_param_type_texts.type_ids(base) or { return none }
	mut inferred := map[u32]u32{}
	// Contextual return types must win over default-typed literal arguments. In
	// `fn values() []Vec2[f64] { return [vec2(1.0, 1.0)] }`, a large combined
	// test program can retain the literal arguments as untyped floats even though
	// the array element has already fixed `T` to `f64`.
	if ret_type := g.tc.fn_ret_type_texts.type_id(base) {
		expected_ret := g.expected_expr_type.source_type_id()
		if codegen_type_text_is_usable_for_generic_inference(expected_ret) {
			infer_codegen_generic_type_args(ret_type, expected_ret, mut inferred)
		}
	}
	g.infer_codegen_generic_call_type_args(node, base, param_types, mut inferred)
	if ret_type := g.tc.fn_ret_type_texts.type_id(base) {
		default_ret := g.call_default_return_type(id).source_type_id()
		if default_ret != 0 { infer_codegen_generic_type_args(ret_type, default_ret, mut inferred) }
	}
	mut args := []u32{cap: generic_params.len}
	for param in generic_params {
		arg := inferred[param] or { return none }
		if codegen_generic_arg_is_unresolved(arg) { return none }
		args << arg
	}
	if args.len == 0 { return none }
	for candidate in g.specialized_generic_plain_fn_candidates(base, args) {
		if candidate in g.tc.fn_param_types || candidate in g.tc.fn_ret_types { return candidate }
	}
	return none
}

fn (g &FlatGen) existing_specialized_generic_plain_fn_name(name string) ?string {
	if g.skip_generics {
		return none
	}
	// Generic declaration bases are present in the signature maps too. Only an
	// actual monomorphized name may bypass call-site inference here.
	if !g.resolved_name_is_generic_plain(name)
		|| (!name.contains('_T_') && !g.tc.specialized_generic_fns[name]) {
		return none
	}
	mut candidates := [name]
	if name.contains('__') {
		candidates << name.replace('__', '.')
	}
	if !name.contains('.') && g.tc.cur_module.len > 0 && g.tc.cur_module !in ['', 'main', 'builtin'] {
		candidates << '${g.tc.cur_module}.${name}'
	}
	for candidate in candidates {
		if candidate in g.tc.fn_ret_types || candidate in g.tc.fn_param_types {
			return candidate
		}
		c_name_candidate := g.cname(candidate)
		if c_name_candidate != candidate
			&& (c_name_candidate in g.tc.fn_ret_types || c_name_candidate in g.tc.fn_param_types) {
			return c_name_candidate
		}
	}
	return none
}

fn (mut g FlatGen) specialized_generic_plain_fn_name_for_explicit_call(id flat.NodeId, fn_node flat.Node, name string) ?string {
	if g.skip_generics {
		return none
	}
	if name.len == 0 || name.contains('[') {
		return none
	}
	if g.plain_concrete_fn_name_shadows_generic(name) {
		return none
	}
	base := g.generic_plain_fn_base_for_call(id, name) or { return none }
	generic_params := g.tc.fn_generic_params[base] or { return none }
	args := g.explicit_generic_call_type_arg_names(fn_node)
	if args.len == 0 || args.len != generic_params.len {
		return none
	}
	for arg in args {
		if codegen_generic_arg_is_unresolved(arg) {
			return none
		}
	}
	for candidate in g.specialized_generic_plain_fn_candidates(base, args) {
		if candidate in g.tc.fn_param_types || candidate in g.tc.fn_ret_types {
			return candidate
		}
	}
	return none
}

fn (g &FlatGen) explicit_generic_call_type_arg_names(fn_node flat.Node) []u32 {
	if fn_node.kind != .index || fn_node.children_count < 2 || fn_node.value == 'range' {
		return []u32{}
	}
	mut args := []u32{}
	for i in 1 .. fn_node.children_count {
		arg := g.generic_call_type_arg_name(g.a.child(&fn_node, i))
		if arg == 0 { return []u32{} }
		args << arg
	}
	return args
}

fn (g &FlatGen) generic_call_type_arg_name(id flat.NodeId) u32 {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return u32(0)
	}
	node := g.a.nodes[int(id)]
	match node.kind {
		.ident {
			return node.source_value_id()
		}
		.selector {
			if node.children_count == 0 {
				return node.source_value_id()
			}
			base_source_id := g.generic_call_type_arg_name(g.a.child(&node, 0))
			if base_source_id == 0 {
				return node.source_value_id()
			}
			return flat.source_type_composition_two(.qualified, base_source_id, node.source_value_id())
		}
		.prefix {
			if node.op == .amp && node.children_count > 0 {
				inner_source_id_2 := g.generic_call_type_arg_name(g.a.child(&node, 0))
				if inner_source_id_2 != 0 {
					return flat.source_type_composition_one(.pointer, inner_source_id_2)
				}
			}
		}
		.index {
			if node.value != 'range' && node.children_count > 0 {
				base_source_id_2 := g.generic_call_type_arg_name(g.a.child(&node, 0))
				if base_source_id_2 == 0 {
					return u32(0)
				}
				mut args := []u32{}
				for i in 1 .. node.children_count {
					arg := g.generic_call_type_arg_name(g.a.child(&node, i))
					if arg == 0 {
						return u32(0)
					}
					args << arg
				}
				return cgen_compact_generic_type_id(base_source_id_2, args)
			}
		}
		else {}
	}

	if node.typ != 0 {
		return node.typ
	}
	return node.source_value_id()
}

fn (g &FlatGen) infer_codegen_generic_call_type_args(node flat.Node, base string, param_texts_ids []u32, mut inferred map[u32]u32) {
	is_variadic := g.codegen_generic_fn_is_variadic(base)
	for i, param_type in param_texts_ids {
		arg_idx := i + 1
		if arg_idx >= int(node.children_count) { break }
		if is_variadic && i == param_texts_ids.len - 1 {
			elem_param := codegen_variadic_elem_param_text(param_type)
			for call_arg_idx in arg_idx .. node.children_count {
				arg_id := g.a.child(&node, call_arg_idx)
				arg_node := g.a.nodes[int(arg_id)]
				if spread_id := g.spread_arg_child(arg_node) {
					arg_type := g.generic_call_arg_type_text(spread_id)
					if arg_type != 0 {
						infer_codegen_generic_type_args(param_type, arg_type, mut inferred)
					}
					continue
				}
				arg_type := g.generic_call_arg_type_text(arg_id)
				if arg_type != 0 {
					infer_codegen_generic_type_args(elem_param, arg_type, mut inferred)
				}
			}
			break
		}
		arg_type := g.generic_call_arg_type_text(g.a.child(&node, arg_idx))
		if arg_type != 0 { infer_codegen_generic_type_args(param_type, arg_type, mut inferred) }
	}
}

fn (g &FlatGen) codegen_generic_fn_is_variadic(base string) bool {
	return (g.tc.fn_variadic[base] or { false })
		|| g.fn_decl_is_variadic(base, base.all_after_last('.'))
}

fn codegen_variadic_elem_param_text(param_type u32) u32 {
	clean := flat.source_type_syntax(param_type).trimmed()
	shape := flat.source_type_shape(clean)
	if shape.has(.variadic) || shape.has(.array_type) {
		return flat.source_type_syntax(flat.source_type_syntax(clean).raw_base()).trimmed()
	}
	return clean
}

// plain_concrete_fn_name_shadows_generic reports whether a concrete function of
// the current module, or a known concrete signature, takes the plain `name`
// before a generic function of that name. The answer depends on the name, the
// module and the signature tables only: the body memo keeps it per module and
// file while the signature table keeps its size.
@[direct_array_access]
fn (g &FlatGen) plain_concrete_fn_name_shadows_generic(name string) bool {
	if name.len == 0 || name.contains('.') {
		return false
	}
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.generic_shadows.len == 0 {
		return g.plain_concrete_fn_name_shadows_generic_uncached(name)
	}
	slot := body_name_slot(name, body_generic_shadow_slots)
	entry := unsafe { &memo.generic_shadows[slot] }
	if entry.generation == memo.name_generation && entry.signatures == g.tc.fn_ret_types.len
		&& entry.name == name {
		return entry.shadows
	}
	shadows := g.plain_concrete_fn_name_shadows_generic_uncached(name)
	memo.generic_shadows[slot] = BodyGenericShadowQuery{
		name:       name
		generation: memo.name_generation
		signatures: g.tc.fn_ret_types.len
		shadows:    shadows
	}
	return shadows
}

// body_name_slot hashes a name into a body memo table of `slots` (a power of two) entries.
@[direct_array_access; inline]
fn body_name_slot(name string, slots int) int {
	mut h := u32(2166136261)
	for i in 0 .. name.len {
		h = (h ^ u32(name[i])) * 16777619
	}
	return int(h & u32(slots - 1))
}

fn (g &FlatGen) plain_concrete_fn_name_shadows_generic_uncached(name string) bool {
	if g.non_generic_fn_decl_exists_in_module(name, g.tc.cur_module) {
		return true
	}
	if name in g.tc.fn_generic_params {
		return false
	}
	qname := g.tc.qualify_fn_name(name)
	if qname != name {
		if qname in g.tc.fn_generic_params {
			return false
		}
		if g.concrete_fn_return_known(qname) {
			return true
		}
	}
	if g.concrete_fn_return_known(name) {
		return true
	}
	return qname != name && g.concrete_fn_return_known(qname)
}

// precompute_non_generic_fn_index builds the lookup consumed by
// non_generic_fn_decl_exists_in_module. It mirrors that scan exactly: module
// starts at 'main' and is only advanced by `.module_decl` nodes (not reset per
// file), so the attribution matches the previous per-call behavior byte for byte.
fn (mut g FlatGen) precompute_non_generic_fn_index() {
	mut cur_module := 'main'
	for node_idx in g.top_level_nodes() {
		node := g.a.nodes[node_idx]
		match node.kind {
			.module_decl {
				cur_module = node.value
			}
			.fn_decl {
				if node.generic_params().len == 0 {
					g.non_generic_fn_names_by_module['${cur_module}\x01${node.value}'] = true
				}
			}
			else {}
		}
	}
}

fn (g &FlatGen) non_generic_fn_decl_exists_in_module(name string, module_name string) bool {
	if name.len == 0 || name.contains('.') {
		return false
	}
	return '${module_name}\x01${name}' in g.non_generic_fn_names_by_module
}

// precompute_generic_fn_key_index builds the lookups consumed by
// generic_plain_fn_base_for_call: every tc.fn_generic_params key indexed by its
// short (post-dot) name and by its c_name spelling, plus its position in the
// map's iteration order so multi-match resolution below replays the original
// full-map scan byte for byte.
fn (mut g FlatGen) precompute_generic_fn_key_index() {
	mut ordinal := 0
	for key, _ in g.tc.fn_generic_params {
		g.generic_fn_keys_by_short[key.all_after_last('.')] << key
		g.generic_fn_keys_by_cname[g.cname(key)] << key
		g.generic_fn_key_ordinal[key] = ordinal
		ordinal++
	}
}

// generic_fn_keys_matching returns the fn_generic_params keys whose short name
// is `short` or whose c_name is `name`, in the params map's iteration order.
fn (g &FlatGen) generic_fn_keys_matching(short string, name string) []string {
	by_short := g.generic_fn_keys_by_short[short] or { []string{} }
	by_cname := g.generic_fn_keys_by_cname[name] or { []string{} }
	if by_cname.len == 0 {
		return by_short
	}
	if by_short.len == 0 {
		return by_cname
	}
	// Merge the two ordinal-sorted bucket lists, dropping keys present in both.
	mut merged := []string{cap: by_short.len + by_cname.len}
	mut i := 0
	mut j := 0
	for i < by_short.len || j < by_cname.len {
		if i >= by_short.len {
			merged << by_cname[j]
			j++
			continue
		}
		if j >= by_cname.len {
			merged << by_short[i]
			i++
			continue
		}
		oi := g.generic_fn_key_ordinal[by_short[i]]
		oj := g.generic_fn_key_ordinal[by_cname[j]]
		if oi == oj {
			merged << by_short[i]
			i++
			j++
		} else if oi < oj {
			merged << by_short[i]
			i++
		} else {
			merged << by_cname[j]
			j++
		}
	}
	return merged
}

fn (g &FlatGen) concrete_fn_return_known(name string) bool {
	if name in g.tc.fn_generic_params {
		return false
	}
	if ret := g.fn_decl_ret_types[name] {
		return ret !is types.Unknown
	}
	ret := g.tc.fn_ret_types[name] or { return false }
	return ret !is types.Unknown
}

fn (g &FlatGen) resolved_name_is_generic_plain(name string) bool {
	if name in g.tc.fn_generic_params {
		return true
	}
	if !name.contains('_T_') {
		return false
	}
	base := name.all_before('_T_')
	return base in g.tc.fn_generic_params || base.replace('__', '.') in g.tc.fn_generic_params
}

fn (g &FlatGen) generic_plain_fn_base_for_call(id flat.NodeId, name string) ?string {
	mut candidates := []string{}
	if resolved := g.resolved_call_name(id) {
		if g.resolved_call_matches_target(resolved, name) {
			candidates << resolved
		}
	}
	if !name.contains('.') && g.tc.cur_module.len > 0 && g.tc.cur_module !in ['', 'main', 'builtin'] {
		candidates << '${g.tc.cur_module}.${name}'
	}
	candidates << name
	if name.contains('__') {
		candidates << name.replace('__', '.')
	}
	normalized := g.normalize_call_key(name)
	candidates << normalized
	short := name.all_after_last('.')
	mut found := ''
	for candidate in candidates {
		if base := g.known_generic_plain_fn_base(candidate) {
			return base
		}
	}
	// `key == short || key.ends_with('.${short}')` is exactly "key's post-dot
	// short name equals short", so the precomputed buckets cover the old
	// full-map scan (see precompute_generic_fn_key_index).
	cur_module_prefix := '${g.tc.cur_module}.'
	for key in g.generic_fn_keys_matching(short, name) {
		if key.starts_with(cur_module_prefix) {
			return key
		}
		if found.len > 0 && found != key {
			return none
		}
		found = key
	}
	if found.len > 0 {
		return found
	}
	return none
}

fn (g &FlatGen) known_generic_plain_fn_base(name string) ?string {
	if name.len == 0 {
		return none
	}
	if name in g.tc.fn_generic_params {
		if !name.contains('.') {
			if module_name := g.tc.fn_type_modules[name] {
				if module_name.len > 0 && module_name !in ['main', 'builtin'] {
					qualified := '${module_name}.${name}'
					if qualified in g.tc.fn_generic_params {
						return qualified
					}
				}
			}
		}
		return name
	}
	if name.starts_with('main.') {
		short := name.all_after_last('.')
		if short in g.tc.fn_generic_params {
			return short
		}
	}
	if name.contains('__') {
		dotted := name.replace('__', '.')
		if dotted in g.tc.fn_generic_params {
			return dotted
		}
	}
	return none
}

fn (g &FlatGen) generic_call_arg_type_text(id flat.NodeId) u32 {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return 0 }
	node := g.a.nodes[int(id)]
	if node.kind == .ident {
		if raw_type_source_id := g.local_storage_raw_type(node.value) {
			if codegen_type_text_is_usable_for_generic_inference(raw_type_source_id) {
				return raw_type_source_id
			}
		}
		typ := g.usable_expr_type(id).source_type_id()
		if codegen_type_text_is_usable_for_generic_inference(typ) { return typ }
	}
	if node.kind == .prefix && node.op == .amp && node.children_count > 0 {
		child := g.a.child_node(&node, 0)
		if child.kind == .ident {
			if raw_type_source_id := g.local_storage_raw_type(child.value) {
				raw_type := flat.source_type_name(raw_type_source_id)

				if codegen_type_text_is_usable_for_generic_inference(raw_type_source_id) {
					return flat.source_type_id('&${raw_type}')
				}
			}
		}
	}
	if node.kind == .call {
		if ret_type := g.generic_call_return_type_text_for_inference(id, node) { return ret_type }
		if ret_type := g.registered_call_return_type_text(node) { return ret_type }
	}
	if codegen_type_text_is_usable_for_generic_inference(node.typ) { return node.typ }
	typ := g.usable_expr_type(id).source_type_id()
	if codegen_type_text_is_usable_for_generic_inference(typ) { return typ }
	return 0
}

fn (g &FlatGen) generic_call_return_type_text_for_inference(id flat.NodeId, node flat.Node) ?u32 {
	if node.kind != .call || node.children_count == 0 { return none }
	target := g.call_target_name(g.a.child(&node, 0))
	base := g.generic_plain_fn_base_for_call(id, target) or { return none }
	params := g.tc.fn_generic_params[base] or { return none }
	if params.len == 0 { return none }
	param_types := g.tc.fn_param_type_texts.type_ids(base) or { return none }
	mut inferred := map[u32]u32{}
	g.infer_codegen_generic_call_type_args(node, base, param_types, mut inferred)
	mut args := []u32{cap: params.len}
	for param in params {
		arg := inferred[param] or { return none }
		if codegen_generic_arg_is_unresolved(arg) { return none }
		args << arg
	}
	ret_type := g.tc.fn_ret_type_texts.type_id(base) or { node.typ }
	if ret_type == 0 { return none }
	ret := substitute_shared_generic_type_id(ret_type, params, args)
	if codegen_type_text_is_usable_for_generic_inference(ret) { return ret }
	return none
}

fn (g &FlatGen) registered_call_return_type_text(node flat.Node) ?u32 {
	if node.kind != .call || node.children_count == 0 { return none }
	if typ := g.specialized_receiver_call_return_type_text(node) { return typ }
	target := g.call_target_name(g.a.child(&node, 0))
	for candidate in [target, g.normalize_call_key(target), g.cname(target)] {
		if ret := g.fn_decl_ret_types[candidate] {
			source_id := ret.source_type_id()
			if codegen_type_text_is_usable_for_generic_inference(source_id) { return source_id }
		}
		if ret := g.tc.fn_ret_types[candidate] {
			source_id := ret.source_type_id()
			if codegen_type_text_is_usable_for_generic_inference(source_id) { return source_id }
		}
	}
	return none
}

fn (g &FlatGen) specialized_receiver_call_return_type_text(node flat.Node) ?u32 {
	target := g.call_target_name(g.a.child(&node, 0))
	if !target.contains('.') {
		return none
	}
	receiver := target.all_before_last('.')
	method := target.all_after_last('.')
	if receiver.len == 0 || method.len == 0 {
		return none
	}
	mod_name := if receiver.contains('.') { receiver.all_before_last('.') } else { '' }
	short_receiver := receiver.all_after_last('.')
	for i := short_receiver.len - 1; i >= 0; i-- {
		if short_receiver[i] != `_` {
			continue
		}
		base_short := short_receiver[..i]
		suffix := short_receiver[i + 1..]
		if base_short.len == 0 || suffix.len == 0 {
			continue
		}
		base := if mod_name.len > 0 { '${mod_name}.${base_short}' } else { base_short }
		arg := codegen_generic_type_arg_from_suffix(suffix)
		if arg.len == 0 {
			continue
		}
		return flat.source_type_id('${base}[${arg}]')
	}
	return none
}

fn codegen_generic_type_arg_from_suffix(suffix string) string {
	clean := trimmed_space(suffix)
	return match clean {
		'string' { 'string' }
		'bool' { 'bool' }
		'int' { 'int' }
		'u8' { 'u8' }
		'u16' { 'u16' }
		'u32' { 'u32' }
		'u64' { 'u64' }
		'i8' { 'i8' }
		'i16' { 'i16' }
		'i32' { 'i32' }
		'i64' { 'i64' }
		'f32' { 'f32' }
		'f64' { 'f64' }
		else { clean.replace('__', '.') }
	}
}

fn codegen_type_text_is_usable_for_generic_inference(typ u32) bool {
	clean := if flat.source_type_shape(typ).has(.padded) {
		flat.source_type_syntax(typ).trimmed()
	} else {
		typ
	}
	if clean == 0 || clean in [flat.source_type_void, flat.source_type_unknown,
		flat.source_type_generic] {
		return false
	}
	return !codegen_generic_arg_is_unresolved(clean)
}

fn (mut g FlatGen) specialized_generic_plain_fn_candidates(base string, args_ids []u32) []string {
	mut suffixes := codegen_generic_type_suffix_variants(args_ids)
	mut bases := []string{}
	bases << base
	if base.contains('.') {
		bases << base.all_after_last('.')
	} else if module_name := g.tc.fn_type_modules[base] {
		if module_name.len > 0 && module_name !in ['main', 'builtin'] {
			bases.insert(0, '${module_name}.${base}')
		}
	} else if g.tc.cur_module.len > 0 && g.tc.cur_module !in ['', 'main', 'builtin'] {
		bases << '${g.tc.cur_module}.${base}'
	}
	mut result := []string{}
	for suffix in suffixes {
		for fn_base in bases {
			if fn_base.len == 0 || suffix.len == 0 {
				continue
			}
			codegen_specialized_receiver_fn_candidates(mut result, fn_base, suffix)
			spec := '${fn_base}_T_${suffix}'
			codegen_push_unique(mut result, spec)
			codegen_push_unique(mut result, g.cname(spec))
		}
	}
	return result
}

fn codegen_specialized_receiver_fn_candidates(mut result []string, fn_base string, suffix string) {
	if !fn_base.contains('.') {
		return
	}
	receiver := fn_base.all_before_last('.')
	method := fn_base.all_after_last('.')
	if receiver.len == 0 || method.len == 0 {
		return
	}
	spec := '${receiver}_${suffix}.${method}'
	codegen_push_unique(mut result, spec)
	codegen_push_unique(mut result, c_name(spec))
	if receiver.contains('.') {
		mod_name := receiver.all_before_last('.')
		short_receiver := receiver.all_after_last('.')
		short_spec := '${short_receiver}_${suffix}.${method}'
		qualified_short_spec := '${mod_name}.${short_receiver}_${suffix}.${method}'
		codegen_push_unique(mut result, short_spec)
		codegen_push_unique(mut result, c_name(short_spec))
		codegen_push_unique(mut result, qualified_short_spec)
		codegen_push_unique(mut result, c_name(qualified_short_spec))
	}
}

fn codegen_generic_type_suffix_variants(args []u32) []string {
	mut suffixes := []string{}
	mut short_raw_parts := []string{cap: args.len}
	mut short_parts := []string{cap: args.len}
	mut full_parts := []string{cap: args.len}
	for arg in args {
		clean := trimmed_space(flat.source_type_name(arg))
		short_raw := generic_receiver_type_arg_short(clean).replace('[]', 'Array_').replace('&', 'ptr_')
		short_raw_parts << short_raw
		short_parts << c_name(short_raw)
		full_parts << c_name(clean.replace('[]', 'Array_').replace('&', 'ptr_'))
	}
	codegen_push_unique(mut suffixes, full_parts.join('__'))
	codegen_push_unique(mut suffixes, short_raw_parts.join('__'))
	codegen_push_unique(mut suffixes, short_parts.join('__'))
	codegen_push_unique(mut suffixes, full_parts.join('_'))
	codegen_push_unique(mut suffixes, short_raw_parts.join('_'))
	codegen_push_unique(mut suffixes, short_parts.join('_'))
	return suffixes
}

fn codegen_push_unique(mut values []string, value string) {
	if value.len > 0 && value !in values {
		values << value
	}
}

fn infer_codegen_generic_type_args(param_type u32, arg_type u32, mut inferred map[u32]u32) {
	param := flat.source_type_syntax(param_type).trimmed()
	arg := flat.source_type_syntax(arg_type).trimmed()
	if param == 0 || arg == 0 || arg in [flat.source_type_unknown, flat.source_type_generic] {
		return
	}
	p_syntax := flat.source_type_syntax(param)
	a_syntax := flat.source_type_syntax(arg)
	if p_syntax.cgen_generic_placeholder() {
		if param !in inferred {
			inferred[param] = arg
		}
		return
	}
	p_shape := flat.source_type_shape(param)
	a_shape := flat.source_type_shape(arg)
	if p_shape.has(.pointer) || p_shape.has(.mutable_type) {
		infer_codegen_generic_type_args(p_syntax.raw_base(), a_syntax.pointer_raw_base(), mut inferred)
		return
	}
	if p_shape.has(.variadic) {
		infer_codegen_generic_type_args(p_syntax.raw_base(), a_syntax.array_chars_base(), mut inferred)
		return
	}
	if p_shape.has(.thread_type) {
		// Mirror the transformer: `thread T` binds from a `thread string` argument.
		if a_shape.has(.thread_type) {
			infer_codegen_generic_type_args(p_syntax.raw_base(), a_syntax.raw_base(), mut inferred)
		}
		return
	}
	if p_shape.has(.array_type) && a_shape.has(.array_type) {
		infer_codegen_generic_type_args(p_syntax.raw_base(), a_syntax.raw_base(), mut inferred)
		return
	}
	if p_shape.has(.channel_type) {
		// Mirror the transformer: `chan T` binds from a `chan string` argument (#30842).
		if a_shape.has(.channel_type) {
			infer_codegen_generic_type_args(p_syntax.raw_base(), a_syntax.raw_base(), mut inferred)
		}
		return
	}
	if (p_shape.has(.option_type) && a_shape.has(.option_type))
		|| (p_shape.has(.result_type) && a_shape.has(.result_type)) {
		infer_codegen_generic_type_args(p_syntax.raw_base(), a_syntax.raw_base(), mut inferred)
		return
	}
	if p_syntax.function_prefix() && a_syntax.function_prefix() {
		p_params, p_ret, p_ok := codegen_fn_type_parts(param)
		a_params, a_ret, a_ok := codegen_fn_type_parts(arg)
		if p_ok && a_ok {
			for i, p_param in p_params {
				if i < a_params.len {
					infer_codegen_generic_type_args(p_param, a_params[i], mut inferred)
				}
			}
			infer_codegen_generic_type_args(p_ret, a_ret, mut inferred)
		}
		return
	}
	if p_shape.has(.map_type) && a_shape.has(.map_type) {
		if p_syntax.bracket_closed() && a_syntax.bracket_closed() {
			infer_codegen_generic_type_args(p_syntax.bracket_raw_inner(), a_syntax.bracket_raw_inner(), mut inferred)
			infer_codegen_generic_type_args(p_syntax.raw_base(), a_syntax.raw_base(), mut inferred)
		}
		return
	}
	if p_syntax.cgen_app_valid() && a_syntax.cgen_app_valid()
		&& flat.source_type_syntax(p_syntax.cgen_app_base()).unqualified() == flat.source_type_syntax(a_syntax.cgen_app_base()).unqualified() {
		for i, p_arg in p_syntax.cgen_app_args() {
			if i < a_syntax.cgen_app_args().len {
				infer_codegen_generic_type_args(p_arg, a_syntax.cgen_app_args()[i], mut inferred)
			}
		}
	}
}

fn codegen_fn_type_parts(typ u32) ([]u32, u32, bool) {
	clean := flat.source_type_syntax(typ).trimmed()
	syntax := flat.source_type_syntax(clean)
	if !syntax.function_prefix() || !syntax.function_closed() {
		return []u32{}, 0, false
	}
	mut params := []u32{}
	// The legacy splitter emits one empty item for an empty parameter list.
	if syntax.cgen_function_params().len != 1 || syntax.cgen_function_params()[0] != 0 {
		for param in syntax.cgen_function_params() {
			params << codegen_fn_param_type_id(param)
		}
	}
	return params, if syntax.function_result() == 0 {
		flat.source_type_void
	} else {
		syntax.function_result()
	}, true
}

fn codegen_matching_paren(s string, start int) int {
	mut depth := 0
	for i in start .. s.len {
		if s[i] == `(` {
			depth++
		} else if s[i] == `)` {
			depth--
			if depth == 0 {
				return i
			}
		}
	}
	return s.len
}

fn codegen_fn_param_type_id(param u32) u32 {
	clean := flat.source_type_syntax(param).trimmed()
	if clean == 0 {
		return 0
	}
	syntax := flat.source_type_syntax(clean)
	if flat.source_type_shape(clean).has(.mutable_type) {
		return flat.source_type_composition_one(.mutable_parameter,
			codegen_fn_param_type_id(syntax.raw_base()))
	}
	if syntax.spaced() {
		return flat.source_type_syntax(syntax.last_space_word()).trimmed()
	}
	return clean
}

fn codegen_generic_placeholder_name(name string) bool {
	return flat.source_type_syntax(flat.source_type_id(name)).cgen_generic_placeholder()
}

// cur_fn_declares_generic_param_name reports whether the current function has
// a generic type parameter spelled `name`, so a declared concrete type with the
// same short spelling is not mistaken for a placeholder.
fn (g &FlatGen) cur_fn_declares_generic_param_name(name string) bool {
	if name == '' || g.cur_fn_name == '' { return false }
	// Keep the entire receiver and module, as the checker's signature table does.
	key := if g.tc.cur_module in ['', 'main', 'builtin'] {
		g.cur_fn_name
	} else {
		'${g.tc.cur_module}.${g.cur_fn_name}'
	}
	params := g.tc.fn_generic_params[key] or { return false }
	return flat.source_type_id(name) in params
}

fn codegen_generic_arg_is_unresolved(arg u32) bool {
	clean := flat.source_type_syntax(arg).trimmed()
	if clean == 0 {
		return true
	}
	syntax := flat.source_type_syntax(clean)
	if syntax.cgen_generic_placeholder() {
		return true
	}
	shape := flat.source_type_shape(clean)
	if shape.has(.pointer) || shape.has(.option_type) || shape.has(.result_type)
		|| shape.has(.mutable_type) || shape.has(.variadic) || shape.has(.array_type) {
		return codegen_generic_arg_is_unresolved(syntax.raw_base())
	}
	if shape.has(.map_type) && syntax.bracket_closed() {
		return codegen_generic_arg_is_unresolved(syntax.bracket_raw_inner())
			|| codegen_generic_arg_is_unresolved(syntax.raw_base())
	}
	if syntax.cgen_app_valid() {
		for nested in syntax.cgen_app_args() {
			if codegen_generic_arg_is_unresolved(nested) {
				return true
			}
		}
	}
	return false
}

// static_call_base_type_name returns the struct or enum an ident call base names
// (`Type.make()`), as spelled or qualified with the current module.
fn (g &FlatGen) static_call_base_type_name(base &flat.Node) ?string {
	if base.kind != .ident || g.ident_names_local(base.value) {
		// A local binding hides a same-named type (`mut array := []string{}`),
		// so `array.is_slice_view()` is a method call, not a static call.
		return none
	}
	if flat.source_type_id(base.value) in g.tc.structs || flat.source_type_id(base.value) in g.tc.enum_names {
		return base.value
	}
	qualified_qname_id := g.tc.qualify_type_name(flat.source_type_id(base.value))
	qname := flat.source_type_name(qualified_qname_id)
	if qualified_qname_id in g.tc.structs || qualified_qname_id in g.tc.enum_names {
		return qname
	}
	return none
}

// local_fn_value_callee reports whether a call's callee is a parameter or a local
// holding a fn value. It shadows any function of the same name, so the call must not
// take facts like a `mut` first parameter from that function (`if call := cb.f {
// call(args) }` with an imported `call(mut vm VM, ...)`).
fn (g &FlatGen) local_fn_value_callee(callee_id flat.NodeId) bool {
	if int(callee_id) < 0 {
		return false
	}
	node := g.a.nodes[int(callee_id)]
	if node.kind != .ident {
		return false
	}
	if typ := g.cur_param_types[node.value] {
		if _ := fn_type_from(typ) {
			return true
		}
		return false
	}
	if typ := g.current_param_type(node.value) {
		if _ := fn_type_from(typ) {
			return true
		}
		return false
	}
	if local := g.tc.cur_scope.lookup_before_id(node.name_id(), g.tc.file_scope) {
		if _ := fn_type_from(local) {
			return true
		}
	}
	return false
}

fn (g &FlatGen) fn_value_call_param_types(callee_id flat.NodeId) ?[]types.Type {
	if int(callee_id) < 0 {
		return none
	}
	node := g.a.node(callee_id)
	if node.kind == .ident {
		if typ := g.cur_param_types[node.value] {
			if ft := fn_type_from(typ) {
				return fn_type_effective_params(ft)
			}
		}
		// local_ident_type, then a global only when no parameter or body local has
		// the name; each lookup runs once.
		if typ := g.current_param_type(node.value) {
			if ft := fn_type_from(typ) {
				return fn_type_effective_params(ft)
			}
		} else if local := g.tc.cur_scope.lookup_before_id(node.name_id(), g.tc.file_scope) {
			if local !is types.Void {
				if ft := fn_type_from(local) {
					return fn_type_effective_params(ft)
				}
			}
		} else if typ := g.global_type_for_ident(node.value) {
			if ft := fn_type_from(typ) {
				return fn_type_effective_params(ft)
			}
		}
	}
	if node.typ != 0 {
		if ft := fn_type_from(g.parse_node_type(node)) {
			return fn_type_effective_params(ft)
		}
	}
	if node.kind != .ident {
		if ft := fn_type_from(g.body_resolve_type(callee_id)) {
			return fn_type_effective_params(ft)
		}
	}
	return none
}

fn (mut g FlatGen) guarded_anon_self_call(node flat.Node) ?GuardedAnonSelfCall {
	if !g.cur_fn_name.starts_with('__anon_fn_') || node.kind != .call || node.children_count == 0 {
		return none
	}
	callee_id := g.a.child(&node, 0)
	if int(callee_id) < 0 {
		return none
	}
	callee_node := g.a.nodes[int(callee_id)]
	if callee_node.kind != .ident || callee_node.value.len == 0
		|| callee_node.value.starts_with('__anon_fn_') {
		return none
	}
	capture_name := '${g.cur_fn_name}_${callee_node.value}'
	qcapture_name := qualify_name_in_module(g.tc.cur_module, capture_name)
	if capture_name !in g.global_types && qcapture_name !in g.global_types {
		return none
	}
	callee_type := g.local_ident_type(callee_node.value) or {
		if callee_node.typ != 0 {
			g.parse_node_type(&callee_node)
		} else {
			g.tc.resolve_type(callee_id)
		}
	}
	fn_type := fn_type_from(callee_type) or { return none }
	if fn_type.return_type !is types.Void {
		return none
	}
	mut callee_ct := g.local_storage_c_type(callee_node.value) or { '' }
	if callee_ct.len == 0 {
		callee_ct = g.tc.c_type(types.Type(fn_type))
	}
	if callee_ct.starts_with('fn_ptr:') {
		callee_ct = g.resolve_fn_ptr_type(callee_ct)
	}
	return GuardedAnonSelfCall{
		callee:    g.cname(callee_node.value)
		callee_ct: callee_ct
	}
}

fn (mut g FlatGen) gen_guarded_anon_self_call_stmt(node flat.Node) bool {
	guard := g.guarded_anon_self_call(node) or { return false }
	current_cname := g.fn_c_name_in_module(g.tc.cur_module, g.cur_fn_name)
	current := if guard.callee_ct.len > 0 {
		'(${guard.callee_ct})${current_cname}'
	} else {
		current_cname
	}
	g.write('if (${guard.callee} != ${current}) { ')
	g.write(guard.callee)
	g.write('(')
	g.gen_call_args(guard.callee, node, 1)
	g.writeln('); }')
	return true
}

fn (g &FlatGen) resolved_selector_module_arg_start(resolved string, node &flat.Node) ?int {
	if !resolved.contains('.') || node.children_count < 2 {
		return none
	}
	callee := g.a.child_node(node, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return none
	}
	base := g.a.child_node(callee, 0)
	first_arg := g.a.child_node(node, 1)
	if base.kind != .ident || !g.selector_module_base_arg_matches(first_arg, base.value) {
		return none
	}
	resolved_base := resolved.all_before_last('.')
	if resolved_base != base.value && !resolved_base.ends_with('.${base.value}') {
		return none
	}
	params := g.tc.fn_param_types[resolved] or { return none }
	if g.module_call_arg_count_matches(resolved, params, int(node.children_count) - 2) {
		return 2
	}
	return none
}

fn (g &FlatGen) selector_module_base_arg_matches(arg flat.Node, base string) bool {
	if arg.kind == .ident {
		return arg.value == base
	}
	if arg.kind == .prefix && arg.op == .amp && arg.children_count > 0 {
		child := g.a.child_node(&arg, 0)
		return child.kind == .ident && child.value == base
	}
	return false
}

fn (g &FlatGen) selector_call_can_emit_direct(resolved string, node &flat.Node) bool {
	if resolved.len == 0 || node.children_count == 0 {
		return false
	}
	fn_node := g.a.child_node(node, 0)
	if fn_node.kind != .selector {
		return false
	}
	params := g.tc.fn_param_types[resolved] or {
		if resolved in g.tc.fn_ret_types {
			return node.children_count == 1
		}
		return false
	}
	return params.len == node.children_count - 1
}

fn (g &FlatGen) resolved_receiver_method_for_call(resolved string, node flat.Node, method string) ?string {
	if resolved.len == 0 || method.len == 0
		|| !(resolved.ends_with('.${method}') || resolved.ends_with('.@${method}')) {
		return none
	}
	params := g.tc.fn_param_types[resolved] or { return none }
	if params.len != node.children_count {
		return none
	}
	if params.len > 0 && node.children_count > 0 {
		callee := g.a.child_node(&node, 0)
		if callee.kind == .selector && callee.children_count > 0 {
			base_id := g.a.child(callee, 0)
			base_type := g.receiver_base_type(base_id)
			base_name := flat.source_type_name(g.type_lookup_name(types.unwrap_pointer(base_type)))
			expected_name := flat.source_type_name(g.embedded_receiver_expected_name(params[0]))
			if base_name.len > 0 && expected_name.len > 0 && base_name != expected_name {
				if g.tc.c_backed_alias_method_name(resolved)
					&& base_name == flat.source_type_name(g.type_lookup_name(params[0])) {
					// C-backed alias methods retain their declared owner, while the
					// receiver storage can already use the underlying C struct.
				} else if _ := g.embedded_receiver_path_for_expected(base_type, params[0]) {
				} else {
					return none
				}
			}
		}
	}
	return resolved
}

fn (g &FlatGen) selector_module_call_name(id flat.NodeId, fn_node flat.Node, node flat.Node) ?string {
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return none
	}
	base := g.a.child_node(&fn_node, 0)
	if base.kind != .ident {
		return none
	}
	if g.selector_base_is_local_value(base.value) {
		resolved := g.resolved_call_name(id) or { return none }
		source_name := if source_file := g.a.source_files[fn_node.pos.id] {
			source_file.name
		} else {
			g.cur_fn_source_file
		}
		lexical_module := g.import_alias_module_for_file(base.value, source_name) or { return none }
		lexical_call := '${lexical_module}.${fn_node.value}'
		if resolved != lexical_call && resolved.replace('__', '.') != lexical_call {
			return none
		}
	}
	source_name := if source_file := g.a.source_files[fn_node.pos.id] {
		source_file.name
	} else {
		g.cur_fn_source_file
	}
	if lexical_module := g.import_alias_module_for_file(base.value, source_name) {
		// The selector's own source file is authoritative for compiler-cloned
		// default expressions. Their copied base can acquire the type of a caller
		// local with the same name as the import. A concrete resolved method name
		// still wins for a genuine local shadow in the original source.
		call_name := '${lexical_module}.${fn_node.value}'
		resolved_call := g.resolved_call_name(id) or { '' }
		resolved_is_lexical_module_call := resolved_call == call_name
			|| resolved_call.replace('__', '.') == call_name
		if resolved_call.len == 0 || resolved_is_lexical_module_call {
			arg_start := g.selector_module_call_arg_start(fn_node, node)
			params := g.tc.fn_param_types[call_name] or {
				if call_name in g.tc.fn_ret_types && node.children_count == arg_start {
					return call_name
				}
				return none
			}
			if g.module_call_arg_count_matches(call_name, params, node.children_count - arg_start) {
				return call_name
			}
		}
	}
	if g.selector_base_is_local_value(base.value) {
		return none
	}
	mod_name := g.selector_base_module_for_member(base.value, fn_node.value, &fn_node) or {
		if base.value == g.tc.cur_module {
			base.value
		} else {
			''
		}
	}
	if mod_name.len == 0 {
		return none
	}
	call_name := '${mod_name}.${fn_node.value}'
	if g.selector_base_is_local_value(base.value) {
		resolved := g.resolved_call_name(id) or { return none }
		if resolved != call_name && resolved.replace('__', '.') != call_name {
			return none
		}
	}
	arg_start := g.selector_module_call_arg_start(fn_node, node)
	params := g.tc.fn_param_types[call_name] or {
		if call_name in g.tc.fn_ret_types && node.children_count == arg_start {
			return call_name
		}
		return none
	}
	if g.module_call_arg_count_matches(call_name, params, node.children_count - arg_start) {
		return call_name
	}
	return none
}

fn (g &FlatGen) module_call_arg_count_matches(fn_name string, params []types.Type, supplied int) bool {
	if params.len == supplied {
		return true
	}
	if !(g.tc.fn_variadic[fn_name] or { false }) && !(g.tc.c_variadic_fns[fn_name] or { false }) {
		return false
	}
	if params.len == 0 {
		return supplied == 0
	}
	min_args := if params[params.len - 1] is types.Array { params.len - 1 } else { params.len }
	return supplied >= min_args
}

fn (g &FlatGen) selector_module_call_arg_start(fn_node flat.Node, node flat.Node) int {
	if fn_node.kind == .selector && fn_node.children_count > 0 && node.children_count > 1 {
		base := g.a.child_node(&fn_node, 0)
		first_arg := g.a.child_node(&node, 1)
		if base.kind == .ident && g.selector_module_base_arg_matches(first_arg, base.value) {
			return 2
		}
	}
	return 1
}

fn (g &FlatGen) target_module_call_name(target string, node flat.Node) ?string {
	if !target.contains('.') {
		return none
	}
	if node.children_count > 0 {
		fn_node := g.a.child_node(&node, 0)
		if fn_node.kind == .selector && fn_node.children_count > 0 {
			original_base := g.a.child_node(fn_node, 0)
			if original_base.kind == .ident && g.selector_base_is_value(original_base.value) {
				// A local value can have the last name of the own module.
				if g.selector_base_is_local_value(original_base.value) { return none }
				source_file := g.a.source_files[fn_node.pos.id] or { return none }
				lexical_module := g.tc.file_imports[source_file.name + '\n' + original_base.value] or {
					return none
				}
				if target != '${lexical_module}.${fn_node.value}' {
					return none
				}
			}
		}
	}
	base := c_owner_name_view(target)
	method := c_short_name_view(target)
	if base.len == 0 || method.len == 0 {
		return none
	}
	arg_start := g.target_module_call_arg_start(target, node)
	// A transformed module selector carries its namespace ident as a synthetic
	// first argument. That syntactic marker remains authoritative when a global
	// constant happens to share the module alias; the argument is discarded below.
	if arg_start != 2 {
		if typ := g.tc.cur_scope.lookup_id(flat.source_type_id(base)) {
			if typ !is types.Void {
				return none
			}
		}
	}
	static_name := target
	if params := g.tc.fn_param_types[static_name] {
		if g.module_call_arg_count_matches(static_name, params, node.children_count - arg_start) {
			return static_name
		}
	} else if static_name in g.tc.fn_ret_types {
		if node.children_count == arg_start {
			return static_name
		}
		return none
	} else if static_name in g.tc.fn_generic_params {
		return none
	}
	mod_name := g.selector_base_module_for_member(base, method, &node) or {
		if base == g.tc.cur_module {
			base
		} else {
			''
		}
	}
	if mod_name.len == 0 {
		return none
	}
	call_name := '${mod_name}.${method}'
	params := g.tc.fn_param_types[call_name] or {
		if call_name in g.tc.fn_ret_types && node.children_count == arg_start {
			return call_name
		}
		return none
	}
	if g.module_call_arg_count_matches(call_name, params, node.children_count - arg_start) {
		return call_name
	}
	return none
}

fn (g &FlatGen) target_module_call_arg_start(target string, node flat.Node) int {
	if !target.contains('.') || node.children_count <= 1 {
		return 1
	}
	first_arg := g.a.child_node(&node, 1)
	if first_arg.kind != .ident {
		return 1
	}
	base := c_owner_name_view(target)
	if first_arg.value == base || (base.len > first_arg.value.len
		&& base.ends_with(first_arg.value) && base[base.len - first_arg.value.len - 1] == `.`) {
		return 2
	}
	// Constant resolution can qualify the synthetic module-base argument when the
	// imported module exports a same-named constant (`flags` -> `flags.flags`). It
	// is still the namespace marker inserted while lowering the selector.
	short_base := c_short_name_view(base)
	if first_arg.value.len == base.len + 1 + short_base.len
		&& first_arg.value.starts_with(base) && first_arg.value[base.len] == `.`
		&& first_arg.value.ends_with(short_base) {
		return 2
	}
	return 1
}

fn (mut g FlatGen) isreftype_call(node flat.Node) bool {
	if node.children_count != 2 {
		return false
	}
	arg_id := g.a.child(&node, 1)
	arg := g.a.nodes[int(arg_id)]
	mut typ := cgen_void_type
	if arg.kind == .sizeof_expr {
		typ = g.tc.parse_type(arg.source_value_id())
	} else if arg.kind == .ident && g.isreftype_ident_is_type_name(arg.value_text()) {
		typ = g.tc.parse_type(arg.source_value_id())
	} else {
		typ = g.usable_expr_type(arg_id)
	}
	mut seen := map[u32]bool{}
	return g.type_is_reftype(typ, mut seen)
}

fn (g &FlatGen) isreftype_ident_is_type_name(name string) bool {
	if name.len == 0 {
		return false
	}
	qualified_qname_id := g.tc.qualify_type_name(flat.source_type_id(name))
	return types.is_builtin_type_name(name) || flat.source_type_id(name) in g.tc.structs
		|| qualified_qname_id in g.tc.structs || g.tc.sum_types.contains(flat.source_type_id(name)) || g.tc.sum_types.contains(qualified_qname_id)
		|| flat.source_type_id(name) in g.tc.interface_names || qualified_qname_id in g.tc.interface_names
		|| g.tc.type_aliases.contains(flat.source_type_id(name)) || g.tc.type_aliases.contains(qualified_qname_id)
		|| (name[0] >= `A` && name[0] <= `Z`)
}

fn (g &FlatGen) type_is_reftype(typ &types.Type, mut seen map[u32]bool) bool {
	if typ is types.Alias {
		return g.type_is_reftype(typ.base_type, mut seen)
	}
	if typ is types.Pointer || typ is types.Array || typ is types.Map || typ is types.String
		|| typ is types.Channel || typ is types.FnType || typ is types.Interface {
		return true
	}
	if typ is types.OptionType {
		return g.type_is_reftype(typ.base_type, mut seen)
	}
	if typ is types.ResultType {
		return g.type_is_reftype(typ.base_type, mut seen)
	}
	if typ is types.ArrayFixed {
		return g.type_is_reftype(typ.elem_type, mut seen)
	}
	if typ is types.SumType {
		for variant_source_id in g.tc.sum_types.type_ids(typ.source_type_id()) or { []u32{} } {
			if g.type_is_reftype(g.tc.parse_type(variant_source_id), mut seen) {
				return true
			}
		}
		return false
	}
	if typ is types.Struct {
		if typ.source_type_id() in seen {
			return false
		}
		seen[typ.source_type_id()] = true
		fields := g.tc.structs[typ.source_type_id()] or {
			g.tc.structs[flat.source_type_syntax(typ.source_type_id()).unqualified()] or { []types.StructField{} }
		}
		for field in fields {
			if g.type_is_reftype(field.typ, mut seen) {
				return true
			}
		}
	}
	return false
}

// gen_mut_param_value_call_arg emits a `mut` parameter that a call passes by
// value. In V a `mut` parameter read by value is one dereference deep: the value
// is `*name`, not the address of its parameter slot. The plain expression path
// handles this through the expected type, but a call whose parameter types are
// not registered (notably a `C.` function) has no expected type, so the argument
// would otherwise be emitted as the slot itself and the callee would read an
// unrelated value. `expected` is the callee's parameter type, or `void` when it
// is unknown. Returns false when the argument is not such a case.
fn (mut g FlatGen) gen_mut_param_value_call_arg(arg_id flat.NodeId, arg_node flat.Node, expected types.Type) bool {
	if arg_node.kind != .ident || arg_node.is_mut || !g.current_param_is_mut(arg_node.value) {
		return false
	}
	if g.current_mut_param_binding_is_shadowed(arg_node.value) {
		return false
	}
	// Only a mutable parameter whose own value is a pointer is one dereference deep:
	// passing it by value means passing `*name`. For every other mutable parameter the
	// C variable already holds the address of the caller's storage, so a callee that
	// asks for a pointer wants the slot itself, not `*name`.
	param_type := g.current_param_type(arg_node.value) or { return false }
	if param_type is types.Pointer {
		if !c_type_is_pointer_like(param_type.base_type) {
			return false
		}
	} else {
		return false
	}
	// A callee that asks for the slot's own type takes the parameter by implicit
	// reference (e.g. `h.clear()` with `fn (mut h Handle) clear()` and
	// `type Handle = voidptr`), so the slot must be forwarded unchanged.
	if expected !is types.Void && g.tc.c_type(expected) == g.tc.c_type(param_type) {
		return false
	}
	g.write('*')
	if g.current_param_is_mut_pointer(arg_node.value) {
		g.gen_mut_pointer_slot_expr(arg_id)
	} else {
		g.gen_expr(arg_id)
	}
	return true
}

// gen_call_args emits call args output for c.
fn (mut g FlatGen) gen_call_args(fn_name string, node &flat.Node, start int) {
	callee_name := if node.children_count > 0 {
		g.call_target_name(g.a.child(node, 0))
	} else {
		''
	}
	callee_fn_value_params := if start == 1 && node.children_count > 0
		&& !fn_name.starts_with('C.') && !callee_name.starts_with('C.')
		&& !g.call_callee_is_module_selector(node) {
		g.fn_value_call_param_types(g.a.child(node, 0))
	} else {
		none
	}
	g.gen_call_args_for_callee(fn_name, node, start, callee_name, callee_fn_value_params)
}

// The caller retains the callee lookup across call lowering; the AST and lexical scope
// are unchanged until argument emission starts.
fn (mut g FlatGen) gen_call_args_for_callee(fn_name string, node &flat.Node, start int, callee_name string, callee_fn_value_params ?[]types.Type) {
	is_c_call := fn_name.starts_with('C.') || callee_name.starts_with('C.')
	mut param_types := g.param_types_for(fn_name, fn_name.all_after_last('.'))
	callee_is_module_selector := g.call_callee_is_module_selector(node)
	mut uses_fn_value_param_types := false
	if !is_c_call && !callee_is_module_selector && start == 1 && node.children_count > 0 {
		if fn_value_params := callee_fn_value_params {
			// Argument emission only reads the retained function signature.
			unsafe { param_types = fn_value_params }
			uses_fn_value_param_types = true
		}
	}
	// Retry with the bare method name only when the qualified name is genuinely unresolved —
	// not when it is a known function that simply takes no parameters. The short-name index
	// matches any same-named function, so retrying a real 0-param fn (e.g. a static method
	// `Type.build()`) would adopt an unrelated `build`'s parameters and append phantom args.
	if !is_c_call && !uses_fn_value_param_types && param_types.len == 0 && fn_name.contains('.')
		&& fn_name !in g.tc.fn_param_types && g.cname(fn_name) !in g.tc.fn_param_types {
		param_types = g.param_types_for(fn_name.all_after_last('.'), fn_name.all_after_last('.'))
	}
	// Nonoptional signatures never consume the optional parameter ABI choice.
	concrete_optional_args := params_have_optional_result(param_types)
		&& (g.call_uses_concrete_optional_params(fn_name)
			|| g.call_uses_concrete_optional_params(g.direct_call_name(fn_name))
			|| g.call_uses_concrete_optional_params(callee_name)
			|| g.call_uses_concrete_optional_params(g.direct_call_name(callee_name))
			|| (node.children_count > 0
				&& g.call_callee_uses_specialized_generic_abi(g.a.child(node, 0))))
	c_variadic_prefix := if is_c_call {
		g.c_fn_abi_variadic_prefix(fn_name, callee_name, param_types)
	} else {
		-1
	}
	is_c_variadic_fn := c_variadic_prefix >= 0
	is_variadic_fn := !is_c_variadic_fn && ((g.tc.fn_variadic[fn_name] or { false })
		|| g.fn_decl_is_variadic(fn_name, callee_name))
	is_untyped_variadic_fn := is_variadic_fn && param_types.len > 0
		&& variadic_array_is_native(param_types[param_types.len - 1])
	is_native_variadic_fn := is_c_variadic_fn || is_untyped_variadic_fn
	variadic_idx := if is_variadic_fn && !is_untyped_variadic_fn && param_types.len > 0
		&& param_types[param_types.len - 1] is types.Array {
		param_types.len - 1
	} else {
		-1
	}
	typed_param_count := if is_c_variadic_fn {
		c_variadic_prefix
	} else if is_native_variadic_fn && param_types.len > 0
		&& param_types[param_types.len - 1] is types.Array {
		param_types.len - 1
	} else {
		param_types.len
	}
	num_args := node.children_count - start
	is_variadic := variadic_idx >= 0 && num_args > param_types.len
	for i in start .. node.children_count {
		arg_idx := i - start
		arg_id := g.a.child(node, i)
		arg_node := g.a.nodes[int(arg_id)]
		if (param_types.len > 0 || uses_fn_value_param_types) && !is_native_variadic_fn
			&& variadic_idx < 0 && arg_idx >= typed_param_count {
			continue
		}
		if i > start {
			g.write(', ')
		}
		if !arg_node.is_mut && arg_node.kind == .ident {
			if arg_idx >= param_types.len {
				if g.gen_mut_param_value_call_arg(arg_id, arg_node, types.void_) {
					continue
				}
			} else if c_type_is_pointer_like(param_types[arg_idx])
				&& g.gen_mut_param_value_call_arg(arg_id, arg_node, param_types[arg_idx]) {
				continue
			}
		}
		if !is_c_call && arg_idx < typed_param_count
			&& g.gen_indirect_value_argument(arg_id, param_types[arg_idx]) {
			continue
		}
		if arg_node.kind == .field_init && variadic_idx >= 0 && arg_idx == variadic_idx {
			variadic_type := param_types[variadic_idx]
			if variadic_type is types.Array {
				if variadic_type.elem_type is types.Struct {
					c_elem := g.tc.c_type(variadic_type.elem_type)
					g.write('new_array_from_c_array(1, 1, sizeof(${c_elem}), ${g.cpp_copy_source_prefix()}(${c_elem}[]){')
					g.gen_params_struct_arg(variadic_type.elem_type, node, i)
					g.write('}${g.cpp_copy_source_suffix()})')
					break
				}
			}
		}
		arg_expected_is_voidptr := arg_idx >= 0 && arg_idx < typed_param_count
			&& type_is_void_pointer(param_types[arg_idx])
		is_storage_pointer_arg := g.call_arg_is_storage_pointer_arg(arg_idx, fn_name, callee_name, '')
		if is_storage_pointer_arg && g.gen_generated_storage_pointer_arg(arg_idx, arg_id, arg_node) {
			continue
		}
		if arg_expected_is_voidptr && !is_storage_pointer_arg && arg_node.kind == .ident
			&& g.node_is_fn_value_for_voidptr(arg_id, arg_node) {
			g.gen_expr(arg_id)
			continue
		}
		if !is_c_call && arg_idx < typed_param_count
			&& g.gen_callback_fn_value_for_expected_type(arg_id, param_types[arg_idx]) {
			continue
		}
		if arg_node.kind == .field_init {
			// `@[params]` struct argument: trailing `key: value` args form a struct literal
			ptyp := if arg_idx < typed_param_count {
				param_types[arg_idx]
			} else {
				cgen_void_type
			}
			g.gen_params_struct_arg(ptyp, node, i)
			break
		}
		if arg_node.kind == .array_literal && arg_idx in [0, 1]
			&& g.gen_array_equality_literal_arg([fn_name, callee_name], arg_idx, arg_id, arg_node) {
			continue
		}
		if !is_c_call && arg_idx == 0 && start == 1 && arg_node.kind == .ident
			&& (g.mut_receiver_arg_wants_addr(fn_name, arg_id)
				|| (!callee_is_module_selector && g.mut_receiver_arg_wants_addr(callee_name, arg_id))) {
			param_type := g.current_param_type(arg_node.value) or { types.empty_type }
			if g.local_storage_is_shared(arg_node.value) {
				g.write('&')
				g.gen_expr(arg_id)
			} else if g.local_storage_is_pointer(arg_node.value) || param_type is types.Pointer
				|| g.usable_expr_type(arg_id) is types.Pointer {
				g.write(g.local_cname(arg_node.value))
			} else {
				g.write('&')
				g.gen_expr(arg_id)
			}
			continue
		}
		if arg_idx < typed_param_count {
			arg_param_is_shared :=
				g.fn_param_is_shared_for_call(arg_idx, fn_name, callee_name, '', '')
			if arg_param_is_shared
				&& (g.gen_shared_local_receiver_arg(arg_id) || g.gen_shared_storage_expr(arg_id)) {
				continue
			}
		}
		if arg_idx == 0 && fn_name in ['array_push', 'array__push'] {
			if target := g.shared_array_payload_lvalue(arg_id) {
				g.write('&${target}')
				continue
			}
			arg_expr := g.expr_to_string(arg_id).trim_space()
			if arg_expr.ends_with('->val') {
				if arg_expr.starts_with('&') {
					g.write(arg_expr)
					continue
				}
				g.write('&${arg_expr}')
				continue
			}
		}
		if arg_idx == 0 && fn_name in ['array_get', 'array__get'] {
			arg_expr := g.expr_to_string(arg_id).trim_space()
			if storage_expr := shared_storage_from_payload_value_expr(arg_expr) {
				g.write('${storage_expr}->val')
				continue
			}
		}
		if arg_idx == 1 && fn_name in ['array_push', 'array__push']
			&& g.gen_shared_array_push_arg(node.value, g.a.child(node, start), arg_id) {
			continue
		}
		if arg_idx == 0 && call_name_is_isnil(fn_name, callee_name)
			&& g.gen_isnil_fn_value_arg(arg_id, arg_node) {
			continue
		}
		if arg_expected_is_voidptr && !is_storage_pointer_arg
			&& g.gen_voidptr_fn_value_arg(arg_id, arg_node) {
			continue
		}
		if arg_node.kind == .sizeof_expr {
			g.gen_expr(arg_id)
			continue
		}
		if g.gen_ierror_str_arg(fn_name, callee_name, arg_idx, arg_id) {
			continue
		}
		if arg_idx < typed_param_count && param_types[arg_idx] !is types.Pointer
			&& g.gen_addressed_byvalue_arg(arg_node, param_types[arg_idx]) {
			continue
		}
		if is_c_call {
			// Use C-ABI temporaries before the general fixed-array decay path.
			if sub := g.cabi_int_out_args[arg_id] {
				g.write(sub)
				continue
			}
		}
		if arg_idx < typed_param_count
			&& g.gen_fixed_array_pointer_lvalue_arg(arg_id, param_types[arg_idx]) {
			continue
		}
		if g.gen_new_array_fixed_data_arg(node, start, arg_idx, arg_id, fn_name, callee_name) {
			continue
		}
		if is_c_call && arg_idx < typed_param_count {
			if fixed := array_fixed_type(param_types[arg_idx]) {
				if _ := array_fixed_type(g.body_resolve_type(arg_id)) {
					if g.gen_cabi_fixed_array_data_arg(arg_id, fixed, callee_name) {
						continue
					}
				}
			}
		}
		if fixed := array_fixed_type(g.body_resolve_type(arg_id)) {
			g.gen_fixed_array_data_arg(arg_id, fixed)
			continue
		}
		if arg_idx < typed_param_count {
			if fixed := array_fixed_type(param_types[arg_idx]) {
				g.gen_fixed_array_data_arg(arg_id, fixed)
				continue
			}
		}
		if arg_idx < typed_param_count
			&& g.gen_pointer_arg_from_array_literal(arg_node, param_types[arg_idx]) {
			continue
		}
		if arg_idx < typed_param_count && g.gen_mut_sum_lvalue_arg(arg_id, param_types[arg_idx]) {
			continue
		}
		if arg_idx < typed_param_count
			&& g.gen_lowered_mut_value_storage_arg(arg_id, arg_node, param_types[arg_idx]) {
			continue
		}
		// C output-pointer casts already point at caller storage; only V mut
		// parameters need a temporary pointer slot for a pointer-valued cast.
		if !is_c_call && arg_idx < typed_param_count
			&& g.gen_mut_pointer_slot_arg(arg_id, arg_node, param_types[arg_idx]) {
			continue
		}
		cb_param := if arg_idx >= 0 && arg_idx < typed_param_count {
			param_types[arg_idx]
		} else {
			cgen_void_type
		}
		if is_c_call && g.gen_special_c_callback_arg(fn_name, arg_idx, arg_id, cb_param) {
			continue
		}
		if is_c_call && g.gen_c_callback_closure_abi_adapter(arg_id, cb_param, true) {
			continue
		}
		if is_c_call {
			// A V function passed as a C callback whose C-ABI parameter/return widths
			// differ from V's (notably C `int` vs V's i64 for platform `int`) needs an
			// ABI thunk, not a bare function-pointer cast: casting the pointer does not
			// convert the arguments the C library passes. Emit the adapter when one is
			// required; otherwise fall through to the plain C-ABI cast below. Direct C
			// functions already have their exact ABI in the included header, including
			// qualifiers that cannot be expressed by their `fn C.` declarations.
			if arg_idx >= 0 && arg_idx < typed_param_count {
				if _ := fn_type_from(param_types[arg_idx]) {
					if !g.is_c_extern_fn_name_arg(arg_id) {
						if thunk := g.c_call_callback_abi_thunk(arg_id, param_types[arg_idx]) {
							// Retained ABI qualifiers give the thunk its typed C signature.
							// Otherwise the header may add qualifiers absent from `fn C.`;
							// preserve the existing conversion through void* for that case.
							if _ := g.tc.c_abi_fn_ptr_type_for_type_text(param_types[arg_idx].source_type_id()) {
								g.write(thunk)
							} else {
								g.write('(void*)${thunk}')
							}
							continue
						}
					}
				}
			}
			if g.gen_c_va_list_macro_arg_direct(arg_idx, arg_id, fn_name, callee_name, '', '') {
				continue
			}
			if arg_idx < typed_param_count
				&& g.gen_c_alias_pointer_voidptr_arg(arg_node, param_types[arg_idx]) {
				continue
			}
			if arg_node.kind == .prefix && arg_node.op == .amp && arg_node.children_count > 0 {
				inner := g.a.child_node(&arg_node, 0)
				if inner.kind == .int_literal && inner.value in ['', '0'] {
					g.write('0')
					continue
				}
			}
			if g.c_char_literal_arg(arg_id) {
				if arg_idx < typed_param_count {
					g.gen_expr_with_expected_type(arg_id, param_types[arg_idx])
				} else {
					old_expected := g.expected_expr_type
					g.expected_expr_type = cgen_void_type
					g.gen_expr(arg_id)
					g.expected_expr_type = old_expected
				}
			} else if arg_idx < typed_param_count
				&& g.voidptr_value_arg_needs_address(arg_id, arg_node, g.usable_expr_type(arg_id), param_types[arg_idx], true) {
				g.write('&')
				g.gen_expr(arg_id)
			} else if cabi := g.c_call_arg_cabi_cast(arg_idx, typed_param_count, param_types, arg_id, is_native_variadic_fn) {
				// Lower the argument to the C ABI: platform `int` stays C `int` (value
				// and callback-pointer args, plus `%d`-style value varargs), matching the
				// extern signature.
				g.write('(${cabi})(')
				g.gen_expr(arg_id)
				g.write(')')
			} else if arg_idx < typed_param_count
				&& g.gen_local_fn_value_address_arg(arg_node, param_types[arg_idx]) {
				// handled
			} else if arg_idx < typed_param_count && g.arg_takes_address(arg_node) {
				// `&f` of a function value keeps its `&` only where a pointer to a
				// pointer is expected (`&voidptr`, C's `void **`).
				old_expected := g.expected_expr_type
				g.expected_expr_type = param_types[arg_idx]
				g.gen_expr(arg_id)
				g.expected_expr_type = old_expected
			} else {
				g.gen_expr(arg_id)
			}
			continue
		}
		if variadic_idx >= 0 && arg_idx == variadic_idx {
			variadic_type := param_types[variadic_idx]
			if variadic_type is types.Array {
				if spread_id := g.spread_arg_child(arg_node) {
					g.gen_expr_with_expected_type(spread_id, variadic_type)
					continue
				}
			}
		}
		if is_variadic && arg_idx == variadic_idx {
			variadic_type := param_types[variadic_idx]
			if variadic_type is types.Array {
				g.gen_variadic_array_args(node, i, variadic_type.elem_type)
			}
			break
		}
		if variadic_idx >= 0 && arg_idx == variadic_idx && num_args == param_types.len {
			arg_type := cgen_unalias_type(g.body_resolve_type(arg_id))
			// A struct literal can never itself be the variadic array; the checker
			// propagates the expected `[]T` onto the node, masking its own type.
			if arg_type !is types.Array || arg_node.kind == .struct_init {
				variadic_type := param_types[variadic_idx]
				if variadic_type is types.Array {
					c_elem := g.tc.c_type(variadic_type.elem_type)
					g.write('new_array_from_c_array(1, 1, sizeof(${c_elem}), ${g.cpp_copy_source_prefix()}(${c_elem}[]){')
					if variadic_elem_is_voidptr(variadic_type.elem_type) {
						g.gen_voidptr_variadic_arg(arg_id)
					} else {
						g.gen_expr_with_expected_type(arg_id, variadic_type.elem_type)
					}
					g.write('}${g.cpp_copy_source_suffix()})')
					continue
				}
			}
		}
		expected_param_type := if arg_idx >= 0 && arg_idx < typed_param_count {
			param_types[arg_idx]
		} else {
			cgen_void_type
		}
		mut needs_addr := false
		if arg_idx < typed_param_count && expected_param_type is types.Pointer
			&& !(arg_node.kind == .prefix && arg_node.op == .amp)
			&& !g.arg_is_null_pointer_literal(arg_id, arg_node) {
			arg_type := g.usable_expr_type(arg_id)
			arg_is_shared_local := arg_node.kind == .ident
				&& g.local_storage_is_shared(arg_node.value)
			arg_param_is_shared :=
				g.fn_param_is_shared_for_call(arg_idx, fn_name, callee_name, '', '')
			arg_is_pointer_param := arg_node.kind == .ident && (g.current_param_type(arg_node.value) or {
				types.empty_type
			}) is types.Pointer
			arg_is_pointer_global := arg_node.kind == .ident && (g.global_type_for_ident(arg_node.value) or {
				cgen_void_type
			}) is types.Pointer
			value_local_mut_receiver := arg_idx == 0 && (g.method_receiver_is_mut(fn_name)
				|| g.method_receiver_is_mut(g.direct_call_name(fn_name))) && arg_node.kind == .ident
				&& !g.local_storage_is_pointer(arg_node.value) && !arg_is_pointer_param
				&& !arg_is_pointer_global && arg_type !is types.Pointer
			value_local_mut_arg := arg_node.kind == .ident
				&& !g.local_storage_is_pointer(arg_node.value) && !arg_is_pointer_param
				&& !arg_is_pointer_global
				&& !g.arg_is_pointer_const_for(arg_node, arg_type, expected_param_type)
			// A mutable block or reference field can already yield the pointer a `mut T`
			// parameter needs, e.g. `mut app.sessions` for a `&Sessions` field. So can a
			// call or a cast that is a method receiver, e.g. `app.sessions().add()`.
			pointer_arg_passes_direct := arg_node.kind in [.block, .selector, .index, .paren, .call,
				.cast_expr]
				&& c_type_is_pointer_like(arg_type)
				&& g.tc.c_type(arg_type) == g.tc.c_type(expected_param_type)
			explicit_mut_value := arg_node.is_mut && !pointer_arg_passes_direct
				&& !(arg_node.kind == .ident
					&& (g.local_storage_is_pointer(arg_node.value)
						|| arg_is_pointer_param || arg_is_pointer_global))
			if g.fn_value_arg_passes_direct_to_voidptr(arg_id, arg_node, arg_type, expected_param_type) {
				needs_addr = false
			} else if arg_is_shared_local && !arg_param_is_shared
				&& !g.c_string_pointer_arg(arg_node, expected_param_type) {
				needs_addr = true
			} else if (arg_type !is types.Pointer || value_local_mut_receiver || value_local_mut_arg
				|| explicit_mut_value) && !g.c_string_pointer_arg(arg_node, expected_param_type) {
				needs_addr = !(arg_node.kind == .ident
					&& (g.local_storage_is_pointer(arg_node.value) || arg_is_pointer_global))
			}
		}
		if !is_c_call && arg_idx < typed_param_count
			&& g.voidptr_value_arg_needs_address(arg_id, arg_node, g.usable_expr_type(arg_id), param_types[arg_idx], is_c_call) {
			needs_addr = true
		}
		if arg_idx < typed_param_count && g.gen_interface_pointer_arg(arg_id, param_types[arg_idx]) {
			continue
		}
		if needs_addr && g.arg_is_const_ident(arg_node) {
			value_type := g.addressed_const_arg_value_type(arg_id, param_types[arg_idx])
			ct := g.tc.c_type(value_type)
			g.write('(${ct}[]){')
			g.gen_expr_with_expected_type(arg_id, value_type)
			g.write('}')
		} else if needs_addr && g.gen_transparent_alias_receiver_addr(arg_id) {
			// handled
		} else if needs_addr && arg_idx == 0 && arg_node.kind == .call
			&& g.gen_promoted_receiver_of_reference_call(arg_id, param_types[0]) {
			// handled
		} else if needs_addr && (arg_node.kind in [.call, .struct_init, .cast_expr, .assoc]
			|| (arg_node.kind == .index && arg_node.value == 'range')
			|| (!arg_node.is_mut && g.map_index_value_is_rvalue(arg_id))) {
			pt := param_types[arg_idx]
			ct := g.tc.c_type(types.unwrap_pointer(pt))
			g.write('&((${ct}[]){')
			g.gen_expr_with_expected_type(arg_id, types.unwrap_pointer(pt))
			g.write('})[0]')
		} else if needs_addr && g.gen_mut_sum_lvalue_arg(arg_id, param_types[arg_idx]) {
			// handled
		} else {
			if arg_idx < typed_param_count
				&& g.gen_interface_pointer_arg(arg_id, param_types[arg_idx]) {
				continue
			}
			if arg_idx < typed_param_count {
				if param_types[arg_idx] !is types.Pointer {
					if child_id := g.addressed_byvalue_arg(arg_node) {
						g.gen_expr_with_expected_type(child_id, param_types[arg_idx])
						continue
					}
				}
				if child_id := g.addressed_rvalue_arg(arg_node) {
					pt := param_types[arg_idx]
					if g.gen_addressed_rvalue_arg(child_id, pt) {
						continue
					}
				}
			}
			if needs_addr && arg_node.kind == .ident && g.usable_expr_type(arg_id) is types.Pointer {
				g.write(g.local_cname(arg_node.value))
				continue
			}
			if needs_addr && arg_node.kind == .prefix && arg_node.op == .mul
				&& arg_node.children_count > 0 {
				g.gen_expr(g.a.child(&arg_node, 0))
				continue
			}
			if needs_addr {
				g.write('&')
			}
			emitted_variant := !needs_addr && arg_idx < typed_param_count
				&& g.gen_sum_variant_arg(arg_id, param_types[arg_idx])
			if !emitted_variant {
				if arg_idx < typed_param_count
					&& g.gen_optional_arg_with_abi(arg_id, param_types[arg_idx], concrete_optional_args) {
					// handled
				} else if arg_idx < typed_param_count
					&& g.gen_pointer_backed_param_arg(arg_id, param_types[arg_idx]) {
					// handled
				} else if arg_idx < typed_param_count
					&& g.gen_embedded_interface_receiver(arg_id, g.usable_expr_type(arg_id), param_types[arg_idx], param_types[arg_idx] is types.Pointer) {
					// handled
				} else if arg_idx < typed_param_count && expected_param_type is types.Struct
					&& arg_node.kind == .struct_init {
					g.gen_expr_with_expected_type(arg_id, expected_param_type)
				} else if arg_idx < typed_param_count {
					g.gen_expr_with_expected_type(arg_id, param_types[arg_idx])
				} else {
					g.gen_expr(arg_id)
				}
			}
		}
		if variadic_idx >= 0 && num_args == variadic_idx {
			if node.children_count > start {
				g.write(', ')
			}
			variadic_type := param_types[variadic_idx]
			if variadic_type is types.Array {
				c_elem := g.tc.c_type(variadic_type.elem_type)
				g.write('new_array_from_c_array(0, 0, sizeof(${c_elem}), ${g.cpp_copy_source_prefix()}(${c_elem}[]){0}${g.cpp_copy_source_suffix()})')
			}
		}
	}
	num_provided := node.children_count - start
	if !is_c_call && num_provided < typed_param_count {
		mut emitted_defaults := 0
		for i in num_provided .. typed_param_count {
			if g.type_contains_generic_placeholder(param_types[i]) {
				continue
			}
			if num_provided > 0 || emitted_defaults > 0 {
				g.write(', ')
			}
			g.gen_default_value_for_type(param_types[i])
			emitted_defaults++
		}
	}
}

// gen_local_fn_value_address_arg emits `&f` for a local function value `f` passed
// where a pointer to a function (or a `&voidptr`) is expected. The callee can store
// a function through it (C's `void (**pxFunc)(...)` out-parameters): it must be the
// variable's own address, not the address of a copy.
fn (mut g FlatGen) gen_local_fn_value_address_arg(arg_node flat.Node, expected types.Type) bool {
	mut node := arg_node
	for node.kind == .paren && node.children_count > 0 {
		node = g.a.nodes[int(g.a.child(&node, 0))]
	}
	if node.kind != .prefix || node.op != .amp || node.children_count == 0 {
		return false
	}
	child_id, child := g.unwrapped_fn_value_operand(g.a.child(&node, 0), g.a.child_node(&node, 0))
	if child.kind != .ident || !g.ident_is_local_binding(child.value)
		|| unalias_type(g.fn_value_candidate_type(child_id, child)) !is types.FnType {
		return false
	}
	old_expected := g.expected_expr_type
	g.expected_expr_type = expected
	wants_pointer := g.context_wants_pointer_to_fn()
	g.expected_expr_type = old_expected
	if !wants_pointer {
		return false
	}
	g.write('&')
	gen_expr_lvalue(mut g, child_id)
	return true
}

// arg_takes_address reports whether a call argument is `&x`, possibly in parentheses.
fn (g &FlatGen) arg_takes_address(arg_node flat.Node) bool {
	mut node := arg_node
	for node.kind == .paren && node.children_count > 0 {
		node = g.a.nodes[int(g.a.child(&node, 0))]
	}
	return node.kind == .prefix && node.op == .amp
}

fn (mut g FlatGen) gen_c_alias_pointer_voidptr_arg(arg_node flat.Node, expected types.Type) bool {
	if arg_node.kind != .cast_expr || arg_node.children_count != 1 || expected !is types.Pointer {
		return false
	}
	expected_name_id := expected.source_type_id()
	if !flat.source_type_shape(expected_name_id).has(.pointer)
		|| !flat.source_type_query(flat.source_type_syntax(expected_name_id).raw_base()).has(.c_prefix) {
		return false
	}
	inner_id := g.a.child(&arg_node, 0)
	inner := g.a.nodes[int(inner_id)]
	if inner.kind != .cast_expr || inner.source_value_id() != flat.source_type_voidptr {
		return false
	}
	// A C struct without a typedef is spelled with its tag (`struct sockaddr *`).
	g.write('(${g.cast_c_type(expected)})')
	g.gen_expr(inner_id)
	return true
}

fn (mut g FlatGen) gen_variadic_array_args(node flat.Node, start int, elem_type types.Type) {
	mut count := 0
	mut saw_short_struct := false
	for i in start .. node.children_count {
		arg := g.a.child_node(&node, i)
		if arg.kind == .field_init {
			if !saw_short_struct {
				count++
				saw_short_struct = true
			}
		} else {
			count++
		}
	}
	c_elem := g.tc.c_type(elem_type)
	g.write('new_array_from_c_array(${count}, ${count}, sizeof(${c_elem}), ${g.cpp_copy_source_prefix()}(${c_elem}[]){')
	mut emitted := 0
	for i in start .. node.children_count {
		arg_id := g.a.child(&node, i)
		arg := g.a.nodes[int(arg_id)]
		if arg.kind == .field_init {
			if saw_short_struct {
				if emitted > 0 {
					g.write(', ')
				}
				g.gen_params_struct_arg(elem_type, node, i)
			}
			break
		}
		if emitted > 0 {
			g.write(', ')
		}
		if variadic_elem_is_voidptr(elem_type) {
			g.gen_voidptr_variadic_arg(arg_id)
		} else {
			g.gen_expr_with_expected_type(arg_id, elem_type)
		}
		emitted++
	}
	g.write('}${g.cpp_copy_source_suffix()})')
}

fn (g &FlatGen) call_callee_is_module_selector(node &flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	callee := g.a.child_node(node, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	base := g.a.child_node(callee, 0)
	if base.kind != .ident {
		return false
	}
	if source_file := g.a.source_files[callee.pos.id] {
		if _ := g.tc.file_imports[source_file.name + '\n' + base.value] {
			return !g.selector_base_is_local_value(base.value)
		}
	}
	if g.selector_base_is_value(base.value) {
		return false
	}
	return g.selector_base_module(base.value) != none
}

fn call_name_is_isnil(fn_name string, callee_name string) bool {
	return fn_name == 'isnil' || fn_name == 'builtin.isnil' || fn_name.ends_with('__isnil')
		|| callee_name == 'isnil' || callee_name == 'builtin.isnil'
		|| callee_name.ends_with('__isnil')
}

fn (g &FlatGen) call_arg_is_storage_pointer_arg(arg_idx int, first string, second string, third string) bool {
	if arg_idx != 1 && arg_idx != 2 {
		return false
	}
	for name in [first, second, third] {
		if arg_idx == 1 && (name == 'array_push' || name == 'array__push' || name.ends_with('__array_push')
			|| name.ends_with('__array__push') || name.ends_with('.array_push')
			|| name.ends_with('.array__push')) {
			return true
		}
		if arg_idx == 2 && (name == 'map__set' || name == 'map__get' || name == 'map__get_and_set'
			|| name.ends_with('__map__set') || name.ends_with('__map__get')
			|| name.ends_with('__map__get_and_set') || name.ends_with('.map__set')
			|| name.ends_with('.map__get') || name.ends_with('.map__get_and_set')) {
			return true
		}
	}
	return false
}

fn call_arg_is_generated_storage_pointer_arg(arg_idx int, node flat.Node) bool {
	if node.kind != .ident {
		return false
	}
	if arg_idx == 1 && node.value.starts_with('__Av_') {
		return true
	}
	return arg_idx == 2
		&& (node.value.starts_with('__Mv_') || node.value.starts_with('__map_zero_'))
}

fn generated_storage_pointer_arg_name(name string) bool {
	return name.starts_with('__Av_') || name.starts_with('__vararg_')
		|| name.starts_with('__Mv_')
		|| name.starts_with('__map_zero_')
}

fn (mut g FlatGen) gen_generated_storage_pointer_arg(arg_idx int, arg_id flat.NodeId, arg_node flat.Node) bool {
	if arg_node.kind == .ident && call_arg_is_generated_storage_pointer_arg(arg_idx, arg_node) {
		g.write('&')
		g.gen_expr(arg_id)
		return true
	}
	if arg_node.kind != .prefix || arg_node.op != .amp || arg_node.children_count == 0 {
		return false
	}
	inner_id := g.a.child(&arg_node, 0)
	inner := g.a.nodes[int(inner_id)]
	if inner.kind != .ident || !generated_storage_pointer_arg_name(inner.value) {
		return false
	}
	// The container copies `elem_size` bytes from this pointer, so the address of the
	// temporary is always required. Emitting the `&` here keeps a function-valued
	// element from collapsing to the bare function pointer, which would make the
	// container read its element bytes out of the function's own code.
	g.write('&')
	g.gen_expr(inner_id)
	return true
}

fn (mut g FlatGen) gen_isnil_fn_value_arg(arg_id flat.NodeId, arg_node flat.Node) bool {
	mut value_id := arg_id
	mut value_node := arg_node
	if arg_node.kind == .prefix && arg_node.op == .amp && arg_node.children_count > 0 {
		value_id = g.a.child(&arg_node, 0)
		value_node = g.a.nodes[int(value_id)]
	}
	if !g.node_is_fn_value_for_voidptr(value_id, value_node) {
		return false
	}
	g.gen_expr(value_id)
	return true
}

fn (mut g FlatGen) gen_voidptr_fn_value_arg(arg_id flat.NodeId, arg_node flat.Node) bool {
	mut value_id := arg_id
	mut value_node := arg_node
	for value_node.children_count > 0 {
		if value_node.kind == .prefix && value_node.op == .amp {
			operand_id, operand := g.unwrapped_fn_value_operand(g.a.child(&value_node, 0),
				g.a.child_node(&value_node, 0))
			// `voidptr(&f)` addresses the slot holding a function value, including
			// implicit voidptr arguments such as memdup(&f, sizeof(Fn)). A function
			// declaration has no value slot: `&named_fn` remains the function itself.
			if g.fn_value_operand_has_storage(operand_id, operand)
				&& g.node_is_fn_value_for_voidptr(operand_id, operand) {
				g.write('&')
				gen_expr_lvalue(mut g, operand_id)
				return true
			}
		}
		if value_node.kind in [.cast_expr, .paren]
			|| (value_node.kind == .prefix && value_node.op == .amp) {
			value_id = g.a.child(&value_node, 0)
			value_node = g.a.nodes[int(value_id)]
			continue
		}
		break
	}
	if !g.node_is_fn_value_for_voidptr(value_id, value_node) {
		voidptr_type := types.Type(types.Pointer{})
		if !g.voidptr_method_value_arg(value_id, voidptr_type) {
			return false
		}
	}
	g.gen_expr(value_id)
	return true
}

// unwrapped_fn_value_operand removes transparent parentheses before classifying storage.
fn (g &FlatGen) unwrapped_fn_value_operand(id flat.NodeId, node flat.Node) (flat.NodeId, flat.Node) {
	mut operand_id := id
	mut operand := node
	for operand.kind == .paren && operand.children_count == 1 {
		operand_id = g.a.child(&operand, 0)
		operand = g.a.nodes[int(operand_id)]
	}
	return operand_id, operand
}

// fn_value_operand_has_storage reports whether a function value is read from a
// variable (a local, parameter or global), a field or an element, whose address
// differs from the function's, rather than named by a function declaration or bound
// from a method (`obj.method`).
fn (g &FlatGen) fn_value_operand_has_storage(id flat.NodeId, node flat.Node) bool {
	match node.kind {
		.ident {
			return g.ident_is_local_binding(node.value) || g.global_type_for_ident(node.value) != none
		}
		.selector {
			if node.children_count == 0 || g.tc.expr_is_method_value(id) {
				return false
			}
			base_type := types.unwrap_pointer(unalias_type(g.usable_expr_type(g.a.child(&node,
				0))))
			return unalias_type(base_type) is types.Struct
		}
		.index {
			return node.value != 'range'
		}
		else {
			return false
		}
	}
}

fn (g &FlatGen) fn_value_candidate_type(id flat.NodeId, node flat.Node) types.Type {
	if node.typ != 0 {
		explicit_type := g.tc.parse_resolution_type(node.typ)
		// Transformed nodes retain an explicit source/storage type even when a stale
		// checker cache entry survives for their reused id.
		if explicit_type !is types.Unknown && explicit_type !is types.Void {
			return explicit_type
		}
	}
	return *g.usable_expr_type(id)
}

fn (g &FlatGen) node_is_fn_value_for_voidptr(id flat.NodeId, node flat.Node) bool {
	if flat.source_type_shape(node.typ).has(.function_compact) || flat.source_type_shape(node.typ).has(.function_spaced) {
		return true
	}
	if type_is_fn_value(g.fn_value_candidate_type(id, node)) {
		return true
	}
	if node.kind == .ident {
		if raw_source_id := g.local_storage_raw_type(node.value) {
			raw_shape := flat.source_type_shape(raw_source_id)

			if raw_shape.has(.function_compact) || raw_shape.has(.function_spaced) {
				return true
			}
		}
		if ct := g.local_storage_c_type(node.value) {
			if ct.starts_with('_fn_ptr_') || ct.starts_with('fn_ptr:') {
				return true
			}
		}
	}
	return false
}

fn (g &FlatGen) fn_value_arg_passes_direct_to_voidptr(arg_id flat.NodeId, arg_node flat.Node, actual &types.Type, expected &types.Type) bool {
	if !type_is_void_pointer(expected) {
		return false
	}
	if type_is_fn_value(actual) {
		return true
	}
	if flat.source_type_shape(arg_node.typ).has(.function_compact) || flat.source_type_shape(arg_node.typ).has(.function_spaced) {
		return true
	}
	if arg_node.kind == .ident {
		if raw_source_id := g.local_storage_raw_type(arg_node.value) {
			raw_shape_2 := flat.source_type_shape(raw_source_id)

			if raw_shape_2.has(.function_compact) || raw_shape_2.has(.function_spaced) {
				return true
			}
		}
		if ct := g.local_storage_c_type(arg_node.value) {
			if ct.starts_with('_fn_ptr_') || ct.starts_with('fn_ptr:') {
				return true
			}
		}
	}
	if int(arg_id) >= 0 && int(arg_id) < g.a.nodes.len {
		node := g.a.nodes[int(arg_id)]
		return flat.source_type_shape(node.typ).has(.function_compact) || flat.source_type_shape(node.typ).has(.function_spaced)
	}
	return false
}

fn type_is_fn_value(typ &types.Type) bool {
	if typ is types.FnType {
		return true
	}
	if typ is types.Alias {
		return type_is_fn_value(typ.base_type)
	}
	return false
}

fn type_is_void_pointer(typ &types.Type) bool {
	if typ is types.Pointer {
		base := if typ.base_type is types.Alias { *typ.base_type.base_type } else { *typ.base_type }
		return base is types.Void
	}
	if typ is types.Alias {
		return typ.source_type_id() == flat.source_type_voidptr || type_is_void_pointer(typ.base_type)
	}
	// Only named variants can have this spelling without being a pointer.
	// Formatting containers and function signatures here creates unused strings.
	if typ is types.Struct {
		return typ.source_type_id() == flat.source_type_voidptr
	}
	if typ is types.Interface {
		return typ.source_type_id() == flat.source_type_voidptr
	}
	if typ is types.Enum {
		return typ.source_type_id() == flat.source_type_voidptr
	}
	if typ is types.SumType {
		return typ.source_type_id() == flat.source_type_voidptr
	}
	return false
}

@[direct_array_access]
fn (mut g FlatGen) gen_transformed_method_ident_call(id flat.NodeId, node flat.Node, fn_node flat.Node) bool {
	if fn_node.kind != .ident || node.children_count < 2 || !fn_node.value.contains('.') {
		return false
	}
	// A transformed module selector can retain its module ident as the first child.
	// Let module-call generation discard that pseudo-argument before considering a
	// same-named mutable receiver method.
	if g.target_module_call_arg_start(fn_node.value, node) == 2 {
		if _ := g.target_module_call_name(fn_node.value, node) {
			return false
		}
	}
	mut receiver_id := g.a.child(&node, 1)
	mut emitted_name := ''
	method_short := c_short_name_view(fn_node.value)
	// Look up the resolved V method name first. Operator overloads use their
	// operator token in V, but C-name sanitization can collide with an ordinary
	// method (for example `%` and `mod`).
	mut params := g.param_types_for(fn_node.value, method_short)
	if params.len == 0 {
		emitted_name = g.direct_call_name_for_call_node(id, node, fn_node.value)
		params = g.param_types_for(emitted_name, emitted_name)
	}
	if params.len == 0 {
		return false
	}
	receiver_owner := c_short_name_view(c_owner_name_view(fn_node.value))
	expected_receiver_name :=
		flat.source_type_syntax(g.type_lookup_name(types.unwrap_pointer(params[0]))).unqualified()
	if receiver_owner.len == 0 || expected_receiver_name != flat.source_type_id(receiver_owner) {
		return false
	}
	if emitted_name.len == 0 {
		emitted_name = g.direct_call_name_for_call_node(id, node, fn_node.value)
	}
	// Reflected method selection can retain an embedded-field selector from the
	// checker even after the concrete call target resolves to a method on the
	// complete program context. Recover that outer receiver from the selector;
	// otherwise CGen would pass `&ctx->Embedded` to `ProgramContext__method`.
	selected_receiver := g.a.nodes[int(receiver_id)]
	if selected_receiver.kind == .selector && selected_receiver.children_count > 0 {
		outer_id := g.a.child(&selected_receiver, 0)
		outer_type := g.receiver_base_type(outer_id)
		selected_type := g.receiver_base_type(receiver_id)
		if !g.emitted_method_belongs_to_receiver(selected_type, method_short, emitted_name)
			&& g.emitted_method_belongs_to_receiver(outer_type, method_short, emitted_name) {
			receiver_id = outer_id
		}
	}
	receiver_wants_ptr := params[0] is types.Pointer
		|| g.mut_receiver_arg_wants_addr(fn_node.value, receiver_id)
		|| g.mut_receiver_arg_wants_addr(emitted_name, receiver_id)
	receiver_wants_shared := !g.shared_param_index_empty
		&& g.fn_param_is_shared_for_call(0, fn_node.value, emitted_name, g.cname(fn_node.value), g.cname(emitted_name))
	receiver_type := g.receiver_base_type(receiver_id)
	receiver_declares_method := g.emitted_method_belongs_to_receiver(receiver_type, method_short, emitted_name)
	receiver_is_shared_payload := g.shared_local_arg_c_expr(receiver_id) != none
		|| g.shared_payload_deref_storage_c_expr(receiver_id) != none
	receiver_is_ptr := !receiver_is_shared_payload
		&& (receiver_type is types.Pointer || g.receiver_ident_storage_is_pointer(receiver_id))
	if fn_node.value.ends_with('.str') && !receiver_wants_ptr && receiver_is_ptr {
		mut stack := []InterfaceStringifyVisit{}
		receiver_expr := g.expr_to_string(receiver_id)
		if pointer_str := g.interface_pointer_str_expr(types.unwrap_pointer(params[0]), receiver_expr, true, mut stack) {
			g.write(pointer_str)
			return true
		}
	}
	g.write_macro_safe_v_function_name(emitted_name)
	g.write('(')
	if receiver_wants_ptr && receiver_declares_method
		&& g.gen_stack_value_free_receiver(receiver_id, fn_node.value) {
		// handled
	} else if g.gen_indirect_value_argument(receiver_id, params[0]) {
	} else if receiver_wants_shared
		&& (g.gen_shared_local_receiver_arg(receiver_id) || g.gen_shared_storage_expr(receiver_id)) {
		// handled
	} else if !receiver_declares_method
		&& g.gen_embedded_method_receiver(receiver_id, receiver_type, params[0], receiver_wants_ptr) {
		// handled
	} else if receiver_wants_ptr && g.gen_deref_method_receiver(receiver_id, params[0]) {
		// handled
	} else {
		// `&` on a call result (or any other rvalue) is not valid C; bind it first.
		// A no-op alias cast around the receiver hides an lvalue without
		// changing it; take the address of the underlying expression instead
		// of copying it. See transparent_receiver_lvalue_id.
		mut receiver_expr_id := receiver_id
		if receiver_wants_ptr && !receiver_is_ptr {
			receiver_expr_id = g.transparent_receiver_lvalue_id(receiver_id)
		}
		materialize_receiver := receiver_wants_ptr && !receiver_is_ptr
			&& !g.receiver_is_lvalue(receiver_expr_id)
		if materialize_receiver {
			receiver_ct := g.tc.c_type(types.unwrap_pointer(receiver_type))
			g.write('&((${receiver_ct}[]){')
		} else if receiver_wants_ptr && !receiver_is_ptr {
			g.write('&')
		} else if !receiver_wants_ptr && receiver_is_ptr {
			g.write('*')
		}
		g.gen_expr(receiver_expr_id)
		if materialize_receiver {
			g.write('})[0]')
		}
	}
	resolved_call := g.resolved_call_name(id) or { '' }
	callee_has_implicit_ctx := g.tc.fn_implicit_veb_ctx.len > 0 && g.call_has_implicit_veb_ctx([
		resolved_call,
		fn_node.value,
		emitted_name,
	])
	may_forward_ctx := callee_has_implicit_ctx && params.len > 1
		&& node.children_count - 1 < params.len && g.is_implicit_veb_ctx_param(params[1])
	current_ctx_name := if may_forward_ctx { g.cur_veb_ctx_name() or { '' } } else { '' }
	forward_ctx := may_forward_ctx && current_ctx_name.len > 0
	if forward_ctx {
		g.write(', ${g.current_param_use_cname(current_ctx_name)}')
	}
	mut next_param_idx := if forward_ctx { 2 } else { 1 }
	concrete_optional_args := g.call_uses_concrete_optional_params(emitted_name)
		|| g.call_uses_concrete_optional_params(fn_node.value)
	for i in 2 .. node.children_count {
		arg_id := g.a.child(&node, i)
		param_idx := i - 1 + (if forward_ctx { 1 } else { 0 })
		if param_idx >= params.len {
			continue
		}
		g.write(', ')
		if !g.gen_optional_arg_with_abi(arg_id, params[param_idx], concrete_optional_args) {
			g.gen_arg_for_expected_type(arg_id, params[param_idx])
		}
		next_param_idx = param_idx + 1
	}
	// Dynamic reflected method calls are checked before their concrete method is
	// selected. A branch that omits route parameters still has to be valid C even
	// when a surrounding reflected condition makes it unreachable at runtime.
	for param_idx in next_param_idx .. params.len {
		g.write(', ')
		g.gen_default_value_for_type(params[param_idx])
	}
	g.write(')')
	return true
}

fn (mut g FlatGen) gen_ierror_str_arg(fn_name string, callee_name string, arg_idx int, arg_id flat.NodeId) bool {
	if arg_idx != 0 {
		return false
	}
	// C-name sanitization cannot turn an unrelated name into `IError__str`.
	// Reject virtually every call before probing the generator's name cache.
	if fn_name != 'str' && !fn_name.contains('IError') && !callee_name.contains('IError') {
		return false
	}
	is_ierror_str := g.cname(fn_name) == 'IError__str' || g.cname(callee_name) == 'IError__str'
		|| fn_name == 'IError.str' || callee_name == 'IError.str'
	if !is_ierror_str && fn_name != 'str' {
		return false
	}
	arg_type := g.usable_expr_type(arg_id)
	clean_type := types.unwrap_pointer(arg_type)
	if !g.is_ierror_type_name(clean_type.source_type_id()) {
		return false
	}
	arg_node := g.a.nodes[int(arg_id)]
	if arg_node.kind == .prefix && arg_node.op == .amp {
		g.gen_expr(g.a.child(&arg_node, 0))
		return true
	}
	if arg_type is types.Pointer {
		g.write('*')
	}
	g.gen_expr(arg_id)
	return true
}

fn variadic_elem_is_voidptr(typ &types.Type) bool {
	if typ is types.Pointer {
		return typ.base_type is types.Void
	}
	return false
}

fn variadic_array_is_native(typ &types.Type) bool {
	if typ is types.Array {
		return typ.elem_type is types.Void
	}
	return false
}

fn c_va_list_macro_arg_passes_direct(arg_idx int, names ...string) bool {
	for name in names {
		cname := name.trim_space().trim_string_left('C.').all_after_last('__')
		if cname in ['va_start', 'va_end'] && arg_idx == 0 {
			return true
		}
		if cname == 'va_copy' && arg_idx < 2 {
			return true
		}
		if cname == 'va_arg' && arg_idx == 1 {
			return true
		}
	}
	return false
}

fn (mut g FlatGen) gen_c_va_list_macro_arg_direct(arg_idx int, arg_id flat.NodeId, names ...string) bool {
	if !c_va_list_macro_arg_passes_direct(arg_idx, ...names) {
		return false
	}
	mut value_id := arg_id
	for {
		value := g.a.node(value_id)
		if value.kind == .ident {
			g.write(g.local_cname(value.value))
			return true
		}
		if value.children_count != 1 || value.kind !in [.paren, .prefix] {
			return false
		}
		value_id = g.a.child(value, 0)
	}
	return false
}

fn (mut g FlatGen) gen_voidptr_variadic_arg(arg_id flat.NodeId) {
	actual := g.tc.resolve_type(arg_id)
	if voidptr_variadic_type_passes_direct(actual) {
		g.write('(voidptr)(')
		g.gen_expr_with_expected_type(arg_id, actual)
		g.write(')')
		return
	}
	storage_ct := g.voidptr_variadic_storage_c_type(actual)
	g.write('(voidptr)&((${storage_ct}[]){')
	g.gen_expr_with_expected_type(arg_id, actual)
	g.write('}[0])')
}

fn voidptr_variadic_type_passes_direct(typ &types.Type) bool {
	if typ is types.Alias {
		return voidptr_variadic_type_passes_direct(typ.base_type)
	}
	return typ is types.Pointer || typ is types.Nil
}

// voidptr_variadic_storage_c_type returns the C type of the temporary that holds one non-pointer
// argument of a `...voidptr` parameter. It follows `voidptr_variadic_storage_type` in the
// transformer: the callee reads an integer argument as a V `int`, so every integer narrower
// than the target's `int` is widened to it, and an `f32` to `f64`.
fn (g &FlatGen) voidptr_variadic_storage_c_type(actual &types.Type) string {
	mut clean := *actual
	for _ in 0 .. 8 {
		if clean is types.Alias {
			clean = clean.base_type
			continue
		}
		break
	}
	if clean is types.Primitive {
		if clean.props.has(.float) && clean.size == 32 {
			return 'double'
		}
	}
	// An enum occupies its backing type, or C's 32 bit `int` when it declares none.
	storage_ct := if clean is types.Enum {
		g.enum_storage_c_type(clean)
	} else {
		g.tc.c_type(clean)
	}
	match storage_ct {
		'char', 'i8', 'u8', 'i16', 'u16' {
			return g.int_ct
		}
		'int', 'i32', 'u32' {
			// Narrower than V's `int` only where that is 64 bits wide. The
			// portable `int` is never narrower, so widening to it is right for both.
			return if g.int_ct == 'i64' || g.portable_int() { g.int_ct } else { storage_ct }
		}
		else {
			return storage_ct
		}
	}
}

fn raw_sizeof_arg_value(value string) ?string {
	clean := trimmed_space(value)
	if !clean.starts_with('sizeof(') || !clean.ends_with(')') {
		return none
	}
	return clean['sizeof('.len..clean.len - 1].trim_space()
}

fn raw_sizeof_needs_normalization(value string) bool {
	return value.starts_with('fn_ptr:') || value.starts_with('Array_fixed_')
}

// is_flag_enum_method reports whether is flag enum method applies in c.
fn (g &FlatGen) is_flag_enum_method(fn_node &flat.Node) bool {
	if fn_node.kind != .selector {
		return false
	}
	method := fn_node.value
	if method !in ['has', 'all', 'set', 'clear', 'toggle', 'set_all', 'clear_all', 'is_empty'] {
		return false
	}
	base_type := g.tc.resolve_type(g.a.child(fn_node, 0))
	// An alias of a flag enum has the methods of the enum.
	clean := types.unalias_type(types.unwrap_pointer(base_type))
	if clean is types.Enum {
		return clean.is_flag || clean.source_type_id() in g.tc.flag_enums
	} else if clean is types.Primitive {
		return clean.props.has(.integer)
	} else if clean is types.Unknown {
		return true
	}
	return false
}

// gen_flag_enum_call emits flag enum call output for c.
fn (mut g FlatGen) gen_flag_enum_call(node flat.Node) {
	fn_node := g.a.child_node(&node, 0)
	method := fn_node.value
	base_id := g.a.child(fn_node, 0)
	receiver_type := g.tc.resolve_type(base_id)
	// An alias of a flag enum has the methods of the enum, and the mask of its values.
	base_type := types.unalias_type(types.unwrap_pointer(receiver_type))
	match method {
		'has' {
			g.write('((')
			g.gen_flag_enum_receiver(base_id, receiver_type)
			g.write(' & ')
			if node.children_count > 1 {
				g.gen_flag_enum_arg(g.a.child(&node, 1), base_type)
			}
			g.write(') != 0)')
		}
		'all' {
			// A mask bit is missing exactly when it is set in the complemented receiver.
			g.write('((~(')
			g.gen_flag_enum_receiver(base_id, receiver_type)
			g.write(') & (')
			g.gen_flag_enum_arg(g.a.child(&node, 1), base_type)
			g.write(')) == 0)')
		}
		'set' {
			g.gen_flag_enum_receiver(base_id, receiver_type)
			g.write(' |= ')
			if node.children_count > 1 {
				g.gen_flag_enum_arg(g.a.child(&node, 1), base_type)
			}
		}
		'clear' {
			g.gen_flag_enum_receiver(base_id, receiver_type)
			g.write(' &= ~(')
			if node.children_count > 1 {
				g.gen_flag_enum_arg(g.a.child(&node, 1), base_type)
			}
			g.write(')')
		}
		'toggle' {
			g.gen_flag_enum_receiver(base_id, receiver_type)
			g.write(' ^= ')
			if node.children_count > 1 {
				g.gen_flag_enum_arg(g.a.child(&node, 1), base_type)
			}
		}
		'set_all' {
			g.gen_flag_enum_receiver(base_id, receiver_type)
			g.write(' = ${g.flag_enum_mask_expr(base_type.source_type_id())}')
		}
		'clear_all' {
			g.gen_flag_enum_receiver(base_id, receiver_type)
			g.write(' = 0')
		}
		'is_empty' {
			g.write('(')
			g.gen_flag_enum_receiver(base_id, receiver_type)
			g.write(' == 0)')
		}
		else {}
	}
}

// gen_flag_enum_receiver writes the receiver `base_id` of a flag enum method, through its pointer
// for a pointer, like a `mut` parameter, so that `set_all` changes the value instead of the
// pointer.
fn (mut g FlatGen) gen_flag_enum_receiver(base_id flat.NodeId, receiver_type types.Type) {
	if receiver_type is types.Pointer {
		g.write('(*')
		g.gen_expr(base_id)
		g.write(')')
		return
	}
	g.gen_expr(base_id)
}

fn (mut g FlatGen) gen_flag_enum_zero_call(id flat.NodeId, fn_node flat.Node, node flat.Node) bool {
	if fn_node.kind != .selector || fn_node.value != 'zero' || node.children_count != 1 {
		return false
	}
	base_id := g.a.child(&fn_node, 0)
	base := g.a.nodes[int(base_id)]
	if base.kind == .ident && g.selector_base_is_value(base.value) {
		return false
	}
	// Check static methods on the resolved enum. A local type with the same
	// short name can declare its own zero() without affecting mod.Enum.zero().
	enum_name := g.enum_from_selector_base_name(base_id) or { return false }
	if enum_name !in g.tc.flag_enums
		|| g.selector_call_resolves_to_user_fn(id, enum_name, fn_node.value) {
		return false
	}
	typ := g.tc.parse_type(enum_name)
	g.write('((${g.tc.c_type(typ)})0)')
	return true
}

fn (mut g FlatGen) gen_flag_enum_from_call(id flat.NodeId, fn_node flat.Node, node flat.Node) bool {
	if fn_node.kind != .selector || fn_node.value != 'from' || fn_node.children_count == 0
		|| node.children_count < 2 {
		return false
	}
	base_id := g.a.child(&fn_node, 0)
	base := g.a.nodes[int(base_id)]
	if base.kind == .ident && g.selector_base_is_value(base.value) {
		return false
	}
	enum_name := g.enum_from_selector_base_name(base_id) or { return false }
	if g.selector_call_resolves_to_user_fn(id, enum_name, fn_node.value) {
		return false
	}
	is_flag := enum_name in g.tc.flag_enums
	enum_info := types.Enum{
		name_id: enum_name
		is_flag: is_flag
	}
	enum_type := types.Type(enum_info)
	result_type := types.Type(types.ResultType{
		base_type: types.new_type_reference(types.Type(enum_type))
	})
	ct := g.optional_type_name(result_type)
	value_ct := g.enum_value_c_type(enum_info)
	storage_ct := g.enum_storage_c_type(enum_info)
	arg := g.expr_to_string(g.a.child(&node, 1))
	value_tmp := g.tmp_name()
	ok_tmp := g.tmp_name()
	mut valid_expr := ''
	if is_flag {
		mask := g.flag_enum_mask_expr(enum_name)
		valid_expr = '((${value_tmp} & ~((u64)${mask})) == 0)'
	} else {
		fields := g.enum_fields_for_type(enum_name) or { return false }
		mut values := []string{cap: fields.len}
		for field in fields {
			if value := g.enum_value_expr_for_type(enum_name, field) {
				values << '(${value_tmp} == (u64)(${value}))'
			}
		}
		if values.len == 0 {
			return false
		}
		valid_expr = '(${values.join(' || ')})'
	}
	error_type_id := g.ierror_type_id_for_pattern(flat.source_type_id('MessageError'))
	message := 'invalid value'
	g.write('({ u64 ${value_tmp} = (u64)(${arg}); ')
	g.write('static MessageError _enum_error = {.msg = {')
	g.write('"${message}", ${message.len}, 1}}; ')
	g.write('bool ${ok_tmp} = ${valid_expr}; ')
	g.write('${ok_tmp} ? (${ct}){.ok = true, ')
	g.write('.value = (${value_ct})(${storage_ct})${value_tmp}} : ')
	g.write('(${ct}){.ok = false, .err = (IError){')
	if g.ccompiler == 'cplusplus' {
		g.write('._object = &_enum_error, ._typ = ${error_type_id}}}; })')
	} else {
		g.write('._typ = ${error_type_id}, ._object = &_enum_error}}; })')
	}

	return true
}

fn (g &FlatGen) enum_from_selector_base_name(base_id flat.NodeId) ?u32 {
	base := g.a.nodes[int(base_id)]
	if base.kind == .ident {
		return g.enum_selector_base_name(base.source_value_id())
	}
	if base.kind != .selector || base.children_count == 0 {
		return none
	}
	module_node := g.a.child_node(&base, 0)
	if module_node.kind != .ident || g.selector_base_is_value(module_node.value) {
		return none
	}
	module_name := g.selector_base_module_for_member(module_node.value, base.value, &base) or {
		return none
	}
	return g.enum_selector_base_name(flat.source_type_id('${module_name}.${base.value}'))
}

fn (g &FlatGen) selector_call_resolves_to_user_fn(id flat.NodeId, base_name_id u32, method string) bool {
	if resolved := g.resolved_call_name(id) {
		if g.fn_key_registered(resolved) {
			return true
		}
	}
	if _ := g.static_method_fn_name(base_name_id, method) {
		return true
	}
	return false
}

fn (g &FlatGen) flag_enum_mask_expr(enum_name u32) string {
	if _ := g.enum_backing_info(enum_name) {
		fields := g.enum_fields_for_type(enum_name) or { return '0' }
		mut parts := []string{cap: fields.len}
		for field in fields {
			if expr := g.enum_value_expr_for_type(enum_name, field) {
				parts << expr
			}
		}
		if parts.len == 0 {
			return '0'
		}
		return '(${parts.join(' | ')})'
	}
	return enum_int_c_text(g.flag_enum_mask(enum_name))
}

fn (g &FlatGen) flag_enum_mask(enum_name u32) int {
	mut mask := 0
	prefix := '${flat.source_type_name(enum_name)}.'
	for key, value in g.enum_vals {
		if key.starts_with(prefix) {
			mask |= value
		}
	}
	return mask
}

// gen_flag_enum_arg emits flag enum arg output for c.
fn (mut g FlatGen) gen_flag_enum_arg(arg_id flat.NodeId, base_type types.Type) {
	if base_type is types.Enum {
		g.gen_expr_with_expected_type(arg_id, base_type)
	} else {
		g.gen_expr(arg_id)
	}
}

// is_generic_type reports whether is generic type applies in c.
fn is_generic_type(typ_id u32) bool {
	base := flat.source_type_syntax(typ_id).source_wrapper_base()
	syntax := flat.source_type_syntax(base)
	return syntax.trimmed() == base && syntax.bare_generic()
}

// has_generic_params reports whether has generic params applies in c.
fn (g &FlatGen) has_generic_params(node flat.Node) bool {
	for i in 0 .. node.children_count {
		child := g.a.child_node(&node, i)
		if child.kind != .param {
			if g.prefix_param_scan {
				break
			}
			continue
		}
		if is_generic_type(child.typ) {
			return true
		}
	}
	return is_generic_type(node.typ)
}

fn (g &FlatGen) addressed_rvalue_arg(arg_node flat.Node) ?flat.NodeId {
	if arg_node.kind != .prefix || arg_node.op != .amp || arg_node.children_count == 0 {
		return none
	}
	child_id := g.a.child(&arg_node, 0)
	child := g.a.nodes[int(child_id)]
	if child.kind == .call && g.array_accessor_call_is_lvalue(child) {
		return none
	}
	if child.kind == .call || (child.kind == .index && child.value == 'range') {
		return child_id
	}
	return none
}

fn (g &FlatGen) array_accessor_call_is_lvalue(node flat.Node) bool {
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	callee := g.a.child_node(&node, 0)
	if callee.kind != .selector || callee.value !in ['first', 'last'] || callee.children_count == 0 {
		return false
	}
	base_id := g.a.child(callee, 0)
	base_type := types.unwrap_pointer(g.usable_expr_type(base_id))
	return array_like_type(base_type) != none
}

fn (mut g FlatGen) gen_array_accessor_lvalue_address(id flat.NodeId, node flat.Node) bool {
	if !g.array_accessor_call_is_lvalue(node) {
		return false
	}
	g.write('&(')
	g.gen_expr(id)
	g.write(')')
	return true
}

fn (g &FlatGen) addressed_byvalue_arg(arg_node flat.Node) ?flat.NodeId {
	if arg_node.kind != .prefix || arg_node.op != .amp || arg_node.children_count == 0 {
		return none
	}
	child_id := g.a.child(&arg_node, 0)
	child := g.a.nodes[int(child_id)]
	if child.kind in [.struct_init, .cast_expr, .call]
		|| (child.kind == .index && child.value == 'range') {
		return child_id
	}
	return none
}

fn (mut g FlatGen) gen_addressed_byvalue_arg(arg_node flat.Node, expected types.Type) bool {
	if types.unalias_type(expected) is types.Pointer {
		// A pointer alias must remain an address argument here.
		return false
	}
	child_id := g.addressed_byvalue_arg(arg_node) or { return false }
	child := g.a.nodes[int(child_id)]
	if child.kind == .struct_init {
		g.gen_struct_init(child_id)
	} else {
		g.gen_expr_with_expected_type(child_id, expected)
	}
	return true
}

fn (mut g FlatGen) gen_addressed_rvalue_arg(child_id flat.NodeId, pt types.Type) bool {
	if pt !is types.Pointer {
		return false
	}
	if g.c_typedef_nil_call(child_id) {
		g.write('V_NULL')
		return true
	}
	ct := g.tc.c_type(types.unwrap_pointer(pt))
	g.write('&((${ct}[]){')
	g.gen_expr_with_expected_type(child_id, types.unwrap_pointer(pt))
	g.write('})[0]')
	return true
}

fn (mut g FlatGen) gen_mut_pointer_slot_arg(arg_id flat.NodeId, arg_node flat.Node, expected types.Type) bool {
	if expected !is types.Pointer {
		return false
	}
	// A mutable parameter is already the address of its caller-owned storage. In
	// particular, `mut p &T` is represented as `T**`; forwarding `mut p` to
	// another such parameter must pass that slot directly, not read `*p` first.
	if arg_node.is_mut && arg_node.kind == .ident && g.current_param_is_mut(arg_node.value) {
		g.write(g.local_decl_cname(arg_node.value))
		return true
	}
	// Transform lowers a forwarded `mut p` argument to the lvalue `*p`. When p
	// is itself a mutable parameter, its C variable is already the slot expected
	// by the callee, so emitting the lowered dereference would lose one level.
	if arg_node.kind == .prefix && arg_node.op == .mul && arg_node.children_count == 1 {
		child := g.a.child_node(&arg_node, 0)
		if child.kind == .ident && g.current_param_is_mut(child.value) {
			param_type := g.current_param_type(child.value) or { types.empty_type }
			if g.tc.c_type(param_type) == g.tc.c_type(expected) {
				g.write(g.local_decl_cname(child.value))
				return true
			}
		}
	}
	expected_base := (expected as types.Pointer).base_type

	if !c_type_is_pointer_like(expected_base) {
		return false
	}
	// A pointer cast is a value, not caller-owned pointer storage. Materialize
	// a temporary slot for `mut unsafe { &T(ctx) }` before passing it as T**.
	if (arg_node.kind == .cast_expr || (arg_node.kind == .block && arg_node.value == 'unsafe'))
		&& !(g.arg_is_untyped_nil_literal(arg_id) && !arg_node.is_mut)
		&& g.tc.c_type(g.usable_expr_type(arg_id)) == g.tc.c_type(expected_base) {
		ct := g.tc.c_type(expected_base)
		g.write('&((${ct}[]){')
		g.gen_expr_with_expected_type(arg_id, expected_base)
		g.write('})[0]')
		return true
	}
	if arg_node.is_mut && arg_node.kind == .ident {
		arg_type := g.usable_expr_type(arg_id)
		if g.tc.c_type(arg_type) == g.tc.c_type(expected_base) {
			if g.current_param_is_mut(arg_node.value) {
				g.gen_expr(arg_id)
			} else {
				g.write('&')
				g.gen_expr(arg_id)
			}
			return true
		}
		if g.local_storage_is_pointer(arg_node.value) {
			local_ct := g.local_storage_c_type(arg_node.value) or { '' }
			if local_ct == g.tc.c_type(expected_base) {
				g.write('&')
				g.gen_expr(arg_id)
				return true
			}
		}
	}
	if arg_node.is_mut && (arg_node.kind in [.index, .selector, .paren]
		|| (arg_node.kind == .prefix && arg_node.op == .mul)) {
		arg_type := g.usable_expr_type(arg_id)
		expected_pointer := cgen_unalias_type(expected_base)
		actual_pointer := cgen_unalias_type(arg_type)
		// Autofree preserves a nominal pointer alias in C, while lowering can
		// annotate this lvalue with its canonical pointer type. Both name the
		// same caller-owned slot, so compare their semantic pointer types too.
		matching_nominal_pointer := expected_base is types.Alias
			&& expected_pointer is types.Pointer && actual_pointer is types.Pointer
			&& types.semantic_types_equal(actual_pointer, expected_pointer)
		if g.tc.c_type(arg_type) == g.tc.c_type(expected_base) || matching_nominal_pointer {
			if arg_node.kind == .prefix && arg_node.op == .mul && arg_node.children_count > 0 {
				g.gen_expr(g.a.child(&arg_node, 0))
			} else if arg_node.kind == .index && arg_node.value == 'range' {
				ct := g.tc.c_type(expected_base)
				g.write('&((${ct}[]){')
				g.gen_expr_with_expected_type(arg_id, expected_base)
				g.write('})[0]')
			} else {
				g.write('&')
				g.gen_expr(arg_id)
			}
			return true
		}
	}
	if arg_node.kind != .prefix || arg_node.op != .amp || arg_node.children_count == 0 {
		return false
	}
	arg_type := g.usable_expr_type(arg_id)
	child_id := g.a.child(&arg_node, 0)
	child_type := g.usable_expr_type(child_id)
	child := g.a.node(child_id)
	if child.kind == .ident && g.current_param_is_mut(child.value)
		&& g.tc.c_type(child_type) == g.tc.c_type(expected_base) {
		// `&value` of an implicit `mut value T` parameter is a pointer value,
		// just as for a local T. Give the callee a temporary pointer slot.
		ct := g.tc.c_type(expected_base)
		g.write('&((${ct}[]){${g.local_decl_cname(child.value)}})[0]')
		return true
	}
	if child_type is types.Pointer && g.tc.c_type(child_type) == g.tc.c_type(expected_base) {
		return false
	}
	if g.tc.c_type(arg_type) != g.tc.c_type(expected_base) {
		return false
	}
	ct := g.tc.c_type(expected_base)
	g.write('&((${ct}[]){')
	g.gen_expr_with_expected_type(arg_id, expected_base)
	g.write('})[0]')
	return true
}

fn (mut g FlatGen) gen_lowered_mut_value_storage_arg(arg_id flat.NodeId, arg_node flat.Node, expected types.Type) bool {
	mut binding := arg_node
	if arg_node.kind == .prefix && arg_node.op in [.amp, .mul]
		&& arg_node.children_count == 1 {
		binding = g.a.child_node(&arg_node, 0)
	}
	if binding.kind == .ident {
		if value_type := g.local_indirect_value_type(binding.value) {
			clean_value := cgen_unalias_type(value_type)
			clean_expected := cgen_unalias_type(expected)
			if clean_value is types.Pointer && clean_expected is types.Pointer
				&& g.tc.c_type(clean_value) == g.tc.c_type(clean_expected) {
				// Borrowed loop bindings retain a pointer to the entry slot. A
				// pointer-valued entry passed as T* needs its stored pointer,
				// rather than the T** that permits replacing the map entry.
				g.write('(*${g.local_decl_cname(binding.value)})')
				return true
			}
		}
	}
	if arg_node.kind != .prefix || arg_node.op != .mul || arg_node.children_count != 1 {
		return false
	}
	child_id := g.a.child(&arg_node, 0)
	child := g.a.nodes[int(child_id)]
	// Mutable array iteration stores the value as `T*` and lowers an ordinary
	// expression to `*value`. In a source `mut value` argument the callee expects
	// that storage pointer itself, including when T is an interface value.
	if child.kind != .ident || !child.is_mut || !g.local_storage_is_pointer(child.value) {
		return false
	}
	if g.tc.c_type(g.usable_expr_type(arg_id)) != g.tc.c_type(expected) {
		return false
	}
	local_ct := g.local_storage_c_type(child.value) or { '' }
	expected_ct := g.tc.c_type(expected)
	if local_ct == '${expected_ct}*' {
		// `for mut item in []&T` stores the binding as `T**`. The lowered
		// `*item` is already the `T*` expected by a `mut T` parameter.
		g.gen_expr(arg_id)
	} else {
		g.gen_expr(child_id)
	}
	return true
}

fn (g &FlatGen) c_typedef_nil_call(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind != .call || node.children_count != 2 || g.c_typedef_cast_call_name(node).len == 0 {
		return false
	}
	arg := g.a.child_node(&node, 1)
	return arg.kind == .nil_literal
}

fn (g &FlatGen) spread_arg_child(arg_node flat.Node) ?flat.NodeId {
	if arg_node.kind == .prefix && arg_node.value == '...' && arg_node.children_count > 0 {
		return g.a.child(&arg_node, 0)
	}
	return none
}

// arg_is_pointer_const_for reports whether `arg_node` is a const holding a pointer as deep
// as `expected`. Such a const is stored as a C pointer, like a pointer global, so it is
// passed as is. A shallower one, like a `&T` const for a `&&T` param, still needs the
// address of a copy.
fn (g &FlatGen) arg_is_pointer_const_for(arg_node flat.Node, arg_type &types.Type, expected &types.Type) bool {
	return g.arg_is_const_ident(arg_node)
		&& cgen_type_pointer_depth(arg_type) == cgen_type_pointer_depth(expected)
}

fn (g &FlatGen) arg_is_const_ident(arg_node flat.Node) bool {
	if arg_node.kind == .selector {
		return g.const_ref_name_from_node(arg_node).len > 0
			|| g.const_type_for_arg_node(arg_node) != none
	}
	if arg_node.kind != .ident || arg_node.value.len == 0 {
		return false
	}
	if _ := g.current_param_type(arg_node.value) {
		return false
	}
	const_name := g.const_ref_name_for_ident(arg_node)
	if owner := g.tc.cur_scope.lookup_owner_id(arg_node.name_id()) {
		key := owner.storage_key()
		if !owner.belongs_to_scope(g.tc.file_scope) && key.len > 0
			&& (g.local_c_type_by_owner.contains(key) || g.local_raw_type_by_owner.contains(key)
				|| key in g.shadowed_global_locals) {
			return false
		}
	}
	if const_name.len > 0 {
		return true
	}
	if _ := g.const_ident_type(arg_node) {
		return true
	}
	return false
}

// find_prim_method resolves find prim method information for c.
fn (g &FlatGen) find_prim_method(method string) string {
	if 'u8.${method}' in g.tc.fn_param_types {
		return g.cname('u8.${method}')
	}
	if 'int.${method}' in g.tc.fn_param_types {
		return g.cname('int.${method}')
	}
	if 'i64.${method}' in g.tc.fn_param_types {
		return g.cname('i64.${method}')
	}
	if 'u32.${method}' in g.tc.fn_param_types {
		return g.cname('u32.${method}')
	}
	if 'u64.${method}' in g.tc.fn_param_types {
		return g.cname('u64.${method}')
	}
	return ''
}

// find_alias_method converts find alias method data for c.
fn (g &FlatGen) find_alias_method(target_id u32, method string) ?string {
	mut cache := g.alias_method_cache
	if !isnil(cache) {
		if cached := cache.get(target_id, method) {
			if cached.len > 0 {
				return cached
			}
			return none
		}
	}
	mut fallback := ''
	for registry_alias_id, alias_target_id in g.tc.type_aliases.ids {
		if alias_target_id != target_id {
			continue
		}
		alias := flat.source_type_name(registry_alias_id)
		alias_method := '${alias}.${method}'
		if alias_method !in g.tc.fn_param_types {
			if alias.contains('.') {
				short_method := '${alias.all_after_last('.')}.${method}'
				if short_method in g.tc.fn_param_types {
					if !isnil(cache) {
						cache.put(target_id, method, alias_method)
					}
					return alias_method
				}
			}
			continue
		}
		if alias.contains('.') {
			if !isnil(cache) {
				cache.put(target_id, method, alias_method)
			}
			return alias_method
		}
		if fallback.len == 0 {
			fallback = alias_method
		}
	}
	if fallback.len > 0 {
		if !isnil(cache) {
			cache.put(target_id, method, fallback)
		}
		return fallback
	}
	if !isnil(cache) {
		cache.put(target_id, method, '')
	}
	return none
}

// gen_sum_variant_arg emits sum variant arg output for c.
fn (mut g FlatGen) gen_sum_variant_arg(arg_id flat.NodeId, expected types.Type) bool {
	expected0 := expected
	mut expected_type := expected0
	if expected0 is types.Alias {
		expected_type = expected0.base_type
	}
	if expected_type is types.SumType {
		return false
	}
	if int(arg_id) >= 0 && int(arg_id) < g.a.nodes.len
		&& g.a.node(arg_id).kind in [.int_literal, .float_literal, .bool_literal, .char_literal,
			.string_literal, .string_interp] {
		// A literal has a builtin type and is never a sum value.
		return false
	}
	actual0 := types.unwrap_pointer(g.body_resolve_type(arg_id))
	mut actual := actual0
	if actual0 is types.Alias {
		actual = actual0.base_type
	}
	if actual !is types.SumType {
		return false
	}
	sum_type := actual as types.SumType
	sum_name_id := sum_type.source_type_id()
	variant_id := g.resolve_variant(sum_name_id, expected_type.source_type_id())
	variants := g.tc.sum_types.type_ids(sum_name_id) or { return false }
	if variant_id !in variants {
		return false
	}
	is_ptr_arg := g.body_resolve_type(arg_id) is types.Pointer
	variant_type := g.tc.parse_canonical_type(variant_id)
	erased := sum_pointer_needs_erased_storage(variant_type)
	if erased { g.write('((${g.value_c_type(variant_type)})((') }
	g.gen_expr(arg_id)
	if erased { g.write(')') }
	if is_ptr_arg {
		g.write('->')
	} else {
		g.write('.')
	}
	g.write(sum_field_name(flat.source_type_name(variant_id)))
	if erased { g.write('))') }
	return true
}

// clone_parallel_type_checker builds a per-worker TypeChecker for parallel codegen.
//
// During codegen the checker's lookup tables are READ-ONLY: cgen only ever assigns the
// scalar `cur_file`/`cur_module` fields, and the read paths it uses (expr_type, c_type,
// parse_type, resolve_type, cached_resolved_call) never write into the big maps — the only
// memoizing write is into `type_cache`, which is left nil here so workers take the uncached
// path. V maps and arrays are reference types, so the read-only tables are SHARED by
// reference (no `.clone()`), exactly like the already-shared `a` FlatAst. This avoids
// deep-copying the program-wide `expr_type_*`/`structs`/signature tables once per worker,
// which was the bulk of parallel cgen's extra RAM and serial setup time.
//
// Only genuinely per-worker mutable state is given its own copy: the scope chain (gen pushes
// child scopes) and `errors` (avoid a concurrent append race, though gen does not emit any).
fn (g &FlatGen) clone_parallel_type_checker() &types.TypeChecker {
	return g.tc.fork_for_parallel_codegen()
}

// bare_builtin_hook_forward_decls declares the hooks that builtin's `-freestanding`
// branches call. A bare builtin implementation (`-bare-builtin-dir`) provides them,
// so no V source declares them; without a prototype, clang 16+ and gcc 14 reject
// the calls as implicit function declarations.
fn (mut g FlatGen) bare_builtin_hook_forward_decls() {
	if 'freestanding' !in g.compile_defines {
		return
	}
	g.writeln('void bare_print(u8* buf, u64 len);')
	g.writeln('void bare_eprint(u8* buf, u64 len);')
	g.writeln('void bare_panic(string msg);')
	g.writeln('string bare_backtrace(void);')
	g.writeln('void* __malloc(size_t n);')
	g.writeln('void* __malloc_align(size_t n, size_t align);')
	g.writeln('void* __calloc(size_t nmemb, size_t size);')
	g.writeln('void __free(void* ptr);')
	g.writeln('void __exit(${g.int_ct} code);')
}

// forward_decls supports forward decls handling for FlatGen.
fn (mut g FlatGen) forward_decls() {
	items := g.ensure_fn_gen_items()
	if !g.scope_parallel_workers {
		mut forwarded_exports := []string{cap: g.a.export_fn_names.len}
		g.forward_decl_items(items, mut forwarded_exports)
	} else {
		g.forward_decl_batches(items, 0, items.len)
	}
	g.forward_decls_tail()
}

// forward_decl_batches emits the prototypes of `items[lo..hi]` in 1024-item
// batches on disposable checker forks and caches. `lo` must be a multiple of
// 1024, so that splitting the items over several generators keeps the batch
// boundaries (and the per-batch export deduplication) of a single pass.
fn (mut g FlatGen) forward_decl_batches(items []FlatFnGenItem, lo int, hi int) {
	mut forwarded_exports := []string{cap: g.a.export_fn_names.len}
	// Compiler-sized output is still only a few hundred KiB per 1024-item
	// batch. Amortize checker forks and map snapshots across that larger unit.
	for start := lo; start < hi; start += 1024 {
		end := if start + 1024 < hi { start + 1024 } else { hi }
		// Map lookups below can return batch-owned string values. Do not retain them after the
		// scratch arena is freed; duplicate compatible C prototypes across batches are harmless.
		forwarded_exports.clear()
		output_sb := g.sb
		master_tc := g.tc
		master_c_name_cache := g.c_name_cache
		mut master_concrete_optional_params := g.cur_concrete_optional_params.move()
		mut master_needed_optional_types := g.needed_optional_types.move()
		mut master_optional_pointer_struct_tags := g.optional_pointer_struct_tags.move()
		mut master_fn_ptr_types := g.fn_ptr_types.move()
		mut master_used_fn_ptr_types := g.used_fn_ptr_types.move()
		scratch_scope := cgen_worker_scope_begin(true)
		g.sb = strings.new_builder(16384)
		g.line_start = true
		g.tc = g.clone_parallel_type_checker()
		g.c_name_cache = &CNameCache{
			base: master_c_name_cache
		}
		// Memo-cache entries own strings allocated by this disposable batch, and
		// so do the maps holding them. Emit against batch-local caches, so that
		// nothing this arena owns is still reachable once it is freed.
		saved_lookup_caches := g.begin_scratch_lookup_caches()
		g.cur_concrete_optional_params = map[string]bool{}
		g.needed_optional_types = flat.TypeTextBindings{}
		g.optional_pointer_struct_tags = map[string]string{}
		g.fn_ptr_types = master_fn_ptr_types.clone()
		g.used_fn_ptr_types = map[string]bool{}
		g.forward_decl_items(items[start..end], mut forwarded_exports)
		mut batch_output := unsafe { g.sb.reuse_as_plain_u8_array() }
		cgen_worker_scope_leave(scratch_scope)
		g.sb = output_sb
		g.line_start = true
		g.tc = master_tc
		g.c_name_cache = master_c_name_cache
		g.restore_scratch_lookup_caches(saved_lookup_caches)
		g.cur_concrete_optional_params = master_concrete_optional_params.move()
		g.needed_optional_types = master_needed_optional_types.move()
		g.optional_pointer_struct_tags = master_optional_pointer_struct_tags.move()
		g.fn_ptr_types = master_fn_ptr_types.move()
		g.used_fn_ptr_types = master_used_fn_ptr_types.move()
		unsafe { g.sb.write_ptr(batch_output.data, batch_output.len) }
		unsafe { batch_output.free() }
		cgen_worker_scope_free(scratch_scope)
	}
}

// forward_decls_tail emits the runtime prototypes that follow the function
// prototypes in the scoped parallel forward declaration block.
fn (mut g FlatGen) forward_decls_tail() {
	g.bare_builtin_hook_forward_decls()
	if g.needs_no_main_runtime_init_caller() {
		storage := if g.cache_split { '' } else { 'static ' }
		g.writeln('${storage}void _vno_main_init_caller(void);')
	}
	if g.is_shared {
		g.writeln('void _vcleanup(void);')
		g.writeln('void _vinit_caller(void);')
		g.writeln('void _vcleanup_caller(void);')
	}
	g.writeln('')
}

fn (mut g FlatGen) forward_decl_items(items []FlatFnGenItem, mut forwarded_exports []string) {
	for item in items {
		node := g.a.nodes[int(item.node_id)]
		// The entry `main` becomes the C `main()` and needs no prototype, but under
		// `-d no_main` it is renamed to an ordinary symbol (`main__main`) that other
		// functions can call, so it must be forward-declared like any other function.
		if is_main_fn_in_main_module(item.module, node.value) && g.test_files.len == 0
			&& !g.suppress_main {
			continue
		}
		qfn := item.c_name
		if qfn in forwarded_exports {
			continue
		}
		g.tc.cur_file = item.file
		g.tc.cur_module = item.module
		ret_type := g.fn_node_return_type(node, item.module)
		object_export_linkage := g.begin_object_export_linkage(qfn)
		// Looked up once for both uses below: the lookup builds the dotted name.
		mut has_export := false
		mut export_name := ''
		if found_export := g.export_fn_name_in_module(item.module, node.value) {
			has_export = true
			export_name = found_export
		}
		if has_export && export_name == qfn {
			g.write(g.exported_symbol_attribute())
		}
		g.write_forward_noreturn(item.node_id, item.module)
		// Keep the prototype consistent with the definition for firmware
		// attributes; both are valid on a C declaration.
		g.write(g.fn_decl_naked_prefix(item.node_id))
		if section := g.fn_decl_section_c_attribute(item.node_id) {
			g.write('__attribute__((${section})) ')
		}
		g.write(g.fn_return_type_name(ret_type))
		g.write(' ')
		g.write(g.fn_node_callconv_prefix(node))
		g.write_macro_safe_v_function_name(qfn)
		g.write('(')
		g.write_fn_node_params(node)
		g.writeln(');')
		g.end_object_export_linkage(object_export_linkage)
		if !g.object_file_mode && has_export {
			if export_name != qfn && export_name !in forwarded_exports {
				forwarded_exports << export_name
				g.write(g.exported_symbol_attribute())
				g.write(g.export_wrapper_return_c_type(node, item.module, ret_type))
				g.write(' ')
				g.write(g.fn_node_callconv_prefix(node))
				g.write_macro_safe_v_function_name(export_name)
				g.write('(')
				g.write_export_wrapper_params(node, item.module)
				g.writeln(');')
			}
		}
	}
}

fn (mut g FlatGen) cached_header_forward_decls() {
	mut cur_file := ''
	mut cur_module := ''
	mut items := []FlatFnGenItem{}
	for node_idx in g.top_level_nodes() {
		node := g.a.nodes[node_idx]
		if node.kind == .file {
			cur_file = node.value
			cur_module = ''
			continue
		}
		if node.kind == .module_decl {
			cur_module = node.value
			continue
		}
		if node.kind != .fn_decl || !cur_file.ends_with('.vh') {
			continue
		}
		if cur_module == 'builtin' && node.value == 'u8.vbytes' {
			continue
		}
		// Most cached functions are declaration-only nodes (`is_mut` is the parser's
		// header marker). A small subset retains its source body so the warm pass can
		// recreate generic specializations. Their ordinary concrete symbol still lives
		// in the cached object and can be called by a program-generated interface
		// dispatch, so it needs the same extern prototype. Open generic declarations
		// have no concrete C symbol of their own.
		if !node.is_mut && (node.generic_params().len > 0 || node.value.contains('[')) {
			continue
		}
		symbol := g.fn_c_name_in_module(cur_module, node.value)
		if g.cache_decl_demand && !g.cache_decl_refs[symbol] {
			continue
		}
		items << FlatFnGenItem{
			node_id: flat.NodeId(node_idx)
			file:    cur_file
			module:  cur_module
			c_name:  symbol
		}
	}
	items.sort(a.c_name < b.c_name)
	mut forwarded := map[string]bool{}
	for item in items {
		qfn := item.c_name
		if forwarded[qfn] {
			continue
		}
		forwarded[qfn] = true
		node := g.a.nodes[int(item.node_id)]
		g.tc.cur_file = item.file
		g.tc.cur_module = item.module
		ret_type := g.fn_node_return_type(node, item.module)
		object_export_linkage := g.begin_object_export_linkage(qfn)
		g.write_forward_noreturn(item.node_id, item.module)
		g.write(g.fn_return_type_name(ret_type))
		g.write(' ')
		g.write(g.fn_node_callconv_prefix(node))
		g.write_macro_safe_v_function_name(qfn)
		g.write('(')
		g.write_fn_node_params(node)
		g.writeln(');')
		g.end_object_export_linkage(object_export_linkage)
	}
	if forwarded.len > 0 {
		g.writeln('')
	}
}

struct CExternForwardDecl {
	node_idx    int
	file        string
	module_name string
	specificity int
}

// emit_c_runtime_declarations declares dependencies of generated inline helpers
// from the same bodyless V bindings used by ordinary C calls.
fn (mut g FlatGen) emit_c_runtime_declarations(required []string) {
	if isnil(g.a) || isnil(g.tc) {
		return
	}
	file := g.tc.cur_file
	mod := g.tc.cur_module
	defer {
		g.tc.cur_file = file
		g.tc.cur_module = mod
	}
	// Match ordinary extern declaration selection when a program supplies a more
	// specific view than builtin's fallback, such as its own C.CloseHandle(int).
	mut decls := map[string]CExternForwardDecl{}
	mut names := []string{}
	for idx in g.top_level_nodes() {
		node := g.a.nodes[idx]
		if node.kind == .file {
			g.tc.cur_file = node.value
			g.tc.cur_module = 'main'
		} else if node.kind == .module_decl {
			g.tc.cur_module = node.value
		} else if node.kind == .c_fn_decl {
			raw_name := node.value.trim_string_left('C.')
			if raw_name !in required {
				continue
			}
			name := g.c_decl_abi_names['C.${raw_name}'] or { raw_name }
			if name in g.inlined_c_declared_fns {
				continue
			}
			if name !in decls {
				names << name
			}
			program_decl_priority := if g.cache_program_files[g.tc.cur_file] { 1000 } else { 0 }
			specificity := program_decl_priority + c_extern_decl_specificity(g.a, node)
			if name !in decls || specificity > decls[name].specificity {
				decls[name] = CExternForwardDecl{
					node_idx:    int(idx)
					file:        g.tc.cur_file
					module_name: g.tc.cur_module
					specificity: specificity
				}
			}
		}
	}
	for name in names {
		decl := decls[name]
		g.tc.cur_file = decl.file
		g.tc.cur_module = decl.module_name
		g.writeln(g.cpp_c_linkage(g.c_extern_decl_line(g.a.nodes[decl.node_idx], name)))
		g.inlined_c_declared_fns[name] = true
	}
}

fn (mut g FlatGen) c_extern_forward_decls() {
	if g.native_function_aliases.len > 0 { g.writeln('#define V3CACHE_NATIVE_BINDINGS 1') }
	// Writing the declarations adds no C directive. Answer the directive scan
	// once instead of several times for every declaration.
	g.extern_decls_system_libc = if g.c_directives_use_system_libc() { i8(2) } else { i8(1) }
	defer {
		g.extern_decls_system_libc = 0
	}
	mut cur_module := 'main'
	mut cur_file := ''
	mut decls := map[string]CExternForwardDecl{}
	mut names := []string{}
	referenced_c_externs := g.c_extern_referenced_symbols()
	// file/module/c_fn_decl nodes only occur at the top level: iterate the
	// checker's top-level index for the range it covers, then scan only the
	// transform-appended tail.
	use_idx := !isnil(g.tc) && g.tc.top_level_idx.len > 0
	idx_count := if use_idx { g.tc.top_level_idx.len } else { 0 }
	tail_start := if use_idx { g.tc.top_level_idx_nodes_len } else { 0 }
	// The collect scan recorded every node of the kinds handled below, in AST
	// order. When it ran, walk its entries for the tail instead of every
	// transform-appended node.
	tail_from_index := g.type_metadata_nodes_ready && g.top_level_node_ids.len > 0
	tail_ids := if tail_from_index {
		g.top_level_node_ids[first_node_id_at_or_after(g.top_level_node_ids, tail_start)..]
	} else {
		[]i32{}
	}
	tail_count := if tail_from_index { tail_ids.len } else { g.a.nodes.len - tail_start }
	total := idx_count + tail_count
	for k in 0 .. total {
		i := if k < idx_count {
			g.tc.top_level_idx[k]
		} else if tail_from_index {
			int(tail_ids[k - idx_count])
		} else {
			tail_start + (k - idx_count)
		}
		node := g.a.nodes[i]
		kind_id := node_kind_id(node)
		if kind_id == 77 {
			cur_file = node.value
			cur_module = 'main'
			g.tc.cur_file = cur_file
			g.tc.cur_module = cur_module
			continue
		}
		if kind_id == 73 {
			cur_module = node.value
			g.tc.cur_file = cur_file
			g.tc.cur_module = cur_module
			continue
		}
		if kind_id != 76 {
			continue
		}
		raw_name := if node.value.starts_with('C.') { node.value } else { 'C.${node.value}' }
		raw_cfn := g.cname(raw_name)
		mapped_cfn := g.c_decl_abi_names[raw_name] or {
			g.c_decl_abi_names[qualify_name_in_module(cur_module, node.value.trim_string_left('C.'))] or {
				raw_cfn
			}
		}
		cfn := g.c_extern_export_name(mapped_cfn)
		shared_runtime_extern := g.needs_shared_runtime && cfn in c_shared_runtime_extern_symbols
		if g.has_used_fn_filter() && !(g.needs_thread_runtime
			&& cfn in c_spawn_runtime_extern_symbols) && !shared_runtime_extern
			&& !g.used_fn_contains(raw_name) && !g.used_fn_contains(raw_cfn)
			&& !g.used_fn_contains(cfn) && !referenced_c_externs[raw_name]
			&& !(cur_module !in ['main', 'builtin']
				&& g.used_fn_contains('${cur_module}.${node.value}'))
			&& !referenced_c_externs[raw_cfn] && !referenced_c_externs[cfn] {
			continue
		}
		forced_extern := g.c_extern_forced_decls[raw_name] || g.c_extern_forced_decls[raw_cfn]
			|| g.c_extern_forced_decls[cfn]
		if !g.is_native_function_alias(cfn) && !forced_extern && !g.should_emit_c_extern_decl_from_file(cfn, cur_file, cur_module) {
			continue
		}
		if cfn == 'syscall' {
			g.libc_compat_fns[c_libc_compat_syscall_decl_key] = true
		}
		g.tc.cur_file = cur_file
		g.tc.cur_module = cur_module
		if cfn !in decls {
			names << cfn
		}
		program_decl_priority := if g.cache_program_files[cur_file] {
			1000
		} else {
			0
		}
		specificity := program_decl_priority + c_extern_decl_specificity(g.a, node)
		if cfn !in decls || specificity > decls[cfn].specificity {
			decls[cfn] = CExternForwardDecl{
				node_idx:    i
				file:        cur_file
				module_name: cur_module
				specificity: specificity
			}
		}
	}
	names.sort()
	for name in names {
		decl := decls[name]
		g.tc.cur_file = decl.file
		g.tc.cur_module = decl.module_name
		node := g.a.nodes[decl.node_idx]
		if g.is_native_function_alias(name) {
			original_name := name['v_native_bridge_'.len..]
			g.writeln('#ifdef V3CACHE_NATIVE_OWNER')
			if g.c_extern_forced_decls[original_name] || g.c_extern_forced_decls['C.' + original_name]
				|| g.should_emit_c_extern_decl_from_file(original_name, decl.file, decl.module_name) {
				g.writeln(g.cpp_c_linkage(g.c_extern_decl_line(node, original_name)))
			}
			// Generic and inline V support in the owner can call the pointer before
			// its definition. Let the native compiler supply that declaration's type.
			g.writeln('extern __typeof__(&' + original_name + ') ' + name + ';')
			g.writeln('#else')
			g.writeln(g.cpp_c_linkage('extern ' + g.c_extern_decl_line(node, '(*' + name + ')')))
			g.writeln('#endif')
			continue
		}
		line := g.cpp_c_linkage(c_macro_safe_extern_decl(name, g.c_extern_decl_line(node, name)))
		if g.c_extern_decl_is_cached_object_fallback(name) {
			g.writeln('#ifndef V3CACHE_PROGRAM_UNIT')
			g.writeln(line)
			g.writeln('#endif')
		} else if (name == 'task_info' || name == 'mach_task_self')
			&& g.c_directives_use_system_libc() {
			if g.output_cross_c {
				// Portable C includes <mach/mach.h> for these on Apple targets (see
				// emit_preserved_c_directives). Elsewhere there is no `task_t`, and
				// their calls are compiled out.
				continue
			}
			g.writeln('#ifndef __APPLE__')
			g.writeln(line)
			g.writeln('#endif')
		} else if g.headerless_compiler_bootstrap() && c_is_winapi_calling_convention_symbol(name) {
			// The portable snapshot defines SDK types such as DWORD only for Windows,
			// and calls the Win32 API only from `$if windows` code, which is
			// `#if defined(_WIN32)` there.
			g.writeln('#ifdef _WIN32')
			g.writeln(line)
			g.writeln('#endif')
		} else {
			g.writeln(line)
		}
	}
	if names.len > 0 {
		g.writeln('')
	}
}

// first_node_id_at_or_after returns the position of the first id >= `start` in
// the ascending `ids`, or ids.len.
fn first_node_id_at_or_after(ids []i32, start int) int {
	mut lo := 0
	mut hi := ids.len
	for lo < hi {
		mid := (lo + hi) / 2
		if int(ids[mid]) < start {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	return lo
}

fn c_extern_decl_specificity(a &flat.FlatAst, node flat.Node) int {
	mut score := c_extern_type_specificity(node.typ)
	for i in 0 .. node.children_count {
		param := a.child_node(&node, i)
		if param.kind == .param {
			score += c_extern_type_specificity(param.typ)
		}
	}
	return score
}

fn c_extern_type_specificity(raw_type_id u32) int {
	mut clean := raw_type_id
	mut shape := flat.source_type_shape(clean)
	if shape.has(.padded) {
		clean = flat.source_type_syntax(clean).trimmed()
		shape = flat.source_type_shape(clean)
	}
	if shape.has(.mutable_type) {
		clean = flat.source_type_syntax(flat.source_type_syntax(clean).raw_base()).trimmed()
		shape = flat.source_type_shape(clean)
	}
	if clean == 0 || clean == flat.source_type_void {
		return 0
	}
	if clean in [flat.source_type_voidptr, flat.source_type_byteptr, flat.source_type_charptr] {
		return 1
	}
	if shape.has(.pointer) {
		return 3
	}
	return 2
}

fn (mut g FlatGen) c_extern_referenced_symbols() map[string]bool {
	if g.c_extern_refs_ready {
		return g.c_extern_refs
	}
	mut refs := map[string]bool{}
	for item in g.ensure_fn_gen_items() {
		g.collect_c_extern_referenced_symbols_from_node(item.node_id, mut refs)
	}
	if g.test_files.len == 0 && !g.has_entry_main() {
		for stmt in g.top_level_stmts() {
			g.collect_c_extern_referenced_symbols_from_node(stmt.id, mut refs)
		}
	}
	g.c_extern_refs = refs.move()
	g.c_extern_refs_ready = true
	return g.c_extern_refs
}

@[inline]
fn (g &FlatGen) collect_c_extern_referenced_symbols_from_node(id flat.NodeId, mut refs map[string]bool) {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return
	}
	// Symbol collection does not grow the AST, so recursive calls can borrow nodes.
	node := unsafe { &g.a.nodes[int(id)] }
	g.collect_c_extern_referenced_symbols_in(node, mut refs)
}

@[direct_array_access]
fn (g &FlatGen) collect_c_extern_referenced_symbols_in(node &flat.Node, mut refs map[string]bool) {
	if node.kind == .ident {
		if node.value.len > 1 && node.value[0] == `C` && node.value[1] == `.` {
			g.collect_c_extern_ref_from_node_into(node, mut refs)
		}
	} else if node.kind == .selector && node.children_count > 0 && node.value.len > 0 {
		g.collect_c_extern_ref_from_node_into(node, mut refs)
	}
	if node.children_count <= 0 {
		return
	}
	// Visit the children that `g.a.child` would return; out-of-range slots are empty there.
	// The walk never grows the AST, so its arrays can be read through local headers.
	children := g.a.children
	nodes := g.a.nodes
	mut start := int(node.children_start)
	mut end := start + int(node.children_count)
	if start < 0 {
		start = 0
	}
	if end > children.len {
		end = children.len
	}
	for i in start .. end {
		child_id := int(children[i])
		if child_id < 0 || child_id >= nodes.len {
			continue
		}
		child := unsafe { &nodes[child_id] }
		// A leaf that is not an identifier can neither name C nor reach a node that does.
		if child.children_count <= 0 && child.kind != .ident {
			continue
		}
		g.collect_c_extern_referenced_symbols_in(child, mut refs)
	}
}

fn (mut g FlatGen) collect_c_extern_ref_from_node(node &flat.Node) {
	g.collect_c_extern_ref_from_node_into(node, mut g.c_extern_refs)
}

fn (g &FlatGen) collect_c_extern_ref_from_node_into(node &flat.Node, mut refs map[string]bool) {
	// Only a `C.` name refers to C: a bare name, even `v_filelock_lock`, is a V function.
	if node.kind == .ident && node.value.starts_with('C.') {
		raw_name := node.value
		raw_cfn := g.cname(raw_name)
		refs[raw_name] = true
		refs[raw_cfn] = true
		refs[g.c_extern_export_name(raw_cfn)] = true
	}
	if node.kind == .selector && node.children_count > 0 && node.value.len > 0 {
		base_id := g.a.child(node, 0)
		if int(base_id) >= 0 {
			base := g.a.node(base_id)
			if base.kind == .ident && base.value == 'C' {
				raw_name := 'C.${node.value}'
				raw_cfn := g.cname(raw_name)
				refs[raw_name] = true
				refs[raw_cfn] = true
				refs[g.c_extern_export_name(raw_cfn)] = true
			}
		}
	}
}

fn (mut g FlatGen) preseed_c_extern_fn_ptr_types() {
	referenced := g.c_extern_referenced_symbols()
	g.preseed_c_extern_fn_ptr_types_with_filter(referenced, true)
}

fn (mut g FlatGen) preseed_all_c_extern_fn_ptr_types() {
	g.preseed_c_extern_fn_ptr_types_with_filter(map[string]bool{}, false)
}

fn (mut g FlatGen) preseed_c_extern_fn_ptr_types_with_filter(referenced map[string]bool, filter_used bool) {
	// Preseeding adds no C directive: answer the directive scan of
	// should_emit_c_extern_decl once, not once for every declaration.
	previous_system_libc := g.extern_decls_system_libc
	if previous_system_libc == 0 {
		g.extern_decls_system_libc = if g.c_directives_use_system_libc() { i8(2) } else { i8(1) }
	}
	defer {
		g.extern_decls_system_libc = previous_system_libc
	}
	for i in g.top_level_nodes() {
		node := g.a.nodes[i]
		if node_kind_id(node) != 76 {
			continue
		}
		raw_name := if node.value.starts_with('C.') { node.value } else { 'C.${node.value}' }
		raw_cfn := g.cname(raw_name)
		mapped_cfn := g.c_decl_abi_names[raw_name] or {
			g.c_decl_abi_names[g.cname(raw_name)] or { raw_cfn }
		}
		cfn := g.c_extern_export_name(mapped_cfn)
		shared_runtime_extern := g.needs_shared_runtime && cfn in c_shared_runtime_extern_symbols
		if filter_used && g.has_used_fn_filter() && !(g.needs_thread_runtime
			&& cfn in c_spawn_runtime_extern_symbols) && !shared_runtime_extern
			&& !g.used_fn_contains(raw_name) && !g.used_fn_contains(raw_cfn)
			&& !g.used_fn_contains(cfn) && !referenced[raw_name] && !referenced[raw_cfn]
			&& !referenced[cfn] {
			continue
		}
		if !g.should_emit_c_extern_decl(cfn) {
			continue
		}
		ret_type := g.parse_node_type(&node)
		// Register the C-ABI fn-pointer variants (int kept as C int) that the extern
		// declaration will reference, so parallel workers see the same typedefs; fall
		// back to the ordinary preseed for non-interop types.
		if _ := g.c_extern_interop_type_name(ret_type) {
		} else {
			g.preseed_fn_ptr_type(ret_type)
		}
		for j in 0 .. node.children_count {
			param_id := g.a.child(&node, j)
			p := g.a.node(param_id)
			if p.kind != .param {
				continue
			}
			raw_typ_id := if p.typ != 0 { p.typ } else { p.source_value_id() }
			raw_typ := flat.source_type_name(raw_typ_id)
			if raw_typ.len == 0 || flat.source_type_shape(raw_typ_id).has(.variadic) {
				continue
			}
			pt := g.tc.parse_type(raw_typ_id)
			if _ := g.c_extern_interop_type_name(pt) {
			} else {
				g.preseed_fn_ptr_type(pt)
			}
		}
	}
}

const c_spawn_runtime_extern_symbols = {
	'pthread_attr_destroy':      true
	'pthread_attr_init':         true
	'pthread_attr_setstacksize': true
	'pthread_create':            true
	'pthread_join':              true
}

const c_shared_runtime_extern_symbols = {
	'pthread_rwlock_rdlock':         true
	'pthread_rwlock_wrlock':         true
	'pthread_rwlock_unlock':         true
	'pthread_rwlockattr_init':       true
	'pthread_rwlockattr_setkind_np': true
	'pthread_rwlock_init':           true
	'pthread_rwlockattr_destroy':    true
}

const c_cache_macro_sensitive_extern_symbols = {
	'exp':   true
	'exp2':  true
	'log10': true
	'log1p': true
	'log2':  true
	'logb':  true
	'logf':  true
	'powf':  true
	'sqrtf': true
	'tanf':  true
}

// c_macro_safe_extern_decl protects function prototypes from same-named
// function-like macros, including tgmath and the Linux cross-bootstrap pipe2 adapter.
// Any program that includes a header pulling in <tgmath.h> hits this, not just
// cache-split builds — notably gg's `gg_darwin.m` (Objective-C/Metal) brings it in,
// so the parenthesized form must be emitted unconditionally. `(exp)(x)` is plain C
// that calls the function and is inert when no such macro is present.
fn c_macro_safe_extern_decl(cfn string, declaration string) string {
	if cfn !in c_cache_macro_sensitive_extern_symbols && cfn != 'v_os_process_pipe_cloexec_cross' {
		return declaration
	}
	return declaration.replace_once('${cfn}(', '(${cfn})(')
}

fn (g &FlatGen) should_emit_c_extern_decl(cfn string) bool {
	if g.is_native_function_alias(cfn) { return true }
	if cfn.contains('.') {
		return false
	}
	if cfn in ['va_arg', 'va_start', 'va_end', 'va_copy'] {
		return false
	}
	if g.target.os == 'windows' && g.c_directives_use_system_libc()
		&& ((cfn in c_winapi_extern_symbols && !cfn.starts_with('Sym') && cfn != 'BCryptGenRandom')
			|| cfn in c_windows_h_inline_symbols) {
		// The headed Windows preamble loads windows.h. Its exact SDK types own
		// these declarations, even when a bodyless V view lives in another file.
		return false
	}
	// Only some units include winsock2.h; the others still need V's prototype.
	if g.target.os == 'windows' && cfn in c_winsock2_extern_symbols
		&& g.c_directives_use_system_libc() && g.c_unit_includes_winsock2() {
		return false
	}
	// Compiler builtins (`__atomic_fetch_add`, `__builtin_expect`, `__sync_*`)
	// are provided by the C compiler itself; clang rejects a prototype for them.
	if cfn.starts_with('__atomic_') || cfn.starts_with('__builtin_') || cfn.starts_with('__sync_') {
		return false
	}
	if g.target_libc_headers && c_target_libc_header_declares(cfn) {
		return false
	}
	if cfn in ['sem_destroy', 'sem_init', 'sem_post', 'sem_timedwait', 'sem_trywait', 'sem_wait']
		&& g.target.os in ['linux', 'android', 'termux', 'freebsd', 'openbsd']
		&& g.c_directives_use_system_libc() {
		return false
	}
	if cfn in c_system_libc_preamble_declared_fns && g.c_directives_use_system_libc() {
		return false
	}
	if cfn in c_manual_stdlib_declared_fns && g.c_directives_use_system_libc() {
		return false
	}
	if g.cache_split && g.c_directives_use_system_libc()
		&& cfn in c_cache_system_header_declared_fns {
		return false
	}
	if cfn in c_preamble_declared_extern_symbols && g.c_directives_use_system_libc() {
		if g.needs_shared_runtime && cfn in c_shared_runtime_extern_symbols {
			return true
		}
		return false
	}
	// `puts` is supplied by <stdio.h> in system-libc units, but a warm
	// header-only cache pass can legitimately use the standalone preamble.
	// Keep the user's declaration in that headerless program unit.
	if cfn == 'puts' && !g.c_directives_use_system_libc() {
		return true
	}
	if cfn in c_libc_compat_extern_symbols {
		return cfn == 'sendfile' && !g.c_directives_use_system_libc()
	}
	if cfn in c_static_helper_symbols {
		return false
	}
	if cfn in g.inlined_c_fns {
		if g.cache_split && cfn in g.cache_omitted_c_fns && cfn !in g.inlined_c_declared_fns && cfn !in g.inlined_c_active_macros {
			return true
		}
		return false
	}
	if cfn in g.inlined_c_declared_fns || cfn in g.inlined_c_active_macros {
		return false
	}
	return true
}

const c_manual_stdlib_declared_fns = {
	'_aligned_free':    true
	'_aligned_malloc':  true
	'_aligned_realloc': true
	'_fileno':          true
	'_fseeki64':        true
	'_pclose':          true
	'_vscprintf':       true
	'_vsnprintf_s':     true
	'_wfopen':          true
	'_wfreopen':        true
	'_wgetenv':         true
	'_wpopen':          true
	'_wputenv':         true
	'_wremove':         true
	'abs':              true
	'aligned_alloc':    true
	'atexit':           true
	'atof':             true
	'atoi':             true
	'calloc':           true
	'clearerr':         true
	'exit':             true
	'fclose':           true
	'fdopen':           true
	'feof':             true
	'ferror':           true
	'fflush':           true
	'fgetc':            true
	'fgetpos':          true
	'fgets':            true
	'fileno':           true
	'fopen':            true
	'fprintf':          true
	'fputs':            true
	'fread':            true
	'free':             true
	'freopen':          true
	'freopen_s':        true
	'fseek':            true
	'fseeko':           true
	'ftell':            true
	'fwrite':           true
	'getc':             true
	'getchar':          true
	'getenv':           true
	'getline':          true
	'malloc':           true
	'memchr':           true
	'memcmp':           true
	'memcpy':           true
	'memmem':           true
	'memmove':          true
	'mempcpy':          true
	'memset':           true
	'mkstemp':          true
	'pclose':           true
	'perror':           true
	'popen':            true
	'posix_memalign':   true
	'printf':           true
	'putchar':          true
	'puts':             true
	'qsort':            true
	'rand':             true
	'realloc':          true
	'realpath':         true
	'remove':           true
	'rename':           true
	'rewind':           true
	'scanf':            true
	'setenv':           true
	'setbuf':           true
	'setvbuf':          true
	'snprintf':         true
	'sprintf':          true
	'srand':            true
	'sscanf':           true
	'strcasecmp':       true
	'strchr':           true
	'strcmp':           true
	'strdup':           true
	'strerror':         true
	'strlen':           true
	'strncasecmp':      true
	'strncmp':          true
	'strrchr':          true
	'strstr':           true
	'strtod':           true
	'system':           true
	'ungetc':           true
	'unsetenv':         true
	'va_arg':           true
	'va_copy':          true
	'va_end':           true
	'va_start':         true
	'vfprintf':         true
	'vsnprintf':        true
}

// c_target_libc_header_declares reports whether one of the headers included by
// -target-libc-headers owns the declaration. V declarations are only an
// approximation of a C signature, so emitting them beside the real declaration
// can conflict over qualifiers, typedefs, or platform-specific integer widths.
fn c_target_libc_header_declares(cfn string) bool {
	return cfn in c_manual_stdlib_declared_fns || cfn.starts_with('pthread_')
		|| cfn in c_target_libc_additional_declared_fns
		|| cfn in c_target_libc_posix_declared_fns
}

const c_target_libc_additional_declared_fns = {
	'__error':               true
	'__errno':               true
	'__errno_location':      true
	'___errno':              true
	'_errno':                true
	'_errnop':               true
	'__get_errno_ptr':       true
	'acos':                  true
	'atomic_thread_fence':   true
	'ceil':                  true
	'ceilf':                 true
	'clock':                 true
	'clock_gettime':         true
	'clock_gettime_nsec_np': true
	'cos':                   true
	'cosf':                  true
	'exp':                   true
	'exp2':                  true
	'fabs':                  true
	'floor':                 true
	'floorf':                true
	'fmod':                  true
	'gmtime':                true
	'gmtime_r':              true
	'ldexp':                 true
	'localtime':             true
	'localtime_r':           true
	'log':                   true
	'log1p':                 true
	'log10':                 true
	'log2':                  true
	'logb':                  true
	'logf':                  true
	'mktime':                true
	'nanosleep':             true
	'pow':                   true
	'powf':                  true
	'sin':                   true
	'sinf':                  true
	'sqrt':                  true
	'sqrtf':                 true
	'strftime':              true
	'tan':                   true
	'tanf':                  true
	'time':                  true
	'timegm':                true
	'timespec_get':          true
}

// c_target_libc_posix_declared_fns contains declarations owned by <dirent.h>,
// <fcntl.h>, <signal.h>, <sys/stat.h>, <sys/time.h>, and <unistd.h> in target-header mode.
const c_target_libc_posix_declared_fns = {
	'_exit':        true
	'access':       true
	'alarm':        true
	'chdir':        true
	'chmod':        true
	'chown':        true
	'close':        true
	'dup':          true
	'dup2':         true
	'execlp':       true
	'execve':       true
	'execvp':       true
	'fcntl':        true
	'fork':         true
	'ftruncate':    true
	'getcwd':       true
	'getegid':      true
	'geteuid':      true
	'getgid':       true
	'gethostname':  true
	'getlogin':     true
	'getpgid':      true
	'getpgrp':      true
	'getpid':       true
	'getppid':      true
	'gettimeofday': true
	'getuid':       true
	'isatty':       true
	'kill':         true
	'link':         true
	'lstat':        true
	'mkdir':        true
	'open':         true
	'opendir':      true
	'pipe':         true
	'pread':        true
	'raise':        true
	'read':         true
	'readdir':      true
	'readlink':     true
	'rmdir':        true
	'setpgid':      true
	'sigaction':    true
	'sigaddset':    true
	'sigemptyset':  true
	'sigismember':  true
	'signal':       true
	'sigpending':   true
	'sigprocmask':  true
	'sigtimedwait': true
	'sleep':        true
	'symlink':      true
	'syscall':      true
	'sysconf':      true
	'tcgetpgrp':    true
	'tcsetpgrp':    true
	'unlink':       true
	'usleep':       true
	'write':        true
}

fn (g &FlatGen) c_extern_decl_is_cached_object_fallback(cfn string) bool {
	return g.cache_split && cfn in g.inlined_c_fns && cfn in g.cache_omitted_c_fns
		&& cfn !in g.inlined_c_declared_fns && cfn !in g.inlined_c_active_macros
}

// c_extern_decl_has_no_header mirrors the V1 backend's rule for deciding whether a
// `fn C.foo` declaration still needs a generated prototype. V3 does not parse C
// headers, so a V declaration is only ever an approximation of the real signature:
// `&char` cannot express `const char*`, and a typedef'd `Window` or `Status` cannot
// be spelled at all. Emitting one next to the header that already declares the
// symbol is therefore a `conflicting types` error waiting to happen (sokol, stb,
// fontstash and Xlib all hit it). A prototype is only needed where no header can
// supply one: the declaring file links a C source/object directly, or its module
// links a C library without including anything.
fn (g &FlatGen) c_extern_decl_has_no_header(source_file string, module_name string) bool {
	if g.files_with_c_includes[source_file] {
		return false
	}
	// On a freestanding target V does not drive the C build: the project compiles
	// and links the generated C itself, so `#flag`/`#include` say nothing about
	// which objects a `fn C.xxx` will be resolved from. A missing prototype is a
	// hard error there, while one the project's own header also declares is
	// harmless, so a file that includes no C header of its own gets the prototype.
	if g.target_libc_headers {
		return true
	}
	if g.files_linking_c_sources[source_file] {
		return true
	}
	// A `#postinclude` lands after every declaration and call site in the unit, so it
	// can never be the declaration they use; without a prototype they would compile to
	// an implicit declaration.
	if g.files_with_c_postincludes[source_file] {
		return true
	}
	return g.mods_with_c_libs[module_name] && module_name !in g.mods_with_c_includes
}

// c_errno_accessor_fns are the per-libc functions behind the `errno` macro that builtin
// binds (cfns.c.v). A libc declares exactly one of them, in its own <errno.h>.
const c_errno_accessor_fns = ['__errno', '___errno', '__errno_location', '__error', '__get_errno_ptr',
	'_errno', '_errnop']

// compiler_native_helper_c_name reports whether `name` is one of the private helpers
// exported by the compiler's own shipped native objects (bench, diagserver, run
// signals, module cache and worker threads). It lists them explicitly: other `v_`
// names in vlib are ordinary bindings, which headers may declare with their own types.
fn compiler_native_helper_c_name(name string) bool {
	return name.starts_with('v_bench_') || name.starts_with('v_run_signals_')
		|| name.starts_with('v_modulecache_') || name.starts_with('v_win_thread_')
		|| name in ['v_linux_parent_death_signal', 'v_linux_memory_file', 'v_linux_name_worker',
			'v_pthread_zero', 'v_pthread_create_with_stack', 'v_pthread_is_current']
}

fn (g &FlatGen) should_emit_c_extern_decl_from_file(cfn string, source_file string, module_name string) bool {
	// A target that supplies its libc headers declares its errno accessor itself. Restated
	// with V's `&i32` it conflicts wherever int32_t is `long` (newlib on arm-none-eabi:
	// `int *__errno(void)` against `long *__errno(void)`).
	if g.target_libc_headers && cfn in c_errno_accessor_fns {
		return false
	}
	// builtin/cfns.c.v declares the static vschannel helper supplied by its C header.
	// A user C.request declaration is unrelated and follows the normal header checks.
	if cfn == 'request' {
		original := if !isnil(g.a) {
			g.a.cached_header_sources[source_file] or { source_file }
		} else {
			source_file
		}
		// A cached builtin header represents the whole bundle, so its recorded
		// source can be array.v rather than the original cfns.c.v declaration.
		if original.replace('\\', '/').ends_with('/builtin/cfns.c.v')
			|| (module_name == 'builtin' && g.c_source_file_is_in_vlib(original)) {
			return false
		}
	}
	if g.target.os == 'vinix' {
		normalized_root := g.compiler_vroot.replace('\\', '/').trim_right('/')
		if vlib_relative_source_path(normalized_root, source_file) == none {
			if cfn.starts_with('__builtin_') {
				return false
			}
			if cfn in ['text_start', 'text_end', 'rodata_start', 'rodata_end', 'data_start', 'data_end',
				'interrupt_thunks'] {
				return false
			}
		}
	}
	if !g.should_emit_c_extern_decl(cfn) {
		return false
	}
	if g.files_linking_c_sources[source_file]
		&& ((g.c_source_file_is_in_vlib(source_file)
			&& (compiler_native_helper_c_name(cfn) || cfn.starts_with('v_runtime_')
				|| cfn.starts_with('v_time_') || cfn.starts_with('v_builtin_')
				|| cfn.starts_with('v_set_'))) || (g.c_source_file_is_compiler_main(source_file)
			&& cfn.starts_with('v_toolcache_'))) {
		// These shipped native objects export the bodyless V view. An unrelated
		// SDK header in the same source file cannot declare their private facade.
		return true
	}
	// iOS print/println call the Objective-C bridge in thirdparty/ios/ios.m, which no
	// included header declares: the prototype must come from the V binding in cfns.c.v.
	if cfn == 'WrappedNSLog' {
		return g.target.os == 'ios'
	}
	// These stdlib bindings remain necessary when unrelated modules use headers.
	// In particular, some Linux headers hide pipe2 unless GNU feature macros are enabled.
	if g.c_source_file_is_in_vlib(source_file)
		&& cfn in ['_Exit', 'flock', 'pipe2', 'v_os_fd_write_all', 'v_os_execute_capture_start',
			'v_os_exec_capture_start', 'v_os_exec_capture_input_start', 'v_cmdexec_child_has_exited'] {
		return true
	}
	// A unit without system headers has no other declaration of a bodyless C function,
	// whether a stdlib module or the program declares it: without this prototype the
	// call is an implicit declaration, which C99 compilers reject, and a pointer or
	// 64-bit result is truncated to `int`.
	if !g.c_directives_use_system_libc() && !g.target_libc_headers
		&& !g.files_with_c_includes[source_file] && module_name !in g.mods_with_c_includes {
		return true
	}
	return g.c_extern_decl_has_no_header(source_file, module_name)
}

// c_system_libc_preamble_declared_fns contains only symbols declared by the fixed
// header set in system_libc_headers(). Declarations from other system headers are
// tracked per include through inlined_c_declared_fns.
const c_system_libc_preamble_declared_fns = {
	'pthread_attr_setdetachstate':   true
	'pthread_once':                  true
	'__builtin_ctz':                 true
	'__builtin_ctzll':               true
	'abs':                           true
	'accept':                        true
	'accept4':                       true
	'atomic_thread_fence':           true
	'bind':                          true
	'chdir':                         true
	'chmod':                         true
	'chown':                         true
	'clock_gettime_nsec_np':         true
	'clock_gettime':                 true
	'closedir':                      true
	'connect':                       true
	'cosf':                          true
	'_dyld_get_image_header':        true
	'execve':                        true
	'execl':                         true
	'exit':                          true
	'fdopen':                        true
	'feof':                          true
	'ferror':                        true
	'fgets':                         true
	'fputs':                         true
	'freeaddrinfo':                  true
	'gai_strerror':                  true
	'getaddrinfo':                   true
	'getcwd':                        true
	'getpeername':                   true
	'getegid':                       true
	'geteuid':                       true
	'getgid':                        true
	'gethostname':                   true
	'getpid':                        true
	'getsockname':                   true
	'gettimeofday':                  true
	'getuid':                        true
	'gmtime_r':                      true
	'getline':                       true
	'inet_ntop':                     true
	'inet_pton':                     true
	'ioctl':                         true
	'isatty':                        true
	'link':                          true
	'localtime_r':                   true
	'log':                           true
	'lstat':                         true
	'mkstemp':                       true
	'mkdir':                         true
	'mmap':                          true
	'msync':                         true
	'opendir':                       true
	'popen':                         true
	'printf':                        true
	'pthread_getspecific':           true
	'pthread_key_delete':            true
	'pthread_setspecific':           true
	'pthread_mutex_trylock':         true
	'pthread_sigmask':               true
	'pthread_cond_timedwait':        true
	'pthread_rwlock_init':           true
	'pthread_rwlock_rdlock':         true
	'pthread_rwlock_unlock':         true
	'pthread_rwlock_wrlock':         true
	'pthread_rwlockattr_init':       true
	'pthread_rwlockattr_destroy':    true
	'pthread_rwlockattr_setkind_np': true
	'kevent':                        true
	'kqueue':                        true
	'rand':                          true
	'readlink':                      true
	'readdir':                       true
	'recv':                          true
	'recvfrom':                      true
	'rewind':                        true
	'rmdir':                         true
	'send':                          true
	'sendto':                        true
	'setsockopt':                    true
	'shutdown':                      true
	'sigaddset':                     true
	'sigemptyset':                   true
	'sigprocmask':                   true
	'sigtimedwait':                  true
	'sin':                           true
	'sinf':                          true
	'socket':                        true
	'sscanf':                        true
	'strerror':                      true
	'symlink':                       true
	'sysconf':                       true
	'system':                        true
	'syscall':                       true
	'timegm':                        true
	'unlink':                        true
	'unsetenv':                      true
	'waitpid':                       true
	'write':                         true
}

const c_preamble_declared_extern_symbols = {
	'_exit':                         true
	'_dyld_get_image_name':          true
	'__errno':                       true
	'__errno_location':              true
	'__error':                       true
	'_errno':                        true
	'abort':                         true
	'access':                        true
	'atexit':                        true
	'ceil':                          true
	'ceilf':                         true
	'close':                         true
	'cos':                           true
	'dup2':                          true
	'execlp':                        true
	'execvp':                        true
	'fabs':                          true
	'fcntl':                         true
	'floor':                         true
	'floorf':                        true
	'fmod':                          true
	'fork':                          true
	'getenv':                        true
	'ldexp':                         true
	'memchr':                        true
	'memcmp':                        true
	'memcpy':                        true
	'memmove':                       true
	'memset':                        true
	'open':                          true
	'perror':                        true
	'pipe':                          true
	'pow':                           true
	'pthread_attr_destroy':          true
	'pthread_attr_init':             true
	'pthread_cond_broadcast':        true
	'pthread_cond_destroy':          true
	'pthread_cond_init':             true
	'pthread_cond_signal':           true
	'pthread_cond_wait':             true
	'pthread_create':                true
	'pthread_detach':                true
	'pthread_getspecific':           true
	'pthread_join':                  true
	'pthread_key_create':            true
	'pthread_mutex_destroy':         true
	'pthread_mutex_init':            true
	'pthread_mutex_lock':            true
	'pthread_mutex_unlock':          true
	'pthread_setspecific':           true
	'malloc':                        true
	'calloc':                        true
	'realloc':                       true
	'free':                          true
	'clock':                         true
	'fprintf':                       true
	'fflush':                        true
	'qsort':                         true
	'qsort_r':                       true
	'mktime':                        true
	'localtime':                     true
	'utime':                         true
	'stat':                          true
	'fopen':                         true
	'freopen':                       true
	'fclose':                        true
	'fread':                         true
	'fwrite':                        true
	'fseek':                         true
	'ftell':                         true
	'remove':                        true
	'rename':                        true
	'time':                          true
	'fileno':                        true
	'ftruncate':                     true
	'pthread_rwlock_destroy':        true
	'pthread_rwlock_init':           true
	'pthread_rwlock_rdlock':         true
	'pthread_rwlock_tryrdlock':      true
	'pthread_rwlock_trywrlock':      true
	'pthread_rwlock_unlock':         true
	'pthread_rwlock_wrlock':         true
	'pthread_rwlockattr_destroy':    true
	'pthread_rwlockattr_init':       true
	'pthread_rwlockattr_setkind_np': true
	'read':                          true
	'realpath':                      true
	'setenv':                        true
	'signal':                        true
	'snprintf':                      true
	'sqrt':                          true
	'strcmp':                        true
	'strlen':                        true
	'strncmp':                       true
	'strncpy':                       true
	'strrchr':                       true
	'strstr':                        true
}

const c_libc_compat_extern_symbols = {
	'gettid':   true
	'puts':     true
	// sendfile is declared by the platform header (<sys/socket.h>/<sys/uio.h>)
	// that its declaring module (fasthttp/veb) already includes; the V-side
	// prototype signature differs per platform and conflicts with that header.
	'sendfile': true
}

const c_libc_compat_syscall_decl_key = 'syscall_decl'

const c_static_helper_symbols = {
	'EV_SET':                              true
	'FD_ISSET':                            true
	'FD_SET':                              true
	'FD_ZERO':                             true
	'WEXITSTATUS':                         true
	'WIFEXITED':                           true
	'WIFSIGNALED':                         true
	'WTERMSIG':                            true
	'atomic_compare_exchange_strong_byte': true
	'atomic_compare_exchange_strong_ptr':  true
	'atomic_compare_exchange_strong_u16':  true
	'atomic_compare_exchange_strong_u32':  true
	'atomic_compare_exchange_strong_u64':  true
	'atomic_compare_exchange_weak_byte':   true
	'atomic_compare_exchange_weak_ptr':    true
	'atomic_compare_exchange_weak_u16':    true
	'atomic_compare_exchange_weak_u32':    true
	'atomic_compare_exchange_weak_u64':    true
	'atomic_exchange_byte':                true
	'atomic_exchange_ptr':                 true
	'atomic_exchange_u16':                 true
	'atomic_exchange_u32':                 true
	'atomic_exchange_u64':                 true
	'atomic_fetch_add_byte':               true
	'atomic_fetch_add_ptr':                true
	'atomic_fetch_add_u16':                true
	'atomic_fetch_add_u32':                true
	'atomic_fetch_add_u64':                true
	'atomic_fetch_sub_byte':               true
	'atomic_fetch_sub_ptr':                true
	'atomic_fetch_sub_u16':                true
	'atomic_fetch_sub_u32':                true
	'atomic_fetch_sub_u64':                true
	'atomic_load_byte':                    true
	'atomic_load_ptr':                     true
	'atomic_load_u16':                     true
	'atomic_load_u32':                     true
	'atomic_load_u64':                     true
	'atomic_store_byte':                   true
	'atomic_store_ptr':                    true
	'atomic_store_u16':                    true
	'atomic_store_u32':                    true
	'atomic_store_u64':                    true
	'cpu_relax':                           true
	'v_filelock_lock':                     true
	'v_filelock_unlock':                   true
	'vschannel_cleanup':                   true
	'vschannel_init':                      true
	'v_prealloc_atomic_add_i32':           true
	'v_prealloc_atomic_add_i64':           true
	'v_prealloc_atomic_cas_i32':           true
	'v_prealloc_atomic_load_i32':          true
	'v_prealloc_atomic_load_i64':          true
	'v_prealloc_atomic_store_i32':         true
	'v_signal_with_handler_cast':          true
	'wyhash':                              true
	'wyhash64':                            true
	'_wymix':                              true
	'_vcleanup':                           true
	'_vinit':                              true
}

// c_extern_interop_type_name returns the C spelling to use for a `C.` extern
// declaration's parameter/return type, or none when the default naming applies.
// V's platform `int` lowers to `i64` for V code, but a `C.` prototype must match
// the real C ABI (which uses `int`), so the platform `int` stays C `int` here;
// V inserts the i64<->int conversion at the call boundary. Explicit `i64` is
// unaffected (it is a differently-sized Primitive). The lowering recurses so
// `int` stays C `int` anywhere inside a C ABI signature: through pointers,
// aliases, and function-pointer parameters/returns (e.g. a C callback
// `fn (voidptr, int, int)` keeps its `int` arguments, since C invokes it with
// 32-bit ints).
fn (mut g FlatGen) c_extern_interop_type_name(t types.Type) ?string {
	if t is types.ArrayFixed {
		return g.fixed_array_c_type(t)
	}
	if t is types.Primitive {
		if t.size == 0 && t.props.has(.integer) && !t.props.has(.unsigned) {
			return 'int'
		}
		return none
	}
	if t is types.Pointer {
		base := g.c_extern_interop_type_name(t.base_type)?
		return base + '*'
	}
	if t is types.Alias {
		if t.source_type_id() == flat.source_type_id('C.ptrdiff_t') {
			return 'ptrdiff_t'
		}
		// A `type Cb = fn (int)` alias over a function type must still keep C `int`
		// inside the C ABI; alias-over-`int` likewise. Non-interop bases return none.
		if unalias_type(t) is types.FnType {
			if fn_type := fn_type_from(t) {
				return g.resolve_fn_ptr_type(g.c_extern_fn_ptr_encoded_for_type(t, fn_type))
			}
		}
		return g.c_extern_interop_type_name(t.base_type)
	}
	if t is types.FnType {
		return g.c_extern_fn_ptr_type_name(t)
	}
	return none
}

// c_extern_fn_ptr_type_name registers and returns the typedef name for a
// function-pointer type appearing in a C ABI signature, with the platform `int`
// kept as C `int` throughout its return and parameter types. It mirrors
// fn_ptr_type_key's encoding so the C-ABI variant is a distinct typedef from the
// ordinary (i64) one.
fn (mut g FlatGen) c_extern_fn_ptr_type_name(t types.FnType) string {
	return g.resolve_fn_ptr_type(g.c_extern_fn_ptr_encoded(t))
}

// c_extern_fn_ptr_encoded builds the `fn_ptr:ret|params` key for a function-pointer
// type as it appears in a C ABI signature, with platform `int` kept as C `int`
// throughout. This is the C-ABI counterpart of fn_ptr_type_key (which lowers `int`
// to i64), and doubles as the `expected_c_abi` string for callback-thunk generation.
fn (mut g FlatGen) c_extern_fn_ptr_encoded(t types.FnType) string {
	ret := if t.return_type is types.Void {
		'void'
	} else {
		g.c_extern_interop_type_name(t.return_type) or { g.tc.c_type(t.return_type) }
	}
	mut params := []string{}
	for i in 0 .. t.params.len {
		pt := fn_type_effective_param(t, i)
		params << (g.c_extern_interop_type_name(pt) or { g.tc.c_type(pt) })
	}
	return naming.fn_ptr_encoded(ret, params)
}

// c_extern_fn_ptr_encoded_for_type merges source-retained callback ABI details,
// such as `const_` pointer parameters, into the C-extern encoding. Positions that
// have no retained override keep the extern lowering, notably V `int` as C `int`.
fn (mut g FlatGen) c_extern_fn_ptr_encoded_for_type(t types.Type, fn_type types.FnType) string {
	callconv := g.tc.type_alias_attribute_value(t.source_type_id(), 'callconv') or { '' }
	extern_encoded := naming.fn_ptr_with_callconv(g.c_extern_fn_ptr_encoded(fn_type), callconv)
	retained_encoded := g.tc.c_abi_fn_ptr_type_for_type_text(t.source_type_id()) or {
		return extern_encoded
	}
	ordinary_encoded := g.fn_ptr_type_key(fn_type)
	return merge_retained_fn_ptr_c_abi(extern_encoded, retained_encoded, ordinary_encoded)
}

fn merge_retained_fn_ptr_c_abi(extern_encoded string, retained_encoded string, ordinary_encoded string) string {
	extern_ret, _ := fn_ptr_typedef_parts(extern_encoded)
	retained_ret, _ := fn_ptr_typedef_parts(retained_encoded)
	ordinary_ret, _ := fn_ptr_typedef_parts(ordinary_encoded)
	mut extern_params := callback_fn_ptr_param_c_types(extern_encoded)
	retained_params := callback_fn_ptr_param_c_types(retained_encoded)
	ordinary_params := callback_fn_ptr_param_c_types(ordinary_encoded)
	if extern_params.len != retained_params.len || retained_params.len != ordinary_params.len {
		return extern_encoded
	}
	for i, retained_param in retained_params {
		if retained_param != ordinary_params[i] {
			extern_params[i] = retained_param
		}
	}
	ret := if retained_ret != ordinary_ret { retained_ret } else { extern_ret }
	return naming.fn_ptr_with_callconv(naming.fn_ptr_encoded(ret, extern_params),
		naming.fn_ptr_callconv(extern_encoded))
}

// c_call_arg_cabi_cast returns the C spelling to cast a C-call argument to so it
// matches the C ABI, or none when no cast is needed. For a fixed parameter it is
// the parameter's C-ABI type (platform `int` -> C `int`, callback fn-pointers kept
// C-`int`); this both keeps value `int`s ABI-correct and lets an `int`-typed V
// function value pass to a C-`int` callback pointer. For a variadic-tail argument
// it casts only a plain platform-`int` *value* to C `int` (so it occupies an
// `int` slot for `%d`); `&int` out-arguments still need a temporary/copy-back and
// are left untouched here.
fn (mut g FlatGen) c_call_arg_cabi_cast(arg_idx int, typed_param_count int, param_types []types.Type, arg_id flat.NodeId, is_variadic bool) ?string {
	if arg_idx >= 0 && arg_idx < typed_param_count {
		ct := g.c_extern_interop_type_name(param_types[arg_idx])?
		// A scalar `int` parameter needs no cast: C converts the i64 argument to the
		// declared `int` automatically. Pointer and callback (fn-pointer) parameters
		// do need the explicit cast to avoid an incompatible-pointer/-function-pointer
		// error, since C does not implicitly convert those.
		if ct == 'int' {
			return none
		}
		// A `C.` function passed by name into a C callback slot must stay uncast: the
		// C compiler already has that function's real prototype from the header, and
		// that prototype is exactly what the callee's parameter type was written
		// against. A `fn C.` declaration cannot spell C qualifiers, so casting to the
		// V-declared signature is what *creates* an incompatible-pointer-type error
		// (e.g. `fn C.mbedtls_net_send(voidptr, &u8, uint) i32` drops the `const` in
		// mbedtls_net_send's real `const unsigned char *` buffer parameter).
		if _ := fn_type_from(param_types[arg_idx]) {
			if g.is_c_extern_fn_name_arg(arg_id) {
				return none
			}
		}
		return ct
	}
	if is_variadic {
		// A variadic argument has no declared type, so an i64 value would occupy a
		// `long long` slot while `%d` reads an `int`; cast platform-`int` *values* to
		// C `int`. Literals are already `int`, and `&int` out-arguments need a
		// temporary/copy-back (not a cast), so both are left untouched.
		arg_node := g.a.nodes[int(arg_id)]
		if arg_node.kind == .int_literal {
			return none
		}
		// An undeclared `C.NAME` constant is only *assumed* to be an `int`; the macro
		// behind it may well expand to a pointer (`#define V_COMMIT_HASH ""` read by
		// `%s`). Casting that to `int` truncates the pointer, so pass it through and
		// let C's default argument promotion pick the slot.
		if g.is_assumed_int_c_const_arg(arg_id) {
			return none
		}
		at := unalias_type(g.tc.resolve_type(arg_id))
		if at is types.Primitive && at.size == 0 && at.props.has(.integer)
			&& !at.props.has(.unsigned) {
			return 'int'
		}
	}
	return none
}

// is_assumed_int_c_const_arg reports whether the argument expression is a bare
// reference to a `C.NAME` constant that was never declared on the V side. The
// checker defaults those to `int`, so the type is a guess and must not be turned
// into an explicit cast.
fn (g &FlatGen) is_assumed_int_c_const_arg(arg_id flat.NodeId) bool {
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(arg_id)]
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return g.is_assumed_int_c_const_arg(g.a.child(&node, 0))
	}
	name := if node.kind == .selector && node.children_count > 0 {
		base := g.a.child_node(&node, 0)
		if base.kind != .ident || base.value != 'C' {
			return false
		}
		'C.${node.value}'
	} else if node.kind == .ident && node.value.starts_with('C.') {
		node.value
	} else {
		return false
	}
	if name in g.tc.const_types {
		return false
	}
	return name.len > 2 && name[2].is_capital()
}

// is_c_extern_fn_name_arg reports whether the argument expression is a plain
// reference to a `C.` extern function (`C.foo`, no wrapping conversion), i.e. a
// function the C compiler already has a real prototype for from an included
// header.
fn (g &FlatGen) is_c_extern_fn_name_arg(arg_id flat.NodeId) bool {
	if int(arg_id) < 0 || int(arg_id) >= g.a.nodes.len {
		return false
	}
	arg_node := g.a.nodes[int(arg_id)]
	if arg_node.kind == .cast_expr {
		return false
	}
	if arg_node.kind in [.paren, .expr_stmt] && arg_node.children_count > 0 {
		return g.is_c_extern_fn_name_arg(g.a.child(&arg_node, 0))
	}
	name := g.direct_callback_ident_name(arg_id) or { return false }
	return name.starts_with('C.')
}

// c_extern_exact_decls holds the prototypes of C functions whose real signature a
// bodyless V declaration cannot spell. bdwgc declares `GC_noop1_ptr(volatile void *)`
// (gc/gc.h; V's gc.h wrapper also defines it), while builtin's `voidptr` view would
// read `void*`. That conflicts with the collector header wherever another module
// includes it into the same unit, as fontstash does under `-gc boehm`.
const c_extern_exact_decls = {
	'GC_noop1_ptr':         'void GC_noop1_ptr(volatile void*);'
	// The frame pointers themselves are const, not the memory they point to.
	// A V &voidptr parameter cannot express that distinction.
	'backtrace_symbols':    'char** backtrace_symbols(void* const* buffer, int size);'
	'backtrace_symbols_fd': 'void backtrace_symbols_fd(void* const* buffer, int size, int fd);'
	// The SDK declares pipe2's first argument as an int[2], not int*.
	// Match it to avoid GCC -Warray-parameter errors when both declarations appear.
	'pipe2':                'i32 pipe2(i32 fds[2], i32 flags);'
}

fn (mut g FlatGen) c_extern_decl_line(node flat.Node, cfn string) string {
	if exact := c_extern_exact_decls[cfn] {
		if g.main_export_owners.len > 0 && cfn in g.main_export_owners {
			return exact.replace_once('${cfn}(', '(${cfn})(')
		}
		return exact
	}
	mut sb := strings.new_builder(96)
	ret_type := g.parse_node_type(&node)
	return_name := g.c_extern_interop_type_name(ret_type) or { g.fn_return_type_name(ret_type) }
	if g.target.os == 'windows' && cfn == 'CreateSymbolicLinkW' {
		sb.write_string('u8')
	} else if g.target.os == 'windows' && cfn in c_winapi_extern_symbols && return_name == 'bool' {
		// BOOL is a four-byte integer. V converts its nonzero value to bool at use sites.
		sb.write_string('BOOL')
	} else {
		sb.write_string(return_name)
	}
	sb.write_string(' ')
	mut call_conv := g.fn_node_callconv_prefix(node).trim_space()
	if call_conv == '' {
		call_conv = g.c_extern_calling_convention(cfn)
	}
	if call_conv.len > 0 {
		sb.write_string(call_conv)
		sb.write_u8(` `)
	}
	protect_name := g.main_export_owners.len > 0 && cfn in g.main_export_owners
	if protect_name { sb.write_u8(`(`) }
	sb.write_string(cfn)
	if protect_name { sb.write_u8(`)`) }
	sb.write_u8(`(`)
	sb.write_string(g.c_extern_decl_params(node))
	sb.write_u8(`)`)
	if symbol := g.c_extern_darwin_x64_symbol(cfn) {
		// The prototype without the label stays for every other target.
		unlabeled := sb.str()
		return '#if defined(__APPLE__) && defined(__x86_64__)\n${unlabeled} __asm__("${symbol}");\n#else\n${unlabeled};\n#endif'
	}
	sb.write_u8(`;`)
	return sb.str()
}

// c_extern_darwin_x64_symbol returns the symbol that the macOS SDK links `cfn` to
// on x86_64, when that is not the plain `_cfn`. The SDK headers rename these
// functions with an asm label: `stat` is `_stat$INODE64` there, because the bare
// `_stat` is kept for old binaries and fills the 32-bit-inode `struct stat`, and
// the bare `_readdir` returns the old `struct dirent`. V describes only the 64-bit
// inode layouts, so a prototype without the SDK's label reads garbage on an Intel
// Mac. arm64 has only the 64-bit inode functions, under their plain names.
fn (g &FlatGen) c_extern_darwin_x64_symbol(cfn string) ?string {
	if g.target.os != 'macos' && !g.output_cross_c {
		return none
	}
	symbol := c_darwin_x64_sdk_symbols[cfn] or { return none }
	return symbol
}

// c_darwin_x64_sdk_symbols lists the functions that the macOS SDK renames for an
// x86_64 target, with the symbol it gives them (`__DARWIN_INODE64`,
// `__DARWIN_ALIAS_I`, `__DARWIN_1050` and `__DARWIN_EXTSN` in <sys/cdefs.h>).
// `select` takes its `$1050` name because V defines no `_DARWIN_C_SOURCE`.
const c_darwin_x64_sdk_symbols = {
	'__opendir2':      '___opendir2$INODE64'
	'alphasort':       '_alphasort$INODE64'
	'daemon':          '_daemon$1050'
	'fdopendir':       '_fdopendir$INODE64'
	'fdscandir':       '_fdscandir$INODE64'
	'fdscandir_b':     '_fdscandir_b$INODE64'
	'fstat':           '_fstat$INODE64'
	'fstatat':         '_fstatat$INODE64'
	'fstatfs':         '_fstatfs$INODE64'
	'fstatx_np':       '_fstatx_np$INODE64'
	'fts_children':    '_fts_children$INODE64'
	'fts_close':       '_fts_close$INODE64'
	'fts_open':        '_fts_open$INODE64'
	'fts_open_b':      '_fts_open_b$INODE64'
	'fts_read':        '_fts_read$INODE64'
	'fts_set':         '_fts_set$INODE64'
	'ftw':             '_ftw$INODE64'
	'getfsstat':       '_getfsstat$INODE64'
	'getmntinfo':      '_getmntinfo$INODE64'
	'getmntinfo_r_np': '_getmntinfo_r_np$INODE64'
	'glob':            '_glob$INODE64'
	'glob_b':          '_glob_b$INODE64'
	'lstat':           '_lstat$INODE64'
	'lstatx_np':       '_lstatx_np$INODE64'
	'nftw':            '_nftw$INODE64'
	'opendir':         '_opendir$INODE64'
	'pselect':         '_pselect$1050'
	'readdir':         '_readdir$INODE64'
	'readdir_r':       '_readdir_r$INODE64'
	'realpath':        '_realpath$DARWIN_EXTSN'
	'rewinddir':       '_rewinddir$INODE64'
	'scandir':         '_scandir$INODE64'
	'scandir_b':       '_scandir_b$INODE64'
	'scandirat':       '_scandirat$INODE64'
	'scandirat_b':     '_scandirat_b$INODE64'
	'seekdir':         '_seekdir$INODE64'
	'select':          '_select$1050'
	'stat':            '_stat$INODE64'
	'statfs':          '_statfs$INODE64'
	'statx_np':        '_statx_np$INODE64'
	'syslog':          '_syslog$DARWIN_EXTSN'
	'telldir':         '_telldir$INODE64'
}

// c_extern_calling_convention returns the calling convention for the prototype V
// writes for `cfn`. The names in c_winapi_extern_symbols are the Win32 API on a
// Windows target only. Anywhere else a `fn C.Sleep` is a C function of the program
// itself, and `WINAPI` is not even defined.
fn (g &FlatGen) c_extern_calling_convention(cfn string) string {
	if g.target.os == 'windows' && c_is_winapi_calling_convention_symbol(cfn) {
		return 'WINAPI'
	}
	return ''
}

// c_extern_export_name selects native owner pointers for qualified C references
// and wide Win32 API exports. Other C symbols keep their original names.
fn (g &FlatGen) c_extern_export_name(cfn string) string {
	if g.native_function_aliases.len > 0 {
		if alias := g.native_function_aliases[cfn] { return alias }
	}
	if g.target.os == 'windows' {
		return c_winapi_wide_export_name(cfn)
	}
	return cfn
}

fn (g &FlatGen) is_native_function_alias(cfn string) bool {
	if g.native_function_aliases.len == 0 { return false }
	prefix := 'v_native_bridge_'
	return cfn.starts_with(prefix) && g.native_function_aliases[cfn[prefix.len..]] == cfn
}

fn c_winapi_wide_export_name(cfn string) string {
	match cfn {
		'CopyFile' {
			return 'CopyFileW'
		}
		'CreateDirectory' {
			return 'CreateDirectoryW'
		}
		'CreateEvent' {
			return 'CreateEventW'
		}
		'CreateFile' {
			return 'CreateFileW'
		}
		'CreateMutex' {
			return 'CreateMutexW'
		}
		'CreateSemaphore' {
			return 'CreateSemaphoreW'
		}
		'CreateWindowEx' {
			return 'CreateWindowExW'
		}
		'DefWindowProc' {
			return 'DefWindowProcW'
		}
		'FindFirstFile' {
			return 'FindFirstFileW'
		}
		'FindNextFile' {
			return 'FindNextFileW'
		}
		'GetCommandLine' {
			return 'GetCommandLineW'
		}
		'GetFullPathName' {
			return 'GetFullPathNameW'
		}
		'GetLongPathName' {
			return 'GetLongPathNameW'
		}
		'GetModuleFileName' {
			return 'GetModuleFileNameW'
		}
		'LoadLibrary' {
			return 'LoadLibraryW'
		}
		'ReadConsole' {
			return 'ReadConsoleW'
		}
		'RegOpenKeyEx' {
			return 'RegOpenKeyExW'
		}
		'RegQueryValueEx' {
			return 'RegQueryValueExW'
		}
		'RegSetValueEx' {
			return 'RegSetValueExW'
		}
		'RegisterClassEx' {
			return 'RegisterClassExW'
		}
		'RemoveDirectory' {
			return 'RemoveDirectoryW'
		}
		'SendMessageTimeout' {
			return 'SendMessageTimeoutW'
		}
		'SetConsoleTitle' {
			return 'SetConsoleTitleW'
		}
		'WriteConsole' {
			return 'WriteConsoleW'
		}
		'lstrlen' {
			return 'lstrlenW'
		}
		else {
			return cfn
		}
	}
}

// c_winapi_extern_symbols are the exported WINAPI functions that V code may declare
// as `fn C.Name`. On a Windows target, <windows.h> declares them with its exact SDK
// types, so V writes no prototype of its own when the unit includes it (except the
// dbghelp and bcrypt names in should_emit_c_extern_decl). Without
// that header, V writes the prototype with WINAPI and a BOOL result instead of bool.
// Generic A/W names also need their wide export in c_winapi_wide_export_name.
// c_extern_winapi_windows_h_test.v checks with MinGW that every Win32 API declared
// in vlib and by <windows.h> is listed. A name belongs here only if TinyCC's bundled
// headers (tccbin thirdparty-windows-*, _WIN32_WINNT 0x502) declare it as well;
// otherwise it goes to c_winapi_unlisted_symbols. GetTickCount64 is such a name:
// TinyCC's winbase.h hides it below _WIN32_WINNT 0x0600.
const c_winapi_extern_symbols = {
	'AcquireSRWLockExclusive':         true
	'AcquireSRWLockShared':            true
	'BCryptGenRandom':                 true
	'BeginUpdateResourceW':            true
	'EndUpdateResourceW':              true
	'FileTimeToSystemTime':            true
	'GetDiskFreeSpaceExA':             true
	'GetDynamicTimeZoneInformation':   true
	'GetModuleHandleW':                true
	'GetNativeSystemInfo':             true
	'GetSystemDirectoryW':             true
	'GetSystemInfo':                   true
	'GetTimeZoneInformation':          true
	'GetTimeZoneInformationForYear':   true
	'GetWindowsDirectoryW':            true
	'GlobalMemoryStatus':              true
	'InitializeSRWLock':               true
	'K32GetProcessMemoryInfo':         true
	'QueryPerformanceCounter':         true
	'QueryPerformanceFrequency':       true
	'ReleaseSRWLockExclusive':         true
	'ReleaseSRWLockShared':            true
	'SetFileTime':                     true
	'SystemTimeToTzSpecificLocalTime': true
	'UpdateResourceW':                 true
	'VirtualQuery':                    true
	'AddVectoredExceptionHandler':     true
	'AdjustWindowRectEx':              true
	'CaptureStackBackTrace':           true
	'CloseClipboard':                  true
	'CloseHandle':                     true
	'ConnectNamedPipe':                true
	'ConvertFiberToThread':            true
	'ConvertThreadToFiber':            true
	'CopyFile':                        true
	'CopyFileW':                       true
	'CreateDirectory':                 true
	'CreateDirectoryW':                true
	'CreateEvent':                     true
	'CreateEventW':                    true
	'CreateFiber':                     true
	'CreateFile':                      true
	'CreateFileMappingW':              true
	'CreateFileW':                     true
	'CreateHardLinkW':                 true
	'CreateIoCompletionPort':          true
	'CreateMutex':                     true
	'CreateMutexW':                    true
	'CreateNamedPipeW':                true
	'CreatePipe':                      true
	'CreateProcessW':                  true
	'CreateSemaphore':                 true
	'CreateSemaphoreW':                true
	'CreateSymbolicLinkW':             true
	'CreateThread':                    true
	'CreateWindowEx':                  true
	'CreateWindowExW':                 true
	'DefWindowProc':                   true
	'DefWindowProcW':                  true
	'DeleteFiber':                     true
	'DeleteFileW':                     true
	'DestroyWindow':                   true
	'DeviceIoControl':                 true
	'DisconnectNamedPipe':             true
	'EmptyClipboard':                  true
	'ExitProcess':                     true
	'ExpandEnvironmentStringsW':       true
	'FindClose':                       true
	'FindCloseChangeNotification':     true
	'FindFirstChangeNotificationW':    true
	'FindFirstFile':                   true
	'FindFirstFileW':                  true
	'FindNextFile':                    true
	'FindNextFileW':                   true
	'FindResourceW':                   true
	'FlushFileBuffers':                true
	'FlushViewOfFile':                 true
	'FormatMessageW':                  true
	'FreeEnvironmentStringsW':         true
	'FreeLibrary':                     true
	'GenerateConsoleCtrlEvent':        true
	'GetACP':                          true
	'GetClipboardData':                true
	'GetClipboardOwner':               true
	'GetCommState':                    true
	'GetCommandLine':                  true
	'GetCommandLineW':                 true
	'GetComputerNameW':                true
	'GetConsoleMode':                  true
	'GetConsoleScreenBufferInfo':      true
	'GetConsoleTitleW':                true
	'GetCurrentDirectoryW':            true
	'GetCurrentProcess':               true
	'GetCurrentProcessId':             true
	'GetCurrentThreadId':              true
	'GetEnvironmentStringsW':          true
	'GetEnvironmentVariableW':         true
	'GetExitCodeProcess':              true
	'GetFinalPathNameByHandleW':       true
	'GetFileAttributesW':              true
	'GetFileInformationByHandle':      true
	'GetFileSizeEx':                   true
	'GetFileType':                     true
	'GetFocus':                        true
	'GetForegroundWindow':             true
	'GetFullPathName':                 true
	'GetFullPathNameW':                true
	'GetHandleInformation':            true
	'GetLastError':                    true
	'GetLongPathName':                 true
	'GetLongPathNameW':                true
	'GetModuleFileName':               true
	'GetModuleFileNameW':              true
	'GetModuleHandleA':                true
	'GetNumberOfConsoleInputEvents':   true
	'GetOEMCP':                        true
	'GetProcAddress':                  true
	'GetProcessHeap':                  true
	'GetQueuedCompletionStatus':       true
	'GetShortPathNameW':               true
	'GetStdHandle':                    true
	'GetSystemMetrics':                true
	'GetSystemTimeAsFileTime':         true
	'GetTempFileNameW':                true
	'GetTempPathW':                    true
	'GetTickCount':                    true
	'GetUserNameW':                    true
	'GetWindowLongW':                  true
	'GetWindowRect':                   true
	'GlobalAlloc':                     true
	'GlobalFree':                      true
	'GlobalLock':                      true
	'GlobalUnlock':                    true
	'HeapAlloc':                       true
	'HeapFree':                        true
	'InitializeConditionVariable':     true
	'IsDebuggerPresent':               true
	'IsProcessorFeaturePresent':       true
	'LoadLibrary':                     true
	'LoadLibraryExW':                  true
	'LoadLibraryW':                    true
	'LocalFree':                       true
	'lstrlen':                         true
	'lstrlenW':                        true
	'MapViewOfFile':                   true
	'MoveFileExW':                     true
	'MoveFileW':                       true
	'MultiByteToWideChar':             true
	'OpenClipboard':                   true
	'OpenProcess':                     true
	'PeekNamedPipe':                   true
	'PostQueuedCompletionStatus':      true
	'PurgeComm':                       true
	'ReadConsole':                     true
	'ReadConsoleInput':                true
	'ReadConsoleW':                    true
	'ReadFile':                        true
	'RegCloseKey':                     true
	'RegOpenKeyEx':                    true
	'RegOpenKeyExW':                   true
	'RegQueryValueEx':                 true
	'RegQueryValueExW':                true
	'RegSetValueEx':                   true
	'RegSetValueExW':                  true
	'RegisterClassEx':                 true
	'RegisterClassExW':                true
	'ReleaseMutex':                    true
	'ReleaseSemaphore':                true
	'RemoveDirectory':                 true
	'RemoveDirectoryW':                true
	'ResumeThread':                    true
	'ScrollConsoleScreenBuffer':       true
	'SendMessageW':                    true
	'SetClipboardData':                true
	'SetCommState':                    true
	'SetCommTimeouts':                 true
	'SetConsoleCursorPosition':        true
	'SetConsoleMode':                  true
	'SetConsoleTitle':                 true
	'SetConsoleTitleW':                true
	'SetCurrentDirectoryW':            true
	'SetEndOfFile':                    true
	'SetEnvironmentVariableW':         true
	'SetEvent':                        true
	'SetFileAttributesW':              true
	'SetFilePointerEx':                true
	'SetFocus':                        true
	'SetForegroundWindow':             true
	'SetHandleInformation':            true
	'SetLastError':                    true
	'SetUnhandledExceptionFilter':     true
	'SetWaitableTimer':                true
	'SetWindowLongW':                  true
	'SetWindowPos':                    true
	'Sleep':                           true
	'SleepConditionVariableSRW':       true
	'SendMessageTimeout':              true
	'SendMessageTimeoutW':             true
	'SwitchToFiber':                   true
	'SymCleanup':                      true
	'SymFromAddr':                     true
	'SymGetLineFromAddr64':            true
	'SymInitialize':                   true
	'SymSetOptions':                   true
	'TerminateProcess':                true
	'TlsAlloc':                        true
	'TlsFree':                         true
	'TlsGetValue':                     true
	'TlsSetValue':                     true
	'TryAcquireSRWLockExclusive':      true
	'TryAcquireSRWLockShared':         true
	'UnmapViewOfFile':                 true
	'VirtualAlloc':                    true
	'VirtualFree':                     true
	'VirtualProtect':                  true
	'WideCharToMultiByte':             true
	'WaitForSingleObject':             true
	'WaitNamedPipeW':                  true
	'WakeConditionVariable':           true
	'WriteConsole':                    true
	'WriteConsoleW':                   true
	'WriteFile':                       true
}

// c_winsock2_extern_symbols are the WSAAPI (WINAPI) exports of ws2_32 that vlib
// declares. Unlike windows.h, winsock2.h is not part of every Windows unit, so V
// leaves them to it only when the unit includes it (see c_unit_includes_winsock2).
const c_winsock2_extern_symbols = {
	'WSAAddressToStringA': true
	'WSACleanup':          true
	'WSAGetLastError':     true
	'WSAIoctl':            true
	'WSARecv':             true
	'WSASend':             true
	'WSASocketA':          true
	'WSASocketW':          true
	'WSAStartup':          true
}

// c_winapi_unlisted_symbols are WINAPI exports that keep V's prototype even under
// windows.h, because a supported SDK header can omit them (see GetTickCount64 above).
// TinyCC declares CreateWaitableTimerExW in synchapi.h, which its windows.h does not include.
// Their prototype still needs the WINAPI calling convention.
const c_winapi_unlisted_symbols = {
	'CreateWaitableTimerExW': true
	'GetTickCount64':         true
}

// c_is_winapi_calling_convention_symbol reports whether V's prototype of `cfn`
// uses WINAPI on a Windows target.
fn c_is_winapi_calling_convention_symbol(cfn string) bool {
	return cfn in c_winapi_extern_symbols || cfn in c_winsock2_extern_symbols
		|| cfn in c_winapi_unlisted_symbols
}

// c_unit_includes_winsock2 reports whether the unit includes winsock2.h without a
// condition, so that it declares the c_winsock2_extern_symbols.
fn (g &FlatGen) c_unit_includes_winsock2() bool {
	directives := g.ordered_c_directives(false)
	for i, directive in directives {
		if c_preserved_directive_includes(directive, c_winsock2_headers)
			&& c_lifted_include_is_unconditional(directives, i) {
			return true
		}
	}
	return false
}

// c_windows_h_inline_symbols are functions that <windows.h> supplies as macros,
// intrinsics or inline bodies rather than WINAPI exports. A V prototype conflicts
// with them under the header, and without it no WINAPI calling convention applies.
const c_windows_h_inline_symbols = {
	'GetCurrentFiber':     true
	'InterlockedExchange': true
	'MAKELANGID':          true
	'YieldProcessor':      true
}

fn (mut g FlatGen) c_extern_decl_params(node flat.Node) string {
	if node.children_count == 0 {
		return 'void'
	}
	mut parts := []string{}
	for i in 0 .. node.children_count {
		param_id := g.a.child(&node, i)
		p := g.a.node(param_id)
		if p.kind != .param {
			continue
		}
		raw_typ_id := if p.typ != 0 { p.typ } else { p.source_value_id() }
		raw_typ := flat.source_type_name(raw_typ_id)
		if raw_typ.len == 0 {
			continue
		}
		if flat.source_type_shape(raw_typ_id).has(.variadic) {
			if parts.len > 0 {
				parts << '...'
			}
			continue
		}
		pt := g.tc.parse_type(raw_typ_id)
		mut ct := g.c_extern_interop_type_name(pt) or { g.c_extern_param_c_type(pt) }
		if ct.starts_with('fn_ptr:') {
			ct = g.resolve_fn_ptr_type(ct)
		}
		if c_extern_param_needs_const_prefix(p.value, raw_typ, pt) {
			ct = 'const ${ct}'
		}
		if p.typ != 0 && p.value.len > 0 {
			param_name := if p.value == '_' { '_${parts.len}' } else { g.cname(p.value) }
			parts << '${ct} ${param_name}'
		} else {
			parts << ct
		}
	}
	if parts.len == 0 {
		return 'void'
	}
	return parts.join(', ')
}

fn (mut g FlatGen) c_extern_param_c_type(pt types.Type) string {
	if pt is types.OptionType || pt is types.ResultType {
		return g.optional_type_name(pt)
	}
	if pt is types.Pointer {
		base := *pt.base_type
		if base is types.Struct && flat.source_type_query(base.source_type_id()).has(.c_prefix) {
			base_ct := g.tc.c_type(base)
			if base_ct.starts_with('struct ') {
				return '${base_ct}*'
			}
		}
	}
	return g.tc.c_type(pt)
}

fn c_extern_param_needs_const_prefix(param_name string, raw_typ string, pt &types.Type) bool {
	return param_name.starts_with('const_') && !trimmed_space(raw_typ).starts_with('mut ')
		&& pt is types.Pointer
}

fn (mut g FlatGen) insert_cur_implicit_veb_ctx_param(node flat.Node) {
	if !g.fn_needs_implicit_veb_ctx(node) {
		return
	}
	insert_idx := g.fn_implicit_veb_ctx_insert_index(node)
	ctx_type := g.tc.intern_type_reference(g.implicit_veb_ctx_type())
	mut names := []string{cap: g.cur_param_names.len + 1}
	mut type_values := []&types.Type{cap: g.cur_param_type_values.len + 1}
	for i, name in g.cur_param_names {
		if i == insert_idx {
			names << 'ctx'
			type_values << ctx_type
		}
		names << name
		type_values << g.cur_param_type_values[i]
	}
	if insert_idx >= g.cur_param_names.len {
		names << 'ctx'
		type_values << ctx_type
	}
	g.cur_param_names = names
	g.cur_param_type_values = type_values
	g.cur_param_types['ctx'] = ctx_type
	g.cur_param_name_bits |= current_param_name_bit('ctx')
	g.tc.cur_scope.insert_id(flat.source_type_id('ctx'), 'ctx', ctx_type)
}

fn (mut g FlatGen) fn_param_types_with_implicit_veb_ctx(node flat.Node, params []types.Type) []types.Type {
	if !g.fn_needs_implicit_veb_ctx(node) {
		return params
	}
	insert_idx := g.fn_implicit_veb_ctx_insert_index(node)
	ctx_type := g.implicit_veb_ctx_type()
	mut result := []types.Type{cap: params.len + 1}
	for i, param in params {
		if i == insert_idx {
			result << ctx_type
		}
		result << param
	}
	if insert_idx >= params.len {
		result << ctx_type
	}
	return result
}

fn (mut g FlatGen) fn_shared_params_with_implicit_veb_ctx(node flat.Node, flags []bool) []bool {
	if !g.fn_needs_implicit_veb_ctx(node) {
		return flags
	}
	insert_idx := g.fn_implicit_veb_ctx_insert_index(node)
	mut result := []bool{cap: flags.len + 1}
	for i, flag in flags {
		if i == insert_idx {
			result << false
		}
		result << flag
	}
	if insert_idx >= flags.len {
		result << false
	}
	return result
}

fn (g &FlatGen) fn_param_is_shared(fn_name string, idx int) bool {
	if g.shared_param_index_empty || (!g.has_shared_params && g.tc.fn_shared_params.len == 0) || idx < 0 || fn_name.len == 0 {
		return false
	}
	if flags := g.fn_shared_params_resolved[fn_name] {
		return idx < flags.len && flags[idx]
	}
	cname := g.cname(fn_name)
	if cname != fn_name {
		if flags := g.fn_shared_params_resolved[cname] {
			return idx < flags.len && flags[idx]
		}
	}
	short_name := fn_name.all_after_last('.')
	if short_name != fn_name {
		if flags := g.fn_shared_params_resolved[short_name] {
			return idx < flags.len && flags[idx]
		}
	}
	short_cname := g.cname(short_name)
	if short_cname != short_name && short_cname != fn_name && short_cname != cname {
		if flags := g.fn_shared_params_resolved[short_cname] {
			return idx < flags.len && flags[idx]
		}
	}
	return false
}

fn (g &FlatGen) fn_param_shared_exact(fn_name string, idx int) ?bool {
	if fn_name.len == 0 {
		return none
	}
	if flags := g.fn_shared_params_resolved[fn_name] {
		return idx < flags.len && flags[idx]
	}
	cname := g.cname(fn_name)
	if cname != fn_name {
		if flags := g.fn_shared_params_resolved[cname] {
			return idx < flags.len && flags[idx]
		}
	}
	return none
}

fn (g &FlatGen) fn_param_is_shared_for_call(idx int, name1 string, name2 string, name3 string, name4 string) bool {
	if g.shared_param_index_empty || (!g.has_shared_params && g.tc.fn_shared_params.len == 0) || idx < 0 {
		return false
	}
	mut found_exact := false
	if flag := g.fn_param_shared_exact(name1, idx) {
		found_exact = true
		if flag {
			return true
		}
	}
	if name2 != name1 {
		if flag := g.fn_param_shared_exact(name2, idx) {
			found_exact = true
			if flag {
				return true
			}
		}
	}
	if name3 != name1 && name3 != name2 {
		if flag := g.fn_param_shared_exact(name3, idx) {
			found_exact = true
			if flag {
				return true
			}
		}
	}
	if name4 != name1 && name4 != name2 && name4 != name3 {
		if flag := g.fn_param_shared_exact(name4, idx) {
			found_exact = true
			if flag {
				return true
			}
		}
	}
	if found_exact {
		return false
	}
	return g.fn_param_is_shared(name1, idx) || g.fn_param_is_shared(name2, idx)
		|| g.fn_param_is_shared(name3, idx) || g.fn_param_is_shared(name4, idx)
}

fn (mut g FlatGen) precompute_shared_param_index() {
	// The checker also stores all-false arrays to preserve exact-name shadowing.
	// When no declaration has a shared parameter, every query is false without
	// copying those arrays or searching their source/C-name aliases per call.
	g.shared_param_index_empty = !g.has_shared_params
	if g.shared_param_index_empty {
		for _, flags in g.tc.fn_shared_params {
			if true in flags {
				g.shared_param_index_empty = false
				break
			}
		}
	}
	if g.shared_param_index_empty {
		return
	}
	for name, flags in g.tc.fn_shared_params {
		g.fn_shared_params_resolved[name] = flags.clone()
	}
	for name, flags in g.fn_decl_shared_params {
		// The name's own entry is authoritative (mirrors fn_param_is_shared's
		// first-present-candidate rule); merging short-name variants here
		// would smear another declaration's shared flags onto this one.
		// Store empty/all-false results too. Presence in this map is what turns
		// the very hot call-site query into one lookup.
		g.fn_shared_params_resolved[name] = flags.clone()
	}
}

fn (mut g FlatGen) gen_shared_local_receiver_arg(base_id flat.NodeId) bool {
	if int(base_id) < 0 || int(base_id) >= g.a.nodes.len {
		return false
	}
	base := g.a.nodes[int(base_id)]
	if base.kind == .paren && base.children_count > 0 {
		return g.gen_shared_local_receiver_arg(g.a.child(&base, 0))
	}
	if base.kind == .prefix && base.value == 'shared' && base.children_count > 0 {
		return g.gen_shared_local_receiver_arg(g.a.child(&base, 0))
	}
	if base.kind != .ident || !g.local_ident_is_shared_wrapper(base.value) {
		return false
	}
	g.write(g.shared_storage_ident_c_name(base.value))
	return true
}

fn (mut g FlatGen) fn_needs_implicit_veb_ctx(node flat.Node) bool {
	// Only a `...Result` return can be `veb.Result`; skip the receiver scan for the rest.
	if node.typ != cgen_veb_result_source_type && !node.typ_text().ends_with('Result') {
		return false
	}
	return g.fn_has_receiver_param(node) && g.fn_returns_veb_result(node)
		&& !g.fn_receiver_type_is_context(node) && !g.fn_has_veb_context_param(node)
		&& g.type_name_known_in_current_module('Context')
}

// is_implicit_veb_ctx_param reports whether a callee parameter is the hidden
// veb `Context` pointer that callers do not supply explicitly.
fn (g &FlatGen) is_implicit_veb_ctx_param(pt &types.Type) bool {
	if pt is types.Pointer {
		return flat.source_type_syntax(pt.base_type.source_type_id()).unqualified() == flat.source_type_id('Context')
	}
	return implicit_veb_ctx_short_type_id(pt.source_type_id()) == flat.source_type_id('Context')
}

fn implicit_veb_ctx_short_type_id(type_id u32) u32 {
	base := if flat.source_type_shape(type_id).has(.mutable_type) {
		flat.source_type_syntax(type_id).raw_base()
	} else {
		type_id
	}
	return flat.source_type_syntax(flat.source_type_syntax(base).pointer_raw_base()).unqualified()
}

fn (g &FlatGen) call_has_implicit_veb_ctx(names []string) bool {
	if g.tc.fn_implicit_veb_ctx.len == 0 {
		return false
	}
	for name in names {
		if name.len == 0 {
			continue
		}
		if g.tc.fn_implicit_veb_ctx[name] {
			return true
		}
		cname := g.cname(name)
		if cname != name && g.tc.fn_implicit_veb_ctx[cname] {
			return true
		}
	}
	return false
}

fn (g &FlatGen) cur_veb_ctx_name() ?string {
	for i, name in g.cur_param_names {
		if i < g.cur_param_type_values.len {
			param_type := g.cur_param_type_values[i]
			short_name := implicit_veb_ctx_short_type_id(param_type.source_type_id())
			if short_name == flat.source_type_id('Context') || g.tc.is_veb_context_type(param_type) {
				return name
			}
		}
	}
	return none
}

fn (g &FlatGen) type_name_known_in_current_module(name string) bool {
	qualified_qname_id := g.tc.qualify_type_name(flat.source_type_id(name))
	return qualified_qname_id in g.struct_decl_infos || g.tc.type_aliases.contains(qualified_qname_id) || qualified_qname_id in g.tc.enum_names
		|| g.tc.sum_types.contains(qualified_qname_id) || qualified_qname_id in g.tc.interface_names
}

fn (g &FlatGen) type_name_known(name_id u32) bool {
	if types.is_builtin_type_name_id(name_id)
		|| name_id in [flat.source_type_id('C'), flat.source_type_id('JS')] {
		return true
	}
	qname_id := g.tc.qualify_type_name(name_id)
	return name_id in g.struct_decl_infos || qname_id in g.struct_decl_infos || g.tc.type_aliases.contains(name_id)
		|| g.tc.type_aliases.contains(qname_id) || name_id in g.tc.structs || qname_id in g.tc.structs
		|| name_id in g.tc.enum_names || qname_id in g.tc.enum_names || g.tc.sum_types.contains(name_id)
		|| g.tc.sum_types.contains(qname_id) || name_id in g.tc.interface_names || qname_id in g.tc.interface_names
}

fn (mut g FlatGen) fn_returns_veb_result(node flat.Node) bool {
	if node.typ == cgen_veb_result_source_type {
		return true
	}
	// Only a spelling ending in `Result` can resolve to `veb.Result`; skip the
	// type parse for every other method return type.
	if !flat.source_type_syntax(node.typ).result_suffix() {
		return false
	}
	ret := g.parse_node_type(&node)
	return ret.source_type_id() == cgen_veb_result_source_type
}

fn (mut g FlatGen) fn_has_veb_context_param(node flat.Node) bool {
	for i in 0 .. node.children_count {
		p := g.a.child_node(&node, i)
		if p.kind == .param && g.tc.is_veb_context_type(g.tc.parse_type(p.typ)) {
			return true
		}
	}
	return false
}

fn (g &FlatGen) fn_implicit_veb_ctx_insert_index(node flat.Node) int {
	if g.fn_has_receiver_param(node) {
		return 1
	}
	return 0
}

fn (g &FlatGen) fn_has_receiver_param(node flat.Node) bool {
	if !node.value.contains('.') || node.children_count == 0 {
		return false
	}
	first := g.a.child_node(&node, 0)
	if first.kind != .param || first.typ == 0 {
		return false
	}
	receiver := c_short_name_view(c_owner_name_view(node.value))
	param_type := flat.source_type_name(flat.source_type_syntax(flat.source_type_syntax(first.typ).pointer_raw_base()).unqualified())
	return receiver == param_type
}

fn (g &FlatGen) fn_receiver_type_is_context(node flat.Node) bool {
	if !g.fn_has_receiver_param(node) {
		return false
	}
	first := g.a.child_node(&node, 0)
	return flat.source_type_syntax(flat.source_type_syntax(first.typ).pointer_raw_base()).unqualified() == flat.source_type_id('Context')
}

fn (mut g FlatGen) implicit_veb_ctx_type() types.Type {
	return *g.tc.parse_type(flat.source_type_id('mut Context'))
}

fn (mut g FlatGen) fn_node_return_type(node flat.Node, module_name string) types.Type {
	// Runtime helpers in `builtin` can share their bare name with a user function
	// in `main`. The global bare-name signature table is ambiguous in that case;
	// the declaration annotation remains module-local and authoritative.
	if module_name in ['', 'main', 'builtin'] && c_main_runtime_shadow_fn_names[node.value] {
		declared := g.tc.parse_resolution_type(node.typ)
		if declared !is types.Unknown {
			return declared
		}
	}
	if g.tc.autofree_mode && module_name in ['', 'main'] {
		for key in [node.value, dotted_fn_name_in_module(module_name, node.value)] {
			if raw_return_source_id := g.tc.fn_ret_type_texts.type_id(key) {
				clean_return_id := flat.source_type_syntax(raw_return_source_id).trimmed()
				if target_source_id := g.tc.type_aliases.type_id(clean_return_id) {
					return types.Type(types.Alias{
						name_id:   clean_return_id
						base_type: g.tc.parse_type(target_source_id)
					})
				}
			}
		}
		declared := g.tc.parse_resolution_type(node.typ)
		if declared is types.Alias {
			return declared
		}
	}
	if rt := g.fn_node_return_type_from_signatures(node, module_name) {
		return rt
	}
	if info := g.generic_receiver_method_call_info(node.value) {
		return info.return_type
	}
	return g.tc.parse_resolution_type(node.typ)
}

fn (mut g FlatGen) fn_node_return_type_from_signatures(node flat.Node, module_name string) ?types.Type {
	if rt := g.fn_decl_ret_types[fn_decl_module_key(module_name, node.value)] {
		return *rt
	}
	if module_name.len == 0 {
		if rt := g.fn_decl_ret_types[fn_decl_module_key('main', node.value)] {
			return *rt
		}
	}
	// For a function of the program, the bare name in that table can be another
	// module's alias (`json2.decode_T_Array_int` is also `decode_T_Array_int`) until
	// the function's own registration claims it; the checker's table below is its own.
	if !node.value.contains('.') && module_name !in ['', 'main', 'builtin'] {
		full_name := qualify_name_in_module(module_name, node.value)
		if rt := g.fn_decl_ret_types[full_name] {
			return *rt
		}
	}
	dotted_name := dotted_fn_name_in_module(module_name, node.value)
	if module_name.len > 0 && module_name != 'main' && module_name != 'builtin' {
		if rt := g.tc.fn_ret_types[dotted_name] {
			return rt
		}
		c_dotted_name := g.cname(dotted_name)
		if c_dotted_name != dotted_name {
			if rt := g.tc.fn_ret_types[c_dotted_name] {
				return rt
			}
		}
		if rt := g.tc.fn_ret_types[g.fn_c_name_in_module(module_name, node.value)] {
			return rt
		}
		if rt := g.tc.fn_ret_types[node.value] {
			return rt
		}
		c_value := g.cname(node.value)
		if c_value != node.value {
			if rt := g.tc.fn_ret_types[c_value] {
				return rt
			}
		}
		return none
	}
	if rt := g.tc.fn_ret_types[node.value] {
		return rt
	}
	c_value := g.cname(node.value)
	if c_value != node.value {
		if rt := g.tc.fn_ret_types[c_value] {
			return rt
		}
	}
	if dotted_name != node.value {
		if rt := g.tc.fn_ret_types[dotted_name] {
			return rt
		}
		c_dotted_name := g.cname(dotted_name)
		if c_dotted_name != dotted_name {
			if rt := g.tc.fn_ret_types[c_dotted_name] {
				return rt
			}
		}
	}
	cname := g.fn_c_name_in_module(module_name, node.value)
	if cname != node.value && cname != c_value {
		if rt := g.tc.fn_ret_types[cname] {
			return rt
		}
	}
	return none
}

@[direct_array_access]
fn (mut g FlatGen) fn_node_param_types(node flat.Node, module_name string) []types.Type {
	if g.fn_needs_implicit_veb_ctx(node) {
		return []types.Type{}
	}
	mut explicit_params := 0
	for i in 0 .. node.children_count {
		if g.a.child_node(&node, i).kind != .param {
			if g.prefix_param_scan {
				break
			}
			continue
		}
		explicit_params++
	}
	// The module-scoped key first: a method name (`Recv.method`) is dotted but
	// not module-qualified, and two modules declaring the same receiver/method
	// pair must not share an entry.
	if params := g.fn_decl_param_types[fn_decl_module_key(module_name, node.value)] {
		if params.len == explicit_params {
			return params
		}
	}
	// A source name spelled like a readable static method C name (`int__static__tag`)
	// is also the C-name alias of that static method (`int.tag`). Its unqualified
	// alias entry can belong to the method, so read the checker's signature instead.
	if !node.value.contains('.') && !naming.word_name_needs_internal_namespace(node.value) {
		full_name := qualify_name_in_module(module_name, node.value)
		if params := g.fn_decl_param_types[full_name] {
			if params.len == explicit_params {
				return params
			}
		}
	}
	if params := g.fn_node_param_types_from_signatures(node, module_name, explicit_params) {
		return params
	}
	if info := g.generic_receiver_method_call_info(node.value) {
		if info.params.len == explicit_params {
			return info.params.clone()
		}
	}
	return []types.Type{}
}

fn (mut g FlatGen) fn_node_param_types_from_signatures(node flat.Node, module_name string, explicit_params int) ?[]types.Type {
	if module_name.len > 0 && module_name != 'main' && module_name != 'builtin' {
		dotted_name := dotted_fn_name_in_module(module_name, node.value)
		if params := g.matching_fn_param_types(dotted_name, explicit_params) {
			return params
		}
		c_dotted_name := g.cname(dotted_name)
		if c_dotted_name != dotted_name {
			if params := g.matching_fn_param_types(c_dotted_name, explicit_params) {
				return params
			}
		}
		if params := g.matching_fn_param_types(g.fn_c_name_in_module(module_name, node.value), explicit_params) {
			return params
		}
		if params := g.matching_fn_param_types(node.value, explicit_params) {
			return params
		}
		c_value := g.cname(node.value)
		if c_value != node.value {
			if params := g.matching_fn_param_types(c_value, explicit_params) {
				return params
			}
		}
		return none
	}
	if params := g.matching_fn_param_types(node.value, explicit_params) {
		return params
	}
	c_value := g.cname(node.value)
	if c_value != node.value {
		if params := g.matching_fn_param_types(c_value, explicit_params) {
			return params
		}
	}
	dotted_name := dotted_fn_name_in_module(module_name, node.value)
	if dotted_name != node.value {
		if params := g.matching_fn_param_types(dotted_name, explicit_params) {
			return params
		}
		c_dotted_name := g.cname(dotted_name)
		if c_dotted_name != dotted_name {
			if params := g.matching_fn_param_types(c_dotted_name, explicit_params) {
				return params
			}
		}
	}
	cname := g.fn_c_name_in_module(module_name, node.value)
	if cname != node.value && cname != c_value {
		if params := g.matching_fn_param_types(cname, explicit_params) {
			return params
		}
	}
	return none
}

fn (g &FlatGen) matching_fn_param_types(name string, explicit_params int) ?[]types.Type {
	if name.len == 0 {
		return none
	}
	params := g.tc.fn_param_types[name] or { return none }
	if params.len != explicit_params {
		return none
	}
	return params
}

fn (g &FlatGen) generic_receiver_method_call_info(name string) ?types.CallInfo {
	if g.skip_generics {
		return none
	}
	// Most names have no `[` at all, so neither can their receiver part.
	if !name.contains_u8(`[`) || !name.contains_u8(`.`) {
		return none
	}
	receiver := name.all_before_last('.')
	if !receiver.contains_u8(`[`) || !receiver.contains_u8(`]`) {
		return none
	}
	return g.tc.resolve_generic_struct_method(flat.source_type_id(receiver), name.all_after_last('.'))
}

fn (mut g FlatGen) fn_node_signature_names(node flat.Node, module_name string) []string {
	dotted_name := dotted_fn_name_in_module(module_name, node.value)
	cname := g.fn_c_name_in_module(module_name, node.value)
	mut names := []string{}
	if module_name.len > 0 && module_name != 'main' && module_name != 'builtin' {
		names << dotted_name
		names << g.cname(dotted_name)
		names << cname
		names << node.value
		names << g.cname(node.value)
	} else {
		names << node.value
		names << g.cname(node.value)
		names << dotted_name
		names << g.cname(dotted_name)
		names << cname
	}
	mut deduped := []string{cap: names.len}
	for name in names {
		if name.len > 0 && name !in deduped {
			deduped << name
		}
	}
	return deduped
}

fn (mut g FlatGen) fn_node_effective_param_type(param flat.Node, typed types.Type) types.Type {
	if !param.is_mut || param.op != .amp || typed !is types.Pointer {
		return typed
	}
	declared := g.tc.parse_resolution_type(param.typ)
	if declared.source_type_id() != typed.source_type_id() {
		// Generic specialization already records the mutable caller-slot pointer in
		// its concrete signature.
		return typed
	}
	return types.Type(types.Pointer{
		base_type: types.new_type_reference(types.Type(typed))
	})
}

fn mut_param_has_builtin_pointer_value(param flat.Node) bool {
	return param.is_mut_builtin_pointer_param()
}

// write_fn_node_params writes fn node params output for c.
fn (mut g FlatGen) write_fn_node_params(node flat.Node) {
	mut params_len := 0
	for i in 0 .. node.children_count {
		if g.a.child_node(&node, i).kind == .param {
			params_len++
		}
	}
	needs_implicit_ctx := g.fn_needs_implicit_veb_ctx(node)
	if needs_implicit_ctx {
		params_len++
	}
	if params_len == 0 {
		g.write('void')
		return
	}
	mut written := 0
	mut param_idx := 0
	mut implicit_ctx_written := false
	insert_implicit_ctx_after_first := needs_implicit_ctx && g.fn_has_receiver_param(node)
	typed_params := g.fn_node_param_types(node, g.tc.cur_module)
	concrete_optional_params := g.is_specialized_generic_fn_node(node)
	for i in 0 .. node.children_count {
		param_id := g.a.child(&node, i)
		p := g.a.node(param_id)
		if p.kind != .param {
			continue
		}
		if p.typ == flat.source_type_id('...') {
			g.write('...')
			written++
			if written < params_len {
				g.write(', ')
			}
			continue
		}
		raw_pt := if param_idx < typed_params.len {
			typed_params[param_idx]
		} else {
			g.tc.parse_resolution_type(p.typ)
		}
		effective_pt := g.fn_node_effective_param_type(p, raw_pt)
		param_idx++
		if concrete_optional_params && type_is_optional_result(effective_pt) && p.value.len > 0 {
			g.cur_concrete_optional_params[p.value] = true
		}
		ct := if shared_ct := g.shared_param_c_type(p.typ) {
			shared_ct
		} else if concrete_optional_params
			&& (effective_pt is types.OptionType || effective_pt is types.ResultType) {
			g.optional_type_name(effective_pt)
		} else if effective_pt is types.Pointer && (effective_pt.base_type is types.OptionType
			|| effective_pt.base_type is types.ResultType) {
			g.optional_type_name(effective_pt)
		} else if effective_pt is types.ArrayFixed {
			'${g.fixed_array_elem_c_type(effective_pt.elem_type)}*'
		} else if type_is_optional_result(effective_pt) {
			g.optional_type_name(effective_pt)
		} else if wide_ct := g.wide_enum_signature_c_type(effective_pt) {
			wide_ct
		} else {
			g.parameter_c_type(effective_pt)
		}
		if ct.starts_with('fn_ptr:') {
			g.write(g.resolve_fn_ptr_type(ct))
		} else {
			g.write(ct)
		}
		if p.value.len > 0 {
			g.write(' ')
			param_name := if p.value == '_' {
				'_${written}'
			} else {
				g.local_decl_cname(p.value)
			}
			g.write(param_name)
		}
		written++
		if insert_implicit_ctx_after_first && !implicit_ctx_written {
			if written < params_len {
				g.write(', ')
			}
			g.write_implicit_veb_ctx_param()
			written++
			implicit_ctx_written = true
		}
		if written < params_len {
			g.write(', ')
		}
	}
	if needs_implicit_ctx && !implicit_ctx_written {
		g.write_implicit_veb_ctx_param()
	}
}

fn (mut g FlatGen) explicit_mut_pointer_param_type(param flat.Node, typ types.Type) types.Type {
	if !param.is_mut || param.op != .amp || typ !is types.Pointer {
		return typ
	}
	decl_type := g.tc.parse_resolution_type(param.typ)
	mut decl_depth := 0
	mut decl_base := decl_type
	for decl_base is types.Pointer {
		decl_depth++
		decl_base = decl_base.base_type
	}
	mut actual_depth := 0
	mut actual_base := typ
	for actual_base is types.Pointer {
		actual_depth++
		actual_base = actual_base.base_type
	}
	if actual_depth > decl_depth {
		return typ
	}
	return types.Type(types.Pointer{
		base_type: types.new_type_reference(types.Type(typ))
	})
}

fn (g &FlatGen) is_specialized_generic_fn_node(node flat.Node) bool {
	return g.cur_fn_is_specialized || g.name_uses_specialized_generic_abi(node.value)
}

fn (mut g FlatGen) write_implicit_veb_ctx_param() {
	pt := g.implicit_veb_ctx_type()
	g.write(g.tc.c_type(pt))
	g.write(' ctx')
}

// write_c_fn_node_params writes c fn node params output for c.
fn (mut g FlatGen) write_c_fn_node_params(node flat.Node) {
	if node.children_count == 0 {
		g.write('void')
		return
	}
	mut written := 0
	for i in 0 .. node.children_count {
		param_id := g.a.child(&node, i)
		p := g.a.node(param_id)
		if p.kind != .param {
			continue
		}
		raw_typ_id := if p.typ != 0 { p.typ } else { p.source_value_id() }
		if raw_typ_id == 0 {
			continue
		}
		pt := g.tc.parse_type(raw_typ_id)
		ct := if pt is types.OptionType || pt is types.ResultType {
			g.optional_type_name(pt)
		} else {
			g.fn_ptr_signature_type(pt) or { g.tc.c_type(pt) }
		}
		if written > 0 {
			g.write(', ')
		}
		if ct.starts_with('fn_ptr:') {
			g.write(g.resolve_fn_ptr_type(ct))
		} else {
			g.write(ct)
		}
		if p.typ != 0 && p.value.len > 0 {
			g.write(' ')
			param_name := if p.value == '_' { '_${written}' } else { g.cname(p.value) }
			g.write(param_name)
		}
		written++
	}
	if written == 0 {
		g.write('void')
	}
}

// fn_ptr_typedefs supports fn ptr typedefs handling for FlatGen.
fn (mut g FlatGen) fn_ptr_typedefs() {
	// The emitted set persists on g so a second (post-region) call emits only
	// typedefs the body workers registered beyond the pre-seeded set.
	start_len := g.emitted_fn_ptr_typedefs.len
	mut optional_tags := map[string]bool{}
	for encoded, _ in g.fn_ptr_types {
		if g.used_fn_ptr_types[encoded] && !g.emitted_fn_ptr_typedefs[encoded] {
			for tag in fn_ptr_optional_struct_tags(encoded) {
				optional_tags[tag] = true
			}
		}
	}
	mut sorted_optional_tags := optional_tags.keys()
	sorted_optional_tags.sort()
	for tag in sorted_optional_tags {
		g.writeln('struct ${tag};')
	}
	if sorted_optional_tags.len > 0 {
		g.writeln('')
	}
	for {
		mut pending_encoded := []string{}
		for encoded, _ in g.fn_ptr_types {
			if !g.used_fn_ptr_types[encoded] || g.emitted_fn_ptr_typedefs[encoded] {
				continue
			}
			pending_encoded << encoded
		}
		if pending_encoded.len == 0 {
			break
		}
		pending_encoded.sort()
		before := g.emitted_fn_ptr_typedefs.len
		for encoded in pending_encoded {
			g.emit_fn_ptr_typedef(encoded, g.fn_ptr_types[encoded], mut g.emitted_fn_ptr_typedefs)
		}
		// A multidimensional fixed-array parameter still needs its inner array
		// typedef, whose element struct may be emitted later by struct_decls.
		if g.emitted_fn_ptr_typedefs.len == before {
			break
		}
	}
	if g.emitted_fn_ptr_typedefs.len > start_len {
		g.writeln('')
	}
}

fn fn_ptr_optional_struct_tags(encoded string) []string {
	mut tags := map[string]bool{}
	mut i := 0
	for i < encoded.len {
		if !c_ident_char(encoded[i]) {
			i++
			continue
		}
		start := i
		for i < encoded.len && c_ident_char(encoded[i]) {
			i++
		}
		name := encoded[start..i]
		if is_wrapped_c_type(name) {
			tags[name] = true
		}
	}
	return tags.keys()
}

fn (mut g FlatGen) emit_fn_ptr_typedef(encoded string, name string, mut emitted map[string]bool) {
	if emitted[encoded] {
		return
	}
	if g.cached_support_identifiers[name] {
		emitted[encoded] = true
		return
	}
	if !g.fn_ptr_typedef_ready(encoded) {
		return
	}
	emitted[encoded] = true
	if !encoded.starts_with('fn_ptr:') {
		return
	}
	ret, params := fn_ptr_typedef_parts(encoded)
	if ret.starts_with('Array_fixed_') && ret !in g.fixed_array_ret_wrappers {
		return
	}
	ret_ct := g.fn_ptr_return_ct(g.fn_ptr_typedef_type(ret, mut emitted))
	params_ct := g.fn_ptr_typedef_params(params, mut emitted)
	callconv := naming.fn_ptr_callconv(encoded)
	prefix := if callconv.len > 0 { 'VCALLCONV(${callconv}) ' } else { '' }
	g.writeln('typedef ${ret_ct} (${prefix}*${name})(${params_ct});')
}

fn fn_ptr_typedef_parts(encoded string) (string, string) {
	return naming.fn_ptr_encoded_split(encoded)
}

fn (mut g FlatGen) fn_ptr_typedef_params(params string, mut emitted map[string]bool) string {
	param_cts := naming.fn_ptr_encoded_params(params)
	if param_cts.len == 0 {
		return 'void'
	}
	mut out := []string{}
	for param in param_cts {
		ct := g.fn_ptr_parameter_ct(param)
		parameter := g.fn_ptr_typedef_type(ct, mut emitted)
		sum_name := g.sum_name_lookup[flat.source_type_id(ct)] or { u32(0) }
		out << if g.tc.sum_types.contains(sum_name) {
			'${parameter}*'
		} else {
			parameter
		}
	}
	return out.join(', ')
}

// C adjusts a fixed-array function parameter to a pointer to its element.
// Naming the outer array typedef here requires a complete element struct even
// for a one-dimensional callback declared inside that same struct.
fn (mut g FlatGen) fn_ptr_parameter_ct(param string) string {
	clean := trimmed_space(param)
	if info := g.fixed_array_typedefs_needed[clean] {
		old_module := g.tc.cur_module
		g.tc.cur_module = info.module
		ct := g.fixed_array_elem_c_type(info.arr.elem_type) + '*'
		g.tc.cur_module = old_module
		return ct
	}
	return clean
}

fn (mut g FlatGen) fn_ptr_typedef_ready(encoded string) bool {
	if !encoded.starts_with('fn_ptr:') { return true }
	ret, params := fn_ptr_typedef_parts(encoded)
	if !g.fn_ptr_nested_typedef_ready(ret) { return false }
	for param in naming.fn_ptr_encoded_params(params) {
		ct := g.fn_ptr_parameter_ct(param)
		if !g.fn_ptr_nested_typedef_ready(ct) { return false }
		bare := ct.trim_right('*')
		if bare.starts_with('Array_fixed_') && !g.emitted_fixed_array_typedefs[bare] {
			return false
		}
	}
	return true
}

fn (mut g FlatGen) fn_ptr_nested_typedef_ready(ct string) bool {
	bare := ct.trim_right('*')
	if bare.starts_with('__v_sum_fixed_pointer_') {
		return g.emitted_fixed_array_typedefs[bare] || g.cached_support_identifiers[bare]
	}
	if ct.starts_with('fn_ptr:') { return g.fn_ptr_typedef_ready(fn_ptr_typedef_normalized(ct)) }
	if ct.starts_with('_fn_ptr_') {
		for encoded, name in g.fn_ptr_types {
			if name == ct.trim_right('*') { return g.fn_ptr_typedef_ready(encoded) }
		}
	}
	return true
}

fn (mut g FlatGen) fn_ptr_field_typedef_ready(typ types.Type) bool {
	if slot_type := g.sum_pointer_slot_c_type(typ) {
		return g.fn_ptr_nested_typedef_ready(slot_type)
	}
	match typ {
		types.Alias {
			if unalias_type(typ) is types.FnType {
				encoded := g.fn_ptr_signature_type(typ) or { return false }
				if !g.fn_ptr_typedef_ready(encoded) { return false }
				name := g.resolve_fn_ptr_type(encoded)
				g.emit_fn_ptr_typedef(encoded, name, mut g.emitted_fn_ptr_typedefs)
				return true
			}
			return g.fn_ptr_field_typedef_ready(typ.base_type)
		}
		types.Pointer { return g.fn_ptr_field_typedef_ready(typ.base_type) }
		types.ArrayFixed { return g.fn_ptr_field_typedef_ready(typ.elem_type) }
		types.FnType {
			encoded := g.fn_ptr_type_key(typ)
			if !g.fn_ptr_typedef_ready(encoded) { return false }
			name := g.resolve_fn_ptr_type(encoded)
			g.emit_fn_ptr_typedef(encoded, name, mut g.emitted_fn_ptr_typedefs)
			return true
		}
		else { return true }
	}
}

fn (mut g FlatGen) fn_ptr_typedef_type(typ string, mut emitted map[string]bool) string {
	mut clean := trimmed_space(typ)
	if clean.len == 0 {
		return 'void'
	}
	if clean.starts_with('fn_ptr:') {
		clean = fn_ptr_typedef_normalized(clean)
		name := g.resolve_fn_ptr_type(clean)
		g.emit_fn_ptr_typedef(clean, name, mut emitted)
		return name
	}
	if clean.starts_with('_fn_ptr_') {
		// C-ABI keys name a nested callback by its typedef (see
		// c_extern_interop_type_name); emit it before the enclosing typedef.
		g.ensure_fn_ptr_typedef_by_name(clean.trim_right('*'))
		return clean
	}
	if is_wrapped_c_type(clean) {
		return 'struct ${clean}'
	}
	if tagged := fn_ptr_typedef_generic_placeholder_struct_tag(clean) {
		return tagged
	}
	if g.fn_ptr_typedef_is_generic_placeholder(clean) {
		return 'int'
	}
	return clean
}

fn fn_ptr_typedef_normalized(typ string) string {
	clean := trimmed_space(typ)
	if !clean.starts_with('fn_ptr:') {
		return clean
	}
	payload := clean['fn_ptr:'.len..]
	if payload.contains('|') {
		return clean
	}
	return 'fn_ptr:${payload}|void'
}

fn (g &FlatGen) fn_ptr_typedef_is_generic_placeholder(typ string) bool {
	mut clean := trimmed_space(typ)
	for clean.ends_with('*') {
		clean = clean[..clean.len - 1].trim_space()
	}
	if clean.starts_with('struct ') {
		clean = clean['struct '.len..].trim_space()
	}
	if g.type_name_known(flat.source_type_id(clean))
		|| (clean.contains('__') && g.type_name_known(flat.source_type_id(clean.replace('__', '.')))) {
		return false
	}
	short := if clean.contains('__') {
		clean.all_after_last('__')
	} else if clean.contains('.') {
		clean.all_after_last('.')
	} else {
		clean
	}
	if !codegen_generic_placeholder_name(short) {
		return false
	}
	if g.type_name_known(flat.source_type_id(short)) {
		return false
	}
	return true
}

fn fn_ptr_typedef_generic_placeholder_struct_tag(typ string) ?string {
	mut clean := trimmed_space(typ)
	mut ptr_suffix := ''
	for clean.ends_with('*') {
		clean = clean[..clean.len - 1].trim_space()
		ptr_suffix += '*'
	}
	if clean.starts_with('struct ') {
		clean = clean['struct '.len..].trim_space()
	}
	segment := if clean.contains('__') {
		clean.all_after_last('__')
	} else {
		clean
	}
	if !segment.contains('_') {
		return none
	}
	suffix := segment.all_after_last('_')
	if suffix.len == 1 && suffix[0] >= `A` && suffix[0] <= `Z` {
		return 'struct ${clean}${ptr_suffix}'
	}
	return none
}

// multi_return_forward_decls forward-declares every multi-return struct that the
// generated C can reference by name. It must run before fn_ptr_typedefs(), because
// a function-pointer typedef may name a multi-return as its (by-value) return type
// — and a `typedef RET (*fp)(...)` only needs RET's tag declared, not its full
// layout. The full struct bodies are emitted later by multi_return_typedefs(),
// after the member struct definitions they depend on are available.
fn (mut g FlatGen) multi_return_forward_decls() {
	mut emitted := map[string]bool{}
	g.walk_multi_return_typedefs(mut emitted, true)
	// Also cover multi-returns reachable only as a fn-pointer return type: parallel
	// cgen preseeds fn-ptr types that the serial path never materializes, so their
	// return multi-returns may not appear among the function/expression types above.
	for encoded, _ in g.fn_ptr_types {
		if !g.used_fn_ptr_types[encoded] {
			continue
		}
		ret, _ := fn_ptr_typedef_parts(encoded)
		if ret.starts_with('multi_return_') && ret !in emitted {
			emitted[ret] = true
			g.writeln('typedef struct ${ret} ${ret};')
		}
	}
	if emitted.len > 0 {
		g.writeln('')
	}
}

// multi_return_typedefs emits the full struct definitions for multi-return types.
fn (mut g FlatGen) multi_return_typedefs() {
	mut emitted := map[string]bool{}
	g.walk_multi_return_typedefs(mut emitted, false)
	if emitted.len > 0 {
		g.writeln('')
	}
}

// walk_multi_return_typedefs visits every multi-return type reachable from a
// function return type or an expression type and emits it via emit_multi_return_typedef.
// Shared by the forward-declaration and full-definition passes so both see the same
// set in the same (deterministic) order.
fn (mut g FlatGen) walk_multi_return_typedefs(mut emitted map[string]bool, forward_only bool) {
	if !g.multi_return_types_ready {
		g.collect_multi_return_types()
	}
	for typ in g.multi_return_types {
		g.emit_concrete_multi_return_typedef(typ, mut emitted, forward_only)
	}
}

fn (mut g FlatGen) collect_multi_return_types() {
	g.collect_declaration_signature_types()
}

fn (mut g FlatGen) collect_concrete_multi_return_type(typ types.Type) {
	if g.type_contains_generic_placeholder(typ) {
		return
	}
	g.collect_known_concrete_multi_return_type(typ)
}

fn (mut g FlatGen) collect_known_concrete_multi_return_type(typ types.Type) {
	if typ is types.OptionType {
		g.collect_known_concrete_multi_return_type(typ.base_type)
		return
	}
	if typ is types.ResultType {
		g.collect_known_concrete_multi_return_type(typ.base_type)
		return
	}
	if typ is types.MultiReturn {
		for part in typ.types {
			// A discarded destructuring slot can be recorded as the synthetic
			// type `_`. It has no C representation and the actual call tuple is
			// already collected from the callee's return signature.
			if part.source_type_id() == cgen_discard_source_type || g.multi_return_field_c_type(part) == '_' {
				return
			}
		}
		name := g.multi_return_c_type_name(typ)
		if name !in g.multi_return_type_names {
			g.multi_return_type_names[name] = true
			g.multi_return_types << types.Type(typ)
		}
	}
}

fn (mut g FlatGen) emit_concrete_multi_return_typedef(ret types.Type, mut emitted map[string]bool, forward_only bool) {
	if g.type_contains_generic_placeholder(ret) {
		return
	}
	g.emit_multi_return_typedef(ret, mut emitted, forward_only)
}

// emit_multi_return_typedef emits one multi-return type: a forward declaration
// (`typedef struct NAME NAME;`) when forward_only, otherwise the full struct body
// (`struct NAME { ... };`). The two forms are paired — the forward decl provides the
// typedef name, the body completes the tagged struct.
fn (mut g FlatGen) emit_multi_return_typedef(ret types.Type, mut emitted map[string]bool, forward_only bool) {
	if ret is types.OptionType {
		g.emit_multi_return_typedef(ret.base_type, mut emitted, forward_only)
		return
	}
	if ret is types.ResultType {
		g.emit_multi_return_typedef(ret.base_type, mut emitted, forward_only)
		return
	}
	if ret is types.MultiReturn {
		name := g.multi_return_c_type_name(ret)
		if name in emitted || g.cached_support_identifiers[name] {
			return
		}
		emitted[name] = true
		if forward_only {
			for typ in ret.types {
				ct := g.value_c_type(typ)
				if ct.starts_with('fn_ptr:') {
					g.resolve_fn_ptr_type(ct)
				}
			}
			g.writeln('typedef struct ${name} ${name};')
		} else {
			g.emit_multi_return_field_option_typedefs(ret)
			g.writeln('struct ${name} {')
			for i, typ in ret.types {
				mut ct := g.multi_return_field_c_type(typ)
				if ct.starts_with('fn_ptr:') {
					ct = g.resolve_fn_ptr_type(ct)
				}
				g.writeln('\t${ct} arg${i};')
			}
			g.writeln('};')
		}
	}
}

fn (mut g FlatGen) emit_multi_return_field_option_typedefs(ret types.MultiReturn) {
	for typ in ret.types {
		if typ is types.OptionType || typ is types.ResultType {
			opt_name := g.optional_type_name(typ)
			if val_type_source_id := g.needed_optional_types.type_id(opt_name) {
				val_type := flat.source_type_name(val_type_source_id)

				g.emit_optional_typedef(opt_name, val_type)
			}
		}
	}
}

// resolve_fn_ptr_type resolves resolve fn ptr type information for c.
fn (mut g FlatGen) resolve_fn_ptr_type(typ string) string {
	g.used_fn_ptr_types[typ] = true
	return g.register_fn_ptr_type(typ)
}

fn (mut g FlatGen) register_fn_ptr_type(typ string) string {
	if cached := g.fn_ptr_types[typ] {
		return cached
	}
	name := naming.fn_ptr_type_name(typ)
	g.fn_ptr_types[typ] = name
	return name
}

// fn_ptr_type_key returns the normalized key used for function-pointer typedefs.
fn (mut g FlatGen) fn_ptr_type_key(typ types.FnType) string {
	ret := g.fn_ptr_signature_type(typ.return_type) or { g.tc.c_type(typ.return_type) }
	mut params := []string{}
	for i in 0 .. typ.params.len {
		param := fn_type_effective_param(typ, i)
		params << g.fn_ptr_signature_type(param) or { g.tc.c_type(param) }
	}
	return naming.fn_ptr_encoded(ret, params)
}

// fn_ptr_signature_type normalizes fixed arrays and nested callbacks while preserving pointer depth.
fn (mut g FlatGen) fn_ptr_signature_type(typ types.Type) ?string {
	if slot_type := g.sum_pointer_slot_c_type(typ) { return slot_type }
	// Function definitions already use this for backed enums; fn-pointer typedefs must
	// use it too, or a u64 enum is spelled `int` and loses every bit above 32.
	if wide_ct := g.wide_enum_signature_c_type(typ) { return wide_ct }
	if typ is types.OptionType || typ is types.ResultType {
		return g.optional_type_name(typ)
	}
	if typ is types.FnType {
		return g.fn_ptr_type_key(typ)
	}
	if typ is types.ArrayFixed {
		return g.fixed_array_c_type(typ)
	}
	if typ is types.Pointer {
		inner := g.fn_ptr_signature_type(typ.base_type)?
		// Resolve the callable before adding pointer indirection. Appending `*` to
		// its encoded signature instead changes the final parameter type.
		return (if inner.starts_with('fn_ptr:') { g.resolve_fn_ptr_type(inner) } else { inner }) + '*'
	}
	if typ is types.Alias {
		encoded := g.fn_ptr_signature_type(typ.base_type)?
		callconv := g.tc.type_alias_attribute_value(typ.source_type_id(), 'callconv') or { '' }
		return naming.fn_ptr_with_callconv(encoded, callconv)
	}
	return none
}

fn (g &FlatGen) shared_optional_call_type(id flat.NodeId, node flat.Node) ?types.Type {
	clean := flat.source_type_syntax(g.call_declared_return_type_text(id, node)?).trimmed()
	syntax := flat.source_type_syntax(clean)
	shape := flat.source_type_shape(clean)
	if syntax.byte_len() < 2 || (!shape.has(.option_type) && !shape.has(.result_type)) {
		return none
	}
	payload := flat.source_type_syntax(syntax.raw_base()).trimmed()
	if flat.source_type_shape(payload).has(.shared_type) {
		return none
	}
	pointer := g.shared_alias_pointer_type_from_text(payload)?
	return if shape.has(.option_type) {
		types.Type(types.OptionType{ base_type: types.new_type_reference(types.Type(pointer)) })
	} else {
		types.Type(types.ResultType{ base_type: types.new_type_reference(types.Type(pointer)) })
	}
}

// c_source_file_is_compiler_main identifies the CLI's bodyless POSIX bindings.
fn (g &FlatGen) c_source_file_is_compiler_main(source_file string) bool {
	root := g.compiler_vroot.replace('\\', '/').trim_right('/')
	path := source_file.replace('\\', '/')
	return root.len > 0 && (path.starts_with('${root}/cmd/v/')
		|| path.starts_with('cmd/v/') || path.starts_with('./cmd/v/'))
}
