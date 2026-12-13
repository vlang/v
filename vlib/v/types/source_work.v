module types

import v.flat

// SourceWork records the sparse parts of the parsed tree needed by subsequent
// self-host stages. Each checker lane collects its own declaration-aligned range.
pub struct SourceWork {
mut:
	nodes         voidptr
	version       u32
	parents       []flat.NodeId
	extra_parents []ExternalNodeEdge
pub mut:
	functions     []FunctionCost
	events        []i32
	metadata      []i32
	has_anonymous bool
}

pub struct FunctionCost {
pub:
	id        int
	check     int
	transform int
}

// source_work returns the index only while the original tree is intact.
pub fn (tc &TypeChecker) source_work(a &flat.FlatAst) ?SourceWork {
	if isnil(tc) || isnil(tc.source_index.nodes) || tc.source_index.nodes != a.nodes.data
		|| tc.source_index.parents.len != a.nodes.len || tc.source_index.version != a.parents_version {
		return none
	}
	return tc.source_index
}

// last_parents copies the checker's first-parent index, resolving shared
// children in the same order as the transformer's source-order scan.
pub fn (work &SourceWork) last_parents() []i32 {
	mut ids := []i32{cap: work.parents.len}
	if work.parents.len > 0 {
		// NodeId is an i32. Initialize every slot in the private copy.
		unsafe {
			ids.grow_len(work.parents.len)
			vmemcpy(ids.data, work.parents.data, work.parents.len * int(sizeof(i32)))
		}
	}
	for edge in work.extra_parents {
		if int(edge.parent) > ids[int(edge.child)] {
			ids[int(edge.child)] = int(edge.parent)
		}
	}
	return ids
}

pub struct FunctionCostCursor {
mut:
	pos int
}

// at looks up a declaration in an ascending stream, including skipped bodies.
pub fn (mut cursor FunctionCostCursor) at(costs []FunctionCost, id int) FunctionCost {
	for cursor.pos < costs.len && costs[cursor.pos].id < id {
		cursor.pos++
	}
	if cursor.pos < costs.len && costs[cursor.pos].id == id {
		return costs[cursor.pos]
	}
	return FunctionCost{}
}

// Low bits encode the transform weight. The remaining bits select the
// declaration boundaries and nodes visited by the two transform prescans.
pub const source_weight_mask = u8(15)
const source_metadata = u8(16)
const source_boundary = u8(32)
pub const source_event = u8(64)
pub const source_node_classes = build_source_node_classes()

fn build_source_node_classes() [256]u8 {
	mut classes := [256]u8{}
	for kind_id in 0 .. 256 {
		// NodeKind has a byte representation; unused slots get weight one.
		kind := unsafe { flat.NodeKind(kind_id) }
		weight := match kind {
			.call, .struct_init { u8(8) }
			.selector { u8(6) }
			.assign, .decl_assign, .selector_assign, .index_assign { u8(5) }
			.array_literal, .array_init, .map_init, .fn_literal, .lambda_expr, .string_interp {
				u8(4)
			}
			.index, .if_expr, .match_stmt, .for_stmt, .for_in_stmt, .select_stmt { u8(3) }
			.infix, .cast_expr, .as_expr, .or_expr, .return_stmt { u8(2) }
			else { u8(1) }
		}
		mut class := weight
		if kind in [.fn_decl, .param, .field_decl, .if_expr, .decl_assign] {
			class |= source_metadata
		}
		if kind in [.file, .module_decl, .struct_decl, .type_decl, .interface_decl, .enum_decl,
			.import_decl, .const_decl, .global_decl, .fn_decl, .c_fn_decl] {
			class |= source_boundary | source_event
		} else if kind in [.sql_expr, .fn_literal, .lambda_expr] {
			class |= source_event
		}
		classes[kind_id] = class
	}
	return classes
}
