module types

import v.flat

// decl_type_memo_slots is the size of the table of a DeclTypeMemo: the
// declarations of a file seldom write more type spellings than that.
const decl_type_memo_slots = 512

// DeclTypeMemo holds the type spellings that the checks of declared types
// (check_type_string_for_unsupported_generics) have settled for the file and
// module at hand: those that they leave without a report for every node of
// the file and every set of type parameters. The declarations of a file write
// the same few types over and over; a settled one is not taken apart again.
// The table is emptied when the file, the module, the resolution mode or the
// number of declared types changes, as the cache of qualified names is.
struct DeclTypeMemo {
mut:
	ids         [decl_type_memo_slots]u32
	file        string
	module_name string
	file_id     int
	fingerprint int
	mode        bool
	epoch       u32
}

// decl_type_memo_slot is the slot of a type spelling in the table of a DeclTypeMemo.
@[inline]
fn decl_type_memo_slot(typ_id u32) int {
	return int((typ_id * u32(0x9e3779b1)) >> 23)
}

// decl_type_memo_ready reports whether the attached memo can answer for a type
// spelling written at `node_id`. It empties the memo if the context has changed.
fn (mut tc TypeChecker) decl_type_memo_ready(node_id flat.NodeId) bool {
	// A type parameter of the function being checked is a known name only there.
	mut memo := tc.decl_type_memo
	if memo == unsafe { nil } || tc.fn_context.generic_params.len > 0 {
		return false
	}
	// The imports that a qualified name is looked up in are those of the file
	// of the node, besides those of the current file.
	file_id := int(tc.a.node(node_id).pos.id)
	fingerprint := tc.qualify_table_fingerprint()
	if memo.file_id != file_id || memo.fingerprint != fingerprint
		|| memo.mode != tc.resolution_type_mode || !same_string_data(memo.file, tc.cur_file)
		|| !same_string_data(memo.module_name, tc.cur_module) {
		memo.ids = [decl_type_memo_slots]u32{}
		memo.file = tc.cur_file
		memo.module_name = tc.cur_module
		memo.file_id = file_id
		memo.fingerprint = fingerprint
		memo.mode = tc.resolution_type_mode
		memo.epoch++
	}
	return true
}
