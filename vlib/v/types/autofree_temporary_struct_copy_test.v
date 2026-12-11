// vtest vflags: -d ownership
module types

import v.flat
import v.parser
import v.pref

fn test_autofree_temporary_struct_copy_keeps_source_in_return_drop_snapshot() {
	$if ownership ? {
		path := 'autofree_temporary_struct_copy.v'
		mut p := parser.Parser.new(pref.new_preferences())
		p.keep_source_texts = true
		// A literal string keeps this checker fixture independent of builtin methods.
		a := p.parse_text(path, '
module main

struct Name {
	s string
}

struct Insert {
	name Name
}

fn (insert Insert) run() int {
	return insert.name.s.len
}

fn make() Name {
	return Name{ s: "x" }
}

fn create(with_data bool) int {
	name := make()
	mut total := name.s.len
	if with_data {
		total += Insert{ name: name }.run()
	}
	return total
}

fn main() {
	_ = create(false)
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := TypeChecker.new(a)
		tc.autofree_mode = true
		tc.collect(a)
		tc.diagnostic_files[path] = true
		tc.check_semantics_opt(false)
		assert tc.errors.len == 0, tc.errors.str()
		drops := tc.ownership_drop_entries_at_return('create', path, 0)
		assert drops.any(it.name == 'name'), drops.str()
		mut copy_id := flat.empty_node
		for node in a.nodes {
			if node.kind == .field_init && node.value == 'name' && node.children_count > 0 {
				id := a.child(&node, 0)
				if a.node(id).kind == .ident && a.node(id).value == 'name' {
					copy_id = id
				}
			}
		}
		assert copy_id != flat.empty_node
		assert tc.ownership_state().borrowed_projection_actions[int(copy_id)] == .clone_value
	}
}
