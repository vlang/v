module driver

import os
import crypto.sha256
import v.flat
import v.parser
import v.pref

$if !skip_arm64 ? {
	import v.gen.arm64
	import v.ssa
}

$if !skip_arm64 ? {
	fn arm64_write_function(g &arm64.Gen, fi int, output string) ! {
		image := g.live_function(fi)!
		os.write_file_array(output, image)!
	}

	fn arm64_live_serve(mut session ssa.LiveSession, mut g arm64.Gen, files []string, output string) {
		a := session.tree()
		ids := arm64_live_source_ids(a)
		defer {
			for suffix in ['', '.imports'] { os.rm(output + suffix) or {} }
			for suffix in ['.worker', '.parsed'] { os.rmdir(output + suffix) or {} }
			os.rmdir(os.dir(output)) or {}
		}
		mut digests := [][]u8{}
		mut declarations := map[int][]int{}
		for file in files {
			id := ids[a.real_source_path(file)] or { return }
			digests << sha256.sum256(a.source_texts[id].bytes())
		}
		for i, node in a.nodes {
			if node.kind == .fn_decl {
				declarations[node.pos.id] << i
			}
		}
		mut initial := []u8{}
		for digest in digests { initial << digest }
		os.fd_write(0, sha256.sum256(initial).bytestr())
		eprintln('[live] compiler ready')
		for {
			request := os.get_line()
			if request == '' { return }
			idx := request.int()
			if idx < 0 || idx >= files.len { return }
			id := ids[a.real_source_path(files[idx])]
			next := os.read_file(files[idx]) or { return }
			mut compiled := false
			if edit := arm64_live_edit(a, declarations[id], a.source_texts[id], next) {
				mut src := a
				mut root := -1
				if edit.rhs >= 0 {
					mut p := parser.Parser.new(pref.new_preferences())
					src = p.parse_text('live.v', 'module main\nfn live() {\n value := ${edit.expr}\n}\n')
					for node in src.nodes {
						if node.kind == .decl_assign { root = int(src.child(&node, 1)) }
					}
					if root < 0 { return }
				}
				fi := session.rebuild(edit.decl, edit.rhs, src, root, edit.return_block) or {
					eprintln(err)
					return
				}
				// The image and the generator's per-function scratch buffers are
				// disposable once the loader can read the file.
				scope := prealloc_scope_begin_for_v3()
				arm64_write_function(g, fi, output) or {
					eprintln(err)
					return
				}
				prealloc_scope_leave_for_v3(scope)
				prealloc_scope_free_for_v3(scope)
				compiled = true
				eprintln('[live] recompiled ' + a.nodes[edit.decl].value_text())
			}
			mut hashes := []u8{}
			for i, digest in digests {
				if i == idx { hashes << sha256.sum256(next.bytes()) } else { hashes << digest }
			}
			if compiled {
				os.fd_write(0, sha256.sum256(hashes).bytestr())
			} else {
				os.fd_write(0, '0'.repeat(32))
			}
		}
	}
}

// A local initialized entirely with small integer arithmetic retains type int.
// Reject unrecognized tokens before invoking the parser in the resident process.
// Nine total decimal digits bound every intermediate product and sum to int.
fn live_integer_expr(expr string) bool {
	mut digits := 0
	mut operand := true
	mut i := 0
	for i < expr.len {
		c := expr[i]
		if c in [` `, `\t`] {
			i++
			continue
		}
		if operand {
			start := i
			for i < expr.len && expr[i].is_digit() { i++ }
			if i == start || (i - start > 1 && c == `0`) { return false }
			digits += i - start
			if digits > 9 { return false }
		} else {
			if c !in [`+`, `-`, `*`] { return false }
			i++
		}
		operand = !operand
	}
	return !operand
}

struct LiveEdit {
	decl         int
	rhs          int = -1
	expr         string
	return_block int = -1
}

fn live_local(a &flat.FlatAst, parent int, at int, name string, insert_return bool) ?LiveEdit {
	node := a.nodes[parent]
	for i in 0 .. node.children_count {
		id := int(a.child(&node, i))
		child := a.nodes[id]
		if child.kind == .decl_assign && child.children_count == 2
			&& a.child_node(&child, 0).value_text() == name {
			rhs := int(a.child(&child, 1))
			mut first := a.nodes[rhs]
			for first.kind == .infix {
				first = a.nodes[int(a.child(&first, 0))]
			}
			if first.kind == .int_literal && first.pos.offset == at {
				if insert_return && (node.kind != .block || i + 1 != node.children_count) {
					return none
				}
				return LiveEdit{ rhs: rhs, return_block: if insert_return { parent } else { -1 } }
			}
		}
		if child.kind in [.block, .if_expr, .expr_stmt] {
			if found := live_local(a, id, at, name, insert_return) { return found }
		}
	}
	return none
}

// Transform rebuilds branch blocks without spans. Match the enclosing if
// and require a bare return or an empty body in the checked tree.
fn live_return_block(a &flat.FlatAst, parent int, close int, active bool, at int) ?int {
	node := a.nodes[parent]
	if node.kind == .if_expr && node.children_count == 2 && node.pos.end == close + 1
		&& node.pos.offset < at {
		id := int(a.child(&node, 1))
		block := a.nodes[id]
		if block.kind != .block { return none }
		if !active && block.children_count == 0 { return id }
		if active && block.children_count == 1 {
			ret := a.child_node(&block, 0)
			if ret.kind == .return_stmt && ret.children_count == 0 && ret.pos.offset == at {
				return id
			}
		}
		return none
	}
	for i in 0 .. node.children_count {
		id := int(a.child(&node, i))
		if a.nodes[id].kind in [.block, .if_expr, .expr_stmt] {
			if found := live_return_block(a, id, close, active, at) { return found }
		}
	}
	return none
}

fn live_return_edit(a &flat.FlatAst, declarations []int, before string, after string, start int) ?LiveEdit {
	old := before[start..].all_before('\n')
	next := after[start..].all_before('\n')
	active := old.trim_space() == 'return'
	if !active && next.trim_space() != 'return' { return none }
	other := if active { next } else { old }
	if other.trim_space() in ['//return', '// return', ''] {
		if before[start + old.len..] != after[start + next.len..] { return none }
	} else if active {
		if before[start + old.len..] != '\n' + after[start..] { return none }
	} else if after[start + next.len..] != '\n' + before[start..] {
		return none
	}
	at := start + old.len - old.trim_left(' \t').len
	close := start + before[start..].index('}')?
	if before[start..close].trim_space() !in ['return', '//return', '// return', ''] { return none }
	for decl in declarations {
		if a.nodes[decl].pos.offset > start { continue }
		if block := live_return_block(a, decl, close, active, at) {
			return LiveEdit{ decl: decl, return_block: block }
		}
	}
	return none
}

fn arm64_live_edit(a &flat.FlatAst, declarations []int, before string, after string) ?LiveEdit {
	mut start := 0
	for start < before.len && start < after.len && before[start] == after[start] { start++ }
	for start > 0 && before[start - 1] != `\n` { start-- }
	if edit := live_return_edit(a, declarations, before, after, start) { return edit }
	if before[start..].trim_left(' \t').starts_with('//return') && start > 0 {
		start--
		for start > 0 && before[start - 1] != `\n` { start-- }
	}
	old := before[start..].all_before('\n')
	new_line := after[start..].all_before('\n')
	lhs, original := old.split_once(':=')?
	prefix := lhs + ':='
	if !new_line.starts_with(prefix) || !live_integer_expr(original) { return none }
	expr := new_line[prefix.len..].trim(' \t')
	if !live_integer_expr(expr) { return none }
	tail := before[start + old.len..]
	rest := after[start + new_line.len..]
	insert_return := tail != rest
	if insert_return {
		line := tail.all_after('\n').all_before('\n')
		if line.trim_space() != '//return' || tail.len < 10 || tail.all_after('\n').all_after('\n').all_before('\n').trim_space() != '}' {
			return none
		}
		offset := 1 + line.index('//')?
		if rest != tail[..offset] + tail[offset + 2..] { return none }
	}
	at := start + old.len - original.trim_left(' \t').len
	for decl in declarations {
		if a.nodes[decl].pos.offset > start { continue }
		if local := live_local(a, decl, at, lhs.trim_space().trim_string_left('mut '), insert_return) {
			return LiveEdit{ ...local, decl: decl, expr: expr }
		}
	}
	return none
}
