// Dependency melting: emit a residual V source that keeps only the
// declarations reachable from the requested roots and the imports that the
// residual text still mentions.
module main

import flag
import os
import v.astjson
import v.flat
import v.token

// DropRange is an inclusive range of 1-based source lines to remove.
struct DropRange {
	start       int
	end         int
	import_path string
}

// ChopReport describes what one chop removed.
struct ChopReport {
mut:
	kept_roots      []string
	dropped_fns     []string
	dropped_imports []string
	kept_imports    []string
	residual_path   string
}

// cmd_chop is the `v agent_ir chop` entry point.
fn cmd_chop(args []string) {
	mut fp := flag.new_flag_parser(args)
	fp.application('v agent_ir chop')
	fp.description('Emit a residual V file with unreachable functions and unused imports removed.')
	fp.usage_example('v agent_ir chop --target-fn=handle --out=residual.v examples/http_server.v')
	target_fn := fp.string('target-fn', 0, '', 'function to root the residual program at')
	out_path := fp.string('out', 0, '', 'write the residual source here instead of stdout')
	keep_main := fp.bool('keep-main', 0, true, 'also keep everything reachable from main')
	do_check := fp.bool('check', 0, true, 'run the compiler checker on the residual program')
	do_verify := fp.bool('verify', 0, false, 'run both programs locally without isolation (requires --out)')
	cases_path := fp.string('cases', 0, '', 'JSON cases for the differential test')
	fp.limit_free_args_to_at_least(1) or {
		eprintln('chop: missing input file')
		exit(2)
	}
	if target_fn == '' {
		eprintln('chop: --target-fn is required')
		exit(2)
	}
	path := fp.remaining_parameters()[0]
	validate_output_path(out_path, [path, cases_path], do_verify) or {
		eprintln('chop: ${err.msg()}')
		exit(2)
	}
	ir := build_agent_ir(path, target_fn, do_check) or {
		eprintln('chop: ${err.msg()}')
		exit(2)
	}
	content := os.read_file(path) or {
		eprintln('chop: cannot read `${path}`: ${err.msg()}')
		exit(1)
	}
	lines := content.split_into_lines()
	a := astjson.parse(path)
	mut roots := [ir.target.fn]
	if keep_main {
		main_id := '${ir.source.module}.main'
		mut has_main_fn := false
		for node in ir.nodes {
			if node.id == main_id {
				has_main_fn = true
				break
			}
		}
		if has_main_fn {
			roots << main_id
		}
	}
	reached := reachable_from(ir, roots)
	residual, drops := chop_residual(a, ir, reached, lines, content)
	if out_path == '' {
		println(residual)
	} else {
		os.write_file(out_path, residual) or {
			eprintln('chop: cannot write `${out_path}`: ${err.msg()}')
			exit(1)
		}
	}
	mut report := ChopReport{
		kept_roots:    roots
		residual_path: out_path
	}
	for node in ir.nodes {
		if node.kind != 'fn' {
			continue
		}
		if node.id !in reached {
			report.dropped_fns << node.id
		}
	}
	for drop in drops {
		if drop.import_path != '' {
			report.dropped_imports << drop.import_path
		}
	}
	for imp in ir.imports {
		if imp.path !in report.dropped_imports {
			report.kept_imports << imp.path
		}
	}
	report.dropped_fns.sort()
	report.dropped_imports.sort()
	report.kept_imports.sort()
	if out_path != '' {
		eprintln('chop: ${report.dropped_fns.len} function(s) and ${report.dropped_imports.len} import(s) removed')
	}
	if do_check && out_path != '' {
		vexe := os.getenv_opt('VEXE') or { @VEXE }
		check := os.exec([vexe, '-check', out_path])
		if check.exit_code != 0 {
			eprintln(check.output)
			eprintln('chop: the residual program does not type check')
			exit(4)
		}
	}
	if do_verify {
		cases := if cases_path != '' {
			load_cases(cases_path) or {
				eprintln('chop: cannot load cases: ${err.msg()}')
				exit(2)
			}
		} else {
			default_cases()
		}
		verification := verify_programs(path, out_path, cases) or {
			eprintln('chop: verification error: ${err.msg()}')
			exit(1)
		}
		eprintln('chop: ${verification.passed} passed, ${verification.failed} failed')
		if verification.failed > 0 {
			exit(4)
		}
	}
}

// reachable_from walks the IR call graph from `roots`.
fn reachable_from(ir AgentIr, roots []string) map[string]bool {
	mut reached := map[string]bool{}
	mut queue := roots.clone()
	for node in ir.nodes {
		if node.kind in ['const', 'struct'] {
			queue << node.id
		}
	}
	mut head := 0
	for head < queue.len {
		current := queue[head]
		head++
		if current in reached {
			continue
		}
		reached[current] = true
		for edge in ir.edges {
			if edge.caller == current && edge.callee !in reached {
				queue << edge.callee
			}
		}
	}
	return reached
}

// chop_ranges computes the line ranges of functions outside the reached set,
// including their doc comments and attributes.
fn chop_ranges(a &flat.FlatAst, ir AgentIr, reached map[string]bool, lines []string) []DropRange {
	mut drops := []DropRange{}
	for raw_id in a.file_node_ids {
		root := flat.NodeId(raw_id)
		if a.node(root).children_count == 0 {
			continue
		}
		for child in a.children_of(a.node(root)) {
			node := a.node(child)
			if node.kind != .fn_decl {
				continue
			}
			id := '${ir.source.module}.${node.value_text()}'
			start := pos_line(a, node.pos)
			if start <= 0 || id in reached {
				continue
			}
			mut first := start
			for first > 1 {
				previous := lines[first - 2].trim_space()
				if previous.starts_with('@[') {
					// Keep a preceding declaration that shares its attribute's line.
					tail := previous.all_after_last(']').trim_space()
					if tail != '' && !tail.starts_with('//') {
						break
					}
				} else if !previous.starts_with('//') {
					break
				}
				first--
			}
			// The formatter parser records the offset just past the closing brace,
			// even when the last statement ends in a nested block.
			mut last := 0
			if end := a.formatter_node_ends[int(child)] {
				last = pos_line(a, token.new_pos(node.pos.id, end - 1))
			}
			if last < start {
				_, last = fn_source_range(a, child, lines)
			}
			drops << DropRange{
				start: first
				end:   last
			}
		}
	}
	return drops
}

// subtree_last_line returns the largest source line of a subtree.
fn subtree_last_line(a &flat.FlatAst, id flat.NodeId) int {
	mut last := pos_line(a, a.node(id).pos)
	for child in a.children_of(a.node(id)) {
		child_last := subtree_last_line(a, child)
		if child_last > last {
			last = child_last
		}
	}
	return last
}

// chop_source removes the dropped line ranges.
fn chop_source(lines []string, drops []DropRange) string {
	mut out := []string{}
	for i, line in lines {
		line_nr := i + 1
		mut drop := false
		for d in drops {
			if line_nr >= d.start && line_nr <= d.end {
				drop = true
				break
			}
		}
		if !drop {
			out << line
		}
	}
	return out.join('\n') + '\n'
}

// chop_residual removes unreachable functions first, then the import lines the
// remaining text no longer mentions.
fn chop_residual(a &flat.FlatAst, ir AgentIr, reached map[string]bool, lines []string, content string) (string, []DropRange) {
	fn_drops := chop_ranges(a, ir, reached, lines)
	first := chop_source(lines, fn_drops)
	import_drops := import_drop_ranges(ir, first, lines, content)
	mut all := fn_drops.clone()
	all << import_drops
	return chop_source(lines, all), all
}

// import_drop_ranges finds single-line imports the residual text no longer
// mentions. Aliased, selective and grouped imports are kept.
fn import_drop_ranges(ir AgentIr, residual string, lines []string, content string) []DropRange {
	mut drops := []DropRange{}
	for imp in ir.imports {
		short := imp.path.all_after_last('.')
		if residual.contains(short + '.') || content.contains('import ${imp.path} as ') {
			continue
		}
		for i, line in lines {
			// Only bare imports require a qualified reference in the residual text.
			if line.all_before('//').trim_space() == 'import ${imp.path}' {
				drops << DropRange{
					start:       i + 1
					end:         i + 1
					import_path: imp.path
				}
				break
			}
		}
	}
	return drops
}
