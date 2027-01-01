// vcontract_audit.v is a read-only AST audit of public API contracts in V sources.
//
// It classifies public functions by `@[unsafe]` and `@[nosuspend]` annotations,
// blocking constructs reachable in their bodies, and the presence of a bounded
// `try_`/`timed_`/`_timeout` sibling. It parses files with v.parser/v.flat and
// never writes to the scanned tree.
module main

import flag
import json2
import os
import strings
import v.flat
import v.parser
import v.pref

const violation_unbounded_blocking = 'unbounded_blocking'
const violation_invalid_nosuspend = 'invalid_nosuspend'
const bounded_prefixes = ['try_', 'timed_']
const bounded_suffixes = ['_timeout', '_timed']

// Known blocking V entry points from doc/nosuspend.md and the checker.
const known_blocking_calls = [
	'time.sleep',
	'os.wait',
	'os.Process.wait',
	'sync.channel_select',
	'sync.WaitGroup.wait',
	'sync.Barrier.wait',
	'sync.Cond.wait',
	'sync.Latch.wait',
	'sync.Phaser.arrive_and_wait',
	'sync.Semaphore.wait',
	'sync.Semaphore.timed_wait',
	'sync.WaitGroup.go',
]

// C primitives that can wait on scheduling, locks, or IO without a timeout.
const c_blocking_calls = [
	'sleep',
	'usleep',
	'nanosleep',
	'wait',
	'waitpid',
	'read',
	'write',
	'pread',
	'pwrite',
	'recv',
	'send',
	'recvfrom',
	'sendto',
	'accept',
	'accept4',
	'connect',
	'poll',
	'select',
	'pselect',
	'epoll_wait',
	'kevent',
	'pthread_join',
	'pthread_mutex_lock',
	'pthread_rwlock_rdlock',
	'pthread_rwlock_wrlock',
	'pthread_cond_wait',
	'pthread_cond_timedwait',
	'sem_wait',
	'sem_timedwait',
	'flock',
	'lockf',
	'pause',
	'sigsuspend',
]

// sync_method_names are blocking method names on synchronization primitives.
const sync_method_names = ['lock', 'rlock', 'read_lock', 'write_lock', 'wait', 'timed_wait',
	'arrive_and_wait']

// sync_type_words identify receivers of known blocking synchronization methods.
const sync_type_words = ['mutex', 'rwmutex', 'waitgroup', 'barrier', 'cond', 'latch', 'phaser',
	'semaphore', 'channel', 'chan']

// Contract is the classified contract of one public function.
struct Contract {
	path         string
	line         int
	module_name  string
	name         string
	is_unsafe    bool
	is_nosuspend bool
	blocking     []string
mut:
	bounded_sibling string
	violations      []string
}

// Report holds the audit outcome for a set of paths.
struct Report {
mut:
	paths         []string
	files         int
	functions     int
	unsafe_fns    int
	nosuspend_fns int
	blocking_fns  int
	bounded_fns   int
	violations    int
	contracts     []Contract
}

// WalkState carries the lexical facts collected while walking one function body.
struct WalkState {
mut:
	bindings      map[string]string
	local_fns     map[string]flat.NodeId
	visited_nodes map[int]bool
	visited_calls map[string]bool
	blocking      []string
}

// add records a blocking construct once per function.
fn (mut s WalkState) add(reason string) {
	if reason !in s.blocking {
		s.blocking << reason
	}
}

// tool_args drops the executable name and the optional v subcommand word.
fn tool_args() []string {
	args := os.args
	if args.len >= 2 && args[1] == 'contract-audit' {
		return args[2..]
	}
	return args[1..]
}

// collect_files appends V source files under path to files.
fn collect_files(path string, mut files []string) ! {
	if os.is_link(path) {
		return
	}
	if os.is_dir(path) {
		for entry in os.ls(path)! {
			if entry.starts_with('.') {
				continue
			}
			collect_files(os.join_path_single(path, entry), mut files)!
		}
		return
	}
	if os.is_file(path) {
		if os.file_ext(path) == '.v' && !path.ends_with('_test.v') {
			files << path
		}
		return
	}
	return error('not a file or directory: `${path}`')
}

// has_attr reports whether raw attribute strings include name (ignoring arguments).
fn has_attr(attrs []string, name string) bool {
	for raw in attrs {
		if raw.all_before(':').trim_space() == name {
			return true
		}
	}
	return false
}

// receiver_type_name extracts the type name spelled by a method receiver node.
fn receiver_type_name(typ u32) string {
	if typ == 0 {
		return ''
	}
	mut raw := flat.source_type_name(typ).trim_left('&')
	if idx := raw.index('[') {
		raw = raw[..idx]
	}
	return raw
}

// qualified_name returns `module.Type.method` for methods and `module.fn` otherwise.
fn qualified_name(module_name string, fn_node &flat.Node, a &flat.FlatAst) string {
	name := fn_node.value.replace(flat.static_type_method_name_marker, '.')
	// Method declarations already carry their receiver type in `value`.
	if name.contains('.') {
		return '${module_name}.${name}'
	}
	if fn_node.children_count > 0 {
		first := a.child_node(fn_node, 0)
		if first.kind == .param && first.op == .dot {
			receiver := receiver_type_name(first.typ)
			if receiver.len > 0 {
				return '${module_name}.${receiver}.${name}'
			}
		}
	}
	return '${module_name}.${name}'
}

// body_start returns the child index of the first statement in a function body.
fn body_start(a &flat.FlatAst, node &flat.Node) int {
	mut i := 0
	for i < int(node.children_count) {
		if a.child_node(node, i).kind != .param {
			break
		}
		i++
	}
	return i
}

// callee_display reconstructs a dotted callee name from a flat call target node.
fn callee_display(a &flat.FlatAst, callee &flat.Node) string {
	return match callee.kind {
		.ident { callee.value }
		.selector {
			if callee.children_count > 0 {
				'${callee_display(a, a.child_node(callee, 0))}.${callee.value}'
			} else {
				callee.value
			}
		}
		else { callee.value }
	}
}

// expr_type_spelling returns the type spelling attached to an expression node.
fn expr_type_spelling(a &flat.FlatAst, node &flat.Node) string {
	if node.typ != 0 {
		spelling := flat.source_type_name(node.typ)
		if spelling.len > 0 && spelling != 'unknown' {
			return spelling
		}
	}
	return match node.kind {
		.ident, .selector { callee_display(a, node) }
		else { '' }
	}
}

// (mut s WalkState) track_bindings records visible local variable type spellings.
fn (mut s WalkState) track_bindings(a &flat.FlatAst, node &flat.Node) {
	for i in 0 .. int(node.children_count) - 1 {
		lhs := a.child_node(node, i)
		if lhs.kind != .ident || lhs.value == '' || lhs.value == '_' {
			continue
		}
		typ := expr_type_spelling(a, a.child_node(node, i + 1))
		if typ.len > 0 {
			s.bindings[lhs.value] = typ
		}
	}
}

// (s &WalkState) is_channel_expr reports whether an expression is a known channel.
fn (s &WalkState) is_channel_expr(a &flat.FlatAst, node &flat.Node) bool {
	if node.kind == .range {
		return false
	}
	spelling := expr_type_spelling(a, node).trim_left('&').to_lower()
	if is_chan_spelling(spelling) {
		return true
	}
	if node.kind == .ident {
		return is_chan_spelling(s.bindings[node.value].trim_left('&').to_lower())
	}
	return false
}

fn is_chan_spelling(spelling string) bool {
	return spelling.starts_with('chan') && !spelling.starts_with('channel')
}

fn contains_word(text string, words []string) bool {
	lower := text.to_lower()
	for word in words {
		if lower.contains(word) {
			return true
		}
	}
	return false
}

fn is_blocking_call(name string, receiver_type string) bool {
	clean := name.all_before('[')
	if clean in known_blocking_calls {
		return true
	}
	if clean.starts_with('C.') {
		return clean.all_after('C.') in c_blocking_calls
	}
	base := clean.all_after_last('.')
	if base in sync_method_names {
		return clean.starts_with('sync.')
			|| contains_word('${receiver_type} ${clean}', sync_type_words)
	}
	if base == 'sleep' && (clean.starts_with('time.') || receiver_type == 'time') {
		return true
	}
	if clean == 'os.read' || clean == 'os.write' || clean == 'os.stdin_read' {
		return true
	}
	return false
}

// (mut s WalkState) check_call inspects one call and follows same-file callees.
fn (mut s WalkState) check_call(a &flat.FlatAst, node &flat.Node) {
	if node.children_count == 0 {
		return
	}
	callee := a.child_node(node, 0)
	name := callee_display(a, callee)
	mut receiver_type := ''
	if callee.kind == .selector && callee.children_count > 0 {
		base := a.child_node(callee, 0)
		receiver_type = expr_type_spelling(a, base)
		if base.kind == .ident {
			bound := s.bindings[base.value]
			if bound.len > 0 {
				receiver_type = bound
			}
		}
	}
	if is_blocking_call(name, receiver_type) {
		s.add(name)
	}
	if callee.kind == .ident {
		target := s.local_fns[callee.value]
		if !s.visited_calls[callee.value] {
			s.visited_calls[callee.value] = true
			walk_body(a, target, mut s)
		}
	}
}

// walk_node walks all nodes reachable in one function body.
fn walk_node(a &flat.FlatAst, id flat.NodeId, mut s WalkState) {
	if int(id) < 0 || int(id) >= a.nodes.len || s.visited_nodes[int(id)] {
		return
	}
	s.visited_nodes[int(id)] = true
	node := a.node(id)
	match node.kind {
		.spawn_expr { s.add('spawn') }
		.select_stmt { s.add('select') }
		.lock_expr { s.add('lock') }
		.prefix {
			if node.op == .arrow {
				s.add('channel receive')
			}
		}
		.infix {
			if node.op == .arrow {
				s.add('channel send')
			}
		}
		.for_in_stmt {
			if node.children_count >= 3 && node.value != '4'
				&& s.is_channel_expr(a, a.child_node(node, 2)) {
				s.add('channel iteration')
			}
		}
		.call { s.check_call(a, node) }
		.decl_assign { s.track_bindings(a, node) }
		else {}
	}
	for child_id in a.children_of(node) {
		walk_node(a, child_id, mut s)
	}
}

// walk_body walks the statements of a function declaration node.
fn walk_body(a &flat.FlatAst, fn_id flat.NodeId, mut s WalkState) {
	fn_node := a.node(fn_id)
	if fn_node.kind != .fn_decl {
		return
	}
	// Seed parameter and receiver names so `m.lock()` can be recognized.
	for i in 0 .. body_start(a, fn_node) {
		param := a.child_node(fn_node, i)
		if param.kind == .param && param.value != '' {
			typ := expr_type_spelling(a, param)
			if typ.len > 0 {
				s.bindings[param.value] = typ
			}
		}
	}
	for i in body_start(a, fn_node) .. int(fn_node.children_count) {
		walk_node(a, a.child(fn_node, i), mut s)
	}
}

// scan_file classifies every public function in one parsed V file.
fn scan_file(path string, mut contracts []Contract) ! {
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	mut attrs := map[int][]string{}
	mut module_name := ''
	mut local_fns := map[string]flat.NodeId{}
	for idx, node in a.nodes {
		match node.kind {
			.directive {
				if node.value.starts_with('@attributes:') {
					target := node.value['@attributes:'.len..].int()
					if target >= 0 && target < a.nodes.len {
						attrs[target] = node.generic_params()
					}
				}
			}
			.module_decl { module_name = node.value }
			.fn_decl { local_fns[node.value] = flat.NodeId(idx) }
			else {}
		}
	}
	for idx, node in a.nodes {
		if node.kind != .fn_decl || node.op != .arrow {
			continue
		}
		fn_attrs := attrs[idx] or { []string{} }
		mut state := &WalkState{
			bindings:      map[string]string{}
			local_fns:     local_fns
			visited_nodes: map[int]bool{}
			visited_calls: map[string]bool{}
		}
		walk_body(a, flat.NodeId(idx), mut state)
		mut line := 0
		if pos := a.source_position(node.pos) {
			line = pos.line
		}
		contracts << Contract{
			path:         path
			line:         line
			module_name:  module_name
			name:         qualified_name(module_name, node, a)
			is_unsafe:    has_attr(fn_attrs, 'unsafe')
			is_nosuspend: has_attr(fn_attrs, 'nosuspend')
			blocking:     state.blocking.clone()
		}
	}
}

// bounded_sibling_candidates returns the bounded sibling names for a function.
fn bounded_sibling_candidates(name string) []string {
	idx := strings.last_index_any(name, '.')
	if idx < 0 {
		return []string{}
	}
	prefix := name[..idx + 1]
	base := name[idx + 1..]
	mut out := []string{}
	for pre in bounded_prefixes {
		out << '${prefix}${pre}${base}'
	}
	for suffix in bounded_suffixes {
		out << '${prefix}${base}${suffix}'
	}
	return out
}

// build_report audits the given paths and applies the API contract policy.
fn build_report(paths []string) !Report {
	mut files := []string{}
	for path in paths {
		collect_files(path, mut files)!
	}
	files.sort()
	mut contracts := []Contract{}
	for path in files {
		scan_file(path, mut contracts)!
	}
	mut public_names := map[string]bool{}
	for contract in contracts {
		public_names[contract.name] = true
	}
	mut report := Report{
		paths:     paths
		files:     files.len
		functions: contracts.len
	}
	for mut contract in contracts {
		if contract.is_unsafe {
			report.unsafe_fns++
		}
		if contract.is_nosuspend {
			report.nosuspend_fns++
		}
		if contract.blocking.len > 0 {
			report.blocking_fns++
		}
		for candidate in bounded_sibling_candidates(contract.name) {
			if public_names[candidate] {
				contract.bounded_sibling = candidate
				break
			}
		}
		if contract.bounded_sibling.len > 0 {
			report.bounded_fns++
		}
		if contract.is_nosuspend && contract.blocking.len > 0 {
			contract.violations << violation_invalid_nosuspend
		} else if contract.blocking.len > 0 && contract.bounded_sibling.len == 0 {
			contract.violations << violation_unbounded_blocking
		}
		report.violations += contract.violations.len
		report.contracts << contract
	}
	return report
}

// print_text prints a concise human-readable report.
fn print_text(report Report) {
	println('vcontract_audit: ${report.files} files, ${report.functions} public functions, ${report.violations} violation(s)')
	println('  @[unsafe]: ${report.unsafe_fns}  @[nosuspend]: ${report.nosuspend_fns}  blocking: ${report.blocking_fns}  bounded: ${report.bounded_fns}')
	for contract in report.contracts {
		if contract.violations.len == 0 {
			continue
		}
		println('${contract.path}:${contract.line}: ${contract.name}: ${contract.violations.join(', ')} [${contract.blocking.join(', ')}]')
	}
}

// print_markdown prints the full classification as a Markdown table.
fn print_markdown(report Report) {
	println('# API contract audit')
	println('')
	println('Files: ${report.files} | Public functions: ${report.functions} | Violations: ${report.violations}')
	println('')
	println('| Function | Line | unsafe | nosuspend | Blocking | Bounded sibling | Violations |')
	println('| --- | --- | --- | --- | --- | --- | --- |')
	for contract in report.contracts {
		unsafe_mark := if contract.is_unsafe { 'yes' } else { '' }
		nosuspend_mark := if contract.is_nosuspend { 'yes' } else { '' }
		println('| `${contract.name}` | ${contract.path}:${contract.line} | ${unsafe_mark} | ${nosuspend_mark} | ${contract.blocking.join(', ')} | ${contract.bounded_sibling} | ${contract.violations.join(', ')} |')
	}
}

fn main() {
	mut fp := flag.new_flag_parser(tool_args())
	fp.application('v contract-audit')
	fp.version('0.0.1')
	fp.description('Audit public V API contracts: unsafe and nosuspend annotations,
blocking constructs, and bounded sibling entry points. Read-only.')
	fp.arguments_description('[PATH]...')
	show_help := fp.bool('help', `h`, false, 'Show this help.')
	as_json := fp.bool('json', `j`, false, 'Print the report as JSON.')
	as_markdown := fp.bool('markdown', `m`, false, 'Print the report as Markdown.')
	check := fp.bool('check', `c`, false, 'Exit with code 1 when policy violations are found.')
	paths := fp.finalize() or {
		eprintln('v contract-audit: ${err.msg()}')
		exit(1)
	}
	if show_help {
		println(fp.usage())
		return
	}
	scan_paths := if paths.len == 0 { ['vlib'] } else { paths }
	report := build_report(scan_paths) or {
		eprintln('v contract-audit: ${err.msg()}')
		exit(1)
	}
	if as_json {
		println(json2.encode(report, prettify: true, escape_unicode: true))
	} else if as_markdown {
		print_markdown(report)
	} else {
		print_text(report)
	}
	if check && report.violations > 0 {
		exit(1)
	}
}
