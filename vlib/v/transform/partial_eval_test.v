module transform

import os
import v.astjson
import v.flat
import v.parser
import v.pref

const fixture_source = 'module main

const debug = false
const limit = 10

fn default_limit() int {
	return limit
}

fn classify(n int) string {
	if n > limit {
		return "big"
	} else {
		return "small"
	}
}

fn handle() int {
	return default_limit()
}

fn pick() int {
	x := if debug { 1 } else { 2 }
	return x
}

fn main() {
	if debug {
		println("debug")
	}
	println(classify(20))
	println(handle())
	println(pick())
}
'

// parse_fixture writes the fixture to a temporary file and parses it with the
// same parser path the compiler uses.
fn parse_fixture() flat.FlatAst {
	return parse_source(fixture_source)
}

// parse_source parses `source` as a single file.
fn parse_source(source string) flat.FlatAst {
	path := os.join_path(os.vtmp_dir(), 'partial_eval_fixture_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	ptr := astjson.parse(path)
	return *ptr
}

// all_string_literals collects the raw text of every reachable string literal.
fn all_string_literals(a &flat.FlatAst) []string {
	mut out := []string{}
	for raw_id in a.file_node_ids {
		collect_strings(a, flat.NodeId(raw_id), mut out)
	}
	return out
}

fn collect_strings(a &flat.FlatAst, id flat.NodeId, mut out []string) {
	node := a.node(id)
	if node.kind == .string_literal {
		out << node.value_text()
	}
	for child in a.children_of(node) {
		collect_strings(a, child, mut out)
	}
}

// count_if_exprs counts reachable if expressions.
fn count_if_exprs(a &flat.FlatAst) int {
	mut count := 0
	for raw_id in a.file_node_ids {
		count += count_ifs(a, flat.NodeId(raw_id))
	}
	return count
}

fn count_ifs(a &flat.FlatAst, id flat.NodeId) int {
	node := a.node(id)
	mut count := if node.kind == .if_expr { 1 } else { 0 }
	for child in a.children_of(node) {
		count += count_ifs(a, child)
	}
	return count
}

// fn_return_value renders the first return expression of the named function.
fn fn_return_value(a &flat.FlatAst, name string) string {
	for raw_id in a.file_node_ids {
		if found := find_return(a, flat.NodeId(raw_id), name) {
			return found
		}
	}
	return ''
}

fn find_return(a &flat.FlatAst, id flat.NodeId, name string) ?string {
	node := a.node(id)
	if node.kind == .fn_decl && node.value_text() == name {
		for child in a.children_of(node) {
			if a.node(child).kind == .return_stmt {
				kids := a.children_of(a.node(child))
				if kids.len == 1 {
					value := a.node(kids[0])
					return '${value.kind}:${value.value_text()}'
				}
			}
		}
	}
	for child in a.children_of(node) {
		if found := find_return(a, child, name) {
			return found
		}
	}
	return none
}

fn test_constants_are_collected() {
	a := parse_fixture()
	config := collect_partial_eval_config(a)
	assert config.consts['main.debug'].value == 'false'
	assert config.consts['main.limit'].value == '10'
	assert config.fn_consts['main.default_limit'].value == '10'
}

fn test_prunes_dead_statement_branch() {
	mut a := parse_fixture()
	config := collect_partial_eval_config(a)
	res := partial_eval(mut a, config)
	assert res.pruned_branches == 1
	literals := all_string_literals(a)
	assert 'debug' !in literals
	assert 'big' in literals
	assert 'small' in literals
}

fn test_keeps_expression_position_if() {
	mut a := parse_fixture()
	config := collect_partial_eval_config(a)
	partial_eval(mut a, config)
	// classify's dynamic if and pick's expression if remain; the statement
	// `if debug` in main was pruned.
	assert count_if_exprs(a) == 2
}

fn test_folds_interprocedural_constant() {
	mut a := parse_fixture()
	config := collect_partial_eval_config(a)
	res := partial_eval(mut a, config)
	assert res.folded_calls == 1
	assert fn_return_value(a, 'handle') == 'int_literal:10'
}

fn test_no_constants_means_no_changes() {
	mut a := parse_fixture()
	res := partial_eval(mut a, PartialEvalConfig{})
	assert res.folded_idents == 0
	assert res.folded_calls == 0
	assert res.folded_expressions == 0
	assert res.pruned_branches == 0
}

// fn_literal_texts collects `kind:value` of every literal inside the named function.
fn fn_literal_texts(a &flat.FlatAst, name string) []string {
	mut out := []string{}
	for raw_id in a.file_node_ids {
		find_fn_literals(a, flat.NodeId(raw_id), name, false, mut out)
	}
	return out
}

fn find_fn_literals(a &flat.FlatAst, id flat.NodeId, name string, inside bool, mut out []string) {
	node := a.node(id)
	now_inside := inside || (node.kind == .fn_decl && node.value_text() == name)
	if now_inside && node.kind in [.int_literal, .float_literal, .bool_literal, .string_literal] {
		out << '${node.kind}:${node.value_text()}'
	}
	for child in a.children_of(node) {
		find_fn_literals(a, child, name, now_inside, mut out)
	}
}

const shadow_source = 'module main

const n = 3

fn by_param(n int) int {
	return n + 1
}

fn by_local() int {
	n := 5
	return n
}

fn by_loop() int {
	mut s := 0
	for n in [1, 2] {
		s += n
	}
	return s
}

fn by_closure() int {
	f := fn (n int) int {
		return n
	}
	return f(7)
}

fn uses_const() int {
	return n + 1
}

fn main() {
	println(by_param(10))
}
'

fn test_locals_shadow_consts() {
	mut a := parse_source(shadow_source)
	config := collect_partial_eval_config(a)
	partial_eval(mut a, config)
	assert 'int_literal:4' !in fn_literal_texts(a, 'by_param')
	assert 'int_literal:3' !in fn_literal_texts(a, 'by_param')
	assert 'int_literal:3' !in fn_literal_texts(a, 'by_local')
	assert 'int_literal:3' !in fn_literal_texts(a, 'by_loop')
	assert 'int_literal:3' !in fn_literal_texts(a, 'by_closure')
	assert fn_return_value(a, 'uses_const') == 'int_literal:4'
}

const typed_returns_source = 'module main

fn ratio() f64 {
	return 1
}

fn small() u8 {
	return 1
}

fn half() f64 {
	return 0.5
}

fn opt() ?int {
	return 5
}

fn res() !int {
	return 5
}

fn gen[T]() int {
	return 1
}

fn plain() int {
	return 2
}

fn main() {
	x := ratio()
	println(x / 2)
	z := opt() or { 0 }
	println(z)
}
'

fn test_only_default_typed_returns_are_inlined() {
	mut a := parse_source(typed_returns_source)
	config := collect_partial_eval_config(a)
	assert 'main.ratio' !in config.fn_consts
	assert 'main.small' !in config.fn_consts
	assert 'main.opt' !in config.fn_consts
	assert 'main.res' !in config.fn_consts
	assert 'main.gen' !in config.fn_consts
	assert config.fn_consts['main.half'].value == '0.5'
	assert config.fn_consts['main.plain'].value == '2'
	res := partial_eval(mut a, config)
	assert res.folded_calls == 0
}

fn test_names_from_other_modules_are_not_used() {
	mut a := parse_source('module main

fn main() {
	println(val())
	println(limit)
}
')
	config := PartialEvalConfig{
		consts:    {
			'other.limit': ConstValue{
				kind:  .int_literal
				value: '1'
			}
		}
		fn_consts: {
			'other.val': ConstValue{
				kind:  .int_literal
				value: '2'
			}
		}
	}
	res := partial_eval(mut a, config)
	assert res.folded_idents == 0
	assert res.folded_calls == 0
	b := parse_source('module other

const limit = 4

fn val() int {
	return 9
}
')
	other := collect_partial_eval_config(b)
	assert other.consts['other.limit'].value == '4'
	assert other.fn_consts['other.val'].value == '9'
	assert 'main.val' !in other.fn_consts
}

fn int_value(text string) ConstValue {
	return ConstValue{
		kind:  .int_literal
		value: text
	}
}

fn test_wide_int_operands_are_not_folded() {
	big := int_value('4294967296')
	assert fold_binary(big, .mul, big) == none
	assert fold_binary(int_value('99999999999999999999'), .mul, int_value('1')) == none
	assert fold_binary(int_value('2'), .left_shift, int_value('63')) == none
	assert fold_binary(int_value('-2147483648'), .div, int_value('-1')) == none
	folded := fold_binary(int_value('0x10'), .plus, int_value('1_000')) or { panic('not folded') }
	assert folded.value == '1016'
}

fn test_raw_string_consts_are_not_collected() {
	a := parse_source("module main

const raw = r'a\\n'
const plain = 'b'

fn main() {
	println(raw + plain)
}
")
	config := collect_partial_eval_config(a)
	assert 'main.raw' !in config.consts
	assert config.consts['main.plain'].value == 'b'
}

const value_if_source = 'module main

const dbg = true

fn opt() ?int {
	return none
}

fn main() {
	mut v := 0
	x := opt() or {
		if dbg { 7 } else { 8 }
	}
	z := if x > 0 {
		if dbg { 10 } else { 20 }
	} else {
		30
	}
	{
		if dbg { v++ }
	}
	println(x + z + v)
}
'

// trailing_if_blocks counts if expressions that are the last child of a block
// whose parent is an or_expr or an if_expr, i.e. the value of that block.
fn trailing_if_blocks(a &flat.FlatAst, id flat.NodeId) int {
	node := a.node(id)
	mut count := 0
	if node.kind == .block {
		kids := a.children_of(node)
		parent := a.parent(id)
		if kids.len > 0 && parent != flat.empty_node && a.node(parent).kind in [
			.or_expr,
			.if_expr,
		]
			&& a.node(kids[kids.len - 1]).kind == .if_expr {
			count++
		}
	}
	for child in a.children_of(node) {
		count += trailing_if_blocks(a, child)
	}
	return count
}

fn test_value_if_in_block_is_not_pruned() {
	mut a := parse_source(value_if_source)
	config := collect_partial_eval_config(a)
	res := partial_eval(mut a, config)
	// Only the `if dbg { v++ }` statement in the plain block is pruned; the
	// value of the `or { }` block and of the outer if branch stay if_exprs.
	assert res.pruned_branches == 1
	mut found := 0
	for raw_id in a.file_node_ids {
		found += trailing_if_blocks(a, flat.NodeId(raw_id))
	}
	assert found == 2
	assert count_if_exprs(a) == 3
}

const script_shadow_source = 'const n = 3
n := 5
println(n)
'

fn test_script_locals_shadow_consts() {
	mut a := parse_source(script_shadow_source)
	config := collect_partial_eval_config(a)
	assert config.consts['main.n'].value == '3'
	res := partial_eval(mut a, config)
	assert res.folded_idents == 0
	mut idents := []string{}
	for raw_id in a.file_node_ids {
		collect_ident_names(a, flat.NodeId(raw_id), mut idents)
	}
	assert idents.filter(it == 'n').len == 2
}

fn collect_ident_names(a &flat.FlatAst, id flat.NodeId, mut out []string) {
	node := a.node(id)
	if node.kind == .ident {
		out << node.value_text()
	}
	for child in a.children_of(node) {
		collect_ident_names(a, child, mut out)
	}
}

const select_shadow_source = 'module main

const n = 3

fn q() int {
	ch := chan int{cap: 1}
	ch <- 4
	select {
		n := <-ch {
			return n
		}
	}
	return 0
}

fn main() {
	println(q())
}
'

fn test_select_receive_variable_shadows_const() {
	mut a := parse_source(select_shadow_source)
	config := collect_partial_eval_config(a)
	assert config.consts['main.n'].value == '3'
	res := partial_eval(mut a, config)
	assert res.folded_idents == 0
	mut idents := []string{}
	for raw_id in a.file_node_ids {
		collect_ident_names(a, flat.NodeId(raw_id), mut idents)
	}
	assert idents.filter(it == 'n').len == 2
}

const script_select_shadow_source = 'const n = 3
ch := chan int{cap: 1}
ch <- 4
select {
	n := <-ch {
		println(n)
	}
}
'

fn test_script_select_receive_variable_shadows_const() {
	mut a := parse_source(script_select_shadow_source)
	config := collect_partial_eval_config(a)
	res := partial_eval(mut a, config)
	assert res.folded_idents == 0
	mut idents := []string{}
	for raw_id in a.file_node_ids {
		collect_ident_names(a, flat.NodeId(raw_id), mut idents)
	}
	assert idents.filter(it == 'n').len == 2
}

const spawn_source = 'module main

const n = 2

fn val() int {
	return 3
}

fn twice(x int) int {
	return x * 2
}

fn main() {
	t := spawn val()
	println(t.wait())
	u := go twice(n)
	println(u.wait())
}
'

// find_kind_children returns the child kinds of every node of `kind`.
fn find_kind_children(a &flat.FlatAst, id flat.NodeId, kind flat.NodeKind, mut out [][]flat.NodeKind) {
	node := a.node(id)
	if node.kind == kind {
		out << a.children_of(node).map(a.node(it).kind)
	}
	for child in a.children_of(node) {
		find_kind_children(a, child, kind, mut out)
	}
}

fn test_spawn_call_is_not_folded() {
	mut a := parse_source(spawn_source)
	config := collect_partial_eval_config(a)
	assert config.fn_consts['main.val'].value == '3'
	res := partial_eval(mut a, config)
	assert res.folded_calls == 0
	mut spawns := [][]flat.NodeKind{}
	mut calls := [][]flat.NodeKind{}
	for raw_id in a.file_node_ids {
		find_kind_children(a, flat.NodeId(raw_id), .spawn_expr, mut spawns)
		find_kind_children(a, flat.NodeId(raw_id), .call, mut calls)
	}
	assert spawns.len == 2
	for kids in spawns {
		assert kids == [flat.NodeKind.call]
	}
	// The argument of `go twice(n)` is still substituted.
	assert res.folded_idents == 1
	assert calls.any(it == [flat.NodeKind.ident, .int_literal])
}

const call_stmt_source = 'module main

const n = 2

fn val() int {
	return 3
}

fn twice(x int) int {
	return x * 2
}

fn main() {
	val()
	defer {
		val()
	}
	twice(n)
	x := val()
	println(x)
}
'

fn test_call_statement_is_not_folded() {
	mut a := parse_source(call_stmt_source)
	config := collect_partial_eval_config(a)
	assert config.fn_consts['main.val'].value == '3'
	res := partial_eval(mut a, config)
	// Only `x := val()` is folded; the bare `val()` statements stay calls.
	assert res.folded_calls == 1
	mut stmts := [][]flat.NodeKind{}
	mut calls := [][]flat.NodeKind{}
	mut decls := [][]flat.NodeKind{}
	for raw_id in a.file_node_ids {
		find_kind_children(a, flat.NodeId(raw_id), .expr_stmt, mut stmts)
		find_kind_children(a, flat.NodeId(raw_id), .call, mut calls)
		find_kind_children(a, flat.NodeId(raw_id), .decl_assign, mut decls)
	}
	assert stmts.filter(it == [flat.NodeKind.call]).len == 4
	assert !stmts.any(it == [flat.NodeKind.int_literal])
	// The argument of `twice(n)` is still substituted.
	assert res.folded_idents == 1
	assert calls.any(it == [flat.NodeKind.ident, .int_literal])
	assert decls.any(it == [flat.NodeKind.ident, .int_literal])
}

// parse_tree writes `files` (relative path => source) under a fresh directory
// and parses them into one AST.
fn parse_tree(name string, files map[string]string) flat.FlatAst {
	root := os.join_path(os.vtmp_dir(), 'partial_eval_${name}_${os.getpid()}')
	defer {
		os.rmdir_all(root) or {}
	}
	mut paths := []string{}
	for rel, source in files {
		path := os.join_path(root, rel)
		os.mkdir_all(os.dir(path)) or { panic(err) }
		os.write_file(path, source) or { panic(err) }
		paths << path
	}
	mut prefs := pref.new_preferences()
	prefs.enable_globals = true
	prefs.is_fmt = true
	mut p := parser.Parser.new(prefs)
	ptr := p.parse_files(paths)
	return *ptr
}

fn test_same_short_module_in_two_directories_is_not_substituted() {
	mut a := parse_tree('dup_mod', {
		'a/util/u.v': 'module util

const x = 1

pub fn d() int {
	return x
}

pub fn e() int {
	return x + 1
}
'
		'b/util/u.v': 'module util

const x = 2

pub fn f() int {
	return x
}
'
	})
	config := collect_partial_eval_config(a)
	assert 'util.x' !in config.consts
	assert 'util.d' !in config.fn_consts
	res := partial_eval(mut a, config)
	assert res.folded_idents == 0
	assert res.folded_calls == 0
	assert fn_return_value(a, 'd') == 'ident:x'
	assert fn_return_value(a, 'f') == 'ident:x'
	// A hand-made config is not applied to the ambiguous module either.
	res2 := partial_eval(mut a, PartialEvalConfig{
		consts: {
			'util.x': int_value('2')
		}
	})
	assert res2.folded_idents == 0
	// The same module split over files of one directory is still folded.
	mut b := parse_tree('one_mod', {
		'c/util/a.v': 'module util

const x = 5
'
		'c/util/b.v': 'module util

pub fn d() int {
	return x
}
'
	})
	one := collect_partial_eval_config(b)
	assert one.consts['util.x'].value == '5'
	assert partial_eval(mut b, one).folded_idents == 1
	assert fn_return_value(b, 'd') == 'int_literal:5'
}

const targeted_source = "module main

const limit = 10

fn classify(n int) string {
	if n > limit {
		return 'big'
	}
	return 'small'
}

fn other(n int) string {
	if n > limit {
		return 'other big'
	}
	return 'other small'
}
"

fn test_const_arg_bindings_prune_the_target() {
	mut a := parse_source(targeted_source)
	mut config := collect_partial_eval_config(a)
	configure_partial_eval(mut config, ['main.classify'], ['n=5']) or { panic(err) }
	res := partial_eval(mut a, config)
	assert res.pruned_branches == 1
	assert 'main.classify' in res.seen_targets
	literals := all_string_literals(a)
	assert 'big' !in literals
	assert 'small' in literals
	assert 'other big' in literals
}

fn test_const_arg_bindings_are_scoped_to_the_target() {
	mut a := parse_source(targeted_source)
	mut config := collect_partial_eval_config(a)
	configure_partial_eval(mut config, ['main.other'], ['n=20']) or { panic(err) }
	res := partial_eval(mut a, config)
	assert res.pruned_branches == 1
	assert count_if_exprs(a) == 1
	literals := all_string_literals(a)
	assert 'other big' in literals
	assert 'big' in literals
	assert 'small' in literals
}

fn test_parse_const_value() {
	assert (parse_const_value('5') or { ConstValue{} }).kind == .int_literal
	assert (parse_const_value('true') or { ConstValue{} }).value == 'true'
	assert (parse_const_value("'abc'") or { ConstValue{} }).value == 'abc'
	if _ := parse_const_value('abc') {
		assert false
	}
	if _ := parse_const_value(r"'a\nb'") {
		assert false
	}
}

fn test_parse_const_arg_requires_name_and_value() {
	if _, _ := parse_const_arg('n') {
		assert false
	} else {
		assert err.msg().contains('name=value')
	}
	name, value := parse_const_arg('n=7') or { panic(err) }
	assert name == 'n'
	assert value.value == '7'
}

fn test_const_args_require_a_target() {
	if _ := const_arg_bindings([], ['n=5']) {
		assert false
	} else {
		assert err.msg().contains('target')
	}
}

const struct_const_source = 'module main

struct Config {
	route string
	limit int
}

const cfg = Config{
	route: "/health"
	limit: 1024
}

fn handle(req string) string {
	if req != cfg.route {
		return "miss"
	}
	if cfg.limit > 2000 {
		return "big"
	}
	return "ok"
}
'

fn test_struct_const_fields_are_bound() {
	mut a := parse_source(struct_const_source)
	mut config := collect_partial_eval_config(a)
	assert config.consts['main.cfg.route'].value == '/health'
	assert config.consts['main.cfg.limit'].value == '1024'
	configure_partial_eval(mut config, ['main.handle'], ['cfg']) or { panic(err) }
	res := partial_eval(mut a, config)
	assert res.pruned_branches == 1
	assert res.folded_idents == 2
	literals := all_string_literals(a)
	assert 'big' !in literals
	assert 'miss' in literals
	assert 'ok' in literals
}
