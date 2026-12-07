module driver

import strings

// walked_foreign_program_wrappers is prune_foreign_program_wrappers as it was
// before the declarations were indexed: it splits them and collects their
// wrappers for each body. The indexed steps have to return its text.
fn walked_foreign_program_wrappers(declarations string, body string) string {
	if !declarations.contains(v3_program_wrappers_begin) {
		return declarations
	}
	lines := declarations.split_into_lines()
	items := v3_program_wrapper_items(lines)
	mut functions := map[string]int{}
	mut prototypes := map[string][]int{}
	mut pending := map[string]bool{}
	mut retained := strings.new_builder(128)
	for i, item in items {
		if item.function.len > 0 {
			functions[item.function] = i
			pending[item.function] = true
		} else if !item.declares {
			retained.writeln(item.text)
		} else {
			declared := v3_static_prototype_name(item)
			if declared.len > 0 {
				prototypes[declared] << i
			}
		}
	}
	if pending.len == 0 {
		return declarations
	}
	mut referring := [body]
	if retained.len > 0 {
		referring << retained.str()
	}
	for pending.len > 0 {
		mut added := strings.new_builder(256)
		for source in referring {
			references := cache_function_reference_counts(source, pending)
			for name, count in references {
				if count == 0 {
					continue
				}
				pending.delete(name)
				if name != v3_callback_identity_fn {
					// The identity function names every wrapper; that is not a call.
					added.writeln(items[functions[name]].text)
				}
			}
		}
		if added.len == 0 {
			break
		}
		// What the wrappers kept in this round call is kept in the next one.
		referring = [added.str()]
	}
	if pending.len == 0 {
		return declarations
	}
	mut dropped_lines := map[int]bool{}
	for name, _ in pending {
		mut dropped_items := [functions[name]]
		// The declaration of a function ahead of its definition goes with it.
		dropped_items << prototypes[name]
		for index in dropped_items {
			item := items[index]
			for line in item.first_line .. item.first_line + item.lines {
				dropped_lines[line] = true
			}
		}
	}
	if v3_callback_identity_fn !in pending {
		if index := functions[v3_callback_identity_fn] {
			item := items[index]
			for line in item.first_line .. item.first_line + item.lines {
				if lines[line].starts_with(v3_callback_identity_case)
					&& pending[lines[line][v3_callback_identity_case.len..].all_before(')')] {
					dropped_lines[line] = true
				}
			}
		}
	}
	mut out := strings.new_builder(declarations.len)
	for i, line in lines {
		if !dropped_lines[i] {
			out.writeln(line)
		}
	}
	return out.str()
}

const index_lit_gc = '_v3_lit_1_1111111111111111'
const index_lit_other = '_v3_lit_1_2222222222222222'
const index_lit_both = '_v3_lit_1_3333333333333333'
const index_lit_none = '_v3_lit_1_4444444444444444'
const index_lit_chain = '_v3_lit_1_5555555555555555'
const index_lit_long = '_v3_lit_1_6666666666666666'

// The declarations of a program: literals, then two wrapper sections with every
// kind of item, then more literals.
const index_declarations = 'typedef struct string string;
static const string ${index_lit_gc} = {(u8*)"gc", 2, 1};
static const string ${index_lit_other} = {(u8*)"other", 5, 1};
static const string ${index_lit_both} = {(u8*)"both", 4, 1};
static const string ${index_lit_none} = {(u8*)"none", 4, 1};
static const string ${index_lit_chain} = ${index_lit_none};
/* V3CACHE_PROGRAM_WRAPPERS */
i64 Worker__value(main__Worker);
typedef struct { main__Worker receiver; } _mvctx_1;

static i64 _mvwrap_1(void) { _mvctx_1* ctx = (_mvctx_1*)closure_data(); return Worker__value(ctx->receiver); }
static void* work_args_thread_wrapper(void* arg) { return work_thread_body(arg); }
static void* work_thread_body(void* arg) { work(arg, ${index_lit_both}); return 0; }
static void (*handler)(void) = held_adapter;
static void held_adapter(void) { main__held(); }
int IShape__area(IShape* i) {
	return shape_area_adapter(i);
}
static int shape_area_adapter(IShape* i) { return 4; }
/* V3CACHE_PROGRAM_WRAPPERS_END */
int between;
/* V3CACHE_PROGRAM_WRAPPERS */
static void gc_abort_callback_adapter_7(const char* arg0) { gc_abort((char*)arg0, ${index_lit_gc}); }
static void drop_context_3(void* data);
static void drop_context_3(void* data) { context* ctx = (context*)data;
	string__free(&ctx->name); char brace = \'}\';
}
typedef void (*__v3_callback_identity_fn)(void);
static __v3_callback_identity_fn __v3_callback_identity(__v3_callback_identity_fn __v3_identity_candidate) {
	if (__v3_identity_candidate == (__v3_callback_identity_fn)gc_abort_callback_adapter_7) { return (__v3_callback_identity_fn)gc_abort; }
	if (__v3_identity_candidate == (__v3_callback_identity_fn)other_callback_adapter_9) { return (__v3_callback_identity_fn)main__other; }
	return __v3_identity_candidate;
}
static void other_callback_adapter_9(int arg0) { main__other(arg0, ${index_lit_other}, ${index_lit_both}); }
/* V3CACHE_PROGRAM_WRAPPERS_END */
static const string ${index_lit_long} = {(u8*)"long"
"er", 6, 1};
int after;
'

const index_bodies = [
	'',
	'void plain(void) { }\n',
	'void init(void) { GC_set_abort_func(gc_abort_callback_adapter_7); }\n',
	'void same(void) { bool same = __v3_callback_identity(a) == __v3_callback_identity(b); }\n',
	'void init(void) { GC_set_abort_func(gc_abort_callback_adapter_7); bool same = __v3_callback_identity(a) == __v3_callback_identity(b); }\n',
	'void start(void) { pthread_create(&t, 0, work_args_thread_wrapper, args); }\n',
	'void other(void) { use(other_callback_adapter_9, ${index_lit_long}); }\n',
	'void drop(void) { drop_context_3(0); println(${index_lit_none}); }\r\nint tail;',
	'static const string ${index_lit_gc} = {(u8*)"gc", 2, 1};\nvoid mine(void) { _mvwrap_1(); }\n',
	'gc_abort_callback_adapter_7 _mvwrap_1 work_args_thread_wrapper work_thread_body held_adapter shape_area_adapter drop_context_3 other_callback_adapter_9 __v3_callback_identity',
]

// index_declaration_variants returns the declarations in every shape that the
// steps tell apart.
fn index_declaration_variants() map[string]string {
	no_functions := 'int a;\n${v3_program_wrappers_begin}\ntypedef struct { int x; } _mvctx_1;\nint f(int a);\nint g = 1;\n${v3_program_wrappers_end}\nint b;\n'
	unfinished := 'int a;\n${v3_program_wrappers_begin}\nstatic void done(void) { main__done(); }\nstatic void open(void) {\n\tmain__open();\n'
	return {
		'sections':                      index_declarations
		'carriage returns and newlines': index_declarations.replace('\n', '\r\n')
		'one lone carriage return':      index_declarations.replace('int between;\n',
			'int between;\r')
		'no last newline':               index_declarations.trim_right('\n')
		'no section':                    'int plain;\nstatic const string ${index_lit_gc} = {(u8*)"gc", 2, 1};\n'
		'a section without functions':   no_functions
		'a function without an end':     unfinished
		'empty':                         ''
	}
}

fn test_indexed_wrappers_are_those_of_the_walk() {
	mut pruned_texts := 0
	mut whole_texts := 0
	for name, declarations in index_declaration_variants() {
		index := new_v3_program_wrapper_index(declarations)
		for body in index_bodies {
			walked := walked_foreign_program_wrappers(declarations, body)
			assert prune_foreign_program_wrappers(declarations, body) == walked, '${name}: ${body}'
			foreign := index.foreign_lines(body)
			assert index.without_lines(foreign) == walked, '${name}: ${body}'
			assert (foreign.len == 0) == (walked == declarations), '${name}: ${body}'
			if walked == declarations {
				whole_texts++
			} else {
				pruned_texts++
			}
		}
	}
	assert pruned_texts > 0
	assert whole_texts > 0
}

// The cases that the comparison above depends on, spelled out.
fn test_indexed_wrappers_cover_each_kind_of_item() {
	index := new_v3_program_wrapper_index(index_declarations)
	// A body that refers to no wrapper keeps what a retained item refers to,
	// the declarations, and nothing else.
	plain := index.without_lines(index.foreign_lines(index_bodies[1]))
	assert plain.contains('static void (*handler)(void) = held_adapter;\nstatic void held_adapter(void) { main__held(); }\nint IShape__area(IShape* i) {\n\treturn shape_area_adapter(i);\n}\nstatic int shape_area_adapter(IShape* i) { return 4; }\n'), plain
	assert plain.contains('i64 Worker__value(main__Worker);\ntypedef struct { main__Worker receiver; } _mvctx_1;\n\nstatic void (*handler)(void) = held_adapter;\n'), plain
	assert plain.contains('/* V3CACHE_PROGRAM_WRAPPERS_END */\nint between;\n/* V3CACHE_PROGRAM_WRAPPERS */\n'), plain
	assert plain.contains('/* V3CACHE_PROGRAM_WRAPPERS */\ntypedef void (*__v3_callback_identity_fn)(void);\n/* V3CACHE_PROGRAM_WRAPPERS_END */\n'), plain
	assert plain.ends_with('"er", 6, 1};\nint after;\n'), plain
	// The declaration of a function ahead of its definition goes with it, and
	// stays with it.
	assert !plain.contains('drop_context_3')
	dropping := index.without_lines(index.foreign_lines(index_bodies[7]))
	assert dropping.contains("static void drop_context_3(void* data);\nstatic void drop_context_3(void* data) { context* ctx = (context*)data;\n\tstring__free(&ctx->name); char brace = '}';\n}\n"), dropping
	// The identity function stays without the wrappers it names, and knows the
	// one that stays.
	same := index.without_lines(index.foreign_lines(index_bodies[3]))
	assert same.contains('__v3_identity_candidate) {\n\treturn __v3_identity_candidate;\n}\n/* V3CACHE'), same
	both := index.without_lines(index.foreign_lines(index_bodies[4]))
	assert both.contains('__v3_identity_candidate) {\n\tif (__v3_identity_candidate == (__v3_callback_identity_fn)gc_abort_callback_adapter_7) { return (__v3_callback_identity_fn)gc_abort; }\n\treturn __v3_identity_candidate;\n}\n'), both
	// A wrapper that a kept wrapper calls is kept in the next round.
	started := index.without_lines(index.foreign_lines(index_bodies[5]))
	assert started.contains('static void* work_args_thread_wrapper(void* arg) { return work_thread_body(arg); }\nstatic void* work_thread_body(void* arg) {'), started
	assert !started.contains('_mvwrap_1(void)'), started
	// A body that refers to every wrapper gets the text itself, whatever its
	// line ends; a text that loses a wrapper is written with newlines.
	for name, declarations in index_declaration_variants() {
		if name != 'a function without an end' {
			assert prune_foreign_program_wrappers(declarations, index_bodies[9]) == declarations, name
		}
	}
	returns := index_declaration_variants()['carriage returns and newlines']
	assert returns.contains('\r')
	assert !prune_foreign_program_wrappers(returns, index_bodies[1]).contains('\r')
	lone := prune_foreign_program_wrappers(index_declaration_variants()['one lone carriage return'],
		index_bodies[1])
	assert lone.contains('int between;\n/* V3CACHE'), lone
	assert prune_foreign_program_wrappers(index_declaration_variants()['no last newline'],
		index_bodies[1]).ends_with('int after;\n')
	// A function that does not end is not taken out; the one before it is.
	unfinished := prune_foreign_program_wrappers(index_declaration_variants()['a function without an end'],
		index_bodies[1])
	assert unfinished == 'int a;\n${v3_program_wrappers_begin}\nstatic void open(void) {\n\tmain__open();\n'
}

fn test_indexed_object_source_is_the_pruned_joined_source() {
	mut indexed := 0
	mut joined := 0
	for name, declarations in index_declaration_variants() {
		index := new_v3_module_declaration_index(declarations)
		for body in index_bodies {
			expected := v3_cached_object_c_source(walked_foreign_program_wrappers(declarations,
				body) + body)
			assert index.object_c_source(body) == expected, '${name}: ${body}'
			if _ := index.literals.prune_unreferenced(v3_cached_c_unit_source('', false),
				index.wrappers.foreign_lines(body), body)
			{
				indexed++
				assert name !in ['carriage returns and newlines', 'one lone carriage return',
					'no last newline'], name
			} else {
				joined++
				assert name !in ['sections', 'no section', 'a section without functions',
					'a function without an end', 'empty'], name
			}
		}
	}
	assert indexed == 5 * index_bodies.len
	assert joined == 3 * index_bodies.len
}

// What the object of a module is compiled from, for the cases that the
// comparison above depends on.
fn test_indexed_object_source_keeps_the_literals_of_what_stays() {
	index := new_v3_module_declaration_index(index_declarations)
	unit := v3_cached_c_unit_source('', false)
	// No wrapper stays that names a literal: the literals go, but for the one
	// that another definition names.
	plain := index.object_c_source(index_bodies[1])
	assert plain.starts_with(unit + 'typedef struct string string;\nstatic const string ${index_lit_none} = {(u8*)"none", 4, 1};\n/* V3CACHE_PROGRAM_WRAPPERS */\n'), plain
	assert plain.ends_with('/* V3CACHE_PROGRAM_WRAPPERS_END */\nint after;\nvoid plain(void) { }\n'), plain
	// The wrapper that stays keeps its literal, and the literal that it shares
	// with a wrapper that went.
	gc := index.object_c_source(index_bodies[2])
	assert gc.contains('static const string ${index_lit_gc} = {'), gc
	assert !gc.contains(index_lit_other), gc
	assert !gc.contains(index_lit_both), gc
	other := index.object_c_source(index_bodies[6])
	assert other.contains('static const string ${index_lit_other} = {'), other
	assert other.contains('static const string ${index_lit_both} = {'), other
	assert other.contains('static const string ${index_lit_long} = {(u8*)"long"\n"er", 6, 1};\nint after;\n'), other
	assert !other.contains(index_lit_gc), other
	started := index.object_c_source(index_bodies[5])
	assert started.contains('static const string ${index_lit_both} = {'), started
	// A definition of the body stays when a kept wrapper names it or the
	// declarations define it too, and its line ends are written as newlines.
	dropping := index.object_c_source(index_bodies[7])
	assert dropping.ends_with('println(${index_lit_none}); }\nint tail;\n'), dropping
	mine := index.object_c_source(index_bodies[8])
	assert mine.count('static const string ${index_lit_gc} = {') == 2, mine
}
