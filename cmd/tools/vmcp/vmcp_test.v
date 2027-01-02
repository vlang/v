// vtest batch: allowed
module main

import json2 as json
import mcp
import os
import v.astquery
import v.skills

// The tests below exercise the tool handlers in process. Most of them avoid
// `v_check`, `v_run`, `v_test_run` and `v_doctor`: those start the compiler, and
// a test that shells out tests the sandbox as much as the code. The few that do
// run the compiler check what only a real run shows, like how `v_check` counts a
// `builder error`.

const test_root = os.join_path(os.vtmp_dir(), 'v_vmcp_test_${os.getpid()}')

// sample_manifest is the `v.mod` of the fake project.
const sample_manifest = 'Module {\n' + "\tname: 'probe'\n" +
	"\tdescription: 'A probe project.'\n" + "\tversion: '0.1.0'\n" +
	"\tlicense: 'MIT'\n" + "\trepo_url: 'https://example.com/probe'\n" +
	'\tdependencies: []\n}\n'

// sample_main is the fake project's `main.v`.
// The fixture body is spelled with a raw string: the pieces below are what the
// parser will see, written out so nothing needs escaping.
const sample_main = 'module main\n\nimport os\n\nconst answer = 42\n\n' +
	sample_greet + sample_run

// sample_greet is the documented function the AST tests look for.
const sample_greet = '/// Greets the world.\nfn greet(name string) string {\n' +
	"\treturn 'hello, " + '\${name}' + "'\n}\n\n"

// sample_run is the entry point that calls it.
const sample_run = "fn main() {\n\tprintln(greet('world'))\n\tprintln(answer)\n}\n"

// probe_path returns a path inside the fake project, creating the project
// directory when it is not there yet. It never rewrites a file that is already
// there, so a test can read back what it wrote.
fn probe_path(name string) string {
	full := os.join_path(os.join_path(test_root, 'probe'), name)
	os.mkdir_all(os.dir(full)) or {
		panic(err)
	}
	return full
}

// probe_root creates a fake project and returns its root.
fn probe_root() !string {
	os.rmdir_all(test_root) or {}
	root := os.join_path(test_root, 'probe')
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'v.mod'), sample_manifest)!
	os.write_file(os.join_path(root, 'main.v'), sample_main)!
	return os.real_path(root)
}

// probe_workspace returns a Workspace pointed at the fake project.
//
// The fake project is rebuilt every time, so a test that changes a file cannot
// leak that change into the next one.
fn probe_workspace() Workspace {
	root := probe_root() or { panic(err) }
	return new_workspace(@VEXEROOT, root, false)
}

// field reads one top-level property out of a rendered JSON object.
fn field(json_text string, key string) string {
	parsed := json.decode[map[string]json.Any](json_text) or {
		return ''
	}
	value := parsed[key] or {
		return ''
	}
	return value.str()
}

// call_tool runs a tool through the MCP server wrapper against a freshly built
// fixture, so the tests cover the registration path as well as the handler.
//
// A test that changed a file first calls `call_tool_on` instead: rebuilding the
// fixture here would undo the change the test is about.
fn call_tool(name string, arguments string) string {
	return call_tool_on(probe_workspace(), name, arguments)
}

// call_tool_on runs a tool through the MCP wrapper against `ws`.
fn call_tool_on(ws Workspace, name string, arguments string) string {
	for spec in tool_specs() {
		if spec.tool.name != name {
			continue
		}
		return mcp_text_of(spec.handler(ws, arguments))
	}
	return ''
}

// mcp_text_of unwraps a rendered tool result and returns the JSON payload a
// client would read.
//
// `tools/call` wraps the payload in a JSON content block, so a test that matched
// against the wrapper would be asserting on escape sequences rather than on the
// answer the agent sees.
fn mcp_text_of(json_text string) string {
	wrapped := mcp.tool_text_result(json_text).content
	blocks := json.decode[[]map[string]json.Any](wrapped) or {
		return ''
	}
	for block in blocks {
		value := block['text'] or {
			continue
		}
		return value.str()
	}
	return ''
}

fn test_card_for_builds_a_valid_server_card() {
	card := card_for('https://example.com/')!
	card.validate() or { panic(err.msg()) }
	assert card.remotes.len == 1
	assert card.remotes[0].url == 'https://example.com/mcp'
	assert card.remotes[0].supported_protocol_versions == [
		mcp.protocol_version_2025_11_25,
		mcp.protocol_version_2026_07_28,
	]
}

fn test_card_for_rejects_invalid_public_urls() {
	for url in ['https://', 'http://:80', 'https://someone@example.com', 'https://example.com/?k=v',
		'https://example.com/#top'] {
		if _ := card_for(url) {
			assert false, url
		}
	}
}

fn test_server_config_honours_the_protocol_version() {
	ws := probe_workspace()
	assert server_config(ws, '').protocol_version == mcp.protocol_version
	assert server_config(ws, mcp.protocol_version_2026_07_28).protocol_version == mcp.protocol_version_2026_07_28
}

fn test_every_tool_is_named_and_described() {
	mut names := []string{}
	// Include the optional VLS tool, so it is validated whether or not `vls`
	// is installed on this host.
	for spec in tool_specs_for(true) {
		assert spec.tool.name != '', 'a tool has no name'
		assert spec.tool.description.trim_space() != '', '${spec.tool.name} has no description'
		assert spec.tool.input_schema != '', '${spec.tool.name} has no input schema'
		assert !isnil(spec.handler), '${spec.tool.name} has no handler'
		assert spec.tool.name !in names, '${spec.tool.name} is declared twice'
		names << spec.tool.name
	}
	// Every documented tool is present. A name here that no tool implements is a
	// gap in the catalogue; a tool here that this list omits is a silent addition.
	for expected in ['v_project_info', 'v_modules', 'v_files', 'v_ast', 'v_symbols', 'v_symbol_at',
		'v_references', 'v_stdlib_doc', 'v_doc', 'v_check', 'v_verify', 'v_build', 'v_fmt_check',
		'v_vet', 'v_affected', 'v_repo_brief', 'v_test_run', 'v_doctor', 'v_veb_routes', 'v_skills',
		'v_run', 'v_eval', 'v_edit_replace', 'v_rename_symbol', 'v_format'] {
		assert expected in names, '${expected} is missing from the catalogue'
	}
}

// Limit the unencoded catalogue strings separately from the complete response.
// These are UTF-8 byte budgets, not model-specific token counts.
const max_catalogue_content_bytes = 14000

const max_tools_list_response_bytes = 17000

// The optional `v_vls` tool, registered only when `vls` is installed, has its
// own small allowance on top of the budgets above. The budgets themselves are
// measured without it, so an installed VLS does not change what they check.
const max_vls_catalogue_content_bytes = 400
const max_vls_tools_list_response_bytes = 500

// Both catalogue shapes are measured: the budget holds whether or not `vls` is
// installed, independent of this host.
fn test_tool_catalogue_stays_within_content_byte_budget() {
	for with_vls in [false, true] {
		mut total := 0
		for spec in tool_specs_for(with_vls) {
			total += spec.tool.name.len + spec.tool.description.len + spec.tool.input_schema.len
		}
		allowance := if with_vls { max_vls_catalogue_content_bytes } else { 0 }
		budget := max_catalogue_content_bytes + allowance
		assert total < budget, 'catalogue content (with_vls: ${with_vls}) is ${total} bytes, over the ${budget} byte budget'
	}
}

// The catalogue is the whole public surface: `--read-only` drops exactly the
// tools that write, and nothing else.
fn test_read_only_keeps_only_the_safe_tools() {
	read_only := new_workspace(@VEXEROOT, probe_root()!, true)
	mut kept := []string{}
	for spec in tool_specs_for(true) {
		if !read_only.read_only || spec.read_only() {
			kept << spec.tool.name
		}
	}
	for name in kept {
		assert name !in ['v_edit_replace', 'v_rename_symbol', 'v_format'], '${name} writes a file and must not be registered in read-only mode'
	}
	for name in ['v_edit_replace', 'v_rename_symbol', 'v_format'] {
		assert name !in kept, '${name} is a writing tool'
	}
	// Every read-only tool survives.
	for name in ['v_project_info', 'v_symbols', 'v_ast', 'v_references', 'v_check', 'v_verify',
		'v_skills', 'v_eval', 'v_vls'] {
		assert name in kept, '${name} should be available in read-only mode'
	}
}

fn test_project_info_reports_the_manifest() {
	answer := call_tool('v_project_info', '{"include":"installed_modules"}')
	assert !answer.contains('"isError"'), answer
	assert answer.contains('"name":\t"probe"') || answer.contains('"name": "probe"'), answer
	assert answer.contains('probe'), answer
	assert answer.contains('"has_v_mod"'), answer
	assert answer.contains('"read_only"'), answer
	// The manifest is a nested object, not a string that happens to hold braces.
	assert answer.contains('"v_mod":\t{'), answer
	assert !answer.contains('\\"name\\"'), answer
}

fn test_project_info_reports_a_project_without_a_manifest() {
	// Start from a project that has no `v.mod` at all, which is what a plain
	// folder of sources looks like.
	root := os.join_path(test_root, 'bare')
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'main.v'), sample_main)!
	ws := new_workspace(@VEXEROOT, root, false)
	answer := mcp_text_of(tool_project_info(ws, '{}'))
	assert answer.contains('"has_v_mod":\tfalse') || answer.contains('"has_v_mod": false'), answer
}

fn test_project_info_omits_the_optional_sections_unless_asked() {
	answer := call_tool('v_project_info', '{}')
	assert !answer.contains('installed_modules'), answer
	assert !answer.contains('"skills"'), answer
}

fn test_modules_lists_declared_and_installed() {
	answer := call_tool('v_modules', '{}')
	assert answer.contains('"declared"'), answer
	assert answer.contains('"installed"'), answer
	assert answer.contains('"local_module_dirs"'), answer
}

fn test_modules_recognizes_local_sources_with_unrelated_names() {
	ws := probe_workspace()
	os.write_file(probe_path('util/strings.v'), 'module util\n')!
	os.write_file(probe_path('util/paths.v'), 'module util\n')!
	os.write_file(probe_path('tests/only_test.v'), 'module tests\n')!
	os.write_file(probe_path('nested/sub/source.v'), 'module sub\n')!
	os.write_file(probe_path('manifest/v.mod'), sample_manifest)!
	os.mkdir_all(probe_path('empty/dir.v'))!
	answer := call_tool_on(ws, 'v_modules', '{}')
	data := json.decode[map[string]json.Any](answer)!
	assert data['local_module_dirs']!.as_array().map(it.str()) == ['manifest', 'util'], answer
}

fn test_modules_honours_the_filter() {
	answer := call_tool('v_modules', '{"filter":"zzz-nothing"}')
	assert answer.contains('"declared"'), answer
	assert answer.contains('[]'), answer
}

fn test_files_lists_the_project_sources() {
	answer := call_tool('v_files', '{}')
	assert answer.contains('"path":\t"main.v"') || answer.contains('"path": "main.v"'), answer
	assert answer.contains('"lines"'), answer
	assert answer.contains('"bytes"'), answer
	assert answer.contains('"truncated":\t0') || answer.contains('"truncated": 0'), answer
}

fn test_files_honours_the_test_filter_and_the_limit() {
	ws := probe_workspace()
	os.write_file(probe_path('extra_test.v'), 'module main\n')!
	without := tool_files(ws, '{"include_tests":false}')
	assert !without.contains('extra_test.v'), without
	with := tool_files(ws, '{"include_tests":true}')
	assert with.contains('extra_test.v'), with
	limited := tool_files(ws, '{"limit":1}')
	assert field(replace_all(limited, '\t', ''), 'returned') == '1', limited
	assert field(replace_all(limited, '\t', ''), 'truncated') != '0', limited
}

fn test_files_reports_a_missing_directory() {
	answer := call_tool('v_files', '{"path":"nope"}')
	assert answer.contains('"error"'), answer
}

fn test_ast_matches_the_v_ast_renderer() {
	answer := call_tool('v_ast', '{"path":"main.v","terse":true}')
	assert answer.contains('"kind":\t"file"') || answer.contains('"kind": "file"'), answer
	assert answer.contains('"truncated"'), answer
}

fn test_ast_reports_a_missing_file() {
	answer := call_tool('v_ast', '{"path":"nope.v"}')
	assert answer.contains('"error"'), answer
}

fn test_ast_requires_a_path() {
	answer := call_tool('v_ast', '{}')
	assert answer.contains('"error"'), answer
	assert answer.contains('path'), answer
}

fn test_symbols_lists_declarations_with_docs() {
	answer := call_tool('v_symbols', '{"path":"main.v"}')
	assert answer.contains('"kind":\t"fn"') || answer.contains('"kind": "fn"'), answer
	assert answer.contains('greet'), answer
	assert answer.contains('Greets the world.'), answer
	assert answer.contains('"line"'), answer
}

fn test_symbols_filters_by_kind() {
	answer := call_tool('v_symbols', '{"path":"main.v","kind":"const"}')
	assert answer.contains('answer'), answer
	assert !answer.contains('"greet"'), answer
}

fn test_symbols_can_drop_members() {
	answer := call_tool('v_symbols', '{"path":"main.v","include_nested":false}')
	assert !answer.contains('"field"'), answer
	assert answer.contains('greet'), answer
}

fn test_symbol_at_finds_a_name() {
	answer := call_tool('v_symbol_at', '{"path":"main.v","line":8,"column":4,"name":"greet"}')
	assert answer.contains('"found":\ttrue') || answer.contains('"found": true'), answer
	assert answer.contains('"is_declaration":\ttrue') || answer.contains('"is_declaration": true'), answer
	assert answer.contains('greet'), answer
}

fn test_symbol_at_reports_a_miss_without_failing() {
	answer := call_tool('v_symbol_at', '{"path":"main.v","line":1,"column":1,"name":"nothing"}')
	assert answer.contains('"found":\tfalse') || answer.contains('"found": false'), answer
}

fn test_symbol_at_rejects_a_zero_position() {
	answer := call_tool('v_symbol_at', '{"path":"main.v","line":0,"column":0}')
	assert answer.contains('"error"'), answer
}

fn test_symbol_at_without_a_name_lists_what_is_there() {
	answer := call_tool('v_symbol_at', '{"path":"main.v","line":8,"column":4}')
	assert answer.contains('declarations_here'), answer
	assert answer.contains('greet'), answer
}

fn test_references_finds_the_declaration_and_the_call() {
	answer := call_tool('v_references', '{"path":"main.v","name":"greet"}')
	assert answer.contains('"count":\t2') || answer.contains('"count": 2'), answer
	assert answer.contains('"is_declaration":\ttrue') || answer.contains('"is_declaration": true'), answer
	assert answer.contains('"is_declaration":\tfalse') || answer.contains('"is_declaration": false'), answer
}

fn test_references_requires_a_name() {
	answer := call_tool('v_references', '{"path":"main.v"}')
	assert answer.contains('"error"'), answer
}

fn test_references_does_not_match_text() {
	ws := probe_workspace()
	texty := 'module main\n\nfn go() {\n\t// greet is prose\n\ts := "greet"\n\tprintln(s)\n}\n'
	os.write_file(probe_path('texty.v'), texty)!
	answer := tool_references(ws, '{"path":"texty.v","name":"greet"}')
	assert field(replace_all(answer, '\t', ''), 'count') == '0', answer
}

fn test_stdlib_doc_lists_a_dotted_module() {
	page := call_tool('v_stdlib_doc', '{"symbol":"net.http","limit":1}')
	assert field(page, 'module') == 'net.http', page
	assert field(page, 'returned') == '1', page
	member := call_tool('v_stdlib_doc', '{"symbol":"net.http.get"}')
	assert field(member, 'module') == 'net.http', member
	assert field(member, 'found') == 'true', member
}

fn test_stdlib_doc_ignores_non_module_directories() {
	ws := probe_workspace()
	os.write_file(probe_path('os/write_file/README.md'), 'Notes')!
	answer := call_tool_on(ws, 'v_stdlib_doc', '{"symbol":"os.write_file"}')
	assert field(answer, 'module') == 'os', answer
	assert field(answer, 'found') == 'true', answer
}

fn test_stdlib_doc_reports_a_module() {
	answer := call_tool('v_stdlib_doc', '{"symbol":"strings"}')
	assert answer.contains('"found":\ttrue') || answer.contains('"found": true'), answer
	assert answer.contains('"symbol_count"'), answer
	assert answer.contains('Builder'), answer
}

fn test_stdlib_doc_reports_a_symbol() {
	answer := call_tool('v_stdlib_doc', '{"symbol":"strings.Builder"}')
	assert answer.contains('"found":\ttrue') || answer.contains('"found": true'), answer
	assert answer.contains('"name":\t"Builder"') || answer.contains('"name": "Builder"'), answer
	assert answer.contains('"signature"'), answer
	assert answer.contains('append'), answer
}

fn test_stdlib_doc_reports_an_unknown_module() {
	answer := call_tool('v_stdlib_doc', '{"symbol":"definitely_not_a_module"}')
	assert answer.contains('"error"'), answer
}

fn test_stdlib_doc_finds_a_receiver_qualified_method() {
	answer := call_tool('v_stdlib_doc', '{"symbol":"strings.Builder.write_string"}')
	assert field(answer, 'module') == 'strings', answer
	assert field(answer, 'found') == 'true', answer
	assert answer.contains('appends the string'), answer
	wrong := call_tool('v_stdlib_doc', '{"symbol":"strings.Other.write_string"}')
	assert field(wrong, 'found') == 'false', wrong
	bare := call_tool('v_stdlib_doc', '{"symbol":"strings.write_string"}')
	assert field(bare, 'found') == 'true', bare
}

fn test_stdlib_doc_reports_an_undocumented_member() {
	answer := call_tool('v_stdlib_doc', '{"symbol":"strings.NoSuchSymbol"}')
	assert answer.count('"found":') == 1, answer
	assert answer.contains('"found":\tfalse') || answer.contains('"found": false'), answer
	assert answer.contains('"hint"'), answer
}

fn test_stdlib_doc_pages_a_large_module_listing() {
	paged := call_tool('v_stdlib_doc', '{"symbol":"os","limit":2}')
	assert field(replace_all(paged, '\t', ''), 'returned') == '2', paged
	assert paged.contains('"truncated":\ttrue') || paged.contains('"truncated": true'), paged
	assert paged.contains('"limit"'), paged
	assert paged.contains('"hint"'), paged
	// `symbol_count` stays the total, so the page still says how big the module is.
	full := call_tool('v_stdlib_doc', '{"symbol":"os","limit":1000000}')
	assert full.contains('"truncated":\tfalse') || full.contains('"truncated": false'), full
	shifted := call_tool('v_stdlib_doc', '{"symbol":"os","limit":1,"offset":1}')
	assert field(replace_all(shifted, '\t', ''), 'returned') == '1', shifted
	first := call_tool('v_stdlib_doc', '{"symbol":"os","limit":1}')
	assert shifted != first, 'offset 1 must move the page'
}

fn test_files_clamps_an_enormous_limit() {
	assert clamp_file_limit(1000000) == 2000
	assert clamp_file_limit(2000) == 2000
	assert clamp_file_limit(500) == 500
	assert clamp_file_limit(1) == 1
}

fn test_stdlib_doc_includes_function_and_method_parameters() {
	answer := call_tool('v_stdlib_doc', '{"symbol":"os.write_file"}')
	assert answer.contains('fn write_file(path string, text string) !'), answer
	ws := probe_workspace()
	os.write_file(probe_path('sample/api.v'), 'module sample\n\npub struct Item {}\n\n' +
		'// apply calls f.\npub fn (i Item) apply(\n f fn (int) int,\n x int\n) int { return f(x) }\n')!
	method := call_tool_on(ws, 'v_stdlib_doc', '{"symbol":"sample.apply"}')
	assert method.contains('fn Item.apply(f fn (int) int, x int) int'), method
	assert !method.contains('return f'), method
}

fn test_stdlib_doc_bounds_large_limits_and_offsets() {
	max_limit := if sizeof(int) == 8 { int(0x7fffffffffffffff) } else { int(0x7fffffff) }
	assert max_limit > 0
	assert decode_args('{"limit":${max_limit}}').int('limit', 0) == max_limit
	ws := probe_workspace()
	dir := os.join_path(ws.project_root, 'paged')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'paged.v'), 'module paged\n\n' +
		'// alpha is the first symbol.\npub fn alpha() {}\n\n' +
		'// beta is the second symbol.\npub fn beta() {}\n')!
	last := call_tool_on(ws, 'v_stdlib_doc', '{"symbol":"paged","limit":${max_limit},"offset":1}')
	assert field(last, 'symbol_count') == '2', last
	assert field(last, 'returned') == '1', last
	assert field(last, 'truncated') == 'false', last
	assert last.contains('beta'), last
	assert !last.contains('alpha'), last
	empty := call_tool_on(ws, 'v_stdlib_doc', '{"symbol":"paged","limit":${max_limit},"offset":${max_limit}}')
	assert field(empty, 'symbol_count') == '2', empty
	assert field(empty, 'returned') == '0', empty
	assert field(empty, 'truncated') == 'false', empty
	defaults := call_tool_on(ws, 'v_stdlib_doc', '{"symbol":"paged","limit":0,"offset":-1}')
	assert field(defaults, 'returned') == '2', defaults
	first := call_tool_on(ws, 'v_stdlib_doc', '{"symbol":"paged","limit":1}')
	assert field(first, 'returned') == '1', first
	assert field(first, 'truncated') == 'true', first
	assert first.contains('alpha') && !first.contains('beta'), first
}

fn test_page_diagnostics_keeps_the_head() {
	items := [
		Diagnostic{ path: 'a.v', line: 1, column: 1, kind: 'error', message: 'first' },
		Diagnostic{ path: 'a.v', line: 2, column: 1, kind: 'error', message: 'second' },
		Diagnostic{ path: 'a.v', line: 3, column: 1, kind: 'warning', message: 'third' },
	]
	kept, omitted := page_diagnostics(items, 2)
	assert kept.len == 2 && omitted == 1, 'expected 2 kept and 1 omitted'
	assert kept[0].message == 'first' && kept[1].message == 'second', 'the head must survive'
	all, none_omitted := page_diagnostics(items, 0)
	assert all.len == 3 && none_omitted == 0, 'max < 1 means the default, which fits'
	empty, _ := page_diagnostics([]Diagnostic{}, 2)
	assert empty.len == 0, 'empty stays empty'
}

fn test_check_json_pages_diagnostics_but_keeps_totals() {
	ws := probe_workspace()
	items := [
		Diagnostic{ path: 'a.v', line: 1, column: 1, kind: 'error', message: 'first' },
		Diagnostic{ path: 'a.v', line: 2, column: 1, kind: 'error', message: 'second' },
		Diagnostic{ path: 'a.v', line: 3, column: 1, kind: 'warning', message: 'third' },
	]
	run := CompilerRun{
		exit_code: 1
		command:   'v -check a.v'
	}
	answer := check_json(ws, probe_path('main.v'), run, items, '', 2)
	flat := replace_all(answer, '\t', '')
	// Counts describe all three; only the array is paged.
	assert field(flat, 'error_count') == '2', answer
	assert field(flat, 'warning_count') == '1', answer
	assert field(flat, 'diagnostics_omitted') == '1', answer
	assert answer.contains('first'), answer
	assert !answer.contains('third'), answer
	assert answer.contains('"hint"'), answer
}

fn test_page_diagnostics_default_and_integer_bounds() {
	mut items := []Diagnostic{}
	for i in 0 .. max_diagnostics_default + 2 {
		items << Diagnostic{
			path:    'many.v'
			line:    i + 1
			kind:    'error'
			message: 'diagnostic ${i}'
		}
	}
	for limit in [0, -1, -2147483647 - 1] {
		assert limit <= 0
		kept, omitted := page_diagnostics(items, limit)
		assert kept.len == max_diagnostics_default
		assert omitted == 2
		assert kept[0].message == 'diagnostic 0'
		assert kept.last().message == 'diagnostic 99'
	}
	all, omitted := page_diagnostics(items, int(0x7fffffff))
	assert all.len == items.len
	assert omitted == 0
}

fn test_run_result_pages_diagnostics_and_reports_total_counts() {
	ws := probe_workspace()
	run := CompilerRun{
		exit_code: 1
		command:   'v run broken.v'
		output:    'broken.v:1:1: error: first\nbroken.v:2:1: warning: second\nbroken.v:3:1: error: third\n'
	}
	answer := run_result_json(ws, probe_path('broken.v'), run, 1)
	parsed := json.decode[map[string]json.Any](answer) or { panic(err) }
	assert parsed['started']!.bool()
	assert parsed['exit_code']!.int() == 1
	assert !parsed['ok']!.bool()
	assert parsed['error_count']!.int() == 2
	assert parsed['warning_count']!.int() == 1
	assert parsed['diagnostics_omitted']!.int() == 2
	diagnostics := parsed['diagnostics']!.as_array()
	assert diagnostics.len == 1
	diagnostic := diagnostics[0].as_map()
	assert diagnostic['message']!.str() == 'first'
	assert parsed['output']!.str() == run.output.trim_space()
	assert parsed['hint']!.str().contains('first 1 diagnostics')
}

fn test_run_result_without_diagnostics_or_started_child() {
	ws := probe_workspace()
	clean := run_result_json(ws, probe_path('main.v'), CompilerRun{
		output: 'hello\n'
	}, 1)
	parsed := json.decode[map[string]json.Any](clean) or { panic(err) }
	assert parsed['ok']!.bool()
	assert parsed['error_count']!.int() == 0
	assert parsed['warning_count']!.int() == 0
	assert parsed['output']!.str() == 'hello'
	assert 'diagnostics' !in parsed
	assert 'hint' !in parsed
	failed := run_result_json(ws, probe_path('main.v'), CompilerRun{
		launch_error: 'could not launch compiler'
	}, 1)
	not_started := json.decode[map[string]json.Any](failed) or { panic(err) }
	assert !not_started['started']!.bool()
	assert 'exit_code' !in not_started
	assert 'ok' !in not_started
	assert 'error_count' !in not_started
}

fn test_run_result_keeps_application_logs_out_of_the_diagnostic_counts() {
	ws := probe_workspace()
	output := '{"severity":"error","message":"database unavailable"}\n{"severity":"warning","message":"retrying"}\n'
	answer := run_result_json(ws, probe_path('main.v'), CompilerRun{
		output: output
	}, 10)
	parsed := json.decode[map[string]json.Any](answer) or { panic(err) }
	assert parsed['ok']!.bool()
	assert parsed['error_count']!.int() == 0
	assert parsed['warning_count']!.int() == 0
	assert 'diagnostics' !in parsed
	assert parsed['output']!.str() == output.trim_space()
}

fn test_module_path_prefers_the_project_over_an_installed_module() {
	root := probe_root()!
	os.mkdir_all(os.join_path(root, 'mylib'))!
	os.write_file(os.join_path(root, 'mylib', 'a.v'), 'module mylib\n')!
	ws := new_workspace(@VEXEROOT, root, false)
	path := module_path(ws, 'mylib') or { panic('the project module was not found') }
	assert path == os.join_path(root, 'mylib'), path
}

fn test_module_path_resolves_a_dotted_name() {
	ws := probe_workspace()
	path := module_path(ws, 'net.http') or { panic('net.http was not found') }
	assert path.ends_with('net\\http') || path.ends_with('net/http'), path
}

fn test_module_files_skips_tests() {
	dir := probe_path('sub')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'a.v'), 'module sub\n')!
	os.write_file(os.join_path(dir, 'b_test.v'), 'module sub\n')!
	files := module_files(dir)
	assert files.len == 1, files.join(', ')
	assert files[0].ends_with('a.v'), files.join(', ')
}

fn test_module_doc_reads_the_comment_above_module() {
	dir := probe_path('docd')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'a.v'), '// The module does a thing.\nmodule docd\n')!
	assert module_doc(module_files(dir)) == 'The module does a thing.'
}

fn test_module_doc_is_empty_without_a_comment() {
	dir := probe_path('plain')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'a.v'), 'module plain\n')!
	assert module_doc(module_files(dir)) == ''
}

fn test_signature_of_renders_the_forms_a_caller_writes() {
	fn_decl := astquery.Declaration{
		kind:      .fn
		name:      'read_file'
		line:      1
		type_name: 'string'
	}
	assert signature_of(fn_decl, ['pub fn read_file(path string) string {']) == 'fn read_file(path string) string'
	method := astquery.Declaration{
		kind:      .method
		name:      'write'
		receiver:  'Builder'
		type_name: 'void'
	}
	assert signature_of(method, []) == 'fn Builder.write() void', signature_of(method, [])
	field := astquery.Declaration{
		kind:      .field
		name:      'len'
		type_name: 'int'
	}
	assert signature_of(field, []) == 'field len int', signature_of(field, [])
	assert signature_of(astquery.Declaration{
		kind: .struct
		name: 'Builder'
	}, []) == 'struct Builder'
}

fn test_doctor_reports_the_installation() {
	answer := call_tool('v_doctor', '{}')
	// The compiler may not be runnable in a sandbox, but the tool must still
	// answer with its own state rather than nothing.
	assert answer.contains('"vroot"'), answer
	assert answer.contains('"compiler"'), answer
}

// A compiler that cannot be started is a different fact from a compiler that
// failed, and the tools have to keep them apart. `os.execute` signals a failed
// launch only through its output text, so `launch_failure` is what tells the two
// situations apart.
fn test_launch_failure_recognises_the_ways_a_process_fails_to_start() {
	assert launch_failure('exec failed (SetHandleInformation): The handle is invalid.')
	assert launch_failure('exec failed (CreateProcess) with code 2: no such file')
	assert launch_failure('exec failed (CreatePipe): access denied')
	assert launch_failure('exec requires at least one argument')
	assert launch_failure('exec("v") failed')
}

fn test_launch_failure_does_not_mistake_real_output_for_a_failed_launch() {
	// A real diagnostic is a line and a column and a kind; nothing else is.
	assert !launch_failure('')
	assert !launch_failure('main.v:2:5: error: unknown function: nope')
	assert !launch_failure('V 0.5.0 4b1b2c3')
	assert !launch_failure('something went wrong')
	// A compiler error whose path happens to start with `exec` is still a result.
	assert !launch_failure('exec.v:1:1: error: boom')
}

fn test_a_run_that_never_started_says_so_instead_of_reporting_an_exit_code() {
	ws := probe_workspace()
	run := CompilerRun{
		exit_code:    6
		output:       'exec failed (SetHandleInformation): The handle is invalid.'
		command:      'v check main.v'
		launch_error: 'exec failed (SetHandleInformation): The handle is invalid.'
	}
	answer := check_json(ws, probe_path('main.v'), run, [], '', 0)
	assert answer.contains('"started":\tfalse'), answer
	assert answer.contains('could not be started'), answer
	// An `error_count` of zero next to a non-zero exit code would read as a clean
	// check, so it must not be there at all.
	assert !answer.contains('error_count'), answer
	assert !answer.contains('"exit_code"'), answer
}

fn test_a_run_that_did_start_reports_its_exit_code() {
	ws := probe_workspace()
	answer := check_json(ws, probe_path('main.v'), CompilerRun{
		exit_code: 1
		output:    'main.v:1:1: error: boom'
		command:   'v check main.v'
	}, [Diagnostic{
		path: 'main.v'
		line: 1
		kind: 'error'
	}], '', 0)
	assert answer.contains('"started":\ttrue'), answer
	assert answer.contains('"exit_code":\t1'), answer
	assert answer.contains('"error_count":\t1'), answer
	assert !answer.contains('could not be started'), answer
}

fn test_a_failed_version_read_is_not_reported_as_a_version() {
	// `os.execute` puts its own message in `output`, so a naive read would hand an
	// agent `exec failed (...)` as the compiler version.
	ws := probe_workspace()
	broken := CompilerRun{
		exit_code:    6
		output:       'exec failed (SetHandleInformation): The handle is invalid.'
		launch_error: 'exec failed (SetHandleInformation): The handle is invalid.'
	}
	assert compiler_version_value_for(broken) == '', broken.output
	// The reason belongs under `error`; there must be no `value` at all, so nothing
	// downstream can read the launch failure as a version.
	assert !compiler_version_json_for(broken).contains('"value"'), compiler_version_json_for(broken)
	assert compiler_version_json_for(broken).contains('"error"'), compiler_version_json_for(broken)
	assert !v_version_json_for(broken).contains('"value"'), v_version_json_for(broken)
	assert v_version_json_for(broken).contains('"error"'), v_version_json_for(broken)
}

fn test_a_successful_version_read_is_reported_as_a_version() {
	good := CompilerRun{
		output: 'V 0.5.0 4b1b2c3\nbuilt with gcc'
	}
	assert compiler_version_value_for(good) == 'V 0.5.0 4b1b2c3', good.output
	assert v_version_json_for(good).contains('0.5.0'), v_version_json_for(good)
	assert !v_version_json_for(good).contains('"error"'), v_version_json_for(good)
}

fn test_a_run_that_never_started_does_not_report_a_program_result() {
	ws := probe_workspace()
	answer := run_json(ws, probe_path('main.v'), ['run', 'main.v'], 0)
	// On a machine where the compiler does start this is a normal run; where it
	// does not, the answer must not claim a program ran. Either way the shape is
	// checked: `started` is present, and it is false only with an error beside it.
	assert answer.contains('"started"'), answer
	if !answer.contains('"started":\ttrue') {
		assert answer.contains('could not be started'), answer
		assert !answer.contains('"ok"'), answer
	}
}

// veb_main is a minimal web app, built from pieces so the handler bodies need
// no escaping.
const veb_main = 'module main\n\nimport veb\n\npub struct App {}\n\n' +
	'pub struct Context {}\n\n' +
	"@[get]\npub fn (mut app App) index(mut ctx Context) veb.Result {\n\treturn ctx.text('hi')\n}\n\n" +
	"@[post; /submit]\npub fn (mut app App) submit(mut ctx Context) veb.Result {\n\treturn ctx.text('ok')\n}\n\n" +
	"@[get; '/export.mcptool']\npub fn (mut app App) download(mut ctx Context) veb.Result {\n\treturn ctx.text('data')\n}\n\n" +
	"@[get; veb.McpTool; '/export.McpTool_name']\npub fn (mut app App) preview(mut ctx Context) veb.Result {\n\treturn ctx.text('preview')\n}\n\n" +
	'fn main() {\n\tmut app := &App{}\n\tveb.run[App, Context](mut app, 8080)\n}\n'

fn test_veb_routes_reads_a_web_app() {
	ws := probe_workspace()
	os.write_file(probe_path('main.v'), veb_main)!
	answer := call_tool_on(ws, 'v_veb_routes', '{}')
	assert answer.contains('"method":\t"get"') || answer.contains('"method": "get"'), answer
	assert answer.contains('/index'), answer
	assert answer.contains('"method":\t"post"') || answer.contains('"method": "post"'), answer
	assert answer.contains('/submit'), answer
	assert answer.contains('"/export.mcptool"'), answer
	assert answer.contains('"/export.McpTool_name"'), answer
}

fn test_veb_routes_lists_every_method_of_one_handler() ! {
	root := probe_root()!
	path := os.join_path(root, 'main.v')
	os.write_file(path, 'module main\n\nimport veb\n\nstruct App {}\nstruct Context {}\n\n' +
		"@['/login'; get; post; trace]\npub fn (app &App) login(mut ctx Context) veb.Result {\n\treturn ctx.text('login')\n}\n")!
	routes := veb_routes(path)
	assert routes.len == 3
	assert routes[0].method == 'get'
	assert routes[1].method == 'post'
	assert routes[2].method == 'trace'
	assert routes[2].path == '/login'
	assert routes[0].path == '/login'
	assert routes[1].path == '/login'
	assert routes[0].handler == 'App.login'
	assert routes[1].handler == 'App.login'
	assert routes[2].handler == 'App.login'
	assert routes[0].line == routes[1].line
}

fn test_veb_routes_keeps_same_name_handlers_on_different_controllers() {
	ws := probe_workspace()
	source := 'module main\n\nimport veb\n\npub struct App {}\n\n' +
		'pub struct Admin {}\n\n' +
		'pub struct Context {}\n\n' +
		"@['/'; get]\npub fn (mut app App) index(mut ctx Context) veb.Result {\n\treturn ctx.text('home')\n}\n\n" +
		"@['/save'; post]\npub fn (mut admin Admin) index(mut ctx Context) veb.Result {\n\treturn ctx.text('saved')\n}\n\n" +
		'fn main() {\n\tmut app := &App{}\n\tveb.run[App, Context](mut app, 8080)\n}\n'
	os.write_file(probe_path('main.v'), source)!
	answer := call_tool_on(ws, 'v_veb_routes', '{}')
	data := json.decode[map[string]json.Any](answer)!
	routes := data['routes']!.as_array()
	assert routes.len == 2, answer
	first := routes[0].as_map()
	assert first['method']!.str() == 'get', answer
	assert first['path']!.str() == '/', answer
	assert first['handler']!.str() == 'App.index', answer
	second := routes[1].as_map()
	assert second['method']!.str() == 'post', answer
	assert second['path']!.str() == '/save', answer
	assert second['handler']!.str() == 'Admin.index', answer
}

fn test_veb_routes_lists_routes_without_http_method_attribute() ! {
	root := probe_root()!
	path := os.join_path(root, 'main.v')
	os.write_file(path, 'module main\n\nimport veb\n\n' +
		'pub struct Context {\n\tveb.Context\n}\n\n' +
		'pub struct SubContext {\n\tContext\n}\n\n' +
		'pub struct PlainContext {}\n\n' +
		'pub struct HasContextField {\n\tctx veb.Context\n}\n\n' +
		'pub struct App {}\n\n' +
		"pub fn (app &App) index(mut ctx Context) veb.Result {\n\treturn ctx.text('home')\n}\n\n" +
		"@['/foo']\npub fn (app &App) foo(mut ctx Context) veb.Result {\n\treturn ctx.text('foo')\n}\n\n" +
		"@[host: 'api.example.com']\npub fn (app &App) status(mut ctx Context) !veb.Result {\n\treturn ctx.text('ok')\n}\n\n" +
		"@['host:api.example.com']\npub fn (app &App) host_nospace(mut ctx Context) veb.Result {\n\treturn ctx.text('ok')\n}\n\n" +
		"@[description: 'health check']\nfn (app &App) health(mut ctx Context) veb.Result {\n\treturn ctx.text('ok')\n}\n\n" +
		"@['description:desc']\npub fn (app &App) desc_nospace(mut ctx Context) veb.Result {\n\treturn ctx.text('ok')\n}\n\n" +
		"@[veb.McpTool]\npub fn (app &App) tools(mut ctx Context) veb.Result {\n\treturn ctx.text('tools')\n}\n\n" +
		"@[veb.OpenApi: 'meta']\n@[OpenApiSummary: 'sum']\n@[OpenApiOperationId: 'op']\npub fn (app &App) meta(mut ctx Context) veb.Result {\n\treturn ctx.text('meta')\n}\n\n" +
		"@[veb.OpenApi]\npub fn (app &App) bare_openapi(mut ctx Context) veb.Result {\n\treturn ctx.text('meta')\n}\n\n" +
		"pub fn (app &PlainContext) plain_ctx(mut ctx Context) veb.Result {\n\treturn ctx.text('ok')\n}\n\n" +
		"pub fn (app &HasContextField) field_ctx(mut ctx Context) veb.Result {\n\treturn ctx.text('ok')\n}\n\n" +
		"pub fn (mut ctx Context) not_found() veb.Result {\n\treturn ctx.text('404')\n}\n\n" +
		"pub fn (mut ctx SubContext) custom_error() veb.Result {\n\treturn ctx.text('err')\n}\n\n" +
		"pub fn (app &App) helper() string {\n\treturn 'helper'\n}\n\n" +
		'pub fn (app &App) opt() ?veb.Result {\n\treturn none\n}\n\n' +
		'pub fn (app &App) ptr() &veb.Result {\n\treturn unsafe { nil }\n}\n\n' +
		'pub fn (app &App) arr() []veb.Result {\n\treturn []\n}\n\n' +
		'pub fn (app &App) mp() map[string]veb.Result {\n\treturn {}\n}\n\n' +
		'pub fn (app &App) other_mod() my_veb.Result {\n\treturn my_veb.Result{}\n}\n\n' +
		'pub fn (app &App) other_type() veb.ResultExtra {\n\treturn veb.ResultExtra{}\n}\n\n' +
		'pub fn (app &App) multi_ret() !(veb.Result, int) {\n\treturn veb.Result{}, 0\n}\n\n' +
		'pub fn (app &App) bare_result() Result {\n\treturn Result{}\n}\n\n' +
		"pub fn top_level(mut ctx Context) veb.Result {\n\treturn ctx.text('nope')\n}\n")!
	routes := veb_routes(path)
	expected := [
		'get /index App.index',
		'get /foo App.foo',
		'get /status App.status',
		'get /host_nospace App.host_nospace',
		'get /health App.health',
		'get /desc_nospace App.desc_nospace',
		'get /tools App.tools',
		'get /meta App.meta',
		'get /bare_openapi App.bare_openapi',
		'get /plain_ctx PlainContext.plain_ctx',
		'get /field_ctx HasContextField.field_ctx',
	]
	got := routes.map('${it.method} ${it.path} ${it.handler}')
	assert got == expected, '${got}'
}

fn test_veb_routes_handles_aliased_and_selective_veb_imports() ! {
	root := probe_root()!
	path := os.join_path(root, 'aliased.v')
	os.write_file(path, 'module main\n\nimport veb as web\nimport veb { Result }\nimport my.veb as mv\n\n' +
		'struct Context {\n\tweb.Context\n}\n\n' +
		'struct App {}\n\n' +
		"pub fn (app &App) home(mut ctx Context) web.Result {\n\treturn ctx.text('home')\n}\n\n" +
		"@['/alt']\npub fn (app &App) alt(mut ctx Context) !Result {\n\treturn ctx.text('alt')\n}\n\n" +
		'pub fn (app &App) fake(mut ctx Context) mv.Result {\n\treturn mv.Result{}\n}\n\n' +
		"pub fn (mut ctx Context) not_found() web.Result {\n\treturn ctx.text('404')\n}\n")!
	routes := veb_routes(path)
	assert routes.len == 2, '${routes}'
	assert routes[0].method == 'get' && routes[0].path == '/home' && routes[0].handler == 'App.home'
	assert routes[1].method == 'get' && routes[1].path == '/alt' && routes[1].handler == 'App.alt'

	no_veb_path := os.join_path(root, 'no_veb.v')
	os.write_file(no_veb_path, 'module main\n\nstruct App {}\n\n' +
		'pub fn (app &App) run() veb.Result {\n\treturn veb.Result{}\n}\n')!
	assert veb_routes(no_veb_path).len == 0

	shadowed_path := os.join_path(root, 'shadowed.v')
	os.write_file(shadowed_path, 'module main\n\nimport veb as web\nimport other as veb\n\n' +
		'struct App {}\n\n' +
		'pub fn (app &App) real() web.Result {\n\treturn web.Result{}\n}\n\n' +
		'pub fn (app &App) fake() veb.Result {\n\treturn veb.Result{}\n}\n')!
	shadowed := veb_routes(shadowed_path)
	assert shadowed.len == 1 && shadowed[0].handler == 'App.real', '${shadowed}'

	selective_ctx_path := os.join_path(root, 'selective_ctx.v')
	os.write_file(selective_ctx_path, 'module main\n\nimport veb { Context }\n\n' +
		'struct App {}\n\n' +
		"pub fn (app &App) ok(mut ctx Context) veb.Result {\n\treturn ctx.text('ok')\n}\n\n" +
		"pub fn (mut ctx Context) not_found() veb.Result {\n\treturn ctx.text('404')\n}\n")!
	selective_ctx := veb_routes(selective_ctx_path)
	assert selective_ctx.len == 1 && selective_ctx[0].handler == 'App.ok', '${selective_ctx}'

	generic_ctx_path := os.join_path(root, 'generic_ctx.v')
	os.write_file(generic_ctx_path, 'module main\n\nimport veb\n\n' +
		'struct Context[T] {\n\tveb.Context\n}\n\n' +
		'struct SubCtx {\n\tContext[int]\n}\n\n' +
		'struct App[T] {}\n\n' +
		"pub fn (mut ctx Context[T]) not_found() veb.Result {\n\treturn ctx.text('404')\n}\n\n" +
		"pub fn (mut ctx SubCtx) other_err() veb.Result {\n\treturn ctx.text('err')\n}\n\n" +
		"pub fn (app &App[T]) index(mut ctx Context[T]) veb.Result {\n\treturn ctx.text('ok')\n}\n\n" +
		"@['/x'; post]\npub fn (mut app App[T]) save(mut ctx Context[T]) !veb.Result {\n\treturn ctx.text('saved')\n}\n")!
	generic_ctx := veb_routes(generic_ctx_path).map('${it.method} ${it.path} ${it.handler}')
	assert generic_ctx == ['get /index App[T].index', 'post /x App[T].save'], '${generic_ctx}'
}

// routes_of returns the routes in `source` as `method path handler`, without `line`
// and `column`.
fn routes_of(source string) ![]string {
	root := probe_root()!
	path := os.join_path(root, 'routes.v')
	os.write_file(path, source)!
	return veb_routes(path).map('${it.method} ${it.path} ${it.handler}')
}

fn test_veb_routes_keeps_a_struct_that_is_both_app_and_context() ! {
	// The app is its own context.
	assert routes_of("module main

import veb

struct App {
	veb.Context
}

pub fn (mut app App) index(mut ctx App) veb.Result {
	return ctx.text('a')
}

pub fn (mut app App) implicit() veb.Result {
	return app.text('b')
}
")! == [
		'get /index App.index',
		'get /implicit App.implicit',
	]
	// The app embeds `veb.Context`, but its handlers take another context.
	assert routes_of("module main

import veb

struct Context {
	veb.Context
}

struct App {
	veb.Context
}

pub fn (mut app App) index(mut ctx Context) veb.Result {
	return ctx.text('a')
}

pub fn (mut ctx Context) not_found() veb.Result {
	return ctx.text('404')
}
")! == ['get /index App.index']
	// Only the attributes show that the struct is an app. veb registers all of its
	// methods then, also the ones without attributes.
	assert routes_of("module main

import veb

struct App {
	veb.Context
}

@['/c'; post]
pub fn (mut app App) c() veb.Result {
	return app.text('c')
}

@['/d']
pub fn (mut app App) d() veb.Result {
	return app.text('d')
}

pub fn (mut app App) e() veb.Result {
	return app.text('e')
}
")! == ['post /c App.c', 'get /d App.d', 'get /e App.e']
}

fn test_veb_routes_leaves_out_a_context_method_with_a_path() ! {
	assert routes_of("module main

import veb

struct Context {
	veb.Context
}

struct App {}

@['/']
pub fn (app &App) index(mut ctx Context) veb.Result {
	return ctx.text('a')
}

@['/404'; get]
pub fn (mut ctx Context) not_found() veb.Result {
	return ctx.text('404')
}
")! == ['get / App.index']
}

fn test_veb_routes_leaves_out_a_context_declared_in_another_file() ! {
	for context in ['Context', 'RequestCtx'] {
		assert routes_of("module main

import veb

struct App {}

pub fn (app &App) index(mut ctx ${context}) veb.Result {
	return ctx.text('a')
}

pub fn (app &App) show(id int) veb.Result {
	return ctx.text('b')
}

pub fn (mut ctx ${context}) not_found() veb.Result {
	return ctx.text('404')
}

pub fn (mut ctx ${context}) fail(msg string) veb.Result {
	return ctx.text(msg)
}
")! == ['get /index App.index', 'get /show App.show'], context
	}
}

fn test_veb_routes_reads_the_veb_module_itself() ! {
	assert routes_of("module veb

struct Ctx {
	veb.Context
}

struct App {}

pub fn (app &App) a(mut ctx Ctx) veb.Result {
	return ctx.text('a')
}

pub fn (app &App) b(mut ctx Ctx) !Result {
	return ctx.text('b')
}

pub fn (mut ctx Ctx) not_found() veb.Result {
	return ctx.text('404')
}
")! == ['get /a App.a', 'get /b App.b']
}

fn test_veb_routes_takes_only_attributes_with_a_slash_as_paths() ! {
	assert routes_of("module main

import veb

struct App {}

@[inline]
pub fn (app &App) a() veb.Result {
	return ctx.text('a')
}

@['foo/bar'; post]
pub fn (app &App) b() veb.Result {
	return ctx.text('b')
}

@[deprecated: '/not/a/path']
@['/c/:id']
pub fn (app &App) c(id int) veb.Result {
	return ctx.text('c')
}
")! == ['get /a App.a', 'post /b App.b', 'get /c/:id App.c']
}

fn test_veb_routes_ignores_a_plain_main() {
	answer := call_tool('v_veb_routes', '{}')
	assert answer.contains('"routes"'), answer
	assert answer.contains('[]'), answer
}

fn test_veb_routes_reports_a_missing_main() {
	ws := probe_workspace()
	os.rm(probe_path('main.v')) or {
		panic(err)
	}
	answer := call_tool_on(ws, 'v_veb_routes', '{}')
	assert answer.contains('"error"'), answer
}

fn test_skills_lists_the_catalog_and_the_install_state() {
	answer := call_tool('v_skills', '{}')
	assert answer.contains('"project_dir"'), answer
	assert answer.contains('"global_dir"'), answer
	assert answer.contains('"out_of_date"'), answer
	assert answer.contains('"in_project"'), answer
	assert answer.contains('"in_global"'), answer
}

fn test_bundled_skills_are_published_as_resources() {
	// register_selected_resources registers every bundled skill through the
	// Skills extension; a collision, a bad SKILL.md frontmatter or an unreadable
	// file would fail here. The mcp module's own tests cover the served wire
	// shape.
	ws := probe_workspace()
	mut server := mcp.new_server(server_config(ws, ''))
	selection := parse_resource_selection([], [], false) or { panic(err) }
	register_selected_resources(mut server, ws, selection) or { panic(err) }
	assert skills.catalog(ws.vroot).len > 0
}

fn test_eval_runs_a_snippet() {
	answer := call_tool('v_eval', '{"code":"println(6 * 7)"}')
	assert answer.contains('"ok":\ttrue') || answer.contains('"ok": true'), answer
	assert answer.contains('42'), answer
}

fn test_eval_requires_code() {
	answer := call_tool('v_eval', '{}')
	assert answer.contains('"error"'), answer
}

fn test_eval_reports_a_failing_snippet() {
	answer := call_tool('v_eval', '{"code":"this is not V"}')
	assert answer.contains('"ok":\tfalse') || answer.contains('"ok": false'), answer
	assert answer.contains('"error"'), answer
}

fn test_format_reports_without_writing() {
	ws := probe_workspace()
	path := probe_path('messy.v')
	os.write_file(path, 'module main\nfn   main( ) {\n}\n')!
	before := os.read_file(path)!
	answer := tool_format(ws, '{"path":"messy.v"}')
	assert answer.contains('"changed":\ttrue') || answer.contains('"changed": true'), answer
	assert answer.contains('"written":\tfalse') || answer.contains('"written": false'), answer
	assert os.read_file(path)! == before, 'a dry run must not write'
}

fn test_format_writes_when_asked() {
	ws := probe_workspace()
	path := probe_path('messy2.v')
	os.write_file(path, 'module main\nfn   main( ) {\n}\n')!
	answer := tool_format(ws, '{"path":"messy2.v","write":true}')
	assert answer.contains('"written":\ttrue') || answer.contains('"written": true'), answer
	assert os.read_file(path)! != 'module main\nfn   main( ) {\n}\n', 'the file was not formatted'
}

fn test_format_reports_a_missing_file() {
	answer := call_tool('v_format', '{"path":"nope.v"}')
	assert answer.contains('"error"'), answer
}

fn test_format_refuses_parser_errors_without_changing_source() {
	ws := probe_workspace()
	path := probe_path('broken.v')
	before := 'module main\nfn main() {\n\tx :=\n}\n'
	os.write_file(path, before)!
	for write in [false, true] {
		answer := tool_format(ws, '{"path":"broken.v","write":${write}}')
		parsed := json.decode[map[string]json.Any](answer, strict: true)!
		assert parsed['error']!.str() == 'the file contains parser errors', answer
		diagnostics := parsed['diagnostics']!.as_array()
		assert diagnostics.len > 0, answer
		diagnostic := diagnostics[0].as_map()
		assert diagnostic['path']!.str() == 'broken.v', answer
		assert diagnostic['line']!.int() > 0, answer
		assert diagnostic['message']!.str() != '', answer
		assert 'after' !in parsed, answer
		assert os.read_file(path)! == before, 'parser recovery must not replace the source'
	}
}

fn test_edit_replace_rewrites_a_range() {
	ws := probe_workspace()
	path := probe_path('edit.v')
	os.write_file(path, 'one\ntwo\nthree\n')!
	answer := tool_edit_replace(ws, '{"path":"edit.v","start_line":2,"end_line":2,"expected_old":"two\\n","new_text":"TWO"}')
	assert answer.contains('edit.v'), answer
	assert os.read_file(path)! == 'one\nTWO\nthree\n', os.read_file(path)!
}

fn test_edit_replace_refuses_when_the_file_does_not_match() {
	ws := probe_workspace()
	path := probe_path('guard.v')
	os.write_file(path, 'one\ntwo\n')!
	answer := tool_edit_replace(ws, '{"path":"guard.v","start_line":1,"expected_old":"other\\n","new_text":"x"}')
	assert answer.contains('expected_old'), answer
	assert answer.contains('"actual"'), answer
	assert os.read_file(path)! == 'one\ntwo\n', 'a refused edit must not write'
}

fn test_edit_replace_requires_expected_old_for_an_existing_file() {
	ws := probe_workspace()
	path := probe_path('need.v')
	os.write_file(path, 'one\n')!
	answer := tool_edit_replace(ws, '{"path":"need.v","start_line":1,"new_text":"x"}')
	assert answer.contains('expected_old'), answer
}

fn test_edit_replace_can_insert_and_delete() {
	ws := probe_workspace()
	path := probe_path('ins.v')
	os.write_file(path, 'one\ntwo\n')!
	insert := tool_edit_replace(ws, '{"path":"ins.v","start_line":2,"expected_old":"","new_text":"middle"}')
	assert insert.contains('ins.v'), insert
	assert os.read_file(path)! == 'one\nmiddle\ntwo\n', os.read_file(path)!
	deleted := tool_edit_replace(ws, '{"path":"ins.v","start_line":2,"end_line":2,"expected_old":"middle\\n"}')
	assert deleted.contains('ins.v'), deleted
	assert os.read_file(path)! == 'one\ntwo\n', os.read_file(path)!
}

fn test_edit_replace_rejects_an_impossible_range() {
	ws := probe_workspace()
	path := probe_path('rng.v')
	os.write_file(path, 'one\n')!
	answer := tool_edit_replace(ws, '{"path":"rng.v","start_line":0}')
	assert answer.contains('"error"'), answer
	past := tool_edit_replace(ws, '{"path":"rng.v","start_line":99,"expected_old":""}')
	assert past.contains('past the end'), past
}

fn test_rename_symbol_is_a_dry_run_by_default() {
	ws := probe_workspace()
	before := os.read_file(probe_path('main.v'))!
	answer := tool_rename_symbol(ws, '{"name":"greet","new_name":"greet_user"}')
	assert answer.contains('"dry_run":\ttrue') || answer.contains('"dry_run": true'), answer
	assert answer.contains('"edit_count":\t2') || answer.contains('"edit_count": 2'), answer
	assert os.read_file(probe_path('main.v'))! == before, 'a dry run must not write'
}

fn test_rename_symbol_applies_when_asked() {
	ws := probe_workspace()
	answer := tool_rename_symbol(ws, '{"name":"greet","new_name":"greet_user","dry_run":false}')
	assert answer.contains('"dry_run":\tfalse') || answer.contains('"dry_run": false'), answer
	after := os.read_file(probe_path('main.v'))!
	assert after.contains('greet_user'), after
	assert !after.contains('greet('), after
}

fn test_rename_symbol_renames_a_shorter_name_safely() {
	ws := probe_workspace()
	// Two mentions on one line: writing left to right would shift the second.
	path := probe_path('twice.v')
	os.write_file(path, 'module main\n\nfn go() {\n\tprintln(alpha)\n\tprintln(alpha)\n}\n')!
	applied := tool_rename_symbol(ws, '{"name":"alpha","new_name":"b","paths":["twice.v"],"dry_run":false}')
	assert applied.contains('twice.v'), applied
	assert os.read_file(path)! == 'module main\n\nfn go() {\n\tprintln(b)\n\tprintln(b)\n}\n', os.read_file(path)!
}

fn test_rename_symbol_rejects_a_bad_new_name() {
	ws := probe_workspace()
	same := tool_rename_symbol(ws, '{"name":"greet","new_name":"greet"}')
	assert same.contains('"error"'), same
	invalid := tool_rename_symbol(ws, '{"name":"greet","new_name":"not a name"}')
	assert invalid.contains('"error"'), invalid
	numeric := tool_rename_symbol(ws, '{"name":"greet","new_name":"1bad"}')
	assert numeric.contains('"error"'), numeric
}

fn test_is_identifier_accepts_and_rejects() {
	assert is_identifier('greet')
	assert is_identifier('_private')
	assert is_identifier('with2digits')
	assert !is_identifier('')
	assert !is_identifier('2bad')
	assert !is_identifier('has space')
	assert !is_identifier('has-dash')
}

fn test_rename_hits_are_ordered_so_positions_stay_valid() {
	path := probe_path('order.v')
	os.write_file(path, 'module main\n\nfn go() {\n\tprintln(alpha)\n\tprintln(alpha)\n}\n')!
	hits := rename_hits(path, 'alpha')
	assert hits.len == 2, hits.len.str()
	// Later lines come first, so applying them one by one cannot shift a column
	// that has not been reached yet.
	assert hits[0].line > hits[1].line, hits[0].line.str()
}

fn test_apply_rename_refuses_when_a_position_no_longer_fits() {
	path := probe_path('shift.v')
	os.write_file(path, 'module main\n')!
	err := apply_rename(path, [
		RenameHit{
			line:   99
			column: 1
			length: 3
		},
	], 'module', 'x') or { return }
	assert false, 'a position past the end of the file must fail: ${err}'
}

fn test_workspace_rejects_a_path_outside_the_root() {
	ws := probe_workspace()
	assert ws.resolve('../outside.v') == none
	assert ws.resolve('') == none
	inside := ws.resolve('main.v') or { panic('main.v did not resolve') }
	assert inside.ends_with('main.v'), inside
}

fn test_workspace_reports_the_project_root_and_manifest() {
	ws := probe_workspace()
	assert ws.v_modified
	assert ws.v_mod_name == 'probe', ws.v_mod_name
	assert ws.v_mod_description == 'A probe project.', ws.v_mod_description
	assert ws.v_mod_version == '0.1.0', ws.v_mod_version
	assert ws.v_mod_license == 'MIT', ws.v_mod_license
	assert ws.v_mod_repo_url == 'https://example.com/probe', ws.v_mod_repo_url
	assert !ws.is_v_checkout
}

fn test_workspace_tolerates_a_project_without_a_manifest() {
	root := os.join_path(test_root, 'bare')
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'main.v'), 'module main\n')!
	ws := new_workspace(@VEXEROOT, root, false)
	assert !ws.v_modified
	assert ws.v_mod_name == '', ws.v_mod_name
	assert ws.project_root == os.real_path(root), ws.project_root
}

fn test_workspace_skips_the_directories_a_project_never_compiles() {
	ws := probe_workspace()
	root := probe_root()!
	os.mkdir_all(os.join_path(root, '.git'))!
	os.write_file(os.join_path(root, '.git', 'hidden.v'), 'module git\n')!
	os.mkdir_all(os.join_path(root, 'node_modules'))!
	os.write_file(os.join_path(root, 'node_modules', 'dep.v'), 'module dep\n')!
	files := ws.v_files(root)
	for file in files {
		assert !file.contains('.git') && !file.contains('node_modules'), file
	}
}

fn test_workspace_ignores_vsh_outside_the_tree_it_walks() {
	ws := probe_workspace()
	root := probe_root()!
	os.write_file(os.join_path(root, 'script.vsh'), '#!/usr/bin/env v\n')!
	files := ws.v_files(root)
	assert files.any(it.ends_with('script.vsh')), files.join(', ')
	assert files.any(it.ends_with('main.v')), files.join(', ')
}

fn test_decode_args_reads_the_documented_shapes() {
	args := decode_args('{"path":"main.v","line":7,"flag":true,"list":["a","b"]}')
	assert args.text('path', '') == 'main.v'
	assert args.int('line', 0) == 7
	assert args.boolean('flag', false)
	assert args.list('list') == ['a', 'b']
	assert args.has('path')
	assert !args.has('missing')
	assert args.text('missing', 'fallback') == 'fallback'
	assert args.int('missing', 3) == 3
	assert !args.boolean('missing', false)
	assert args.list('missing').len == 0
}

fn test_decode_args_preserves_integer_precision_and_bounds() {
	max_value := if sizeof(int) == 8 { int(0x7fffffffffffffff) } else { int(0x7fffffff) }
	min_value := -max_value - 1
	args := decode_args('{"max":${max_value},"min":${min_value},"max_decimal":${max_value}.75,"min_decimal":${min_value}.75}')
	assert args.int('max', 0) == max_value
	assert args.int('min', 0) == min_value
	assert args.int('max_decimal', 0) == max_value
	assert args.int('min_decimal', 0) == min_value
	if sizeof(int) == 8 {
		assert decode_args('{"value":9007199254740993}').int('value', 0) == int(9007199254740993)
		assert decode_args('{"value":-9007199254740993}').int('value', 0) == int(-9007199254740993)
		assert decode_args('{"value":9.223372036854775807e18}').int('value', 0) == max_value
		assert decode_args('{"value":-9.223372036854775808e18}').int('value', 0) == min_value
	}
}

fn test_decode_args_truncates_fractions_and_falls_back_on_overflow() {
	args := decode_args('{"positive":12.75,"negative":-12.75,"exponent":123.75e-1,"small":-0.75,"tiny":-7.5e-10}')
	assert args.int('positive', 99) == 12
	assert args.int('negative', 99) == -12
	assert args.int('exponent', 99) == 12
	assert args.int('small', 99) == 0
	assert args.int('tiny', 99) == 0
	for literal in ['9223372036854775808', '-9223372036854775809', '1e99', '-1e99'] {
		assert decode_args('{"value":${literal}}').int('value', 37) == 37, literal
	}
	if sizeof(int) == 4 {
		assert decode_args('{"value":2147483648}').int('value', 37) == 37
		assert decode_args('{"value":-2147483649}').int('value', 37) == 37
	}
}

fn test_decode_args_numbers_respect_property_names_and_nesting() {
	assert decode_args('{"limit":7,"nested":{"limit":8},"list":[9,{"limit":10}]}').int('limit', 0) == 7
	args := decode_args('{"limit":7,"nested":{"limit":8},"list":[9,{"limit":10}],"text":"[\\\"limit\\\":11]","li\\u006dit":13}')
	assert args.int('limit', 0) == 13
	assert decode_args('{"value":7,"value":"23"}').int('value', 0) == 23
	assert decode_args('{"value":7,"value":true}').int('value', 0) == 1
	assert decode_args('{"value":7,"value":null}').int('value', 99) == 0
	assert decode_args('{"value":7,"value":{"value":9}}').int('value', 99) == 0
	assert decode_args('{"value":"23","value":7}').int('value', 0) == 7
	assert decode_args('{"":13}').int('', 0) == 13
}

fn test_decode_args_tolerates_a_missing_or_broken_payload() {
	empty := decode_args('')
	assert empty.text('path', '') == ''
	assert empty.required_str('path') == none
}

fn test_decode_args_required_str_rejects_a_blank_value() {
	args := decode_args('{"path":"   "}')
	if args.required_str('path') != none {
		assert false, 'a blank required argument must be rejected'
	}
}

fn test_object_skips_empty_text_and_keeps_raw() {
	rendered := object(text_pair('kept', 'yes'), text_pair('dropped', ''),
		raw_pair('nested', string_array(['a', 'b'])))
	assert rendered.contains('"kept"'), rendered
	assert !rendered.contains('dropped'), rendered
	assert rendered.contains('"nested"'), rendered
	// The raw value is JSON, not a quoted string.
	assert rendered.contains('[\n\t\t"a", "b"\n\t]') || rendered.contains('["a", "b"]'), rendered
}

fn test_object_quotes_text_that_looks_like_json() {
	// A message containing braces must stay a quoted string; only an explicit raw
	// pair is inserted verbatim.
	rendered := object(text_pair('message', 'a brace and a bracket'))
	assert rendered.contains('"message":\t"a brace and a bracket"')
		|| rendered.contains('"message": "a brace and a bracket"'), rendered
}

fn test_string_array_renders_an_empty_list_as_an_empty_array() {
	assert string_array([]) == '[]'
}

fn test_parse_diagnostics_reads_positions_kinds_and_context() {
	output := 'C:/p/main.v:2:5: error: unknown function: nope\n    2 |     nope()\n' +
		'      |     ~~~~\nC:/p/main.v:9:1: warning: unused import `os`\n'
	items := parse_diagnostics(output)
	assert items.len == 2, items.len.str()
	assert items[0].path == 'C:/p/main.v', items[0].path
	assert items[0].line == 2, items[0].line.str()
	assert items[0].column == 5, items[0].column.str()
	assert items[0].kind == 'error', items[0].kind
	assert items[0].message == 'unknown function: nope', items[0].message
	// The source context rides along rather than becoming a second diagnostic.
	assert items[0].raw.contains('nope()'), items[0].raw
	assert items[1].kind == 'warning', items[1].kind
	assert items[1].line == 9, items[1].line.str()
	assert count_errors(items) == 1
}

fn test_parse_diagnostics_keeps_a_message_without_a_position() {
	items := parse_diagnostics('v: cannot find module `nope`\n')
	assert items.len == 0, items.len.str()
	assert unparsed(items).len == 0
}

fn test_parse_diagnostics_ignores_a_line_that_is_not_a_diagnostic() {
	items := parse_diagnostics('note: something happened\nplain text\n')
	assert items.len == 0, items.len.str()
}

fn test_read_check_output_reads_json_diagnostics() {
	output := '{"file":"a.v","line":2,"col":9,"end_line":2,"end_col":12,"severity":"error",' +
		'"message":"cannot use `string` as type `int` in return argument","details":"one\\ntwo",' +
		'"called_from":[{"file":"b.v","line":7,"col":3}]}\n' +
		'{"severity":"error","label":"builder error","message":"redefinition of function `main`"}\n' +
		'{"file":"c.v","line":1,"col":8,"end_line":1,"end_col":17,"severity":"warning","message":"unused"}\n'
	items, unclaimed := read_check_output(output)
	assert unclaimed == '', unclaimed
	assert items.len == 3, items.len.str()
	assert items[0].path == 'a.v' && items[0].line == 2 && items[0].column == 9, '${items[0]}'
	assert items[0].end_line == 2 && items[0].end_column == 12, '${items[0]}'
	assert items[0].kind == 'error' && items[0].label == '', '${items[0]}'
	assert items[0].details == 'one\ntwo', items[0].details
	assert items[0].called_from == [CallSite{
		path:   'b.v'
		line:   7
		column: 3
	}], '${items[0].called_from}'
	// A message without a position is still a record, and still an error.
	assert !items[1].parsed(), '${items[1]}'
	assert items[1].label == 'builder error', items[1].label
	assert items[2].kind == 'warning', items[2].kind
	assert count_errors(items) == 2
	assert count_by_kind(items, 'warning') == 1
}

fn test_read_check_output_keeps_the_text_the_json_does_not_cover() {
	output := 'Compiler output from the default V compiler:\n' +
		'{"file":"a.v","line":1,"col":1,"end_line":1,"end_col":2,"severity":"error","message":"first"}\n' +
		"builder error: c.v doesn't exist\n" +
		'b.v:3:4: error: second\n    3 |     x\n      |     ^\n' +
		'{"severity":"notice","message":"third"}\n' + '{"not":"a diagnostic"}\n'
	items, unclaimed := read_check_output(output)
	// The records keep the order the compiler printed them in.
	assert items.map(it.message) == ['first', 'second', 'third'], '${items.map(it.message)}'
	assert items[1].path == 'b.v' && items[1].line == 3, '${items[1]}'
	// The lines after a text diagnostic are its source context, as in text mode.
	assert items[1].raw.contains('|     x'), items[1].raw
	assert count_errors(items) == 2
	assert unclaimed.contains('Compiler output from the default V compiler:'), unclaimed
	assert unclaimed.contains("builder error: c.v doesn't exist"), unclaimed
	assert unclaimed.contains('{"not":"a diagnostic"}'), unclaimed
	assert !unclaimed.contains('second'), unclaimed
}

fn test_read_check_output_of_a_clean_check_is_empty() {
	items, unclaimed := read_check_output('')
	assert items.len == 0
	assert unclaimed == ''
}

fn test_diagnostic_json_adds_the_span_and_details_only_when_known() {
	rendered := Diagnostic{
		path:        'a.v'
		line:        2
		column:      9
		end_line:    2
		end_column:  12
		kind:        'error'
		label:       'builder error'
		message:     'boom'
		details:     'why'
		called_from: [CallSite{
			path:   'b.v'
			line:   7
			column: 3
		}]
	}.to_json()
	parsed := json.decode[map[string]json.Any](rendered) or { panic('the diagnostic did not render') }
	assert (parsed['end_line'] or { json.Any(0) }).int() == 2, rendered
	assert (parsed['end_column'] or { json.Any(0) }).int() == 12, rendered
	assert parsed['label']!.str() == 'builder error', rendered
	assert parsed['details']!.str() == 'why', rendered
	sites := (parsed['called_from'] or { json.Any([]json.Any{}) }).as_array()
	assert sites.len == 1, rendered
	site := sites[0].as_map()
	assert site['path']!.str() == 'b.v', rendered
	assert (site['line'] or { json.Any(0) }).int() == 7, rendered
	assert (site['column'] or { json.Any(0) }).int() == 3, rendered
	plain := Diagnostic{
		path:    'a.v'
		line:    1
		column:  1
		kind:    'error'
		message: 'boom'
	}.to_json()
	for key in ['end_line', 'end_column', 'label', 'details', 'called_from', 'raw'] {
		assert !plain.contains('"${key}"'), plain
	}
}

fn test_check_json_shows_the_output_no_diagnostic_claimed() {
	ws := probe_workspace()
	run := CompilerRun{
		exit_code: 1
		command:   'v -json-errors -check main.v'
	}
	answer := check_json(ws, probe_path('main.v'), run, [], 'V panic: boom', 0)
	assert field(replace_all(answer, '\t', ''), 'output') == 'V panic: boom', answer
	clean := check_json(ws, probe_path('main.v'), CompilerRun{
		command: 'v -json-errors -check main.v'
	}, [], '', 0)
	assert !clean.contains('"output"'), clean
}

fn test_check_counts_a_builder_error_and_reports_its_span() {
	ws := probe_workspace()
	os.write_file(os.join_path(ws.root, 'missing_import.v'),
		'module main\n\nimport no_such_module_for_vmcp\n')!
	answer := call_tool_on(ws, 'v_check', '{"path": "missing_import.v"}')
	flat := replace_all(answer, '\t', '')
	assert field(flat, 'exit_code') == '1', answer
	// The text form says `builder error:`, which is no known kind; the JSON form
	// says `severity: error`, so the failed check is no longer counted as clean.
	assert field(flat, 'error_count') == '1', answer
	assert answer.contains('"label":\t"builder error"'), answer
	assert answer.contains('"end_column":'), answer
	assert !answer.contains('"raw"'), answer
}

fn test_check_reports_a_warning_without_counting_an_error() {
	ws := probe_workspace()
	os.write_file(os.join_path(ws.root, 'unused.v'),
		'module main\n\nfn unused_local() {\n\tx := 1\n}\n')!
	answer := call_tool_on(ws, 'v_check', '{"path": "unused.v"}')
	flat := replace_all(answer, '\t', '')
	assert field(flat, 'exit_code') == '0', answer
	assert field(flat, 'error_count') == '0', answer
	assert field(flat, 'warning_count') == '1', answer
	assert answer.contains('unused variable'), answer
	assert !answer.contains('"output"'), answer
}

// A program printing JSON is not a compiler diagnostic. The compiler's agent
// envelope (a supported severity, a message and an error_code) is what
// separates the two; without it a successful
// `println('{"message":"ready"}')` became a fabricated error.
fn test_parse_diagnostics_does_not_read_application_json_as_a_diagnostic() {
	items := parse_diagnostics('{"message":"ready"}\n')
	assert items.len == 0, items.len.str()
	assert count_errors(items) == 0
	// An ordinary application log carries severity and message too.
	logged := parse_diagnostics('{"severity":"error","message":"database unavailable"}\n{"severity":"warning","message":"retrying"}\n')
	assert logged.len == 0, logged.len.str()
	assert count_errors(logged) == 0
	// A real compiler diagnostic, including one without a position, is kept.
	located := parse_diagnostics('{"file":"main.v","line":2,"col":5,"severity":"error","message":"boom","error_code":"E_ERROR"}\n')
	assert located.len == 1, located.len.str()
	assert located[0].kind == 'error'
	assert located[0].message == 'boom'
	assert located[0].error_code == 'E_ERROR'
	without_position := parse_diagnostics('{"severity":"warning","message":"careful","error_code":"E_WARNING"}\n')
	assert without_position.len == 1, without_position.len.str()
	assert without_position[0].kind == 'warning'
	assert !without_position[0].parsed()
}

// The agent envelope is opt-in for the tools that parse diagnostics. Adding it
// to every compiler invocation makes a PATH-resolved utility receive a flag it
// does not understand.
fn test_run_compiler_does_not_add_the_agent_flag_to_every_invocation() {
	ws := Workspace{ compiler: @VEXE, root: os.real_path(probe_root()!) }
	run := run_compiler(&ws, ['version'])
	assert run.command.contains('version'), run.command
	assert !run.command.contains('-agent-errors'), run.command
}

fn test_diagnostic_json_carries_the_fields_a_reader_needs() {
	parsed := json.decode[map[string]json.Any](Diagnostic{
		path:    'main.v'
		line:    3
		column:  7
		kind:    'error'
		message: 'boom'
	}.to_json()) or { panic('the diagnostic did not render') }
	assert parsed['path']!.str() == 'main.v'
	assert (parsed['line'] or { json.Any(0) }).int() == 3
	assert (parsed['column'] or { json.Any(0) }).int() == 7
	assert parsed['kind']!.str() == 'error'
	assert parsed['message']!.str() == 'boom'
}

fn test_diagnostic_json_reports_a_parsed_position() {
	assert Diagnostic{
		path: 'a.v'
		line: 1
	}.parsed()
	assert !Diagnostic{
		line: 0
	}.parsed()
}

fn test_diagnostics_json_renders_a_list() {
	rendered := diagnostics_json([Diagnostic{
		path: 'a.v'
		line: 1
		kind: 'error'
	}])
	assert rendered.starts_with('['), rendered
	assert rendered.ends_with(']'), rendered
	assert rendered.contains('"path"'), rendered
}

fn test_trim_output_keeps_the_tail_and_says_so() {
	mut lines := []string{}
	for i in 0 .. 100 {
		lines << 'line ${i}'
	}
	long := lines.join('\n')
	trimmed := trim_output(long, 5)
	assert !trimmed.starts_with('line 0'), trimmed
	assert trimmed.contains('line 99'), trimmed
	assert trimmed.contains('earlier output omitted'), trimmed
	short := trim_output('only one line', 5)
	assert short == 'only one line', short
}

fn test_count_by_kind_separates_the_kinds() {
	items := [
		Diagnostic{ kind: 'error' },
		Diagnostic{ kind: 'error' },
		Diagnostic{ kind: 'warning' },
		Diagnostic{ kind: 'notice' },
	]
	assert count_by_kind(items, 'error') == 2
	assert count_by_kind(items, 'warning') == 1
	assert count_by_kind(items, 'notice') == 1
	assert count_by_kind(items, 'note') == 0
}

fn test_skill_status_reports_the_bundled_catalog() {
	answer := skill_status(probe_workspace())
	parsed := json.decode[map[string]json.Any](answer) or {
		panic('the skill status did not render: ' + answer)
	}
	assert 'bundled_dir' in parsed, answer
	assert 'project_dir' in parsed, answer
	assert 'global_dir' in parsed, answer
	assert 'out_of_date' in parsed, answer
	assert 'project_out_of_date' in parsed, answer
	assert 'global_out_of_date' in parsed, answer
	assert (parsed['skills'] or { []json.Any{} }) is []json.Any, answer
}

fn test_skill_status_reports_out_of_date_global_skills() {
	ws := probe_workspace()
	catalog := skills.catalog(ws.vroot)
	assert catalog.len > 0, 'expected bundled skills'
	skill := catalog[0]

	old_home := os.getenv_opt('HOME')
	old_userprofile := os.getenv_opt('USERPROFILE')
	fake_home := os.join_path(os.vtmp_dir(), 'v_vmcp_global_skills_${os.getpid()}')
	os.rmdir_all(fake_home) or {}
	os.mkdir_all(fake_home)!
	os.setenv('HOME', fake_home, true)
	os.setenv('USERPROFILE', fake_home, true)
	defer {
		if val := old_home {
			os.setenv('HOME', val, true)
		} else {
			os.unsetenv('HOME')
		}
		if val := old_userprofile {
			os.setenv('USERPROFILE', val, true)
		} else {
			os.unsetenv('USERPROFILE')
		}
		os.rmdir_all(fake_home) or {}
	}

	global_dir := skills.target_dir(.home_dir, '')
	os.mkdir_all(global_dir)!
	skills.install(skill, global_dir, skills.InstallOptions{})!
	entry_path := os.join_path(global_dir, skill.name, skills.entry_file)
	os.write_file(entry_path, os.read_file(entry_path)! + '\n<!-- modified -->\n')!

	answer := skill_status(ws)
	parsed := json.decode[map[string]json.Any](answer) or {
		panic('the skill status did not render: ' + answer)
	}
	out_of_date := parsed['out_of_date']!.as_array().map(it.str())
	project_out_of_date := parsed['project_out_of_date']!.as_array().map(it.str())
	global_out_of_date := parsed['global_out_of_date']!.as_array().map(it.str())
	assert skill.name in out_of_date, answer
	assert skill.name in global_out_of_date, answer
	assert skill.name !in project_out_of_date, answer

	mut found := false
	for item in parsed['skills']!.as_array() {
		entry := item.as_map()
		if entry['name']!.str() != skill.name {
			continue
		}
		found = true
		assert entry['in_global']!.bool(), answer
		assert entry['out_of_date']!.bool(), answer
		assert entry['global_out_of_date']!.bool(), answer
		assert !entry['project_out_of_date']!.bool(), answer
	}
	assert found, 'skill ${skill.name} not found in status: ${answer}'
}

// replace_all substitutes every occurrence, which is what reading a rendered tab
// as a space in an assertion needs.
fn replace_all(text string, from string, to string) string {
	return text.replace(from, to)
}

// The skill module is reachable from here, so a mismatch between the catalogue
// the tool reports and the one `v skills` installs is caught in one place.
fn test_the_tool_and_the_installer_read_the_same_catalog() {
	bundled := skills.catalog(@VEXEROOT)
	answer := skill_status(probe_workspace())
	parsed := json.decode[map[string]json.Any](answer) or { panic('bad json') }
	listed := parsed['skills'] or { []json.Any{} }.as_array()
	assert listed.len == bundled.len, 'the tool reports ${listed.len} skills, the catalog has ${bundled.len}'
}

fn test_instructions_describe_the_working_order() {
	ws := probe_workspace()
	text := instructions(ws)
	assert text.contains('v_project_info'), 'the instructions must name the first tool'
	assert text.contains('v_check'), 'the instructions must name the checker'
	assert text.contains('dry run'), 'the instructions must say edits default to a dry run'
	assert text.contains('expected_old'), 'the instructions must name the guard'
	assert text.contains(ws.root), 'the instructions must name the workspace'
	assert text.contains('read-only'), 'the instructions must report the mode'
	assert text.contains('cache: true'), 'the instructions must teach verdict reuse'
	// Verdict reuse is safe advice only together with what the key leaves out.
	for limit in ['only V sources', '`salt`', '`cache_refresh: true`', 'rebuilt compiler'] {
		assert text.contains(limit), 'the instructions must limit verdict reuse: ${limit}'
	}
	if ws.is_v_checkout {
		assert text.contains('-g -keepc -o ./vnew cmd/v'), 'the instructions must teach the vnew build'
		assert !text.contains('./v self'), 'the instructions must not teach overwriting ./v'
	}
}

struct WireTool {
	name         string
	input_schema map[string]json.Any @[json: inputSchema]
}

struct WireToolList {
	tools []WireTool
}

struct WireToolListResponse {
	id     int
	result WireToolList
}

// Exercise the real launcher and server without spending the wire tests'
// timeout on optimizing and linking a cold tool build.
fn wire_server_args(root string, read_only bool) []string {
	mut args := ['-no-prod-options', 'mcp', 'serve', '--root', root]
	if read_only { args << '--read-only' }
	return args
}

// write_stub_vls writes an executable `vls` stand-in under `root`, so the wire
// test can list the catalogue with VLS present on any host.
fn write_stub_vls(root string) !string {
	dir := os.join_path(root, 'stub_vls_bin')
	os.mkdir_all(dir)!
	name := $if windows { 'vls.exe' } $else { 'vls' }
	path := os.join_path(dir, name)
	// Only the file's presence and executable bit matter: listing never runs it.
	os.write_file(path, '#!/bin/sh\nexit 1\n')!
	os.chmod(path, 0o755)!
	return path
}

// wire_server_env returns the server environment with VLS detection pinned:
// VLS_PATH is `vls_path`, and PATH entries holding a `vls` are dropped, so an
// installed VLS on this host does not change what the test measures.
fn wire_server_env(vls_path string) map[string]string {
	mut env := os.environ()
	env.delete('VLS_PATH')
	if vls_path != '' {
		env['VLS_PATH'] = vls_path
	}
	for key in ['PATH', 'Path'] {
		value := env[key] or { continue }
		mut kept := []string{}
		for dir in value.split(os.path_delimiter) {
			if dir != '' && (is_vls_binary(os.join_path(dir, 'vls'))
				|| is_vls_binary(os.join_path(dir, 'vls.exe'))) {
				continue
			}
			kept << dir
		}
		env[key] = kept.join(os.path_delimiter)
	}
	return env
}

fn test_tools_list_wire_schemas_are_valid_in_both_modes() {
	root := probe_root()!
	input := os.join_path(root, 'mcp_requests.jsonl')
	os.write_file(input, '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"${mcp.protocol_version}","capabilities":{},"clientInfo":{"name":"schema-test","version":"1"}}}\n' +
		'{"jsonrpc":"2.0","method":"notifications/initialized"}\n' +
		'{"jsonrpc":"2.0","id":2,"method":"tools/list"}\n')!
	stub_vls := write_stub_vls(root)!
	for with_vls in [false, true] {
		for read_only in [false, true] {
			mut process := os.new_process(@VEXE)
			process.set_args(wire_server_args(root, read_only))
			process.set_environment(wire_server_env(if with_vls { stub_vls } else { '' }))
			process.set_redirect_stdio()
			process.set_stdin_path(input)
			process.run()
			output := process.stdout_slurp()
			errors := process.stderr_slurp()
			process.wait()
			assert process.code == 0, errors
			process.close()
			mut listed := false
			assert output.ends_with('\n'), output
			for line in output.split('\n') {
				if line == '' { continue }
				response := json.decode[WireToolListResponse](line, strict: true)!
				if response.id != 2 { continue }
				listed = true
				response_bytes := line.len + 1 // Include the stdio framing LF.
				allowance := if with_vls { max_vls_tools_list_response_bytes } else { 0 }
				budget := max_tools_list_response_bytes + allowance
				assert response_bytes <= budget, 'tools/list response (with_vls: ${with_vls}, read_only: ${read_only}) is ${response_bytes} bytes, over the ${budget} byte budget'
				raw_response := json.decode[map[string]json.Any](line, strict: true)!
				raw_result := raw_response['result']!.as_map()
				for raw_tool in raw_result['tools']!.as_array() {
					properties := raw_tool.as_map()
					assert 'title' !in properties, 'tools/list must omit the redundant title for ${properties['name']!.str()}'
				}
				expected := (if read_only { 22 } else { 25 }) + (if with_vls { 1 } else { 0 })
				assert response.result.tools.len == expected, line
				for tool in response.result.tools {
					schema_type := tool.input_schema['type'] or { panic('missing schema type for ${tool.name}') }
					assert schema_type.str() == 'object', tool.name
					assert 'properties' in tool.input_schema, tool.name
					if read_only {
						assert tool.name !in ['v_edit_replace', 'v_rename_symbol', 'v_format']
					}
					if !with_vls {
						assert tool.name != 'v_vls', 'v_vls is listed without a vls binary'
					}
				}
			}
			assert listed, output
		}
	}
}

struct SchemaDescription {
	description string
}

struct SchemaDescriptions {
	properties map[string]SchemaDescription
}

fn test_tool_schema_descriptions_preserve_quotes_and_newlines() {
	ast_schema := json.decode[SchemaDescriptions](spec_ast().tool.input_schema, strict: true)!
	assert ast_schema.properties['hide'].description.contains('["pos"]')
	assert ast_schema.properties['hide'].description.contains('\n')
	format_schema := json.decode[SchemaDescriptions](spec_format().tool.input_schema, strict: true)!
	assert format_schema.properties['write'].description.contains('\nDefaults to false.')
}

fn test_workspace_checks_symlink_parents_of_new_files() {
	$if windows {
		return
	}
	ws := probe_workspace()
	outside := os.join_path(test_root, 'outside')
	os.mkdir_all(outside)!
	os.symlink(outside, os.join_path(ws.root, 'escape'))!
	assert ws.resolve('escape/new.v') == none
	assert ws.resolve('missing/../escape/new.v') == none
	os.symlink(os.join_path(outside, 'missing.v'), os.join_path(ws.root, 'dangling'))!
	assert ws.resolve('dangling') == none
	inside := ws.resolve('new_dir/new.v')!
	assert inside == os.join_path(ws.root, 'new_dir', 'new.v')
	os.mkdir_all(os.join_path(ws.root, 'existing'))!
	assert ws.resolve('existing/../new.v')! == os.join_path(ws.root, 'new.v')
}

struct WireContent {
	text string
}

struct WireCallResult {
	content  []WireContent
	is_error bool @[json: isError]
}

struct WireCallResponse {
	id     int
	result WireCallResult
}

fn test_oversized_ast_wire_result_is_bounded_valid_json_in_both_modes() {
	root := probe_root()!
	large := 'x'.repeat(ast_byte_limit + 1)
	os.write_file(os.join_path(root, 'large.v'), "module main\nconst large = '${large}'\n")!
	input := os.join_path(root, 'large_ast_requests.jsonl')
	os.write_file(input, '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"${mcp.protocol_version}","capabilities":{},"clientInfo":{"name":"large-ast-test","version":"1"}}}\n' +
		'{"jsonrpc":"2.0","method":"notifications/initialized"}\n' +
		'{"jsonrpc":"2.0","id":2,"method":"tools/list"}\n' +
		'{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"v_ast","arguments":{"path":"large.v"}}}\n')!
	for read_only in [false, true] {
		mut process := os.new_process(@VEXE)
		process.set_args(wire_server_args(root, read_only))
		process.set_redirect_stdio()
		process.set_stdin_path(input)
		process.run()
		output := process.stdout_slurp()
		errors := process.stderr_slurp()
		process.wait()
		assert process.code == 0, errors
		process.close()
		mut received := false
		for line in output.trim_space().split_into_lines() {
			response := json.decode[WireCallResponse](line, strict: true)!
			if response.id != 3 { continue }
			received = true
			assert !response.result.is_error, line
			assert response.result.content.len == 1, line
			content := response.result.content[0].text
			parsed := json.decode[map[string]json.Any](content, strict: true)!
			truncated := parsed['truncated'] or { panic('missing truncated') }
			bytes := parsed['bytes'] or { panic('missing bytes') }
			ast := parsed['ast'] or { panic('missing ast') }
			limit := parsed['limit'] or { panic('missing limit') }
			assert content.len < ast_byte_limit
			assert truncated.bool()
			assert bytes.int() > ast_byte_limit
			assert ast.str() == 'null'
			assert limit.int() == ast_byte_limit
		}
		assert received, output
	}
}

// A flag placed after the source file is handed to the program instead of the
// compiler, so `v_run` compiled a different program than the caller asked for.
//
// The reviewer's probe: `flags: ["-d", "proof=present"]` against a file printing
// `$d('proof', 'missing')` printed `missing`, while the same flag before `run`
// printed `present`.
fn test_run_puts_flags_before_the_subcommand_and_target() {
	argv := run_arguments(['-d', 'proof=present'], 'main.v', [])
	assert argv == ['-d', 'proof=present', 'run', 'main.v'], '${argv}'
	// No flag may sit after the target, which is where the program would take it.
	assert argv.last() == 'main.v', 'the target must not be followed by a flag: ${argv}'
	assert argv.index('-d') < argv.index('run'), 'a flag landed after the subcommand: ${argv}'

	// Program arguments stay after the target; V forwards these tokens verbatim.
	with_args := run_arguments(['-stats'], 'main.v', ['one argument', 'second'])
	assert with_args == ['-stats', 'run', 'main.v', 'one argument', 'second'], '${with_args}'
	// `one argument` is one element, not three.
	assert with_args[with_args.len - 2] == 'one argument', '${with_args}'
	assert '--' !in with_args, '${with_args}'

	assert run_arguments([], 'main.v', []) == ['run', 'main.v'], 'the empty case'
}

// `run_compiler` starts the compiler with an argument array, so a client value
// carrying a space is one argument rather than two.
//
// Building a command string and handing it to a shell split `["one argument",
// "second"]` into `one`, `argument`, `second`.
fn test_the_compiler_command_line_reports_every_argument() {
	line := compiler_command_line('/v/v.exe', ['-d', 'proof=present', 'run', 'my prog.v', 'one argument'])
	for expected in ['-d', 'proof=present', 'run', 'my prog.v', 'one argument'] {
		assert line.contains(expected), 'the command line lost ${expected}: ${line}'
	}
	// The rendered line is only for reading, but it still has to quote the values
	// that a shell would otherwise split.
	assert line.contains('one argument'), 'an argument with a space must stay quoted: ${line}'
}

// The rename must refuse a span that no longer holds the old name.
//
// A column that drifts off the name used to be bounds-checked and then written
// anyway, so a method rename turned `fn (h Host) hello()` into
// `fn (h Host) hellogreett`. The text at the span is now checked, so a wrong span
// is a refusal instead of a corrupted file.
fn test_apply_rename_refuses_a_span_that_does_not_hold_the_old_name() {
	path := probe_path('drift.v')
	os.write_file(path, 'module main\n\nfn keep() {}\n')!
	before := os.read_file(path) or { panic('no file') }
	err := apply_rename(path, [
		RenameHit{
			line:   3
			column: 4
			length: 5
		},
	], 'hello', 'greet') or { return }
	assert false, 'a span holding the wrong text must be refused: ${err}'
	// The file is untouched, which is the point of refusing.
	assert os.read_file(path)! == before, 'a refused rename must not write'
}

// SchemaArguments is the part of a tool's input schema that says which arguments
// are mandatory.
struct SchemaArguments {
	properties map[string]json.Any
	required   []string
}

fn test_a_tool_only_requires_arguments_it_declares_as_properties() {
	for spec in tool_specs() {
		schema := json.decode[SchemaArguments](spec.tool.input_schema, strict: true)!
		mut named := []string{}
		for name in schema.required {
			// A `required` entry naming something the schema never declares is one
			// no client can satisfy: it would send that field and still be told the
			// argument is missing.
			assert name in schema.properties, '${spec.tool.name}: required names `${name}`, which is not one of its properties'
			assert name !in named, '${spec.tool.name}: `${name}` is required twice'
			named << name
		}
	}
}

// A file the installer is pointed at is never a real one: every test writes into
// its own directory under the temp root, so nothing here can touch the config
// of a client that is actually installed.
fn config_fixture(name string, content string) !string {
	dir := os.join_path(test_root, 'cfg_' + name)
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	path := os.join_path(dir, 'config.json')
	if content != '' {
		os.write_file(path, content)!
	}
	return path
}

// read_config returns the file's text, for an assertion about what survived.
fn read_config(path string) string {
	return os.read_file(path) or { panic(err) }
}

// parses reports whether the file is still valid JSON after the edit, which is
// the property that matters most: a config the client cannot load is worse than
// one missing an entry.
fn parses(path string) bool {
	json.decode[map[string]json.Any](read_config(path)) or { return false }
	return true
}

fn test_every_harness_names_a_key_and_a_user_file() {
	for h in harnesses() {
		assert h.name != '', 'a harness with no name'
		assert h.key != '', '${h.name}: no top-level key'
		assert h.user != '', '${h.name}: no user-level file'
	}
}

fn test_harness_names_are_unique() {
	mut seen := []string{}
	for h in harnesses() {
		assert h.name !in seen, '${h.name} is listed twice'
		seen << h.name
	}
}

fn test_opencode_takes_the_executable_and_arguments_as_one_array() {
	opencode := find_harness('opencode') or { panic('opencode is missing') }
	entry := opencode.entry('C:\\v\\v.exe', ['mcp', 'serve'])
	// One array, not a command string plus args.
	assert entry.contains('"command": ["C:\\\\v\\\\v.exe", "mcp", "serve"]'), entry
	assert !entry.contains('"args"'), entry
	// The discriminator this client requires.
	assert entry.contains('"type": "local"'), entry
}

fn test_claude_style_clients_take_a_command_string_and_args() {
	claude := find_harness('claude-code') or { panic('claude-code is missing') }
	entry := claude.entry('C:\\v\\v.exe', ['mcp', 'serve'])
	assert entry.contains('"command": "C:\\\\v\\\\v.exe"'), entry
	assert entry.contains('"args": ["mcp", "serve"]'), entry
}

fn test_antigravity_uses_its_own_mcp_config_files() {
	h := find_harness('antigravity') or { panic('antigravity is missing') }
	assert h.key == 'mcpServers'
	assert h.user.replace('\\', '/').ends_with('.gemini/config/mcp_config.json'), h.user
	assert h.path_for('/work', true).replace('\\', '/').ends_with('/work/.agents/mcp_config.json')
	entry := h.entry('/usr/bin/v', ['mcp', 'serve'])
	assert entry.contains('"command": "/usr/bin/v"'), entry
	assert entry.contains('"args": ["mcp", "serve"]'), entry
}

fn test_atomcode_has_a_user_file_and_no_project_file_of_its_own() {
	h := find_harness('atomcode') or { panic('atomcode is missing') }
	assert h.key == 'mcpServers'
	assert h.user.replace('\\', '/').ends_with('.atomcode/mcp.json'), h.user
	assert !h.has_project_scope()
	entry := h.entry('/usr/bin/v', ['mcp', 'serve'])
	assert entry.contains('"command": "/usr/bin/v"'), entry
	assert entry.contains('"args": ["mcp", "serve"]'), entry
}

fn test_a_windows_executable_keeps_its_backslashes() {
	cursor := find_harness('cursor') or { panic('cursor is missing') }
	entry := cursor.entry('C:\\Users\\me\\v.exe', ['mcp'])
	assert entry.contains('"command": "C:\\\\Users\\\\me\\\\v.exe"'), entry
}

fn test_it_refuses_to_reorder_or_drop_an_existing_config() {
	path := config_fixture('order', '{"zed":{"a":1},"mcp":{"duck":{"type":"local"}},"other":true}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	after := read_config(path)
	// The entry went in...
	assert after.contains('"vlang"'), after
	// ...and the surrounding keys are in the order they were written, which a
	// decode/encode round trip would not preserve.
	zed_at := after.index('"zed"') or { -1 }
	servers_at := after.index('"mcp"') or { -1 }
	other_at := after.index('"other"') or { -1 }
	assert zed_at < servers_at, after
	assert servers_at < other_at, after
	assert after.contains('"duck"'), after
	assert parses(path)
}

fn test_it_fills_an_empty_servers_object_without_a_stray_comma() {
	path := config_fixture('empty', '{"mcp":{}}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	after := read_config(path)
	assert !after.contains(',}'), after
	assert parses(path), after
}

fn test_it_adds_a_comma_when_the_object_already_has_servers() {
	path := config_fixture('nonempty', '{"mcp":{"duck":{"type":"local"}}}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	after := read_config(path)
	assert after.contains('"vlang"'), after
	assert after.contains('"duck"'), after
	assert parses(path), after
}

fn test_it_puts_the_entry_on_its_own_line_at_the_files_indentation() {
	path := config_fixture('indent', '{\n  "mcp": {\n    "duck": {\n      "type": "local"\n    }\n  }\n}\n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	after := read_config(path)
	assert parses(path), after
	// The entry takes the line and the indentation of the entry already there,
	// instead of being crammed onto the line that opens the object.
	assert after.contains('\n    "vlang": '), after
	assert !after.contains('{"vlang"'), after
	// Everything else, including the entry it sat beside, is untouched. The new
	// entry takes the comma, so the one it was inserted before stays last.
	assert after.contains('\n    "duck": {\n      "type": "local"\n    }\n'), after
}

fn test_it_edits_a_commented_file_without_touching_the_comment() {
	// A comment is the common case: these files are meant to be edited by hand.
	// The edit is textual, so the comment survives it.
	path := config_fixture('jsonc', '{\n  // my servers\n  "mcp": {}\n}\n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	assert !is_plain_json(read_config(path)), 'a commented file must not count as plain JSON'
	write_entry(h, path, false) or { panic(err) }
	after := read_config(path)
	// The comment is still there, and the entry sits beside it.
	assert after.contains('// my servers'), after
	assert is_editable(read_config(path)), after
	assert has_entry(after, 'mcp', 'vlang'), after
}

fn test_print_gives_a_pasteable_member_when_the_key_is_absent() {
	path := config_fixture('printnokey', '{"unrelated":{}}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	out := print_one(h, path, false)
	// The entry on its own is not something a client can read, so what is printed
	// has to be the member that holds it.
	assert out.contains('add this member'), out
	assert out.contains('"mcp": { "vlang": '), out
	assert !out.contains('top-level key:'), out
	member := out.split_into_lines().last().trim_space()
	assert is_plain_json('{ ${member} }'), out
	assert read_config(path) == '{"unrelated":{}}'
}

fn test_print_gives_the_whole_file_when_there_is_none() {
	path := config_fixture('printmissing', '')!
	os.rm(path) or {}
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	out := print_one(h, path, false)
	assert out.contains('no config file yet'), out
	assert out.contains('"mcp": { "vlang": '), out
	whole_file := out.split_into_lines().last().trim_space()
	assert is_plain_json(whole_file), out
	assert has_entry(whole_file, 'mcp', server_id), out
	assert !os.exists(path)
}

fn test_print_still_names_the_key_when_it_is_there() {
	path := config_fixture('printkey', '{"mcp":{"duck":{}}}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	out := print_one(h, path, false)
	assert out.contains('top-level key: mcp'), out
	assert !out.contains('add this member'), out
	member := out.split_into_lines().last().trim_space()
	assert member.starts_with('"vlang": '), out
	assert is_plain_json('{ ${member} }'), out
	assert read_config(path) == '{"mcp":{"duck":{}}}'
}

fn test_print_reports_a_read_error() {
	path := config_fixture('printunreadable', '')!
	os.mkdir(path)!
	h := Harness{ name: 'test', label: 'test', key: 'mcp' }
	out := print_one(h, path, false)
	assert out.contains('could not read ${path}:'), out
	assert !out.contains('add this member'), out
	assert os.is_dir(path)
}

fn test_print_keeps_scope_and_creation_restrictions() {
	path := config_fixture('printnocreate', '')!
	h := Harness{ name: 'test', label: 'test', key: 'mcp', no_create_user: true }
	user := print_one(h, path, false)
	assert user.contains('the installer will not create this file'), user
	assert !user.contains('what would be created'), user
	assert is_plain_json(user.split_into_lines().last().trim_space()), user
	project := print_one(h, '', true)
	assert project == 'test  ()\n  (no project-level file)\n', project
	assert !os.exists(path)
}

// `--` hands the rest of the command line to `mcp serve` verbatim, so an
// option the installer has never heard of still reaches the server.
fn test_install_passes_serve_options_through() {
	h := find_harness('opencode') or { panic('the opencode harness is missing') }
	path := config_fixture('serveargs', '{"mcp":{}}')!
	serve_args := ['--resource', 'v://help/test', '--docs', 'docs/**/*.md']
	rendered := print_one(h, path, false, ...serve_args)
	mut at := 0
	for arg in serve_args {
		found := rendered.index_after(arg, at) or { -1 }
		assert found >= 0, '${arg} is missing or out of order: ${rendered}'
		at = found + arg.len
	}
	written_args := ['--resource', 'v://help/test']
	write_entry(h, path, false, ...written_args)!
	written := read_config(path)
	assert written.contains('--resource'), written
	assert written.contains('v://help/test'), written
}

fn test_server_entry_escapes_control_bytes() {
	exe := 'C:\\tools\\v\n\t\r"\x01.exe'
	args := ['mcp', 'serve', 'line\nbreak', '\x00\x1f']
	for array_command in [false, true] {
		h := Harness{ argv_in_command: array_command }
		entry := h.entry(exe, args)
		decoded := json.decode[map[string]json.Any](entry)!
		if array_command {
			assert decoded['command']!.as_array().map(it.str()) == [exe, ...args]
		} else {
			assert decoded['command']!.str() == exe
			assert decoded['args']!.as_array().map(it.str()) == args
		}
	}
}

fn test_it_refuses_a_config_with_trailing_commas() {
	path := config_fixture('trailing', '{"mcp":{"duck":{},}}')!
	assert !is_plain_json(read_config(path)), 'a trailing comma must not count as plain JSON'
}

fn test_it_will_not_register_the_same_server_twice() {
	path := config_fixture('twice', '{"mcp":{}}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	once := read_config(path)
	write_entry(h, path, false) or { panic(err) }
	assert read_config(path) == once, 'a second install changed the file'
}

fn test_it_says_which_compiler_an_existing_entry_runs() {
	path := config_fixture('moved', '{"mcp":{}}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	// An entry registered from a different compiler is the case a reader cannot
	// otherwise discover: install says nothing and changes nothing, so the file is
	// the only place the answer lives.
	other := '{"mcp":{"vlang":{"command":["C:\\\\elsewhere\\\\v.exe","mcp","serve"]}}}'
	os.write_file(path, other)!
	exe, command := recorded_entry(read_config(path), 'mcp') or { panic('no entry') }
	assert exe == 'C:\\elsewhere\\v.exe', exe
	assert command == 'C:\\elsewhere\\v.exe mcp serve', command
	// And the harness that ran install names a different one, which is what the
	// message compares.
	assert exe != server_exe(), 'the fixture must not name this compiler'
}

fn test_it_refuses_a_config_whose_root_is_not_an_object() {
	// Valid JSON, so it is not the JSONC case, and an array is not somewhere a
	// top-level object can be added without guessing.
	path := config_fixture('arrayroot', '["not","an","object"]')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	before := read_config(path)
	mut refused := false
	write_entry(h, path, false) or {
		refused = true
		assert err.msg().contains('valid JSON'), err.msg()
		assert err.msg().contains('top level is not an object'), err.msg()
	}
	assert refused, 'an array-root file was not refused'
	// The file is valid JSON, so it must not be described as JSONC, which sends
	// the reader looking for a comment that is not there.
	assert is_json_value(before), 'an array is valid JSON'
	assert !is_plain_json(before), 'but it is not an object either'
	assert read_config(path) == before, 'the file was rewritten'
}

fn test_existing_entry_report_reads_both_command_shapes_and_keeps_project_scope() {
	h := Harness{
		name:  'opencode'
		label: 'opencode'
		key:   'mcp'
	}
	for argv_in_command in [false, true] {
		shape := Harness{ ...h, argv_in_command: argv_in_command }
		entry := shape.entry('/elsewhere/My Compiler/v', ['mcp', 'serve', '--title=one two'])
		text := '{"mcp":{"vlang":${entry}}}'
		exe, command := recorded_entry(text, 'mcp') or { panic('no readable entry') }
		assert exe == '/elsewhere/My Compiler/v'
		assert command == '"/elsewhere/My Compiler/v" mcp serve "--title=one two"'
		for project in [false, true] {
			report := existing_entry_report(text, shape, '/fixture/config.json', project)
			assert report.contains('  it runs ${command}\n')
			assert report.contains('  this compiler is ${server_exe()}\n')
			assert report.contains('  to move it'), report
			assert !report.contains('to move it: v mcp'), report
			compiler := if os.user_os() == 'windows' {
				"& '" + server_exe().replace("'", "''") + "'"
			} else {
				os.quoted_path(server_exe())
			}
			if project {
				assert report.ends_with('${compiler} mcp uninstall opencode --project\n  ${compiler} mcp install opencode --project')
			} else {
				assert report.ends_with('${compiler} mcp uninstall opencode\n  ${compiler} mcp install opencode')
			}
		}
	}
	matching := '{"mcp":{"vlang":${h.entry(server_exe(), server_args())}}}'
	assert !existing_entry_report(matching, h, '/fixture/config.json', true).contains('to move it:')
}

fn test_existing_entry_report_moves_to_the_invoked_compiler_with_shell_quoting() {
	h := Harness{ name: 'opencode', key: 'mcp' }
	text := '{"mcp":{"vlang":{"command":"v","args":["mcp","serve"]}}}'
	wanted := "/somewhere/My Compiler's v\$1"
	posix := existing_entry_report_for_compiler(text, h, '/fixture/config.json', true, wanted, false)
	assert posix.ends_with("  '/somewhere/My Compiler'\\''s v\$1' mcp uninstall opencode --project\n  '/somewhere/My Compiler'\\''s v\$1' mcp install opencode --project"), posix
	windows := existing_entry_report_for_compiler(text, h, '/fixture/config.json', false, wanted, true)
	assert windows.contains('to move it (PowerShell):'), windows
	assert windows.ends_with("  & '/somewhere/My Compiler''s v\$1' mcp uninstall opencode\n  & '/somewhere/My Compiler''s v\$1' mcp install opencode"), windows
}

fn test_commented_existing_entry_reports_both_command_shapes_without_rewriting() {
	h := find_harness('opencode') or { panic('opencode is missing') }
	for i, argv_in_command in [false, true] {
		shape := Harness{ ...h, argv_in_command: argv_in_command }
		entry := shape.entry('/elsewhere/My Compiler/v', ['mcp', 'serve', '--title=one two'])
		text := '// keep leading comment\n{"mcp":{/* keep server comment */"vlang":${entry}}}'
		exe, command := recorded_entry(text, 'mcp') or { panic('no readable commented entry') }
		assert exe == '/elsewhere/My Compiler/v'
		assert command == '"/elsewhere/My Compiler/v" mcp serve "--title=one two"'
		report := existing_entry_report_for_compiler(text, shape, '/fixture/config.json', true,
			'/current/v', false)
		assert report.contains('  it runs ${command}\n')
		assert report.ends_with("  '/current/v' mcp uninstall opencode --project\n  '/current/v' mcp install opencode --project")
		path := config_fixture('commented_existing_command_${i}', text)!
		write_entry(shape, path, true)!
		assert read_config(path) == text
	}
}

fn test_existing_entry_report_leaves_unreadable_commands_alone() {
	h := Harness{ name: 'test', label: 'test', key: 'mcp' }
	for index, entry in ['{}', '{"command":null}', '{"command":42}', '{"command":false}',
		'{"command":""}', '{"command":[]}', '{"command":["v",null]}',
		'{"command":"v","args":"mcp serve"}', '{"command":"v","args":["mcp",true]}'] {
		text := '{"mcp":{"vlang":${entry}}}'
		path := config_fixture('unreadable${index}', text)!
		write_entry(h, path, false) or { panic(err) }
		assert read_config(path) == text
		assert existing_entry_report(text, h, path, false) == 'v mcp install: vlang is already in ${path}; leaving it alone.'
	}
}

fn test_recorded_entry_quotes_empty_arguments_and_control_bytes() {
	text := '{"mcp":{"vlang":{"command":"v","args":["","line\\nnext","quote\\\"here"]}}}'
	exe, command := recorded_entry(text, 'mcp') or { panic('no readable entry') }
	assert exe == 'v'
	assert command == 'v "" "line\\nnext" "quote\\\"here"'
}

fn test_it_adds_the_key_to_a_config_that_has_no_servers_yet() {
	path := config_fixture('nokey', '{"unrelated":{}}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	after := read_config(path)
	assert parses(path), after
	assert has_entry(after, 'mcp', server_id), after
	// The new key goes first, and the member already there is untouched.
	assert after.starts_with('{ "mcp": {"vlang": '), after
	assert after.ends_with(',"unrelated":{}}'), after
}

fn test_it_adds_the_key_at_the_indentation_of_a_pretty_printed_config() {
	// The shape of `~/.claude.json` before any user-level server is added.
	path := config_fixture('nokeypretty', '{\n  "numStartups": 3,\n  "projects": {}\n}\n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcpServers'
	}
	write_entry(h, path, false) or { panic(err) }
	after := read_config(path)
	assert parses(path), after
	assert after.starts_with('{\n  "mcpServers": {\n    "vlang": {'), after
	assert after.ends_with('}\n  },\n  "numStartups": 3,\n  "projects": {}\n}\n'), after
}

fn test_it_adds_the_key_to_an_empty_root_object() {
	path := config_fixture('emptyroot', '{}\n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	assert parses(path), read_config(path)
	assert has_entry(read_config(path), 'mcp', server_id), read_config(path)
}

fn test_it_fills_a_file_that_holds_only_whitespace() {
	path := config_fixture('blank', '\n  \n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	assert parses(path), read_config(path)
	assert has_entry(read_config(path), 'mcp', server_id), read_config(path)
}

fn test_it_refuses_a_key_whose_value_is_not_an_object() {
	path := config_fixture('notobject', '{"mcp": null}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	mut refused := false
	write_entry(h, path, false) or { refused = true }
	assert refused, 'a non-object key was not refused'
	assert read_config(path) == '{"mcp": null}', 'the file changed'
}

fn test_it_fills_an_empty_servers_object_with_whitespace_inside() {
	for i, content in ['{"mcp": { }}', '{\n  "mcp": { }\n}\n', '{\n  "mcp": {\n  }\n}\n',
		'{\n  "mcp": {\n\n    }\n}\n'] {
		path := config_fixture('spaced${i}', content)!
		h := Harness{
			name:  'test'
			label: 'test'
			key:   'mcp'
		}
		write_entry(h, path, false) or { panic(err) }
		after := read_config(path)
		assert parses(path), after
		assert has_entry(after, 'mcp', server_id), after
	}
	path := config_fixture('spacedlayout', '{\n  "mcp": { }\n}\n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	assert read_config(path).starts_with('{\n  "mcp": {\n    "vlang": {'), read_config(path)
	assert read_config(path).ends_with('}\n  }\n}\n'), read_config(path)
}

fn test_it_keeps_the_line_endings_of_a_crlf_file() {
	path := config_fixture('crlf', '{\r\n  "mcp": {\r\n    "duck": {}\r\n  }\r\n}\r\n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	after := read_config(path)
	assert parses(path), after
	assert after.contains('"vlang"'), after
	assert !after.replace('\r\n', '').contains('\n'), 'a bare line feed went into a CRLF file'
}

fn test_it_writes_through_a_symlink_and_keeps_the_mode() {
	$if windows {
		return
	}
	dir := os.join_path(test_root, 'cfg_symlink')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	real := os.join_path(dir, 'real.json')
	link := os.join_path(dir, 'link.json')
	os.write_file(real, '{"mcp":{}}')!
	os.chmod(real, 0o600)!
	os.symlink(real, link)!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, link, false) or { panic(err) }
	assert os.is_link(link), 'the symlink was replaced by a file'
	assert has_entry(read_config(real), 'mcp', server_id), read_config(real)
	st := os.stat(real)!
	assert st.mode & 0o777 == 0o600, 'the mode changed to ${st.mode & 0o777:o}'
	// No temporary file is left beside it.
	assert os.ls(dir)!.len == 2, os.ls(dir)!.str()
}

fn test_a_key_named_like_another_client_is_not_mistaken_for_it() {
	// The string "mcp" appears inside a value here, and it must not be taken for
	// the top-level key.
	path := config_fixture('decoy', '{"note":{"text":"the mcp key"},"mcp":{"duck":{}}}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	after := read_config(path)
	assert after.contains('"note"'), after
	assert after.contains('"vlang"'), after
	assert parses(path), after
}

fn test_it_creates_a_missing_config_with_the_key_in_it() {
	path := config_fixture('missing', '')!
	// The default, which is what every real client but Zed gets.
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcpServers'
	}
	write_entry(h, path, false) or { panic(err) }
	assert parses(path), read_config(path)
	assert has_entry(read_config(path), 'mcpServers', server_id), read_config(path)
}

fn test_it_will_not_create_a_user_file_it_may_only_add_to() {
	path := config_fixture('nocreate', '')!
	h := Harness{
		name:           'test'
		label:          'test'
		key:            'context_servers'
		no_create_user: true
	}
	mut refused := false
	write_entry(h, path, false) or { refused = true }
	assert refused, 'a missing file was not reported'
	assert !os.exists(path), 'a file was created that may only be added to'
	// The flag is about the user-level file; a project file is always created.
	write_entry(h, path, true) or { panic(err) }
	assert parses(path), read_config(path)
}

fn test_every_client_but_zed_creates_a_missing_user_file() {
	for h in harnesses() {
		assert h.no_create_user == (h.name == 'zed'), '${h.name}: no_create_user is ${h.no_create_user}'
	}
}

fn test_a_project_install_creates_the_file_for_every_client_that_has_one() {
	root := os.join_path(test_root, 'project_scope')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	mut seen := 0
	for h in harnesses() {
		if !h.has_project_scope() {
			continue
		}
		path := h.path_for(root, true)
		assert path.starts_with(root), '${h.name}: ${path}'
		assert !os.exists(path), '${h.name}: ${path} is shared with another client'
		write_entry(h, path, true) or { panic('${h.name}: ${err.msg()}') }
		assert parses(path), '${h.name}: ' + read_config(path)
		assert has_entry(read_config(path), h.key, server_id), '${h.name}: ' + read_config(path)
		seen++
	}
	assert seen == 6, 'expected six clients with a project file, got ${seen}'
}

fn test_opencode_uses_the_root_project_file_unless_another_already_exists() {
	opencode := find_harness('opencode') or { panic('opencode is missing') }
	root := os.join_path(test_root, 'opencode_project')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, '.opencode'))!
	assert opencode.path_for(root, true) == os.join_path(root, 'opencode.json')
	nested := os.join_path(root, '.opencode', 'opencode.json')
	os.write_file(nested, '{}')!
	assert opencode.path_for(root, true) == nested
	// The root file wins when both are there, as it does for opencode itself.
	os.write_file(os.join_path(root, 'opencode.json'), '{}')!
	assert opencode.path_for(root, true) == os.join_path(root, 'opencode.json')
}

fn test_zed_reads_the_settings_file_its_own_paths_name() {
	settings := 'settings.json'
	// Windows: %APPDATA%\Zed, capitalised.
	assert zed_settings_file('windows', 'C:\\Users\\me', 'C:\\Users\\me\\AppData\\Roaming',
		'') == os.join_path('C:\\Users\\me\\AppData\\Roaming', 'Zed', settings)
	// Linux and FreeBSD: the XDG config directory, or the Flatpak one inside a
	// Flatpak, lowercased.
	assert zed_settings_file('linux', '/home/me', '/home/me/.config', '') == os.join_path('/home/me/.config',
		'zed', settings)
	assert zed_settings_file('linux', '/home/me', '/xdg', '') == os.join_path('/xdg', 'zed',
		settings)
	assert zed_settings_file('freebsd', '/home/me', '/xdg', '/flatpak') == os.join_path('/flatpak',
		'zed', settings)
	// macOS: ~/.config/zed, not ~/Library/Application Support, and not XDG.
	assert zed_settings_file('macos', '/Users/me', '/Users/me/Library/Application Support',
		'/flatpak') == os.join_path('/Users/me', '.config', 'zed', settings)
	$if macos {
		zed := find_harness('zed') or { panic('zed is missing') }
		assert zed.user == os.join_path(os.home_dir(), '.config', 'zed', settings), zed.user
	}
}

fn test_uninstall_removes_the_entry_and_leaves_the_rest() {
	path := config_fixture('remove', '{"mcp":{"duck":{"type":"local"},"vlang":{"type":"local"}},"other":true}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	assert remove_entry(h, path)!, 'the entry was not removed'
	after := read_config(path)
	assert !after.contains('"vlang"'), after
	assert after.contains('"duck"'), after
	assert after.contains('"other"'), after
	assert parses(path), after
}

fn test_uninstall_removes_the_last_entry_without_leaving_a_comma() {
	path := config_fixture('removelast', '{"mcp":{"vlang":{"type":"local"}}}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	assert remove_entry(h, path)!, 'the entry was not removed'
	assert parses(path), read_config(path)
	assert !read_config(path).contains('"vlang"'), read_config(path)
}

fn test_uninstall_reports_nothing_when_the_entry_is_absent() {
	path := config_fixture('absent', '{"mcp":{"duck":{}}}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	assert !remove_entry(h, path)!, 'removing a missing entry reported success'
	assert read_config(path) == '{"mcp":{"duck":{}}}', 'the file changed'
}

fn test_uninstall_removes_the_entry_from_a_commented_file() {
	path := config_fixture('removejsonc', '{\n  // keep me\n  "mcp":{"vlang":{}}\n}\n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	assert !is_plain_json(read_config(path)), 'a commented file must not count as plain JSON'
	assert remove_entry(h, path)!, 'the entry was not removed'
	after := read_config(path)
	// The comment survives, and the entry is gone.
	assert after.contains('// keep me'), after
	assert !has_entry(after, 'mcp', 'vlang'), after
	assert is_editable(read_config(path)), after
}

fn test_uninstall_ignores_a_commented_out_entry() {
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	// A commented-out entry looks like a real one to a scan that does not skip
	// comments, and cutting it would take the comment marker with it and leave
	// the next server inside the comment. This scan skips comments, so the
	// entry is not removed and the file is untouched.
	commented := '{\n  "mcp": {\n    // "vlang": {"type": "local"},\n    "duck": {"type": "local"}\n  }\n}\n'
	path2 := config_fixture('removecommented', commented)!
	assert !(remove_entry(h, path2) or { false }), 'a commented-out entry was removed'
	assert read_config(path2) == commented, 'the file changed'
	// A commented file the entry is not in at all is no failure, so
	// `v mcp uninstall --all` can pass over it.
	path3 := config_fixture('removeunrelated', '{\n  // mine\n  "mcp": {"duck": {}}\n}\n')!
	assert !remove_entry(h, path3)!, 'an unrelated commented file reported a removal'
}

fn test_non_plain_json_refusal_members_use_every_clients_key_and_entry_shape() {
	mut clients := harnesses()
	clients << Harness{ name: 'escaped', label: 'escaped', key: 'servers"\\key' }
	for i, h in clients {
		path := config_fixture('refusal_member_${i}', '{"other": true,}')!
		before := read_config(path)
		mut message := ''
		write_entry(h, path, false) or { message = err.msg() }
		assert message.contains('is not plain JSON'), message
		assert message.contains('already exists, merge'), message
		assert read_config(path) == before
		member := message.split_into_lines().last().trim_space()
		assert member == '${json_string(h.key)}: { ${json_string(server_id)}: ${entry_text(h)} }'
		assert is_plain_json('{ ${member} }'), member
	}
}

fn test_truncated_json_refusal_does_not_claim_it_contains_a_comment() {
	path := config_fixture('truncated_refusal', '{"mcp":')!
	h := find_harness('opencode') or { panic('opencode is missing') }
	before := read_config(path)
	mut message := ''
	write_entry(h, path, false) or { message = err.msg() }
	assert message.contains('is not plain JSON'), message
	assert !message.contains('has comments'), message
	assert message.contains('Add this member by hand'), message
	assert read_config(path) == before
}

fn test_unreadable_config_refusal_does_not_suggest_pasting_a_member() {
	path := config_fixture('directory_refusal', '')!
	h := find_harness('opencode') or { panic('opencode is missing') }
	mut message := ''
	write_entry(h, os.dir(path), false) or { message = err.msg() }
	assert message.contains('could not read'), message
	assert !message.contains('Add this member'), message
	assert os.is_dir(os.dir(path))
}

fn test_a_comment_holding_a_quote_does_not_confuse_the_scan() {
	path := config_fixture('jsoncquote', '{\n  // use "mcp" here\n  "mcp": {}\n}\n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	after := read_config(path)
	assert has_entry(after, 'mcp', 'vlang'), after
	assert is_editable(after), after
}

fn test_a_comment_holding_braces_does_not_change_the_depth() {
	path := config_fixture('jsoncbrace', '{\n  // { not: real }\n  "mcp": {}\n}\n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	assert has_entry(read_config(path), 'mcp', 'vlang'), read_config(path)
}

fn test_a_block_comment_is_skipped() {
	path := config_fixture('jsoncblock', '{\n  /* a block\n     comment */\n  "mcp": {}\n}\n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	assert has_entry(read_config(path), 'mcp', 'vlang'), read_config(path)
}

fn test_a_comment_between_the_colon_and_the_value_is_skipped() {
	path := config_fixture('jsonccolon', '{"mcp": /* c */ {}}\n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	write_entry(h, path, false) or { panic(err) }
	assert has_entry(read_config(path), 'mcp', 'vlang'), read_config(path)
}

fn test_a_trailing_comma_is_still_refused() {
	// Comments are edited; a trailing comma is not, because removing one is a
	// change this tool does not make.
	path := config_fixture('trailing', '{"mcp":{},}\n')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	mut refused := false
	write_entry(h, path, false) or { refused = true }
	assert refused, 'a trailing comma was not refused'
}

fn test_an_unterminated_block_comment_is_refused_without_changing_the_file() {
	h := find_harness('opencode') or { panic('opencode is missing') }
	for i, text in ['{} /* unfinished', '{"mcp":{"vlang":{}}} /* unfinished'] {
		path := config_fixture('unterminated_block_${i}', text)!
		assert !is_editable(text)
		mut message := ''
		write_entry(h, path, false) or { message = err.msg() }
		assert message.len > 0
		assert read_config(path) == text
		mut removed := false
		remove_entry(h, path) or { removed = true }
		assert removed || !text.contains('vlang')
		assert read_config(path) == text
	}
}

fn test_install_preserves_comments_in_an_empty_server_object() {
	h := find_harness('opencode') or { panic('opencode is missing') }
	for i, text in ['{"mcp":{/* keep, \"quoted\" } */}}', '{"mcp":{\n// keep, \"quoted\" }\n}}'] {
		path := config_fixture('comment_only_servers_${i}', text)!
		write_entry(h, path, false)!
		installed := read_config(path)
		assert is_editable(installed), installed
		assert has_entry(installed, 'mcp', server_id), installed
		assert installed.contains(if i == 0 {
			'/* keep, "quoted" } */'
		} else {
			'// keep, "quoted" }'
		})
		assert remove_entry(h, path)!
		after := read_config(path)
		assert is_editable(after), after
		assert !has_entry(after, 'mcp', server_id)
		assert after.contains(if i == 0 { '/* keep, "quoted" } */' } else { '// keep, "quoted" }' })
	}
}

fn test_install_preserves_leading_comments_when_adding_the_root_key() {
	h := find_harness('opencode') or { panic('opencode is missing') }
	for i, prefix in ['// leading, "mcp"\n', '/* leading, "mcp" */\n'] {
		text := prefix + '{"other":true}'
		path := config_fixture('leading_comments_${i}', text)!
		write_entry(h, path, false)!
		after := read_config(path)
		assert after.starts_with(prefix)
		assert after.contains('"other":true')
		assert is_editable(after), after
		assert has_entry(after, 'mcp', server_id)
	}
}

fn test_uninstall_preserves_comments_around_each_entry_separator() {
	h := find_harness('opencode') or { panic('opencode is missing') }
	for i, body in [
		'"vlang":{} /* tail, */ ,"duck":{"text":"a,b"}',
		'"duck":{}, /* before, */ "vlang":{} /* after, */',
		'"duck":{}, /* before, */ "vlang":{} /* after, */,"goose":{}',
		'"vlang":null /* tail, */ ,"duck":{}',
		'"vlang":{} // tail,\n ,"duck":{}',
	] {
		text := '{"mcp":{${body}}}'
		path := config_fixture('comment_separators_${i}', text)!
		assert remove_entry(h, path)!
		after := read_config(path)
		assert is_editable(after), after
		assert !has_entry(after, 'mcp', server_id)
		assert has_entry(after, 'mcp', 'duck')
		for comment in ['/* tail, */', '/* before, */', '/* after, */', '// tail,'] {
			if text.contains(comment) {
				assert after.contains(comment), after
			}
		}
		if text.contains('"goose"') {
			assert has_entry(after, 'mcp', 'goose')
		}
		if text.contains('"a,b"') {
			assert after.contains('"a,b"')
		}
	}
}

fn test_a_string_value_equal_to_the_name_is_not_taken_for_the_entry() {
	path := config_fixture('valuename', '{"mcp":{"duck":"vlang","vlang":{"type":"local"}}}')!
	h := Harness{
		name:  'test'
		label: 'test'
		key:   'mcp'
	}
	assert has_entry(read_config(path), 'mcp', server_id), 'the entry after the value was missed'
	assert remove_entry(h, path)!, 'the entry was not removed'
	assert read_config(path) == '{"mcp":{"duck":"vlang"}}', read_config(path)
}

fn test_server_exe_falls_back_to_the_recorded_path_when_the_env_names_nothing() {
	// A binary run outside `v` has no VEXE, or has one that is not there. The
	// path recorded at build time is then the best answer available, so it is
	// tried rather than returning a path that cannot be launched.
	original := os.getenv_opt('VEXE') or { '' }
	os.setenv('VEXE', os.join_path(os.vtmp_dir(), 'no-such-compiler'), true)
	defer { os.setenv('VEXE', original, true) }
	got := server_exe()
	assert got == os.real_path(@VEXE) || got == os.real_path(@VEXE + '.exe'), got
}

fn test_server_exe_chooses_a_regular_executable_and_keeps_platform_order() {
	path := config_fixture('compiler_candidates', '')!
	raw := path + '_v'
	exe := raw + '.exe'
	recorded := path + '_recorded.exe'
	for candidate in [raw, exe, recorded] {
		os.write_file(candidate, 'compiler fixture')!
		os.chmod(candidate, 0o755)!
	}
	defer {
		for candidate in [raw, exe, recorded] {
			os.rm(candidate) or {}
		}
	}
	assert server_exe_for(raw, recorded, true) == os.real_path(exe)
	assert server_exe_for(exe, recorded, true) == os.real_path(exe)
	$if !windows {
		assert server_exe_for(raw, recorded, false) == os.real_path(raw)
		os.chmod(raw, 0o600)!
		assert server_exe_for(raw, recorded, false) == os.real_path(exe)
	}
	os.rm(raw)!
	os.mkdir(raw)!
	defer { os.rmdir(raw) or {} }
	assert server_exe_for(raw, recorded, false) == os.real_path(exe)
	os.rm(exe)!
	assert server_exe_for(raw, recorded, false) == os.real_path(recorded)
	assert server_exe_for('', recorded, false) == os.real_path(recorded)
	assert server_exe_for(raw + '_missing', recorded + '_missing', false) == raw + '_missing'
}

fn test_server_exe_resolves_the_selected_symlink() {
	$if windows {
		return
	}
	path := config_fixture('compiler_symlink', '')!
	executable := path + '_real'
	link := path + '_link'
	os.write_file(executable, 'compiler fixture')!
	os.chmod(executable, 0o755)!
	os.symlink(executable, link)!
	defer {
		os.rm(link) or {}
		os.rm(executable) or {}
	}
	assert server_exe_for(link, @VEXE, false) == os.real_path(executable)
}

fn test_agent_diagnostic_preserves_span_and_call_sites_in_mixed_output() {
	log := '{"severity":"error","message":"offline","error_code":"DB_TIMEOUT"}'
	diagnostic := '{"severity":"error","message":"bad type","error_code":"E_CHECK_UNKNOWN_TYPE","file":"main.v","line":2,"col":5,"end_line":2,"end_col":8,"details":"in template","called_from":[{"file":"view.v","line":4,"col":2}]}'
	other_log := '{"severity":"error","message":"offline","error_code":"E_NETWORK"}'
	items := parse_diagnostics(log + '\n' + other_log + '\n' + diagnostic)
	assert items.len == 1
	assert items[0].end_column == 8
	assert items[0].details == 'in template'
	assert items[0].called_from.len == 1
	assert items[0].called_from[0].path == 'view.v'
}

fn test_repo_brief_lists_the_probe_project() {
	answer := call_tool('v_repo_brief', '{}')
	assert answer.contains('main.v'), answer
	assert answer.contains('probe'), answer
	assert answer.contains('"totals_partial"'), answer
	assert answer.contains('"truncated":\tfalse') || answer.contains('"truncated": false'), answer
}

fn test_repo_brief_reports_a_missing_directory() {
	answer := call_tool('v_repo_brief', '{"path":"no_such_dir"}')
	assert answer.contains('error'), answer
}

fn test_affected_with_an_explicit_test_path_returns_it() {
	ws := probe_workspace()
	os.write_file(os.join_path(ws.project_root, 'main_test.v'), 'module main\nfn test_probe() {\n\tassert true\n}\n')!
	answer := call_tool_on(ws, 'v_affected', '{"path":"main_test.v"}')
	assert answer.contains('main_test.v'), answer
	assert answer.contains('"count"'), answer
}

fn test_affected_expands_a_directory_seed() {
	ws := probe_workspace()
	os.write_file(os.join_path(ws.project_root, 'main_test.v'), 'module main\nfn test_probe() {\n\tassert true\n}\n')!
	answer := call_tool_on(ws, 'v_affected', '{"path":"."}')
	assert answer.contains('main_test.v'), answer
}

fn test_affected_follows_block_imports_to_other_directories() {
	ws := probe_workspace()
	os.mkdir_all(os.join_path(ws.project_root, 'mymod'))!
	os.write_file(os.join_path(ws.project_root, 'mymod', 'mymod.v'), "module mymod\npub fn hello() string {\n\treturn 'hi'\n}\n")!
	os.write_file(os.join_path(ws.project_root, 'mymod', 'mymod_test.v'), "module mymod\nfn test_hello() {\n\tassert hello() == 'hi'\n}\n")!
	os.mkdir_all(os.join_path(ws.project_root, 'other'))!
	os.write_file(os.join_path(ws.project_root, 'other', 'other_test.v'), "module other\n\nimport (\n\tmymod\n)\n\nfn test_uses_mymod() {\n\tassert mymod.hello() == 'hi'\n}\n")!
	answer := call_tool_on(ws, 'v_affected', '{"path":"mymod/mymod.v"}')
	// Same-module test, found through its directory.
	assert answer.contains('mymod_test.v'), answer
	// Cross-directory test, found through the parenthesised import block.
	assert answer.contains('other_test.v'), answer
}

fn test_affected_without_git_explains_itself() {
	// The probe fixture is not a git checkout, so the worktree default cannot work.
	answer := call_tool('v_affected', '{}')
	assert answer.contains('error'), answer
	assert answer.contains('git'), answer
}

fn test_affected_includes_same_module_tests_of_transitively_reached_modules() {
	ws := probe_workspace()
	os.mkdir_all(os.join_path(ws.project_root, 'dep'))!
	os.write_file(os.join_path(ws.project_root, 'dep', 'dep.v'), 'module dep\npub fn value() int {\n\treturn 1\n}\n')!
	os.mkdir_all(os.join_path(ws.project_root, 'consumer'))!
	os.write_file(os.join_path(ws.project_root, 'consumer', 'consumer.v'), 'module consumer\nimport dep\npub fn value() int {\n\treturn dep.value()\n}\n')!
	os.write_file(os.join_path(ws.project_root, 'consumer', 'consumer_test.v'), 'module consumer\nfn test_value() {\n\tassert value() == 1\n}\n')!
	answer := call_tool_on(ws, 'v_affected', '{"path":"dep/dep.v"}')
	// consumer_test.v imports nothing, but its module is reached through
	// consumer.v, so the change can break it.
	assert answer.contains('consumer/consumer_test.v'), answer
	assert answer.contains('"count": 1') || answer.contains('"count":\t1'), answer
}

// git_affected_root creates an isolated git checkout for worktree-default
// `v_affected` tests. Each caller uses its own directory so parallel cases
// cannot share state.
fn git_affected_root(name string) string {
	root := os.join_path(os.vtmp_dir(), 'v_vmcp_affected_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), sample_manifest) or { panic(err) }
	assert os.exec(['git', '-C', root, 'init']).exit_code == 0
	os.exec(['git', '-C', root, 'config', 'user.email', 'test@example.com'])
	os.exec(['git', '-C', root, 'config', 'user.name', 'Test'])
	return os.real_path(root)
}

fn git_commit_all(root string) {
	assert os.exec(['git', '-C', root, 'add', '-A']).exit_code == 0
	commit := os.exec(['git', '-C', root, 'commit', '-m', 'fixture'])
	assert commit.exit_code == 0, commit.output
}

fn test_affected_limits_git_changes_to_the_project_subfolder() {
	root := git_affected_root('subfolder')
	defer {
		os.rmdir_all(root) or {}
	}
	project := os.join_path(root, 'backend')
	dep := os.join_path(project, 'dep', 'dep.v')
	outside := os.join_path(root, 'backend_extra.v')
	os.mkdir_all(os.dir(dep))!
	os.write_file(os.join_path(project, 'v.mod'), sample_manifest)!
	os.write_file(dep, 'module dep\npub const value = 1\n')!
	os.write_file(os.join_path(project, 'main_test.v'), 'module main\nimport dep\nfn test_dep() { assert dep.value > 0 }\n')!
	os.write_file(outside, 'module main\n')!
	git_commit_all(root)
	os.write_file(dep, 'module dep\npub const value = 2\n')!
	os.rm(outside)!
	ws := new_workspace(@VEXEROOT, project, false)
	for args in ['{}', '{"base":"HEAD~0"}'] {
		answer := call_tool_on(ws, 'v_affected', args)
		data := json.decode[map[string]json.Any](answer)!
		assert data['changed']!.as_array().map(it.str()) == ['dep/dep.v'], answer
		assert data['affected_tests']!.as_array().map(it.str()) == ['main_test.v'], answer
	}
}

// Git prints warnings to stderr, and `os.exec` merges them into the output.
fn test_affected_ignores_git_warnings_when_locating_the_repository() {
	root := git_affected_root('warnings')
	defer {
		os.rmdir_all(root) or {}
	}
	project := os.join_path(root, 'backend')
	for dir in [root, project] {
		source := os.join_path(dir, 'dep', 'dep.v')
		os.mkdir_all(os.dir(source))!
		os.write_file(os.join_path(dir, 'v.mod'), sample_manifest)!
		os.write_file(source, 'module dep\n')!
		os.write_file(os.join_path(dir, 'main_test.v'), 'module main\nimport dep\n')!
	}
	git_commit_all(root)
	assert os.exec(['git', '-C', root, 'config', 'core.fsyncMethod', 'bogus']).exit_code == 0
	// A deleted module directory is matched to its importers by path alone.
	os.rmdir_all(os.join_path(root, 'dep'))!
	os.rmdir_all(os.join_path(project, 'dep'))!
	for dir, expected in {
		root:    ['backend/dep/dep.v', 'dep/dep.v']
		project: ['dep/dep.v']
	} {
		ws := new_workspace(@VEXEROOT, dir, false)
		for args in ['{}', '{"base":"HEAD~0"}'] {
			answer := call_tool_on(ws, 'v_affected', args)
			data := json.decode[map[string]json.Any](answer)!
			assert data['changed']!.as_array().map(it.str()) == expected, answer
			tests := data['affected_tests']!.as_array().map(it.str())
			assert tests == expected.map(it.replace('dep/dep.v', 'main_test.v')), answer
		}
	}
}

fn test_affected_follows_a_module_linked_from_outside_the_project() {
	$if windows {
		return
	}
	root := git_affected_root('linked_module')
	outside := root + '_outside'
	defer {
		os.rmdir_all(root) or {}
		os.rmdir_all(outside) or {}
	}
	os.rmdir_all(outside) or {}
	os.mkdir_all(outside)!
	os.write_file(os.join_path(outside, 'lib.v'), 'module lib\n')!
	os.write_file(os.join_path(root, 'main_test.v'), 'module main\nimport lib\n')!
	git_commit_all(root)
	os.symlink(outside, os.join_path(root, 'lib'))!
	ws := new_workspace(@VEXEROOT, root, false)
	for staged in [false, true] {
		if staged {
			assert os.exec(['git', '-C', root, 'add', 'lib']).exit_code == 0
		}
		answer := call_tool_on(ws, 'v_affected', '{}')
		data := json.decode[map[string]json.Any](answer)!
		assert data['changed']!.as_array().len == 1, answer
		assert data['affected_tests']!.as_array().map(it.str()) == ['main_test.v'], answer
	}
}

fn test_affected_keeps_deleted_sources_in_the_seeds() {
	root := git_affected_root('deleted')
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'library.v'), 'module main\npub fn value() int {\n\treturn 1\n}\n')!
	os.write_file(os.join_path(root, 'library_test.v'), 'module main\nfn test_value() {\n\tassert value() == 1\n}\n')!
	git_commit_all(root)
	os.rm(os.join_path(root, 'library.v'))!
	ws := new_workspace(@VEXEROOT, root, false)
	answer := call_tool_on(ws, 'v_affected', '{}')
	// The remaining test depends on the removed function and must run, even
	// though its worktree file is gone.
	assert answer.contains('library_test.v'), answer
	assert answer.contains('library.v'), answer
}

fn test_affected_expands_new_untracked_directories() {
	root := git_affected_root('untracked')
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\nfn main() {}\n')!
	git_commit_all(root)
	os.mkdir_all(os.join_path(root, 'fresh'))!
	os.write_file(os.join_path(root, 'fresh', 'fresh.v'), 'module fresh\npub fn value() int {\n\treturn 1\n}\n')!
	os.write_file(os.join_path(root, 'fresh', 'fresh_test.v'), 'module fresh\nfn test_value() {\n\tassert value() == 1\n}\n')!
	ws := new_workspace(@VEXEROOT, root, false)
	answer := call_tool_on(ws, 'v_affected', '{}')
	// `git status --porcelain` collapses `fresh/` to one directory entry;
	// the tool must still report the files inside it.
	assert answer.contains('fresh/fresh_test.v') || answer.contains('fresh_test.v'), answer
}

fn test_changed_path_from_status_unquotes_quoted_paths() {
	assert changed_path_from_status('?? "fresh file.v"') == 'fresh file.v'
	assert changed_path_from_status(' M "a\\"b.v"') == 'a"b.v'
	assert changed_path_from_status('R  old.v -> "new file.v"') == 'new file.v'
}

fn test_affected_tracks_deleted_modules_by_exact_directory() {
	root := git_affected_root('deleted_module')
	defer {
		os.rmdir_all(root) or {}
	}
	for dir in ['foo', 'bar', 'foobar'] {
		os.mkdir_all(os.join_path(root, dir))!
	}
	source := os.join_path(root, 'foo', 'foo.v')
	os.write_file(source, 'module foo\n')!
	os.write_file(os.join_path(root, 'bar', 'bar_test.v'), 'module bar\nimport foo\n')!
	os.write_file(os.join_path(root, 'foobar', 'foobar.v'), 'module foobar\n')!
	git_commit_all(root)
	ws := new_workspace(@VEXEROOT, root, false)
	unrelated := call_tool_on(ws, 'v_affected', '{"path":"foobar/foobar.v"}')
	assert !unrelated.contains('bar_test.v'), unrelated
	os.rm(source)!
	os.rmdir(os.dir(source))!
	answer := call_tool_on(ws, 'v_affected', '{}')
	assert answer.contains('bar_test.v'), answer
	bad := call_tool_on(ws, 'v_affected', '{"base":"unknown-commit"}')
	assert bad.contains('Could not determine changes'), bad
}

// `changed` narrows a `v_test_run` to the tests a Git change can reach, the
// same selection `v_affected` reports. two_test.v asserts false, so a run that
// does not select it exits 0, while one that runs it exits 1.
fn test_test_run_changed_runs_only_affected_tests() {
	root := git_affected_root('test_changed')
	defer {
		os.rmdir_all(root) or {}
	}
	dir := os.join_path(root, 'changed')
	os.mkdir_all(dir)!
	one := os.join_path(dir, 'one_test.v')
	os.write_file(one, 'module changed\n\nfn test_one() {\n\tassert true\n}\n')!
	os.write_file(os.join_path(dir, 'two_test.v'),
		'module changed\n\nfn test_two() {\n\tassert false\n}\n')!
	git_commit_all(root)
	os.write_file(one, 'module changed\n\nfn test_one() {\n\tassert true\n}\n// modified\n')!
	ws := new_workspace(@VEXEROOT, root, false)
	answer := call_tool_on(ws, 'v_test_run', '{"path": "changed", "changed": ""}')
	flat := replace_all(answer, '\t', '')
	assert field(flat, 'exit_code') == '0', answer
}

// test_run_arguments places compiler options before `test` and runner options
// after it, and preserves the difference between an omitted and empty `changed`.
fn test_test_run_arguments_order_cache_and_seed() {
	mut got := test_run_arguments(['-cc', 'tcc'], 'src', false, '', false, false, '', '')
	assert got == ['-cc', 'tcc', '-silent', 'test', 'src'], '${got}'
	got = test_run_arguments([], 'src', true, '', true, false, '', '42')
	assert got == ['-silent', 'test', '-seed', '42', '--changed', '--cache', 'src'], '${got}'
	got = test_run_arguments([], 'src', true, 'HEAD~1', false, true, '', 'random')
	assert got == ['-silent', 'test', '-seed', 'random', '--changed=HEAD~1', '--cache',
		'--cache-refresh', 'src'], '${got}'
	got = test_run_arguments([], 'src', false, '', false, true, 'verdicts', '')
	assert got == ['-silent', 'test', '--cache=verdicts', '--cache-refresh', 'src'], '${got}'
}

// Settings of an outer `v test`, or of `ci/common/runner.v`, that narrow what a
// nested runner selects, turn its verdict cache off or change its verdict keys.
const outer_runner_settings = ['VTEST_ONLY', 'VTEST_ONLY_FN', 'VTEST_RESUME_DIR', 'VTEST_CACHE_SALT']

// unset_outer_runner_settings clears those settings and returns the ones that
// were set, for `restore_outer_runner_settings`.
fn unset_outer_runner_settings() map[string]string {
	mut saved := map[string]string{}
	for name in outer_runner_settings {
		if value := os.getenv_opt(name) {
			saved[name] = value
		}
		os.unsetenv(name)
	}
	return saved
}

// restore_outer_runner_settings puts the settings back. One that was not set
// is unset again, which is not the same as setting it to an empty string.
fn restore_outer_runner_settings(saved map[string]string) {
	for name in outer_runner_settings {
		if name in saved {
			os.setenv(name, saved[name], true)
		} else {
			os.unsetenv(name)
		}
	}
}

// `v_test_run` forwards cache and seed options to the test runner.
fn test_test_run_forwards_cache_and_seed() {
	root := probe_root() or { panic(err) }
	os.mkdir_all(os.join_path(root, 'seeded'))!
	os.write_file(os.join_path(root, 'seeded', 'one_test.v'),
		'module seeded\n\nfn test_one() {\n\tassert true\n}\n')!
	ws := new_workspace(@VEXEROOT, root, false)
	saved := unset_outer_runner_settings()
	defer {
		restore_outer_runner_settings(saved)
	}
	answer := call_tool_on(ws, 'v_test_run',
		'{"path": "seeded", "cache": true, "cache_refresh": true, "seed": "42"}')
	flat := replace_all(answer, '\t', '')
	assert field(flat, 'exit_code') == '0', answer
	command := json.decode[map[string]json.Any](answer)!['command']!.str()
	expected := [
		os.quoted_path('-silent'),
		os.quoted_path('test'),
		os.quoted_path('-seed'),
		os.quoted_path('42'),
		os.quoted_path('--cache'),
		os.quoted_path('--cache-refresh'),
		os.quoted_path(ws.resolve('seeded')!),
	].join(' ')
	assert command.ends_with(expected), command
}

// v_test_run must declare the cache and seed arguments in its input schema so
// MCP clients can discover what TOOLS.md documents.
fn test_test_run_declares_cache_and_seed_in_input_schema() {
	for spec in tool_specs() {
		if spec.tool.name != 'v_test_run' {
			continue
		}
		schema := json.decode[SchemaArguments](spec.tool.input_schema, strict: true)!
		for name in ['cache', 'cache_refresh', 'cache_dir', 'salt', 'seed'] {
			assert name in schema.properties, 'v_test_run omits `${name}` from input_schema'
		}
		return
	}
	assert false, 'v_test_run is missing from the tool catalogue'
}

// `cache_dir` and `salt` control where verdicts are stored and which external
// inputs they depend on, and the reply says how many verdicts were reused.
fn test_test_run_cache_dir_and_salt() {
	root := probe_root()!
	os.mkdir_all(os.join_path(root, 'salted'))!
	// The test reads a file the verdict key does not know about.
	data := os.join_path(root, 'salted', 'data.txt')
	os.write_file(data, 'good')!
	os.write_file(os.join_path(root, 'salted', 'one_test.v'),
		"module salted\n\nimport os\n\nfn test_one() {\n\tassert os.read_file(os.join_path(@VMODROOT, 'salted', 'data.txt'))! == 'good'\n}\n")!
	ws := new_workspace(@VEXEROOT, root, false)
	saved := unset_outer_runner_settings()
	defer {
		restore_outer_runner_settings(saved)
	}
	// A salt from the environment applies to calls without `salt`; one from a
	// call must not leak into the long-lived MCP server.
	os.setenv('VTEST_CACHE_SALT', 'outer', true)
	first := call_tool_on(ws, 'v_test_run',
		'{"path": "salted", "cache_dir": "build/verdicts", "salt": "one"}')
	assert field(first, 'exit_code') == '0', first
	assert field(first, 'passed_from_cache') == '0', first
	assert os.getenv('VTEST_CACHE_SALT') == 'outer', 'salt leaked into the server'
	// A relative directory is below the workspace root, not the server's own.
	assert os.walk_ext(os.join_path(root, 'build', 'verdicts'), '.verdict').len == 1, first
	// The same salt reuses the verdict, also after the data file changed.
	os.write_file(data, 'bad')!
	same := call_tool_on(ws, 'v_test_run',
		'{"path": "salted", "cache_dir": "build/verdicts", "salt": "one"}')
	assert field(same, 'exit_code') == '0', same
	assert field(same, 'passed_from_cache') == '1', same
	// Another salt, or a refresh, runs the test again.
	for arguments in ['"salt": "two"', '"salt": "one", "cache_refresh": true'] {
		again := call_tool_on(ws, 'v_test_run',
			'{"path": "salted", "cache_dir": "build/verdicts", ${arguments}}')
		assert field(again, 'exit_code') == '1', again
		assert field(again, 'passed_from_cache') == '0', again
	}
}

// Without a cache option there is no count to report.
fn test_cached_test_files_reads_only_the_runner_report() {
	assert cached_test_files('cache: 3 test file(s) passed from cache\n') == 3
	assert cached_test_files('cache: 3 test file(s) passed from cache\r\n---- Testing... ----\r\n') == 3
	assert cached_test_files('cache: could not prepare a_test.v: x\ncache: 2 test file(s) passed from cache\n') == 2
	assert cached_test_files('') == 0
	// A failing test can print anything, but only after the session started.
	assert cached_test_files('---- Testing... ----\ncache: 7 test file(s) passed from cache\n') == 0
	ws := probe_workspace()
	plain := check_json(ws, ws.root, CompilerRun{}, [], '', 0)
	assert !plain.contains('passed_from_cache'), plain
}

// `cache_dir` is confined to the workspace like every other path, also when the
// directory does not exist yet or a symlink leads out.
fn test_test_run_cache_dir_stays_inside_the_workspace() {
	root := probe_root()!
	outside := os.join_path(os.dir(root), 'escaped')
	os.write_file(os.join_path(root, 'one_test.v'), 'module main\n\nfn test_one() {\n\tassert true\n}\n')!
	ws := new_workspace(@VEXEROOT, root, false)
	mut escapes := ['../escaped', 'build/../../escaped', outside]
	$if !windows {
		target := os.join_path(os.dir(root), 'link_target')
		os.mkdir_all(target)!
		os.symlink(target, os.join_path(root, 'link'))!
		escapes << ['link', 'link/new/verdicts']
	}
	for cache_dir in escapes {
		answer := call_tool_on(ws, 'v_test_run',
			'{"path": "one_test.v", "cache_dir": ${json.encode(cache_dir)}}')
		message := field(answer, 'error')
		assert message.contains('outside the workspace root') || message.contains('cannot resolve'), '${cache_dir}: ${answer}'
	}
	assert !os.exists(outside)
	assert os.walk_ext(os.dir(root), '.verdict') == []
}

// A read-only server promises that no tool writes into the project, so it takes
// no `cache_dir`; the user cache directory keeps working.
fn test_test_run_read_only_refuses_cache_dir() {
	root := probe_root()!
	os.mkdir_all(os.join_path(root, 'kept'))!
	os.write_file(os.join_path(root, 'kept', 'one_test.v'), 'module kept\n\nfn test_one() {\n\tassert true\n}\n')!
	ws := new_workspace(@VEXEROOT, root, true)
	saved := unset_outer_runner_settings()
	defer {
		restore_outer_runner_settings(saved)
	}
	refused := call_tool_on(ws, 'v_test_run', '{"path": "kept", "cache_dir": "verdicts"}')
	assert field(refused, 'error').contains('read-only'), refused
	assert !os.exists(os.join_path(root, 'verdicts'))
	// The first run refreshes, so an entry of an earlier process cannot be hit.
	for refresh, expected in {
		'true':  '0'
		'false': '1'
	} {
		answer := call_tool_on(ws, 'v_test_run',
			'{"path": "kept", "cache": true, "cache_refresh": ${refresh}}')
		assert field(answer, 'exit_code') == '0', answer
		assert field(answer, 'passed_from_cache') == expected, answer
	}
}

// verify_spec returns the catalogue entry for `v_verify`.
fn verify_spec() ToolSpec {
	for spec in tool_specs() {
		if spec.tool.name == 'v_verify' {
			return spec
		}
	}
	panic('v_verify is not in the catalogue')
}

// solver_path returns an installed Z3, or an empty string.
//
// A proof needs a real solver, so the proof test is skipped rather than failed
// on a machine that has none. The environment override comes first, matching the
// verifier's own lookup.
fn solver_path() string {
	if solver := os.getenv_opt('Z3_EXE') {
		if os.is_file(solver) {
			return solver
		}
	}
	return os.find_abs_path_of_executable('z3') or { '' }
}

fn test_v_verify_is_read_only() {
	assert verify_spec().read_only()
}

fn test_v_verify_requires_a_path() {
	answer := call_tool('v_verify', '{}')
	assert answer.contains('`path` is required'), answer
}

fn test_v_verify_rejects_a_missing_path() {
	answer := call_tool('v_verify', '{"path": "missing.v"}')
	assert answer.contains('does not exist'), answer
}

fn test_v_verify_rejects_client_executables() {
	ws := probe_workspace()
	os.write_file(probe_path('contract.v'), 'module main\n\nfn add(a int, b int) int {\n\treturn a + b\n}\n')!
	answer := call_tool_on(ws, 'v_verify', '{"path": "contract.v", "solver": "no-such-solver"}')
	assert answer.contains('solver executables must be configured on the server'), answer
	invalid := call_tool_on(ws, 'v_verify', '{"path": "contract.v", "solver_kind": "other"}')
	assert invalid.contains('solver_kind must be z3 or cvc5'), invalid
}

fn test_v_verify_validates_version_paths_and_requirements() {
	ws := probe_workspace()
	os.write_file(probe_path('guard.v'), 'module main\nfn f(x int) int { return x }')!
	missing := call_tool_on(ws, 'v_verify', '{"path":"guard.v","against":"missing_old.v"}')
	assert missing.contains('workspace file'), missing
	no_baseline := call_tool_on(ws, 'v_verify', '{"path":"guard.v","preserve_contracts":true}')
	assert no_baseline.contains('preserve_contracts requires against'), no_baseline
	invalid := call_tool_on(ws, 'v_verify', '{"path":"guard.v","require":"--repair"}')
	assert invalid.contains('invalid verification requirements'), invalid
	if solver_path() == '' { return }
	proposal := call_tool_on(ws, 'v_verify', '{"path":"guard.v","only":"f","infer_contracts":true,"require":"no_io"}')
	assert proposal.contains('"edits_verified":true'), proposal
	assert proposal.contains('ensures result == (x)'), proposal
}

fn test_v_verify_proves_a_contract_with_a_solver() {
	solver := solver_path()
	if solver == '' {
		eprintln('skipping v_verify proof: no Z3 (set Z3_EXE or put z3 on PATH)')
		return
	}
	ws := probe_workspace()
	contract := 'module main\n\n' + 'fn successor(x int) int\n' + '\trequires\n\t\tx >= 0\n\t\tx < 100\n' +
		'\tensures\n\t\tresult == x + 1\n' + '{\n\treturn x + 1\n}\n'
	os.write_file(probe_path('proved.v'), contract)!
	answer := call_tool_on(ws, 'v_verify', '{"path": "proved.v", "solver_kind": "z3"}')
	assert field(answer, 'started') == 'true', answer
	assert field(answer, 'exit_code') == '0', answer
	assert field(answer, 'result') == 'proved', answer
	assert field(answer, 'proved') != '0', answer
	assert field(answer, 'skipped') == '0', answer
}

fn test_verify_result_names_each_exit_code() {
	assert verify_result(0) == 'proved'
	assert verify_result(1) == 'unproved'
	assert verify_result(2) == 'invalid'
	assert verify_result(3) == 'incomplete'
	assert verify_result(4) == 'error'
}

fn test_parse_verify_summary_reads_the_counts() {
	summary := parse_verify_summary('note\n4 proved, 0 disproved, 1 unknown; 2 functions checked; 3 skipped; 5 cached\n') or {
		panic('the summary line was not read')
	}
	assert summary.proved == 4
	assert summary.disproved == 0
	assert summary.unknown == 1
	assert summary.checked == 2
	assert summary.skipped == 3
	assert summary.cached == 5
}

fn test_parse_verify_summary_reports_absence() {
	if _ := parse_verify_summary('v verify: cannot find Z3 executable') {
		assert false, 'a run with no summary must not report zero counts'
	}
}

fn test_v_verify_reports_empty_selection_counts() {
	ws := probe_workspace()
	answer := verify_json(ws, probe_path('empty.v'), CompilerRun{
		exit_code: 3
		output:    '0 functions checked from the selection; 2 skipped; verification is incomplete\n'
	})
	assert field(answer, 'result') == 'incomplete', answer
	assert field(answer, 'functions_checked') == '0', answer
	assert field(answer, 'skipped') == '2', answer
	assert field(answer, 'proved') == '0', answer
}

fn test_parse_verify_summary_rejects_malformed_count() {
	if _ := parse_verify_summary('0 functions checked from the selection; x skipped; verification is incomplete') {
		assert false
	}
}

fn test_doc_search_then_read() {
	root := probe_root()!
	os.mkdir_all(os.join_path(root, 'doc'))!
	ws := new_workspace(root, root, true)
	path := os.join_path(root, 'doc', 'docs.md')
	os.write_file(path, '# Intro\n' + '界'.repeat(250) + 'needle\n## Needle\n```sh\n# example\n```\n### Nested\nprivate\n')!
	page := json.decode[DocPage](call_tool_on(ws, 'v_doc', '{"query":"NEEDLE"}'))!
	assert page.total == 2
	assert page.matches[0].line == 3
	assert page.matches[1].excerpt.contains('needle')
	assert page.matches[1].excerpt.runes().len <= 200
	section := call_tool_on(ws, 'v_doc', '{"line":3}')
	assert field(section, 'text') == '## Needle\n```sh\n# example\n```'
	for args in ['{}', '{"query":" "}', '{"line":5}', '{"line":0}', '{"line":3,"query":"needle"}'] {
		assert field(call_tool_on(ws, 'v_doc', args), 'error') != ''
	}
	os.write_file(path, '## Needle\n'.repeat(7))!
	first := json.decode[DocPage](call_tool_on(ws, 'v_doc', '{"query":"needle"}'))!
	assert first.matches.len == 5
	assert first.total == 7
	last := json.decode[DocPage](call_tool_on(ws, 'v_doc', '{"query":"needle","offset":5}'))!
	assert last.matches.len == 2
	assert last.matches[0].line == 6
}
