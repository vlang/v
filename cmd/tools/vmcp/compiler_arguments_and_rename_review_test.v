module main

import os
import json2 as json

fn test_run_applies_compiler_flags_and_preserves_each_program_argument() {
	root := os.join_path(os.vtmp_dir(), 'mcp compiler argv review ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\nimport os\nfn main() {\n\tprintln(\$d("proof", "missing"))\n\tfor i, arg in os.args[1..] {\n\t\tprintln("\${i}:\${arg.len}:\${arg}")\n\t}\n}\n')!
	ws := Workspace{ compiler: @VEXE, root: os.real_path(root) }
	response := tool_run(&ws, '{"target":"main.v","flags":["-d","proof=present"],"args":["one argument","","\$literal","quote \\\" and punctuation ;","%PATH%","C:\\\\trailing\\\\"]}')
	result := json.decode[map[string]json.Any](response)!
	assert 'started' in result, response
	assert result['started']!.str() == 'true', response
	assert result['exit_code']!.int() == 0, response
	assert result['output']!.str() == 'present\n0:12:one argument\n1:0:\n2:8:\$literal\n3:25:quote " and punctuation ;\n4:6:%PATH%\n5:12:C:\\trailing\\', response
}

fn test_run_compiler_preserves_merged_output_and_reports_a_missing_executable() {
	root := os.join_path(os.vtmp_dir(), 'mcp compiler launch review ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'streams.v'), 'module main\nfn main() {\n\tprintln("exec failed (program output)")\n\tprintln("out")\n\teprintln("err")\n}\n')!
	ws := Workspace{ compiler: @VEXE, root: os.real_path(root) }
	result := run_compiler(&ws, ['run', os.join_path(root, 'streams.v')])
	assert result.started(), result.output
	assert result.exit_code == 0, result.output
	assert result.output.starts_with('exec failed (program output)'), result.output
	assert result.output.contains('out\n') && result.output.contains('err\n'), result.output
	$if !windows {
		missing := Workspace{ compiler: os.join_path(root, 'absent compiler'), root: os.real_path(root) }
		failed := run_compiler(&missing, ['version'])
		assert !failed.started(), failed.output
		assert failed.exit_code != 0, failed.output
	}
}

fn test_run_compiler_uses_workspace_directory_and_keeps_parent_directory() {
	parent_directory := os.getwd()
	root := os.join_path(os.vtmp_dir(), 'mcp compiler cwd review ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'relative.txt'), 'workspace data')!
	os.write_file(os.join_path(root, 'main.v'), 'module main\nimport os\nfn main() {\n\tprintln(os.getwd())\n\tprintln(os.read_file("relative.txt") or { panic(err) })\n}\n')!
	ws := Workspace{ compiler: @VEXE, root: os.real_path(root) }
	result := run_compiler(&ws, ['run', 'main.v'])
	assert result.started(), result.launch_error
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == '${ws.root}\nworkspace data', result.output
	assert os.getwd() == parent_directory
	$if !windows {
		// VEXE may be a bare executable name, which must retain PATH lookup.
		path_lookup := Workspace{ compiler: 'pwd', root: ws.root }
		looked_up := run_compiler(&path_lookup, [])
		assert looked_up.started(), looked_up.launch_error
		assert looked_up.exit_code == 0, looked_up.output
		assert looked_up.output.trim_space() == ws.root, looked_up.output
	} $else {
		// The same PATH lookup on Windows. whoami rejects an injected
		// `-agent-errors`, so a flag that leaks into every invocation fails
		// the exit code instead of passing silently.
		path_lookup := Workspace{ compiler: 'whoami', root: ws.root }
		looked_up := run_compiler(&path_lookup, [])
		assert looked_up.started(), looked_up.launch_error
		assert looked_up.exit_code == 0, looked_up.output
		assert looked_up.output.trim_space() != '', looked_up.output
	}
}

fn test_run_compiler_refuses_an_inaccessible_workspace_before_launching() {
	$if windows {
		return
	}
	// A privileged process may bypass directory permissions.
	if os.getuid() == 0 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'mcp inaccessible workspace review ${os.getpid()}')
	os.mkdir_all(root)!
	os.chmod(root, 0o000)!
	defer {
		os.chmod(root, 0o700) or {}
		os.rmdir_all(root) or {}
	}
	ws := Workspace{ compiler: @VEXE, root: root }
	result := run_compiler(&ws, ['version'])
	assert !result.started(), result.output
	assert result.launch_error.contains('not searchable'), result.launch_error
	assert result.output == '', result.output
	// chdir needs search permission; directory listing permission is unnecessary.
	os.chmod(root, 0o111)!
	searchable := run_compiler(&ws, ['version'])
	assert searchable.started(), searchable.launch_error
	assert searchable.exit_code == 0, searchable.output
}

const rename_review_source = "module main\nstruct Host {}\nfn (h Host) hello() int { return 42 }\nfn main() {\n\thello := Host{}\n\tprintln(hello.hello())\n\tbound := hello.hello\n\tprintln(bound())\n\tprintln('hello') // hello\n}\n"

fn rename_review_workspace(source string) Workspace {
	root := os.join_path(os.vtmp_dir(), 'vmcp_rename_method_review_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), source) or { panic(err) }
	return new_workspace(@VEXEROOT, root, false)
}

fn test_method_rename_preserves_the_signature_and_receiver_and_compiles() {
	ws := rename_review_workspace(rename_review_source)
	defer { os.rmdir_all(ws.root) or {} }
	path := os.join_path(ws.root, 'main.v')
	plan := tool_rename_symbol(&ws, '{"name":"hello","new_name":"greet"}')
	assert !plan.contains('"error"'), plan
	assert os.read_file(path)! == rename_review_source
	hits := rename_hits(path, 'hello')
	assert hits.len == 6, '${hits}'
	result := tool_rename_symbol(&ws, '{"name":"hello","new_name":"greet","dry_run":false}')
	assert !result.contains('"error"'), result
	after := os.read_file(path)!
	assert after.contains('fn (h Host) greet() int { return 42 }'), after
	assert after.contains('println(greet.greet())'), after
	assert after.contains('bound := greet.greet'), after
	assert after.contains("println('hello') // hello"), after
	checked := os.exec([@VEXE, '-no-memory-limit', '-no-retry-compilation', '-check', path])
	assert checked.exit_code == 0, checked.output
}

fn test_method_rename_rejects_stale_same_length_source_without_writing() {
	ws := rename_review_workspace(rename_review_source)
	defer { os.rmdir_all(ws.root) or {} }
	path := os.join_path(ws.root, 'main.v')
	hits := rename_hits(path, 'hello')
	changed := rename_review_source.replace('hello', 'other')
	os.write_file(path, changed)!
	apply_rename(path, hits, 'hello', 'greet') or {
		assert err.msg().contains('not `hello`'), err.msg()
		assert os.read_file(path)! == changed
		return
	}
	assert false, 'stale same-length source must refuse the rename'
}

fn test_method_rename_preserves_receiver_identifiers_containing_the_method_name() {
	source := rename_review_source.replace('hello :=', 'myhello :=').replace('hello.hello',
		'myhello.hello')
	ws := rename_review_workspace(source)
	defer { os.rmdir_all(ws.root) or {} }
	path := os.join_path(ws.root, 'main.v')
	assert rename_hits(path, 'hello').len == 3
	result := tool_rename_symbol(&ws, '{"name":"hello","new_name":"greet","dry_run":false}')
	assert !result.contains('"error"'), result
	after := os.read_file(path)!
	assert after.contains('myhello := Host{}'), after
	assert after.contains('println(myhello.greet())'), after
	assert after.contains('bound := myhello.greet'), after
	assert after.contains("println('hello') // hello"), after
	checked := os.exec([@VEXE, '-no-memory-limit', '-no-retry-compilation', '-check', path])
	assert checked.exit_code == 0, checked.output
}

fn test_rename_escaped_method_keeps_the_program_compilable() {
	root := os.join_path(os.vtmp_dir(), 'vmcp_rename_escaped_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	source := 'module main\nstruct Host {}\nfn (h Host) hello() int { return 42 }\nfn main() {\n h := Host{}\n assert h.@hello() == 42\n}\n'
	os.write_file(path, source)!
	ws := Workspace{
		...new_workspace(@VEXEROOT, root, false)
		compiler: @VEXE
	}
	before := run_compiler(ws, ['-check', path])
	assert before.exit_code == 0, before.output
	answer := tool_rename_symbol(ws, '{"name":"hello","new_name":"greet","paths":["main.v"],"dry_run":false}')
	after := os.read_file(path)!
	assert after == source.replace('hello', 'greet'), answer
	assert after.contains('h.@greet()')
	checked := run_compiler(ws, ['-check', path])
	assert checked.exit_code == 0, checked.output
}

fn test_rename_struct_field_updates_initializer_keys_and_keeps_the_program_compilable() {
	root := os.join_path(os.vtmp_dir(), 'vmcp_rename_field_init_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	ws := Workspace{
		...new_workspace(@VEXEROOT, root, false)
		compiler: @VEXE
	}
	for source in [
		'module main\nstruct Host { hello int }\nfn main() { h := Host{hello: 42}; assert h.hello == 42 }\n',
		'module main
struct Host { hello int }
struct Nested { hello Host }
fn main() {
 hello := 42
 h := Host{
  hello:
   hello // keep hello
 }
 nested := Nested{
  hello: Host{
   hello: 42
  }
 }
 copied := Host{...h, hello: 43}
 assert h.hello == 42
 assert nested.hello.hello == 42
 assert copied.hello == 43
 println("hello") // keep hello
}
',
	] {
		os.write_file(path, source)!
		before := run_compiler(ws, ['-check', path])
		assert before.exit_code == 0, before.output
		plan := tool_rename_symbol(ws, '{"name":"hello","new_name":"greet","paths":["main.v"]}')
		assert !plan.contains('"error"'), plan
		assert os.read_file(path)! == source
		result := tool_rename_symbol(ws, '{"name":"hello","new_name":"greet","paths":["main.v"],"dry_run":false}')
		assert !result.contains('"error"'), result
		after := os.read_file(path)!
		expected := source.replace('hello', 'greet').replace('keep greet', 'keep hello').replace('println("greet")',
			'println("hello")')
		assert after == expected, result
		checked := run_compiler(ws, ['-check', path])
		assert checked.exit_code == 0, checked.output
	}
}

fn test_rename_type_updates_parameters_return_types_and_fields_and_compiles() {
	root := os.join_path(os.vtmp_dir(), 'vmcp_rename_type_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	ws := Workspace{
		...new_workspace(@VEXEROOT, root, false)
		compiler: @VEXE
	}
	source := 'module main
struct Host {
	name string
}
struct Box {
	inner Host
	list []Host
}
fn show(h Host, box Box) Host {
	return Host{
		name: h.name
	}
}
fn main() {
	h := Host{
		name: "x"
	}
	b := Box{
		inner: h
		list: [h]
	}
	println(show(h, b).name)
}
'
	os.write_file(path, source)!
	before := run_compiler(ws, ['-check', path])
	assert before.exit_code == 0, before.output
	refs := tool_references(ws, '{"path":"main.v","name":"Host"}')
	assert refs.contains('"count":\t7') || refs.contains('"count": 7'), refs
	plan := tool_rename_symbol(&ws, '{"name":"Host","new_name":"Server","paths":["main.v"]}')
	assert !plan.contains('"error"'), plan
	assert os.read_file(path)! == source
	result := tool_rename_symbol(&ws, '{"name":"Host","new_name":"Server","paths":["main.v"],"dry_run":false}')
	assert !result.contains('"error"'), result
	after := os.read_file(path)!
	assert after.contains('struct Server'), after
	assert after.contains('inner Server'), after
	assert after.contains('list []Server'), after
	assert after.contains('fn show(h Server, box Box) Server'), after
	assert after.contains('return Server{'), after
	assert after.contains('h := Server{'), after
	checked := run_compiler(ws, ['-check', path])
	assert checked.exit_code == 0, checked.output
}
