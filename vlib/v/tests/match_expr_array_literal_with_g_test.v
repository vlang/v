import os

// The C generator can move an unfinished expression after a branch's `or {}`
// block. A line directive at that boundary must still end with a newline.
fn test_branch_expressions_keep_debug_line_directives_separate() {
	test_dir := os.join_path(os.vtmp_dir(), 'branch_expr_g_test_${os.getpid()}')
	os.mkdir_all(test_dir)!
	defer {
		os.rmdir_all(test_dir) or {}
	}
	source := os.join_path(test_dir, 'test.v')
	out_c := os.join_path(test_dir, 'test.c')
	os.write_file(source, "import os

fn pick() []string {
	home := os.home_dir()
	return match os.user_os() {
		'windows' {
			[os.join_path(os.getenv('LOCALAPPDATA'), 'a'), os.join_path(home, 'b')]
		}
		else {
			[]string{}
		}
	}
}

struct Params {
	initial_max_stream_data_bidi_remote ?u64
	initial_max_stream_data_bidi_local  ?u64
}

fn initial_send_limit_for_stream(locally_initiated bool, peer_params Params) u64 {
	return if locally_initiated {
		peer_params.initial_max_stream_data_bidi_remote or { 0 }
	} else {
		peer_params.initial_max_stream_data_bidi_local or { 0 }
	}
}

struct Conn {
	initial_keys_server   int
	handshake_keys_server ?int
}

fn (c &Conn) process(initial bool) ?int {
	keys := if initial {
		c.initial_keys_server
	} else {
		c.handshake_keys_server or { return none }
	}
	return keys
}

fn main() {
	println(pick())
	println(initial_send_limit_for_stream(true, Params{ initial_max_stream_data_bidi_remote: u64(7) }))
	println(initial_send_limit_for_stream(false, Params{}))
	c := Conn{ initial_keys_server: 3, handshake_keys_server: 5 }
	println(c.process(true) or { -1 })
	println(c.process(false) or { -1 })
}
")!
	res := os.exec([@VEXE, '-g', '-o', out_c, '-b', 'c', source])
	assert res.exit_code == 0, res.output
	generated := os.read_file(out_c)!
	assert generated.contains('#line ')
	assert !generated.contains('"builtin__new_array'), 'found #line directive glued to expression'
	for line in generated.split_into_lines() {
		trimmed := line.trim_left(' \t')
		if !trimmed.starts_with('#line ') {
			continue
		}
		rest := trimmed.all_after_last('"').trim_space()
		assert rest == '', 'found #line directive glued to an expression: ${line}'
	}
}
