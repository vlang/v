// vtest ownership
import os

const anonymous_cleanup_source = r'
struct State {
mut:
	n int
}

fn make(n int) []string {
	return ["a".repeat(n), "b".repeat(n)]
}

fn invoke(mut state State, callback fn (mut State) !) {
	callback(mut state) or { panic(err) }
}

fn main() {
	k := 3
	mut state := State{}
	captured := fn [k] (mut state State) ! {
		names := make(k)
		state.n += names.len
	}
	eprintln("BEGIN captured")
	invoke(mut state, captured)
	invoke(mut state, captured)
	eprintln("END captured")
	uncaptured := fn (mut state State) ! {
		names := make(2)
		state.n += names.len
	}
	eprintln("BEGIN uncaptured")
	invoke(mut state, uncaptured)
	eprintln("END uncaptured")
	early := fn (mut state State) ! {
		names := make(2)
		state.n += names.len
		if state.n > 0 {
			return
		}
	}
	eprintln("BEGIN early")
	invoke(mut state, early)
	eprintln("END early")
	scoped := fn (mut state State) ! {
		{
			names := make(2)
			state.n += names.len
		}
	}
	eprintln("BEGIN scoped")
	invoke(mut state, scoped)
	eprintln("END scoped")
	nested := fn (mut state State) ! {
		outer := make(2)
		state.n += outer.len
		inner := fn (mut state State) ! {
			names := make(2)
			state.n += names.len
		}
		invoke(mut state, inner)
	}
	eprintln("BEGIN nested")
	invoke(mut state, nested)
	eprintln("END nested")
	values := make(2)
	reader := fn [values] (mut state State) ! {
		assert values[0] == "aa"
		names := make(values.len)
		state.n += names.len
	}
	eprintln("BEGIN repeated")
	invoke(mut state, reader)
	invoke(mut state, reader)
	eprintln("END repeated")
	assert state.n == 18
}
'

fn test_anonymous_function_locals_are_freed_at_each_exit() {
	root := os.join_path(os.vtmp_dir(), 'anonymous_cleanup_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, anonymous_cleanup_source)!
	for mode in [['-no-parallel'], []string{}] {
		result := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
			'-autofree', '-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
		assert result.exit_code == 0, '${mode}: ${result.output}'
		for region, expected in {
			'captured':   6
			'uncaptured': 3
			'early':      3
			'scoped':     3
			'nested':     6
			'repeated':   6
		} {
			trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
		}
	}
}
