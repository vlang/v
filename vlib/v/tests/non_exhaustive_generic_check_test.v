import os

fn test_generic_non_exhaustive_matches_require_else() ! {
	root := os.join_path(os.vtmp_dir(), 'non_exhaustive_generic_${os.getpid()}')
	module_dir := os.join_path(root, 'openmod')
	os.mkdir_all(module_dir)!
	defer { os.rmdir_all(root) or {} }

	os.write_file(os.join_path(module_dir, 'openmod.v'), 'module openmod

@[non_exhaustive]
pub enum State {
	ready
	done
}

pub struct Start {
}

pub struct Stop {
}

@[non_exhaustive]
pub type Event = Start | Stop
')!
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, 'module main

import openmod

fn state_value[T](s T) int {
	return match s {
		openmod.State.ready {
			1
		}
		openmod.State.done {
			2
		}
	}
}

fn event_value[T](s T) int {
	return match s {
		openmod.Start {
			1
		}
		openmod.Stop {
			2
		}
	}
}

fn main() {
	_ = state_value(openmod.State.ready)
	_ = event_value(openmod.Event(openmod.Start{}))
}
')!
	// This checker probe only needs the fixture module and built-in types.
	result := os.exec([@VEXE, '-no-builtin', '-check', main_path])
	assert result.exit_code != 0, result.output
	assert result.output.contains('match on non-exhaustive `State` from module `openmod` must include `else {}`'), result.output
	assert result.output.contains('match on non-exhaustive `Event` from module `openmod` must include `else {}`'), result.output
}
