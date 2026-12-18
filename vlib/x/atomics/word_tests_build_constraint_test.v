import os
import v.build_constraint

// The legacy word tests call the amd64/i386 inline asm, which MSVC and the
// Windows tcc path cannot compile; their `// vtest build:` gate must skip them there.
fn word_test_constraint(name string) string {
	lines := os.read_lines(os.join_path(@DIR, name)) or { panic(err) }
	assert lines.len > 0
	assert lines[0].starts_with('// vtest build:'), '${name} has no vtest build header'
	return lines[0].all_after(':').trim_space()
}

fn runs_with(constraint string, facts []string) bool {
	env := build_constraint.new_environment(facts, [])
	return env.eval(constraint) or { panic(err) }
}

fn test_word_tests_skip_msvc_and_windows_tcc() {
	for name in ['i32_test.v', 'i64_test.v', 'u32_test.v', 'u64_test.v'] {
		c := word_test_constraint(name)
		assert !runs_with(c, ['windows', 'amd64', 'msvc']), '${name}: runs with MSVC'
		assert !runs_with(c, ['windows', 'i386', 'msvc']), '${name}: runs with MSVC'
		assert !runs_with(c, ['windows', 'amd64', 'tinyc']), '${name}: runs with Windows tcc'
		assert !runs_with(c, ['macos', 'amd64', 'clang']), '${name}: runs on macOS'
		assert !runs_with(c, ['linux', 'arm64', 'gcc']), '${name}: runs on arm64'
		assert runs_with(c, ['windows', 'amd64', 'gcc']), '${name}: skipped on Windows gcc'
		assert runs_with(c, ['windows', 'amd64', 'clang']), '${name}: skipped on Windows clang'
		assert runs_with(c, ['linux', 'amd64', 'gcc']), '${name}: skipped on Linux gcc'
		assert runs_with(c, ['linux', 'amd64', 'tinyc']), '${name}: skipped on Linux tcc'
		assert runs_with(c, ['linux', 'i386', 'gcc']), '${name}: skipped on Linux i386'
	}
}
