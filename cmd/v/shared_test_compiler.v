module main

import os

// The V3 unit-test runner, `vlib/v/test_all.vsh`, prepares a shared build of `vlib/v/v.v`
// and names that compiler and its source in these variables. CI may supply one optimized build
// before sharding; each runner gets its own copy. Hundreds of tests build the same compiler
// again through `@VEXE`, which is this launcher, so the launcher is the only process that sees
// those requests: a wrapper named by VEXE cannot, because main() points VEXE back at this
// executable before the test compiler reads it.
const shared_test_compiler_env = 'V3_TEST_UNIT_SHARED_V3'
const shared_test_compiler_source_env = 'V3_TEST_UNIT_V3_SRC'
// A runner may also share a build made with `-d ownership`, which ownership tests build.
const shared_test_ownership_compiler_env = 'V3_TEST_UNIT_SHARED_V3_OWNERSHIP'

// reuse_shared_test_compiler serves a build of the unit-test runner's shared V3 compiler with a
// copy of the runner-selected driver for a plain compiler build. The runner may optimize that
// driver with -prod; requests with explicit compiler-build options still build their own.
// It reports whether it served the request; when it did not, the caller builds as usual.
// A copy, unlike a hard link, gives the output its own file identity. The module cache keys
// on it, and a test that rebuilds its compiler expects a different one.
fn reuse_shared_test_compiler(args []string) bool {
	plain_args, ownership := shared_test_compiler_variant(args)
	shared_compiler := os.getenv(if ownership {
		shared_test_ownership_compiler_env
	} else {
		shared_test_compiler_env
	})
	source := os.getenv(shared_test_compiler_source_env)
	if shared_compiler == '' || source == '' || !os.is_executable(shared_compiler) {
		return false
	}
	output := shared_test_compiler_output(plain_args, source) or { return false }
	if os.real_path(output) == os.real_path(shared_compiler) {
		return false
	}
	// Remove the old output first: copying onto it would write through any hard link to it.
	if os.exists(output) {
		os.rm(output) or { return false }
	}
	os.cp(shared_compiler, output) or { return false }
	os.chmod(output, 0o755) or { return false }
	// The runner counts these lines to report how many builds the shared compiler saved.
	mut log := os.open_append(shared_compiler + '.reused') or { return true }
	log.writeln(output) or {}
	unsafe { log.close() }
	return true
}

// shared_test_compiler_variant returns `args` without the one `-d ownership` they may contain, and
// whether they contained it. Other defines, or a second one, keep the request outside the contract.
fn shared_test_compiler_variant(args []string) ([]string, bool) {
	mut found := -1
	for i in 0 .. args.len - 1 {
		if args[i] == '-d' && args[i + 1] == 'ownership' {
			if found >= 0 {
				return args, false
			}
			found = i
		}
	}
	if found < 0 {
		return args, false
	}
	mut plain := args[..found].clone()
	plain << args[found + 2..]
	return plain, true
}

// shared_test_compiler_output returns the `-o` path of `args` when they build `source` with the
// plain driver options and nothing else: `-gc none`, and `-path` entries that resolve modules
// from the vlib of `source`. The runner may optimize its shared driver. Every explicit option
// outside this plain-build contract, including -prod, -cc and -selfhost, must build its own.
fn shared_test_compiler_output(args []string, source string) ?string {
	source_path := os.real_path(source)
	vlib := os.dir(os.dir(source_path))
	mut output := ''
	mut saw_source := false
	mut saw_gc_none := false
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg in ['-gc', '-path', '-o'] {
			if i + 1 >= args.len {
				return none
			}
			value := args[i + 1]
			if arg == '-gc' {
				if value != 'none' {
					return none
				}
				saw_gc_none = true
			} else if arg == '-path' {
				if !shared_test_compiler_path_is_vlib(value, vlib) {
					return none
				}
			} else {
				if output != '' {
					return none
				}
				output = value
			}
			i += 2
			continue
		}
		if arg.starts_with('-') || saw_source || os.real_path(arg) != source_path {
			return none
		}
		saw_source = true
		i++
	}
	if !saw_source || !saw_gc_none || output == '' {
		return none
	}
	// An extension can select another kind of output, such as C source.
	extension := os.file_ext(os.file_name(output))
	$if windows {
		if extension != '.exe' {
			return none
		}
	} $else {
		if extension != '' {
			return none
		}
	}
	return output
}

// shared_test_compiler_path_is_vlib reports whether the `-path` value `value` looks modules up
// in `vlib` first, as the `-path <vlib>` that built the shared compiler does. `@vmodules` may
// follow, since `vlib/v/v.v` imports only vlib modules.
fn shared_test_compiler_path_is_vlib(value string, vlib string) bool {
	entries := value.split('|')
	for i, entry in entries {
		if entry == '@vlib' || (entry != '' && os.real_path(entry) == vlib) {
			continue
		}
		if entry == '@vmodules' && i > 0 {
			continue
		}
		return false
	}
	return true
}
