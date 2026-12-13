import os
import time
import v.cmdexec

const fastc_expression_defer_root = os.join_path(os.vtmp_dir(),
	'fastc_expression_defer_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_expression_defer_root) or {}
}

fn fastc_expression_defer_program(backend string) !string {
	root := os.join_path(fastc_expression_defer_root, backend)
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'expression_defer.v'), fastc_expression_defer_source)!
	mut fallback_case := ''
	if backend == 'fastc' {
		os.write_file(os.join_path(root, 'nested_if_fallback.v'), fastc_nested_if_fallback_source)!
		fallback_case = '"nested_if_fallback" { check_nested_if_fallback() }
		"all_cases" {
			check_expression_defer() or { panic(err) }
			println("expression_defer")
			check_nested_if_fallback()
			println("nested_if_fallback")
		}'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_EXPRESSION_DEFER_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"expression_defer" { check_expression_defer() or { panic(err) } }
		${fallback_case}
		else { panic("unknown test case") }
	}
}
')!
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-enable-globals', '-nocache',
		'-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, '${backend}: ${build.output}'
	return program
}

fn run_fastc_expression_defer_case(backend string, name string) ! {
	program := fastc_expression_defer_program(backend)!
	batch := backend == 'fastc' && os.getenv('VTEST_ONLY_FN') == ''
	completed := '${program}.passed'
	if batch && os.is_file(completed) {
		return
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_EXPRESSION_DEFER_CASE': if batch { 'all_cases' } else { name }
	})
	assert run.exit_code == 0, '${backend}: ${run.output}'
	if batch {
		assert run.output.split_into_lines() == ['expression_defer', 'nested_if_fallback'], run.output
		os.write_file(completed, '')!
	}
}

const fastc_expression_defer_source = r'module main
__global events = []string{}
struct Decoder { bytes []u8 }
fn (d Decoder) close() { events << "close" }
fn decode(mode int) ![]u8 {
    defer { events << "function" }
    return match mode {
        0 {
            decoder := Decoder{bytes: [u8(4), 2]}
            defer { decoder.close() }
            decoder.bytes
        }
        1 {
            decoder := "other"
            defer { events << decoder }
            [u8(decoder.len)]
        }
        else {
            decoder := Decoder{}
            defer { decoder.close() }
            if mode > 1 { return error("failed") }
            []u8{}
        }
    }
}
fn nested() int {
    defer { events << "outer" }
    return if true {
        mut value := 7
        defer { value = 0; events << "branch" }
        if true {
            defer { events << "inner" }
            value + 2
        } else { 0 }
    } else { 0 }
}
fn tuple() (int, string) {
    return match 0 {
        0 {
            mut value := 42
            defer { value = 0; events << "tuple" }
            value, "saved"
        }
        else { 0, "other" }
    }
}
fn function_cleanup() int {
    result := match 0 {
        0 {
            captured := "captured"
            defer(fn) { events << captured }
            defer { events << "lexical" }
            captured.len
        }
        else { 0 }
    }
    events << "after"
    return result
}
fn check_expression_defer() ! {
    assert decode(0)! == [u8(4), 2]
    assert events == ["close", "function"]
    events.clear()
    assert decode(1)! == [u8(5)]
    assert events == ["other", "function"]
    events.clear()
    decode(2) or { assert err.msg() == "failed" }
    assert events == ["close", "function"]
    events.clear()
    assert nested() == 9
    assert events == ["inner", "branch", "outer"]
    events.clear()
    a, b := tuple()
    assert a == 42 && b == "saved"
    assert events == ["tuple"]
    events.clear()
    assert function_cleanup() == 8
    assert events == ["lexical", "after", "captured"]
}
'

fn test_expression_blocks_run_their_own_defers_after_preserving_the_value() ! {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run_fastc_expression_defer_case(backend, 'expression_defer')!
		}
	}
}

const fastc_nested_if_fallback_source = r'module main

__global fallbacks int

fn choose(values map[string]string, enabled bool) int {
	return if enabled {
		if values["type"] or { fallbacks++; "base" } == "noise" { 1 } else { 0 }
	} else { 2 }
}

fn check_nested_if_fallback() {
	assert choose(map[string]string{}, true) == 0
	assert fallbacks == 1
	assert choose({"type": "noise"}, true) == 1
	assert fallbacks == 1
	assert choose(map[string]string{}, false) == 2
	assert fallbacks == 1
}
'

fn test_fastc_nested_if_value_skips_fallback_braces_in_its_condition() {
	$if macos || linux {
		run_fastc_expression_defer_case('fastc', 'nested_if_fallback')!
	}
}
