module main

import os

const autofree_fallback_dir = os.join_path(os.vtmp_dir(), 'autofree_fallback_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(autofree_fallback_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(autofree_fallback_dir) or {}
}

const autofree_fallback_source = 'import os

struct Taken {
	found bool
	rest  string
}

fn split(s string) ?(string, string) {
	i := s.index(" ") or { return none }
	return s[..i].clone(), s[i + 1..].clone()
}

fn take(s string) !Taken {
	if s == "" {
		return error("empty")
	}
	return Taken{
		found: s.starts_with("5m")
		rest:  s.clone()
	}
}

fn interval(s string) !int {
	if s.len > 3 {
		return error("bad \${s}")
	}
	return 1
}

fn parse(raw string) !int {
	if first, after := split(raw) {
		if first.to_lower() == "every" {
			taken := take(after)!
			if taken.found {
				return 5
			}
			bad, _ := split(after) or { after, "" }
			interval(bad) or { return err }
			return error("Invalid interval `\${bad}`.")
		}
	}
	return 0
}

fn or_fallback() {
	println(parse("every 5m x") or { -1 })
	println(parse("every abcd x") or { -2 })
	println(parse("every ab x") or { -3 })
}

fn f(n int, s string) string {
	a, b := match n {
		0 { "x".repeat(2), "y".repeat(3) }
		else { s.clone(), s.to_upper() }
	}
	if a.len > 0 {
		t := a + b
		println(t)
	}
	c, d := if n > 1 { "p".repeat(n), "q" } else { "r", "s".repeat(2) }
	if c.len > 0 {
		u := c + d
		println(u)
	}
	return a
}

fn match_tail() {
	println(f(0, "hello"))
	println(f(3, "q"))
}

fn take_match(s string) !Taken {
	if s == "" {
		return error("empty")
	}
	return Taken{
		found: s.starts_with("ab")
		rest:  s.clone()
	}
}

fn parse_match(raw string) !int {
	x, y := match raw.len {
		1 { "a".repeat(3), "b".repeat(3) }
		else { raw.clone(), raw.to_upper() }
	}
	if raw.len > 2 {
		taken := take_match(raw)!
		if taken.found {
			return 5
		}
		return 7
	}
	return x.len + y.len
}

fn match_struct() {
	println(parse_match("abc") or { -1 })
	println(parse_match("xyz") or { -1 })
	println(parse_match("q") or { -1 })
}

fn total(vals []?f64, n int) f64 {
	mut sum := 0.0
	for i in 0 .. n {
		v := vals[i] or { 0.5 }
		sum += v
	}
	mut out := 0.0
	if sum > 1.0 {
		label := "x".repeat(int(sum))
		out = label.len
	}
	if out > 0 {
		out += 1
	}
	return out
}

fn option_index() {
	vals := [?f64(1.0), none, ?f64(2.0)]
	println(total(vals, 5))
}

fn main() {
	match os.args[1] {
		"or_fallback" { or_fallback() }
		"match_tail" { match_tail() }
		"match_struct" { match_struct() }
		"option_index" { option_index() }
		else { panic("unknown fallback case") }
	}
}
'

// Build on first use so each test can also run independently.
fn run_autofree_fallback(name string) !string {
	exe := os.join_path(autofree_fallback_dir, 'main' + $if windows { '.exe' } $else { '' })
	if !os.is_file(exe) {
		source := os.join_path(autofree_fallback_dir, 'main.v')
		os.write_file(source, autofree_fallback_source)!
		build := os.exec([@VEXE, '-nocache', '-autofree', '-gc', 'none', '-o', exe, source])
		assert build.exit_code == 0, build.output
	}
	run := os.exec([exe, name])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

// `a, b := f() or { x, y }` parses the fallback values as a `comma_exprs` block.
// The checker gave it a cleanup slot of its own, which cgen never takes, so
// the frees of later blocks landed in blocks that do not declare them.
fn test_autofree_multi_value_or_fallback_keeps_later_block_frees() ! {
	assert run_autofree_fallback('or_fallback')! == '5\n-2\n-3'
}

// A multi-value `match` branch tail is also a `comma_exprs` block, but cgen does
// emit a block for it, so it must keep its cleanup slot.
fn test_autofree_multi_value_match_tail_keeps_later_block_frees() ! {
	assert run_autofree_fallback('match_tail')! == 'xxyyy\nrss\nxx\nqQ\npppq\nq'
}

// A `match` branch tail with two values, followed by a block that declares a value
// with an owned field: its free must stay in that block.
fn test_autofree_multi_value_match_tail_keeps_struct_field_free_in_block() ! {
	assert run_autofree_fallback('match_struct')! == '5\n7\n6'
}

// Indexing an array of options with an `or` block emitted the block twice,
// once for an index out of range and once for an empty element, plus two
// synthetic blocks. Each took a cleanup slot where the checker records one,
// so the frees of later blocks landed in blocks that do not declare them.
fn test_autofree_option_element_index_or_keeps_later_block_frees() ! {
	assert run_autofree_fallback('option_index')! == '5.0'
}
