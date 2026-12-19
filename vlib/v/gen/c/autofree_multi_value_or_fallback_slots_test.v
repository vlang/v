module c

import os

// `a, b := f() or { x, y }` parses the fallback values as a `comma_exprs` block.
// The checker gave it a cleanup slot of its own, which cgen never takes, so
// the frees of later blocks landed in blocks that do not declare them.
fn test_autofree_multi_value_or_fallback_keeps_later_block_frees() ! {
	dir := os.join_path(os.vtmp_dir(), 'autofree_multi_or_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'struct Taken {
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

fn main() {
	println(parse("every 5m x") or { -1 })
	println(parse("every abcd x") or { -2 })
	println(parse("every ab x") or { -3 })
}
')!
	exe := os.join_path(dir, 'main')
	build := os.exec([@VEXE, '-nocache', '-autofree', '-gc', 'none', '-o', exe, source])
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '5\n-2\n-3'
}
