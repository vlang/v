module c

import os

// An `or` block in the receiver of a method chain must be checked once. Each
// extra check recorded another cleanup slot for it, so the frees of later
// blocks landed in blocks that do not declare their locals.
fn test_autofree_or_block_in_method_chain_keeps_later_block_frees() ! {
	dir := os.join_path(os.vtmp_dir(), 'autofree_chain_or_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn as_str(n int) ?string {
	if n > 0 {
		return "Host\${n}. "
	}
	return none
}

fn trim(s string) string {
	return s.trim_space()
}

fn collect(items []int) int {
	mut hosts := []string{}
	for n in items {
		host := trim(as_str(n) or { continue }).to_lower().trim_right(".")
		if host != "" {
			hosts << host
		}
	}
	mut total := 0
	if hosts.len > 1 {
		label := "x".repeat(hosts.len)
		total += label.len
	}
	if total > 0 {
		total++
	}
	if total > 1 {
		total++
	}
	return total
}

fn main() {
	println(collect([0, 1, 2]))
}
')!
	exe := os.join_path(dir, 'main')
	build := os.exec([@VEXE, '-nocache', '-autofree', '-gc', 'none', '-o', exe, source])
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '4'
}
