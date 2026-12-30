import os
import v.tempname

fn c_variadic_call_lines(generated string, names []string) []string {
	mut lines := []string{}
	for line in generated.split_into_lines() {
		for name in names {
			if line.contains('${name}(') {
				lines << line
				break
			}
		}
	}
	return lines
}

const c_variadic_root = os.join_path(os.vtmp_dir(), 'v_c_variadic_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(c_variadic_root) or {}
}

// Build on first use so either test can run independently.
fn c_variadic_binary() !string {
	bin := os.join_path(c_variadic_root, 'v_c_variadic') + $if windows { '.exe' } $else { '' }
	if os.is_file(bin) {
		return bin
	}
	os.mkdir_all(c_variadic_root)!
	src := os.join_path(c_variadic_root, 'v_c_variadic.v')
	os.write_file(src, "module main

import time

struct C.FILE {}

fn C.printf(fmt &char, args ...voidptr) int
fn C.fprintf(stream &C.FILE, fmt &char, args ...voidptr) int
fn C.sscanf(input &char, fmt &char, args ...voidptr) int
fn C.fflush(stream &C.FILE) int

__global C.stderr &C.FILE

fn sum(xs ...int) int {
	mut total := 0
	for x in xs {
		total += x
	}
	return total
}

type Small = u8
type Floaty = f32

fn sink(args ...voidptr) int {
	return args.len
}

fn check_aliases() {
	println(int_str(sink(Small(7), Floaty(1.5))))
}

fn main() {
	if arguments().contains('alias') {
		check_aliases()
		return
	}
	C.printf(c'plain\\n')
	C.printf(c'name=%s count=%d\\n', c'ok', 7)
	C.fprintf(C.stderr, c'err=%d\\n', 9)
	C.fflush(C.stderr)
	mut a := 0
	mut b := 0
	C.sscanf(c'12 34', c'%d %d', &a, &b)
	println(int_str(a + b + sum(1, 2, 3)))
	parsed := time.parse_iso8601('2026-07-17T17:03:15.000Z')!
	println(int_str(parsed.year))
}
")!
	compile := os.exec([@VEXE, '-enable-globals', src, '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	return bin
}

fn test_c_variadic_calls_emit_real_args_without_v_pack_array() {
	bin := c_variadic_binary()!
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.contains('plain'), run.output
	assert run.output.contains('name=ok count=7'), run.output
	assert run.output.contains('52\n'), run.output
	assert run.output.trim_space().ends_with('2026'), run.output

	generated := os.read_file(bin + '.c') or { panic(err) }
	c_lines := c_variadic_call_lines(generated, ['printf', 'fprintf', 'sscanf'])
	assert c_lines.len >= 4, generated
	for line in c_lines {
		assert !line.contains('__varargs_'), line
	}
	assert generated.contains('printf("plain\\n");'), generated
	assert generated.contains('printf("name=%s count=%d\\n", "ok", 7);'), generated
	assert generated.contains('fprintf(stderr, "err=%d\\n", 9);'), generated
	// `&a`/`&b` are addresses of V `int`s (i64). Passing them straight to scanf's
	// `%d` (which writes only 4 bytes) would leave the high bytes stale, so each is
	// bridged through a temporary C `int` with copy-back; scanf receives the temp's
	// address rather than `&a`/`&b` directly.
	assert generated.contains('sscanf("12 34", "%d %d", &_cabi_out_val_'), generated
	assert !generated.contains('sscanf("12 34", "%d %d", &a, &b);'), generated
	assert generated.contains('sum(__varargs_'), generated
}

fn test_voidptr_variadic_alias_scalars_promote_before_boxing() {
	bin := c_variadic_binary()!
	run := os.exec([bin, 'alias'])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '2', run.output

	generated := os.read_file(bin + '.c')!
	_, definition := generated.split_once('\nvoid check_aliases(void) {') or {
		panic('missing generated check_aliases function')
	}
	body := definition.all_before('\n}')
	assert body.contains('i64 __vararg_storage_'), body
	assert body.contains('double __vararg_storage_'), body
	assert !body.contains('Small __vararg_storage_'), body
	assert !body.contains('Floaty __vararg_storage_'), body
}
