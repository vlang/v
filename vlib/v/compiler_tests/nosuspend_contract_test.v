import os
import runtime

struct NosuspendCase {
	name     string
	accepted bool
	isolated bool
	source   string
}

fn test_nosuspend_contracts_in_build_and_check() {
	root := os.join_path(os.vtmp_dir(), 'nosuspend_contracts_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	cases := [
		NosuspendCase{
			name:     'pure_allocating_body'
			accepted: true
			source:   '@[nosuspend]\nfn handler(n int) int { return [n, 1].len }\nfn main() { _ = handler(3) }\n'
		},
		NosuspendCase{
			name:     'empty_function'
			accepted: true
			source:   '@[nosuspend]\nfn handler() {}\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'transitive_pure'
			accepted: true
			source:   'fn double(n int) int { return n * 2 }\n@[nosuspend]\nfn handler(n int) int { return double(n) + 1 }\nfn main() { _ = handler(2) }\n'
		},
		NosuspendCase{
			name:     'direct_spawn'
			accepted: false
			source:   'fn worker() {}\n@[nosuspend]\nfn handler() { spawn worker() }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'transitive_spawn'
			accepted: false
			source:   'fn worker() {}\nfn start() { spawn worker() }\n@[nosuspend]\nfn handler() { start() }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'channel_send'
			accepted: false
			source:   '@[nosuspend]\nfn handler(ch chan int) { ch <- 1 }\nfn main() { ch := chan int{cap: 1}; handler(ch) }\n'
		},
		NosuspendCase{
			name:     'channel_receive'
			accepted: false
			source:   '@[nosuspend]\nfn handler(ch chan int) int { return <-ch }\nfn main() { ch := chan int{cap: 1}; _ = handler(ch) }\n'
		},
		NosuspendCase{
			name:     'transitive_channel'
			accepted: false
			source:   'fn push(ch chan int) { ch <- 1 }\n@[nosuspend]\nfn handler(ch chan int) { push(ch) }\nfn main() { ch := chan int{cap: 1}; handler(ch) }\n'
		},
		NosuspendCase{
			name:     'select_stmt'
			accepted: false
			source:   '@[nosuspend]\nfn handler(a chan int, b chan int) int { select { x := <-a { return x } y := <-b { return y } }; return 0 }\nfn main() {}\n'
		},
		NosuspendCase{
			name:     'timeout_select'
			accepted: false
			source:   '@[nosuspend]\nfn pause() { select { 20000000 {} } }\nfn main() { pause() }\n'
		},
		NosuspendCase{
			name:     'lock_stmt'
			accepted: false
			source:   '@[nosuspend]\nfn handler(shared arr []int) { lock arr { unsafe { arr[0] = 1 } } }\nfn main() {}\n'
		},
		NosuspendCase{
			name:     'time_sleep'
			accepted: false
			source:   'import time\n@[nosuspend]\nfn handler() { time.sleep(1) }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'transitive_sleep'
			accepted: false
			source:   'import time\nfn nap() { time.sleep(1) }\n@[nosuspend]\nfn handler() { nap() }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'mutex_lock'
			accepted: false
			source:   'import sync\n@[nosuspend]\nfn handler(mut m sync.Mutex) { m.lock(); m.unlock() }\nfn main() { mut m := sync.Mutex{}; handler(mut m) }\n'
		},
		NosuspendCase{
			name:     'waitgroup_wait'
			accepted: false
			source:   'import sync\n@[nosuspend]\nfn handler(mut wg sync.WaitGroup) { wg.wait() }\nfn main() { mut wg := sync.WaitGroup{}; handler(mut wg) }\n'
		},
		NosuspendCase{
			name:     'semaphore_wait'
			accepted: false
			source:   'import sync\n@[nosuspend]\nfn handler(mut s sync.Semaphore) { s.wait() }\nfn main() { mut s := sync.Semaphore{}; handler(mut s) }\n'
		},
		NosuspendCase{
			name:     'foreign_contract'
			accepted: true
			source:   '@[nosuspend]\nfn C.pure_external(n int) int\n@[nosuspend]\nfn handler() int { return C.pure_external(1) }\nfn main() { _ = handler() }\n'
		},
		NosuspendCase{
			name:     'foreign_unknown'
			accepted: false
			source:   'fn C.external(n int) int\n@[nosuspend]\nfn handler() int { return C.external(1) }\nfn main() { _ = handler() }\n'
		},
		NosuspendCase{
			name:     'callback_alias'
			accepted: false
			source:   'fn invoke(f fn () int) int { return f() }\n@[nosuspend]\nfn handler(f fn () int) int { return invoke(f) }\nfn main() { _ = handler(fn () int { return 1 }) }\n'
		},
		NosuspendCase{
			name:     'interface_dispatch'
			accepted: false
			source:   "interface Speaker { speak() string }\nstruct Cat {}\nfn (c Cat) speak() string { return 'meow' }\n@[nosuspend]\nfn handler(s Speaker) string { return s.speak() }\nfn main() { _ = handler(Cat{}) }\n"
		},
		NosuspendCase{
			name:     'bound_method'
			accepted: false
			source:   'struct App { base int }\nfn (app &App) one(x int) int { return app.base + x }\n@[nosuspend]\nfn handler(app &App) int { method := unsafe { app.one }; return method(1) }\nfn main() { _ = handler(&App{base: 1}) }\n'
		},
		NosuspendCase{
			name:     'generic_suspend'
			accepted: false
			isolated: true
			source:   'import time\nfn nap[T](v T) { time.sleep(1) }\n@[nosuspend]\nfn handler() { nap[int](1) }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'generic_pure'
			accepted: true
			source:   '@[nosuspend]\nfn identity[T](v T) T { return v }\nfn main() { _ = identity[int](2) }\n'
		},
		NosuspendCase{
			name:     'invalid_argument'
			accepted: false
			source:   '@[nosuspend: strict]\nfn handler() int { return 1 }\nfn main() { _ = handler() }\n'
		},
		NosuspendCase{
			name:     'unsupported_alias'
			accepted: false
			source:   '@[nosuspend]\ntype Callback = fn () int\nfn main() { _ = Callback(fn () int { return 1 }) }\n'
		},
		NosuspendCase{
			name:     'terminal'
			accepted: true
			source:   "@[nosuspend]\nfn handler() { panic('stopped') }\nfn main() { if false { handler() } }\n"
		},
		NosuspendCase{
			name:     'chain_report'
			accepted: false
			source:   'import time\nfn leaf() { time.sleep(1) }\nfn middle() { leaf() }\n@[nosuspend]\nfn handler() { middle() }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'local_shadow_direct'
			accepted: false
			source:   'import time\nfn callback() int { return 1 }\nfn blocking() { time.sleep(1) }\n@[nosuspend]\nfn handler() { callback := blocking; callback() }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'local_shadow_transitive'
			accepted: false
			source:   'import time\nfn callback() int { return 1 }\nfn blocking() { time.sleep(1) }\nfn invoke(f fn ()) { callback := f; callback() }\n@[nosuspend]\nfn handler() { invoke(blocking) }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'shadowed_terminal_module'
			accepted: false
			source:   "import time\ntype Callback = fn ()\nstruct Actions { exit Callback = unsafe { nil } }\nfn blocking() { println('entered blocking callback')\ntime.sleep(1) }\n@[nosuspend]\nfn handler() { os := Actions{exit: blocking}\nos.exit() }\nfn main() { handler() }\n"
		},
		NosuspendCase{
			name:     'shadowed_terminal_transitive'
			accepted: false
			source:   'import time\ntype Callback = fn ()\nstruct Actions { exit Callback = unsafe { nil } }\nfn blocking() { time.sleep(1) }\nfn middle() { os := Actions{exit: blocking}\nos.exit() }\n@[nosuspend]\nfn handler() { middle() }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'struct_fn_field'
			accepted: false
			source:   'import time\ntype Callback = fn ()\nstruct Actions { exit Callback = unsafe { nil } }\nfn blocking() { time.sleep(1) }\n@[nosuspend]\nfn handler() { receiver := Actions{exit: blocking}\nreceiver.exit() }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'terminal_builtin_exit'
			accepted: true
			source:   '@[nosuspend]\nfn handler() { exit(0) }\nfn main() { if false { handler() } }\n'
		},
		NosuspendCase{
			name:     'terminal_c_exit'
			accepted: true
			source:   '@[nosuspend]\nfn handler() { C.exit(0) }\nfn main() { if false { handler() } }\n'
		},
		NosuspendCase{
			name:     'expired_inner_shadow'
			accepted: true
			source:   'fn compute() int { return 7 }\n@[nosuspend]\nfn handler(flag bool) int { if flag { compute := 1\n_ = compute }\nreturn compute() }\nfn main() { assert handler(true) == 7\nassert handler(false) == 7 }\n'
		},
		NosuspendCase{
			name:     'tuple_second_binding'
			accepted: false
			source:   'import time\ntype Callback = fn ()\nfn callback() {}\nfn blocking() { time.sleep(time.millisecond) }\nfn pair() (int, Callback) { return 1, blocking }\n@[nosuspend]\nfn handler() { n, callback := pair()\n_ = n\ncallback() }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'tuple_first_binding'
			accepted: false
			source:   'import time\ntype Callback = fn ()\nfn blocking() { time.sleep(time.millisecond) }\nfn pair() (Callback, int) { return blocking, 1 }\n@[nosuspend]\nfn handler() { callback, n := pair()\n_ = n\ncallback() }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'tuple_unused'
			accepted: true
			source:   'fn pair() (int, int) { return 1, 2 }\n@[nosuspend]\nfn handler() int { a, b := pair()\nreturn a + b }\nfn main() { assert handler() == 3 }\n'
		},
		NosuspendCase{
			name:     'inline_asm'
			accepted: false
			isolated: true
			source:   '@[nosuspend]\nfn handler() { unsafe { asm amd64 { nop } } }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'debugger_stmt'
			accepted: false
			source:   '@[nosuspend]\nfn handler() int { $dbg;\nreturn 1 }\nfn main() { _ = handler() }\n'
		},
		NosuspendCase{
			name:     'overloaded_operator_blocking'
			accepted: false
			source:   'import time\nstruct Tick { n int }\nfn (a Tick) + (b Tick) Tick { time.sleep(1)\nreturn Tick{a.n + b.n} }\n@[nosuspend]\nfn handler(a Tick, b Tick) Tick { return a + b }\nfn main() { _ = handler(Tick{1}, Tick{2}) }\n'
		},
		NosuspendCase{
			name:     'overloaded_operator_pure'
			accepted: true
			source:   'struct Pair { x int y int }\nfn (a Pair) + (b Pair) Pair { return Pair{a.x + b.x, a.y + b.y} }\n@[nosuspend]\nfn handler(a Pair, b Pair) Pair { return a + b }\nfn main() { assert handler(Pair{1, 2}, Pair{3, 4}) == Pair{4, 6} }\n'
		},
		NosuspendCase{
			name:     'interp_blocking_str'
			accepted: false
			source:   'import time\nstruct Slow { s string }\nfn (s Slow) str() string { time.sleep(1)\nreturn s.s }\n@[nosuspend]\nfn handler(s Slow) string { return "\${s}" }\nfn main() { println(handler(Slow{"x"})) }\n'
		},
		NosuspendCase{
			name:     'interp_pure_str'
			accepted: true
			source:   'struct Fast { s string }\nfn (f Fast) str() string { return f.s }\n@[nosuspend]\nfn handler(f Fast) string { return "\${f}" }\nfn main() { assert handler(Fast{"x"}) == "x" }\n'
		},
		NosuspendCase{
			name:     'interp_multi'
			accepted: false
			source:   '@[nosuspend]\nfn handler(a string, b string) string { return "\${a}\${b}" }\nfn main() { assert handler("a", "b") == "ab" }\n'
		},
		NosuspendCase{
			name:     'string_plus'
			accepted: false
			source:   '@[nosuspend]\nfn handler(a string, b string) string { return a + b }\nfn main() { assert handler("a", "b") == "ab" }\n'
		},
		NosuspendCase{
			name:     'string_plus_folded'
			accepted: true
			source:   '@[nosuspend]\nfn handler() string { return "a" + "b" }\nfn main() { assert handler() == "ab" }\n'
		},
		NosuspendCase{
			name:     'string_eq'
			accepted: false
			source:   '@[nosuspend]\nfn handler(a string, b string) bool { return a == b }\nfn main() { assert handler("a", "a") }\n'
		},
		NosuspendCase{
			name:     'channel_iteration'
			accepted: false
			isolated: true
			source:   '@[nosuspend]\nfn handler(ch chan int) { for _ in ch {} }\nfn main() { ch := chan int{}; handler(ch) }'
		},
		NosuspendCase{
			name:     'compound_assign_operator_blocking'
			accepted: false
			source:   'import time\nstruct Tick { n int }\nfn (a Tick) + (b Tick) Tick { time.sleep(1)\nreturn Tick{a.n + b.n} }\n@[nosuspend]\nfn handler(mut t Tick) { t += Tick{1} }\nfn main() { mut t := Tick{1}; handler(mut t) }'
		},
		NosuspendCase{
			name:     'in_operator_blocking'
			accepted: false
			source:   'import time\nstruct Tick { n int }\nfn (a Tick) == (b Tick) bool { time.sleep(1)\nreturn a.n == b.n }\n@[nosuspend]\nfn handler(items []Tick, t Tick) bool { return t in items }\nfn main() { _ = handler([Tick{1}], Tick{1}) }'
		},
		NosuspendCase{
			name:     'compound_assign_operator_pure'
			accepted: true
			source:   'struct Tick { n int }\nfn (a Tick) + (b Tick) Tick { return Tick{a.n + b.n} }\n@[nosuspend]\nfn handler(mut t Tick) { t += Tick{1} }\nfn main() { mut t := Tick{1}; handler(mut t); assert t.n == 2 }'
		},
		NosuspendCase{
			name:     'recursion'
			accepted: true
			source:   '@[nosuspend]\nfn handler(n int) int { if n > 0 { return handler(n - 1) }; return 0 }\nfn main() { assert handler(3) == 0 }'
		},
		NosuspendCase{
			name:     'rwmutex_rlock'
			accepted: false
			source:   'import sync\n@[nosuspend]\nfn handler(mut m sync.RwMutex) { m.rlock(); m.runlock() }\nfn main() { mut m := sync.RwMutex{}; handler(mut m) }'
		},
		NosuspendCase{
			name:     'array_and_map_reads'
			accepted: true
			source:   "@[nosuspend]\nfn handler(a []int, m map[string]int) int { mut t := a[0] + a[1..].len\nfor x in a { t += x }\nfor _, v in m { t += v }\nreturn t + [t, 1].len }\nfn main() { assert handler([1, 2], {'a': 3}) == 9 }\n"
		},
		NosuspendCase{
			name:     'map_get'
			accepted: false
			source:   "@[nosuspend]\nfn handler(m map[string]int) int { return m['a'] }\nfn main() { _ = handler({'a': 1}) }\n"
		},
		NosuspendCase{
			name:     'map_get_or'
			accepted: false
			source:   "@[nosuspend]\nfn handler(m map[string]int) int { return m['a'] or { 0 } }\nfn main() { _ = handler({'a': 1}) }\n"
		},
		NosuspendCase{
			name:     'map_set'
			accepted: false
			source:   "@[nosuspend]\nfn handler(mut m map[string]int) { m['a'] = 1 }\nfn main() { mut m := map[string]int{}; handler(mut m) }\n"
		},
		NosuspendCase{
			name:     'map_compound_assign'
			accepted: false
			source:   "@[nosuspend]\nfn handler(mut m map[string]int) { m['a'] += 1 }\nfn main() { mut m := map[string]int{}; handler(mut m) }\n"
		},
		NosuspendCase{
			name:     'map_membership'
			accepted: false
			source:   "@[nosuspend]\nfn handler(m map[string]int) bool { return 'a' in m }\nfn main() { _ = handler({'a': 1}) }\n"
		},
		NosuspendCase{
			name:     'map_literal'
			accepted: false
			source:   "@[nosuspend]\nfn handler() int { m := {'a': 1}\nreturn m.len }\nfn main() { _ = handler() }\n"
		},
		NosuspendCase{
			name:     'array_append'
			accepted: false
			source:   '@[nosuspend]\nfn handler(mut a []int) { a << 1 }\nfn main() { mut a := []int{}; handler(mut a) }\n'
		},
		NosuspendCase{
			name:     'array_append_many'
			accepted: false
			source:   '@[nosuspend]\nfn handler(mut a []int) { a << [1, 2] }\nfn main() { mut a := []int{}; handler(mut a) }\n'
		},
		NosuspendCase{
			name:     'array_init'
			accepted: false
			source:   '@[nosuspend]\nfn handler() int { a := []int{len: 2}\nreturn a.len }\nfn main() { _ = handler() }\n'
		},
		NosuspendCase{
			name:     'go_closure'
			accepted: false
			source:   '@[nosuspend]\nfn handler() { go fn () {}() }\nfn main() { handler() }\n'
		},
		NosuspendCase{
			name:     'libm_math_functions'
			accepted: true
			source:   'import math\n@[nosuspend]\nfn handler(x f64) f64 { root := math.sqrt(x); return math.pow(math.cos(root), 2.0) + math.sin(root) }\nfn main() { assert handler(0.0) == 1.0 }\n'
		},
		NosuspendCase{
			name:     'immediate_closure'
			accepted: true
			source:   '@[nosuspend]\nfn handler() int { return fn () int { return 2 }() }\nfn main() { assert handler() == 2 }\n'
		},
	]
	// The standalone FastC parser must reject contracts it cannot check.
	fastc_source := os.join_path(root, 'fastc.v')
	os.write_file(fastc_source, '@[nosuspend]\nfn handler() int { return 1 }\nfn main() { _ = handler() }\n') or {
		panic(err)
	}
	fastc_result := os.exec([@VEXE, '-b', 'fastc', '-o', os.join_path(root, 'fastc.c'), fastc_source])
	if !fastc_result.output.contains('fastc support is not compiled') {
		assert fastc_result.exit_code != 0 && fastc_result.output.contains('nosuspend'), fastc_result.output
	}

	// Custom flags may affect module resolution or limit diagnostics. Keep cases
	// that fail before contract checking or require generic specialization isolated.
	batch := os.getenv('VFLAGS').trim_space() in ['', '-gc none']
	mut groups := map[string][]NosuspendCase{}
	for case in cases {
		group := if !batch || case.isolated {
			case.name
		} else if case.accepted {
			'accepted'
		} else {
			'rejected'
		}
		groups[group] << case
	}
	// Only the build writes C. Split the job budget between the build and check.
	jobs := runtime.nr_jobs()
	concurrent := batch && jobs > 1
	saved_jobs := os.getenv_opt('VJOBS')
	if concurrent {
		os.setenv('VJOBS', (jobs / 2).str(), true)
	}
	defer {
		if concurrent {
			if value := saved_jobs {
				os.setenv('VJOBS', value, true)
			} else {
				os.unsetenv('VJOBS')
			}
		}
	}
	for name, group in groups {
		check_nosuspend_group(root, name, group, concurrent)!
	}
}

fn (c NosuspendCase) is_container() bool {
	return c.name.starts_with('map_') || c.name.starts_with('array_')
}

fn write_nosuspend_project(project string, cases []NosuspendCase) ! {
	mut imports := []string{cap: cases.len}
	mut calls := []string{}
	for case in cases {
		name := 'case_${case.name}'
		dir := os.join_path(project, name)
		os.mkdir_all(dir)!
		fixture := if case.accepted {
			// Keep each accepted entry point reachable during C generation.
			imports << 'import ${name}'
			calls << '\t${name}.exercise()'
			case.source.replace_once('\nfn main()', '\npub fn exercise()')
		} else {
			imports << 'import ${name} as _'
			case.source
		}
		os.write_file(os.join_path(dir, '${case.name}.c.v'), 'module ${name}\n\n${fixture}')!
	}
	os.write_file(os.join_path(project, 'main.v'), 'module main\n\n${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n')!
}

fn check_nosuspend_group(root string, name string, cases []NosuspendCase, concurrent bool) ! {
	mut args := [@VEXE, '-gc', 'none']
	output := os.join_path(root, '${name}.c')
	batch := cases.len > 1
	source := if batch {
		project := os.join_path(root, name)
		write_nosuspend_project(project, cases)!
		args << ['-nocolor', '-message-limit', '1000']
		project
	} else {
		path := os.join_path(root, '${name}.c.v')
		os.write_file(path, cases[0].source)!
		path
	}
	build := [...args, '-o', output, source]
	check := [...args, '-check', source]
	results := if concurrent {
		checked := spawn os.exec(check)
		[os.exec(build), checked.wait()]
	} else {
		[os.exec(build), os.exec(check)]
	}
	for i, mode in ['build', 'check'] {
		result := results[i]
		assert (result.exit_code == 0) == cases[0].accepted, '${name} ${mode}: ${result.output}'
		if cases[0].accepted {
			if batch && mode == 'build' {
				code := os.read_file(output)!
				for case in cases {
					entry := 'case_${case.name}__exercise'
					assert code.contains('void ${entry}(void) {') && code.contains('${entry}();'), case.name
				}
			}
			continue
		}
		mut rejected := map[string][]string{}
		for line in result.output.split_into_lines() {
			location, _ := line.split_once(': error: @[nosuspend]') or { continue }
			// Strip the line and column, retaining any drive letter in the path.
			file := location.all_before_last(':').all_before_last(':')
			rejected[os.file_name(file)] << line
		}
		for case in cases {
			if batch {
				assert '${case.name}.c.v' in rejected, '${case.name} ${mode}: ${result.output}'
			} else {
				assert result.output.contains('nosuspend'), '${case.name} ${mode}: ${result.output}'
			}
			if case.is_container() {
				// Other fixtures can legitimately call functions without analyzable bodies.
				diagnostics := if batch {
					rejected['${case.name}.c.v'].join('\n')
				} else {
					result.output
				}
				assert diagnostics.contains('${case.name}.c.v:'), '${case.name} ${mode}: ${result.output}'
				assert !result.output.contains('offset:'), '${case.name} ${mode}: ${result.output}'
				assert !diagnostics.contains('no analyzable function body'), '${case.name} ${mode}: ${result.output}'
			}
			if case.name == 'go_closure' {
				assert !result.output.contains('call to ``'), result.output
			}
			if case.name == 'chain_report' {
				chain := if batch {
					'case_chain_report.handler -> case_chain_report.middle'
				} else {
					'handler -> middle'
				}
				assert result.output.contains(chain), result.output
			}
		}
	}
}
