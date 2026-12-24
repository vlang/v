import os

// With -autofree, `s := f() or { ... }` owns s when f returns new `?string` values and the `or`
// block yields a literal, a new string or returns. So s is freed, or moved into an array.
// A `?string` function that returns a borrowed string still keeps it alive. A local that is
// appended, reassigned from an `or` block with a borrowed fallback and appended again never
// frees an element that the array owns.
const autofree_option_string_or_local_source = "module main

fn key(i int) ?string {
	if i < 0 {
		return none
	}
	return 'x\${i}'
}

fn first(a []string) ?string {
	if a.len == 0 {
		return none
	}
	return a[0]
}

fn lengths(n int) int {
	mut total := 0
	for i in 0 .. n {
		part := key(i) or { '' }
		total += part.len
	}
	return total
}

fn joined(n int, text string) string {
	mut parts := []string{cap: n}
	for i in 0 .. n {
		part := key(i) or { return text.clone() }
		parts << part
	}
	return parts.join(', ')
}

fn result_key(i int) !string {
	return key(i) or { return error('no key') }
}

fn reassigned(i int, text string) string {
	mut parts := []string{cap: 4}
	mut s := key(i) or { '' }
	parts << s
	s = key(i - 1) or { text }
	parts << s
	s = key(i + 1) or { '' }
	parts << s
	s = 'w\${i}'
	parts << s
	return parts.join('-')
}

fn result_reassigned(i int, text string) string {
	mut parts := []string{cap: 4}
	mut s := result_key(i) or { text }
	parts << s
	s = result_key(i - 1) or { text }
	parts << s
	s = if i > 5 { text } else { 'n\${i}' }
	parts << s
	s = result_key(i + 1) or { text }
	parts << s
	return parts.join('-')
}

fn early_return(i int, text string) string {
	mut parts := []string{cap: 4}
	mut s := key(i) or { return text }
	parts << s
	s = key(i - 1) or { parts[0] }
	parts << s
	s += text
	parts << s
	s = key(i + 1) or { '' }
	parts << s
	return parts.join('-')
}

fn swapped(i int, text string) string {
	mut parts := []string{cap: 4}
	mut s := key(i) or { '' }
	mut t := key(i + 1) or { '' }
	parts << s
	parts << t
	s, t = key(i - 1) or { text }, key(i + 2) or { text }
	parts << s
	parts << t
	s = key(i + 3) or { '' }
	t = key(i + 4) or { '' }
	return parts.join('-') + s + t
}

fn pair(i int) (string, string) {
	return 'p\${i}', 'q\${i}'
}

fn multi_return(i int) string {
	mut parts := []string{cap: 4}
	mut s := key(i) or { '' }
	mut t := key(i + 1) or { '' }
	parts << s
	parts << t
	s, t = pair(i)
	parts << s
	s, t = pair(i + 1)
	parts << t
	s, t = if i > 0 { 'a\${i}', 'b\${i}' } else { 'c\${i}', 'd\${i}' }
	return parts.join('-') + s + t
}

fn looped(n int, text string) string {
	mut parts := []string{cap: n}
	mut s := ''
	for k in 0 .. n {
		s = key(k - 1) or { text }
		parts << s
	}
	return parts.join('-')
}

fn looped_literal(n int) string {
	mut parts := []string{cap: n}
	mut s := ''
	for k in 0 .. n {
		if k == 1 {
			continue
		}
		s = key(k) or { '' }
		parts << s
	}
	return parts.join('-') + s
}

fn main() {
	mut total := 0
	t := 'ab'.repeat(2)
	eprintln('BEGIN local')
	for _ in 0 .. 3 {
		total += lengths(3)
	}
	eprintln('END local')
	eprintln('BEGIN append')
	for _ in 0 .. 3 {
		total += joined(3, t).len
	}
	eprintln('END append')
	words := ['cd'.repeat(2), 'ef'.repeat(2)]
	eprintln('BEGIN borrowed')
	for _ in 0 .. 3 {
		w := first(words) or { '' }
		total += w.len
	}
	eprintln('END borrowed')
	eprintln('BEGIN reassigned')
	for i in 0 .. 2 {
		println(reassigned(i, t))
		println(result_reassigned(i + 1, t))
		println(early_return(i, t))
		println(swapped(i, t))
	}
	eprintln('END reassigned')
	eprintln('BEGIN looped')
	println(looped(3, t))
	println(looped_literal(4))
	eprintln('END looped')
	// A local set from a multi-value result is not freed at scope exit, so only the output of
	// this function is checked.
	println(multi_return(0))
	println(multi_return(1))
	assert words[0] == 'cdcd'
	assert total == 60
	println('ok')
}
"

const autofree_option_string_or_local_lines = [
	'x0-abab-x1-w0',
	'x1-x0-n1-x2',
	'x0-x0-x0abab-x1',
	'x0-x1-abab-x2x3x4',
	'x0-x1-p0-q1c0d0',
	'x1-x0-x2-w1',
	'x2-x1-n2-x3',
	'x1-x0-x0abab-x2',
	'x1-x2-x0-x3x4x5',
	'x1-x2-p1-q2a1b1',
	'abab-x0-x1',
	'x0-x2-x3x3',
]

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_option_string_or_local() {
	root := os.join_path(os.vtmp_dir(), 'autofree_option_string_or_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_option_string_or_local_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for line in autofree_option_string_or_local_lines {
			assert out.output.contains('${line}\n'), '${line}: ${out.output}'
		}
		for name in ['local', 'append', 'borrowed', 'reassigned', 'looped'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// A local that is used again after it moved into a container or a field keeps its own string:
// the container gets a copy, so replacing the element does not free what the local reads, and
// a second append does not store the same string twice.
const autofree_string_used_after_move_source = "module main

struct Pool {
mut:
	all  []string
	last string
}

fn key(i int) ?string {
	if i < 0 {
		return none
	}
	return 'x\${i}'
}

fn (mut p Pool) add(i int) {
	s := key(i) or { return }
	p.all << s
	p.last = s
}

fn appended_after_branch(i int, text string) string {
	mut parts := []string{}
	mut s := 'v\${i}'
	parts << s
	if i > 0 {
		s = key(i + 1) or { text }
	}
	parts << s
	if i > 1 {
		s = text
	}
	parts << s
	return parts.join('-')
}

fn unwrapped_after_branch(i int, text string) string {
	mut parts := []string{}
	mut s := key(i) or { '' }
	parts << s
	if i > 0 {
		s = key(i + 1) or { text }
	}
	parts << s
	return parts.join('-')
}

fn appended_in_loop(n int, text string) string {
	mut parts := []string{}
	mut s := 'a\${n}'
	parts << s
	for k in 0 .. n {
		if k == 2 {
			s = key(k) or { text }
		}
		parts << s
	}
	return parts.join('-')
}

fn element_replaced(i int) {
	mut parts := []string{}
	s := key(i) or { '' }
	parts << s
	parts[0] = 'c\${i}'
	println('\${s} \${parts[0]}')
}

fn field_replaced(i int) {
	s := key(i) or { '' }
	mut p := Pool{
		last: s
	}
	p.last = 'f\${i}'
	println('\${s} \${p.last}')
}

fn array_replaced(i int) {
	s := key(i) or { '' }
	mut parts := [s]
	parts = ['n\${i}']
	println('\${s} \${parts[0]}')
}

fn inserted(i int) {
	s := key(i) or { '' }
	mut parts := ['z\${i}']
	parts.insert(0, s)
	parts.prepend(s)
	parts[0] = 'i\${i}'
	println('\${s} \${parts[0]} \${parts[1]}')
}

fn declared_twice(i int) {
	s := key(i) or { '' }
	x, y := s, s
	mut parts := [x]
	parts[0] = 'd\${i}'
	println('\${s} \${x} \${y} \${parts[0]}')
}

fn borrowed(i int) {
	mut parts := []string{}
	s := key(i) or { '' }
	p := &s
	parts << s
	parts[0] = 'b\${i}'
	println('\${*p} \${parts[0]}')
}

fn deferred(i int) {
	mut parts := []string{}
	s := key(i) or { '' }
	defer {
		println('defer \${s}')
	}
	parts << s
	parts[0] = 'e\${i}'
}

fn run(text string) {
	mut p := Pool{}
	for i in -1 .. 4 {
		p.add(i)
	}
	println(p.last)
	println(p.all.join(' '))
	for i in 0 .. 3 {
		println(appended_after_branch(i, text))
		println(unwrapped_after_branch(i, text))
		println(appended_in_loop(i + 2, text))
	}
	for i in 5 .. 7 {
		element_replaced(i)
		field_replaced(i)
		array_replaced(i)
		inserted(i)
		declared_twice(i)
		borrowed(i)
		deferred(i)
	}
}

fn main() {
	text := 'ab'.repeat(2)
	eprintln('BEGIN moved')
	run(text)
	eprintln('END moved')
}
"

const autofree_string_used_after_move_output = 'x3
x0 x1 x2 x3
v0-v0-v0
x0-x0
a2-a2-a2
v1-x2-x2
x1-x2
a3-a3-a3-x2
v2-x3-abab
x2-x3
a4-a4-a4-x2-x2
x5 c5
x5 f5
x5 n5
x5 i5 x5
x5 x5 x5 d5
x5 b5
defer x5
x6 c6
x6 f6
x6 n6
x6 i6 x6
x6 x6 x6 d6
x6 b6
defer x6'

// address_sanitizer_works reports whether this machine can build and run a program with the
// address sanitizer of clang.
fn address_sanitizer_works(root string) bool {
	clang := os.find_abs_path_of_executable('clang') or { return false }
	source := os.join_path(root, 'probe.c')
	exe := os.join_path(root, 'probe.exe')
	os.write_file(source, 'int main(void) { return 0; }\n') or { return false }
	return os.exec([clang, '-fsanitize=address', '-o', exe, source]).exit_code == 0
		&& os.exec([exe]).exit_code == 0
}

fn test_autofree_string_used_after_move() {
	root := os.join_path(os.vtmp_dir(), 'autofree_string_used_after_move_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_string_used_after_move_source) or { panic(err) }
	base := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	mut traced := base.clone()
	traced << ['-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run', source]
	out := os.exec(traced)
	assert out.exit_code == 0, out.output
	for line in autofree_string_used_after_move_output.split_into_lines() {
		assert out.output.contains('${line}\n'), '${line}: ${out.output}'
	}
	r := region(out.output, 'moved')
	allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
	assert allocs > 0, out.output
	assert r.count('free ptr:') == allocs, out.output
	run_sanitized(root, source, autofree_string_used_after_move_output.split_into_lines())
}

// run_sanitized builds `source` with the address sanitizer, when it works here, and checks the
// output of the program without its `BEGIN` and `END` lines.
fn run_sanitized(root string, source string, expected []string) {
	if !address_sanitizer_works(root) {
		eprintln('skipping the address sanitizer build')
		return
	}
	exe := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-cc', 'clang', '-cflags', '-fsanitize=address', '-o', exe, source])
	assert build.exit_code == 0, build.output
	os.setenv('ASAN_OPTIONS', 'detect_leaks=0', true)
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	lines := run.output.trim_space().split_into_lines().filter(!it.starts_with('BEGIN ')
		&& !it.starts_with('END '))
	assert lines == expected, run.output
}

// A function that returns a string parameter from an `if`, `match` or `or` expression, or
// through a local set from one, returns a copy, because its caller frees both the argument and
// the result. An append that a `goto` runs again gives each element its own string.
const autofree_conditional_param_return_source = "module main

const word = 'k'.repeat(3)

fn key(i int) ?string {
	if i < 0 {
		return none
	}
	return 'x\${i}'
}

fn pick_if(a string, b string) string {
	return if a.len > 1 { a } else { b }
}

fn pick_match(a string, b string) string {
	return match a.len {
		0 { b }
		else { a }
	}
}

fn pick_literal(a string) string {
	return if a.len > 0 { a } else { 'none' }
}

fn pick_nested(a string, b string) string {
	return if a.len > 9 {
		if b.len > 1 { b } else { word }
	} else if b.len > 1 {
		a
	} else {
		word
	}
}

fn pick_const(a string, b string) string {
	if a.len > 9 {
		return a
	}
	return if b.len > 1 { word } else { 'none' }
}

fn pick_or(a string) string {
	return key(-1) or { a }
}

fn pick_option(a string, b string) ?string {
	return if a.len > 1 { a } else { b }
}

fn pick_local(a string, b string) string {
	x := if a.len > 1 { a } else { b }
	return x
}

fn pick_local_match(a string, b string) string {
	x := match a.len {
		0 { b }
		else { a }
	}
	return x
}

fn pick_local_literal(a string) string {
	mut x := ''
	x = if a.len > 1 { a } else { 'none' }
	return if x.len > 1 { x } else { 'short' }
}

fn returned(kind int, i int, text string) string {
	s := key(i) or { '' }
	return match kind {
		0 { pick_if(s, text) }
		1 { pick_match(s, text) }
		2 { pick_literal(s) }
		3 { pick_nested(s, text) }
		4 { pick_const(s, text) }
		5 { pick_or(s) }
		6 { pick_option(s, text) or { '' } }
		7 { pick_local(s, text) }
		8 { pick_local_match(s, text) }
		else { pick_local_literal(s) }
	}
}

fn returned_if(i int, text string) string {
	s := key(i) or { '' }
	return pick_if(s, text)
}

fn returned_match(i int, text string) string {
	s := key(i) or { '' }
	return pick_match(s, text)
}

fn returned_literal(i int) string {
	s := key(i) or { '' }
	return pick_literal(s)
}

fn returned_local(i int, text string) string {
	s := key(i) or { '' }
	return pick_local(s, text)
}

fn printed(i int, text string) {
	s := key(i) or { '' }
	x := pick_if(s, text)
	y := pick_match(s, text)
	z := pick_literal(s)
	v := pick_local(s, text)
	println('\${x} \${y} \${z} \${v} \${s}')
}

fn appended_by_goto(i int) string {
	mut parts := []string{}
	s := key(i) or { '' }
	again:
	parts << s
	if parts.len < 3 {
		unsafe {
			goto again
		}
	}
	return parts.join('-')
}

fn main() {
	text := 'ab'.repeat(2)
	for i in -1 .. 2 {
		for kind in 0 .. 10 {
			println(returned(kind, i, text))
		}
		println(returned_if(i, text))
		println(returned_match(i, text))
		println(returned_literal(i))
		println(returned_local(i, text))
		printed(i, text)
		println(appended_by_goto(i))
	}
	println(text + word)
}
"

const autofree_conditional_param_return_output = [
	'abab',
	'abab',
	'none',
	'',
	'kkk',
	'',
	'abab',
	'abab',
	'abab',
	'none',
	'abab',
	'abab',
	'none',
	'abab',
	'abab abab none abab ',
	'--',
	'x0',
	'x0',
	'x0',
	'x0',
	'kkk',
	'x0',
	'x0',
	'x0',
	'x0',
	'x0',
	'x0',
	'x0',
	'x0',
	'x0',
	'x0 x0 x0 x0 x0',
	'x0-x0-x0',
	'x1',
	'x1',
	'x1',
	'x1',
	'kkk',
	'x1',
	'x1',
	'x1',
	'x1',
	'x1',
	'x1',
	'x1',
	'x1',
	'x1',
	'x1 x1 x1 x1 x1',
	'x1-x1-x1',
	'ababkkk',
]

fn test_autofree_conditional_param_return() {
	root := os.join_path(os.vtmp_dir(), 'autofree_conditional_param_return_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_conditional_param_return_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		lines := out.output.trim_space().split_into_lines()
		assert lines == autofree_conditional_param_return_output, '${jobs}: ${out.output}'
		run_sanitized(root, source, autofree_conditional_param_return_output)
	}
}

// A generic function, a method of a generic struct and a fn literal copy a string argument that
// they return or store, because the caller frees both the argument and the result.
const autofree_generic_param_return_source = "module main

import arrays
import math

struct Name {
	name string
}

struct Box[T] {
mut:
	v T
}

type Text = int | string

fn (b Box[T]) pick(other T) T {
	return other
}

fn (mut b Box[T]) set(other T) {
	b.v = other
}

fn key(i int) ?string {
	if i < 0 {
		return none
	}
	return 'x\${i}'
}

fn first[T](a T, b T) T {
	println(b)
	return a
}

fn larger[T](a T, b T) T {
	return if a > b { a } else { b }
}

fn matched[T](a T, b T) T {
	return match a > b {
		true { a }
		else { b }
	}
}

fn local[T](a T) T {
	x := a
	return x
}

fn maybe[T](a T, found bool) ?T {
	if found {
		return a
	}
	return none
}

fn either[T](a T) T {
	return maybe(a, false) or { a }
}

fn unwrapped[T](a ?T, b T) T {
	return a or { b }
}

fn guarded[T](a ?T, b T) T {
	if v := a {
		return v
	}
	return b
}

fn boxed[T](a T) Box[T] {
	return Box[T]{
		v: a
	}
}

fn listed[T](a T) []T {
	mut list := [a]
	list << a
	return list
}

fn text[T](a T) Text {
	return Text(a)
}

fn named[T](name string, value T) string {
	println(value)
	return name
}

fn head[T](a ...T) T {
	return a[0]
}

fn longest[T](a ...T) T {
	mut best := a[0]
	for v in a {
		if v.str().len > best.str().len {
			best = v
		}
	}
	return best
}

fn plain(a string) string {
	return larger(a, '')
}

fn apply(a string, f fn (string) string) string {
	return f(a)
}


fn generics(i int, other string) string {
	s := key(i) or { '' }
	mut b := boxed(s)
	println(b.v)
	picked := b.pick(s)
	b.set(s)
	println(picked + b.v)
	println(first(s, other))
	println(larger(s, other))
	println(matched(s, other))
	println(local(s))
	println(maybe(s, true) or { other })
	println(either(s))
	println(unwrapped[string](s, other))
	println(guarded[string](s, other))
	println(listed(s))
	println(text(s) as string)
	println(named(s, i))
	println(head(s, other))
	println(longest('', s))
	println(plain(s))
	println(math.max(s, other))
	println(arrays.concat([other], s))
	return first(s, other)
}

fn largest(i int, other string) string {
	s := key(i) or { '' }
	x := math.max(s, other)
	println(x)
	return x
}

fn literals(i int, other string) string {
	s := key(i) or { '' }
	f := fn (a string, b string) string {
		println(b)
		return a
	}
	x := f(s, other)
	now := fn (a string) string {
		return a
	}(s)
	cond := fn (a string) string {
		return if a.len > 0 { a } else { 'none' }
	}
	via := fn (a string) string {
		x := a
		return x
	}
	opt := fn (a string) ?string {
		if a.len > 5 {
			return none
		}
		return a
	}
	name := fn (a string) Name {
		return Name{
			name: a
		}
	}
	println(x + now)
	println(cond(s) + via(s))
	println(opt(s) or { other })
	println(name(s).name)
	println(apply(s, |a| a))
	println(apply(s, |a| if a.len > 0 { a } else { 'none' }))
	return f(s, other)
}

fn main() {
	other := 'ab'.repeat(2)
	for i in 0 .. 2 {
		println(generics(i, other))
		println(largest(i, other))
		println(literals(i, other))
	}
	println(other)
}
"

fn autofree_generic_param_return_output() []string {
	mut lines := []string{}
	for i in 0 .. 2 {
		s := 'x${i}'
		lines << [s, s + s, 'abab', s, s, s, s, s, s, s, s, "['${s}', '${s}']", s, '${i}', s, s,
			s, s, s, "['abab', '${s}']", 'abab', s]
		lines << [s, s]
		lines << ['abab', s + s, s + s, s, s, s, s, 'abab', s]
	}
	lines << 'abab'
	return lines
}

fn test_autofree_generic_param_return() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generic_param_return_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generic_param_return_source) or { panic(err) }
	expected := autofree_generic_param_return_output()
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space().split_into_lines() == expected, out.output
	run_sanitized(root, source, expected)
}

// A cast, `unsafe`, an alias typed or variadic parameter and an array `init:` can give the string
// of a local another name, as can an alias of `[]string`. Such a local does not free its string.
// A `[]string` that is declared after the local still takes copies.
const autofree_option_string_shared_source = "module main

type Str = string
type Strs = []string

struct Name {
	name string
}

fn key(i int) ?string {
	if i < 0 {
		return none
	}
	return 'x\${i}'
}

fn (s Str) same() Str {
	return s
}

fn same_alias(s Str) Str {
	return s
}

fn alias_to_string(s Str) string {
	return s
}

fn cast(s string) string {
	return string(s)
}

fn in_unsafe(s string) string {
	return unsafe { s }
}

fn args(a ...string) []string {
	return a
}

fn nested_args(a ...string) []string {
	return args(...a)
}

fn alias_method(i int) string {
	s := key(i) or { '' }
	x := Str(s)
	y := x.same()
	println(y)
	return string(y)
}

fn alias_argument(i int) string {
	s := key(i) or { '' }
	x := string(same_alias(s))
	y := alias_to_string(s)
	println(x + y)
	return y
}

fn cast_argument(i int) string {
	s := key(i) or { '' }
	x := cast(s)
	println(x)
	return x
}

fn unsafe_argument(i int) string {
	s := key(i) or { '' }
	x := in_unsafe(s)
	println(x)
	return x
}

fn unsafe_local(i int) string {
	s := key(i) or { '' }
	x := unsafe { s }
	println(x)
	return x
}

fn copied_local(i int) string {
	s := key(i) or { '' }
	t := s
	println(s + t)
	return t
}

fn reassigned_local(i int) string {
	mut s := ''
	s = key(i) or { 'none' }
	x := cast(s)
	println(x)
	return x
}

fn variadic(i int, other string) string {
	s := key(i) or { '' }
	x := args(s, other)
	y := nested_args(s, other)
	println(x)
	println(y)
	return x[0] + y[0]
}

fn array_init(i int) string {
	s := key(i) or { '' }
	x := []string{len: 2, init: s}
	y := [2]string{init: s}
	z := []Name{len: 2, init: Name{
		name: s
	}}
	println(x)
	println(y)
	return x[1] + y[1] + z[0].name + z[1].name
}

fn alias_array(i int) string {
	s := key(i) or { '' }
	mut x := Strs([]string{})
	x << s
	x << s
	return x[1]
}

fn later_array(i int) string {
	s := key(i) or { '' }
	x, y := s, s
	mut a := [x, y]
	a << x
	a.insert(0, s)
	a.prepend(y)
	return a[0] + a[4]
}

fn later_element(i int) string {
	s := key(i) or { '' }
	mut a := ['z', 'z']
	a[0] = s
	a[1] = s
	println(a)
	return s
}

fn main() {
	other := 'ab'.repeat(2)
	for i in 0 .. 2 {
		println(alias_method(i))
		println(alias_argument(i))
		println(cast_argument(i))
		println(unsafe_argument(i))
		println(unsafe_local(i))
		println(copied_local(i))
		println(reassigned_local(i))
		println(variadic(i, other))
		println(array_init(i))
		println(alias_array(i))
		println(later_array(i))
		println(later_element(i))
	}
}
"

fn autofree_option_string_shared_output() []string {
	mut lines := []string{}
	for i in 0 .. 2 {
		s := 'x${i}'
		lines << [s, s, s + s, s]
		lines << [s, s, s, s, s, s, s + s, s, s, s]
		lines << ["['${s}', 'abab']", "['${s}', 'abab']", s + s]
		lines << ["['${s}', '${s}']", "['${s}', '${s}']", s.repeat(4)]
		lines << [s, s + s]
		lines << ["['${s}', '${s}']", s]
	}
	return lines
}

fn test_autofree_option_string_shared() {
	root := os.join_path(os.vtmp_dir(), 'autofree_option_string_shared_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_option_string_shared_source) or { panic(err) }
	expected := autofree_option_string_shared_output()
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space().split_into_lines() == expected, out.output
	run_sanitized(root, source, expected)
}

// A generic container that returns a string and then overwrites or removes its slot keeps the
// literals that it stores: a copy of one would be freed with the slot.
const autofree_generic_container_source = "module main

import datatypes

struct Box[T] {
mut:
	items []T
	v     T
	m     map[string]T
}

fn (mut b Box[T]) add(t T) {
	b.items << t
	b.v = t
	b.m['k'] = t
}

fn (mut b Box[T]) add_all(list ...T) {
	b.items << list
}

fn (mut b Box[T]) add_optional(t ?T) {
	b.items << t or { return }
}

fn (mut b Box[T]) replace_first(t T) T {
	old := b.items[0]
	b.items[0] = t
	return old
}

fn (mut b Box[T]) replace_v(t T) T {
	old := b.v
	b.v = t
	return old
}

fn (mut b Box[T]) replace_m(t T) T {
	old := b.m['k'] or { t }
	b.m['k'] = t
	return old
}

fn (mut b Box[T]) take() T {
	old := b.items[0]
	b.items.delete(0)
	return old
}

fn boxes() {
	mut b := Box[string]{}
	b.add('one')
	println(b.replace_first('two'))
	println(b.replace_v('three'))
	println(b.replace_m('four'))
	b.add_all('five', 'six')
	b.add_optional('seven')
	for _ in 0 .. 4 {
		println(b.take())
	}
	println(b.v)
	println(b.m)
}

fn containers() ! {
	mut heap := datatypes.MinHeap[string]{}
	heap.insert('beta')
	heap.insert('alpha')
	heap.insert('gamma')
	for _ in 0 .. 3 {
		println(heap.pop()!)
	}
	mut deque := datatypes.new_deque[string]()
	deque.push_back('front')
	deque.push_back('back')
	println(deque.pop_front()!)
	println(deque.pop_back()!)
	mut slots := datatypes.new_slot_map[string]()
	key := slots.insert('slot')
	println(slots.remove(key) or { 'none' })
	mut bimap := datatypes.new_bimap[string, string]()
	bimap.set('k', 'v')!
	println(bimap.delete_value('v'))
	println(bimap.len())
	mut queue := datatypes.new_indexed_priority_queue[string, int]()
	queue.push('late', 2)!
	queue.push('early', 1)!
	println(queue.pop()!)
	println(queue.pop()!)
}

// The containers copy allocated strings, which the caller frees.
fn allocated(i int) ! {
	a := 'a\${i}'
	b := 'b\${i}'
	mut stack := datatypes.Stack[string]{}
	stack.push(a)
	stack.push(b)
	println(stack.pop()!)
	println(stack.peek()!)
	mut ring := datatypes.new_ringbuffer[string](2)
	ring.push(a)!
	ring.push(b)!
	println(ring.pop()!)
	println(ring.pop()!)
	println(a + b)
}

fn main() {
	boxes()
	containers()!
	allocated(1)!
}
"

const autofree_generic_container_output = ['one', 'one', 'one', 'two', 'five', 'six', 'seven',
	'three', "{'k': 'four'}", 'alpha', 'beta', 'gamma', 'front', 'back', 'slot', 'true', '0', 'early',
	'late', 'b1', 'a1', 'a1', 'b1', 'a1b1']

fn test_autofree_generic_container() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generic_container_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generic_container_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space().split_into_lines() == autofree_generic_container_output, out.output
	run_sanitized(root, source, autofree_generic_container_output)
}
