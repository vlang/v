import os

// With -autofree, a local that holds a new string is freed by its owner. A call that stores the string (in an array, a channel, a generic
// container, a variadic array, the struct of named arguments or another thread) must get its own
// copy, and so must the caller of a function literal that returns its argument. A local with the
// result of a method that returns another method call is not freed then, and stays readable.
const autofree_retained_string_args_source = "module main

import datatypes

struct E {
	op string
}

fn (e E) inner() string {
	return '\${e.op}!'
}

fn (e E) key() string {
	return e.inner()
}

fn (e E) oinner() ?string {
	return '\${e.op}!'
}

fn (e E) okey() ?string {
	return e.oinner()
}

fn (e E) nokey() ?string {
	return none
}

type Sum = int | string

struct Gen[T] {
mut:
	items []T
}

fn (mut g Gen[T]) add(t T) {
	g.items << t
}

fn (mut g Gen[T]) put(t T) {
	g.items.insert(0, t)
}

fn insert_param(mut a []string, s string) {
	a.insert(0, s)
}

fn push_param(mut st datatypes.Stack[string], s string) {
	st.push(s)
}

fn send_param(ch chan string, s string) {
	ch <- s
}

fn try_push_param(ch chan string, s string) {
	ch.try_push(s)
}

fn all(a ...string) []string {
	return a
}

fn echo(s string) string {
	return s
}

@[params]
struct Opts {
	id    int
	name  string
	maybe ?string
	value Sum
}

fn keep(o Opts) Opts {
	return o
}

fn (e E) keep_field(o Opts) string {
	return o.name
}

fn keep_param(s string) Opts {
	return keep(name: s)
}

fn keep_generic[T](t T, o Opts) Opts {
	return o
}

fn keep_all(o ...Opts) []Opts {
	return o
}

fn opts_len(o Opts) int {
	return o.name.len
}

fn same[T](t T, u T) bool {
	return t == u
}

fn variadic_len(a ...string) int {
	mut n := 0
	for s in a {
		n += s.len
	}
	return n
}

fn store(mode string, wrapped bool, e E) []string {
	mut arr := []string{cap: 20}
	mut sums := []Sum{}
	mut st := datatypes.Stack[string]{}
	mut ll := datatypes.LinkedList[string]{}
	mut g := Gen[string]{}
	mut threads := []thread string{}
	mut opts := []Opts{}
	mut keepers := []thread Opts{}
	ch := chan string{cap: 9}
	for i in 0 .. 3 {
		k := if wrapped { e.okey() or { 'q' } } else { e.key() }
		s := e.okey() or { 'q' }
		p := e.inner()
		match mode {
			'insert' {
				arr.insert(0, k)
				arr.insert(0, s)
				arr.insert(0, p)
			}
			'prepend' {
				arr.prepend(s)
				arr.prepend(p)
			}
			'twice' {
				arr.insert(0, s)
				arr << s
				st.push(s)
				arr.prepend(p)
				arr << p
			}
			'branch' {
				arr.insert(0, if i >= 0 { s } else { 'n' })
				arr.insert(0, match i {
					9 { 'n' }
					else { p }
				})
				arr.insert(0, e.nokey() or { p })
			}
			'try_insert' {
				arr.try_insert(0, s)
				arr.try_push(p)
			}
			'push_many' {
				unsafe {
					arr.push_many(&s, 1)
					arr.push_many(&p, 1)
				}
			}
			'insert_param' {
				insert_param(mut arr, s)
				insert_param(mut arr, p)
			}
			'sum' {
				sums.insert(0, s)
				sums.insert(0, Sum(p))
			}
			'stack' {
				st.push(s)
				st.push(p)
			}
			'stack_param' {
				push_param(mut st, s)
				push_param(mut st, p)
			}
			'list' {
				ll.push(s)
				ll.push(p)
			}
			'generic' {
				g.add(s)
				g.add(p)
				g.put(s)
				g.put(p)
			}
			'spawn' {
				threads << spawn echo(s)
				threads << spawn echo(p)
			}
			'send' {
				send_param(ch, s)
				send_param(ch, p)
			}
			'try_push' {
				ch.try_push(s)
				ch.try_push(p)
				try_push_param(ch, s)
			}
			'variadic' {
				arr << all(s, p)
			}
			'named' {
				opts << keep(name: s)
				opts << keep(id: 1, name: p)
				opts << keep(name: if i >= 0 { k } else { 'n' })
				opts << keep_param(p)
				opts << keep_generic(1, name: p)
				arr << e.keep_field(name: s)
			}
			'named_wrapped' {
				opts << keep(maybe: s)
				opts << keep(maybe: p)
				opts << keep(value: s)
				opts << keep(value: Sum(p))
			}
			'named_variadic' {
				opts << keep_all(name: s)
				opts << keep_all(name: p)
			}
			'named_literal' {
				f := fn (o Opts) Opts {
					return o
				}
				opts << f(name: s)
				opts << f(name: p)
			}
			'named_spawn' {
				keepers << spawn keep(name: s)
				keepers << spawn keep(name: p)
			}
			'fn_literal' {
				f := fn (a string, b string) string {
					return a
				}
				arr << f(s, 'n')
				arr << f(p, 'n')
				x := fn (a string) string {
					return a
				}(k)
				arr << x
			}
			else {}
		}
	}
	for t in threads {
		arr << t.wait()
	}
	for t in keepers {
		opts << t.wait()
	}
	for o in opts {
		if o.name != '' {
			arr << o.name
		}
		if v := o.maybe {
			arr << v
		}
		if o.value is string {
			arr << o.value
		}
	}
	sent := int(ch.len)
	for _ in 0 .. sent {
		arr << <-ch
	}
	for x in sums {
		if x is string {
			arr << x
		}
	}
	for !st.is_empty() {
		arr << st.pop() or { 'empty' }
	}
	arr << ll.array()
	arr << g.items
	return arr
}

fn read(ch chan string, e E) int {
	mut total := 0
	eprintln('BEGIN read')
	for _ in 0 .. 3 {
		k := e.inner()
		if same(k, k) {
			total++
		}
	}
	eprintln('END read')
	eprintln('BEGIN variadic')
	for _ in 0 .. 3 {
		k := e.inner()
		total += variadic_len(k, 'ab')
	}
	eprintln('END variadic')
	eprintln('BEGIN named')
	for _ in 0 .. 3 {
		k := e.inner()
		total += opts_len(name: k)
	}
	eprintln('END named')
	eprintln('BEGIN full')
	for _ in 0 .. 3 {
		k := e.inner()
		if ch.try_push(k) == .success {
			total++
		}
	}
	eprintln('END full')
	return total
}

fn main() {
	e := E{'ab'.repeat(9)}
	for mode in ['insert', 'prepend', 'twice', 'branch', 'try_insert', 'push_many', 'insert_param',
		'sum', 'stack', 'stack_param', 'list', 'generic', 'spawn', 'send', 'try_push', 'variadic',
		'named', 'named_wrapped', 'named_variadic', 'named_literal', 'named_spawn', 'fn_literal'] {
		for wrapped in [false, true] {
			kept := store(mode, wrapped, e)
			// Reuse the memory that was freed by mistake.
			mut other := []string{}
			for i in 0 .. 40 {
				other << 'cd'.repeat(9) + (i % 10).str()
			}
			assert kept.len >= 6, mode
			for x in kept {
				assert x == 'ababababababababab!', mode
			}
			assert other.len == 40
		}
	}
	full := chan string{cap: 1}
	full <- 'x'
	assert read(full, e) == 3 * (1 + 21 + 19)
	println('ok')
}
"

fn autofree_retained_region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_retained_string_args() {
	root := os.join_path(os.vtmp_dir(), 'autofree_retained_string_args_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_retained_string_args_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		// Reading the argument needs no copy, and a copy that was not sent is freed.
		for name in ['read', 'named', 'full'] {
			r := autofree_retained_region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${r}'
		}
		// The strings of a variadic call are not copied for a callee that only reads them. The
		// array of the arguments itself is not freed.
		variadic := autofree_retained_region(out.output, 'variadic')
		assert variadic.count('free ptr:') == variadic.count('malloc_noscan'), variadic
	}
}

// A generic container can return a stored string and then free its slot. That is safe for a
// literal, which is never freed, so the copy that such a call stores must stay a literal.
const autofree_stored_literal_source = "module main

import datatypes

type Sum = int | string

struct Box[T] {
mut:
	items []T
}

fn (mut b Box[T]) add(t T) {
	b.items << t
}

fn (mut b Box[T]) add_all(list ...T) {
	b.items << list
}

fn (mut b Box[T]) replace_first(t T) T {
	old := b.items[0]
	b.items[0] = t
	return old
}

fn (mut b Box[T]) take() T {
	old := b.items[0]
	b.items.delete(0)
	return old
}

fn swap[T](mut a []T, t T) T {
	old := a[0]
	a[0] = t
	return old
}

fn insert_param(mut h datatypes.MinHeap[string], s string) {
	h.insert(s)
}

fn boxes(flag bool) {
	mut b := Box[string]{}
	s := 'one'
	t := 'two'
	b.add(s)
	println(b.replace_first(t))
	b.add_all(s, t)
	b.add(if flag { s } else { t })
	b.items.insert(0, s)
	b.items.prepend(t)
	unsafe { b.items.push_many(&s, 1) }
	for b.items.len > 0 {
		println(b.take())
	}
	mut a := ['x']
	println(swap(mut a, s))
	println(swap(mut a, t))
	println(a)
	println(s + t)
}

fn sums() {
	mut b := Box[Sum]{}
	s := 'sum'
	b.add(Sum(s))
	println(b.replace_first(s))
	println(b.take())
}

fn containers() ! {
	mut heap := datatypes.MinHeap[string]{}
	mut s := 'beta'
	heap.insert(s)
	s = 'alpha'
	heap.insert(s)
	insert_param(mut heap, 'gamma')
	for _ in 0 .. 3 {
		println(heap.pop()!)
	}
	front := 'front'
	back := 'back'
	mut deque := datatypes.new_deque[string]()
	deque.push_back(front)
	deque.push_back(back)
	println(deque.pop_front()!)
	println(deque.pop_back()!)
	mut slots := datatypes.new_slot_map[string]()
	key := slots.insert(front)
	println(slots.remove(key) or { 'none' })
	mut bimap := datatypes.new_bimap[string, string]()
	bimap.set(front, back)!
	println(bimap.delete_value(back))
	mut queue := datatypes.new_indexed_priority_queue[string, int]()
	queue.push(back, 2)!
	queue.push(front, 1)!
	println(queue.pop()!)
	println(queue.pop()!)
}

fn main() {
	boxes(true)
	sums()
	containers()!
}
"

const autofree_stored_literal_output = ['one', 'two', 'one', 'two', 'one', 'two', 'one', 'one',
	'x', 'one', "['two']", 'onetwo', "Sum('sum')", "Sum('sum')", 'alpha', 'beta', 'gamma', 'front',
	'back', 'front', 'true', 'front', 'back']

fn test_autofree_stored_literal() {
	root := os.join_path(os.vtmp_dir(), 'autofree_stored_literal_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_stored_literal_source) or { panic(err) }
	mut sanitizer_flags := [[]string{}]
	$if macos {
		sanitizer_flags << ['-cc', 'clang', '-cflags', '-fsanitize=address']
	}
	os.setenv('ASAN_OPTIONS', 'detect_leaks=0', true)
	for flags in sanitizer_flags {
		mut command := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none']
		command << flags
		command << ['run', source]
		out := os.exec(command)
		assert out.exit_code == 0, out.output
		assert out.output.trim_space().split_into_lines() == autofree_stored_literal_output, out.output
	}
}
