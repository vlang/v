type SmartcastMapSum = int | string

fn append_opt_str(o ?string, xs []string) []string {
	if o != none {
		return xs.map(it + o)
	}
	return xs
}

fn prepend_opt_str(o ?string, xs []string) []string {
	if o != none {
		return xs.map(o + it)
	}
	return xs
}

fn replace_opt_str(o ?string, xs []string) []string {
	if o != none {
		return xs.map(o)
	}
	return xs
}

fn append_opt_str_assign(o ?string, xs []string) []string {
	if o != none {
		res := xs.map(it + o)
		return res
	}
	return xs
}

fn add_opt_int(o ?int, xs []int) []int {
	if o != none {
		return xs.map(it + o)
	}
	return xs
}

fn add_opt_int_rev(o ?int, xs []int) []int {
	if o != none {
		return xs.map(o + it)
	}
	return xs
}

fn add_opt_int_assign(o ?int, xs []int) []int {
	if o != none {
		res := xs.map(it + o)
		return res
	}
	return xs
}

fn early_return_opt_str(o ?string, xs []string) []string {
	if o == none {
		return xs
	}
	return xs.map(it + o)
}

fn lambda_opt_str(o ?string, xs []string) []string {
	if o != none {
		return xs.map(|x| x + o)
	}
	return xs
}

fn lambda_direct_opt_str(o ?string, xs []string) []string {
	if o != none {
		return xs.map(|_| o)
	}
	return xs
}

fn map_unnarrowed_opt_str(o ?string, xs []string) []?string {
	return xs.map(o)
}

fn map_if_inside_map_opt_str(o ?string, xs []string) []string {
	return xs.map(if o != none { it + o } else { it })
}

fn map_opt_sum_rev(o ?SmartcastMapSum, xs []int) []int {
	if o != none {
		if o is int {
			return xs.map(o + it)
		}
	}
	return xs
}

fn test_smartcast_option_captured_in_map_string() {
	assert append_opt_str('!', ['a', 'b']) == ['a!', 'b!']
	assert append_opt_str(none, ['a', 'b']) == ['a', 'b']
	assert prepend_opt_str('!', ['a', 'b']) == ['!a', '!b']
	assert replace_opt_str('!', ['a', 'b']) == ['!', '!']
	assert append_opt_str_assign('!', ['a', 'b']) == ['a!', 'b!']
	assert early_return_opt_str('!', ['a', 'b']) == ['a!', 'b!']
	assert early_return_opt_str(none, ['a', 'b']) == ['a', 'b']
	assert lambda_opt_str('!', ['a', 'b']) == ['a!', 'b!']
	assert lambda_direct_opt_str('!', ['a', 'b']) == ['!', '!']
}

fn test_smartcast_option_captured_in_map_int() {
	assert add_opt_int(10, [1, 2]) == [11, 12]
	assert add_opt_int(none, [1, 2]) == [1, 2]
	assert add_opt_int_rev(10, [1, 2]) == [11, 12]
	assert add_opt_int_assign(10, [1, 2]) == [11, 12]
}

fn test_smartcast_option_in_filter_all_any() {
	o := ?string('a')
	xs := ['a', 'b']
	if o != none {
		assert xs.filter(it == o) == ['a']
		assert xs.any(it == o)
		assert !xs.all(it == o)
	} else {
		assert false
	}
}

fn test_unnarrowed_option_in_map_stays_optional() {
	some := map_unnarrowed_opt_str('!', ['a', 'b'])
	assert some.len == 2
	assert some[0] or { '' } == '!'
	assert some[1] or { '' } == '!'
	empty := map_unnarrowed_opt_str(none, ['a', 'b'])
	assert empty.len == 2
	assert empty[0] == none
	assert empty[1] == none
}

fn stale_after_if_write(o ?string, xs []string, cond bool) []?string {
	mut v := o
	if v != none {
		if cond {
			v = none
		}
		r := xs.map(v)
		return r
	}
	return xs.map(v)
}

fn stale_after_else_write(o ?string, xs []string, cond bool) []?string {
	mut v := o
	if v == none {
		v = 'b'
	} else {
		if cond {
			v = none
		}
		r := xs.map(v)
		return r
	}
	return xs.map(v)
}

fn stale_after_match_write(o ?string, xs []string, n int) []?string {
	mut v := o
	if v != none {
		match n {
			1 { v = none }
			else {}
		}
		r := xs.map(v)
		return r
	}
	return xs.map(v)
}

fn stale_after_for_write(o ?string, xs []string, n int) []?string {
	mut v := o
	if v != none {
		for i := 0; i < n; i++ {
			v = none
		}
		r := xs.map(v)
		return r
	}
	return xs.map(v)
}

fn generic_opt_map[T](o ?T, xs []T) []T {
	if o != none {
		return xs.map(o)
	}
	return xs
}

fn test_smartcast_option_nested_in_map() {
	assert map_if_inside_map_opt_str('!', ['a', 'b']) == ['a!', 'b!']
	assert map_if_inside_map_opt_str(none, ['a', 'b']) == ['a', 'b']
	assert map_opt_sum_rev(10, [1, 2]) == [11, 12]
	assert map_opt_sum_rev('x', [1, 2]) == [1, 2]
	assert map_opt_sum_rev(none, [1, 2]) == [1, 2]
}

fn test_option_reassigned_in_branch_stays_optional_in_map() {
	r1 := stale_after_if_write('a', ['x'], true)
	assert r1.len == 1
	assert r1[0] == none
	r1_keep := stale_after_if_write('a', ['x'], false)
	assert r1_keep[0] or { '' } == 'a'

	r2 := stale_after_else_write('a', ['x'], true)
	assert r2.len == 1
	assert r2[0] == none
	r2_else := stale_after_else_write(none, ['x'], false)
	assert r2_else[0] or { '' } == 'b'

	r3 := stale_after_match_write('a', ['x'], 1)
	assert r3.len == 1
	assert r3[0] == none
	r3_keep := stale_after_match_write('a', ['x'], 0)
	assert r3_keep[0] or { '' } == 'a'

	r4 := stale_after_for_write('a', ['x'], 1)
	assert r4.len == 1
	assert r4[0] == none
	r4_keep := stale_after_for_write('a', ['x'], 0)
	assert r4_keep[0] or { '' } == 'a'
}

fn test_generic_smartcast_option_captured_in_map() {
	assert generic_opt_map('!', ['a', 'b']) == ['!', '!']
	assert generic_opt_map(?string(none), ['a', 'b']) == ['a', 'b']
	assert generic_opt_map(10, [1, 2]) == [10, 10]
	assert generic_opt_map(?int(none), [1, 2]) == [1, 2]
}

fn interpolate_opt_str(o ?string, xs []string) []string {
	if o != none {
		return xs.map('${o}${it}')
	}
	return xs
}

fn test_smartcast_option_interpolated_in_map() {
	assert interpolate_opt_str('!', ['a', 'b']) == ['!a', '!b']
}

fn first_value(r []?int) int {
	assert r.len == 1
	return r[0] or { -1 }
}

fn test_option_written_later_in_loop_stays_optional_in_map() {
	mut seen := []int{}
	mut cur := ?int(1)
	if cur != none {
		for _ in 0 .. 2 {
			r := [0].map(cur)
			seen << first_value(r)
			cur = none
		}
	}
	assert seen == [1, -1]

	seen.clear()
	cur = 2
	if cur != none {
		for i := 0; i < 2; cur = none {
			r := [0].map(cur)
			seen << first_value(r)
			i++
		}
	}
	assert seen == [2, -1]

	seen.clear()
	cur = 3
	if cur != none {
		for i in 0 .. 2 {
			for _ in 0 .. 1 {
				r := [0].map(cur)
				seen << first_value(r)
			}
			if i == 0 {
				cur = none
			}
		}
	}
	assert seen == [3, -1]

	seen.clear()
	cur = 4
	for cur != none {
		for _ in 0 .. 2 {
			r := [0].map(cur)
			seen << first_value(r)
			cur = none
		}
	}
	assert seen == [4, -1]
}

fn write_after_guard_return(o ?int) []int {
	mut seen := []int{}
	mut cur := o
	if cur == none {
		return seen
	}
	for _ in 0 .. 2 {
		r := [0].map(cur)
		seen << first_value(r)
		cur = none
	}
	return seen
}

fn write_after_guard_goto(o ?int) []int {
	mut seen := []int{}
	mut cur := o
	if cur != none {
		again:
		r := [0].map(cur)
		seen << first_value(r)
		cur = none
		if seen.len < 2 {
			unsafe {
				goto again
			}
		}
	}
	return seen
}

fn write_after_defer(mut seen []int) {
	mut cur := ?int(1)
	if cur == none {
		return
	}
	defer {
		r := [0].map(cur)
		seen << first_value(r)
	}
	cur = none
}

fn map_in_defer(o ?int, mut seen []int) {
	if o != none {
		defer {
			r := [10].map(it + o)
			seen << r
		}
	}
	mut cur := o
	defer {
		if cur != none {
			r := [20].map(it + cur)
			seen << r
		}
	}
	cur = 3
}

fn test_option_narrowed_in_defer_is_unwrapped_in_map() {
	mut seen := []int{}
	map_in_defer(1, mut seen)
	seen.sort()
	assert seen == [11, 23]
}

fn test_option_written_before_repeated_or_deferred_map_stays_optional() {
	assert write_after_guard_return(1) == [1, -1]
	assert write_after_guard_return(none) == []
	assert write_after_guard_goto(1) == [1, -1]
	mut seen := []int{}
	write_after_defer(mut seen)
	assert seen == [-1]
}

fn generic_loop_write[T](o ?T, xs []T) string {
	mut out := ''
	mut cur := o
	if cur != none {
		for _ in 0 .. 2 {
			out += '${xs.map(cur)}'
			cur = none
		}
	}
	return out
}

fn test_generic_option_written_later_in_loop_stays_optional_in_map() {
	assert generic_loop_write(1, [1]) == '[Option(1)][Option(none)]'
	assert generic_loop_write('a', ['b']) == "[Option('a')][Option(none)]"
}

fn test_loop_that_checks_the_option_again_keeps_the_narrowing() {
	mut seen := []int{}
	mut o := ?int(2)
	for o != none {
		r := [10].map(it + o)
		seen << r
		direct := [0].map(o)
		seen << direct
		o = if seen.len < 4 { ?int(1) } else { ?int(none) }
	}
	assert seen == [12, 2, 11, 1]

	mut cur := ?int(5)
	for {
		if cur != none {
			r := [0].map(cur)
			seen << r
			cur = none
			continue
		}
		break
	}
	assert seen == [12, 2, 11, 1, 5]

	cur = 6
	if cur != none {
		// The iterated container is evaluated once, before the write.
		for x in [1].map(cur) {
			seen << x
			cur = none
		}
	}
	assert seen == [12, 2, 11, 1, 5, 6]
}

fn double(i int) int {
	return i * 2
}

fn above_one(i int) bool {
	return i > 1
}

fn map_opt_fn(o ?fn (int) int, xs []int) []int {
	if o != none {
		return xs.map(o)
	}
	return []
}

fn map_opt_fn_guard(o ?fn (int) int, xs []int) []int {
	if o == none {
		return []
	}
	return xs.map(o)
}

fn filter_opt_fn(o ?fn (int) bool, xs []int) []int {
	if o != none {
		return xs.filter(o)
	}
	return []
}

fn test_smartcast_option_fn_as_array_callback() {
	assert map_opt_fn(double, [1, 2]) == [2, 4]
	assert map_opt_fn(none, [1, 2]) == []
	assert map_opt_fn_guard(double, [1, 2]) == [2, 4]
	k := 5
	assert map_opt_fn(fn [k] (i int) int {
		return i + k
	}, [1, 2]) == [6, 7]
	assert filter_opt_fn(above_one, [1, 2]) == [2]
	assert filter_opt_fn(none, [1, 2]) == []
	o := ?fn (int) bool(above_one)
	if o != none {
		assert [1, 2].any(o)
		assert ![1, 2].all(o)
		assert [1, 2, 3].count(o) == 2
	}
}

fn suffix_in_loop(xs []string, sep ?string) []string {
	mut out := []string{}
	mut s := sep
	if s != none {
		for x in xs {
			out << [x].map(it + s)
			r := [x].map(s + it)
			out << r
			l := [x].map(|v| v + s)
			out << l
			s = s + '-'
		}
	}
	return out
}

fn suffix_with_closure_local(xs []string, sep ?string) []string {
	mut out := []string{}
	if sep != none {
		for x in xs {
			r := [x].map(it + sep)
			out << r
			f := fn () int {
				mut sep := 1
				sep = 2
				return 3
			}
			out << f().str()
		}
	}
	return out
}

struct LoopHolder {
	text string
}

fn wrap_text(s string) string {
	return '<' + s + '>'
}

fn test_option_operand_written_later_in_loop_is_unwrapped_in_map() {
	assert suffix_in_loop(['a', 'b'], '!') == ['a!', '!a', 'a!', 'b!-', '!-b', 'b!-']
	assert suffix_in_loop(['a'], none) == []
	assert suffix_with_closure_local(['x'], '!') == ['x!', '3']

	mut seen := []string{}
	mut s := ?string('xy')
	if s != none {
		for _ in 0 .. 2 {
			lens := ['a'].map(s.len)
			upper := ['a'].map(s.to_upper())
			called := ['a'].map(wrap_text(s))
			text := ['a'].map('${it}${s}')
			bytes := ['a'].map(s[0])
			holders := ['a'].map(LoopHolder{ text: s })
			less := ['a'].map(it < s)
			same := ['xy'].filter(it == s)
			branch := ['a'].map(if it == 'a' { s } else { it })
			seen << '${lens[0]} ${upper[0]} ${called[0]} ${text[0]} ${bytes[0]} ${holders[0].text} ${less[0]} ${same.len} ${branch[0]}'
			s = s + 'z'
		}
	}
	assert seen == ['2 XY <xy> axy 120 xy true 1 xy', '3 XYZ <xyz> axyz 120 xyz true 0 xyz']
}

fn test_int_option_operand_written_later_in_loop_is_unwrapped_in_map() {
	mut seen := []int{}
	mut n := ?int(1)
	if n != none {
		for _ in 0 .. 2 {
			shifted := [4].map(it << n)
			masked := [4].map(it | n)
			negated := [4].map(-n)
			inverted := [4].map(~n)
			seen << shifted
			seen << masked
			seen << negated
			seen << inverted
			n = n + 1
		}
	}
	assert seen == [8, 5, -1, -2, 16, 6, -2, -3]
}

fn write_after_guard_goto_nested_label(o ?int) []int {
	mut seen := []int{}
	mut cur := o
	mut k := 0
	if cur != none {
		if seen.len < 5 {
			again:
			k++
		}
		r := [0].map(cur)
		seen << first_value(r)
		if k < 2 {
			cur = none
			unsafe {
				goto again
			}
		}
	}
	return seen
}

fn test_option_written_before_goto_to_nested_label_stays_optional() {
	assert write_after_guard_goto_nested_label(1) == [1, -1]
}

fn test_loop_label_without_goto_keeps_the_narrowing() {
	mut seen := []int{}
	o := ?int(4)
	if o != none {
		outer: for _ in 0 .. 2 {
			for {
				r := [0].map(o)
				seen << r
				continue outer
			}
		}
	}
	assert seen == [4, 4]
}
