import os

// With -autofree, a caller frees an owned result of a function whichever of the two is
// checked first, and whether or not the check is parallel (see
// ownership_settle_return_summaries). Here each caller is declared before its callee. A
// result that is also freed by hand, or stored elsewhere, must not be freed twice.
const autofree_settled_return_summaries_source = "struct Keep {
mut:
	last string
}

fn main() {
	mut n := 0
	eprintln('BEGIN pair')
	for i in 0 .. 4 {
		size, name := pair(i)
		n += size + name.len
	}
	eprintln('END pair')
	eprintln('BEGIN chained')
	for i in 0 .. 4 {
		name := outer(i)
		n += name.len
	}
	eprintln('END chained')
	eprintln('BEGIN list')
	for i in 0 .. 4 {
		items, more := list(i)
		n += items.len + int(more)
	}
	eprintln('END list')
	eprintln('BEGIN released')
	for i in 0 .. 4 {
		_, name := pair(i)
		n += name.len
		unsafe { name.free() }
	}
	eprintln('END released')
	eprintln('BEGIN helper')
	for i in 0 .. 4 {
		_, name := pair(i)
		read_only(name)
		release(name)
	}
	eprintln('END helper')
	eprintln('BEGIN kept')
	for i in 0 .. 4 {
		mut k := Keep{}
		_, name := kept(mut k, i)
		n += name.len
		assert k.last == 'k\${i}'
	}
	eprintln('END kept')
	assert n == 38
	println('ok')
}

fn release(s string) {
	unsafe { s.free() }
}

fn read_only(s string) {
	if s.len < 0 {
		unsafe { s.free() }
	}
}

fn pair(n int) (int, string) {
	mut name := ''
	for i in 0 .. n {
		name += '\${i}'
		if i == 2 {
			return i, name
		}
	}
	return n, name
}

fn outer(n int) string {
	_, name := middle(n)
	return name
}

fn middle(n int) (bool, string) {
	size, name := pair(n)
	return size > 1, name
}

fn list(n int) ([]string, bool) {
	mut items := []string{}
	for i in 0 .. n {
		items << 'i\${i}'
	}
	return items, n > 2
}

fn kept(mut k Keep, n int) (int, string) {
	name := 'k\${n}'
	k.last = name
	return n, name
}
"

// Functions that return a new value on one path, and an element that their parameter keeps on
// another. The caller frees the result, so it needs a copy of the element. The `early` callers
// are declared before their callee, and the `late` ones after it.
const autofree_mixed_returns_source = "struct Box {
	l []string
}

struct P {
	n string
}

fn main() {
	mut n := 0
	for i in 0 .. 3 {
		n += early_elem_call(i)
		n += early_elem_opt_call(i)
		n += early_elem_res_call(i)
		n += early_elem_multi_call(i)
		n += early_value_call(i)
		n += early_value_opt_call(i)
		n += early_value_multi_call(i)
		n += early_field_call(i)
		n += early_field_multi_call(i)
		n += early_list_call(i)
		n += early_list_multi_call(i)
		n += early_item_call(i)
		n += early_item_field_call(i)
		n += early_loop_call(i)
		n += early_replaced_call(i)
		n += early_assigned_call(i)
		n += early_manual_call(i)
		n += early_manual_field_call(i)
		n += early_nested_call(i)
		n += early_nested_multi_call(i)
		n += early_nested_map_call(i)
		n += early_nested_field_call(i)
		n += early_nested_assigned_call(i)
		n += early_nested_replaced_call(i)
		n += early_nested_pair_call(i)
		n += early_unsafe_elem_call(i)
		n += early_unsafe_elem_multi_call(i)
		n += early_unsafe_field_call(i)
		n += early_unsafe_value_call(i)
		n += early_unsafe_whole_call(i)
		n += early_unsafe_ref_call(i)
		n += early_unsafe_local_call(i)
		n += early_unsafe_direct_call(i)
		n += early_unsafe_direct_multi_call(i)
		n += early_unsafe_direct_opt_call(i)
		n += early_unsafe_replaced_call(i)
		n += early_unsafe_list_call(i)
		n += late_elem_call(i)
		n += late_elem_opt_call(i)
		n += late_elem_res_call(i)
		n += late_elem_multi_call(i)
		n += late_value_call(i)
		n += late_value_opt_call(i)
		n += late_value_multi_call(i)
		n += late_field_call(i)
		n += late_field_multi_call(i)
		n += late_list_call(i)
		n += late_list_multi_call(i)
		n += late_item_call(i)
		n += late_item_field_call(i)
		n += late_loop_call(i)
		n += late_replaced_call(i)
		n += late_assigned_call(i)
		n += late_manual_call(i)
		n += late_manual_field_call(i)
		n += late_nested_call(i)
		n += late_nested_multi_call(i)
		n += late_nested_map_call(i)
		n += late_nested_field_call(i)
		n += late_nested_assigned_call(i)
		n += late_nested_replaced_call(i)
		n += late_nested_pair_call(i)
		n += late_unsafe_elem_call(i)
		n += late_unsafe_elem_multi_call(i)
		n += late_unsafe_field_call(i)
		n += late_unsafe_value_call(i)
		n += late_unsafe_whole_call(i)
		n += late_unsafe_ref_call(i)
		n += late_unsafe_local_call(i)
		n += late_unsafe_direct_call(i)
		n += late_unsafe_direct_multi_call(i)
		n += late_unsafe_direct_opt_call(i)
		n += late_unsafe_replaced_call(i)
		n += late_unsafe_list_call(i)
	}
	assert n > 0
	println('ok')
}

fn early_elem_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := early_elem(a, i)
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_elem(a []string, i int) string {
	if i == 1 {
		x := a[0]
		return x
	}
	s := 'f\${i}'
	return s
}

fn early_elem_opt_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := early_elem_opt(a, i) or { 'none' }
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_elem_opt(a []string, i int) ?string {
	if i == 1 {
		x := a[0]
		return x
	}
	s := 'f\${i}'
	return s
}

fn early_elem_res_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := early_elem_res(a, i) or { 'none' }
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_elem_res(a []string, i int) !string {
	if i == 1 {
		x := a[0]
		return x
	}
	s := 'f\${i}'
	return s
}

fn early_elem_multi_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	_, s := early_elem_multi(a, i)
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_elem_multi(a []string, i int) (int, string) {
	if i == 1 {
		x := a[0]
		return i, x
	}
	s := 'f\${i}'
	return i, s
}

fn early_value_call(i int) int {
	a := {
		'a': 'A\${i}'
	}
	s := early_value(a, i)
	assert a['a'] == 'A\${i}'
	return s.len
}

fn early_value(a map[string]string, i int) string {
	if i == 1 {
		x := a['a']
		return x
	}
	s := 'f\${i}'
	return s
}

fn early_value_opt_call(i int) int {
	a := {
		'a': 'A\${i}'
	}
	s := early_value_opt(a, i) or { 'none' }
	assert a['a'] == 'A\${i}'
	return s.len
}

fn early_value_opt(a map[string]string, i int) ?string {
	if i == 1 {
		x := a['a']
		return x
	}
	s := 'f\${i}'
	return s
}

fn early_value_multi_call(i int) int {
	a := {
		'a': 'A\${i}'
	}
	_, s := early_value_multi(a, i)
	assert a['a'] == 'A\${i}'
	return s.len
}

fn early_value_multi(a map[string]string, i int) (int, string) {
	if i == 1 {
		x := a['a']
		return i, x
	}
	s := 'f\${i}'
	return i, s
}

fn early_field_call(i int) int {
	a := Box{
		l: ['q\${i}']
	}
	s := early_field(a, i)
	assert a.l[0] == 'q\${i}'
	return s.len
}

fn early_field(a Box, i int) string {
	if i == 1 {
		x := a.l[0]
		return x
	}
	s := 'f\${i}'
	return s
}

fn early_field_multi_call(i int) int {
	a := Box{
		l: ['q\${i}']
	}
	_, s := early_field_multi(a, i)
	assert a.l[0] == 'q\${i}'
	return s.len
}

fn early_field_multi(a Box, i int) (int, string) {
	if i == 1 {
		x := a.l[0]
		return i, x
	}
	s := 'f\${i}'
	return i, s
}

fn early_list_call(i int) int {
	a := [['q\${i}']]
	s := early_list(a, i)
	assert a[0][0] == 'q\${i}'
	return s[0].len
}

fn early_list(a [][]string, i int) []string {
	if i == 1 {
		x := a[0]
		return x
	}
	s := ['f\${i}']
	return s
}

fn early_list_multi_call(i int) int {
	a := [['q\${i}']]
	_, s := early_list_multi(a, i)
	assert a[0][0] == 'q\${i}'
	return s[0].len
}

fn early_list_multi(a [][]string, i int) (int, []string) {
	if i == 1 {
		x := a[0]
		return i, x
	}
	s := ['f\${i}']
	return i, s
}

fn early_item_call(i int) int {
	a := [P{
		n: 'q\${i}'
	}]
	_, s := early_item(a, i)
	assert a[0].n == 'q\${i}'
	return s.n.len
}

fn early_item(a []P, i int) (int, P) {
	if i == 1 {
		x := a[0]
		return i, x
	}
	s := P{
		n: 'f\${i}'
	}
	return i, s
}

fn early_item_field_call(i int) int {
	a := [P{
		n: 'q\${i}'
	}]
	_, s := early_item_field(a, i)
	assert a[0].n == 'q\${i}'
	return s.len
}

fn early_item_field(a []P, i int) (int, string) {
	if i == 1 {
		x := a[0]
		return i, x.n
	}
	s := 'f\${i}'
	return i, s
}

fn early_loop_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	_, s := early_loop(a, i)
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_loop(a []string, i int) (int, string) {
	mut b := ''
	for e in a {
		b = e
	}
	if i == 1 {
		x := a[0]
		return i, x
	}
	return i, b
}

fn early_replaced_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	_, s := early_replaced(a, i)
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_replaced(a []string, i int) (int, string) {
	mut x := a[0]
	if i == 1 {
		x = 'f\${i}'
	}
	return i, x
}

fn early_assigned_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := early_assigned(a, i)
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_assigned(a []string, i int) string {
	mut x := 'f\${i}'
	if i == 1 {
		x = a[0]
	}
	return x
}

fn early_manual_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	_, s := early_manual(a, i)
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

@[manualfree]
fn early_manual(a []string, i int) (int, string) {
	if i == 1 {
		x := a[0]
		return i, x
	}
	s := 'f\${i}'
	return i, s
}

fn early_manual_field_call(i int) int {
	a := P{
		n: 'q\${i}'
	}
	_, s := early_manual_field(a, i)
	assert a.n == 'q\${i}'
	return s.len
}

@[manualfree]
fn early_manual_field(a P, i int) (int, string) {
	mut x := a.n
	if i == 1 {
		x = 'f\${i}'
	}
	return i, x
}

@[manualfree]
fn late_manual_field(a P, i int) (int, string) {
	mut x := a.n
	if i == 1 {
		x = 'f\${i}'
	}
	return i, x
}

fn late_manual_field_call(i int) int {
	a := P{
		n: 'q\${i}'
	}
	_, s := late_manual_field(a, i)
	assert a.n == 'q\${i}'
	return s.len
}

fn late_elem(a []string, i int) string {
	if i == 1 {
		x := a[0]
		return x
	}
	s := 'f\${i}'
	return s
}

fn late_elem_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := late_elem(a, i)
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_elem_opt(a []string, i int) ?string {
	if i == 1 {
		x := a[0]
		return x
	}
	s := 'f\${i}'
	return s
}

fn late_elem_opt_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := late_elem_opt(a, i) or { 'none' }
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_elem_res(a []string, i int) !string {
	if i == 1 {
		x := a[0]
		return x
	}
	s := 'f\${i}'
	return s
}

fn late_elem_res_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := late_elem_res(a, i) or { 'none' }
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_elem_multi(a []string, i int) (int, string) {
	if i == 1 {
		x := a[0]
		return i, x
	}
	s := 'f\${i}'
	return i, s
}

fn late_elem_multi_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	_, s := late_elem_multi(a, i)
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_value(a map[string]string, i int) string {
	if i == 1 {
		x := a['a']
		return x
	}
	s := 'f\${i}'
	return s
}

fn late_value_call(i int) int {
	a := {
		'a': 'A\${i}'
	}
	s := late_value(a, i)
	assert a['a'] == 'A\${i}'
	return s.len
}

fn late_value_opt(a map[string]string, i int) ?string {
	if i == 1 {
		x := a['a']
		return x
	}
	s := 'f\${i}'
	return s
}

fn late_value_opt_call(i int) int {
	a := {
		'a': 'A\${i}'
	}
	s := late_value_opt(a, i) or { 'none' }
	assert a['a'] == 'A\${i}'
	return s.len
}

fn late_value_multi(a map[string]string, i int) (int, string) {
	if i == 1 {
		x := a['a']
		return i, x
	}
	s := 'f\${i}'
	return i, s
}

fn late_value_multi_call(i int) int {
	a := {
		'a': 'A\${i}'
	}
	_, s := late_value_multi(a, i)
	assert a['a'] == 'A\${i}'
	return s.len
}

fn late_field(a Box, i int) string {
	if i == 1 {
		x := a.l[0]
		return x
	}
	s := 'f\${i}'
	return s
}

fn late_field_call(i int) int {
	a := Box{
		l: ['q\${i}']
	}
	s := late_field(a, i)
	assert a.l[0] == 'q\${i}'
	return s.len
}

fn late_field_multi(a Box, i int) (int, string) {
	if i == 1 {
		x := a.l[0]
		return i, x
	}
	s := 'f\${i}'
	return i, s
}

fn late_field_multi_call(i int) int {
	a := Box{
		l: ['q\${i}']
	}
	_, s := late_field_multi(a, i)
	assert a.l[0] == 'q\${i}'
	return s.len
}

fn late_list(a [][]string, i int) []string {
	if i == 1 {
		x := a[0]
		return x
	}
	s := ['f\${i}']
	return s
}

fn late_list_call(i int) int {
	a := [['q\${i}']]
	s := late_list(a, i)
	assert a[0][0] == 'q\${i}'
	return s[0].len
}

fn late_list_multi(a [][]string, i int) (int, []string) {
	if i == 1 {
		x := a[0]
		return i, x
	}
	s := ['f\${i}']
	return i, s
}

fn late_list_multi_call(i int) int {
	a := [['q\${i}']]
	_, s := late_list_multi(a, i)
	assert a[0][0] == 'q\${i}'
	return s[0].len
}

fn late_item(a []P, i int) (int, P) {
	if i == 1 {
		x := a[0]
		return i, x
	}
	s := P{
		n: 'f\${i}'
	}
	return i, s
}

fn late_item_call(i int) int {
	a := [P{
		n: 'q\${i}'
	}]
	_, s := late_item(a, i)
	assert a[0].n == 'q\${i}'
	return s.n.len
}

fn late_item_field(a []P, i int) (int, string) {
	if i == 1 {
		x := a[0]
		return i, x.n
	}
	s := 'f\${i}'
	return i, s
}

fn late_item_field_call(i int) int {
	a := [P{
		n: 'q\${i}'
	}]
	_, s := late_item_field(a, i)
	assert a[0].n == 'q\${i}'
	return s.len
}

fn late_loop(a []string, i int) (int, string) {
	mut b := ''
	for e in a {
		b = e
	}
	if i == 1 {
		x := a[0]
		return i, x
	}
	return i, b
}

fn late_loop_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	_, s := late_loop(a, i)
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_replaced(a []string, i int) (int, string) {
	mut x := a[0]
	if i == 1 {
		x = 'f\${i}'
	}
	return i, x
}

fn late_replaced_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	_, s := late_replaced(a, i)
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_assigned(a []string, i int) string {
	mut x := 'f\${i}'
	if i == 1 {
		x = a[0]
	}
	return x
}

fn late_assigned_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := late_assigned(a, i)
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

@[manualfree]
fn late_manual(a []string, i int) (int, string) {
	if i == 1 {
		x := a[0]
		return i, x
	}
	s := 'f\${i}'
	return i, s
}

fn late_manual_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	_, s := late_manual(a, i)
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_nested_call(i int) int {
	a := [['q\${i}'], ['w\${i}']]
	s := early_nested(a, i)
	assert s.len > 0
	assert a[0][0] == 'q\${i}' && a[1][0] == 'w\${i}'
	return s.len
}

fn early_nested(a [][]string, i int) string {
	if i == 1 {
		x := a[0]
		y := x[0]
		return y
	}
	s := 'f\${i}'
	return s
}

fn early_nested_multi_call(i int) int {
	a := [['q\${i}'], ['w\${i}']]
	_, s := early_nested_multi(a, i)
	assert s.len > 0
	assert a[0][0] == 'q\${i}' && a[1][0] == 'w\${i}'
	return s.len
}

fn early_nested_multi(a [][]string, i int) (int, string) {
	if i == 1 {
		x := a[0]
		y := x[0]
		return i, y
	}
	s := 'f\${i}'
	return i, s
}

fn early_nested_map_call(i int) int {
	a := {
		'a': ['A\${i}']
	}
	s := early_nested_map(a, i) or { 'none' }
	assert s.len > 0
	assert a['a'][0] == 'A\${i}'
	return s.len
}

fn early_nested_map(a map[string][]string, i int) ?string {
	if i == 1 {
		x := a['a']
		y := x[0]
		return y
	}
	s := 'f\${i}'
	return s
}

fn early_nested_field_call(i int) int {
	a := [Box{
		l: ['q\${i}']
	}]
	s := early_nested_field(a, i)
	assert s.len > 0
	assert a[0].l[0] == 'q\${i}'
	return s.len
}

fn early_nested_field(a []Box, i int) string {
	if i == 1 {
		x := a[0]
		y := x.l[0]
		return y
	}
	s := 'f\${i}'
	return s
}

fn early_nested_assigned_call(i int) int {
	a := [['q\${i}'], ['w\${i}']]
	s := early_nested_assigned(a, i)
	assert s.len > 0
	assert a[0][0] == 'q\${i}' && a[1][0] == 'w\${i}'
	return s.len
}

fn early_nested_assigned(a [][]string, i int) string {
	mut y := ''
	if i == 1 {
		x := a[0]
		y = x[0]
		return y
	}
	s := 'f\${i}'
	return s
}

fn early_nested_replaced_call(i int) int {
	a := [['q\${i}'], ['w\${i}']]
	s := early_nested_replaced(a, i)
	assert s.len > 0
	assert a[0][0] == 'q\${i}' && a[1][0] == 'w\${i}'
	return s.len
}

fn early_nested_replaced(a [][]string, i int) string {
	mut y := 'k\${i}'
	if i == 1 {
		x := a[0]
		y = x[0]
	}
	return y
}

fn early_nested_pair_call(i int) int {
	a := [['q\${i}'], ['w\${i}']]
	s := early_nested_pair(a, i)
	assert s.len > 0
	assert a[0][0] == 'q\${i}' && a[1][0] == 'w\${i}'
	return s.len
}

fn early_nested_pair(a [][]string, i int) string {
	if i == 1 {
		x, w := a[0], a[1]
		y, v := x[0], w[0]
		assert v.len > 0
		return y
	}
	s := 'f\${i}'
	return s
}

fn early_unsafe_elem_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := early_unsafe_elem(a, i)
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_unsafe_elem(a []string, i int) string {
	if i == 1 {
		x := unsafe { a[0] }
		return x
	}
	s := 'f\${i}'
	return s
}

fn early_unsafe_elem_multi_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	_, s := early_unsafe_elem_multi(a, i)
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_unsafe_elem_multi(a []string, i int) (int, string) {
	if i == 1 {
		x := unsafe { a[0] }
		return i, x
	}
	s := 'f\${i}'
	return i, s
}

fn early_unsafe_field_call(i int) int {
	a := P{
		n: 'q\${i}'
	}
	s := early_unsafe_field(a, i) or { 'none' }
	assert s.len > 0
	assert a.n == 'q\${i}'
	return s.len
}

fn early_unsafe_field(a P, i int) ?string {
	if i == 1 {
		x := unsafe { a.n }
		return x
	}
	s := 'f\${i}'
	return s
}

fn early_unsafe_value_call(i int) int {
	a := {
		'a': 'A\${i}'
	}
	s := early_unsafe_value(a, i)
	assert s.len > 0
	assert a['a'] == 'A\${i}'
	return s.len
}

fn early_unsafe_value(a map[string]string, i int) string {
	if i == 1 {
		x := unsafe { a['a'] }
		return x
	}
	s := 'f\${i}'
	return s
}

fn early_unsafe_whole_call(i int) int {
	a := 'q\${i}'
	s := early_unsafe_whole(a, i)
	assert s.len > 0
	assert a == 'q\${i}'
	return s.len
}

fn early_unsafe_whole(a string, i int) string {
	if i == 1 {
		x := unsafe { a }
		return x
	}
	s := 'f\${i}'
	return s
}

fn early_unsafe_ref_call(i int) int {
	a := Box{
		l: ['q\${i}']
	}
	s := early_unsafe_ref(&a, i)
	assert s.len > 0
	assert a.l[0] == 'q\${i}'
	return s.len
}

fn early_unsafe_ref(a &Box, i int) string {
	if i == 1 {
		x := unsafe { a.l[0] }
		return x
	}
	s := 'f\${i}'
	return s
}

fn early_unsafe_local_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := early_unsafe_local(a, i)
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_unsafe_local(a []string, i int) string {
	b := ['l\${i}', a[0]]
	if i == 1 {
		x := unsafe { b[0] }
		return x
	}
	s := 'f\${i}'
	return s
}

fn early_unsafe_direct_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := early_unsafe_direct(a, i)
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_unsafe_direct(a []string, i int) string {
	if i == 1 {
		return unsafe { a[0] }
	}
	s := 'f\${i}'
	return s
}

fn early_unsafe_direct_multi_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	_, s := early_unsafe_direct_multi(a, i)
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_unsafe_direct_multi(a []string, i int) (int, string) {
	if i == 1 {
		return i, unsafe { a[0] }
	}
	s := 'f\${i}'
	return i, s
}

fn early_unsafe_direct_opt_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := early_unsafe_direct_opt(a, i) or { 'none' }
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_unsafe_direct_opt(a []string, i int) ?string {
	if i == 1 {
		return unsafe { a[0] }
	}
	s := 'f\${i}'
	return s
}

fn early_unsafe_replaced_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := early_unsafe_replaced(a, i)
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn early_unsafe_replaced(a []string, i int) string {
	mut x := 'k\${i}'
	if i == 1 {
		x = unsafe { a[0] }
	}
	return x
}

fn early_unsafe_list_call(i int) int {
	a := [['q\${i}'], ['w\${i}']]
	s := early_unsafe_list(a, i)
	assert s.len > 0
	assert a[0][0] == 'q\${i}' && a[1][0] == 'w\${i}'
	return s.len
}

fn early_unsafe_list(a [][]string, i int) []string {
	mut x := ['k\${i}']
	if i == 1 {
		x = unsafe { a[0] }
	}
	return x
}

fn late_nested(a [][]string, i int) string {
	if i == 1 {
		x := a[0]
		y := x[0]
		return y
	}
	s := 'f\${i}'
	return s
}

fn late_nested_call(i int) int {
	a := [['q\${i}'], ['w\${i}']]
	s := late_nested(a, i)
	assert s.len > 0
	assert a[0][0] == 'q\${i}' && a[1][0] == 'w\${i}'
	return s.len
}

fn late_nested_multi(a [][]string, i int) (int, string) {
	if i == 1 {
		x := a[0]
		y := x[0]
		return i, y
	}
	s := 'f\${i}'
	return i, s
}

fn late_nested_multi_call(i int) int {
	a := [['q\${i}'], ['w\${i}']]
	_, s := late_nested_multi(a, i)
	assert s.len > 0
	assert a[0][0] == 'q\${i}' && a[1][0] == 'w\${i}'
	return s.len
}

fn late_nested_map(a map[string][]string, i int) ?string {
	if i == 1 {
		x := a['a']
		y := x[0]
		return y
	}
	s := 'f\${i}'
	return s
}

fn late_nested_map_call(i int) int {
	a := {
		'a': ['A\${i}']
	}
	s := late_nested_map(a, i) or { 'none' }
	assert s.len > 0
	assert a['a'][0] == 'A\${i}'
	return s.len
}

fn late_nested_field(a []Box, i int) string {
	if i == 1 {
		x := a[0]
		y := x.l[0]
		return y
	}
	s := 'f\${i}'
	return s
}

fn late_nested_field_call(i int) int {
	a := [Box{
		l: ['q\${i}']
	}]
	s := late_nested_field(a, i)
	assert s.len > 0
	assert a[0].l[0] == 'q\${i}'
	return s.len
}

fn late_nested_assigned(a [][]string, i int) string {
	mut y := ''
	if i == 1 {
		x := a[0]
		y = x[0]
		return y
	}
	s := 'f\${i}'
	return s
}

fn late_nested_assigned_call(i int) int {
	a := [['q\${i}'], ['w\${i}']]
	s := late_nested_assigned(a, i)
	assert s.len > 0
	assert a[0][0] == 'q\${i}' && a[1][0] == 'w\${i}'
	return s.len
}

fn late_nested_replaced(a [][]string, i int) string {
	mut y := 'k\${i}'
	if i == 1 {
		x := a[0]
		y = x[0]
	}
	return y
}

fn late_nested_replaced_call(i int) int {
	a := [['q\${i}'], ['w\${i}']]
	s := late_nested_replaced(a, i)
	assert s.len > 0
	assert a[0][0] == 'q\${i}' && a[1][0] == 'w\${i}'
	return s.len
}

fn late_nested_pair(a [][]string, i int) string {
	if i == 1 {
		x, w := a[0], a[1]
		y, v := x[0], w[0]
		assert v.len > 0
		return y
	}
	s := 'f\${i}'
	return s
}

fn late_nested_pair_call(i int) int {
	a := [['q\${i}'], ['w\${i}']]
	s := late_nested_pair(a, i)
	assert s.len > 0
	assert a[0][0] == 'q\${i}' && a[1][0] == 'w\${i}'
	return s.len
}

fn late_unsafe_elem(a []string, i int) string {
	if i == 1 {
		x := unsafe { a[0] }
		return x
	}
	s := 'f\${i}'
	return s
}

fn late_unsafe_elem_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := late_unsafe_elem(a, i)
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_unsafe_elem_multi(a []string, i int) (int, string) {
	if i == 1 {
		x := unsafe { a[0] }
		return i, x
	}
	s := 'f\${i}'
	return i, s
}

fn late_unsafe_elem_multi_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	_, s := late_unsafe_elem_multi(a, i)
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_unsafe_field(a P, i int) ?string {
	if i == 1 {
		x := unsafe { a.n }
		return x
	}
	s := 'f\${i}'
	return s
}

fn late_unsafe_field_call(i int) int {
	a := P{
		n: 'q\${i}'
	}
	s := late_unsafe_field(a, i) or { 'none' }
	assert s.len > 0
	assert a.n == 'q\${i}'
	return s.len
}

fn late_unsafe_value(a map[string]string, i int) string {
	if i == 1 {
		x := unsafe { a['a'] }
		return x
	}
	s := 'f\${i}'
	return s
}

fn late_unsafe_value_call(i int) int {
	a := {
		'a': 'A\${i}'
	}
	s := late_unsafe_value(a, i)
	assert s.len > 0
	assert a['a'] == 'A\${i}'
	return s.len
}

fn late_unsafe_whole(a string, i int) string {
	if i == 1 {
		x := unsafe { a }
		return x
	}
	s := 'f\${i}'
	return s
}

fn late_unsafe_whole_call(i int) int {
	a := 'q\${i}'
	s := late_unsafe_whole(a, i)
	assert s.len > 0
	assert a == 'q\${i}'
	return s.len
}

fn late_unsafe_ref(a &Box, i int) string {
	if i == 1 {
		x := unsafe { a.l[0] }
		return x
	}
	s := 'f\${i}'
	return s
}

fn late_unsafe_ref_call(i int) int {
	a := Box{
		l: ['q\${i}']
	}
	s := late_unsafe_ref(&a, i)
	assert s.len > 0
	assert a.l[0] == 'q\${i}'
	return s.len
}

fn late_unsafe_local(a []string, i int) string {
	b := ['l\${i}', a[0]]
	if i == 1 {
		x := unsafe { b[0] }
		return x
	}
	s := 'f\${i}'
	return s
}

fn late_unsafe_local_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := late_unsafe_local(a, i)
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_unsafe_direct(a []string, i int) string {
	if i == 1 {
		return unsafe { a[0] }
	}
	s := 'f\${i}'
	return s
}

fn late_unsafe_direct_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := late_unsafe_direct(a, i)
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_unsafe_direct_multi(a []string, i int) (int, string) {
	if i == 1 {
		return i, unsafe { a[0] }
	}
	s := 'f\${i}'
	return i, s
}

fn late_unsafe_direct_multi_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	_, s := late_unsafe_direct_multi(a, i)
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_unsafe_direct_opt(a []string, i int) ?string {
	if i == 1 {
		return unsafe { a[0] }
	}
	s := 'f\${i}'
	return s
}

fn late_unsafe_direct_opt_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := late_unsafe_direct_opt(a, i) or { 'none' }
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_unsafe_replaced(a []string, i int) string {
	mut x := 'k\${i}'
	if i == 1 {
		x = unsafe { a[0] }
	}
	return x
}

fn late_unsafe_replaced_call(i int) int {
	a := ['q\${i}', 'w\${i}']
	s := late_unsafe_replaced(a, i)
	assert s.len > 0
	assert a[0] == 'q\${i}' && a[1] == 'w\${i}'
	return s.len
}

fn late_unsafe_list(a [][]string, i int) []string {
	mut x := ['k\${i}']
	if i == 1 {
		x = unsafe { a[0] }
	}
	return x
}

fn late_unsafe_list_call(i int) int {
	a := [['q\${i}'], ['w\${i}']]
	s := late_unsafe_list(a, i)
	assert s.len > 0
	assert a[0][0] == 'q\${i}' && a[1][0] == 'w\${i}'
	return s.len
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_settled_return_summaries() {
	root := os.join_path(os.vtmp_dir(), 'autofree_settled_return_summaries_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_settled_return_summaries_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['pair', 'chained', 'list', 'released', 'helper'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
		r := region(out.output, 'kept')
		allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
			|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
		assert r.count('free ptr:') <= allocs, '${jobs} kept: ${out.output}'
	}
}

// sanitizer_works reports whether programs can be built and run here with the address
// sanitizer of clang.
fn sanitizer_works(root string) bool {
	clang := os.find_abs_path_of_executable('clang') or { return false }
	source := os.join_path(root, 'probe.c')
	exe := os.join_path(root, 'probe.exe')
	os.write_file(source, 'int main(void) { return 0; }\n') or { return false }
	return os.exec([clang, '-fsanitize=address', '-o', exe, source]).exit_code == 0
		&& os.exec([exe]).exit_code == 0
}

fn test_autofree_mixed_returns_do_not_free_borrowed_elements() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mixed_returns_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mixed_returns_source) or { panic(err) }
	mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree', '-gc',
		'none']
	if sanitizer_works(root) {
		args << ['-cc', 'clang', '-cflags', '-fsanitize=address']
	} else {
		eprintln('skipping the address sanitizer build')
	}
	os.setenv('ASAN_OPTIONS', 'detect_leaks=0', true)
	exe := os.join_path(root, 'main.exe')
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		mut build := args.clone()
		build << ['-o', exe, source]
		compiled := os.exec(build)
		assert compiled.exit_code == 0, '${jobs}: ${compiled.output}'
		out := os.exec([exe])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${jobs}: ${out.output}'
	}
}
