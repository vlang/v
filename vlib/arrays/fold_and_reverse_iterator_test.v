module arrays

type MyInt = int

interface FoldCyclable {
	id() int
}

struct FoldWheel {
	v int
}

fn (w FoldWheel) id() int {
	return w.v
}

fn test_main() {
	assert fold[int, []int]([1, 2, 3, 4], []int{}, fn (r []int, t int) []int {
		return merge(r, [t])
	}) == [1, 2, 3, 4]
	assert fold[string, []string](['a', 'b', 'c', 'd'], []string{}, fn (r []string, t string) []string {
		return merge(r, [t])
	}) == ['a', 'b', 'c', 'd']
	assert fold[bool, []bool]([true, false], []bool{}, fn (r []bool, t bool) []bool {
		return merge(r, [t])
	}) == [false, true]
	assert fold[MyInt, []MyInt]([MyInt(0), 1], []MyInt{}, fn (r []MyInt, t MyInt) []MyInt {
		return merge(r, [t])
	}) == [MyInt(0), 1]
	assert fold([1, 2, 3, 4], [5, 6, 7], fn (r []int, t int) []int {
		return r.map(it * t)
	}) == [120, 144, 168]
}

fn test_fold_with_interface_accumulator() {
	items := [FoldWheel{1}, FoldWheel{2}]
	result := fold[FoldWheel, FoldCyclable](items, FoldCyclable(FoldWheel{}), fn (_ FoldCyclable, elem FoldWheel) FoldCyclable {
		return elem
	})
	assert result.id() == 2
}

struct Compound {
mut:
	s string
	i int
	u u64
	m map[string]i16
}

fn check[T](original []T) {
	mut result := []T{cap: original.len}
	for x in reverse_iterator(original) {
		result << x
	}
	assert result.len == original.len
	assert result.first() == original.last()
	assert result.reverse() == original
	eprintln('> original: ${original}')
	eprintln('>   result: ${result}')
}

fn test_reverse_iterator_basic() {
	check(['abc', 'def', 'ghi', 'jkl'])
	check([10, 20, 30, 40])
	check([
		Compound{'abc', 123, 444, {
			'aa': i16(12)
			'bb': 31
		}},
		Compound{'def', 456, 555, {
			'bb': i16(22)
			'cc': 32
		}},
		Compound{'xyz', 789, 666, {
			'cc': i16(32)
			'dd': 33
		}},
	])
}

fn test_reverse_iterator_with_mut() {
	mut original := [10, 20]
	mut before := []int{cap: original.len}
	mut after := []int{cap: original.len}
	for mut x in reverse_iterator(original) {
		before << *x
		(*x)++
		after << *x
	}
	assert before == [20, 10]
	assert after == [21, 11]
	assert original == [11, 21]
}

fn test_reverse_iterator_with_mut_compound() {
	mut original := [Compound{
		s: 'abc'
		i: 123
	}, Compound{
		s: 'xyz'
		i: 987
	}]
	mut before := []Compound{cap: original.len}
	mut after := []Compound{cap: original.len}
	for mut x in reverse_iterator(original) {
		before << *x
		x.i++
		x.s += ' tail'
		x.u = 99
		x.m['modified'] = 1
		after << *x
	}
	assert after[0] == Compound{
		s: 'xyz tail'
		i: 988
		u: 99
		m: {
			'modified': i16(1)
		}
	}
	// Appending copies scalar fields while retaining shared map storage.
	assert before[0] == Compound{
		s: 'xyz'
		i: 987
		u: 0
		m: {
			'modified': i16(1)
		}
	}
	assert after.reverse() == original
}
