module arrays

struct HodgepodgeItem {
	key int
	idx int
}

fn hodgepodge_int_less(a int, b int) bool {
	return a < b
}

fn hodgepodge_item_less(a HodgepodgeItem, b HodgepodgeItem) bool {
	return a.key < b.key
}

fn hodgepodge_random_ints(n int, modulus int, seed u64) []int {
	mut state := seed
	mut arr := []int{cap: n}
	for _ in 0 .. n {
		state = state * 6364136223846793005 + 1442695040888963407
		arr << int((state >> 33) % u64(modulus)) - modulus / 2
	}
	return arr
}

fn hodgepodge_random_items(n int, modulus int, seed u64) []HodgepodgeItem {
	mut state := seed
	mut arr := []HodgepodgeItem{cap: n}
	for i in 0 .. n {
		state = state * 6364136223846793005 + 1442695040888963407
		arr << HodgepodgeItem{int((state >> 33) % u64(modulus)) - modulus / 2, i}
	}
	return arr
}

fn hodgepodge_verify_ints(mut arr []int) {
	mut expected := arr.clone()
	stable_sort(mut expected, hodgepodge_int_less)
	hodgepodge_sort(mut arr, hodgepodge_int_less)
	assert arr == expected
	assert is_sorted(arr)
}

fn hodgepodge_verify_items(mut arr []HodgepodgeItem) {
	mut expected := arr.clone()
	stable_sort(mut expected, hodgepodge_item_less)
	hodgepodge_sort(mut arr, hodgepodge_item_less)
	assert arr == expected
}

fn test_hodgepodge_sort_edge_cases() {
	mut empty := []int{}
	hodgepodge_sort(mut empty, hodgepodge_int_less)
	assert empty.len == 0

	mut single := [42]
	hodgepodge_sort(mut single, hodgepodge_int_less)
	assert single == [42]

	mut two := [2, 1]
	hodgepodge_sort(mut two, hodgepodge_int_less)
	assert two == [1, 2]

	mut two_equal := [5, 5]
	hodgepodge_sort(mut two_equal, hodgepodge_int_less)
	assert two_equal == [5, 5]

	mut sorted := []int{cap: 200}
	for i in 0 .. 200 {
		sorted << i
	}
	hodgepodge_verify_ints(mut sorted)

	mut reverse := []int{cap: 200}
	for i in 0 .. 200 {
		reverse << 200 - i
	}
	hodgepodge_verify_ints(mut reverse)

	mut all_equal := []int{len: 200, init: 7}
	hodgepodge_verify_ints(mut all_equal)
}

fn test_hodgepodge_sort_ints_all_sizes() {
	mut seed := u64(0x9e3779b97f4a7c15)
	for n in 0 .. 1001 {
		// Many duplicate keys.
		mut dup := hodgepodge_random_ints(n, 5, seed)
		hodgepodge_verify_ints(mut dup)
		seed = seed * 6364136223846793005 + 1442695040888963407
		// Wide key range.
		mut wide := hodgepodge_random_ints(n, n + 3, seed)
		hodgepodge_verify_ints(mut wide)
		seed = seed * 6364136223846793005 + 1442695040888963407

		// Already sorted and reverse sorted.
		mut ascending := []int{cap: n}
		mut descending := []int{cap: n}
		for i in 0 .. n {
			ascending << i
			descending << n - i
		}
		hodgepodge_verify_ints(mut ascending)
		hodgepodge_verify_ints(mut descending)

		// All equal.
		mut equal := []int{len: n, init: -3}
		hodgepodge_verify_ints(mut equal)

		// Sawtooth: many descending runs.
		mut saw := []int{cap: n}
		for i in 0 .. n {
			saw << 7 - i % 7
		}
		hodgepodge_verify_ints(mut saw)
	}
}

fn test_hodgepodge_sort_stability_structs() {
	mut seed := u64(0xdeadbeefcafebabe)
	for n in 0 .. 1001 {
		// Duplicate keys tagged with their original index: equality with the
		// stable_sort result verifies that equal keys keep their input order.
		mut few_keys := hodgepodge_random_items(n, 7, seed)
		hodgepodge_verify_items(mut few_keys)
		seed = seed * 6364136223846793005 + 1442695040888963407
		mut many_keys := hodgepodge_random_items(n, n + 1, seed)
		hodgepodge_verify_items(mut many_keys)
		seed = seed * 6364136223846793005 + 1442695040888963407
	}
}

fn test_hodgepodge_sort_by() {
	key_fn := fn (a HodgepodgeItem) i64 {
		return i64(a.key)
	}
	mut seed := u64(0x123456789abcdef0)
	for n in 0 .. 501 {
		items := hodgepodge_random_items(n, 9, seed)
		seed = seed * 6364136223846793005 + 1442695040888963407
		mut got := items.clone()
		mut expected := items.clone()
		stable_sort(mut expected, hodgepodge_item_less)
		hodgepodge_sort_by(mut got, key_fn)
		assert got == expected
	}
}

fn test_hodgepodge_sort_strings() {
	less := fn (a string, b string) bool {
		return a.len < b.len
	}
	mut words := ['apple', 'pear', 'plum', 'fig', 'kiwi', 'a', 'peach', 'no']
	mut expected := words.clone()
	stable_sort(mut expected, less)
	hodgepodge_sort(mut words, less)
	assert words == expected
}

fn test_hodgepodge_rotate() {
	for total in 1 .. 40 {
		for b in 0 .. total + 1 {
			mut arr := []int{cap: total}
			for i in 0 .. total {
				arr << i
			}
			mut expected := []int{cap: total}
			for i in b .. total {
				expected << arr[i]
			}
			for i in 0 .. b {
				expected << arr[i]
			}
			hodgepodge_rotate(mut arr, 0, b, total)
			assert arr == expected
		}
	}
}
