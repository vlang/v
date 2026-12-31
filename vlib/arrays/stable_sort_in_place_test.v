module arrays

struct InPlaceItem {
	key int
	idx int
}

fn in_place_int_less(a int, b int) bool {
	return a < b
}

fn in_place_item_less(a InPlaceItem, b InPlaceItem) bool {
	return a.key < b.key
}

fn in_place_random_ints(n int, modulus int, seed u64) []int {
	mut state := seed
	mut arr := []int{cap: n}
	for _ in 0 .. n {
		state = state * 6364136223846793005 + 1442695040888963407
		arr << int((state >> 33) % u64(modulus)) - modulus / 2
	}
	return arr
}

fn in_place_random_items(n int, modulus int, seed u64) []InPlaceItem {
	mut state := seed
	mut arr := []InPlaceItem{cap: n}
	for i in 0 .. n {
		state = state * 6364136223846793005 + 1442695040888963407
		arr << InPlaceItem{int((state >> 33) % u64(modulus)) - modulus / 2, i}
	}
	return arr
}

fn in_place_verify_ints(mut arr []int) {
	mut expected := arr.clone()
	stable_sort(mut expected, in_place_int_less)
	stable_sort_in_place(mut arr, in_place_int_less)
	assert arr == expected
	assert is_sorted(arr)
}

fn in_place_verify_items(mut arr []InPlaceItem) {
	mut expected := arr.clone()
	stable_sort(mut expected, in_place_item_less)
	stable_sort_in_place(mut arr, in_place_item_less)
	assert arr == expected
}

fn test_stable_sort_in_place_edge_cases() {
	mut empty := []int{}
	stable_sort_in_place(mut empty, in_place_int_less)
	assert empty.len == 0

	mut single := [42]
	stable_sort_in_place(mut single, in_place_int_less)
	assert single == [42]

	mut two := [2, 1]
	stable_sort_in_place(mut two, in_place_int_less)
	assert two == [1, 2]

	mut two_equal := [5, 5]
	stable_sort_in_place(mut two_equal, in_place_int_less)
	assert two_equal == [5, 5]

	mut sorted := []int{cap: 200}
	for i in 0 .. 200 {
		sorted << i
	}
	in_place_verify_ints(mut sorted)

	mut reverse := []int{cap: 200}
	for i in 0 .. 200 {
		reverse << 200 - i
	}
	in_place_verify_ints(mut reverse)

	mut all_equal := []int{len: 200, init: 7}
	in_place_verify_ints(mut all_equal)
}

fn test_stable_sort_in_place_ints_all_sizes() {
	mut seed := u64(0x9e3779b97f4a7c15)
	for n in 0 .. 1001 {
		// Many duplicate keys.
		mut dup := in_place_random_ints(n, 5, seed)
		in_place_verify_ints(mut dup)
		seed = seed * 6364136223846793005 + 1442695040888963407
		// Wide key range.
		mut wide := in_place_random_ints(n, n + 3, seed)
		in_place_verify_ints(mut wide)
		seed = seed * 6364136223846793005 + 1442695040888963407

		// Already sorted and reverse sorted.
		mut ascending := []int{cap: n}
		mut descending := []int{cap: n}
		for i in 0 .. n {
			ascending << i
			descending << n - i
		}
		in_place_verify_ints(mut ascending)
		in_place_verify_ints(mut descending)

		// All equal.
		mut equal := []int{len: n, init: -3}
		in_place_verify_ints(mut equal)

		// Sawtooth: many descending runs.
		mut saw := []int{cap: n}
		for i in 0 .. n {
			saw << 7 - i % 7
		}
		in_place_verify_ints(mut saw)
	}
}

fn test_stable_sort_in_place_stability_structs() {
	mut seed := u64(0xdeadbeefcafebabe)
	for n in 0 .. 1001 {
		// Duplicate keys tagged with their original index: equality with the
		// stable_sort result verifies that equal keys keep their input order.
		mut few_keys := in_place_random_items(n, 7, seed)
		in_place_verify_items(mut few_keys)
		seed = seed * 6364136223846793005 + 1442695040888963407
		mut many_keys := in_place_random_items(n, n + 1, seed)
		in_place_verify_items(mut many_keys)
		seed = seed * 6364136223846793005 + 1442695040888963407
	}
}

fn test_stable_sort_in_place_strings() {
	less := fn (a string, b string) bool {
		return a.len < b.len
	}
	mut words := ['apple', 'pear', 'plum', 'fig', 'kiwi', 'a', 'peach', 'no']
	mut expected := words.clone()
	stable_sort(mut expected, less)
	stable_sort_in_place(mut words, less)
	assert words == expected
}

fn test_in_place_rotate() {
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
			in_place_rotate(mut arr, 0, b, total)
			assert arr == expected
		}
	}
}
