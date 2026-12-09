fn test_generics_with_recursive_generics_fn() {
	mut arr := [5, 9, -1, 5, 7, 3, 0, 8, 2, 3, 6]
	assert !is_sorted[int](arr)
	quick_sort[int](mut arr, 0, arr.len - 1)
	assert is_sorted[int](arr)
	assert arr == [-1, 0, 2, 3, 3, 5, 5, 6, 7, 8, 9]
}

fn quick_sort[T](mut arr []T, l int, r int) {
	if l >= r {
		return
	}
	mut sep := l // what is sep: [...all_value<arr[sep]...sep...all_value>=arr[sep]...]
	for i in l + 1 .. r + 1 {
		if arr[i] < arr[l] {
			sep++
			arr[i], arr[sep] = arr[sep], arr[i]
		}
	}
	arr[l], arr[sep] = arr[sep], arr[l]
	quick_sort[T](mut arr, l, sep - 1)
	quick_sort[T](mut arr, sep + 1, r)
}

fn is_sorted[T](arr []T) bool {
	for i in 0 .. arr.len - 1 {
		if arr[i] > arr[i + 1] {
			return false
		}
	}
	return true
}
