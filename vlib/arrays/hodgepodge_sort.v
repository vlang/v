module arrays

const hodgepodge_insertion_threshold = 32

// hodgepodge_sort sorts `arr` in place with a stable, allocation-free sort.
// Small runs are sorted with insertion sort; larger runs are merged with a
// symmetric in-place merge that uses binary search and juggling rotations,
// so no temporary buffer is allocated and equal elements keep their order.
//
// `less(a, b)` must return true when `a` should come before `b` and define a
// strict weak ordering. It must not modify the array being sorted.
// Worst-case time is O(n log n) comparisons and element moves; O(1) space.
pub fn hodgepodge_sort[T](mut arr []T, less fn (a T, b T) bool) {
	if arr.len < 2 {
		return
	}
	hodgepodge_sort_range(mut arr, 0, arr.len, hodgepodge_compare[T], less)
}

// hodgepodge_sort_by sorts `arr` in place by the `i64` key returned by `key`,
// preserving the input order of elements with equal keys. It uses the same
// allocation-free, stable algorithm as `hodgepodge_sort`.
pub fn hodgepodge_sort_by[T](mut arr []T, key fn (a T) i64) {
	if arr.len < 2 {
		return
	}
	hodgepodge_sort_range(mut arr, 0, arr.len, hodgepodge_compare_key[T], key)
}

fn hodgepodge_compare[T](a T, b T, less fn (a T, b T) bool) bool {
	return less(a, b)
}

fn hodgepodge_compare_key[T](a T, b T, key fn (a T) i64) bool {
	return key(a) < key(b)
}

fn hodgepodge_insertion_sort[T, C](mut arr []T, lo int, hi int, cmp fn (a T, b T, ctx C) bool, ctx C) {
	for i in lo + 1 .. hi {
		elem := arr[i]
		mut j := i - 1
		for j >= lo && cmp(elem, arr[j], ctx) {
			arr[j + 1] = arr[j]
			j--
		}
		arr[j + 1] = elem
	}
}

fn hodgepodge_sort_range[T, C](mut arr []T, lo int, hi int, cmp fn (a T, b T, ctx C) bool, ctx C) {
	if hi - lo <= hodgepodge_insertion_threshold {
		hodgepodge_insertion_sort[T, C](mut arr, lo, hi, cmp, ctx)
		return
	}
	mid := lo + (hi - lo) / 2
	hodgepodge_sort_range[T, C](mut arr, lo, mid, cmp, ctx)
	hodgepodge_sort_range[T, C](mut arr, mid, hi, cmp, ctx)
	hodgepodge_symmerge[T, C](mut arr, lo, mid, hi, cmp, ctx)
}

// hodgepodge_symmerge stably merges the sorted runs arr[lo..mid) and
// arr[mid..hi) using only binary search and rotations.
fn hodgepodge_symmerge[T, C](mut arr []T, lo int, mid int, hi int, cmp fn (a T, b T, ctx C) bool, ctx C) {
	size := hi - lo
	if size <= hodgepodge_insertion_threshold {
		hodgepodge_insertion_sort[T, C](mut arr, lo, hi, cmp, ctx)
		return
	}
	if mid <= lo || mid >= hi {
		return
	}
	if !cmp(arr[mid], arr[mid - 1], ctx) {
		return
	}
	n1 := mid - lo
	n2 := hi - mid
	if n1 >= n2 {
		// Split the larger left run in half and pivot on x = arr[p - 1],
		// the last element of its first half (arr[lo..p) <= x <= arr[p..mid)).
		p := lo + (n1 + 1) / 2
		x := arr[p - 1]
		// Lower bound of x in the right run: arr[mid..s) < x <= arr[s..hi).
		mut a := mid
		mut b := hi
		for a < b {
			t := a + (b - a) / 2
			if cmp(arr[t], x, ctx) {
				a = t + 1
			} else {
				b = t
			}
		}
		s := a
		// Move arr[mid..s) (all < x) before arr[p..mid) (all >= x).
		hodgepodge_rotate[T](mut arr, p, mid, s)
		k := p + (s - mid)
		hodgepodge_symmerge[T, C](mut arr, lo, p, k, cmp, ctx)
		hodgepodge_symmerge[T, C](mut arr, k, s, hi, cmp, ctx)
	} else {
		// Split the larger right run in half and pivot on x = arr[p - 1],
		// the last element of its first half (arr[mid..p) <= x <= arr[p..hi)).
		p := mid + (n2 + 1) / 2
		x := arr[p - 1]
		// Upper bound of x in the left run: arr[lo..s) <= x < arr[s..mid).
		mut a := lo
		mut b := mid
		for a < b {
			t := a + (b - a) / 2
			if cmp(x, arr[t], ctx) {
				b = t
			} else {
				a = t + 1
			}
		}
		s := a
		// Move arr[mid..p) (all <= x) before arr[s..mid) (all > x).
		hodgepodge_rotate[T](mut arr, s, mid, p)
		k := s + (p - mid)
		hodgepodge_symmerge[T, C](mut arr, lo, s, k, cmp, ctx)
		hodgepodge_symmerge[T, C](mut arr, k, p, hi, cmp, ctx)
	}
}

// hodgepodge_rotate turns arr[a..b) + arr[b..c) into arr[b..c) + arr[a..b)
// using the gcd juggling algorithm: each element is moved once, O(1) space.
fn hodgepodge_rotate[T](mut arr []T, a int, b int, c int) {
	n1 := b - a
	n2 := c - b
	if n1 <= 0 || n2 <= 0 {
		return
	}
	total := n1 + n2
	cycles := hodgepodge_gcd(n1, n2)
	for i in 0 .. cycles {
		tmp := arr[a + i]
		mut j := i
		for {
			mut k := j + n1
			if k >= total {
				k -= total
			}
			if k == i {
				break
			}
			arr[a + j] = arr[a + k]
			j = k
		}
		arr[a + j] = tmp
	}
}

fn hodgepodge_gcd(a int, b int) int {
	mut x := a
	mut y := b
	for y != 0 {
		t := x % y
		x = y
		y = t
	}
	return x
}
