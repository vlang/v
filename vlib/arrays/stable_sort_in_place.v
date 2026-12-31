module arrays

const in_place_insertion_threshold = 32

// stable_sort_in_place sorts `arr` in place without allocating memory. The order of
// equivalent elements is preserved. It sorts small runs with insertion sort and
// merges larger runs with binary searches and rotations.
// `less(a, b)` must return true when `a` should come before `b`, and must define a
// strict weak ordering. It must not modify the array being sorted.
// The worst case takes O(n log n) comparisons, O(n log^2 n) element moves and
// O(log n) stack space. `stable_sort` and `timsort` move fewer elements and are faster
// on large arrays, but allocate O(n) temporary elements.
pub fn stable_sort_in_place[T](mut arr []T, less fn (a T, b T) bool) {
	if arr.len < 2 {
		return
	}
	in_place_sort_range[T](mut arr, 0, arr.len, less)
}

fn in_place_insertion_sort[T](mut arr []T, lo int, hi int, less fn (a T, b T) bool) {
	for i in lo + 1 .. hi {
		elem := arr[i]
		mut j := i - 1
		for j >= lo && less(elem, arr[j]) {
			arr[j + 1] = arr[j]
			j--
		}
		arr[j + 1] = elem
	}
}

fn in_place_sort_range[T](mut arr []T, lo int, hi int, less fn (a T, b T) bool) {
	if hi - lo <= in_place_insertion_threshold {
		in_place_insertion_sort[T](mut arr, lo, hi, less)
		return
	}
	mid := lo + (hi - lo) / 2
	in_place_sort_range[T](mut arr, lo, mid, less)
	in_place_sort_range[T](mut arr, mid, hi, less)
	in_place_merge[T](mut arr, lo, mid, hi, less)
}

// in_place_merge stably merges the sorted runs arr[lo..mid) and
// arr[mid..hi) using only binary search and rotations.
fn in_place_merge[T](mut arr []T, lo int, mid int, hi int, less fn (a T, b T) bool) {
	size := hi - lo
	if size <= in_place_insertion_threshold {
		in_place_insertion_sort[T](mut arr, lo, hi, less)
		return
	}
	if mid <= lo || mid >= hi {
		return
	}
	if !less(arr[mid], arr[mid - 1]) {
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
			if less(arr[t], x) {
				a = t + 1
			} else {
				b = t
			}
		}
		s := a
		// Move arr[mid..s) (all < x) before arr[p..mid) (all >= x).
		in_place_rotate[T](mut arr, p, mid, s)
		k := p + (s - mid)
		in_place_merge[T](mut arr, lo, p, k, less)
		in_place_merge[T](mut arr, k, s, hi, less)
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
			if less(x, arr[t]) {
				b = t
			} else {
				a = t + 1
			}
		}
		s := a
		// Move arr[mid..p) (all <= x) before arr[s..mid) (all > x).
		in_place_rotate[T](mut arr, s, mid, p)
		k := s + (p - mid)
		in_place_merge[T](mut arr, lo, s, k, less)
		in_place_merge[T](mut arr, k, p, hi, less)
	}
}

// in_place_rotate turns arr[a..b) + arr[b..c) into arr[b..c) + arr[a..b)
// using the gcd juggling algorithm: each element is moved once, O(1) space.
fn in_place_rotate[T](mut arr []T, a int, b int, c int) {
	n1 := b - a
	n2 := c - b
	if n1 <= 0 || n2 <= 0 {
		return
	}
	total := n1 + n2
	cycles := in_place_gcd(n1, n2)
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

fn in_place_gcd(a int, b int) int {
	mut x := a
	mut y := b
	for y != 0 {
		t := x % y
		x = y
		y = t
	}
	return x
}
