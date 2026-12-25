module builtin

// bare_qsort_d_freestanding.c.v: the sort behind the exported `qsort` of the
// macOS, BSD and Solaris `*_bare` runtimes. linux_bare and wasm_bare have their own.
$if freestanding && !v_bare_libc ?&& (macos || freebsd || netbsd || dragonfly || solaris || openbsd) {
	// BareQsortCompare is the C comparator type. It returns a 32-bit C `int`: read
	// through `FnSortCB`, whose V `int` is 64 bits wide, -1 would be 4294967295.
	type BareQsortCompare = fn (const_a voidptr, const_b voidptr) i32

	// bare_qsort_swap exchanges two elements of `size` raw bytes.
	fn bare_qsort_swap(first &u8, second &u8, size int) {
		// Elements are raw caller storage of a size known only at run time.
		unsafe {
			for i in 0 .. size {
				temporary := first[i]
				first[i] = second[i]
				second[i] = temporary
			}
		}
	}

	// bare_qsort_sift restores the max-heap property of the subtree rooted at
	// `root`. `last` is the index of the heap's last element (inclusive).
	fn bare_qsort_sift(base &u8, root int, last int, size int, compare BareQsortCompare) {
		mut current := root
		for {
			mut child := 2 * current + 1
			if child > last {
				return
			}
			// Every index is at most `last`, so the pointers stay inside the array.
			unsafe {
				if child < last && compare(base + child * size, base + (child + 1) * size) < 0 {
					child++
				}
				if compare(base + current * size, base + child * size) >= 0 {
					return
				}
				bare_qsort_swap(base + current * size, base + child * size, size)
			}
			current = child
		}
	}

	// bare_qsort implements C `qsort` as an iterative heapsort, which needs
	// constant stack space and no allocation. Like `qsort`, it is not stable.
	fn bare_qsort(base voidptr, nmemb uint, size uint, sort_cb C.qsort_callback_func) {
		if nmemb < 2 || size == 0 {
			return
		}
		// Reinterpret the opaque C callback and the untyped element storage.
		compare := unsafe { BareQsortCompare(sort_cb) }
		bytes := unsafe { &u8(base) }
		count := int(nmemb)
		item := int(size)
		for root := count / 2 - 1; root >= 0; root-- {
			bare_qsort_sift(bytes, root, count - 1, item, compare)
		}
		for last := count - 1; last > 0; last-- {
			bare_qsort_swap(bytes, unsafe { bytes + last * item }, item)
			bare_qsort_sift(bytes, 0, last - 1, item, compare)
		}
	}
}
