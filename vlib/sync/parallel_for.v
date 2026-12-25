module sync

$if !js && !wasm {
	import runtime

	// ParallelForParams configures parallel_for.
	@[params]
	pub struct ParallelForParams {
	pub:
		// workers is the maximum number of threads that process chunks of the range.
		// A value of 0 or less uses runtime.nr_jobs(), which honours VJOBS and
		// otherwise uses the number of logical CPUs.
		workers int
	}

	// parallel_for calls f once for every index in [start, end).
	//
	// The range is split into min(workers, end - start) contiguous chunks whose
	// sizes differ by at most one index. The split is static and deterministic:
	// chunk boundaries depend only on the range and the worker count. Chunks are
	// computed arithmetically, so no work item is allocated per index or chunk.
	// The calling thread runs the first chunk and each spawned thread runs one of
	// the remaining chunks.
	//
	// f may run concurrently for different indices, so it must only write data that is
	// private to an index, or synchronise the accesses itself. With one worker (and for
	// an empty or reversed range) it behaves exactly like a sequential loop: f runs on
	// the calling thread, in increasing index order, zero times when the range is empty.
	//
	// workers defaults to runtime.nr_jobs() when it is 0 or less, and is clamped to the
	// number of indices, so every worker gets at least one index.
	//
	// Example:
	//
	// mut squares := []i64{len: 10}
	// mut squares_ref := &squares
	// sync.parallel_for(0, 10, fn [mut squares_ref] (i int) {
	// 	unsafe {
	// 		squares_ref[i] = i64(i) * i64(i)
	// 	}
	// }, workers: 4)
	pub fn parallel_for(start int, end int, f fn (i int), params ParallelForParams) {
		items := end - start
		if items <= 0 {
			return
		}
		if f == nil {
			panic('sync: parallel_for requires a callback')
		}
		workers := if params.workers > 0 { params.workers } else { runtime.nr_jobs() }
		if workers <= 1 || items == 1 {
			for i in start .. end {
				f(i)
			}
			return
		}
		nworkers := if workers < items { workers } else { items }
		base := items / nworkers
		extra := items % nworkers
		mut wg := new_waitgroup()
		wg.add(nworkers - 1)
		for w := 1; w < nworkers; w++ {
			lo := start + w * base + if w < extra { w } else { extra }
			hi := lo + base + if w < extra { 1 } else { 0 }
			spawn fn [f, lo, hi, mut wg] () {
				for i in lo .. hi {
					f(i)
				}
				wg.done()
			}()
		}
		first_hi := start + base + if extra > 0 { 1 } else { 0 }
		for i in start .. first_hi {
			f(i)
		}
		wg.wait()
	}
}
