module async

import context
import sync

// MapResult pairs one par_map result with the item index it belongs to.
//
// par_map uses it to restore item order even though workers finish out of
// order.
struct MapResult[U] {
	index int
	value U
	err   IError = none
}

// par_map applies f to every item with bounded parallelism and returns the
// results in the original item order.
//
// At most workers calls run at the same time. Every call receives a context
// derived from background; the context is canceled when another call fails so
// cooperative calls can stop early. par_map waits for every worker to return
// before returning the first observed error or the ordered results.
//
// workers must be positive and f must not be nil. An empty item list succeeds
// with an empty result.
pub fn par_map[T, U](items []T, workers int, f fn (mut context.Context, T) !U) ![]U {
	return par_map_with_context[T, U](context.background(), items, workers, f)
}

// par_map_with_context applies f under a context derived from parent.
//
// It behaves like par_map(). When parent is already canceled, it returns the
// parent context error without starting any worker.
pub fn par_map_with_context[T, U](parent context.Context, items []T, workers int, f fn (mut context.Context, T) !U) ![]U {
	if workers <= 0 {
		return error(err_workers_invalid)
	}
	if f == nil {
		return error(err_nil_job)
	}
	if items.len == 0 {
		return []U{}
	}
	ctx, cancel := new_cancel_context(parent)
	mut map_ctx := context.Context(ctx)
	defer {
		cancel()
	}
	initial_err := map_ctx.err()
	if initial_err !is none {
		return initial_err
	}
	worker_count := if workers < items.len { workers } else { items.len }
	// Every index is queued up front, so workers only ever block on the
	// bounded worker count, never on the producer.
	jobs := chan int{cap: items.len}
	for index in 0 .. items.len {
		jobs <- index
	}
	jobs.close()
	results := chan MapResult[U]{cap: items.len}
	mut wg := sync.new_waitgroup()
	wg.add(worker_count)
	for _ in 0 .. worker_count {
		spawn fn [T, U](job_ctx context.Context, items []T, jobs chan int, results chan MapResult[U], wg &sync.WaitGroup, f fn (mut context.Context, T) !U) {
			defer {
				wg.done()
			}
			for {
				index := <-jobs or { break }
				// Each call gets its own mutable interface value; the
				// underlying context is shared.
				mut worker_ctx := job_ctx
				canceled := worker_ctx.err()
				if canceled !is none {
					// The parent may have canceled the context independently.
					// Wake the collector even when no call has failed.
					results <- MapResult[U]{
						index: index
						err:   canceled
					}
					break
				}
				value := f(mut worker_ctx, items[index]) or {
					results <- MapResult[U]{
						index: index
						err:   err
					}
					break
				}
				results <- MapResult[U]{
					index: index
					value: value
				}
			}
		}(map_ctx, items, jobs, results, wg, f)
	}
	mut values := []U{len: items.len}
	for _ in 0 .. items.len {
		result := <-results
		if result.err !is none {
			cancel()
			wg.wait()
			return result.err
		}
		values[result.index] = result.value
	}
	wg.wait()
	return values
}

// chunk_boundary divides the complete width before multiplying, so a large
// array cannot overflow an int when multiplied by the chunk index.
fn chunk_boundary(length int, chunks int, index int) int {
	return (length / chunks) * index + int(i64(length % chunks) * i64(index) / i64(chunks))
}

// par_for_chunks_mut visits non-overlapping mutable chunks of items concurrently.
//
// items is split into at most workers chunks whose lengths differ by at most
// one. Every element belongs to exactly one chunk. f receives the chunk and its
// start offset in items, and chunks share the backing array, so mutations are
// visible in items once par_for_chunks_mut returns.
//
// If a chunk visit fails, the remaining chunks still complete and the first
// observed error is returned after every worker has joined. workers must be
// positive and f must not be nil.
pub fn par_for_chunks_mut[T](mut items []T, workers int, f fn (mut []T, int) !) ! {
	if workers <= 0 {
		return error(err_workers_invalid)
	}
	if f == nil {
		return error(err_nil_job)
	}
	if items.len == 0 {
		return
	}
	chunk_count := if workers < items.len { workers } else { items.len }
	mut wg := sync.new_waitgroup()
	// One slot per chunk so a failing worker never blocks on its error.
	err_ch := chan IError{cap: chunk_count}
	for chunk_index in 0 .. chunk_count {
		start := chunk_boundary(items.len, chunk_count, chunk_index)
		end := chunk_boundary(items.len, chunk_count, chunk_index + 1)
		wg.add(1)
		spawn fn [mut items, wg, err_ch, start, end, f] [T]() {
			defer {
				wg.done()
			}
			// A captured mut slice is a reference in generated code, so make
			// a local header copy before taking the unsafe chunk view.
			mut local := items
			mut chunk := unsafe { local[start..end] }
			f(mut chunk, start) or { err_ch <- err }
		}()
	}
	wg.wait()
	if err_ch.len > 0 {
		err := <-err_ch
		return err
	}
}
