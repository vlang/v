
The `sync.pool` module provides a convenient way to run identical tasks over
an array of items *in parallel*, without worrying about thread synchronization,
waitgroups, mutexes etc.., you just need to supply a callback function, that
will be called once per each item in your input array.

After all the work is done in parallel by the worker threads in the pool,
pool.work_on_items will return. You can then call pool.get_results[Result]()
to retrieve a list of all the results, that the worker callbacks returned
for each input item. Example:

```v
import sync.pool

pub struct SResult {
	s string
}

fn sprocess(mut pp pool.PoolProcessor, idx int, wid int) &SResult {
	item := pp.get_item[string](idx)
	println('idx: ${idx}, wid: ${wid}, item: ' + item)
	return &SResult{item.reverse()}
}

fn main() {
	mut pp := pool.new_pool_processor(callback: sprocess)
	pp.work_on_items(['1abc', '2abc', '3abc', '4abc', '5abc', '6abc', '7abc'])
	// optionally, you can iterate over the results too:
	for x in pp.get_results[SResult]() {
		println('result: ${x.s}')
	}
}
```

See https://github.com/vlang/v/blob/master/vlib/sync/pool/pool_test.v for a
more detailed usage example.

Each worker ID has a thread context slot, even when there are fewer items than workers.
Both batch methods join all spawned workers before returning.

## Scope ownership

With `-ownership` (also with `-autofree`), use `owner := pool.new_owned_pool_processor(config)`
and `mut pp := owner.get()`. The original `new_pool_processor` returns an unmanaged pointer
under `-gc none`.

Keep the owner alive until all work has returned and all users of the borrowed processor have
finished. Do not copy the processor or release it from a callback. At scope exit, or on an
explicit `owner.drop()`, the owner releases the pointer arrays and processor.
A new batch replaces the previous batch's pointer arrays.

The caller manages the items, callback results and shared and thread contexts. Keep them alive
while any pointers to them are in use.
