## Description

`sync.arc` provides atomically reference-counted shared ownership. The module requires V's
ownership mode: compile with `v -ownership`. Without it, `import sync.arc` fails to compile.

## Arc

`arc.new(value)` moves a value into an `Arc[T]` with a strong count of 1. `clone()` returns
another owner of the same allocation without cloning the value, `drop()` releases an owner and
destroys the value when the last owner is dropped, `strong_count()` reports the current count,
`get()` returns a borrow of the shared value that cannot outlive the `Arc`, and
`arc.ptr_eq(&a, &b)` checks whether two handles share the same allocation. Handles are released
at scope exit.

## Weak

`downgrade()` creates a `Weak[T]` that refers to the allocation without keeping the value alive.
`upgrade()` returns a new `Arc` while some strong owner remains, and `none` afterwards. It never
revives a value whose last strong owner is dropping it on another thread.

```v okfmt
import sync.arc

struct Config {
	name string
}

fn main() {
	config := arc.new(Config{ name: 'prod' })
	other := config.clone() // another owner, Config is not cloned
	println(other.strong_count()) // 2
	weak := config.downgrade()
	if strong := weak.upgrade() {
		println(strong.get().name) // prod
	}
}
```

## Atomic

`arc.new_atomic(value)` creates an `Atomic[T]` whose clones share one atomic value. Move a clone
to each thread; the storage is released when the last clone is dropped. It supports `load`,
`store`, `add`, `sub`, `swap`, and `compare_and_swap` for integer, `bool`, and `voidptr` values.

See [Shared ownership with `sync.arc`](../../../doc/ownership.md#shared-ownership-with-syncarc)
for the full rules.
