module atomics

// Atomic wraps a value so the generic atomic operations can be used with a
// method-style API. An Atomic must keep a stable address: do not copy it or
// move it while another thread can access it.
pub struct Atomic[T] {
mut:
	value T
}

// new_atomic creates an Atomic holding value.
pub fn new_atomic[T](value T) Atomic[T] {
	return Atomic[T]{
		value: value
	}
}

// load atomically reads the wrapped value.
pub fn (a &Atomic[T]) load(order Ordering) T {
	return load(&a.value, order)
}

// store atomically writes the wrapped value.
pub fn (a &Atomic[T]) store(val T, order Ordering) {
	store(&a.value, val, order)
}

// add atomically adds to the wrapped value and returns the new value.
pub fn (a &Atomic[T]) add(val T, order Ordering) T {
	return add(&a.value, val, order)
}

// swap atomically exchanges the wrapped value and returns the previous value.
pub fn (a &Atomic[T]) swap(val T, order Ordering) T {
	return swap(&a.value, val, order)
}

// cas compares and swaps the wrapped value.
pub fn (a &Atomic[T]) cas(old T, new T, order Ordering) bool {
	return cas(&a.value, old, new, order)
}

// and atomically bitwise-ANDs the wrapped value with mask and returns the previous value.
pub fn (a &Atomic[T]) and(mask T, order Ordering) T {
	return and(&a.value, mask, order)
}

// or_ atomically bitwise-ORs the wrapped value with mask and returns the previous value.
pub fn (a &Atomic[T]) or_(mask T, order Ordering) T {
	return or_(&a.value, mask, order)
}
