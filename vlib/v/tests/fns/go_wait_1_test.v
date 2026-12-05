fn thread_product(x int, y f64) f64 {
	return x * y
}

fn test_wait_for_scalar_return() {
	r := spawn thread_product(3, 4.0)
	z := r.wait()
	assert typeof(z).name == 'f64'
	assert z == 12.0
}

struct SharedThreadProduct {
mut:
	value f64
}

fn write_thread_product(x int, y f64, shared product SharedThreadProduct, start chan bool) {
	_ := <-start or { panic(err) }
	lock product {
		product.value = x * y
	}
	return
}

fn test_wait_for_shared_write() {
	shared product := &SharedThreadProduct{}
	start := chan bool{cap: 1}
	worker := spawn write_thread_product(3, 4.0, shared product, start)
	rlock product {
		assert product.value == 0.0
	}
	start <- true
	worker.wait()
	rlock product {
		assert product.value == 12.0
	}
}

struct ThreadWaitReceiver {
	sub ThreadWaitValue
}

struct ThreadWaitValue {
	test string
}

fn test_wait_for_nested_method_return() {
	a := ThreadWaitReceiver{
		sub: ThreadWaitValue{
			test: 'hi'
		}
	}
	t := spawn a.sub.get()
	r := t.wait()
	assert r == 'hi'
}

fn (t ThreadWaitValue) get() string {
	return t.test
}
