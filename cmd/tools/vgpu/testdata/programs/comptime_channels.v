struct Job {
	id   int
	name string
}

fn worker(jobs chan Job, results chan string) {
	for {
		job := <-jobs or { break }
		results <- '${job.name}${job.id}'
	}
	results.close()
}

fn produce(jobs chan Job, n int) {
	for i in 0 .. n {
		jobs <- Job{i, 'job'}
	}
	jobs.close()
}

fn sum(numbers chan int) i64 {
	mut total := i64(0)
	for {
		total += <-numbers or { return total }
	}
	return -1
}

fn next(numbers chan int) ?int {
	x := <-numbers?
	return x + 1
}

fn logged(n int, c chan int) chan int {
	println('channel ${n}')
	return c
}

fn number(n int) int {
	println('value ${n}')
	return n
}

fn first(a chan int, b chan int) int {
	for {
		select {
			x := <-a {
				if x < 2 {
					continue
				}
				return x
			}
			y := <-b {
				return y
			}
		}
	}
	return -1
}

fn main() {
	buffered := chan int{cap: 3}
	buffered <- 1
	buffered <- 2
	println(buffered.len)
	println(buffered.cap)
	println(buffered.closed)
	buffered.close()
	buffered.close()
	println(buffered.closed)
	println(next(buffered) or { -1 })
	println(<-buffered + 10)
	println(next(buffered) or { -1 })
	// A closed channel gives the default value.
	println(<-buffered)
	last := <-buffered or {
		println(err)
		7
	}
	println(last)

	jobs := chan Job{}
	results := chan string{cap: 1}
	spawn worker(jobs, results)
	spawn produce(jobs, 4)
	for {
		text := <-results or { break }
		println(text)
	}
	none_left := <-jobs
	println(none_left.id)
	println(none_left.name.len)

	failed := chan int{}
	failed.close(error('broken'))
	if x := <-failed {
		println(x)
	} else {
		println(err)
	}

	for capacity in [0, 1, 7] {
		numbers := chan int{cap: capacity}
		a := spawn sum(numbers)
		b := spawn sum(numbers)
		for i in 0 .. 1000 {
			numbers <- i
		}
		numbers.close()
		println(a.wait() + b.wait())
	}

	left := chan int{cap: 4}
	right := chan int{cap: 4}
	for i in 0 .. 4 {
		left <- i
	}
	println(first(left, right))
	mut received := 0
	mut sent := 0
	for sent < 2 || received < 1 {
		select {
			x := <-left {
				received += x
			}
			right <- 5 {
				sent++
				if sent == 4 {
					break
				}
			}
		}
	}
	println(received)
	println(sent >= 2)
	empty := chan string{}
	mut text := 'unchanged'
	select {
		text = <-empty {
			println('received')
		}
		else {
			println('not ready')
		}
	}
	select {
		text = <-empty {
			println('received')
		}
		1000000 {
			println('late')
		}
	}
	println(text)
	empty.close()
	select {
		text = <-empty {
			println('closed')
		}
	}
	println(text.len)
	select {
		logged(1, right) <- number(2) {
		}
		_ := <-logged(3, failed) {
		}
	}
}
