import sync

const queue_len = 1000
const queue_fill = 763

fn do_send(ch chan int, mut fin sync.Semaphore) {
	for i in 0 .. queue_fill {
		ch <- i
	}
	fin.post()
}

fn test_channel_len_cap() {
	ch := chan int{cap: queue_len}
	mut sem := sync.new_semaphore()
	spawn do_send(ch, mut sem)
	sem.wait()
	assert ch.cap == queue_len
	assert ch.len == queue_fill
}

struct Abc {
	ch chan int
}

fn f(st Abc) {
	st.ch <- 47
}

fn test_chan_init() {
	st := Abc{}
	spawn f(st)
	i := <-st.ch
	assert i == 47
}

struct User {
}

fn test_empty_struct_chan_init() {
	user_ch := chan User{cap: 10}
	println(user_ch)
	assert true
}
