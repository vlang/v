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
