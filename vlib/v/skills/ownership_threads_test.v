import os

fn test_ownership_thread_boundaries() {
	root := os.join_path(os.vtmp_dir(), 'ownership_threads_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import sync.arc
@[no_send]
struct Local {
	x int
}
@[no_sync]
struct Exclusive {
	x int
}
struct Box[T] {
	value T
}
struct Borrow {
	ptr &int
}
fn forward[T](ch chan T, item T) { ch <- item }
fn accept(x Box[[]Local]) { println(x.value.len) }
fn read(x Borrow) { println(*x.ptr) }
fn (l Local) work() { println(l.x) }
fn produce() Local { return Local{} }
fn see(x arc.Arc[Exclusive]) { println(x.strong_count()) }
fn main() {
	x := Local{}
	mut n := 1
	spawn read(Borrow{ptr: &n})
	n++
	spawn x.work()
	spawn accept(Box[[]Local]{value: [Local{}]})
	spawn fn [x] () { println(x.x) }()
	t := spawn produce()
	println(t.wait())
	ch := chan Local{cap: 2}
	ch <- Local{}
	forward(ch, Local{})
	_ = ch.try_push(Local{})
	exclusive := Exclusive{}
	refs := chan &Exclusive{cap: 1}
	// The unsafe address cannot override the payload restriction.
	refs <- unsafe { &exclusive }
	a := arc.new(Exclusive{})
	spawn see(a.clone())
}
')!
	// Check the forwarded calls separately so earlier errors do not skip specialization.
	forwarded_source := os.join_path(root, 'forwarded.v')
	os.write_file(forwarded_source, '@[no_send]
struct Local {}
fn worker[T](x T) { println(x) }
fn launch[T](x T) { spawn worker(x) }
fn forward[U](x U) { launch(x) }
fn relay[T](ch chan T, item T) { ch <- item }
fn send_item[U](ch chan U, item U) { relay(ch, item) }
fn main() {
	forward(42)
	forward(Local{})
	ch := chan Local{cap: 1}
	send_item(ch, Local{})
}
')!
	rejected_job := spawn os.exec([@VEXE, '-ownership', '-check', source])
	forwarded := os.exec([@VEXE, '-ownership', '-check', forwarded_source])
	rejected := rejected_job.wait()
	assert rejected.exit_code != 0
	for message in ['spawn argument requires Send: Borrow.ptr', 'spawn receiver requires Send: Local',
		'spawn argument requires Send: Box', 'thread capture requires Send: Local',
		'spawn result requires Send: Local', 'Exclusive is not Sync'] {
		assert rejected.output.contains(message), rejected.output
	}
	assert rejected.output.count('channel send requires Send: Local') == 3, rejected.output
	assert rejected.output.contains('channel send requires Sync: Exclusive'), rejected.output
	assert forwarded.exit_code != 0
	for message in ['spawn argument requires Send: Local', 'channel send requires Send: Local'] {
		assert forwarded.output.contains(message), forwarded.output
	}

	os.write_file(source, '@[no_sync]
struct Exclusive {
	x int
}
fn read(shared d Exclusive) { rlock d { println(d.x) } }
fn main() {
	shared d := Exclusive{}
	spawn read(shared d)
	shared items := map[string]Exclusive{}
	println(items.len)
}
')!
	locked_job := spawn os.exec([@VEXE, '-ownership', '-check', source])
	locked_modes := ordinary_thread_modes(source)
	read_locked := locked_job.wait()
	assert read_locked.exit_code != 0
	assert read_locked.output.count('rlock requires Sync: Exclusive') == 2, read_locked.output
	for result in locked_modes {
		assert result.exit_code == 0, result.output
	}

	os.write_file(source, 'import sync.arc
@[send; sync]
struct Handle {
	ptr voidptr
}
@[no_sync]
struct Data {
mut:
	x int
}
struct View {
	x int
}
fn consume[T](item T) { println(item) }
fn launch[T](item T) { spawn consume(item) }
fn forward[U](item U) { launch(item) }
fn use_handle(h Handle) { println(h.ptr) }
fn worker(shared d Data) { lock d { d.x++ } }
fn see(x arc.Arc[Handle]) { println(x.strong_count()) }
fn main() {
	shared d := Data{}
	spawn worker(shared d)
	local := View{}
	// The channel stays local and the reference is read before the scope ends.
	ptr := unsafe { &local }
	refs := chan &View{cap: 1}
	refs <- ptr
	println(<-refs)
	shared view := View{}
	lock d; rlock view { d.x += view.x }
	forward(Data{})
	spawn use_handle(Handle{})
	a := arc.new(Handle{})
	spawn see(a.clone())
	x := 42
	callback := fn [x] () int { return x }
	t := spawn callback()
	println(t.wait())
}
')!
	attributes_source := os.join_path(root, 'attributes.v')
	os.write_file(attributes_source, '@[send; no_send]
struct Contradiction {}
@[sync: false]
struct Invalid {}
fn main() { println(Contradiction{}) println(Invalid{}) }
')!
	local_source := os.join_path(root, 'local.v')
	os.write_file(local_source, '@[no_send]
struct Local {}
fn use_local(x Local) { println(x) }
fn main() { spawn use_local(Local{}) }
')!
	accepted_job := spawn os.exec([@VEXE, '-ownership', '-check', source])
	attributes_job := spawn os.exec([@VEXE, '-ownership', '-check', attributes_source])
	local_modes := ordinary_thread_modes(local_source)
	accepted := accepted_job.wait()
	attributes := attributes_job.wait()
	assert accepted.exit_code == 0, accepted.output
	assert attributes.exit_code != 0
	assert attributes.output.contains('conflicting attributes `send` and `no_send`'), attributes.output
	assert attributes.output.contains('attribute `sync` does not accept arguments'), attributes.output

	for result in local_modes {
		assert result.exit_code == 0, result.output
	}
}

fn ordinary_thread_modes(source string) []os.Result {
	plain_job := spawn os.exec([@VEXE, '-check', source])
	autofree := os.exec([@VEXE, '-autofree', '-check', source])
	return [plain_job.wait(), autofree]
}
