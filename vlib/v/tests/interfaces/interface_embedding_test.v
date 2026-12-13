interface WalkerTalker {
	// Abc
	Walker // adsas
	// zxczxc
	Talker // xyzdef
	// asdasdas
	nspeeches int
}

interface Talker {
	nspeeches int
mut:
	talk(msg string)
}

interface Walker {
	nsteps int
mut:
	walk(newx int, newy int)
}

struct Abc {
mut:
	x         int
	y         int
	phrases   []string
	nsteps    int = 1000
	nspeeches int = 1000
}

fn (mut s Abc) talk(msg string) {
	s.phrases << msg
	s.nspeeches++
}

fn (mut s Abc) walk(x int, y int) {
	s.x = x
	s.y = y
	s.nsteps++
}

fn test_walker_talker() {
	mut wt := WalkerTalker(Abc{
		x:       1
		y:       1
		phrases: ['hi']
	})
	wt.talk('my name is Wally')
	wt.walk(100, 100)
	if mut wt is Abc {
		dump(wt)
		assert wt.x == 100
		assert wt.y == 100
		assert wt.phrases.last().ends_with('Wally')
		assert wt.nspeeches == 1001
		assert wt.nsteps == 1001
	}
}

interface Base {
}

interface Solid {
	Base
}

interface Dense {
	Solid
}

struct Empty {
}

fn greet(x Base) bool {
	return x is Empty
}

fn pass_through(x Solid) Base {
	return x
}

fn test_interface_embedding_implicit_upcast() {
	solid := Solid(Empty{})
	assert greet(Empty{})
	assert greet(solid)
	assert greet(Solid(Empty{}))
	base := pass_through(solid)
	assert base is Empty

	mut base2 := Base(Empty{})
	base2 = solid
	assert base2 is Empty
	assert (solid as Base) is Empty

	dense := Dense(Empty{})
	assert greet(dense)
	base2 = dense
	assert base2 is Empty
	assert (dense as Base) is Empty
}

interface Eq {
	eq(other Eq) bool
}

interface Ord {
	Eq
	lt(other Ord) bool
}

// implement Ord for Int
struct Int {
	value int
}

fn (i Int) eq(other Ord) bool {
	if other is Int {
		return i.value == other.value
	}
	return false
}

fn (i Int) lt(other Ord) bool {
	if other is Int {
		return i.value < other.value
	}
	return false
}

fn compare(x Ord, y Ord) {
	println(x.eq(y))
	assert !x.eq(y)
	println(x.lt(y))
	assert x.lt(y)
}

fn test_interface_embedding_with_interface_para() {
	compare(Int{1}, Int{2})
}
