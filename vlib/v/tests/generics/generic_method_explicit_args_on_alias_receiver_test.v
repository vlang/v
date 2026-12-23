import v.tests.generics.alias_receiver_ctx

type Ctx = alias_receiver_ctx.Context
type CtxAlias = Ctx

fn (c CtxAlias) own[T]() int {
	return 100 + int(sizeof(T))
}

fn (c CtxAlias) size[T]() int {
	return 200 + int(sizeof(T))
}

struct Outer {
	alias_receiver_ctx.Context
}

type OuterAlias = Outer

struct Box[T] {
	value T
}

fn (b Box[T]) to[U]() U {
	return U(b.value)
}

type IntBox = Box[int]
type IntBoxAlias = IntBox

type Ints = []int
type IntsAlias = Ints

fn (a Ints) total[T]() T {
	mut sum := T(0)
	for x in a {
		sum += T(x)
	}
	return sum
}

struct User {
	name string
}

fn read_user(mut c Ctx) !User {
	return c.read[User]()!
}

fn read_any[T](mut c Ctx) !T {
	return c.read[T]()!
}

fn test_method_of_the_aliased_struct() {
	mut c := Ctx{
		body: 'bob'
	}
	assert c.read[User]()!.name == 'bob'
	assert read_user(mut c)!.name == 'bob'
	assert read_any[User](mut c)!.name == 'bob'
	assert c.reads == 3
	assert c.size[u16]() == 2
	size := c.size[u32]
	assert size() == 4
}

fn test_alias_of_an_alias() {
	mut c := CtxAlias(Ctx{
		body: 'eve'
	})
	assert c.read[User]()!.name == 'eve'
	assert c.reads == 1
	assert c.own[u16]() == 102
	// its own method, not the one of the struct
	assert c.size[u16]() == 202
}

fn test_method_promoted_from_an_embedded_struct() {
	mut o := OuterAlias{
		Context: alias_receiver_ctx.Context{
			body: 'ann'
		}
	}
	assert o.read[User]()!.name == 'ann'
	assert o.reads == 1
	assert o.size[u32]() == 4
}

fn test_alias_of_a_generic_struct() {
	assert IntBox{
		value: 3
	}.to[f64]() == 3.0
	assert IntBoxAlias(IntBox{
		value: 4
	}).to[u8]() == 4
}

fn test_alias_of_an_array_alias() {
	assert IntsAlias(Ints([1, 2, 3])).total[f64]() == 6.0
}
