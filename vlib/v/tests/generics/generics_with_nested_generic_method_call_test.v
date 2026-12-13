struct Calc[S] {
mut:
	typ S
}

struct TypeA {}

struct TypeB {}

fn (mut c Calc[S]) next[T](input T) f64 {
	$if S is TypeA || S is TypeB {
		return c.typ.next(input)
	} $else {
		return 99.0
	}
}

fn (mut t TypeA) next[T](input T) f64 {
	return 10.0
}

fn (mut t TypeB) next[T](input T) f64 {
	return 11.0
}

fn test_generics_with_nested_generic_method_call() {
	{
		mut c := Calc[TypeA]{
			typ: TypeA{}
		}
		assert c.next(100) == 10.0
	}
	{
		mut c := Calc[TypeB]{
			typ: TypeB{}
		}
		assert c.next(100) == 11.0
	}
	println('OK!!')
}

struct Issue22494In[T] {
	internal chan T
}

fn issue22494_init[T](value T) Issue22494In[T] {
	mut ch := chan T{cap: 1}
	ch <- value
	return Issue22494In[T]{
		internal: ch
	}
}

type Issue22494MapFn[T, K] = fn (T) K

fn issue22494_do_map[T, K](from chan T, to chan K, map_fn Issue22494MapFn[T, K]) {
	to <- map_fn[T, K](<-from)
}

fn (i Issue22494In[T]) map[K](map_fn Issue22494MapFn[T, K]) Issue22494In[K] {
	k_src := Issue22494In[K]{
		internal: chan K{cap: 1}
	}
	issue22494_do_map[T, K](i.internal, k_src.internal, map_fn)
	return k_src
}

fn (i Issue22494In[T]) get() T {
	return <-i.internal
}

fn test_generic_method_chain_keeps_receiver_and_method_specializations() {
	result := issue22494_init[int](1).map[string](fn (value int) string {
		return match value {
			1 { 'one' }
			else { 'zero' }
		}
	}).get()

	assert result == 'one'
}

struct Wrapper[S] {
mut:
	calc Calc[S]
}

fn (mut w Wrapper[S]) next[T](input T) f64 {
	$if S is TypeA || S is TypeB {
		$if T is f64 {
			return w.calc.next_float(input)
		} $else {
			panic('"${T.name}" is not supported')
			return -1
		}
		return -1
	} $else {
		panic('"${S.name}" is not supported')
		return -1
	}
}

fn (mut c Calc[S]) next_float[T](input T) f64 {
	$if S is TypeA || S is TypeB {
		$if T is f64 {
			return c.typ.next(input)
		} $else {
			panic('Unsupported type ${T.name}')
		}
	} $else {
		panic('Unsupported type ${S.name}')
	}
}

fn test_generics_with_multi_nested_generic_method_call() {
	{
		mut c := Wrapper[TypeA]{
			calc: Calc[TypeA]{
				typ: TypeA{}
			}
		}
		assert c.next(100.0) == 10.0
	}
	{
		mut c := Wrapper[TypeB]{
			calc: Calc[TypeB]{
				typ: TypeB{}
			}
		}
		assert c.next(100.0) == 11.0
	}
	println('OK!!')
}

struct RefWrapper[S] {
mut:
	calc RefCalc[S]
}

fn (mut w RefWrapper[S]) next[T](input T) f64 {
	$if S is TypeA || S is TypeB {
		$if T is f64 {
			return w.calc.next(input)
		} $else $if T is SecretCase {
			return w.calc.next(input)
		} $else {
			panic('"${T.name}" is not supported')
			return -1
		}
		return -1
	} $else {
		panic('"${S.name}" is not supported')
		return -1
	}
}

struct RefCalc[S] {
mut:
	typ   S
	inner InnerCalc
}

struct InnerCalc {}

fn (mut c InnerCalc) next[T](input T) f64 {
	$if T is f64 {
		return 64.2
	} $else {
		return 100.0
	}
}

interface SecretCase {
	secret() f64
}

interface SpecialCase {
	SecretCase
}

struct SecretSkill {}

fn (s &SecretSkill) secret() f64 {
	return 101.0
}

fn (mut c RefCalc[S]) next[T](input T) f64 {
	$if S is TypeA || S is TypeB {
		$if T is f64 {
			return c.typ.next(input)
		} $else $if T is SpecialCase {
			return c.typ.next(input)
		} $else {
			panic('Unsupported type ${T.name}')
		}
	} $else {
		panic('Unsupported type ${S.name}')
	}
}

fn new[S]() RefWrapper[S] {
	$if S is TypeA {
		return RefWrapper[TypeA]{
			calc: RefCalc[TypeA]{
				typ: TypeA{}
			}
		}
	} $else $if S is TypeB {
		return RefWrapper[TypeB]{
			calc: RefCalc[TypeB]{
				typ: TypeB{}
			}
		}
	} $else {
		panic('unknown type ${S.name}')
	}
}

fn test_generics_with_multi_nested_generic_method_call_ref_arg() {
	{
		mut c := new[TypeA]()
		s := SecretSkill{}
		assert c.next(&s) == 10.0
	}
	{
		mut c := new[TypeB]()
		s := SecretSkill{}
		assert c.next(&s) == 11.0
	}
	println('OK!!')
}

struct Dummy {}

fn (dummy &Dummy) res[T]() !T {
	$if T is int {
		return 1
	} $else $if T is f32 {
		return dummy.res[int]()! + 1
	} $else {
		return error('exhausted')
	}
}

fn test_generics_method_with_nested_generic_method() ! {
	d := Dummy{}

	println(d.res[int]()!)
	ret1 := d.res[int]()!
	assert ret1 == 1

	println(d.res[f32]()!)
	ret2 := d.res[f32]()!
	assert ret2 == 2.0
}

struct GenericMethodContext {
mut:
	calls int
}

struct NestedResult[T] {
	data []T
}

fn success[T](data []T) NestedResult[T] {
	return NestedResult[T]{
		data: data
	}
}

fn (mut ctx GenericMethodContext) json[T](_value T) int {
	ctx.calls++
	return ctx.calls
}

fn test_generic_method_infers_from_nested_generic_return() {
	items := [1, 2, 3]
	mut ctx := GenericMethodContext{}
	assert ctx.json(success(items)) == 1
}
