struct Container[T] {
	value T
}

fn (c Container[T]) id() int {
	return 1
}

type Text = Container[string]

fn test_generic_method_on_receiver_aliases_type() {
	t := Text{'test'}
	println(t.id())
	assert t.id() == 1
}

struct Base {}

pub fn (base Base) hello() string {
	return 'hello'
}

type Message = Base

fn hello[T](hello_impl T) string {
	return hello_impl.hello()
}

fn test_generic_method_on_alias_struct_receiver() {
	mut message := Message(Base{})
	ret1 := hello(message)
	println(ret1)
	assert ret1 == 'hello'

	ret2 := message.hello()
	println(ret2)
	assert ret2 == 'hello'
}

type MyAlias = f32

const two = MyAlias(2)

fn mul[T](a T, b T) T {
	return a * b
}

fn test_generic_alias_fn_op_call() {
	assert mul[MyAlias](two, two) == f32(4.0)
	assert mul[f32](two, two) == f32(4.0)
	assert two * two == f32(4.0)
}

type VkPresentModeKHR = u32

fn create_c_array[T](len u32) &T {
	return unsafe { &T(malloc(int(sizeof(T) * len))) }
}

fn test_generic_fn_cast_to_alias() {
	arr_vk := create_c_array[VkPresentModeKHR](5)

	println(typeof(arr_vk).name)
	assert typeof(arr_vk).name == '&VkPresentModeKHR'
	unsafe { free(arr_vk) }
}

struct Shared {
	val int
}

struct AA[T] {
	Shared
}

type AAint = AA[int]
type AAbool = AA[bool]

struct BB[T] {
	Shared
}

type BBint = BB[int]
type BBbool = BB[bool]

type CC = AAbool | AAint | BBbool | BBint

fn (c CC) str() string {
	return '${c.val}'
}

fn test_generic_sumtype_of_alias_generic_struct() {
	mut c := []CC{}
	c << AAint{
		val: 1
	}
	c << BBbool{
		val: 2
	}
	println('${c}')
	assert '${c}' == '[1, 2]'
}

type GenericMutSum = int | string

type GenericMutSumAlias = GenericMutSum

struct GenericMutSumHolder {
mut:
	value GenericMutSumAlias
}

fn set_generic_mut_sum[T](mut value T) {
	$if T.unaliased_typ is $sumtype {
		value = T(42)
	}
}

fn set_generic_mut_sum_field[T](mut value T) {
	$for field in T.fields {
		set_generic_mut_sum(mut value.$(field.name))
	}
}

fn test_generic_mut_sumtype_alias_field() {
	mut holder := GenericMutSumHolder{
		value: GenericMutSumAlias('before')
	}
	set_generic_mut_sum_field(mut holder)
	assert holder.value == GenericMutSumAlias(42)
}
