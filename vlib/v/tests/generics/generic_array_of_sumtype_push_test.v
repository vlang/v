import datatypes

type SumType = int | string

fn template_fn[T](a []T) []T {
	mut b := []T{}
	b << a
	return b
}

fn test_generic_array_of_sumtype_push() {
	ret1 := template_fn([SumType(1)])
	println(ret1)
	assert ret1.len == 1
	assert ret1[0] == SumType(1)

	ret2 := template_fn([SumType('hello')])
	println(ret2)
	assert ret2.len == 1
	assert ret2[0] == SumType('hello')
}

struct EventA {
	a u32
}

struct EventB {
	b u32
}

type Event = EventA | EventB

struct Queue[T] {
mut:
	data []T
}

fn (mut q Queue[T]) push(val T) {
	q.data << val
}

fn test_generic_queue_sumtype_structs() {
	mut queue := Queue[Event]{}
	queue.push(EventA{ a: 10 })
	assert queue.data.len == 1
	assert queue.data[0] == Event(EventA{
		a: 10
	})
}

type Content = bool | string

struct DataStack {
mut:
	data datatypes.Stack[Content]
}

fn (mut dstack DataStack) push(content Content) {
	dstack.data.push(content)
}

fn test_generic_stack_of_sumtype_push() {
	mut dstack := DataStack{}
	dstack.push('hello')

	println(dstack)
	assert dstack.data.len() == 1
	assert dstack.data.array() == [Content('hello')]
}

type AssignedValue = []int | string

fn assign_value[T](mut value T, replacement T) {
	value = replacement
}

fn test_generic_mut_sum_assignment_updates_the_caller() {
	mut value := AssignedValue([]int{})
	assign_value(mut value, AssignedValue('updated'))
	match value {
		string {
			assert value == 'updated'
		}
		else {
			assert false, 'the caller must hold the new string variant'
		}
	}
	assign_value(mut value, AssignedValue([2, 3]))
	match value {
		[]int {
			assert value == [2, 3]
		}
		else {
			assert false, 'the caller must hold the new array variant'
		}
	}
}

struct MutablePayload {
	value int
}

type MutableVariant = []int | map[string]int | ?MutablePayload

fn update_variant[T](mut value T) string {
	$if T is []int {
		value << 42
	} $else $if T is map[string]int {
		value['answer'] = 42
	} $else $if T is $option {
		value = MutablePayload{ value: 42 }
	} $else {
		panic('expected the selected variant')
	}
	return typeof(T).name
}

fn update_selected[T](mut value T) string {
	$for variant in T.variants {
		if mut value is variant && true {
			return update_variant(mut value)
		}
	}
	panic('missing variant')
}

fn test_generic_mut_sum_projection_updates_original_storage() {
	mut array_value := MutableVariant([]int{})
	mut map_value := MutableVariant(map[string]int{})
	mut option_value := MutableVariant(?MutablePayload(none))
	assert update_selected(mut array_value) == '[]int'
	assert update_selected(mut map_value) == 'map[string]int'
	assert update_selected(mut option_value) == '?MutablePayload'
	assert array_value as []int == [42]
	assert (map_value as map[string]int)['answer'] == 42
	payload := (option_value as ?MutablePayload) or { panic('missing payload') }
	assert payload.value == 42
}

struct EqualityBox[T] {
mut:
	items []T
}

fn (box &EqualityBox[T]) has(value T) bool {
	for item in box.items {
		if item == value {
			return true
		}
	}
	return false
}

struct EqualityLeaf {}

struct EqualityTwig {
	n i64
}

type EqualityTree = EqualityLeaf | EqualityTwig

struct EqualityParam {
	name         string
	default_expr &EqualityBox[EqualityTree] = unsafe { nil }
}

fn test_generic_sumtype_equality_with_an_uncalled_struct_instantiation() {
	params := EqualityBox[EqualityParam]{}
	_ = params
	mut trees := EqualityBox[EqualityTree]{}
	trees.items << EqualityTree(EqualityLeaf{})
	assert trees.has(EqualityTree(EqualityLeaf{}))
	assert !trees.has(EqualityTree(EqualityTwig{ n: 1 }))
}

fn test_generic_equality_keeps_both_instantiations_independent() {
	mut trees := EqualityBox[EqualityTree]{}
	trees.items << EqualityTree(EqualityTwig{ n: 2 })
	mut params := EqualityBox[EqualityParam]{}
	param := EqualityParam{ name: 'x' }
	params.items << param
	assert params.has(param)
	assert !params.has(EqualityParam{ name: 'y' })
	assert trees.has(EqualityTree(EqualityTwig{ n: 2 }))
	assert !trees.has(EqualityTree(EqualityLeaf{}))
}

struct Foo[T] {
	x T
}

struct Bar[T] {
	x T
}

type MyType[T] = Bar[T] | Foo[T]

fn test_generic_sumtype_insts() {
	f := Foo[string]{'hi'}
	t := MyType[string](f)
	println(t.type_name())
	assert t.type_name() == 'Foo[string]'
}
