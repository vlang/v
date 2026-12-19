type ConditionIntRef = &int
type ConditionOptionRef = &?int

fn pointee_is_int[T](_ T) bool {
	$if T.pointee_type is int {
		return true
	} $else {
		return false
	}
}

fn int_is_pointee[T](_ T) bool {
	$if int is T.pointee_type {
		return true
	} $else {
		return false
	}
}

fn choose_pointee[T](_ T) int {
	$match T.pointee_type {
		int { return 1 }
		&int { return 2 }
		?int { return 3 }
		$else { return 0 }
	}
}

fn test_comptime_type_conditions_use_the_immediate_pointee() {
	value := 1
	address := &value
	assert pointee_is_int(address)
	assert !pointee_is_int(&address)
	assert choose_pointee(address) == 1
	assert choose_pointee(&address) == 2
}

fn test_comptime_type_conditions_distinguish_optional_pointers() {
	value := 1
	optional_pointer := ?ConditionIntRef(ConditionIntRef(&value))
	optional_value := ?int(1)
	pointer_to_option := ConditionOptionRef(&optional_value)
	assert typeof(optional_pointer).pointee_type == typeof[int]().idx
	assert typeof(pointer_to_option).pointee_type == typeof[?int]().idx
	assert pointee_is_int(optional_pointer)
	assert int_is_pointee(optional_pointer)
	assert choose_pointee(optional_pointer) == 1
	assert !pointee_is_int(pointer_to_option)
	assert !int_is_pointee(pointer_to_option)
	assert choose_pointee(pointer_to_option) == 3
}

interface ConditionPointeeIface {}

struct ConditionPointeeStruct {
	x int
}

struct ConditionPointeeGeneric[T] {
	value T
}

fn pointee_kind[T](_ T) string {
	$if T.pointee_type is $interface {
		return 'interface'
	} $else $if T.pointee_type is int {
		return 'int'
	} $else {
		return 'other'
	}
}

fn test_comptime_type_conditions_without_a_pointee_are_false() {
	value := 1
	assert !pointee_is_int(value)
	assert !int_is_pointee(value)
	assert choose_pointee(value) == 0
	assert !pointee_is_int('s')
	assert !int_is_pointee('s')
	assert choose_pointee('s') == 0
	assert !pointee_is_int(ConditionPointeeStruct{})
	assert !int_is_pointee(ConditionPointeeStruct{})
	assert choose_pointee(ConditionPointeeStruct{}) == 0
	assert !pointee_is_int([1, 2])
	assert choose_pointee({
		'a': 1
	}) == 0
	assert choose_pointee(ConditionPointeeGeneric[int]{}) == 0
	assert choose_pointee(?int(1)) == 0
	assert pointee_kind(value) == 'other'
	assert pointee_kind('s') == 'other'
	assert pointee_kind(ConditionPointeeStruct{}) == 'other'
	assert pointee_kind(ConditionPointeeIface(ConditionPointeeStruct{})) == 'other'
	assert pointee_kind(&value) == 'int'
	iface := ConditionPointeeIface(ConditionPointeeStruct{})
	assert pointee_kind(&iface) == 'interface'
}
