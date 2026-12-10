struct StructKindItem {
	x int
}

interface StructKindValue {
	value() int
}

fn (item StructKindItem) value() int {
	return item.x
}

struct StructKindError {}

fn (err StructKindError) msg() string {
	return 'custom error'
}

fn (err StructKindError) code() int {
	return 1
}

fn struct_kind[T](value T) string {
	$if T is $struct {
		return 'struct'
	} $else {
		return 'other'
	}
}

fn test_comptime_struct_kind_excludes_interfaces() {
	item := StructKindItem{1}
	assert struct_kind(item) == 'struct'
	assert struct_kind(&item) == 'other'
	assert struct_kind(IError(none)) == 'other'
	assert struct_kind(error('message')) == 'other'
	assert struct_kind(StructKindError{}) == 'struct'
	assert struct_kind(IError(StructKindError{})) == 'other'
	assert struct_kind(StructKindValue(item)) == 'other'
}

struct StructKindFields {
	item  StructKindItem
	err   IError
	value StructKindValue
}

fn test_comptime_struct_fields_exclude_interfaces() {
	mut type_struct_fields := []string{}
	mut metadata_struct_fields := []string{}
	$for field in StructKindFields.fields {
		$if field.typ is $struct {
			type_struct_fields << field.name
		}
		$if field.is_struct {
			metadata_struct_fields << field.name
		}
	}
	assert type_struct_fields == ['item']
	assert metadata_struct_fields == ['item']
}
