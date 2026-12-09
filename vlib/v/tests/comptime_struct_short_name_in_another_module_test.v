import time

// `time.Time` is a struct; this module's `Time` is an enum of the same short name.
enum Time {
	a
	b
}

fn kind[T]() string {
	$if T is $struct {
		return 'struct'
	} $else $if T is $enum {
		return 'enum'
	} $else {
		return 'other'
	}
}

fn unaliased_kind[T]() string {
	$if T.unaliased_typ is $struct {
		return 'struct'
	} $else $if T.unaliased_typ is $enum {
		return 'enum'
	} $else {
		return 'other'
	}
}

struct Holder {
	t Time
}

fn field_kinds[T]() []string {
	mut out := []string{}
	$for f in T.fields {
		$if f.typ is $struct {
			out << 'struct'
		} $else $if f.typ is $enum {
			out << 'enum'
		}
	}
	return out
}

fn test_an_enum_named_like_another_modules_struct() {
	assert time.Time{}.unix() == time.Time{}.unix()
	assert kind[Time]() == 'enum'
	assert unaliased_kind[Time]() == 'enum'
	assert kind[time.Time]() == 'struct'
	assert field_kinds[Holder]() == ['enum']
}
