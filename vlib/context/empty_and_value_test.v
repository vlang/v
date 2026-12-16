// vtest build: amd64 || arm64
module context

fn test_background() {
	ctx := background()
	assert '&context.Background' == ctx.str()
	if _ := ctx.value('') {
		panic('This should never happen')
	}
}

fn test_todo() {
	ctx := todo()
	assert '&context.TODO' == ctx.str()
	if _ := ctx.value('') {
		panic('This should never happen')
	}
}

const not_found_value = &Value{
	val: 'key not found'
}

struct Value {
	val string
}

// This example demonstrates how a value can be passed to the context
// and also how to retrieve it if it exists.
fn test_with_value() {
	f := fn (ctx Context, key Key) &Value {
		if value := ctx.value(key) {
			match value {
				Value {
					return value
				}
				else {}
			}
		}
		return not_found_value
	}

	key := 'language'
	value := &Value{
		val: 'VAL'
	}
	ctx := with_value(background(), key, value)

	assert value == f(ctx, key)
	assert not_found_value == f(ctx, 'color')
}
