struct CallbackDefaults {
	run fn () int = fn () int {
		return 7
	}
	num int = 42
}

struct EmbeddedCallbackDefaults {
	CallbackDefaults
}

struct NestedCallbackDefaults {
	EmbeddedCallbackDefaults
}

fn test_embedded_anonymous_callback_default() {
	value := NestedCallbackDefaults{}
	assert value.EmbeddedCallbackDefaults.CallbackDefaults.run() == 7
	custom := EmbeddedCallbackDefaults{
		run: fn () int {
			return 9
		}
	}
	assert custom.run() == 9
}

fn test_partial_promoted_initializer_preserves_callback_default() {
	partial := EmbeddedCallbackDefaults{ num: 8 }
	assert partial.run() == 7
	assert partial.num == 8
}

fn test_nested_partial_promoted_initializer_preserves_callback_default() {
	partial := NestedCallbackDefaults{ num: 8 }
	assert partial.EmbeddedCallbackDefaults.CallbackDefaults.run() == 7
	assert partial.num == 8
}
