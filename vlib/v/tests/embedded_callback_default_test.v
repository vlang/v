struct CallbackDefaults {
	run fn () int = fn () int {
		return 7
	}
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
