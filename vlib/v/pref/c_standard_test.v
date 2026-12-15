module pref

fn test_c_standard_axes_do_not_silently_promote_runtime_dialect() {
	for standard in c_standard_values() {
		assert c_runtime_standard(standard, '') == standard
		for extensions in c_extension_values() {
			effective := c_effective_standard(standard, extensions)
			assert c_runtime_standard(standard, extensions) == effective
			assert c_std_is_strict(standard, extensions) == (extensions == 'iso')
		}
	}
	assert c_effective_standard('', '') == 'gnu11'
	assert c_effective_standard('', 'iso') == 'c11'
	assert c_effective_standard('gnu90', 'iso') == 'c90'
	assert c_effective_standard('c90', 'gnu') == 'gnu90'
}

fn test_c_and_cxx_standard_values_are_separate() {
	assert c_std_is_valid('gnu90')
	assert !c_std_is_valid('gnu++17')
	assert !cxx_std_is_valid('gnu17')
	assert cxx_std_is_valid('c++20')
	assert option_may_consume_value('-std')
	assert option_may_consume_value('-c-extensions')
	assert option_may_consume_value('-cxx-std')
}

fn test_c_standard_version_rejects_unknown_names() {
	assert c_std_version('c123') == 0
	assert c_std_version('11') == 0
	assert c_std_version('') == 0
	assert c_std_version(' GNU90 ') == 90
	assert c_std_version('C23') == 23
}
