import os

@[manualfree]
fn test_resource_abs_path_override_owns_its_base_once() {
	previous := os.getenv_opt('V_RESOURCE_PATH')
	defer {
		if value := previous {
			os.setenv('V_RESOURCE_PATH', value, true)
			unsafe { value.free() }
		} else {
			os.unsetenv('V_RESOURCE_PATH')
		}
	}
	base := os.getwd()
	defer { unsafe { base.free() } }
	assert os.setenv('V_RESOURCE_PATH', base, true) == 0
	name := 'v_resource_abs_path_ownership_${os.getpid()}'
	defer { unsafe { name.free() } }
	expected := os.join_path(base, name)
	defer { unsafe { expected.free() } }
	assert !os.exists(expected)
	for _ in 0 .. 2 {
		resolved := os.resource_abs_path(name)
		defer { unsafe { resolved.free() } }
		assert resolved == expected
	}
	// An explicitly empty override uses the executable's directory.
	assert os.setenv('V_RESOURCE_PATH', '', true) == 0
	resolved := os.resource_abs_path(name)
	defer { unsafe { resolved.free() } }
	exe := os.executable()
	defer { unsafe { exe.free() } }
	dir := os.dir(exe)
	defer { unsafe { dir.free() } }
	canonical := os.real_path(dir)
	defer { unsafe { canonical.free() } }
	fallback := os.join_path(canonical, name)
	defer { unsafe { fallback.free() } }
	assert resolved == fallback
}
