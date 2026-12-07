module os

fn test_real_path_scratch_storage_is_not_retained() {
	$if !windows {
		root := real_path('/')
		defer {
			unsafe { root.free() }
		}
		assert root == '/'
		first := real_path('.')
		defer {
			unsafe { first.free() }
		}
		assert first.starts_with('/')
		second := real_path('./')
		defer {
			unsafe { second.free() }
		}
		assert first == second
		missing := real_path('/dev/null/not_a_directory')
		defer {
			unsafe { missing.free() }
		}
		assert missing == '/dev/null/not_a_directory'
		assert root == '/'
		assert first == second
	}
}
