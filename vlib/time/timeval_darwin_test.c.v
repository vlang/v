module time

fn test_darwin_timeval_field_types() {
	$if macos || ios {
		value := C.timeval{}
		assert typeof(value.tv_sec).idx == typeof[i64]().idx
		assert typeof(value.tv_usec).idx == typeof[i32]().idx
		assert sizeof(value.tv_usec) == 4
	}
}
