import freestanding_dynamic_matrix as matrix

fn test_dynamic_c_libraries_without_libc_with_gcc() ! {
	matrix.run('gcc')!
}
