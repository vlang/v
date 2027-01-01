module root

fn root_lchown(path string, owner int, group int) ! {
	return error('os.root.lchown() is not supported on the JS backend')
}
