module root

fn root_lchown(path string, owner int, group int) ! {
	return error('os.root.lchown() not implemented for Windows')
}
