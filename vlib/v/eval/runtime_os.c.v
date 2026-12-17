module eval

#include <errno.h>
#include <stdio.h>

// Read constants from the host toolchain, which also implements the file adapter.
fn runtime_os_c_constant(name string) MaybeValue {
	value := match name {
		'EINTR' { i64(C.EINTR) }
		'EINVAL' { i64(C.EINVAL) }
		'EBADF' { i64(C.EBADF) }
		'EIO' { i64(C.EIO) }
		'ENOENT' { i64(C.ENOENT) }
		'EAGAIN' { i64(C.EAGAIN) }
		'EEXIST' { i64(C.EEXIST) }
		'EACCES' { i64(C.EACCES) }
		'ENOMEM' { i64(C.ENOMEM) }
		'SEEK_SET' { i64(C.SEEK_SET) }
		'SEEK_CUR' { i64(C.SEEK_CUR) }
		'SEEK_END' { i64(C.SEEK_END) }
		else { return MaybeValue{} }
	}
	return runtime_os_value(Value(value))
}
