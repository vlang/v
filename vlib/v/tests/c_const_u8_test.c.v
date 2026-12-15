import v.tests.testdata.c_constants as _

#include <limits.h>

const C.CHAR_BIT u16

fn test_c_constant_types() {
	assert typeof(C.EOF).name == 'int'
	assert C.EOF < 0

	assert typeof(C.CHAR_BIT).name == 'u16'
	assert C.CHAR_BIT == 8

	assert typeof(C.UCHAR_MAX).name == 'u8'
	assert C.UCHAR_MAX == 255
}
