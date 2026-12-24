import os

// test_secure_zero_writes_through_volatile checks the generated C for secure_zero.
// The volatile pointer is what stops an optimizing C compiler from dropping the wipe,
// so losing it must fail a test, not only a manual -prod check.
fn test_secure_zero_writes_through_volatile() {
	vexe := @VEXE
	src := os.join_path(@DIR, 'testdata', 'secure_zero_cgen.vv')
	// Ignore the caller's VFLAGS (for example -prod or -cc), which could change the generated C.
	os.unsetenv('VFLAGS')
	res := os.exec([vexe, '-o', '-', src])
	assert res.exit_code == 0, res.output
	assert res.output.contains('subtle__secure_zero_memory(b->data, b->len);')
	assert res.output.contains('volatile u8* p = (u8*)(ptr);')
	// The wipe must store through the volatile pointer, not through the array.
	assert res.output.contains('(p)[i] = 0;')
}
