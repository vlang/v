void verify_copy(void) {
	u8 input = 42, output = 0;
	if (native_copy(&output, &input, 1) != &output || output != 42) abort();
}
