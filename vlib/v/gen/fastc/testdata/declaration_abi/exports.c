void verify_exports(void) {
	if (native_classify(-1) != -7 || native_classify(1) != 9) abort();
	if (wide_identity((i64)0x100000005) != (i64)0x100000005) abort();
}
