void verify_secret(SECRET_TYPE *secret) {
	volatile u8 *storage = &secret->value;
	if (*storage != 0) abort();
}
