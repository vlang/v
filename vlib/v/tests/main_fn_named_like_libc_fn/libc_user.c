#include <stdio.h>
#include <time.h>

/* C code that calls the libc functions that the V tests have a function of the same name for. */
long long libc_user_clock(void) {
	return (long long)time(0);
}

int libc_user_remove(void) {
	return remove("a_file_that_does_not_exist");
}
