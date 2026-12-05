_Static_assert(__builtin_types_compatible_p(__typeof__(&abi_callback), Option (*volatile *)(i64)), "abi_callback pointer storage must be volatile");
_Static_assert(__builtin_types_compatible_p(__typeof__(&boot_callback), Option (*volatile *)(i64)), "cinit abi_callback pointer storage must be volatile");
