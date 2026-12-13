#define mmio_is_volatile(value) __builtin_types_compatible_p(__typeof__(value), volatile __typeof__(*(value))*)
#define scalar_is_volatile(value) mmio_is_volatile(value)
