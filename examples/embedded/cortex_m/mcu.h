/* Startup and semihosting plumbing for the Cortex-M example.

   V has no arm32 inline assembler in the C backend, so the two pieces that
   cannot be written in V live here: the reset handler (which GCC emits as
   Thumb code with the right link register handling) and the `bkpt 0xAB`
   semihosting calls. Everything else - printing hooks, panic, allocator and
   the C memory functions - is written in V under bare/. */
#ifndef V_CORTEX_M_MCU_H
#define V_CORTEX_M_MCU_H

/* Linker-provided symbols (see lm3s6965.ld). */
extern unsigned int _estack;
extern unsigned int _sidata;
extern unsigned int _sdata;
extern unsigned int _edata;
extern unsigned int _sbss;
extern unsigned int _ebss;

extern int main(int argc, char **argv);

/* ARM semihosting operations (ARM ARM, "Semihosting"). */
#define SEMIHOST_SYS_WRITE0 0x04
#define SEMIHOST_SYS_WRITE  0x05
#define SEMIHOST_SYS_EXIT   0x18
#define ADP_STOPPED_APPLICATION_EXIT 0x20026

static inline void mcu_semihost_write(void *buf, unsigned int len) {
	register int r0 __asm__("r0") = SEMIHOST_SYS_WRITE;
	register int r1 __asm__("r1") = 1; /* stdout */
	register const void *r2 __asm__("r2") = buf;
	register unsigned int r3 __asm__("r3") = len;
	__asm__ volatile("bkpt 0xAB" : "+r"(r0) : "r"(r1), "r"(r2), "r"(r3) : "memory");
}

static inline void mcu_semihost_exit(int status) {
	(void)status;
	register int r0 __asm__("r0") = SEMIHOST_SYS_EXIT;
	register void *r1 __asm__("r1") = (void *)ADP_STOPPED_APPLICATION_EXIT;
	__asm__ volatile("bkpt 0xAB" : "+r"(r0) : "r"(r1) : "memory");
}

static inline void mcu_semihost_write0(const char *text) {
	register int r0 __asm__("r0") = SEMIHOST_SYS_WRITE0;
	register const char *r1 __asm__("r1") = text;
	__asm__ volatile("bkpt 0xAB" : "+r"(r0) : "r"(r1) : "memory");
}

void reset_handler(void);
void default_handler(void);

/* The Cortex-M core loads vector_table[0] into MSP and jumps to
   vector_table[1] on reset, so this table has to be at address 0. */
__attribute__((section(".vectors"), used))
const void *vector_table[16] = {
	(const void *)&_estack,
	(const void *)reset_handler,
	(const void *)default_handler,
	(const void *)default_handler,
	(const void *)default_handler,
	(const void *)default_handler,
	(const void *)default_handler,
	(const void *)default_handler,
	(const void *)default_handler,
	(const void *)default_handler,
	(const void *)default_handler,
	(const void *)default_handler,
	(const void *)default_handler,
	(const void *)default_handler,
	(const void *)default_handler,
	(const void *)default_handler,
};

__attribute__((noreturn))
void default_handler(void) {
	for (;;) {
	}
}

__attribute__((noreturn))
void reset_handler(void) {
	unsigned int *source = &_sidata;
	unsigned int *dest = &_sdata;
	while (dest < &_edata) {
		*dest++ = *source++;
	}
	for (dest = &_sbss; dest < &_ebss;) {
		*dest++ = 0;
	}
	main(0, (char **)0);
	mcu_semihost_exit(0);
	for (;;) {
	}
}

#endif
