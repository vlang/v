/* Linker script for the QEMU lm3s6965evb board (Cortex-M3).
 *
 * The vector table must sit at address 0, because that is where the hardware
 * reads the initial stack pointer and the reset entry from. Reset_Handler
 * copies .data from its flash load address and zeroes .bss, so their bounds
 * are exported for start.c to hand to V.
 */
MEMORY
{
    FLASH (rx)  : ORIGIN = 0x00000000, LENGTH = 256K
    RAM   (rwx) : ORIGIN = 0x20000000, LENGTH = 64K
}

ENTRY(Reset_Handler)

SECTIONS
{
    .vectors : {
        KEEP(*(.vectors))
    } > FLASH

    .text : {
        *(.text*)
        *(.rodata*)
        *(.glue_7)
        *(.glue_7t)
        *(.ARM.extab*)
        *(.ARM.exidx*)
        . = ALIGN(4);
    } > FLASH

    _etext = .;

    .data : AT(_etext) {
        _sdata = .;
        *(.data*)
        . = ALIGN(4);
        _edata = .;
    } > RAM

    _sidata = LOADADDR(.data);

    .bss : {
        _sbss = .;
        *(.bss*)
        *(COMMON)
        . = ALIGN(4);
        _ebss = .;
    } > RAM

    _end = .;
    _estack = ORIGIN(RAM) + LENGTH(RAM);
}
