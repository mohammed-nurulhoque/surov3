/* Flat RAM image for the simulation harness (SimDUT): reset jumps to 0x1000. */
OUTPUT_ARCH("riscv")
ENTRY(_start)

MEMORY
{
  RAM (rwx) : ORIGIN = 0x1000, LENGTH = 0xF000
}

SECTIONS
{
  .text : {
    KEEP(*(.text.start))
    KEEP(*(.text.init))
    *(.text .text.*)
  } > RAM

  .rodata : ALIGN(4) {
    *(.rodata .rodata.*)
    *(.srodata .srodata.*)
  } > RAM

  .data : ALIGN(4) {
    *(.data .data.*)
    *(.tohost)
  } > RAM

  .sdata : ALIGN(4) {
    __global_pointer$ = . + 0x800;
    *(.sdata .sdata.*)
  } > RAM

  .bss (NOLOAD) : ALIGN(4) {
    __bss_start = .;
    *(.sbss .sbss.*)
    *(.scommon)
    *(.bss .bss.*)
    *(COMMON)
    . = ALIGN(4);
    __bss_end = .;
  } > RAM

  _end = .;
  __stack_top = ORIGIN(RAM) + LENGTH(RAM);
}
