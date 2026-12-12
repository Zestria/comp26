# qemu-riscv64 -g 1234 ./a.out   в одном терминале
# gdb-multiarch ./a.out -x tests/.gdbinit   в другом
set architecture riscv:rv64
set sysroot /usr/riscv64-linux-gnu
target remote :1234
break _start
layout regs
