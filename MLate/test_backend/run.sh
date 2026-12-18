#!/bin/bash
set -e
src="$1"; shift
../compiler.exe --stop-after riscv "$@" "$src" -o out.S
riscv64-linux-gnu-as -march=rv64gc -mabi=lp64d out.S -o out.o
riscv64-linux-gnu-ld out.o -o out.exe
set +e
qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu rv64 ./out.exe
rc=$?
printf '\n'
exit $rc
