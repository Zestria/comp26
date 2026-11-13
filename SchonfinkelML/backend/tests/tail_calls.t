Known tail calls run with bounded stack and preserve arguments.

  $ cat > tail.ml <<'EOF'
  > let rec loop n x y =
  >   if n = 0 then x * 10 + y else loop (n - 1) y x
  > in
  > print_int (loop 100001 3 7)
  > EOF
  $ ../../compiler.exe tail.ml > tail.S
  $ riscv64-linux-gnu-as -march=rv64gc tail.S -o tail.o
  $ for file in runtime gc tuple closure; do riscv64-linux-gnu-gcc -c ../$file.c -o $file.o; done
  $ riscv64-linux-gnu-gcc -nostartfiles tail.o runtime.o gc.o tuple.o closure.o -o tail.exe
  $ (ulimit -s 256; qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu max ./tail.exe)
  73
