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

Calls to lexically known functions work in both directions across different frames.
The non-tail call also checks preservation of the caller's live values.

  $ cat > frames.ml <<'EOF'
  > let rec small n = if n = 0 then 42 else small (n - 1) in
  > let rec large n =
  >   let a = n + 1 in let b = a + 1 in let c = b + 1 in
  >   let d = c + 1 in let e = d + 1 in let f = e + 1 in
  >   if n = 0 then f else small (n - 1)
  > in
  > let x = large 0 in
  > print_int (x + large 100)
  > EOF
  $ ../../compiler.exe frames.ml > frames.S
  $ riscv64-linux-gnu-as -march=rv64gc frames.S -o frames.o
  $ riscv64-linux-gnu-gcc -nostartfiles frames.o runtime.o gc.o tuple.o closure.o -o frames.exe
  $ qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu max ./frames.exe
  48
