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
  > let rec small2 n = large n in
  > let rec keeper n =
  >   let a = n + 1 in let b = a + 1 in let c = b + 1 in
  >   let d = c + 1 in let e = d + 1 in
  >   let answer = large n in answer + e
  > in
  > let x = large 0 in
  > let y = keeper 0 in
  > print_int (x + small2 100001 + y)
  > EOF
  $ ../../compiler.exe frames.ml > frames.S
  $ small_frame=$(awk '/^small2:/{getline; print -$4}' frames.S)
  $ large_frame=$(awk '/^large:/{getline; print -$4}' frames.S)
  $ test "$small_frame" -lt "$large_frame"
  $ sed -n '/^large:/,/^small2:/p' frames.S | grep -q "la t0, small$"
  $ sed -n '/^small2:/,/^keeper:/p' frames.S | grep -q "la t0, large$"
  $ riscv64-linux-gnu-as -march=rv64gc frames.S -o frames.o
  $ riscv64-linux-gnu-gcc -nostartfiles frames.o runtime.o gc.o tuple.o closure.o -o frames.exe
  $ (ulimit -s 256; qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu max ./frames.exe)
  59

Non-tail calls still return normally, including calls to non-recursive known functions.

  $ cat > ordinary.ml <<'EOF'
  > let add1 = fun x -> x + 1 in
  > let rec sum n = if n = 0 then add1 n else n + sum (n - 1) in
  > print_int (sum 20)
  > EOF
  $ ../../compiler.exe ordinary.ml > ordinary.S
  $ riscv64-linux-gnu-as -march=rv64gc ordinary.S -o ordinary.o
  $ riscv64-linux-gnu-gcc -nostartfiles ordinary.o runtime.o gc.o tuple.o closure.o -o ordinary.exe
  $ qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu max ./ordinary.exe
  211

Functions that capture local values still retain their captures.

  $ cat > captured.ml <<'EOF'
  > let delta = 5 in
  > let add = fun x -> x + delta in
  > let rec run n = if n = 0 then add n else run (n - 1) in
  > print_int (run 3)
  > EOF
  $ ../../compiler.exe captured.ml > captured.S
  $ riscv64-linux-gnu-as -march=rv64gc captured.S -o captured.o
  $ riscv64-linux-gnu-gcc -nostartfiles captured.o runtime.o gc.o tuple.o closure.o -o captured.exe
  $ qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu max ./captured.exe
  5
