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

A tail call can pass arguments kept in spill slots by the register allocator.

  $ cat > spilled.ml <<'EOF'
  > let rec target x y = x * 100 + y in
  > let rec caller n =
  >   let a1 = n + 1 in let a2 = n + 2 in let a3 = n + 3 in
  >   let a4 = n + 4 in let a5 = n + 5 in let a6 = n + 6 in
  >   let a7 = n + 7 in let a8 = n + 8 in let a9 = n + 9 in
  >   let a10 = n + 10 in let a11 = n + 11 in let a12 = n + 12 in
  >   let s1 = a1 + a2 in let s2 = s1 + a3 in let s3 = s2 + a4 in
  >   let s4 = s3 + a5 in let s5 = s4 + a6 in let s6 = s5 + a7 in
  >   let s7 = s6 + a8 in let s8 = s7 + a9 in let s9 = s8 + a10 in
  >   let sum = s9 + a11 in target a12 sum
  > in
  > print_int (caller 0)
  > EOF
  $ ../../compiler.exe spilled.ml > spilled.S
  $ grep -Eq 'ld t0, [0-9]+\(s0\)' spilled.S
  $ riscv64-linux-gnu-as -march=rv64gc spilled.S -o spilled.o
  $ riscv64-linux-gnu-gcc -nostartfiles spilled.o runtime.o gc.o tuple.o closure.o -o spilled.exe
  $ qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu max ./spilled.exe
  1266

Mutual recursion via tail calls keeps the stack bounded.

  $ cat > mutual.ml <<'EOF'
  > let rec even n = if n = 0 then 1 else odd (n - 1)
  > and odd n = if n = 0 then 0 else even (n - 1)
  > in
  > print_int (even 100001)
  > EOF
  $ ../../compiler.exe mutual.ml > mutual.S
  $ grep -Eq 'jalr\s+zero,\s*0\(t0\)' mutual.S
  $ riscv64-linux-gnu-as -march=rv64gc mutual.S -o mutual.o
  $ riscv64-linux-gnu-gcc -nostartfiles mutual.o runtime.o gc.o tuple.o closure.o -o mutual.exe
  $ (ulimit -s 256; qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu max ./mutual.exe)
  0

Mutual tail calls preserve captured variables across frames.

  $ cat > mutual_captured.ml <<'EOF'
  > let offset = 10 in
  > let rec even n = if n = 0 then offset else odd (n - 1)
  > and odd n = if n = 0 then 0 else even (n - 1)
  > in
  > print_int (even 100001)
  > EOF
  $ ../../compiler.exe mutual_captured.ml > mutual_captured.S
  $ riscv64-linux-gnu-as -march=rv64gc mutual_captured.S -o mutual_captured.o
  $ riscv64-linux-gnu-gcc -nostartfiles mutual_captured.o runtime.o gc.o tuple.o closure.o -o mutual_captured.exe
  $ (ulimit -s 256; qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu max ./mutual_captured.exe)
  0

Tail calls chain across three mutually recursive functions.

  $ cat > chain.ml <<'EOF'
  > let rec a n = if n = 0 then 1 else b (n - 1)
  > and b n = if n = 0 then 2 else c (n - 1)
  > and c n = if n = 0 then 3 else a (n - 1)
  > in
  > print_int (a 100002)
  > EOF
  $ ../../compiler.exe chain.ml > chain.S
  $ sed -n '/^a:/,/^b:/p' chain.S | grep -Eq 'jalr\s+zero,\s*0\(t0\)'
  $ sed -n '/^b:/,/^c:/p' chain.S | grep -Eq 'jalr\s+zero,\s*0\(t0\)'
  $ sed -n '/^c:/,/^\.end/p' chain.S | grep -Eq 'jalr\s+zero,\s*0\(t0\)'
  $ riscv64-linux-gnu-as -march=rv64gc chain.S -o chain.o
  $ riscv64-linux-gnu-gcc -nostartfiles chain.o runtime.o gc.o tuple.o closure.o -o chain.exe
  $ (ulimit -s 256; qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu max ./chain.exe)
  1

Non-tail mutual recursion overflows the stack with deep recursion.

  $ cat > mutual_nontail.ml <<'EOF'
  > let rec even n = if n = 0 then 1 else 1 + odd (n - 1)
  > and odd n = if n = 0 then 0 else even (n - 1)
  > in
  > print_int (even 10000000)
  > EOF
  $ ../../compiler.exe mutual_nontail.ml > mutual_nontail.S
  $ riscv64-linux-gnu-as -march=rv64gc mutual_nontail.S -o mutual_nontail.o
  $ riscv64-linux-gnu-gcc -nostartfiles mutual_nontail.o runtime.o gc.o tuple.o closure.o -o mutual_nontail.exe
  $ (ulimit -s 256; qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu max ./mutual_nontail.exe)
  Segmentation fault (core dumped)
  [139]

Tail mutual recursion does not overflow the stack even with deep recursion.

  $ cat > mutual_tail.ml <<'EOF'
  > let rec even n = if n = 0 then 1 else odd (n - 1)
  > and odd n = if n = 0 then 0 else even (n - 1)
  > in
  > print_int (even 10000000)
  > EOF
  $ ../../compiler.exe mutual_tail.ml > mutual_tail.S
  $ riscv64-linux-gnu-as -march=rv64gc mutual_tail.S -o mutual_tail.o
  $ riscv64-linux-gnu-gcc -nostartfiles mutual_tail.o runtime.o gc.o tuple.o closure.o -o mutual_tail.exe
  $ (ulimit -s 256; qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu max ./mutual_tail.exe)
  1

Will not overflow because of tailrec for closures
  $ cat > unknown.ml <<'EOF'
  > let countdown n =
  >   let step self i =
  >     if i < 1 then 0
  >     else self self (i - 1)
  >   in
  >   step step n
  > in
  > let n = countdown 1000000 in
  > print_int n
  $ ../../compiler.exe unknown.ml > unknown.S
  $ riscv64-linux-gnu-as -march=rv64gc unknown.S -o unknown.o
  $ riscv64-linux-gnu-gcc -nostartfiles unknown.o runtime.o gc.o tuple.o closure.o -o unknown.exe
  $ qemu-riscv64 -L /usr/riscv64-linux-gnu -cpu max ./unknown.exe
  0
