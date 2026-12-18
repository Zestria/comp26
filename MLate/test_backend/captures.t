Call the same function with eight captures directly and through a closure.

  $ cat > captures.ml <<'EOF'
  > let make a b c d e f g h =
  >   let add x = a + b + c + d + e + f + g + h + x in
  >   let apply fn = fn 10 in
  >   add 9 + apply add
  > let main = print_int (make 1 2 3 4 5 6 7 8)
  > EOF
  $ bash run.sh captures.ml
  91
