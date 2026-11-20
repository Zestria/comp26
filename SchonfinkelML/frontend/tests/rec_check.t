# Non-recursive self-reference is rejected before code generation.

  $ cat > bad_fact.ml <<'EOF'
  > let fact n = if n <= 1 then 1 else n * fact (n - 1) in fact 5
  > EOF
  $ ../../compiler.exe --stop-after parsing bad_fact.ml
  recursive use of 'fact' without 'rec'
  [1]

  $ cat > bad_fib.ml <<'EOF'
  > let fib n = if n <= 1 then n else fib (n - 1) + fib (n - 2) in fib 5
  > EOF
  $ ../../compiler.exe --stop-after parsing bad_fib.ml
  recursive use of 'fib' without 'rec'
  [1]

# Recursive bindings are accepted and compile successfully.

  $ cat > good_fact.ml <<'EOF'
  > let rec fact n = if n <= 1 then 1 else n * fact (n - 1) in fact 5
  > EOF
  $ ../../compiler.exe good_fact.ml -o /dev/null

  $ cat > good_fib.ml <<'EOF'
  > let rec fib n = if n <= 1 then n else fib (n - 1) + fib (n - 2) in fib 5
  > EOF
  $ ../../compiler.exe good_fib.ml -o /dev/null

# CPS-style factorial without rec is rejected.

  $ cat > bad_cps_fact.ml <<'EOF'
  > let fact_cps n k = if n <= 1 then k 1 else fact_cps (n - 1) (fun r -> k (n * r))
  > in fact_cps 5 (fun x -> x)
  > EOF
  $ ../../compiler.exe --stop-after parsing bad_cps_fact.ml
  recursive use of 'fact_cps' without 'rec'
  [1]

# CPS-style factorial with rec is accepted.

  $ cat > good_cps_fact.ml <<'EOF'
  > let rec fact_cps n k = if n <= 1 then k 1 else fact_cps (n - 1) (fun r -> k (n * r))
  > in fact_cps 5 (fun x -> x)
  > EOF
  $ ../../compiler.exe --stop-after parsing good_cps_fact.ml -o /dev/null

# Shadowing: inner let rebinds the name, so self-reference is not recursion.

  $ cat > shadow.ml <<'EOF'
  > let f = 1 in let f = f + 1 in f
  > EOF
  $ ../../compiler.exe --stop-after parsing shadow.ml -o /dev/null

# Parameter shadows outer binding, so self-reference inside lambda is not recursion.

  $ cat > param_shadow.ml <<'EOF'
  > let f = fun f -> f 1 in f
  > EOF
  $ ../../compiler.exe --stop-after parsing param_shadow.ml -o /dev/null
