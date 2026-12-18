Print int literal 42.

  $ bash run.sh print_int.ml
  42
  $ grep -E 'ml_apply|ml_oom|closure_print_int|li a7, 222' out.S
  [1]
