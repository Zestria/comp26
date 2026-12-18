Help does not require an input file, even if other options would conflict.

  $ ../compiler.exe --help > help.txt
  $ cat help.txt
  Usage: compiler [--stop-after parsing|anf|riscv] [-o file|-] [-parsing topdown|menhir] [--glued-keywords] input.ml
    --stop-after parsing|anf|riscv  Stop after the selected stage (default: riscv)
    -o file|-                 Write the result to file or stdout (default: stdout)
    -parsing topdown|menhir  Select parser (default: topdown)
    --glued-keywords        Allow keywords inside words (topdown only)
    -h, --help           Show this help
  $ ../compiler.exe -h > short-help.txt
  $ cmp help.txt short-help.txt
  $ ../compiler.exe -parsing menhir --glued-keywords --help > conflict-help.txt
  $ cmp help.txt conflict-help.txt

Options work before or after the input; the last parser selection wins.

  $ echo 'let x=1' > input.ml
  $ ../compiler.exe --stop-after parsing -parsing topdown input.ml
  Parsed 1 top-level bindings
  $ ../compiler.exe --stop-after parsing input.ml -parsing menhir
  Parsed 1 top-level bindings
  $ echo 'letx=1' > glued.ml
  $ ../compiler.exe --stop-after parsing -parsing menhir glued.ml --glued-keywords -parsing topdown
  Parsed 1 top-level bindings

Parsing reports success, and ANF prints the simplified program. The same text
can go to stdout or a named file.

  $ echo 'let x = f (g (1 + 2))' > stages.ml
  $ ../compiler.exe --stop-after parsing -o - stages.ml
  Parsed 1 top-level bindings
  $ ../compiler.exe --stop-after parsing -o parsed.txt stages.ml
  $ cat parsed.txt
  Parsed 1 top-level bindings
  $ ../compiler.exe stages.ml --stop-after anf -o -
  let anf0 = let anf2 = g 3 in f anf2
  $ ../compiler.exe --stop-after anf stages.ml > stdout.anf
  $ ../compiler.exe --stop-after anf -parsing menhir -o result.anf stages.ml
  $ cmp stdout.anf result.anf

A program that parses but is rejected by ANF can stop after parsing. Errors
leave the output file intact.

  $ echo 'let rec x = 1' > recursive_value.ml
  $ ../compiler.exe --stop-after parsing recursive_value.ml
  Parsed 1 top-level bindings
  $ ../compiler.exe --stop-after anf -o result.anf recursive_value.ml
  let rec requires a function: x
  [1]
  $ cmp stdout.anf result.anf
  $ echo 'let x =' > invalid.ml
  $ ../compiler.exe --stop-after anf -o result.anf invalid.ml
  : parsing error
  [1]
  $ cmp stdout.anf result.anf

Argument errors exit with status 2.

  $ ../compiler.exe --glued-keywords
  missing input file
  [2]
  $ ../compiler.exe -parsing
  missing value for -parsing
  [2]
  $ ../compiler.exe -parsing other input.ml
  unknown parser: other (expected topdown or menhir)
  [2]
  $ ../compiler.exe --stop-after
  missing value for --stop-after
  [2]
  $ ../compiler.exe --stop-after other input.ml
  unknown stage: other (expected parsing, anf or riscv)
  [2]
  $ ../compiler.exe input.ml -o
  missing value for -o
  [2]
  $ ../compiler.exe -o --stop-after anf input.ml
  missing value for -o
  [2]
  $ ../compiler.exe --unknown
  unknown option: --unknown
  [2]
  $ ../compiler.exe input.ml input.ml
  expected one input file
  [2]
  $ ../compiler.exe input.ml -
  expected one input file
  [2]
  $ ../compiler.exe input.ml -- input.ml
  expected one input file
  [2]
  $ ../compiler.exe -- input.ml --help
  expected one input file
  [2]

After --, arguments are filenames rather than options.

  $ echo 'let x=1' > --help
  $ ../compiler.exe --stop-after parsing -- --help
  Parsed 1 top-level bindings
  $ cp input.ml help
  $ ../compiler.exe --stop-after parsing -- help
  Parsed 1 top-level bindings
  $ ../compiler.exe --
  missing input file
  [2]
