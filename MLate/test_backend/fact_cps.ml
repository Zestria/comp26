let rec fact n acc k = if n < 1 then k acc else fact (n - 1) (n * acc) k
let main = print_int (fact 5 1 (fun x -> x))
