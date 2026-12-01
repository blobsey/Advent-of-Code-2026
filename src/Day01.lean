import Std.Data.HashMap.Basic

def main : IO Unit := do
  let input <- IO.FS.readFile "priv/input/Day01.txt"
  let lines := input.splitOn "\n"
  let ids := lines.filterMap String.toNat?

  let freqs : Std.HashMap Nat Nat := ids.foldl (λ freqs x =>
    freqs.insert x (freqs.getD x 0 + 1)
  ) {}

  let sol1 := freqs.toList
    |> (·.mergeSort (λ a b => a.2 >= b.2))
    |> List.take 3
    |> List.map Prod.fst
    |> List.foldl (λ product id => product * id) 1

  IO.println s!"The answer to part 1 is: {sol1}"

  let sol2 := freqs.toList
    |> (·.mergeSort (λ a b => a.2 <= b.2))
    |> List.take 3
    |> List.map Prod.fst
    |> List.foldl (λ product id => product * id) 1

  IO.println s!"The answer to part 2 is: {sol2}"
