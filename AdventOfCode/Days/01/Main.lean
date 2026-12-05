import Std

def part1 (input : String) : Nat :=
  let nums : List Nat := input.splitOn "\n" |> List.filterMap String.toNat?
  let counts : Std.HashMap Nat Nat := nums.foldl (fun map n => map.insert n (map.getD n 0 + 1)) {}
  counts.toList.mergeSort (fun k₁ k₂ => k₁.2 >= k₂.2) |> List.take 3 |> List.map Prod.fst |>
    List.foldl (· * ·) 1

def part2 (input : String) : Nat :=
  let nums : List Nat := input.splitOn "\n" |> List.filterMap String.toNat?
  let counts : Std.HashMap Nat Nat := nums.foldl (fun map n => map.insert n (map.getD n 0 + 1)) {}
  counts.toList.mergeSort (fun k₁ k₂ => k₁.2 <= k₂.2) |> List.take 3 |> List.map Prod.fst |>
    List.foldl (· * ·) 1

def main (args : List String) : IO Unit := do
  let filename := args.headD "input.txt"
  let input <- IO.FS.readFile filename
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"
