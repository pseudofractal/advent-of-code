import Std

def part1 (input : List Nat) : Nat :=
  let (_, total) :=
    input.foldl
      (fun (current, distance) next =>
        let step := (next + 5 - current) % 6 + 1
        (next, distance + step))
      (0, 0)
  total

def part2 (input : List Nat) : Nat :=
  let counts : Std.HashMap Nat Nat :=
    input.foldl (fun map current => map.insert current (map.getD current 0 + 1)) {}
  let order : List Nat := 0 :: (counts.toList.map Prod.fst |>.filter (· != 0)).mergeSort (· >= ·)
  let (_, transition) :=
    order.foldl (fun (curr, dist) next => (next, dist + (next + 5 - curr) % 6)) (0, 0)
  input.length * 6 - order.length * 5 + transition

def main (args : List String) : IO Unit := do
  let filename := args.headD "input.txt"
  let str_input <- IO.FS.readFile filename
  let input : List Nat :=
    (str_input |>.replace "r" "0" |>.replace "o" "1" |>.replace "y" "2" |>.replace "g"
              "3" |>.replace
            "b" "4" |>.replace
          "v" "5") |>.toList |>
      List.filterMap (fun c => c.toString.toNat?)
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"
