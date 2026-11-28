
import Std

def part1 (_input : String) : Nat :=
  0

def part2 (_input : String) : Nat :=
  0

def main (args : List String) : IO Unit := do
  let filename := args.headD "input.txt"
  let input <-  IO.FS.readFile filename
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"
