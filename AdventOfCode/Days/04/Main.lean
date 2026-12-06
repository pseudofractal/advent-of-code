import Std

def isValidPeriod (chars : Array Char) (p : Nat) : Bool :=
  Id.run do
    for col in [0:p] do
      let mut expected : Option Char := none
      let mut idx := col
      while idx < chars.size do
        let ch := chars[idx]!
        if ch != '?' then
          match expected with
          | none =>
            expected := some ch
          | some exp =>
            if ch != exp then
              return false
        idx := idx + p
    return true

def minInstructions (line : String) : Nat :=
  Id.run do
    let chars := line.toList.toArray
    let n := chars.size
    if n == 0 then
      return 0
    for p in [1:n] do
      if isValidPeriod chars p then
        return p
    return n

def part1 (input : String) : Nat :=
  input.splitOn "\n" |>.filter (!·.isEmpty) |>.foldl (fun acc line => acc + minInstructions line) 0

def part2 (input : String) : Nat :=
  let joined := input.replace "\n" ""
  minInstructions joined

def main (args : List String) : IO Unit := do
  let filename := args.headD "input.txt"
  let input <- IO.FS.readFile filename
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"
