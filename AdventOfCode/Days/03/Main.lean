import Std

def parseGrid (input : String) : Array (Array Bool) :=
  input.splitOn "\n" |>.map (fun line => line.toList.map (. == '#') |>.toArray) |>.toArray

def checkSquare (grid : Array (Array Bool)) (r c d : Nat) : Nat :=
  if r + d < grid.size && c + d < grid[r]!.size then
    if grid[r + d]![c]! && grid[r + d]![c + d]! then 1 else 0
  else 0

def part1 (input : Array (Array Bool)) : Nat :=
  Id.run do
    let mut count := 0
    for r in [0:input.size] do
      let row := input[r]!
      let width := row.size
      for c in [0:width] do
        if row[c]! then
          for c2 in [c + 1:width] do
            if row[c2]! then
              let d := c2 - c
              count := count + checkSquare input r c d
    return count

def part2 (input : Array (Array Bool)) : Nat :=
  Id.run do
    let height := input.size
    let mut count := 0
    for r in [0:height] do
      let row := input[r]!
      let width := row.size
      for c in [0:width] do
        if row[c]! then
          for r2 in [r:height] do
            let row2 := input[r2]!
            let dr := r2 - r
            if c >= dr then
              for c2 in [c + 1:width] do
                if row2[c2]! then
                  let dc := c2 - c
                  if r + dr + dc < height then
                    if input[r + dc]![c - dr]! && input[r + dr + dc]![c + dc - dr]! then
                      count := count + 1
    return count

def main (args : List String) : IO Unit := do
  let filename := args.headD "input.txt"
  let input_str <- IO.FS.readFile filename
  let input := parseGrid input_str
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"
