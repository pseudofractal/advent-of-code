import Std

inductive Button where
  | append (a : Nat)
  | mul (a : Nat)
  | div (a : Nat)
  | replace (a b : String)
  | oct
  | bksp
  deriving Repr, BEq

def parseButton (btn : String) : Option Button := do
  let s ← btn.dropPrefix? "["
  let s ← s.dropSuffix? "]"
  let content := s.toString
  if content == "oct" then
    return .oct
  if content == "bksp" then
    return .bksp
  if let some value := content.dropPrefix? "*" then
    return .mul (← value.toString.toNat?)
  if let some value := content.dropPrefix? "/" then
    return .div (← value.toString.toNat?)
  if content.contains "->" then
    match content.splitOn "->" with
    | [a, b] =>
      return .replace a b
    | _ =>
      none
  return .append (← content.toNat?)

def press (current : Nat) : Button → Nat
  | .append a => if current == 0 then a else s!"{current}{a}".toNat!
  | .mul a => current * a
  | .div a => current / a
  | .replace a b => (toString current).replace a b |>.toNat!
  | .oct => (String.ofList (Nat.toDigits 8 current)).toNat!
  | .bksp => current / 10

def evaluateButtons (buttons : List Button) : Nat :=
  buttons.foldl press 0

def part1 (input : List Button) : Nat :=
  Id.run do
    let mut visited : Std.HashSet Nat := {0}
    let mut new : List Nat := [0]
    for _ in [:3] do
      let mut nextNew : List Nat := []
      for current in new do
        for btn in input do
          let next := press current btn
          if !visited.contains next then
            visited := visited.insert next
            nextNew := next :: nextNew
      new := nextNew
    return visited.fold (init := 0) (. + .)

def part2 (input : List Button) : Nat :=
  Id.run do
    let mut visited : Std.HashSet Nat := {0}
    let mut new : List Nat := [0]
    while !new.isEmpty do
      let mut nextNew : List Nat := []
      for current in new do
        for btn in input do
          let next := press current btn
          if next <= 9999 && !visited.contains next then
            visited := visited.insert next
            nextNew := next :: nextNew
      new := nextNew
    return visited.fold (init := 0) (. + .)

def main (args : List String) : IO Unit := do
  let filename := args.headD "input.txt"
  let inputStr <- IO.FS.readFile filename
  let input := inputStr.splitOn " " |>.filterMap parseButton
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"
