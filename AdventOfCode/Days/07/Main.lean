import Std

abbrev Coord :=
  Int × Int

instance : Add Coord where
  add c₁ c₂ := (c₁.1 + c₂.1, c₁.2 + c₂.2)

instance : Sub Coord where
  sub c₁ c₂ := (c₁.1 - c₂.1, c₁.2 - c₂.2)

namespace Coord

def mid (c₁ c₂ : Coord) : Coord :=
  let s := c₁ + c₂
  (s.1 / 2, s.2 / 2)

def reflect (c p : Coord) : Coord :=
  c + c - p

end Coord

inductive Instruction where
  | at (pos : Coord)
  | offset (Δ : Coord) (base : String)
  | midpoint (left right : String)
  deriving Repr

structure Graph where
  instructions : Array (String × Instruction) := #[]
  parents : Std.HashMap String (String × Coord) := {}

namespace Graph

private abbrev Point :=
  String × Coord

private def origin : String :=
  "ORIGIN"

partial def findRoot (g : Graph) (label : String) : Point :=
  match g.parents[label]? with
  | none => (label, (0, 0))
  | some (parent, Δ) =>
    let (root, parentΔ) := findRoot g parent
    (root, parentΔ + Δ)

def merge (g : Graph) (a b : String) (Δ : Coord) : Graph × Bool :=
  let (r₁, o₁) := findRoot g a
  let (r₂, o₂) := findRoot g b
  if r₁ = r₂ then (g, false)
  else ({ g with parents := g.parents.insert r₁ (r₂, (o₂ + Δ) - o₁) }, true)

private def parseInt (s : String) : Option Int :=
  (if s.startsWith "+" then s.drop 1 else s).toInt?

private def parseCoord (s : String) : Option Coord :=
  match s.splitOn "," with
  | [x, y] =>
    match parseInt x, parseInt y with
    | some x, some y => some (x, y)
    | _, _ => none
  | _ => none

private def parseLine (line : String) : Option (String × Instruction) :=
  match line.splitOn " " with
  | [label, "is", "at", c] => (parseCoord c).map fun p => (label, .at p)
  | [label, "is", Δ, "from", base] => (parseCoord Δ).map fun d => (label, .offset d base)
  | [label, "is", "between", l, "and", r] => some (label, .midpoint l r)
  | _ => none

def fromInput (input : String) : Graph :=
  Id.run do
    let mut g : Graph := {}
    for line in input.splitOn "\n" do
      if let some entry := parseLine line then
        g := { g with instructions := g.instructions.push entry }
    return g

def solve (graph : Graph) : Graph :=
  Id.run do
    let mut g := graph
    let mut midpoints : Array (String × String × String) := #[]
    for (label, instr) in g.instructions do
      match instr with
      | .at pos =>
        g := (g.merge label origin pos).1
      | .offset Δ base =>
        g := (g.merge label base Δ).1
      | .midpoint l r =>
        midpoints := midpoints.push (label, l, r)
    let mut changed := true
    while changed do
      changed := false
      let mut byEndRoots : Std.HashMap (String × String) (String × Coord) := {}
      let mut byMidEndRoot : Std.HashMap (String × String) (String × Coord) := {}
      for (m, l, r) in midpoints do
        let (rM, oM) := g.findRoot m
        let (rL, oL) := g.findRoot l
        let (rR, oR) := g.findRoot r
        if rL = rR ∧ rM ≠ rL then
          let (g', ok) := g.merge m rL (Coord.mid oL oR)
          g := g';
          changed := changed || ok
          continue
        else if rM = rL ∧ rR ≠ rM then
          let (g', ok) := g.merge r rM (Coord.reflect oM oL)
          g := g';
          changed := changed || ok
          continue
        else if rM = rR ∧ rL ≠ rM then
          let (g', ok) := g.merge l rM (Coord.reflect oM oR)
          g := g';
          changed := changed || ok
          continue
        if rM = rL ∧ rL = rR then
          continue
        let endKey := if rL ≤ rR then (rL, rR) else (rR, rL)
        let endSum := oL + oR
        if let some (m', sum') := byEndRoots[endKey]? then
          let diff := endSum - sum'
          let (g', ok) := g.merge m m' (diff.1 / 2, diff.2 / 2)
          g := g';
          changed := changed || ok
        else
          byEndRoots := byEndRoots.insert endKey (m, endSum)
        let refL := Coord.reflect oM oL
        if let some (r', ref') := byMidEndRoot[(rM, rL)]? then
          let (g', ok) := g.merge r r' (refL - ref')
          g := g';
          changed := changed || ok
        else
          byMidEndRoot := byMidEndRoot.insert (rM, rL) (r, refL)
        let refR := Coord.reflect oM oR
        if let some (l', ref') := byMidEndRoot[(rM, rR)]? then
          let (g', ok) := g.merge l l' (refR - ref')
          g := g';
          changed := changed || ok
        else
          byMidEndRoot := byMidEndRoot.insert (rM, rR) (l, refR)
    return g

def coordOf? (g : Graph) (label : String) : Option Coord :=
  let (r, o) := g.findRoot label
  let (r₀, o₀) := g.findRoot origin
  if r = r₀ then some (o - o₀) else none

end Graph

def buildGraph (input : String) : Graph :=
  (Graph.fromInput input).solve

private def formatCoord (g : Graph) (label : String) : String :=
  match g.coordOf? label with
  | some (x, y) => s!"{x},{y}"
  | none => "Unsolved"

def part1 (g : Graph) : String :=
  formatCoord g "SHOVEL"

def part2 (g : Graph) : String :=
  formatCoord g "X"

def main (args : List String) : IO Unit := do
  let filename := args.headD "examples/02.txt"
  let inputString ← IO.FS.readFile filename
  let input := buildGraph inputString
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"
