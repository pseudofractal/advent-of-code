import Std

abbrev Coord :=
  Int × Int

namespace Coord

def add (first second : Coord) : Coord :=
  (first.1 + second.1, first.2 + second.2)

def sub (first second : Coord) : Coord :=
  (first.1 - second.1, first.2 - second.2)

def midpoint (first second : Coord) : Coord :=
  ((first.1 + second.1) / 2, (first.2 + second.2) / 2)

def reflect (center point : Coord) : Coord :=
  (2 * center.1 - point.1, 2 * center.2 - point.2)

end Coord

inductive Instruction where
  | at (position : Coord)
  | offset (delta : Coord) (baseLabel : String)
  | midpoint (leftLabel rightLabel : String)
  deriving Repr

abbrev StringField :=
  Std.HashMap Coord (List String)

structure Graph where
  instructions : Array (String × Instruction) := #[]
  labels : Std.HashSet String := {}
  parents : Std.HashMap String (String × Coord) := {}

namespace Graph

private def originLabel : String :=
  "__ORIGIN__"

partial def findRoot (graph : Graph) (label : String) : String × Coord :=
  match graph.parents[label]? with
  | none => (label, (0, 0))
  | some (parentLabel, offsetFromParent) =>
    let (rootLabel, parentOffsetFromRoot) := findRoot graph parentLabel
    (rootLabel, Coord.add parentOffsetFromRoot offsetFromParent)

def mergeClusters (graph : Graph) (targetLabel baseLabel : String) (delta : Coord) : Graph × Bool :=
  let (targetRoot, targetOffset) := findRoot graph targetLabel
  let (baseRoot, baseOffset) := findRoot graph baseLabel
  if targetRoot == baseRoot then (graph, false)
  else
    let rootOffset := Coord.sub (Coord.add baseOffset delta) targetOffset
    ({ graph with parents := graph.parents.insert targetRoot (baseRoot, rootOffset) }, true)

private def parseInt (input : String) : Option Int :=
  let cleaned := if input.startsWith "+" then input.drop 1 else input
  cleaned.toInt?

private def parseCoordinate (input : String) : Option Coord :=
  match input.splitOn "," with
  | [xText, yText] =>
    match parseInt xText, parseInt yText with
    | some x, some y => some (x, y)
    | _, _ => none
  | _ => none

private def parseInstruction (line : String) : Option (String × Instruction) :=
  match line.splitOn " " with
  | [targetLabel, "is", "at", coordText] =>
    (parseCoordinate coordText).map fun coord => (targetLabel, .at coord)
  | [targetLabel, "is", deltaText, "from", baseLabel] =>
    (parseCoordinate deltaText).map fun delta => (targetLabel, .offset delta baseLabel)
  | [targetLabel, "is", "between", leftLabel, "and", rightLabel] =>
    some (targetLabel, .midpoint leftLabel rightLabel)
  | _ => none

def fromInput (input : String) : Graph :=
  Id.run do
    let mut graph : Graph := {}
    for line in input.splitOn "\n" do
      if let some (targetLabel, instruction) := parseInstruction line then
        let mut updatedLabels := graph.labels.insert targetLabel
        match instruction with
        | .at _ =>
          ()
        | .offset _ baseLabel =>
          updatedLabels := updatedLabels.insert baseLabel
        | .midpoint leftLabel rightLabel =>
          updatedLabels := (updatedLabels.insert leftLabel).insert rightLabel
        graph :=
          { graph with
            instructions := graph.instructions.push (targetLabel, instruction)
            labels := updatedLabels }
    return graph

def solve (graph : Graph) : Graph :=
  Id.run do
    let mut currentGraph := graph
    let mut midpointRules : Array (String × String × String) := #[]
    for (targetLabel, instruction) in currentGraph.instructions do
      match instruction with
      | .at position =>
        currentGraph := (currentGraph.mergeClusters targetLabel originLabel position).1
      | .offset delta baseLabel =>
        currentGraph := (currentGraph.mergeClusters targetLabel baseLabel delta).1
      | .midpoint leftLabel rightLabel =>
        midpointRules := midpointRules.push (targetLabel, leftLabel, rightLabel)
    let mut midpointByEndpoints : Std.HashMap (String × String) String := {}
    let mut endpointByMidAndOther : Std.HashMap (String × String) String := {}
    for (midLabel, leftLabel, rightLabel) in midpointRules do
      let endpointPair :=
        if leftLabel <= rightLabel then (leftLabel, rightLabel) else (rightLabel, leftLabel)
      match midpointByEndpoints[endpointPair]? with
      | some existingMid =>
        currentGraph := (currentGraph.mergeClusters midLabel existingMid (0, 0)).1
      | none =>
        midpointByEndpoints := midpointByEndpoints.insert endpointPair midLabel
      match endpointByMidAndOther[(midLabel, leftLabel)]? with
      | some existingRight =>
        currentGraph := (currentGraph.mergeClusters rightLabel existingRight (0, 0)).1
      | none =>
        endpointByMidAndOther := endpointByMidAndOther.insert (midLabel, leftLabel) rightLabel
      match endpointByMidAndOther[(midLabel, rightLabel)]? with
      | some existingLeft =>
        currentGraph := (currentGraph.mergeClusters leftLabel existingLeft (0, 0)).1
      | none =>
        endpointByMidAndOther := endpointByMidAndOther.insert (midLabel, rightLabel) leftLabel
    let mut madeProgress := true
    while madeProgress do
      madeProgress := false
      for (midLabel, leftLabel, rightLabel) in midpointRules do
        let (midRoot, midOffset) := currentGraph.findRoot midLabel
        let (leftRoot, leftOffset) := currentGraph.findRoot leftLabel
        let (rightRoot, rightOffset) := currentGraph.findRoot rightLabel
        if leftRoot == rightRoot && midRoot != leftRoot then
          let (nextGraph, didMerge) :=
            currentGraph.mergeClusters midLabel leftRoot (Coord.midpoint leftOffset rightOffset)
          currentGraph := nextGraph
          madeProgress := madeProgress || didMerge
        else if midRoot == leftRoot && rightRoot != midRoot then
          let (nextGraph, didMerge) :=
            currentGraph.mergeClusters rightLabel midRoot (Coord.reflect midOffset leftOffset)
          currentGraph := nextGraph
          madeProgress := madeProgress || didMerge
        else if midRoot == rightRoot && leftRoot != midRoot then
          let (nextGraph, didMerge) :=
            currentGraph.mergeClusters leftLabel midRoot (Coord.reflect midOffset rightOffset)
          currentGraph := nextGraph
          madeProgress := madeProgress || didMerge
    return currentGraph

def coordinateOf? (graph : Graph) (label : String) : Option Coord :=
  let (labelRoot, labelOffset) := graph.findRoot label
  let (originRoot, originOffset) := graph.findRoot originLabel
  if labelRoot == originRoot then some (Coord.sub labelOffset originOffset) else none

def toStringField (graph : Graph) : StringField :=
  Id.run do
    let mut field : StringField := {}
    for label in graph.labels.toList do
      if let some coord := graph.coordinateOf? label then
        let existingLabels := field[coord]?.getD []
        field := field.insert coord (label :: existingLabels)
    return field

end Graph

def buildGraph (input : String) : Graph :=
  (Graph.fromInput input).solve

def part1 (graph : Graph) : String :=
  match graph.coordinateOf? "X" with
  | some (x, y) => s!"{x},{y}"
  | none => "Unsolved"

def part2 (graph : Graph) : String :=
  let field := graph.toStringField
  let overlaps := field.toList.filter fun (_, labels) => labels.length > 1
  s!"{overlaps.length}"

def main (args : List String) : IO Unit := do
  let filename := args.headD "examples/02.txt"
  let inputString ← IO.FS.readFile filename
  let graph := buildGraph inputString
  IO.println s!"Part 1: {part1 graph}"
  IO.println s!"Part 2: {part2 graph}"
