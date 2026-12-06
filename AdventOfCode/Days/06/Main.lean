import Std

abbrev Graph :=
  Std.HashMap Nat (List Nat)

def pairs : List α → List (α × α)
  | [] => []
  | x :: xs => xs.map (x, .) ++ pairs xs

def addEdge (g : Graph) (u v : Nat) : Graph :=
  Id.run do
    let mut graph := g
    for (a, b) in [(u, v), (v, u)] do
      let neighbours := graph.getD a []
      if !neighbours.contains b then
        graph := graph.insert a (b :: neighbours)
    return graph

def parseGraph (input : String) : Graph :=
  Id.run do
    let mut graph : Graph := {}
    for line in input.splitOn "\n" do
      if line.isEmpty then
        continue
      match line.splitOn "-" with
      | [lhs, rhs] =>
        let parent := lhs.toNat!
        for child in rhs.splitOn "," do
          graph := addEdge graph parent child.toNat!
      | _ =>
        continue
    return graph

def shortestPath (graph : Graph) (start target : Nat) : List Nat :=
  Id.run do
    let mut parent : Std.HashMap Nat Nat := {}
    let mut visited : Std.HashSet Nat := {start}
    let mut new : List Nat := [start]
    while !new.isEmpty && !visited.contains target do
      let mut nextNew : List Nat := []
      for current in new do
        for next in graph.getD current [] do
          if !visited.contains next then
            visited := visited.insert next
            parent := parent.insert next current
            nextNew := next :: nextNew
      new := nextNew
    let mut path : List Nat := [target]
    let mut current := target
    while current != start do
      match parent.get? current with
      | some node =>
        path := node :: path
        current := node
      | none =>
        break
    return path

def part1 (g : Graph) : Nat :=
  Id.run do
    let corners :=
      g.toList.filterMap fun (node, neighbours) =>
        if neighbours.length == 2 then some node else none
    let allEdges := (pairs corners).map fun (u, v) => shortestPath g u v
    let minLength :=
      allEdges.foldl (fun current path => min current path.length) (allEdges.head!.length)
    let sides := allEdges.filter (·.length == minLength)
    let s₁ := sides.head!
    let (u₁, v₁) := (s₁.head!, s₁.getLast!)
    let s₂ :=
      (sides.find? fun p =>
          let (u₂, v₂) := (p.head!, p.getLast!)
          u₂ != u₁ && u₂ != v₁ && v₂ != u₁ && v₂ != v₁).get!
    let mid₁ := s₁[s₁.length / 2]!
    let mid₂ := s₂[s₂.length / 2]!
    let centerPath := shortestPath g mid₁ mid₂
    return centerPath[centerPath.length / 2]!

def applyOrientation (idx : Nat) (point : Int × Int) : Int × Int :=
  let (x, y) := point
  match idx with
  | 0 => (x, y)
  | 1 => (-x, y)
  | 2 => (x, -y)
  | 3 => (-x, -y)
  | 4 => (y, x)
  | 5 => (-y, x)
  | 6 => (y, -x)
  | _ => (-y, -x)

def buildGrid (graph : Graph) : Std.HashMap Nat (Int × Int) :=
  Id.run do
    let corners :=
      graph.toList.filterMap fun (node, neighbours) =>
        if neighbours.length == 2 then some node else none
    let topLeft := corners.head!
    let rightNeighbour := (graph.getD topLeft []).head!
    let mut visited : Std.HashSet Nat := {topLeft, rightNeighbour}
    let mut topRow : Array Nat := #[topLeft, rightNeighbour]
    let mut current := rightNeighbour
    while (graph.getD current []).length != 2 do
      let next :=
        ((graph.getD current []).find? fun node =>
            !visited.contains node && (graph.getD node []).length <= 3).get!
      visited := visited.insert next
      topRow := topRow.push next
      current := next
    let mut coords : Std.HashMap Nat (Int × Int) := {}
    for x in [:topRow.size] do
      coords := coords.insert topRow[x]! ((x : Int), 0)
    let mut prevRow := topRow
    let mut y : Int := 1
    while true do
      let some first := (graph.getD prevRow[0]! []).find? fun node => !visited.contains node
        | break
      visited := visited.insert first
      let mut row : Array Nat := #[first]
      coords := coords.insert first (0, y)
      for x in [1:prevRow.size] do
        let up := prevRow[x]!
        let left := row[x - 1]!
        let leftNeighbours := graph.getD left []
        let next :=
          ((graph.getD up []).find? fun node =>
              !visited.contains node && leftNeighbours.contains node).get!
        visited := visited.insert next
        row := row.push next
        coords := coords.insert next ((x : Int), y)
      prevRow := row
      y := y + 1
    return coords

def part2 (g : Graph) : String :=
  Id.run do
    let coords := buildGrid g
    let p₁ := coords.getD 1 (0, 0)
    let p₂ := coords.getD 2 (0, 0)
    let p₃ := coords.getD 3 (0, 0)
    let pₜ := coords.getD 2026 (0, 0)
    let t₁ : Int × Int := (47, 30)
    let t₂ : Int × Int := (29, 59)
    let t₃ : Int × Int := (56, 35)
    for idx in [:8] do
      let (x₁, y₁) := applyOrientation idx p₁
      let dx := t₁.1 - x₁
      let dy := t₁.2 - y₁
      let (x₂, y₂) := applyOrientation idx p₂
      let (x₃, y₃) := applyOrientation idx p₃
      if (x₂ + dx, y₂ + dy) == t₂ && (x₃ + dx, y₃ + dy) == t₃ then
        let (xt, yt) := applyOrientation idx pₜ
        return s!"{xt + dx},{yt + dy}"
    return "Not found"

def main (args : List String) : IO Unit := do
  let filename := args.headD "input.txt"
  let inputStr <- IO.FS.readFile filename
  let input := parseGraph inputStr
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"
