import Std

abbrev Grid := Array (Array Char)

/-- A grid step as (row offset, column offset). -/
abbrev Step := Int × Int

def north : Step := (-1, 0)
def south : Step := (1, 0)
def east : Step := (0, 1)
def west : Step := (0, -1)

def allDirections : List Step := [north, south, east, west]

def opposite (step : Step) : Step :=
  (-step.1, -step.2)

/-- The directions a shape connects to, or `none` if the tile is not a trace. -/
def connections? : Char → Option (List Step)
  | '|' => some [north, south]
  | '-' => some [east, west]
  | 'F' => some [south, east]
  | '7' => some [south, west]
  | 'L' => some [north, east]
  | 'J' => some [north, west]
  | _ => none

def basePrintMicroseconds : Char → Nat
  | '|' => 2
  | '-' => 3
  | 'F' => 5
  | '7' => 7
  | 'L' => 11
  | 'J' => 13
  | _ => 0

def cellAt? (grid : Grid) (row col : Int) : Option Char :=
  if row < 0 ∨ col < 0 then
    none
  else
    grid[row.toNat]? >>= fun line => line[col.toNat]?

/-- Whether the tile at `(row, col)` may take `shape`, judged only by the neighbour in direction `step`.
A tile must connect to a neighbour exactly when that neighbour connects back to it.
Obstructions and the board edge never connect, and undamaged neighbours without a known shape do not constrain it. -/
def neighbourAllows (grid : Grid) (row col : Int) (shape : Char) (step : Step) : Bool :=
  let shapeConnects := ((connections? shape).getD []).contains step
  match cellAt? grid (row + step.1) (col + step.2) with
  | none => !shapeConnects
  | some '#' => !shapeConnects
  | some neighbour =>
    match connections? neighbour with
    | some neighbourConnects => neighbourConnects.contains (opposite step) == shapeConnects
    | none => true

def candidateShapes (grid : Grid) (row col : Int) : List Char :=
  ['|', '-', 'F', '7', 'L', 'J'].filter fun shape =>
    allDirections.all fun step => neighbourAllows grid row col shape step

def setCell (grid : Grid) (row col : Nat) (value : Char) : Grid :=
  grid.modify row (·.set! col value)

/-- One pass over the board. Returns the updated board and whether any damaged tile was fixed. -/
def deduceOnce (grid : Grid) : Grid × Bool := Id.run do
  let mut current := grid
  let mut changed := false
  for rowIndex in [0:current.size] do
    for colIndex in [0:current[rowIndex]!.size] do
      if current[rowIndex]![colIndex]! == '.' then
        match candidateShapes current rowIndex colIndex with
        | [onlyShape] =>
          current := setCell current rowIndex colIndex onlyShape
          changed := true
        | _ => pure ()
  return (current, changed)

/-- Repeats `deduceOnce` until no damaged tile can be fixed any further. -/
partial def deduceAll (grid : Grid) : Grid :=
  let (next, changed) := deduceOnce grid
  if changed then deduceAll next else grid

/-- Total print time of every trace, where a tile at row `r` and column `c` (both from 0)
has position factor `1 + r + 1000 * c`. -/
def totalPrintMicroseconds (grid : Grid) : Nat := Id.run do
  let mut total := 0
  for rowIndex in [0:grid.size] do
    for colIndex in [0:grid[rowIndex]!.size] do
      let tile := grid[rowIndex]![colIndex]!
      let positionFactor := 1 + rowIndex + 1000 * colIndex
      total := total + basePrintMicroseconds tile * positionFactor
  return total

/-- Positions `(row, col)` of every damaged tile, in reading order. -/
def damagedTiles (grid : Grid) : List (Nat × Nat) := Id.run do
  let mut damaged := []
  for rowIndex in [0:grid.size] do
    for colIndex in [0:grid[rowIndex]!.size] do
      if grid[rowIndex]![colIndex]! == '.' then
        damaged := (rowIndex, colIndex) :: damaged
  return damaged.reverse

/-- Positions `(row, col)` of every trace tile. -/
def traceTiles (grid : Grid) : List (Int × Int) := Id.run do
  let mut traces := []
  for rowIndex in [0:grid.size] do
    for colIndex in [0:grid[rowIndex]!.size] do
      if (connections? grid[rowIndex]![colIndex]!).isSome then
        traces := ((rowIndex : Int), (colIndex : Int)) :: traces
  return traces

/-- The tiles that the trace at `(row, col)` connects to. -/
def connectedTiles (grid : Grid) (row col : Int) : List (Int × Int) :=
  ((cellAt? grid row col >>= connections?).getD []).map fun step => (row + step.1, col + step.2)

/-- The tiles reachable from the frontier by following trace connections, including the visited ones. -/
partial def reachableTiles (grid : Grid) (frontier : List (Int × Int)) (visited : Std.HashSet (Int × Int)) : Std.HashSet (Int × Int) :=
  match frontier with
  | [] => visited
  | (row, col) :: rest =>
    let unvisited := (connectedTiles grid row col).filter fun tile => !visited.contains tile
    reachableTiles grid (unvisited ++ rest) (unvisited.foldl (fun seen tile => seen.insert tile) visited)

/-- Whether the loop through `tile` has no open end, i.e. no trace on it connects to a damaged tile. -/
def isClosedLoopThrough (grid : Grid) (tile : Int × Int) : Bool :=
  let loop := reachableTiles grid [tile] ((∅ : Std.HashSet (Int × Int)).insert tile)
  let hasOpenEnd := loop.toList.any fun (row, col) =>
    (connectedTiles grid row col).any fun neighbour => cellAt? grid neighbour.1 neighbour.2 == some '.'
  !hasOpenEnd

/-- Whether all traces form one closed loop. Adjacent traces agree on their connections, so every trace has exactly two connected neighbours and the traces split into loops; one loop means the walk from any trace reaches all of them. -/
def formsSingleLoop (grid : Grid) : Bool :=
  match traceTiles grid with
  | [] => false
  | traces@(start :: _) =>
    let reached := reachableTiles grid [start] ((∅ : Std.HashSet (Int × Int)).insert start)
    reached.size == traces.length

/-- Searches the possible shapes of the damaged tiles for a board whose traces form one loop.
`damagedBefore` lists the damaged tiles of the parent board, so that a loop closed by this step
can be rejected early: while damaged tiles remain, a closed loop can never include them all.
Returns the first valid board found, or `none` if no shape assignment works. -/
partial def repairToSingleLoop (grid : Grid) (damagedBefore : List (Nat × Nat)) : Option Grid :=
  let deduced := deduceAll grid
  let remaining := damagedTiles deduced
  let fixedHere := damagedBefore.filter fun (row, col) => deduced[row]![col]! != '.'
  let someTileIsImpossible := remaining.any fun (row, col) => (candidateShapes deduced row col).isEmpty
  let closesEarlyLoop := fixedHere.any fun (row, col) => isClosedLoopThrough deduced ((row : Int), (col : Int))
  if someTileIsImpossible || (!remaining.isEmpty && closesEarlyLoop) then
    none
  else
    match remaining with
    | [] => if formsSingleLoop deduced then some deduced else none
    | (row, col) :: _ =>
      (candidateShapes deduced row col).findSome? fun shape =>
        repairToSingleLoop (setCell deduced row col shape) remaining

def parseGrid (input : String) : Grid :=
  let lines := input.splitOn "\n" |>.filter fun line => !line.isEmpty
  lines.map (fun line => line.toList.toArray) |>.toArray

def part1 (input : String) : Nat :=
  totalPrintMicroseconds (deduceAll (parseGrid input))

def part2 (input : String) : Option Nat :=
  let grid := parseGrid input
  (repairToSingleLoop grid (damagedTiles grid)).map totalPrintMicroseconds

def main (args : List String) : IO Unit := do
  let filename := args.headD "input.txt"
  let input <- IO.FS.readFile filename
  IO.println s!"Part 1: {part1 input}"
  match part2 input with
  | some total => IO.println s!"Part 2: {total}"
  | none => throw <| IO.userError "No assignment of the damaged tiles forms a single loop."
