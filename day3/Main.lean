import Std
open Std

abbrev Coord := (Nat × Nat)

def Float.toNat? (f : Float) : Option Nat :=
  if f < 0.0 || f.floor != f then
    none
  else
    some f.round.toUInt64.toNat

structure Forest where
  trees: List Coord
  lastX: Nat
  lastY: Nat
  deriving Repr

def Forest.offDiagCornerPoints' (a b : Coord) : Option (List Coord) :=
  let delta := (b.1.toFloat - a.1.toFloat, b.2.toFloat - a.2.toFloat)
  let deltah := (delta.1 / 2, delta.2 / 2)
  let mid := (a.1.toFloat + deltah.1, a.2.toFloat + deltah.2)
  do
    let c := (<- (mid.1 + deltah.2).toNat?, <- (mid.2 - deltah.1).toNat?)
    let d := (<- (mid.1 - deltah.2).toNat?, <- (mid.2 + deltah.1).toNat?)
    [c, d]

def Forest.offDiagCornerPoints (a b : Coord) : List Coord :=
  (b.1, a.2) :: (a.1, b.2) :: []

def parseInput (input : String) : Forest :=
  let trees := input.trimAsciiEnd.lines.toList.zipIdx.flatMap (fun (line, y) => 
    line.chars.toList.mapIdx (fun x c => if c == '#' then some (x, y) else none)
  ) |>.reduceOption
  let lastX := (·.1) <$> trees |>.max?.getD 0
  let lastY := (·.2) <$> trees |>.max?.getD 0
  { trees, lastX, lastY } 

def Forest.diagFrom (forest : Forest) (coord : Coord) : List Coord :=
  if coord.1 >= forest.lastX ∨ coord.2 >= forest.lastY then
    []
  else
      let next := (coord.1 + 1, coord.2 + 1)
      next :: forest.diagFrom next
  termination_by forest.lastX - coord.1
  decreasing_by omega

def Forest.countSquaresFrom (forest : Forest) (ca : Coord) : Nat :=
  forest.diagFrom ca
    -- Only keep where the opposite corner has a tree
    |>.filter (fun cb => forest.trees.contains cb)

    -- and where the other corners have trees too
    |>.filter (fun cb =>
      Forest.offDiagCornerPoints ca cb
        |>.all (fun cx => forest.trees.contains cx)
      )

    |>.length

def Forest.rotSquaresFrom (forest : Forest) (ca : Coord) : List (Coord × Coord) :=
  forest.trees
    -- Only consider trees to the SE of us
    |>.filter (fun cb => cb.1 >= ca.1 && cb.2 >= ca.2 && ca != cb && ca.1 != cb.1)

    -- and where the other corners have trees too
    |>.filterMap (fun cb => do
      let corners <- Forest.offDiagCornerPoints' ca cb
      let valid := corners.all (fun cx => forest.trees.contains cx)
      if valid then
        some (ca, cb)
      else
        none
    )

def solve1 (input : Forest) : Nat :=
  input.trees.map input.countSquaresFrom |>.sum

def solve2 (input : Forest) : Nat :=
  input.trees.flatMap input.rotSquaresFrom |>.length

def main : IO Unit := do
  let text <- IO.FS.readFile "input.txt"
  let input := parseInput text
  IO.println s!"P1={solve1 input}"
  IO.println s!"P2={solve2 input}"
  return ()
