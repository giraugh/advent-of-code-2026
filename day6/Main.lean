import Std
open Std

abbrev Coord := Nat × Nat

inductive Instr where
  | IsAt (coord : Coord)
  | From (delta : Coord) (other : String)
  | Between (a : String) (b : String)

def parseInput (input : String) : Unit := sorry
def solve1 (input : Unit) : Unit := sorry
def solve2 (input : Unit) : Unit := sorry

#eval do return parseInput (<- IO.FS.readFile "sample.txt")

def main : IO Unit := do
  let text <- IO.FS.readFile "input.txt"
  let input := parseInput text
  IO.println s!"P1={solve1 input}"
  IO.println s!"P2={solve2 input}"
  return ()
