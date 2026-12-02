-- A waypoint value
-- (effectively nat mod 6)
structure Waypoint where
  val : Fin 6
  deriving Repr, DecidableEq, Inhabited

instance : Add Waypoint := ⟨ (⟨·.val + ·.val⟩) ⟩

namespace Waypoint
  @[match_pattern] abbrev r : Waypoint := ⟨0⟩
  @[match_pattern] abbrev o : Waypoint := ⟨1⟩
  @[match_pattern] abbrev y : Waypoint := ⟨2⟩
  @[match_pattern] abbrev g : Waypoint := ⟨3⟩
  @[match_pattern] abbrev b : Waypoint := ⟨4⟩
  @[match_pattern] abbrev v : Waypoint := ⟨5⟩

  def ofChar? : Char -> Option Waypoint
    | 'r' => some Waypoint.r
    | 'o' => some Waypoint.o
    | 'y' => some Waypoint.y
    | 'g' => some Waypoint.g
    | 'b' => some Waypoint.b
    | 'v' => some Waypoint.v
    | _ => none

  def ofChar! (c: Char) : Waypoint :=
    match Waypoint.ofChar? c with
      | some i => i
      | none => panic! s!"Invalid waypoint {c}"

  def ofPos (p : Nat) : Waypoint :=
    ⟨Fin.ofNat 6 p⟩

end Waypoint

def parseInput (input : String) : List Waypoint :=
  input.trimAsciiEnd.chars.toList.map Waypoint.ofChar!

def distToWp (pos : Waypoint) (wp: Waypoint) : Nat :=
  let o: Int := pos.val
  let w: Int := wp.val
  let d := w - o
  if d <= 0 then
    (6 - -d).toNat
  else
    d.toNat

def totalDist (instrs : List Waypoint) : Nat :=
  instrs.foldl (fun p i => p + distToWp (.ofPos p) i) 0

-- find how far the instrs take us as-is
def solve1 (input : List Waypoint) : Nat :=
  totalDist input

-- find how far the instrs can take us if we are allowed to rearrange them
def solve2 (input : List Waypoint) : Nat :=
  totalDist (input.mergeSort (distToWp ⟨0⟩ · >= distToWp ⟨0⟩ ·))

#eval do
  let text <- IO.FS.readFile "input.txt"
  let input := parseInput text
  return (solve1 input, solve2 input)

section Test
  open Waypoint

  #guard distToWp r o == 1
  #guard distToWp r y == 2
  #guard distToWp r v == 5
  #guard distToWp r r == 6
  #guard distToWp o r == 5

  #guard solve1 [o, b, b, v, b] == 16
  #guard solve2 [r, y, b, r, y, b] == 32
  #guard solve2 [g, r, o, o, v, y, y, o, y, o] == 55
end Test
