import Std
open Std

def List.chunks (n : Nat) (l : List α) : List (List α) :=
  if 0 < n ∧ 0 < l.length then
    l.take n :: (l.drop n).chunks n
  else
    []
  termination_by l.length

inductive Col where
  | r | o | y | g | b | v
  deriving Repr, BEq, Inhabited

inductive ColPatt where
  | exact (col : Col)
  | any
  deriving Repr, Inhabited

def ColPatt.ofChar! : (c : Char) -> ColPatt
  | 'r' => .exact Col.r
  | 'o' => .exact Col.o
  | 'y' => .exact Col.y
  | 'g' => .exact Col.g
  | 'b' => .exact Col.b
  | 'v' => .exact Col.v
  | '?' => .any
  | c => panic! s!"Invalid barcode el char {repr c}"

instance : BEq ColPatt where
  beq a b := match (a, b) with
    | (.any, _) => true
    | (_, .any) => true
    | (.exact c1, .exact c2) => c1 == c2

abbrev Barcode := List ColPatt

def Barcode.ofString! (input : String) : Barcode :=
  input.chars.toList.map ColPatt.ofChar!

def parseInput (input : String) : List Barcode :=
  input.lines.map (Barcode.ofString! ∘ String.Slice.toString) |>.toList

-- Barcodes match even if not same length
-- as long as each corresponding element matches
def Barcode.matches (a b : Barcode) : Bool :=
  List.zip a b
    |>.all (fun (c1, c2) => c1 == c2)

-- Take a barcode and instructions which match it
-- and return new instructions where any ? placeholders
-- have been replaced with concrete values where applicable
def Barcode.calcifyInstr (b instr : Barcode) : Barcode :=
  List.zip b instr
    |>.map (fun (be, ie) => match (be, ie) with
      | (.exact c, .any) => .exact c
      | (_, e) => e
    )

-- Check if some pattern can fully represent the barcode
-- to do so, we split up the barcode into chunks that are `instr` long
--  (dropping any that are too short)
-- then, the barcode has to match each chunk
-- a ? will match a chunk but then calcify after doing so,
-- potentially becoming a concrete value
def Barcode.instrValid (b instr : Barcode) : Bool :=
  b.chunks instr.length
    |>.allM (m := StateM Barcode) (fun chunk => do
      let currInstr <- get
      if Barcode.matches chunk currInstr then
        set (Barcode.calcifyInstr chunk currInstr)
        pure true
      else
        pure false
    )
    |>.run' instr

-- find the sublist that is a valid instruction for the rest
-- and return its length
def Barcode.instrLen (b : Barcode) : Nat :=
  List.range (b.length + 1)
    |>.drop 1 -- skip 0
    |>.find? (fun i => Barcode.instrValid b (b.take i))
    |> fun x => match x with
      | some x => x
      | none => panic! s!"Could not find instrs to match barcode {repr b}"

def solve1 (input : List Barcode) : Nat :=
  input.map Barcode.instrLen |>.sum

def solve2 (input : List Barcode) : Nat :=
  solve1 [input.flatten]

def main : IO Unit := do
  let text <- IO.FS.readFile "input.txt"
  let input := parseInput text
  IO.println s!"P1={solve1 input}"
  IO.println s!"P2={solve2 input}"
  return ()
