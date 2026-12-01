import Std
open Std

def countElems [BEq α] [Hashable α] (xs : List α) : HashMap α Nat :=
    xs.foldl (fun m x => match m.get? x with
        | none => m.insert x 1
        | some e => m.insert x (e + 1))
    {}

def parseInput (input : String) : List Nat :=
    input.lines.toList.map String.Slice.toNat!

def solve (input : String) (cmp: Nat -> Nat -> Bool) : Nat :=
    let counts :=  parseInput input |> countElems
    counts.toArray.qsort (cmp ·.2 ·.2)
        |>.toList
        |>.take 3
        |>.map (·.1)
        |>.prod

#eval do
    let input <- IO.FS.readFile "input.txt"
    return (solve input (· > ·), solve input (· < ·))
