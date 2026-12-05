import Std
open Std

inductive Button where 
  | Append (dig : Nat)
  | MulBy (dig : Nat)
  | DivBy (dig : Nat)
  | Replace (a b : Nat)
  | Octal
  | Backspace
  deriving Repr, BEq, Inhabited

-- I want `nom` ;(
def Button.ofString! (input : String) : Button :=
  let bare := input.drop 1 |>.dropEnd 1
  match bare.chars.toList with
    | [] => panic! s!"Invalid empty button"
    | ['o', 'c', 't'] => .Octal
    | ['b', 'k', 's', 'p'] => .Backspace
    | '*' :: cs => .MulBy (String.ofList cs |>.toNat!)
    | '/' :: cs => .DivBy (String.ofList cs |>.toNat!)
    | c :: cs =>
      if Char.isDigit c then
        let cv := String.ofList [c] |>.toNat!
        match cs with
        | [] => .Append cv
        | '-' :: es =>
            let ov := String.ofList (es.drop 1) |>.toNat!
            .Replace cv ov
        | _ => panic! s!"Invalid button {repr input}"
      else
        panic! s!"Invalid button {repr input}"


def parseInput (input : String) : List Button := 
  input.trimAsciiEnd.split Char.isWhitespace
    |>.map (Button.ofString! ∘ String.Slice.toString)
    |>.toList

structure Microwave where
  val : Nat
  deriving Repr, DecidableEq, Inhabited, Hashable

namespace Microwave

  def s (m : Microwave) : String :=
    Nat.toDigits 10 m.val |> String.ofList

  def ofString! (s : String) : Microwave :=
    match s.toNat? with
      | some x => ⟨x⟩
      | none => panic! s!"not a valid microwave nat {repr s}"

  def pushButton (m : Microwave) (b : Button) : Microwave :=
    match b with
      | .MulBy x     => ⟨m.val * x⟩
      | .DivBy x     => ⟨m.val / x⟩
      | .Append x    => .ofString! $ m.s.append $ Nat.toDigits 10 x |> String.ofList
      | .Replace a b => .ofString! $ m.s.replace (Nat.toDigits 10 a |> String.ofList) (Nat.toDigits 10 b |> String.ofList)
      | .Octal       => .ofString! $ Nat.toDigits 8 m.val |> String.ofList
      | .Backspace   => match m.s.length with
        | 0 => ⟨0⟩
        | 1 => ⟨0⟩
        | _ => .ofString! $ m.s.dropEnd 1 |>.toString

  def canPushButton (m : Microwave) (b : Button) : Bool :=
    (m.pushButton b |>.s.length) <= 4

  def allPossibleWithDepth (depth : Nat) (buttons : List Button) (m : Microwave) : StateM (Std.HashMap (Nat × Nat) (List Microwave)) (List Microwave) := do
    if let some v := (<- get).get? (depth, m.val) then return v
    let v <- if depth <= 0 then
      pure []
    else
      buttons.filter (m.canPushButton)
        |>.flatMapM (fun b => do
          let next := m.pushButton b
          if next == m then
            pure (next :: [])
          else
            pure (next :: (<- allPossibleWithDepth (depth - 1) buttons next))
        )
    modify (·.insert (depth, m.val) v)
    return v
    termination_by depth  

  partial def allPossible (buttons : List Button) (m : Microwave) : StateM (Std.HashSet Microwave) Unit := do
    for b in buttons do
      let next := m.pushButton b
      if next.s.length <= 4 && !((<- get).contains next) then
        modify (·.insert next)
        allPossible buttons next
    return ()

end Microwave

#eval Microwave.pushButton ⟨10⟩ (.Append 1)
#eval Microwave.pushButton ⟨10⟩ (.MulBy 3)
#eval Microwave.pushButton ⟨10⟩ (.DivBy 2)
#eval Microwave.pushButton ⟨10⟩ (.Replace 2 3)
#eval Microwave.pushButton ⟨20⟩ (.Replace 2 3)
#eval Microwave.pushButton ⟨203⟩ (.Backspace)
#eval Microwave.pushButton ⟨123⟩ (.Octal)

#eval Microwave.canPushButton ⟨4096⟩ (.MulBy 2)
#eval Microwave.canPushButton ⟨8192⟩ (.MulBy 2)

def solve1 (input : List Button) : Nat :=
  Microwave.allPossibleWithDepth 3 input ⟨0⟩
    |>.run' {}
    |>.eraseDups
    |>.map (fun x => x.val)
    |>.sum

def solve2 (input : List Button) : Nat :=
  Microwave.allPossible input ⟨0⟩
    |>.run {} |>.snd
    |>.toList
    |>.map (fun x => x.val)
    |>.sum

def main : IO Unit := do
  let text <- IO.FS.readFile "input.txt"
  let input := parseInput text
  IO.println s!"P1={solve1 input}"
  IO.println s!"P2={solve2 input}"
  return ()
