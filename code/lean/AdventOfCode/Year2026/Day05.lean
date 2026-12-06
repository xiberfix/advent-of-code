import AdventOfCode.Lib
import Std.Data.HashMap

namespace Year2026.Day05

inductive Op where
  | digit (d : Nat)
  | mul (a : Nat)
  | div (a : Nat)
  | replace (a b : Nat)
  | oct
  | bksp
deriving Inhabited, Repr, BEq

def parser := sepBy op ' '
  where
    op : Parser Op := choice [
      p!"[{nat}]"        <&> fun d      => .digit d,
      p!"[*{nat}]"       <&> fun a      => .mul a,
      p!"[/{nat}]"       <&> fun a      => .div a,
      p!"[{nat}->{nat}]" <&> fun (a, b) => .replace a b,
      p!"[oct]"           *> pure .oct,
      p!"[bksp]"          *> pure .bksp,
    ]

def run (s : Nat) : Op → Nat
  | .digit d     => s * 10 + d
  | .mul a       => s * a
  | .div a       => s / a
  | .replace a b => replace s a b
  | .oct         => oct s
  | .bksp        => s / 10
  where
    digits n := Nat.toDigits 10 n |>.map (·.toNat - '0'.toNat)
    num ds := ds.foldl (· * 10 + ·) 0
    replace n a b := digits n |>.map (fun x => if x == a then b else x) |> num
    oct n := Nat.toDigits 8 n |>.map (·.toNat - '0'.toNat) |> num


def closure [BEq α] [Hashable α] (start : α) (adj : α → Array α) (n : Nat) : Std.HashSet α := Id.run do
  let mut visited : Std.HashSet α := {start}
  let mut current := #[start]
  for _ in 0...n do
    let mut next := #[]
    for u in current do
      for v in adj u do
        unless visited.contains v do
          visited := visited.insert v
          next := next.push v
    if next.isEmpty then break
    current := next
  return visited


def part₁ (input : String) : Int :=
  let ops := input.parse parser
  let adj n := ops.map (run n ·)
  let numbers := closure 0 adj 3
  numbers.iter.sum


def part₂ (input : String) : Int :=
  let ops := input.parse parser
  let run' n op := let x := run n op; if x > 9999 then n else x
  let adj n := ops.map (run' n ·)
  let numbers := closure 0 adj 1000
  numbers.iter.sum


def test : String := r"
[9] [*9] [/2] [1->9] [oct] [bksp]
"

#eval part₁ test -- 4,268
#eval part₂ test -- 35,332,647
