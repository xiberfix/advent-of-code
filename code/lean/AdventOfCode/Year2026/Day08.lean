import AdventOfCode.Lib

namespace Year2026.Day08

def parser := p!"Seed: {ident}\nPassword start: {nat}\nPassword length: {nat}"


def String.reverse (s : String) : String :=
  s.toList.reverse |> String.ofList

def String.part (s : String) (start len : Nat) : String :=
  s.drop start |>.take len |>.toString

def extend (s : String) (turn : Nat) : String :=
  s ++ (String.part s (turn-1) turn |> String.reverse)


def part₁ (input : String) : String :=
  let (seed, start, length) := input.parse parser
  let extended := Id.run do
    let mut s := seed
    let mut turn := 1
    while s.length < start + length do
      s := extend s turn
      turn := turn + 1
    return s
  String.part extended (start-1) length


def part₂ (_input : String) : Int :=
  0


def test : String := r"
Seed: abcde
Password start: 60
Password length: 8
"

#eval part₁ test -- dceacbed
#eval part₂ test -- ?
