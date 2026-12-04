import AdventOfCode.Lib

namespace Year2026.Day02


def val : Char → Int
  | 'r' => 1 | 'o' => 2 | 'y' => 3 | 'g' => 4 | 'b' => 5 | 'v' => 6
  | _   => unreachable!

def dist (a b : Char) : Int :=
  (val b - val a - 1) % 6 + 1


def part₁ (input : String) : Int :=
  let ws := input.trimAscii.chars.toList
  ('r' :: ws) |>.iter.zipNext.map (fun (a, b) => dist a b) |>.sum


def part₂ (_input : String) : Int :=
  0


def test₁ : String := r"obbvb"
def test₂ : String := r"roygbv"
def test₃ : String := r"vbgyor"
def test₄ : String := r"vvvvvv"

#eval part₁ test₁ -- 16
#eval part₁ test₂ -- 11
#eval part₁ test₃ -- 30
#eval part₁ test₄ -- 35
#eval part₂ test₁ -- ?
