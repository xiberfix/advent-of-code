import AdventOfCode.Lib

namespace Year2026.Day02


def val : Char → Int
  | 'r' => 1 | 'o' => 2 | 'y' => 3 | 'g' => 4 | 'b' => 5 | 'v' => 6 | _ => unreachable!

def distance (a b : Char) : Int := (val b - val a - 1) % 6 + 1

def length (ps : List Char) : Int :=
  ps.iter.zipNext.map (fun (a, b) => distance a b) |>.sum


def part₁ (input : String) : Int :=
  let positions := Std.Iter.cons 'r' input.trimAscii.chars
  positions.zipNext.map (fun (a, b) => distance a b) |>.sum


def part₂ (input : String) : Int :=
  let positions := Std.Iter.cons 'r' input.trimAscii.chars
  let cs := positions.counts
  let p := "rvbgyo".toList
  let extra := p.filter (cs.contains ·)
  let jumps := p.filterMap (cs.get? ·) |>.map (fun (c : Nat) => (c - 1) * 6) |>.sum
  jumps + length extra


def test₁ : String := r"obbvb"
def test₂ : String := r"roygbv"
def test₃ : String := r"vbgyor"
def test₄ : String := r"vvvvvv"

#eval part₁ test₁ -- 16
#eval part₁ test₂ -- 11
#eval part₁ test₃ -- 30
#eval part₁ test₄ -- 35

def test₅ : String := r"rybryb"
def test₆ : String := r"vrvbvg"
def test₇ : String := r"groovyyoyo"
def test₈ : String := r"roygbvroygbvroygbv"

#eval part₂ test₅ -- 32
#eval part₂ test₆ -- 33
#eval part₂ test₇ -- 55
#eval part₂ test₈ -- 103
