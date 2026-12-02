import AdventOfCode.Lib


def List.product (xs : List α) (ys : List β) : List (α × β) :=
  xs.flatMap (fun x => ys.map (x, · ))


namespace Year2024.Day04

def parser := charGrid


def directions : List Vec₂ := [
  ⟨-1, -1⟩, ⟨ 0, -1⟩, ⟨ 1, -1⟩,
  ⟨-1,  0⟩,           ⟨ 1,  0⟩,
  ⟨-1,  1⟩, ⟨ 0,  1⟩, ⟨ 1,  1⟩,
]

def expand (pos dir : Vec₂) (n : Nat) : List Vec₂ :=
  List.range n |>.map Int.ofNat |>.map (pos + dir * .)

def part₁ (input : String) : Int :=
  let g := input.parse parser
  let pattern := "XMAS".toList
  let k := pattern.length
  List.product g.positions.toList directions
    |>.map (fun (pos, dir) => expand pos dir k)
    |>.map (fun ray => ray.map (g.getD · '.'))
    |>.filter (. == pattern)
    |>.length


def offsets : List Vec₂ := [ ⟨0, 0⟩, ⟨-1, -1⟩, ⟨1, 1⟩, ⟨-1, 1⟩, ⟨1, -1⟩ ]

def patterns : List String := [ "AMSMS", "AMSSM", "ASMMS", "ASMSM" ]

def extract (p : Vec₂) (os : List Vec₂) := os.map (p + ·)

def part₂ (input : String) : Int :=
  let g := input.parse parser
  g.positions.toList
    |>.map (fun pos => (extract pos offsets) |>.map (fun p => g.getD p '.') |> String.ofList)
    |>.filter (fun val => patterns.any (· == val))
    |>.length


def test : String := r"
MMMSXXMASM
MSAMXMSMSA
AMXSXMAAMM
MSAMASMSMX
XMASAMXAMM
XXAMMXXAMA
SMSMSASXSS
SAXAMASAAA
MAMMMXMMMM
MXMXAXMASX
"

#eval part₁ test -- 18
#eval part₂ test -- 9
