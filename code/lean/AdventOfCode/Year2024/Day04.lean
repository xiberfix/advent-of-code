import AdventOfCode.Lib


def List.product (xs : List α) (ys : List β) : List (α × β) :=
  xs.flatMap (fun x => ys.map (x, · ))


namespace Year2024.Day04

def parser := charGrid


def part₁ (input : String) : Int :=
  let g := input.parse parser
  let pattern := "XMAS".toList
  let k := pattern.length
  List.product g.positions.toList Vec₂.directions₈
    |>.map (fun (pos, dir) => pos.ray dir k |>.map (g.getD · '.') |>.toList)
    |>.filter (. == pattern)
    |>.length


def offsets : List Vec₂ := [0, .upLeft, .downRight, .downLeft, .upRight]

def patterns : List String := [ "AMSMS", "AMSSM", "ASMMS", "ASMSM" ]

def part₂ (input : String) : Int :=
  let g := input.parse parser
  g.positions.toList
    |>.map (fun pos => offsets.map (pos + ·) |>.map (fun p => g.getD p '.') |> String.ofList)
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
