import AdventOfCode.Lib

namespace Year2024.Day04

def parser := charGrid


def sample (g : Grid Char) (p : Vec₂) (offsets : Array Vec₂) : String :=
  offsets.iter.map (fun dp => g.getD (p + dp) '.') |>.joinString


def part₁ (input : String) : Int :=
  let g := input.parse parser
  let xmas := "XMAS"
  let rays := Vec₂.directions₈.map (Vec₂.ray 0 · xmas.length |>.toArray)
  g.positions
    |>.map (fun pos => rays.countP (sample g pos · == xmas))
    |>.sum


def part₂ (input : String) : Int :=
  let g := input.parse parser
  let mas s := s == "MAS" || s == "SAM"
  let d₁ := #[.upLeft, 0, .downRight]
  let d₂ := #[.upRight, 0, .downLeft]
  g.positions
    |>.countP (fun pos => mas (sample g pos d₁) && mas (sample g pos d₂))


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
