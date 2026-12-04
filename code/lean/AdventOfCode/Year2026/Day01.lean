import AdventOfCode.Lib

namespace Year2026.Day01

def parser := linesOf nat


def part₁ (input : String) : Int :=
  let ids := input.parse parser
  ids.iter.counts.toArray.qsort (·.2 > ·.2)
    |>.iter.map (·.1) |>.take 3 |>.prod


def part₂ (input : String) : Int :=
  let ids := input.parse parser
  ids.iter.counts.toArray.qsort (·.2 < ·.2)
    |>.iter.map (·.1) |>.take 3 |>.prod


def test : String := r"
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
"

#eval part₁ test -- 186276
#eval part₂ test -- 193050
