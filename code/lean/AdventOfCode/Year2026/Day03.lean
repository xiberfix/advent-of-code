import AdventOfCode.Lib

namespace Year2026.Day03


def part₁ (input : String) : Int :=
  let g := input.parse charGrid
  let positions := g.entries |>.filter (·.2 == '#') |>.map (·.1)
  Id.run do
    let mut count := 0
    for a in positions do
      let bs := positions
        |>.filter (fun p => p.x > a.x || p.y > a.y)
        |>.filter (fun p => p.y == a.y)
      for b in bs do
        let d := ⟨0, b.x - a.x⟩
        if g.getD (a + d) '.' == '#' && g.getD (b + d) '.' == '#' then
          count := count + 1
    return count


def part₂ (_input : String) : Int :=
  0


def test₁ : String := r"
#.###
.##.#
##.##
.#.#.
.##.#
"

def test₂ : String := r"
.##..
.##.#
.....
#.##.
..##.
"

def test₃ : String := r"
#.#.#
.....
#.#.#
.....
#.#.#
"

def test₄ : String := r"
#####
#####
#####
#####
#####
"

#eval part₁ test₁ -- 1
#eval part₁ test₂ -- 2
#eval part₁ test₃ -- 5
#eval part₁ test₄ -- 30

#eval part₂ test₁ -- ?
