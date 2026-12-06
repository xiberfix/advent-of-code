import AdventOfCode.Lib

namespace Year2026.Day03


def countSquares (g : Grid Char) (f : Vec₂ → Vec₂ → Bool) : Nat := Id.run do
  let positions := g.entries |>.filter (·.2 == '#') |>.map (·.1)
  let mut count := 0
  for a in positions do
    let bs := positions
      |>.filter (fun p => p.x > a.x && p.y >= a.y) |>.filter (f a ·)
    for b in bs do
      let d := (b - a).rotCW
      if g.getD (a + d) '.' == '#' && g.getD (b + d) '.' == '#' then
        count := count + 1
  return count


def part₁ (input : String) : Int :=
  let g := input.parse charGrid
  countSquares g (fun a p => a.y == p.y)


def part₂ (input : String) : Int :=
  let g := input.parse charGrid
  countSquares g (fun _ _ => true)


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

def test₅ : String := r"
#...#
.....
.....
.....
#...#
"

def test₆ : String := r"
.#...
....#
.....
#....
...#.
"

def test₇ : String := r"
..#..
.....
#...#
.....
..#..
"

def test₈ : String := r"
....#..
.......
#......
.......
......#
.......
..#....
"

def test₆₁ : String := r"
#..#..#
.......
.......
#..#..#
.......
.......
#..#..#
"

def test₆₂ : String := r"
..#....
....#..
.#....#
...#...
#....#.
..#....
....#..
"

def test₂₅ : String := r"
#.###
.##.#
##.##
.#.#.
.##.#
"

def test₉ : String := r"
#######
#######
#######
#######
#######
#######
#######
"

#eval part₂ test₅ -- 1
#eval part₂ test₆ -- 1
#eval part₂ test₇ -- 1
#eval part₂ test₈ -- 1

#eval part₂ test₆₁ -- 6
#eval part₂ test₆₂ -- 6

#eval part₂ test₂₅ -- 5
#eval part₂ test₉ -- 196
