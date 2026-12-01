import AdventOfCode.Lib


def List.product (xs : List α) (ys : List β) : List (α × β) :=
  xs.flatMap (fun x => ys.map (x, · ))

def List.toChunks {α} : Nat → List α → List (List α)
  | _, [] => []
  | 0, xs => [xs]
  | n, x :: xs =>
    let rec go : List α → Array α → Array (List α) → List (List α)
    | [], acc₁, acc₂ => acc₂.push acc₁.toList |>.toList
    | x :: xs, acc₁, acc₂ =>
      if acc₁.size == n then
        go xs ((Array.mkEmpty n).push x) (acc₂.push acc₁.toList)
      else
        go xs (acc₁.push x) acc₂
    go xs #[x] #[]


namespace Year2024.Day04

structure Grid (α : Type u) where
  data : Array α
  width : Nat
  height : Nat
deriving Inhabited, Repr

def Grid.get? (g : Grid α) (pos : Vec₂) : Option α := do
  let x ← pos.x.toNat?
  let y ← pos.y.toNat?
  guard (x < g.width)
  guard (y < g.height)
  let index := g.width * y + x
  g.data[index]?

def Grid.get! [Inhabited α] (g : Grid α) (pos : Vec₂) : α :=
  g.get? pos |>.get!

def Grid.getD (g : Grid α) (pos : Vec₂) (default : α) : α :=
  g.get? pos |>.getD default


def Grid.parse! (s : String) : Grid Char :=
  let lines := s.trimAscii.toString.splitOn "\n"
  let data := lines |>.flatMap (·.toList) |>.toArray
  let width := lines[0]!.length
  let height := lines.length
  { data, width, height }

instance : ToString (Grid Char) where
  toString g :=
    let lines := g.data.toList.toChunks g.width |>.map String.ofList
    lines.intersperse "\n" |> String.join


def parse (input : String) : Grid Char :=
  Grid.parse! input


def directions : List Vec₂ := [
  ⟨-1, -1⟩, ⟨ 0, -1⟩, ⟨ 1, -1⟩,
  ⟨-1,  0⟩,           ⟨ 1,  0⟩,
  ⟨-1,  1⟩, ⟨ 0,  1⟩, ⟨ 1,  1⟩,
]

def Grid.positions (g : Grid α) : List Vec₂ :=
  let xs := List.range g.width |>.map Int.ofNat
  let ys := List.range g.height |>.map Int.ofNat
  List.product xs ys |>.map (fun (x, y) => ⟨x, y⟩)

def expand (pos dir : Vec₂) (n : Nat) : List Vec₂ :=
  List.range n |>.map Int.ofNat |>.map (pos + dir * .)

def part₁ (input : String) : Int :=
  let g := parse input
  let pattern := "XMAS".toList
  let k := pattern.length
  List.product g.positions directions
    |>.map (fun (pos, dir) => expand pos dir k)
    |>.map (fun ray => ray.map (g.getD · '.'))
    |>.filter (. == pattern)
    |>.length


def offsets : List Vec₂ := [ ⟨0, 0⟩, ⟨-1, -1⟩, ⟨1, 1⟩, ⟨-1, 1⟩, ⟨1, -1⟩ ]

def patterns : List String := [ "AMSMS", "AMSSM", "ASMMS", "ASMSM" ]

def extract (p : Vec₂) (os : List Vec₂) := os.map (p + ·)

def part₂ (input : String) : Int :=
  let g := parse input
  g.positions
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
