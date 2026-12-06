import AdventOfCode.Lib

namespace Year2026.Day06

def parser := linesOf p!"{nat}-{sepBy1 nat ','}"


def makeGraph (wires : Array (Nat × Array Nat)) : Std.HashMap Nat (Array Nat) := Id.run do
  let mut g := {}
  for (u, vs) in wires do
    g := g.alter u (fun ws => if let some ws' := ws then ws'.append vs else vs)
    for v in vs do
      g := g.alter v (fun ws => if let some ws' := ws then ws'.push u else #[u])
    continue
  return g

def part₁ (input : String) : Int :=
  let g := input.parse parser |> makeGraph
  let adj u := g.getD u #[]
  let side := g.size.sqrt - 1
  let corners := g.filter (fun _ v => v.size == 2) |>.keys
  let frontiers := corners.map (fun c => Graph.reachable c adj side)
  let center := frontiers.foldl1! (·.inter ·) |>.toList[0]!
  center


def part₂ (_input : String) : Int :=
  0


def test : String := r"
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
"

#eval part₁ test -- 6
#eval part₂ test -- ?
