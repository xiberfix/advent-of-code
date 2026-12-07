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


-- find coordinates with 2 BFS:
-- A = 0,0; B = W,0; u = x,y
-- dx+dy = dA, (W-dx)+dy = dB
-- dx = (dA-dB+W)/2
-- dy = (dA+dB-W)/2

-- q = R*p + t
-- fixed p₁ p₂ p₃ → q₁ q₂ q₃

def check (r : Vec₂ → Vec₂) (a b c : Vec₂ × Vec₂) : Bool :=
  let ta := a.2 - r a.1
  let tb := b.2 - r b.1
  let tc := c.2 - r c.1
  ta == tb && ta == tc

def findTransform (a b c : Vec₂ × Vec₂) : Vec₂ → Vec₂ :=
  let r := Vec₂.orientations.filter (check · a b c) |>.head!
  let t := a.2 - r a.1
  fun p => r p + t

def inputFix : Array (Nat × Vec₂) := #[
  ⟨1, ⟨47,30⟩⟩,
  ⟨2, ⟨29,59⟩⟩,
  ⟨3, ⟨56,35⟩⟩,
]
def inputTarget : Nat := 2026

def part₂ (input : String) (fix := inputFix) (target := inputTarget) : String :=
  let g := input.parse parser |> makeGraph
  let adj u := g.getD u #[]
  let side := g.size.sqrt - 1
  let corners := g.filter (fun _ v => v.size == 2) |>.keys

  let a := corners[0]!
  let da := Graph.distances a adj (side * 2)
  let b := corners.filter (da.getD · 0 == side) |>.head!
  let db := Graph.distances b adj (side * 2)
  let findCoord id :=
    let aa := da.get! id
    let bb := db.get! id
    (⟨(aa-bb+side)/2, (aa+bb-side)/2⟩ : Vec₂)
  let coords := g.map (fun id _ => findCoord id)

  let pq : Array (Vec₂ × Vec₂) := fix.map (fun (id, q) => ⟨coords[id]!, q⟩)
  let f := findTransform pq[0]! pq[1]! pq[2]!
  let r := f coords[target]!
  s!"{r.x},{r.y}"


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

def testFix : Array (Nat × Vec₂) := #[
  ⟨1, ⟨11,20⟩⟩,
  ⟨2, ⟨10,22⟩⟩,
  ⟨3, ⟨12,20⟩⟩,
]
def testTarget : Nat := 7

#eval part₂ test testFix testTarget -- 12,22
