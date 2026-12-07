import AdventOfCode.Lib

namespace Year2026.Day07

inductive Op where
  | fix (p : Vec₂)
  | offset (u : String) (d : Vec₂)
  | half (u v : String)
deriving Inhabited, Repr, BEq

def parser := linesOf op
  where
    op : Parser (String × Op) := choice [
      p!"{ident} is at {nat},{nat}"              <&> fun (u, x, y)   => ⟨u, .fix ⟨x, y⟩⟩,
      p!"{ident} is {int},{int} from {ident}"    <&> fun (u, x, y, v) => ⟨u, .offset v ⟨x, y⟩⟩,
      p!"{ident} is between {ident} and {ident}" <&> fun (u, v, w)   => ⟨u, .half v w⟩,
    ]


abbrev Memo := Std.HashMap String Vec₂

partial def find (id : String) (ops : Std.HashMap String Op) : StateM Memo Vec₂ := do
  if let some p := (← get)[id]? then return p
  let p ← match ops[id]! with
  | .fix p      => pure p
  | .offset u d => pure <| (← find u ops) + d
  | .half u v   => pure <| ((← find u ops) + (← find v ops)) / (2 : Int)
      modify (·.insertIfNew id p)
      return p


def part₁ (input : String) : String :=
  let ops := input.parse parser |> Std.HashMap.ofArray
  let p := (find "SHOVEL" ops).run' {}
  s!"{p.x},{p.y}"


def part₂ (_input : String) : Int :=
  0


def test : String := r"
A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
"

#eval part₁ test -- 10185,13797
#eval part₂ test -- ?
