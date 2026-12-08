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

partial def find (id : String) (ops : Std.HashMap String (Array Op)) : OptionT (StateM Memo) Vec₂ := do
  if let some p := (← get)[id]? then return p
  let choices := ops.getD id #[]
  let p ← choices.firstM (fun op => inspect op)
  modify (·.insertIfNew id p)
  return p

  where
    inspect (op : Op) : OptionT (StateM Memo) Vec₂ :=
      match op with
      | .fix p      => do
          return p
      | .offset u d => do
          let pu ← find u ops
          return pu + d
      | .half u v   => do
          let pu ← find u ops
          let pv ← find v ops
          return (pu + pv) / (2 : Int)


def part₁ (input : String) : String :=
  let ops := input.parse parser |>.groupByKey (·.1) |>.map (fun _ v => v.map (·.2))
  let r := (find "SHOVEL" ops).run' {}
  if let some p := r then s!"{p.x},{p.y}" else "none"


structure Equation where
  factors : Std.HashMap String Int
  a : Vec₂
deriving Inhabited, Repr, BEq

instance : ToString Equation where
  toString eq :=
    let lhs := eq.factors.iter.map (fun (k, v) => s!"{v}*{k}") |>.intercalateString " + "
    s!"{lhs} = {eq.a}"


partial def propagate (system : Array Equation) : Std.HashMap String Vec₂ × Array Equation := Id.run do
  let mut eqs := system
  let mut result : Std.HashMap String Vec₂ := {}
  let mut queue : Std.Queue Equation := .empty

  let (solved, residual) := eqs.partition (·.factors.size == 1)
  queue := queue.enqueueAll solved.toList
  eqs := residual

  while let some (eq, queue') := queue.dequeue? do
    queue := queue'

    -- single var
    let (id, f) := eq.factors.iter.toList.head!
    let u := eq.a / f

    result := result.insert id u
    eqs := eqs.map (subst · id u)

    let (solved, residual) := eqs.partition (·.factors.size == 1)
    queue := queue.enqueueAll solved.toList
    eqs := residual

  (result, eqs)

  where
    subst (eq : Equation) (id : String) (u : Vec₂) : Equation :=
      if let some v := eq.factors.get? id then
        { factors := eq.factors.erase id, a := eq.a - v * u }
      else
        eq


def pivot (eq0 : Equation) (eq : Equation) (id : String) : Equation :=
  if let some v := eq.factors.get? id then
    let u := eq0.factors.get! id
    {
      factors := (eq.factors.keys ++ eq0.factors.keys)
        |>.map (fun k => (k, (eq.factors.getD k 0) * u - (eq0.factors.getD k 0) * v))
        |>.filter (fun (_, w) => w != 0) |> Std.HashMap.ofList,
      a := eq.a * u - eq0.a * v,
    }
  else
    eq


def eliminate (system : Array Equation) : Std.HashMap String Vec₂ × Array Equation := Id.run do
  let ids := system.flatMap (fun eq => eq.factors.iter.map (·.fst) |>.toArray) |> Std.HashSet.ofArray
  let mut eqs := system
  let mut used : Std.HashSet Nat := {}

  for id in ids do
    let some pivotIdx := (0...<eqs.size).iter
        |>.find? (fun idx => !used.contains idx && eqs[idx]!.factors.contains id)
      | continue
    used := used.insert pivotIdx
    let eq0 := eqs[pivotIdx]!
    for i in 0...eqs.size do
      unless i == pivotIdx do
        let eq' := pivot eq0 eqs[i]! id
        eqs := eqs.set! i eq'

  propagate eqs


def toEquation (id : String) (op : Op) : Equation :=
  match op with
  | .fix p      => { factors := .ofList [(id, 1)],                   a := p }
  | .offset u d => { factors := .ofList [(id, 1), (u, -1)],          a := d }
  | .half u v   => { factors := .ofList [(id, 2), (u, -1), (v, -1)], a := 0 }


def part₂ (input : String) : String :=
  let ops := input.parse parser
  let eqs := ops.map (fun (id, op) => toEquation id op)
  let (_, residual) := propagate eqs
  let (result', _) := eliminate residual
  if let some p := result'.get? "X" then
    s!"{p.x},{p.y}"
  else
    "none"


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
#eval part₂ test -- none
