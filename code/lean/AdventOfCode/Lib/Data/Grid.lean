import AdventOfCode.Lib.Ext.Iter
import AdventOfCode.Lib.Data.Vec
import AdventOfCode.Lib.Parser


/--
A `width × height` rectangle of cells, addressed by `Vec₂` positions.

Origin `⟨0, 0⟩` is the top-left corner; `x` grows to the right, `y` grows downwards.

Cells are stored row-major: row `y` occupies `cells[y * width : (y + 1) * width]`,
so position `⟨x, y⟩` lives at index `y * width + x`.
-/
structure Grid (α : Type u) where
  width  : Nat
  height : Nat
  cells  : Array α
deriving Inhabited, Repr


namespace Grid

def contains (g : Grid α) (p : Vec₂) : Bool :=
  0 ≤ p.x && p.x < g.width &&
  0 ≤ p.y && p.y < g.height

def index? (g : Grid α) (p : Vec₂) : Option Nat :=
  if g.contains p then
    some (p.y.toNat * g.width + p.x.toNat)
  else
    none

def get? (g : Grid α) (p : Vec₂) : Option α := do
  let i ← g.index? p
  g.cells[i]?

def get! [Inhabited α] (g : Grid α) (p : Vec₂) : α :=
  g.get? p |>.get!

def getD (g : Grid α) (p : Vec₂) (fallback : α) : α :=
  g.get? p |>.getD fallback

instance : GetElem? (Grid α) Vec₂ α (fun g p => (g.get? p).isSome) where
  getElem  g p h := g.get? p |>.get h
  getElem? g p   := g.get? p
  getElem! g p   := g.get! p


def ofRows (rows : Array (Array α)) : Option (Grid α) := do
  let width ← rows.iter.map (·.size) |>.uniform?
  return { width, height := rows.size, cells := rows.flatten }

end Grid


namespace Parser

def gridOf (cell : Parser α) : Parser (Grid α) := do
  let rows ← linesOf (many1 cell)
  let some g := Grid.ofRows rows
    | failure
  pure g

def charGrid : Parser (Grid Char) :=
  gridOf (satisfy (· != '\n'))

end Parser

export Parser (gridOf charGrid)
