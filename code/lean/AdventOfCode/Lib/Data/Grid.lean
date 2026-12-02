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
  cells  : Vector α (width * height)
deriving Repr, BEq

instance : Inhabited (Grid α) where
  default := ⟨0, 0, #v[]⟩


abbrev Vec₂.InBounds (g : Grid α) (p : Vec₂) : Prop :=
  0 ≤ p.x ∧ p.x < g.width ∧
  0 ≤ p.y ∧ p.y < g.height


namespace Grid

private abbrev rowMajor (w x y : Nat) : Nat :=
  y * w + x

private theorem rowMajor_lt {x y w h : Nat} (hx : x < w) (hy : y < h) : rowMajor w x y < w * h := by
  have := Nat.mul_le_mul_right w hy
  simp only [Nat.succ_mul, Nat.mul_comm h, rowMajor] at *
  omega

private def index (g : Grid α) (p : Vec₂) (h : p.InBounds g) : Fin (g.width * g.height) :=
  ⟨rowMajor g.width p.x.toNat p.y.toNat, rowMajor_lt (by omega) (by omega)⟩

private def posOf (g : Grid α) (i : Nat) : Vec₂ :=
  ⟨(i % g.width : Nat), (i / g.width : Nat)⟩


def get (g : Grid α) (p : Vec₂) (h : p.InBounds g) : α :=
  g.cells[g.index p h]

def get? (g : Grid α) (p : Vec₂) : Option α :=
  if h : p.InBounds g then some (g.get p h) else none

def get! [Inhabited α] (g : Grid α) (p : Vec₂) : α :=
  if h : p.InBounds g then g.get p h else panic! s!"Grid.get!: position {p} is out of bounds"

def getD (g : Grid α) (p : Vec₂) (fallback : α) : α :=
  if h : p.InBounds g then g.get p h else fallback

instance : GetElem? (Grid α) Vec₂ α (fun g p => p.InBounds g) where
  getElem  g p h := g.get  p h
  getElem? g p   := g.get? p
  getElem! g p   := g.get! p


def row (g : Grid α) (y : Nat) (_ : y < g.height) :=
  g.cells.toArray[y * g.width ...< (y + 1) * g.width].iter

def row? (g : Grid α) (y : Nat) :=
  if h : y < g.height then some (g.row y h) else none

def col (g : Grid α) (x : Nat) (_ : x < g.width) :=
  (x...g.cells.size).iter.stepSize g.width |>.filterMap (g.cells[·]?)

def col? (g : Grid α) (x : Nat) :=
  if h : x < g.width then some (g.col x h) else none


def positions (g : Grid α) :=
  (0...g.cells.size).iter.map g.posOf

def values (g : Grid α) :=
  g.cells.iter

def entries (g : Grid α) :=
  g.positions.zip g.values

def rows (g : Grid α) :=
  (0...g.height).iter.filterMap g.row?

def cols (g : Grid α) :=
  (0...g.width).iter.filterMap g.col?


def ofRows (rows : Array (Array α)) : Option (Grid α) := do
  let width ← rows.iter.map (·.size) |>.uniform?
  let cells := rows.flatten
  if h : cells.size = width * rows.size then
    some { width, height := rows.size, cells := ⟨cells, h⟩ }
  else
    none

instance {α : Type} [ToString α] : ToString (Grid α) where
  toString g := g.rows.map (·.joinString) |>.intercalateString "\n"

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
