import Std.Data.Iterators


structure Vec₂ where
  x : Int
  y : Int
deriving Inhabited, Repr, BEq, Hashable

instance : Zero Vec₂ where
  zero := ⟨0, 0⟩

instance : Add Vec₂ where
  add u v := ⟨u.x + v.x, u.y + v.y⟩

instance : Sub Vec₂ where
  sub u v := ⟨u.x - v.x, u.y - v.y⟩

instance : HMul Int Vec₂ Vec₂ where
  hMul a u := ⟨a * u.x, a * u.y⟩

instance : HMul Vec₂ Int Vec₂ where
  hMul u a := ⟨u.x * a, u.y * a⟩

instance : HDiv Vec₂ Int Vec₂ where
  hDiv u a := ⟨u.x / a, u.y / a⟩

instance : Neg Vec₂ where
  neg u := ⟨-u.x, -u.y⟩

instance : ToString Vec₂ where
  toString u := s!"({u.x}, {u.y})"


namespace Vec₂

def up        : Vec₂ := ⟨ 0, -1⟩
def down      : Vec₂ := ⟨ 0,  1⟩
def left      : Vec₂ := ⟨-1,  0⟩
def right     : Vec₂ := ⟨ 1,  0⟩
def upLeft    : Vec₂ := ⟨-1, -1⟩
def upRight   : Vec₂ := ⟨ 1, -1⟩
def downLeft  : Vec₂ := ⟨-1,  1⟩
def downRight : Vec₂ := ⟨ 1,  1⟩

def directions₄ : List Vec₂ := [up, right, down, left]
def diagonals   : List Vec₂ := [upRight, downRight, downLeft, upLeft]
def directions₈ : List Vec₂ := [up, upRight, right, downRight, down, downLeft, left, upLeft]

def neighbors₄ (p : Vec₂) :=
  directions₄.iter.map (p + ·)

def neighbors₈ (p : Vec₂) :=
  directions₈.iter.map (p + ·)

def ray (p dir : Vec₂) (n : Nat) :=
  (0...n).iter.map fun (i : Nat) => p + dir * (i : Int)


def rotCW (v : Vec₂) : Vec₂ := ⟨-v.y, v.x⟩

def rotCCW (v : Vec₂) : Vec₂ := ⟨v.y, -v.x⟩

def flipX (v : Vec₂) : Vec₂ := ⟨-v.x, v.y⟩

def flipY (v : Vec₂) : Vec₂ := ⟨v.x, -v.y⟩

def transpose (v : Vec₂) : Vec₂ := ⟨v.y, v.x⟩

def antiTranspose (v : Vec₂) : Vec₂ := ⟨-v.y, -v.x⟩

def orientations : List (Vec₂ → Vec₂) :=
  [id, rotCW, (-·), rotCCW, flipX, flipY, transpose, antiTranspose]

end Vec₂
