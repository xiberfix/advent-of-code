structure Vec₂ where
  x : Int
  y : Int
deriving Inhabited, Repr, BEq, Hashable

instance : Add Vec₂ where
  add u v := ⟨u.x + v.x, u.y + v.y⟩

instance : Sub Vec₂ where
  sub u v := ⟨u.x - v.x, u.y - v.y⟩

instance : HMul Int Vec₂ Vec₂ where
  hMul a u := ⟨a * u.x, a * u.y⟩

instance : HMul Vec₂ Int Vec₂ where
  hMul u a := ⟨u.x * a, u.y * a⟩

instance : Neg Vec₂ where
  neg u := ⟨-u.x, -u.y⟩

instance : ToString Vec₂ where
  toString u := s!"({u.x}, {u.y})"
