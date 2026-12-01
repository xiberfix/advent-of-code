class Abs (α : Type) where
  abs : α → α

export Abs (abs)

instance : Abs Nat where
  abs x := x
instance : Abs Int where
  abs x := if x < 0 then -x else x
instance : Abs Float where
  abs x := Float.abs x

def dist [Sub α] [Abs α] (x y : α) : α :=
  abs (x - y)
