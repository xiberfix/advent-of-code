import Std.Data.HashMap
import Std.Data.HashSet


namespace Graph

def distances [BEq α] [Hashable α]
    (start : α)
    (adj : α → Array α)
    (depth : Nat) : Std.HashMap α Nat := Id.run do
  let mut dist : Std.HashMap α Nat := {(start, 0)}
  let mut current := #[start]
  for d in 1...=depth do
    let mut next := #[]
    for u in current do
      for v in adj u do
        unless dist.contains v do
          dist := dist.insert v d
          next := next.push v
    if next.isEmpty then break
    current := next
  return dist

def reachable [BEq α] [Hashable α]
    (start : α)
    (adj : α → Array α)
    (depth : Nat) : Std.HashSet α :=
  .ofArray (distances start adj depth).keysArray

end Graph
