import Std.Data.HashSet


namespace Graph

def reachable [BEq α] [Hashable α]
    (start : α)
    (adj : α → Array α)
    (depth : Nat) : Std.HashSet α := Id.run do
  let mut visited : Std.HashSet α := {start}
  let mut current := #[start]
  for _ in 0...depth do
    let mut next := #[]
    for u in current do
      for v in adj u do
        unless visited.contains v do
          visited := visited.insert v
          next := next.push v
    if next.isEmpty then break
    current := next
  return visited

end Graph
