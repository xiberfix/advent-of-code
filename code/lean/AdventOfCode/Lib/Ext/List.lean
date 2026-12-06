def List.foldl1 (f : α → α → α) : (xs : List α) → xs ≠ [] → α
  | x :: xs, _ => xs.foldl f x

def List.foldl1? (f : α → α → α) : List α → Option α
  | []      => none
  | x :: xs => some (xs.foldl f x)

def List.foldl1! [Inhabited α] (f : α → α → α) : List α → α
  | []      => panic! "List.foldl1!: empty list"
  | x :: xs => xs.foldl f x
