import AdventOfCode.Lib

namespace Year2026.Day08

def parser := p!"Seed: {ident}\nPassword start: {nat}\nPassword length: {nat}"


def String.reverse (s : String) : String :=
  s.toList.reverse |> String.ofList

def String.part (s : String) (start len : Nat) : String :=
  s.drop start |>.take len |>.toString

def extend (s : String) (turn : Nat) : String :=
  s ++ (String.part s (turn-1) turn |> String.reverse)


def part₁ (input : String) : String :=
  let (seed, start, length) := input.parse parser
  let extended := Id.run do
    let mut s := seed
    let mut turn := 1
    while s.length < start + length do
      s := extend s turn
      turn := turn + 1
    return s
  String.part extended (start-1) length


-- f - increasing
partial def findHi [Ord α] (f : Nat → α) (x : α) : Nat := Id.run do
  let mut hi := 1
  while compare (f hi) x == .lt || compare (f hi) x == .eq do
    hi := 2 * hi
  hi

-- f - increasing
-- first x : f x > val
def upperBound [Ord α] (f : Nat → α) (val : α) (lo hi : Nat) : Nat := Id.run do
  let mut lo := lo
  let mut hi := hi
  while lo < hi do
    let mid := (lo + hi) / 2
    let c := compare (f mid) val
    if c == .lt || c == .eq then
      lo := mid + 1
    else
      hi := mid
  return lo


-- find step;
-- idx < k => 0
-- `N: (1+N)*N/2  <= idx-k <  (1+(N+1))*(N+1)/2`

-- f
def fs (n : Nat) := (1 + n) * n / 2

def findStep (idx : Nat) (k : Nat) : Nat :=
  if idx < k then
    0
  else
    let idx := idx - k
    let hi := findHi fs idx
    upperBound fs idx 0 hi

def findOriginalIdx (idx : Nat) (k : Nat) : Nat := Id.run do
  let mut res := idx
  while res >= k do
    let n := findStep res k
     -- offset from the end of step (for reverse)
    let offset := (fs n + k) - res - 1
    res := (n - 1) + offset
  res


def part₂ (input : String) : String :=
  let (seed, start, length) := input.parse parser
  let k := seed.length
  let extra := 100_000_000_000_000

  (0...<length).iter
    |>.map (start + · - 1 + extra)
    |>.map (findOriginalIdx · k)
    |>.map (fun i => String.part seed i 1)
    |>.joinString


def test : String := r"
Seed: abcde
Password start: 60
Password length: 8
"

#eval part₁ test -- dceacbed
#eval part₂ test -- edebcaac
