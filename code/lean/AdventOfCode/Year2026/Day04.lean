import AdventOfCode.Lib

namespace Year2026.Day04


def line : Parser String := (·.toString) <$> Parser.takeChars1 (· != '\n')


def List.chunks (xs : List α) (n : Nat) : List (List α) :=
  if _h : 0 < n ∧ xs ≠ [] then xs.take n :: List.chunks (xs.drop n) n else []
termination_by xs.length
decreasing_by cases xs <;> simp_all; omega


def merge1 (a b : Char) : Option Char :=
  match a, b with
  | '?',  c  => some c
  |  c , '?' => some c
  |  c ,  d  => if c == d then some c else none

def merge (a b : List Char) : Option (List Char) :=
  List.zipWithAll (fun (x y : Option Char) => merge1 (x.getD '?') (y.getD '?')) a b
    |>.mapM id

def commandsLength (code : String) : Nat := Id.run do
  for i in 1...code.length do
    let cs := List.chunks code.toList i
    let result := cs.foldlM (fun acc x => merge acc x) []
    if result.isSome then
      return i
  return code.length


def part₁ (input : String) : Int :=
  let codes := input.parse (linesOf line)
  codes.map commandsLength |>.sum


def part₂ (input : String) : Int :=
  let codes := input.parse (linesOf line)
  commandsLength codes.iter.joinString


def test₁ : String := r"
rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???
"

#eval part₁ test₁ -- 16

def test₂ : String := r"
rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r
"

#eval part₂ test₂ -- 16
