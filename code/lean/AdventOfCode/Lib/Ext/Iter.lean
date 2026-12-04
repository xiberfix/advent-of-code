import Std.Data.Iterators
import Std.Data.HashMap


open Std

def Std.Iter.sum [Iterator α Id β] [IteratorLoop α Id Id] [Add β] [Zero β]
    (it : Iter (α := α) β) : β :=
  it.fold (init := 0) (· + ·)

def Std.Iter.prod [Iterator α Id β] [IteratorLoop α Id Id] [Mul β] [One β]
    (it : Iter (α := α) β) : β :=
  it.fold (init := 1) (· * ·)

def Std.Iter.counts [Iterator α Id β] [IteratorLoop α Id Id] [BEq β] [Hashable β]
    (it : Iter (α := α) β) : HashMap β Nat :=
  let bump c := some (c.getD 0 + 1)
  it.fold (init := {}) (fun acc k => acc.alter k bump)

def Std.Iter.countP [Iterator α Id β]
    (it : Iter (α := α) β) (p : β → Bool) : Nat :=
  (it.filter p).length

def Std.Iter.findIdx? [Iterator α Id β] [IteratorLoop α Id Id]
    (it : Iter (α := α) β) (p : β → Bool) : Option Nat := Id.run do
  let mut idx := 0
  for x in it do
    if p x then
      return some idx
    idx := idx + 1
  return none

def Std.Iter.cons [Iterator α Id β]
    (x : β) (it : Iter (α := α) β) :=
  [x].iter.append it

def Std.Iter.zipNext [Iterator α Id β]
    (it : Iter (α := α) β) :=
  it.zip (it.drop 1)

def Std.Iter.uniform? [Iterator α Id β] [IteratorLoop α Id Id] [BEq β]
    (it : Iter (α := α) β) : Option β := Id.run do
  let mut first := none
  for x in it do
    match first with
    | none   => first := some x
    | some y => if x != y then return none
  return first
