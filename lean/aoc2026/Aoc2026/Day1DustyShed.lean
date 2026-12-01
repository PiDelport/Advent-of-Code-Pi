import Std.Data.TreeMap.Basic


import Aoc2026.Basic

def ID := Nat
deriving instance OfNat for ID
deriving instance Mul for ID
deriving instance Ord for ID

def sample : IO (List ID) := parseInputNat "day-01-example.txt"
-- #eval sample

def input : IO (List ID) := parseInputNat "day-01-input.txt"

-- Part 1

-- Preliminary: TreeMap does not have an equivalent of fromListWith?
def treeFromListWith (mergeFn : β → β → β) (kvs : List (α × β)) cmp : Std.TreeMap α β cmp :=
  List.foldl
    (fun acc kv =>
      Std.TreeMap.mergeWith
        (fun _ => mergeFn)
        acc
        {(kv.1, kv.2)}
    )
    {}
    kvs

def histogram (ks : List α) cmp : Std.TreeMap α Nat cmp :=
  treeFromListWith Nat.add (List.map (·, 1) ks) cmp

-- #eval histogram [1, 1, 1, 2, 2, 3] compare

-- Preliminary: no sortOn?
def sortOn (xs : List α) (proj : α -> β) (le : β → β → Bool) : List α :=
  List.mergeSort xs (fun a b => le (proj a) (proj b))

-- #eval sortOn [1, 1, 1, 2, 2, 3] Neg.neg (·≤·)

def sortFrequency (ids : List ID) : List ID :=
  histogram ids compare
    |> Std.TreeMap.toList
    |> (sortOn · Prod.snd (·≤·))
    |> List.map Prod.fst

-- #eval sortFrequency [1, 1, 1, 2, 2, 3]

def mostCommon n ids :=
  sortFrequency ids
    |> List.reverse
    |> List.take n

def solution1 := List.prod ∘ mostCommon 3

#eval solution1 <$> sample
#eval solution1 <$> input

-- Part 2

def leastCommon n ids :=
  sortFrequency ids
    |> List.take n

def solution2 := List.prod ∘ leastCommon 3

#eval solution2 <$> sample
#eval solution2 <$> input
