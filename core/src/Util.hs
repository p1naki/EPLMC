-- Original Author: Malvin Gattinger
-- Set of useful utility functions
-- Addendum By: Pinaki Chakraborty
--
-- REVIEW NOTES:
-- BUG identifies incorrect behaviour under the stated or
-- implied interpretation of a function.
-- PRECONDITION identifies an assumption required for correctness.
-- NOTE identifies important behaviour or limitations.

module Util
(
    alleq,
    alleqWith,
    anydiff,
    anydiffWith,
    alldiff,
    groupSortWith,
    apply,
    applyPartial,
    (!),
    (!=),
    powerList,
    powerSet,
    restrict,
    rtc,
    tc,
    Rel,
    Erel,
    Agent(..),
    bl,
    dom,
    fusion,
    seteq,
    subseteq,
    lfp
) where

import Data.List ((\\),find,groupBy,nub,sort,sortBy,union)
import qualified Data.List as List (foldl')


-- A binary relation represented as a list of ordered pairs.
--
-- NOTE:
-- This representation permits duplicate pairs and multiple
-- results for the same first component.

type Rel a b = [(a,b)]


-- An equivalence relation represented by its equivalence classes.
--
-- PRECONDITION:
-- A valid partition consists of nonempty, pairwise disjoint classes.
-- The type does not enforce these properties.

type Erel a = [[a]]


-- An agent identified by an integer.

data Agent = Agt Int
    deriving (Eq,Ord)

instance Show Agent where
    show (Agt n) = "Agent " ++ show n


-- Return True if at least two elements differ.
--
-- NOTE:
-- Empty and singleton lists return False.

anydiff :: Eq a => [a] -> Bool
anydiff = anydiffWith id


-- Return True if at least two elements differ after applying f.
--
-- NOTE:
-- The function compares transformed values, not the original elements.
-- For example:
--
--   anydiffWith length ["ab","cd"] == False

anydiffWith :: Eq b => (a -> b) -> [a] -> Bool
anydiffWith _ [] = False
anydiffWith f (x:xs) = any (f x /=) (map f xs)


-- Return True if all elements are equal.
--
-- NOTE:
-- The empty list returns True, following the usual interpretation
-- of universal quantification over an empty set.

alleq :: Eq a => [a] -> Bool
alleq = alleqWith id


-- Return True if all transformed values are equal.
--
-- NOTE:
-- Empty and singleton lists return True.

alleqWith :: Eq b => (a -> b) -> [a] -> Bool
alleqWith _ [] = True
alleqWith f (x:xs) = all (f x ==) (map f xs)


-- Return True if all elements are pairwise distinct.
--
-- NOTE:
-- The worst-case time complexity is O(n^2), because each element
-- is compared with the elements that follow it.

alldiff :: Eq a => [a] -> Bool
alldiff [] = True
alldiff (x:xs) = notElem x xs && alldiff xs


-- Sort elements according to f, then group elements with equal keys.
--
-- NOTE:
-- The Eq a constraint is unnecessary. The implementation only
-- requires Ord b, which also provides equality comparison for b.
--
-- NOTE:
-- f can be evaluated repeatedly during sorting and grouping.
-- This can be expensive if f performs substantial computation.

groupSortWith :: (Eq a, Ord b) => (a -> b) -> [a] -> [[a]]
groupSortWith f = groupBy (\ x y -> myCompare x y == EQ) . sortBy myCompare where
  myCompare x y = compare (f x) (f y)


-- Apply a finite relation as a lookup table.
--
-- PRECONDITION:
-- The relation must contain a pair whose first component equals left.
-- Otherwise, the function raises a runtime exception.
--
-- NOTE:
-- If the relation contains several pairs with the same first component,
-- lookup selects the first matching pair. It does not check that
-- the relation represents a mathematical function.

apply :: Show a => Show b => Eq a => Rel a b -> a -> b
apply rel left = case lookup left rel of
  Nothing -> error ("apply: Relation " ++ show rel ++ " not defined at " ++ show left)
  (Just this) -> this


-- Infix notation for apply.
--
-- NOTE:
-- Inherits the partial behaviour of apply.

(!) :: Show a => Show b => Eq a => Rel a b -> a -> b
(!) = apply


-- Apply a partial mapping, using the identity function when
-- the input does not occur in the mapping.
--
-- NOTE:
-- The function cannot distinguish an undefined input from
-- an explicitly mapped identity pair by its result alone.
--
-- NOTE:
-- Duplicate keys are resolved by selecting the first matching pair.

applyPartial :: Eq a => [(a,a)] -> a -> a
applyPartial rel left = case lookup left rel of
  Nothing     -> left
  (Just this) -> this


-- Infix notation for applyPartial.
--
-- NOTE:
-- The operator != is a mapping-application operator here.
-- It does not mean inequality.

(!=) :: Eq a => [(a,a)] -> a -> a
(!=) = applyPartial


-- Enumerate all subsets by choosing whether to include each
-- input element.
--
-- NOTE:
-- An input list of length n produces 2^n sublists, counting
-- duplicate results.
--
-- PRECONDITION:
-- If the result is interpreted as the mathematical power set,
-- the input elements should be distinct.
--
-- For example:
--
--   powerSet [1,1] == [[1,1],[1],[1],[]]
--
-- The result contains duplicate representations of {1}.

powerSet :: [a] -> [[a]]
powerSet []     = [[]]
powerSet (x:xs) = map (x:) pxs ++ pxs where pxs = powerSet xs


-- Compute the composition of two binary relations.
--
-- (x,z) belongs to the result if there exists y such that
-- (x,y) belongs to r and (y,z) belongs to s.
--
-- NOTE:
-- nub removes duplicate pairs from the computed result.
-- The implementation is quadratic in the sizes of the two
-- input relations before duplicate removal.

concatRel :: Eq a => Rel a a -> Rel a a -> Rel a a
concatRel r s = nub [ (x,z) | (x,y) <- r, (w,z) <- s, y == w ]


-- Repeatedly apply f until two consecutive values are equal.
--
-- NOTE:
-- The name lfp suggests computation of a least fixed point.
-- However, this implementation only detects a fixed point
-- reached by iteration.
--
-- PRECONDITION:
-- Termination requires the sequence
--
--   x, f x, f (f x), ...
--
-- to reach a value y satisfying f y == y.
--
-- A cycle of length greater than one causes nontermination.
--
-- For example:
--
--   lfp not True
--
-- alternates indefinitely between True and False.
--
-- NOTE:
-- To establish that the result is the least fixed point,
-- additional assumptions concerning an order, the initial
-- value, and f are necessary.

lfp :: Eq a => (a -> a) -> a -> a
lfp f x | x == f x  = x
        | otherwise = lfp f (f x)


-- Collect every element occurring in either component
-- of any pair in the relation.
--
-- NOTE:
-- The conventional domain of a binary relation contains
-- only its first components.
--
-- This implementation computes the union of the conventional
-- domain and range, also called the support of the relation.
--
-- For example:
--
--   dom [(1,2)] == [1,2]
--
-- This behaviour is required by rtc to include identity pairs
-- for all elements occurring in the relation.

dom :: Eq a => Rel a a -> [a]
dom r = nub (foldr (\ (x,y) -> ([x,y]++)) [] r)


-- Restrict each equivalence class to the specified domain.
-- Remove empty classes and duplicate class representations.
--
-- NOTE:
-- nub compares classes as lists, so their element order matters.
--
-- For example:
--
--   restrict [1,2] [[1,2],[2,1]]
--
-- returns:
--
--   [[1,2],[2,1]]
--
-- Although both lists represent the same mathematical set,
-- they are not equal as lists.
--
-- PRECONDITION:
-- If the result must have unique equivalence classes under
-- set equality, the input classes require normalisation.
--
-- NOTE:
-- Ord a is stronger than necessary for this implementation.
-- Eq a is sufficient.

restrict :: Ord a => [a] -> Erel a -> Erel a
restrict domain =  nub . filter (/= []) . map (filter (`elem` domain))


-- Compute the reflexive-transitive closure of a relation.
--
-- The initial approximation contains identity pairs for
-- every element occurring in the relation.
--
-- Each iteration adds pairs corresponding to longer paths.
--
-- NOTE:
-- Reflexivity is computed over dom r, which contains all
-- elements occurring in the relation.
--
-- No separate underlying domain is supplied.
--
-- For example:
--
--   rtc [] == []
--
-- If the intended domain contains isolated elements that
-- do not occur in r, their identity pairs are absent.
--
-- NOTE:
-- For finite input relations, the closure computation has
-- a finite set of possible pairs and eventually stabilises.

rtc :: Eq a => Rel a a -> Rel a a
rtc r = lfp (\ s -> s `union` concatRel r s) [(x,x) | x <- dom r ]


-- Compute the transitive closure of a relation.
--
-- The result contains pairs connected by paths of one
-- or more relation edges.
--
-- NOTE:
-- Identity pairs are introduced only when supported by
-- positive-length cycles.
--
-- For example:
--
--   tc [(1,2),(2,1)]
--
-- contains both (1,1) and (2,2).
--
-- NOTE:
-- Duplicate pairs already present in r are not necessarily
-- removed, because the initial approximation is r itself.
--
-- The closure is mathematically correct as a relation, but
-- its list representation is not necessarily duplicate-free.

tc :: Eq a => Rel a a -> Rel a a
tc r = lfp (\ s -> s `union` concatRel r s) r


-- Merge two ordered lists.
--
-- PRECONDITION:
-- Both input lists must be sorted in ascending order.
--
-- PRECONDITION:
-- If the result is intended to represent a mathematical
-- set union without duplicates, both inputs must also
-- contain distinct elements.
--
-- For example:
--
--   merge [1,1] [1,2] == [1,1,2]
--
-- The implementation removes a duplicate only when the
-- duplicate elements occur at the heads of different lists.
--
-- NOTE:
-- This function is used by mergeL and fusion.
-- Violating its preconditions can affect fusion.

merge :: Ord a => [a] -> [a] -> [a]
merge xs [] = xs
merge [] ys = ys
merge (x:xs) (y:ys) = case compare x y of
  EQ -> x : merge xs ys
  LT -> x : merge xs (y:ys)
  GT -> y : merge (x:xs) ys


-- Merge a collection of sorted lists.
--
-- PRECONDITION:
-- Each input list must satisfy the preconditions of merge.
--
-- NOTE:
-- foldl' evaluates the accumulator strictly, but does not
-- make this function correct for unsorted inputs.

mergeL :: Ord a => [[a]] -> [a]
mergeL = List.foldl' merge []


-- Determine whether two sorted lists share an element.
--
-- PRECONDITION:
-- Both input lists must be sorted in ascending order.
--
-- BUG IF PRECONDITION IS VIOLATED:
--
--   overlap [2,1] [1,3] == False
--
-- Both lists contain 1, so they overlap as mathematical sets.
-- The algorithm misses the common element because it assumes
-- sorted input.
--
-- NOTE:
-- fusion depends on this function.

overlap :: Ord a => [a] -> [a] -> Bool
overlap [] _  = False
overlap _  [] = False
overlap (x:xs) (y:ys) = case compare x y of
  EQ -> True
  LT -> overlap xs (y:ys)
  GT -> overlap (x:xs) ys


-- | Return the first equivalence class containing x.
--
-- PRECONDITION:
-- At least one class must contain x.
--
-- If no class contains x, raise an explicit lookup error.
--
-- NOTE:
-- If several classes contain x, only the first is returned.
-- The function does not check that the classes form a partition.

-- bl [[5,4],[3]] 3 = [3]
-- bl [[5,4],[3]] 4 = [5,4]
-- bl [[5,4],[3],[2,5]] 5 = [5,4]

bl :: Eq a => Erel a -> a -> [a]
bl r x = case find (elem x) r of
    Just equivalenceClass -> equivalenceClass
    Nothing -> error "bl: no equivalence class contains the element"


-- Merge overlapping classes, including classes connected
-- indirectly through other overlapping classes.
--
-- PRECONDITION:
-- Every input class must be sorted in ascending order.
-- For duplicate-free set representations, each class must
-- also contain distinct elements.
--
-- BUG IF PRECONDITION IS VIOLATED:
--
--   fusion [[2,1],[1,3]]
--
-- returns:
--
--   [[2,1],[1,3]]
--
-- The classes overlap at 1 but remain separate.
--
-- The expected fused class is:
--
--   [[1,2,3]]
--
-- The problem occurs because overlap assumes sorted lists.
--
-- NOTE:
-- Sorting and removing duplicates from each input class
-- before fusion would address this particular problem.
--
-- NOTE:
-- Empty input classes are preserved rather than discarded.
-- For example:
--
--   fusion [[]] == [[]]
--
-- This is not a valid partition if equivalence classes
-- are required to be nonempty.
--
-- Algorithm:
--
--   cs: classes that overlap directly with b.
--   xs: merge of b and all classes in cs.
--   ds: classes that overlap with the expanded class xs.
--
-- If cs == ds, no additional overlapping class was found.
-- Otherwise, the algorithm repeats with the expanded class.

fusion :: Ord a => [[a]] -> Erel a
fusion [] = []
fusion (b:bs) = let
    cs = filter (overlap b) bs
    xs = mergeL (b:cs)
    ds = filter (overlap xs) bs
  in if cs == ds then xs : fusion (bs \\ cs) else fusion (xs : bs)


-- Enumerate all subsets of the input list.
--
-- BUG IN ORIGINAL COMMENT:
-- The original comment claims that subsets are generated
-- in ascending order of cardinality.
--
-- This is incorrect.
--
-- For example:
--
--   powerList [1,2,3]
--
-- returns:
--
--   [ [], [3], [2], [2,3]
--   , [1], [1,3], [1,2], [1,2,3] ]
--
-- The subset [2,3], of cardinality 2, appears before
-- the subset [1], of cardinality 1.
--
-- NOTE:
-- The function enumerates subsets in recursive
-- include/exclude order, with exclusion first.
--
-- PRECONDITION:
-- Input elements should be distinct if the result is
-- interpreted as a mathematical power set without duplicates.

powerList  :: [a] -> [[a]]
powerList  [] = [[]]
powerList  (x:xs) =
  powerList xs ++ map (x:) (powerList xs)


-- Compare two lists after sorting them.
--
-- BUG IF MATHEMATICAL SET EQUALITY IS INTENDED:
--
--   seteq [1,1,2] [1,2] == False
--
-- Both lists represent the same mathematical set {1,2}.
--
-- Sorting removes differences in order but does not remove
-- duplicate occurrences.
--
-- The implementation actually checks multiset equality,
-- including element multiplicities.
--
-- PRECONDITION:
-- Both lists must contain distinct elements if this function
-- is used for ordinary set equality.

seteq :: Ord a => [a] -> [a] -> Bool
seteq as bs = sort as == sort bs


-- Determine whether every element of xs occurs in ys.
--
-- This implements ordinary set inclusion when lists are
-- interpreted as finite sets.
--
-- NOTE:
-- Duplicate occurrences in xs do not affect the result.
--
-- For example:
--
--   subseteq [1,1] [1] == True
--
-- This behaviour is consistent with mathematical subset
-- inclusion, where multiplicity is irrelevant.
--
-- NOTE:
-- The worst-case time complexity is O(m*n), where m and n
-- are the lengths of xs and ys.

subseteq :: Eq a => [a] -> [a] -> Bool
subseteq xs ys = all (`elem` ys) xs
