{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveTraversable #-}

module AoC.Utils where

import Data.Function (on)
import Data.Char
import Data.List
import Data.List.Split (splitOn)
import qualified Data.Set as Set
import Data.Set (Set)
import qualified Data.Map as Map
import Data.Map (Map)
import Text.Read


-- parse every int in a string to a list of ints, ignoring non-digit characters
parseInts :: String  -> [Int]
parseInts = foldr getInt [] . groupBy ((==) `on` isDigit)
    where
        getInt str ls = case (readMaybe str) of
            Nothing -> ls
            Just n -> n:ls


-- splits a string by lines but parts which are seperated by an empty
-- line are grouped together
groupByEmptyLines :: String -> [[String]]
groupByEmptyLines = map lines . splitOn "\n\n"


-- get common elements from a list of sets
intersections :: Ord a => [Set a] -> Set a
intersections ss = foldl Set.intersection (head ss) (tail ss)


-- take every nth element from a list
takeEvery :: Int -> [a] -> [a]
takeEvery n [] = []
takeEvery n (x:ls) = x : takeEvery n (drop (n-1) ls)


-- zipWith but append the rest of the longer list with f' mapped on it
zipWithLong :: (a -> b) -> (a -> a -> b) -> [a] -> [a] -> [b]
zipWithLong f' _ a [] = map f' a
zipWithLong f' _ [] b = map f' b
zipWithLong f' f (a:as) (b:bs) = f a b : zipWithLong f' f as bs


linesWith :: (String -> a) -> String -> [a]
linesWith f = map f . lines


counter :: Ord a => [a] -> Map a Int
counter = Map.fromListWith (+) . (flip zip) [1, 1..]


-- check whether all elements in a list are unique
unique :: Ord a => [a] -> Bool
unique ls = length ls == Set.size (Set.fromList ls)

-- sliding window with window size n
slide :: Int -> [a] -> [[a]]
slide n [] = []
slide n ls = take n ls : slide n (tail ls)

-- sliding window but also apply f
slideWith :: ([a] -> b) -> Int -> [a] -> [b]
slideWith f n = map f . slide n


enumerate :: [a] -> [(Int, a)]
enumerate = zip [0..]

takeWhileInclusive :: (a -> Bool) -> [a] -> [a]
takeWhileInclusive _ [] = []
takeWhileInclusive f (x:xs) = x : if f x then takeWhileInclusive f xs else []

applyN :: Int -> (a -> a) -> a -> a
applyN 0 f x = x
applyN n f x = applyN (n-1) f (f x)

-------------------------------------------------- Tree stuff -----------

data Tree a = Node { getValue :: a }
            | Tree { getValue :: a, getChildren :: [Tree a] }
            deriving (Show, Eq, Foldable)

instance Functor Tree where
    fmap f (Tree x children) = Tree (f x) (map (fmap f) children)
    fmap f (Node x) = Node (f x)

-- try do to down the tree according to the values in the list
-- eg walk [1,2,3] Tree 1 [Tree 2 [Node 3], Node 4, Tree 5 []]
-- would return Just Node 3
walk :: Eq a => [a] -> Tree a -> Maybe (Tree a)
walk = walkBy (==)

-- see walk
walkBy :: (a -> b -> Bool) -> [b] -> Tree a -> Maybe (Tree a)
walkBy f (x:[]) tree = if f (getValue tree) x then Just tree else Nothing
walkBy f (x1:x2:xs) tree = case tree of
    Node _ -> Nothing  -- we can't walk into a node
    Tree y children -> if f y x1
        then
            case find ((flip f x2) . getValue) children of
                Just subtree -> walkBy f (x2:xs) subtree
                Nothing -> Nothing
        else
            Nothing

isNode :: Tree a -> Bool
isNode (Node _) = True
isNode _ = False

prettyShow :: Show a => Tree a -> String
prettyShow tree = prettyShow' 0 tree ++ "\n"
    where
        prettyShow' depth node@(Node _) = replicate depth ' ' ++ show node
        prettyShow' depth (Tree x children) = replicate depth ' ' ++ "Tree " ++ show x ++ " [\n" ++ (intercalate "\n" $ map (prettyShow' (depth + 4)) children) ++ "\n" ++ replicate depth ' ' ++ "]"

------------------------------------------- end of tree stuff -------------

diff :: (Num a) => [a] -> [a]
diff []     = []
diff (_:[]) = []
diff (x1:x2:xs) = (x2-x1) : diff (x2:xs)


-- get the coefficients a_i in base n of a base-10 number x
-- x = sum_i a_i * n^i; the n^0 digit goes last
baseCoefficients :: Int -> Int -> [Int]
baseCoefficients n x = reverse $ baseCoefficients' n 0 x
    where
        baseCoefficients' n i x
            | x == 0 = [0]
            | n ^ i > x = []
            | otherwise = (x `div` (n^i)) `mod` n : baseCoefficients' n (i+1) x

-- the inverse of baseCoefficients
fromBaseCoefficients :: Int -> [Int] -> Int
fromBaseCoefficients n cs = sum $ zipWith (\m c -> c * n^m) [0..] (reverse cs)
