{-# LANGUAGE BangPatterns #-}
module Algorithm where

import Data.Char (ord, chr)
import GHC.Arr (Array, (!), listArray)

-- ┌───────────────────────────┐
-- │ GENERAL-PURPOSE FUNCTIONS │
-- └───────────────────────────┘

factorial :: Integer -> Integer
factorial n = product [1..n]

factorial' :: Integer -> Integer -> Integer
factorial' n m = product [(n-m+1)..n]

cnk :: Integer -> Integer -> Integer
cnk n k = div (factorial' n k) (factorial k)

length' :: [a] -> Integer
length' = toInteger . length

dropElementInfo :: ([a], Integer) -> (Integer, Integer)
dropElementInfo (src, m) = (length' src, m)

shiftString :: Integer -> String -> String
shiftString amt = map (chr . fromInteger . (`mod` 128) . (+ amt) . toInteger . ord)

arrFromList :: [a] -> Array Integer a
arrFromList lst = listArray (0, toInteger $ length lst - 1) lst

firstPrimes :: [Integer]
firstPrimes = [
    2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41,
    43, 47, 53, 59, 61, 67, 71, 73, 79, 83, 89, 97,
    101, 103, 107, 109, 113, 127, 131, 137, 139, 149,
    151, 157, 163, 167, 173, 179, 181, 191, 193, 197,
    199, 211, 223, 227, 229, 233, 239, 241, 251, 257,
    263, 269, 271, 277, 281, 283, 293, 307, 311, 313,
    317, 331, 337, 347, 349, 353, 359, 367, 373, 379,
    383, 389, 397, 401, 409, 419, 421, 431, 433, 439,
    443, 449, 457, 461, 463, 467, 479, 487, 491, 499
  ]

firstPrimesSq :: [(Integer, Integer)]
firstPrimesSq = [(p, p * p) | p <- firstPrimes]

getCoprimeFactors :: Integer -> [Integer]
getCoprimeFactors = go firstPrimesSq
  where
  go :: [(Integer, Integer)] -> Integer -> [Integer]
  go _ 1 = []
  go [] n = [n]
  go ((p,p2):rest) n
    | p2 > n = [n]
    | otherwise = case divideOut p n of
        (1, _) -> go rest n
        (pk, n') -> pk : go rest n'
  divideOut :: Integer -> Integer -> (Integer, Integer)
  divideOut p = loop 1
    where
    loop !pk !m = case quotRem m p of
      (m', 0) -> loop (p * pk) m'
      _ -> (pk, m)

-- ┌────────────────────┐
-- │ SUBSTITUTION TABLE │
-- └────────────────────┘

randomSeqLen :: Integer
randomSeqLen = 64

randomSeq :: Array Integer Integer
randomSeq = arrFromList [
    26, 42, 5, 10, 3, 52, 60, 46, 0, 17, 8, 33, 51,
    54, 35, 62, 24, 15, 6, 41, 44, 37, 20, 19, 53, 12,
    30, 32, 47, 21, 11, 63, 45, 22, 31, 16, 48, 18,
    50, 34, 57, 59, 9, 23, 28, 43, 25, 4, 13, 55, 49,
    14, 36, 29, 27, 7, 2, 61, 39, 58, 38, 1, 40, 56
  ]

epsilon :: Integer -> Integer
epsilon n = case divMod n randomSeqLen of
  (0, m) -> randomSeq ! m
  (d, m) -> randomSeq ! m + randomSeqLen * epsilon d

-- ┌────────────────────────────────────────────────────┐
-- │ PREDEFINED STRINGS FROM WHICH HASHES WILL BE DRAWN │
-- └────────────────────────────────────────────────────┘

type Config = [([Char], Integer)]

sourceLower :: [Char]
sourceLower = "ckapzfitqdxnwehrolmbyvsujg"

sourceUpper :: [Char]
sourceUpper = "RQLIANBKJYVWPTEMCZSFDOGUHX"

sourceSpecial :: [Char]
sourceSpecial = "=!*@?$%#&-+^"

sourceNumbers :: [Char]
sourceNumbers = "1952074386"

maxConfiguration :: Config
maxConfiguration = [(sourceLower, 26), (sourceUpper, 26), (sourceSpecial, 12), (sourceNumbers, 10)]

defaultConfiguration :: Config
defaultConfiguration = [(sourceLower, 8), (sourceUpper, 8), (sourceSpecial, 5), (sourceNumbers, 4)]

mediumConfiguration :: Config
mediumConfiguration = [(sourceLower, 5), (sourceUpper, 5), (sourceSpecial, 5), (sourceNumbers, 5)]

shortConfiguration :: Config
shortConfiguration = [(sourceLower, 4), (sourceUpper, 4), (sourceSpecial, 4), (sourceNumbers, 4)]

anlongConfiguration :: Config
anlongConfiguration = [(sourceLower, 7), (sourceUpper, 7), (sourceNumbers, 7)]

anshortConfiguration :: Config
anshortConfiguration = [(sourceLower, 4), (sourceUpper, 4), (sourceNumbers, 4)]

pinCodeConfiguration :: Config
pinCodeConfiguration = [(sourceNumbers, 4)]

mediumPinCodeConfiguration :: Config
mediumPinCodeConfiguration = [(sourceNumbers, 6)]

longPinCodeConfiguration :: Config
longPinCodeConfiguration = [(sourceNumbers, 8)]

-- ┌───────────────────┐
-- │ NUMBER ENCRYPTION │
-- └───────────────────┘

-- phi :: [Integer] -> Integer -> Integer
-- phi [] _ = 0
-- phi (b:rest) m = ((mc + epsilon mn) `mod` b) + b * phi rest mn
--   where (mn, mc) = divMod m b
--
-- encryptWithNS :: Int -> Integer -> [Integer] -> Integer -> Integer -> Integer
-- encryptWithNS 0 _ _ m _ = m
-- encryptWithNS rounds n lst m k = encryptWithNS (rounds - 1) n lst' (phi lst m) k2
--   where
--   (k2, k1) = divMod k n
--   lst' = shuffleList lst k1

encryptInRange :: Integer -> Integer -> Integer -> Integer
encryptInRange = undefined

-- ┌───────────────────────────┐
-- │ HASH GENERATING FUNCTIONS │
-- └───────────────────────────┘

mapSelection :: (a -> Integer -> b) -> (a -> Integer) -> ([a] -> Integer -> [b])
mapSelection _ _ [] _ = []
mapSelection f spr (a : as) key =
  (\ (kd, km) -> (f a km) : mapSelection f spr as kd)
  (divMod key $ spr a)

composeSelection :: (a -> Integer -> b) -> (a -> Integer) -> (b -> Integer -> c) -> (a -> Integer -> c)
composeSelection f spr g a key =
  (\ (kd, km) -> let b = f a km in g b kd)
  (divMod key $ spr a)

chooseOrdered :: (Eq a) => ([a], Integer) -> Integer -> [a]
chooseOrdered (_, 0) _ = []
chooseOrdered ([], _) _ = []
chooseOrdered (src, m) key = curElt : chooseOrdered (filter (/= curElt) src, m - 1) keyDiv
  where
  (keyDiv, keyMod) = divMod key $ length' src
  curElt = src !! fromIntegral keyMod

shuffleList :: (Eq a) => [a] -> Integer -> [a]
shuffleList src = chooseOrdered (src, length' src)

shuffleListSpread :: Integer -> Integer
shuffleListSpread n = chooseOrderedSpread (n, n)

shuffleListSpread' :: [a] -> Integer
shuffleListSpread' = shuffleListSpread . length'

chooseOrderedSpread :: (Integer, Integer) -> Integer
chooseOrderedSpread (n, m) = factorial' n m

chooseOrderedSpread' :: ([a], Integer) -> Integer
chooseOrderedSpread' = chooseOrderedSpread . dropElementInfo

mergeTwoLists :: ([a], [a]) -> Integer -> [a]
mergeTwoLists ([], lst2) _ = lst2
mergeTwoLists (lst1, []) _ = lst1
mergeTwoLists (elt1:rest1, elt2:rest2) key
  | curKey < spr1 = elt1 : mergeTwoLists (rest1, elt2:rest2) curKey
  | otherwise = elt2 : mergeTwoLists (elt1:rest1, rest2) (curKey - spr1)
  where
  spr1 = mergeTwoListsSpread (length' rest1, length' rest2 + 1)
  spr2 = mergeTwoListsSpread (length' rest1 + 1, length' rest2)
  curKey = mod key (spr1 + spr2)

mergeTwoListsSpread :: (Integer, Integer) -> Integer
mergeTwoListsSpread (m1, m2) = div (factorial (m1 + m2)) (factorial m1 * factorial m2)

mergeTwoListsSpread' :: ([a], [a]) -> Integer
mergeTwoListsSpread' (lst1, lst2) = mergeTwoListsSpread (length' lst1, length' lst2)

mergeLists :: [[a]] -> Integer -> [a]
mergeLists [] _ = []
mergeLists [l] _ = l
mergeLists [l1, l2] key = mergeTwoLists (l1, l2) key
mergeLists (l:ls) key =
  (\ (kd,km) -> mergeTwoLists (l, mergeLists ls km) kd)
  (divMod key $ mergeListsSpread $ map length' ls)

mergeListsSpread :: [Integer] -> Integer
mergeListsSpread amts = div (factorial $ sum amts) (product $ map factorial amts)

mergeListsSpread' :: [[a]] -> Integer
mergeListsSpread' = mergeListsSpread . map length'

chooseAndMerge :: (Eq a) => [([a], Integer)] -> Integer -> [a]
chooseAndMerge = composeSelection
  (mapSelection chooseOrdered chooseOrderedSpread')
  (product . map chooseOrderedSpread')
  mergeLists

chooseAndMergeSpread :: [(Integer, Integer)] -> Integer
chooseAndMergeSpread amts = (product . map chooseOrderedSpread) amts * (mergeListsSpread . map snd) amts

chooseAndMergeSpread' :: [([a], Integer)] -> Integer
chooseAndMergeSpread' = chooseAndMergeSpread . map dropElementInfo

getPassword :: (Eq a) => [([a], Integer)] -> Integer -> Integer -> [a]
getPassword cfg p k = chooseAndMerge cfg k1
  where k1 = encryptInRange (chooseAndMergeSpread' cfg) p k
