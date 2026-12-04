{-# LANGUAGE LambdaCase #-}

module Main where

import Data.Char (isSpace)
import Data.List (find, transpose)
import Data.List.Split (chunksOf)

main :: IO ()
main =
        interact
                ( -- show
                  -- . sum
                  -- . map (minValidSeqLength . parts)
                  -- . lines
                  show
                        . minValidSeqLength
                        . parts
                        . filter (not . isSpace)
                )
                >> putStrLn ""

data Part = ColorPart Char | UnknownPart

part :: Char -> Part
part '?' = UnknownPart
part x = ColorPart x

parts :: String -> [Part]
parts = map part

isEqualityClass :: (a -> a -> Bool) -> [a] -> Bool
isEqualityClass _ [] = True
isEqualityClass f (x : xs) = foldr ((&&) . (f x)) True xs && isEqualityClass f xs

-- >>> isEqualityClass (==) [1,1,1]
-- >>> isEqualityClass (==) [1,1,2]
-- >>> isEqualityClass (==) [1,1,2]
-- True
-- False

partEquality :: Part -> Part -> Bool
partEquality = curry $ \case
        (UnknownPart, _) -> True
        (_, UnknownPart) -> True
        (ColorPart x, ColorPart y) -> x == y

-- >>> isEqualityClass partEquality (parts "r??")
-- >>> isEqualityClass partEquality (parts "r?b")
-- True
-- False

isSeqLengthValid :: Int -> [Part] -> Bool
isSeqLengthValid l =
        all (isEqualityClass partEquality)
                . transpose
                . chunksOf l

-- >>> isSeqLengthValid 1 (parts "rgbrgbrgbr")
-- >>> isSeqLengthValid 3 (parts "rgbrgbrgbr")
-- >>> isSeqLengthValid 2 (parts "o??v???y")
-- False
-- True
-- False

minValidSeqLength :: [Part] -> Int
minValidSeqLength xs = case find (flip isSeqLengthValid xs) [1 ..] of
        Just l -> l
        Nothing -> length xs

-- >>> minValidSeqLength (parts "o??v???y")
-- 5
