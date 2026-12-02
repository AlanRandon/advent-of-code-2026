{-# LANGUAGE LambdaCase #-}

module Main where

import Data.List (sort, sortOn)
import Data.List.NonEmpty (group, head)
import Text.Read (readMaybe)
import Prelude hiding (head)

main :: IO ()
main =
        interact $
                ( \case
                        Just n -> show n ++ "\n"
                        Nothing -> "Error: invalid id\n"
                )
                        . productIds (take 3 . leastCommon)

mostCommon :: (Ord a, Eq a) => [a] -> [a]
mostCommon =
        map head
                . sortOn (negate . length)
                . group
                . sort

leastCommon :: (Ord a, Eq a) => [a] -> [a]
leastCommon =
        map head
                . sortOn length
                . group
                . sort

-- >>> mostCommon [1,2,3,1,2,2,2,1,3]
-- [2,1,3]

productIds :: ([String] -> [String]) -> String -> Maybe Int
productIds = ((fmap product . mapM readMaybe) .) . (. lines)
