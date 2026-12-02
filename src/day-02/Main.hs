{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

module Main where

import Control.Monad.State (State, get, put, runState)
import Data.Foldable (maximumBy)
import Data.List (sort)
import Data.List.NonEmpty (group, head)
import Data.Map (Map)
import qualified Data.Map as Map
import Prelude hiding (head)

main :: IO ()
main = do
        putStrLn "Sequence:"
        s <- getLine
        putStrLn $ "Sequence: " ++ s
        putDistance s
    where
        putDistance =
                putStrLn
                        . maybe "ERROR" (show . fst)
                        -- . fmap (flip runState waypoints . getDistances)
                        . fmap (runState getDistanceMax . (,waypoints) . getProgramWaypoints)
                        . parseSequence

data Color
        = Red
        | Orange
        | Yellow
        | Green
        | Blue
        | Violet
        deriving (Eq, Ord, Show)

parseColor :: Char -> Maybe Color
parseColor 'r' = Just Red
parseColor 'o' = Just Orange
parseColor 'y' = Just Yellow
parseColor 'g' = Just Green
parseColor 'b' = Just Blue
parseColor 'v' = Just Violet
parseColor _ = Nothing

parseSequence :: String -> Maybe [Color]
parseSequence = mapM parseColor

waypoints :: [Color]
waypoints = cycle [Red, Orange, Yellow, Green, Blue, Violet]

moveToNextOrCurrent :: Color -> [Color] -> ([Color], Int)
moveToNextOrCurrent _ [] = ([], 0)
moveToNextOrCurrent c (w : wps)
        | w == c = (w : wps, 0)
        | otherwise = fmap succ (moveToNextOrCurrent c wps)

moveToNext :: Color -> [Color] -> ([Color], Int)
moveToNext _ [] = ([], 0)
moveToNext c (_ : wps) = fmap succ (moveToNextOrCurrent c wps)

getDistances :: [Color] -> State [Color] [Int]
getDistances = mapM $ \p -> do
        wps <- get
        let (wps', distance) = moveToNext p wps
        put wps'
        pure distance

getDistance :: [Color] -> State [Color] Int
getDistance = fmap sum . getDistances

getProgramWaypoints :: [Color] -> Map Color Int
getProgramWaypoints = Map.fromList . map (\xs -> (head xs, length xs)) . group . sort

-- >>> fmap getProgramWaypoints . parseSequence $ "rybryb"
-- Just (fromList [(Red,2),(Yellow,2),(Blue,2)])

programRemoveWaypoint :: Color -> Map Color Int -> Map Color Int
programRemoveWaypoint = Map.alter $ \case
        Nothing -> Nothing
        Just 1 -> Nothing
        Just n -> Just (n - 1)

possibleMoves :: Map Color Int -> [Color] -> [(Map Color Int, [Color], Int)]
possibleMoves p wps =
        map
                ( \(c, _) ->
                        let
                                p' = programRemoveWaypoint c p
                                (wps', distance) = moveToNext c wps
                         in
                                (p', wps', distance)
                )
                $ Map.toList p

getDistancesMax :: State (Map Color Int, [Color]) [Int]
getDistancesMax = do
        (p, wps) <- get
        if (p == Map.empty)
                then pure []
                else do
                        let (p', wps', distance) = maximumBy (\(_, _, d1) (_, _, d2) -> d1 `compare` d2) (possibleMoves p wps)
                        put (p', wps')
                        distances <- getDistancesMax
                        pure $ distance : distances

getDistanceMax :: State (Map Color Int, [Color]) Int
getDistanceMax = fmap sum getDistancesMax
