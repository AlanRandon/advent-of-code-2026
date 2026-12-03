module Main where

import Data.List ((!?))

main :: IO ()
main = interact (show . countRotatedSquares '#' . lines) >> putStrLn ""

maybeToList :: Maybe [a] -> [a]
maybeToList = maybe [] id

mapFst3 :: (a -> d) -> (a, b, c) -> (d, b, c)
mapFst3 f (x, y, z) = (f x, y, z)

fst3 :: (a, b, c) -> a
fst3 (x, _, _) = x

findIndices :: (Eq a) => a -> [a] -> [Int]
findIndices x = map fst . filter ((x ==) . snd) . zip [1 ..]

listParts :: (Eq a) => [a] -> [(Int, a, [a])]
listParts [] = []
listParts (x : xs) = (0, x, xs) : map (mapFst3 (+ 1)) (listParts xs)

-- >>> listParts "#.##"h
-- [(0,'#',".##"),(1,'.',"##"),(2,'#',"#"),(3,'#',"")]

findRowPairs :: (Eq a) => [a] -> [(a, Int, Int)]
findRowPairs xs = do
        (i, x, xs') <- listParts xs
        j <- findIndices x xs'
        pure (x, i, i + j)

-- >>> findRowPairs "#.##"
-- [('#',0,2),('#',0,3),('#',2,3)]

countSquares :: (Eq a) => a -> [[a]] -> Int
countSquares corner xs =
        sum $
                do
                        (_, topRow, rows) <- listParts xs
                        (_, tl, tr) <- filter ((== corner) . fst3) (findRowPairs topRow)
                        let sideLength = tr - tl - 1
                        let bottomRow = maybeToList (rows !? sideLength)
                        (_, bl, br) <- filter ((== corner) . fst3) (findRowPairs bottomRow)
                        if (tl == bl && tr == br) then pure 1 else []

-- >>> (countSquares '#' . lines) "#..#\n.##.\n.##.\n#..#"
-- >>> (countSquares '#' . lines) "#####\n#####\n#####\n#####\n#####"
-- 2
-- 30

countRotatedSquares :: (Eq a) => a -> [[a]] -> Int
countRotatedSquares corner xs =
        sum $ do
                (ay, aRow) <- zip [0 ..] xs
                (ax, a) <- zip [0 ..] aRow
                (by, bRow) <- (zip [ay ..] . drop ay) xs
                (bx, b) <- (zip [ax ..] . drop ax) bRow
                let diffY = by - ay
                let diffX = bx - ax
                let isDifferent = diffX > 0
                let (cx, cy) = (ax - diffY, ay + diffX)
                let (dx, dy) = (bx - diffY, by + diffX)
                let c = (xs !? cy) >>= (!? cx)
                let d = (xs !? dy) >>= (!? dx)
                if (a == corner && b == corner && c == Just corner && d == Just corner && isDifferent)
                        then pure 1
                        else []

-- >>> (countRotatedSquares '#' . lines) ".#...\n....#\n.....\n#....\n...#."
-- >>> (countRotatedSquares '#' . lines) "..#..\n.....\n#...#\n.....\n..#.."
-- >>> (countRotatedSquares '#' . lines) "#...#\n.....\n.....\n.....\n#...#"
-- >>> (countRotatedSquares '#' . lines) "#..#..#\n.......\n.......\n#..#..#\n.......\n.......\n#..#..#"
-- >>> (countRotatedSquares '#' . lines) "#.###\n.##.#\n##.##\n.#.#.\n.##.#"
-- 1
-- 1
-- 1
-- 6
-- 5
