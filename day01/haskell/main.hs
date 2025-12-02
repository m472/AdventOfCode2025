parse :: String -> Int
parse ('L' : rest) = -(read rest)
parse ('R' : rest) = read rest

(.+) :: Int -> Int -> Int
(.+) a b = (a + b) `mod` 100

part1 :: [Int] -> Int
part1 numbers = length $ filter (== 0) $ scanl (.+) 50 numbers

(..+) :: (Int, Int) -> Int -> (Int, Int)
(..+) (pos, count) n =
    let sum = (pos + n)
        countRots pos sum
            | sum <= 0 =
                let off 0 = 0
                    off n = 1
                 in off pos + ((-sum) `div` 100)
            | otherwise = sum `div` 100
     in (sum `mod` 100, count + countRots pos sum)

part2 :: [Int] -> Int
part2 = snd . foldl (..+) (50, 0)

main :: IO ()
main = do
    content <- readFile "day01/input.txt"
    let numbers = map parse $ lines content
    print $ part1 numbers
    print $ part2 numbers
