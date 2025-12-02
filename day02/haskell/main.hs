import Data.List (nub)

splitOn :: (Eq a) => a -> [a] -> [[a]]
splitOn ch xs = splitOn' ch xs []
  where
    splitOn' :: (Eq a) => a -> [a] -> [a] -> [[a]]
    splitOn' _ [] acc = [reverse acc]
    splitOn' ch (x : xs) acc
        | x == ch = reverse acc : splitOn' ch xs []
        | otherwise = splitOn' ch xs (x : acc)

parse :: String -> (Int, Int)
parse s =
    let [start, end] = splitOn '-' s
     in (read start, read end)

numDigits :: Int -> Int
numDigits n
    | n < 0 = error "negative numbers are not supported"
    | n < 10 = 1
    | otherwise = 1 + numDigits (n `div` 10)

isInRange :: Int -> (Int, Int) -> Bool
isInRange n (start, end) = n >= start && n <= end

generateFakes :: [Int]
generateFakes = [n + n * 10 ^ numDigits n | n <- [1 ..]] 
 
generateFakes2 :: Int -> [Int]
generateFakes2 maximum' = concatMap gen [2.. numDigits maximum']
  where
    gen k = takeWhile (<= maximum') [repeatDigits n k | n <- [1 .. ]]
    repeatDigits n 1 = error "must be repeated multiple times"
    repeatDigits n times = sum $ map (\i -> n * (10 ^ (i * numDigits n))) [0 .. times - 1]

main :: IO ()
main = do
    content <- readFile "./day02/input.txt"

    let ranges = map parse $ splitOn ',' content
    let highest = maximum $ map snd ranges
    let checkRanges = filter (\c -> any (isInRange c) ranges)

    -- part 1
    let candidates = takeWhile (<= highest) generateFakes
    print $ sum $ checkRanges candidates

    
    -- part 2
    let candidates2 = generateFakes2 highest
    print $ sum $ nub $ checkRanges candidates2
