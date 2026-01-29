-- https://open.kattis.com/problems/bank
import Data.Bits
import Data.Word (Word64)
import Data.List (sortBy)
import Data.Ord (comparing)

pair_up :: [Word64] -> [(Word64, Word64)]
pair_up [] = []
pair_up [a] = []
pair_up (a : b : tail) = (a, b) : pair_up tail

process_customer :: (Word64, Word64) -> (Word64, Word64) -> (Word64, Word64)
process_customer (cash, time) (sum, taken_minutes)
    | change < taken_minutes = (sum, taken_minutes)
    | otherwise              = (sum + cash, taken_minutes .|. change)
    where
        bit = setBit 0 (fromIntegral (63 - time))
        change = taken_minutes + bit

-- Taken from https://po.kattis.com/help/haskell
readInput = (map read) . words
writeOutput = unlines . (map show)

main = interact (writeOutput . solve . readInput)

solve [] = []
solve (n : t : input) = do
    let customers = pair_up input
    let sorted_customers = sortBy (comparing fst) customers
    let result = foldr process_customer (0, 0) sorted_customers
    [fst result]