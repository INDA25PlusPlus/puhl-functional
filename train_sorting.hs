-- https://open.kattis.com/problems/trainsorting
import Data.List (maximumBy)
import Data.Ord (comparing)

get_first(a, _, _) = a
get_second(_, b, _) = b
get_third(_, _, c) = c

longest_min_max :: Int -> [(Int, Int, Int)] -> [(Int, Int, Int)]
longest_min_max c acc =
    let 
        potential_inc = (0, 0, -1) : (filter (\(_, _, car) -> car > c) acc)
        potential_dec = (0, 0, -1) : filter (\(_, _, car) -> car < c) acc

        max_inc = get_first (maximumBy (comparing get_first) potential_inc)
        max_dec = get_second (maximumBy (comparing get_second) potential_dec)
        new_triple = (max_inc + 1, max_dec + 1, c)
    in new_triple : acc

-- Taken from https://po.kattis.com/help/haskell
readInput = (map read) . words
writeOutput = unlines . (map show)

main = interact (writeOutput . solve . readInput)

solve [] = []
solve (cars_len : cars) = do
    let cars_len = length cars

    let min_max = foldr longest_min_max [] cars

    let longest = (fmap (\(_, mini, cari) -> fmap (\(maxj, _, carj) -> if carj > cari then maxj + mini else 1) min_max) min_max)
    let ans = if cars_len == 0 then 0 else max 1 (maximum (map maximum longest))
    [ans]