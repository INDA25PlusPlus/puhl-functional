-- ============ Fibonacci =============
fib :: Int -> Int
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)


-- ============ Reverse List =============
reverse_lst :: [Int] -> [Int]
reverse_lst [] = []
reverse_lst (head : tail) = reverse_lst(tail) ++ [head]


-- ============ Find median length of all words in list =============
len :: [a] -> Int -> Int
len [] depth = depth
len (head : tail) depth = len tail (depth + 1)

merge_lst :: [Int] -> [Int] -> [Int]
merge_lst a [] = a
merge_lst [] b = b
merge_lst lst1@(head1 : tail1) lst2@(head2 : tail2)
    | head1 <= head2 = [head1] ++ merge_lst tail1 lst2
    | otherwise = [head2] ++ merge_lst lst1 tail2

sort_lst :: [Int] -> [Int] -> [Int]
sort_lst [] [] = []
sort_lst [] [b] = [b]
sort_lst [a] [b]
    | a <= b = [a, b]
    | otherwise = [b, a]
sort_lst lst1@(head : tail) lst2
    | len lst1 0 > len lst2 0 = sort_lst tail (lst2 ++ [head])
    | otherwise = merge_lst (sort_lst lst1 []) (sort_lst lst2 [])

median_len' :: [Int] -> Int -> Int -> Float
median_len' [] _ _ = 0.0
median_len' (head : tail) 0 1 = fromIntegral head
median_len' (a : b : tail) 0 0 = (fromIntegral a + fromIntegral b) / 2.0
median_len' (head : tail) depth is_odd = median_len' tail (depth - 1) is_odd

median_len :: [String] -> Float
median_len lst = median_len' (sort_lst (map (\str -> len str 0) lst) []) ((div (len_lst + 1) 2) - 1) (mod len_lst 2)
    where len_lst = len lst 0


-- ============ Main =============
main :: IO( )
main = do
    print (fib 7)
    print (reverse_lst [1, 2, 3])
    print (median_len ["Hello", "No", "Interesting", "AAAA"])
