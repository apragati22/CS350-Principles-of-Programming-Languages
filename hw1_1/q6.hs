encode []     = []
encode (x:xs) = encodeIter 1 x xs 
    where
        encodeIter n x [] = [(x, n)]
        encodeIter n x (y:ys)
            | x == y    = encodeIter (n + 1) x ys
            | otherwise = (x, n) : encodeIter 1 y ys

repeatN 0 _ = []
repeatN k v = v : repeatN (k-1) v

decode [] = []
decode ((x,n):xs) = (repeatN n x) ++ (decode xs)
