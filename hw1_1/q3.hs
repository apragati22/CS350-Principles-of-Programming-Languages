prepend _ []         = []
prepend y (x:xs)   = (y:x) : (prepend y xs)

interleave x []     = [[x]]
interleave x (y:ys) = (x:(y:ys)) : (prepend y (interleave x ys))

interleaveAll _ []       = []
interleaveAll x (y:ys) = (interleave x y) ++ (interleaveAll x ys)

permute []     = [[]]
permute (x:xs) = (interleaveAll x (permute xs))