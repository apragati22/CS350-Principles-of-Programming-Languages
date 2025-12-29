data NestedList a = Singleton a | List [NestedList a]

list1 = List [List [Singleton 1]] -- represents [[1]]
list2 = List [List [Singleton 1], Singleton 1, List [Singleton 1]] -- represents [[1],1,[1]]
list3 = List [List [List [Singleton 1]], Singleton 1] -- represents [[[1]],1]

flatten :: NestedList a -> [a]
flatten (Singleton a) = [a]
flatten (List [])     = []
flatten (List (x:xs)) = flatten x ++ flatten (List xs)
