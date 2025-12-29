rev [] = []
rev (x:xs) = rev(xs) ++ [x]

last_element list1 = (head (rev list1))