safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (x:xr) = Just x

safeAdd :: Num a => a -> a -> Maybe a
safeAdd x y = Just (x+y)

headPlus3Bind xs = ((safeHead xs) >>= (safeAdd 3))

headPlus3BindDo xs = do
                        x <- (safeHead xs)
                        safeAdd 3 x