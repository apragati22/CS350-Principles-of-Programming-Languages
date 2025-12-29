myreverse list = reviter list []
    where
        reviter [] ans     = ans
        reviter (x:xs) ans = reviter xs (x:ans)