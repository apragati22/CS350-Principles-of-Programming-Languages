data Expr a = Var a | Val Int | Add ( Expr a ) ( Expr a ) deriving Show

instance Functor Expr where
    fmap f (Var a) = Var (f a)
    fmap _ (Val n) = Val n
    fmap f (Add expr1 expr2) = Add (fmap f expr1) (fmap f expr2)

instance Applicative Expr where
    pure = Var
    (Var f) <*> e = fmap f e
    (Val n) <*> e = Val n
    (Add expr1 expr2) <*> e = Add (expr1 <*> e) (expr2 <*> e)

instance Monad Expr where
    return = pure
    (Var a) >>= f = f a
    (Val n) >>= f = Val n
    (Add expr1 expr2) >>= f = Add (expr1 >>= f) (expr2 >>= f)
