-- Simply Typed Lambda Calculus Implementation in Haskell
-- Author: Implementation for CS350 Project
-- Date: October 31, 2025

import Data.List (union, (\\))

-- ============================================================================
-- Question 1: Data type for λ terms
-- ============================================================================

-- Variables are represented as characters
type Var = Char

-- Lambda terms can be:
-- - Variables
-- - Lambda abstractions (λx.M)
-- - Applications (M N)
data Lterm = V Var
          | L Var Lterm
          | A Lterm Lterm
          deriving (Eq)

-- List of all possible variables
allVars :: [Var]
allVars = ['a'..]

-- ============================================================================
-- Question 2: Express λ terms in our syntax
-- ============================================================================

-- (a) (λc.cc)
lterm2a :: Lterm
lterm2a = L 'c' (A (V 'c') (V 'c'))

-- (b) (λc.cd)
lterm2b :: Lterm
lterm2b = L 'c' (A (V 'c') (V 'd'))

-- (c) (λx.xy)(λy.xy)
lterm2c :: Lterm
lterm2c = A (L 'x' (A (V 'x') (V 'y'))) (L 'y' (A (V 'x') (V 'y')))

-- (d) (λy.x)y
lterm2d :: Lterm
lterm2d = A (L 'y' (V 'x')) (V 'y')

-- (e) (λy.x)a
lterm2e :: Lterm
lterm2e = A (L 'y' (V 'x')) (V 'a')

-- ============================================================================
-- Question 3: Pretty printing routine for λ terms
-- ============================================================================

instance Show Lterm where
  show = prettyPrint

prettyPrint :: Lterm -> String
prettyPrint (V x) = [x]
prettyPrint (L x body) = "(λ" ++ [x] ++ "." ++ prettyPrint body ++ ")"
prettyPrint (A t1 t2) = "(" ++ prettyPrint t1 ++ " " ++ prettyPrint t2 ++ ")"

-- ============================================================================
-- Question 4: Substitution algorithm with variable capture handling
-- ============================================================================

-- Free variables of a Lterm
freeVars :: Lterm -> [Var]
freeVars (V x) = [x]
freeVars (L x body) = (freeVars body) \\ [x]
freeVars (A t1 t2) = (freeVars t1) `union` (freeVars t2)

-- Bound variables of a Lterm
boundVars :: Lterm -> [Var]
boundVars (V x) = []
boundVars (L x body) = x : (boundVars body)
boundVars (A t1 t2) = (boundVars t1) `union` (boundVars t2)

-- All variables appearing in a Lterm
allVarsInLterm :: Lterm -> [Var]
allVarsInLterm (V x) = [x]
allVarsInLterm (L x body) = x : allVarsInLterm body
allVarsInLterm (A t1 t2) = allVarsInLterm t1 `union` allVarsInLterm t2

-- Generate a fresh variable not in the given list
freshVar :: [Var] -> Var
freshVar used = head (allVars \\ used)

-- Substitution: substitute all free occurrences of x in term with replacement
-- N[x := M]
substitute :: Lterm -> Var -> Lterm -> Lterm
substitute (V y) x lM = if y == x then lM else (V y)
substitute (A a b) x lM = A (substitute a x lM) (substitute b x lM)
substitute (L y lN) x lM = if y == x -- x(=y) is not free
                            then L y lN 
                         else if y `notElem` (freeVars lM) -- simple case, y is not free in M
                            then L y (substitute lN x lM) 
                         else -- variable capture case, y is free in M => rename y in M
                            let z = freshVar ((allVarsInLterm lN) `union` (allVarsInLterm lM) `union` [x])
                                renamedN = substitute lN y (V z)
                            in L z (substitute renamedN x lM)

-- ============================================================================
-- Question 5: beta reduction using substitution
-- ============================================================================

-- Single step beta reduction
-- Returns Nothing if no reduction is possible, Just term if reduction occurred
betaReduce :: Lterm -> Maybe Lterm

-- Single variable cannot be reduced
betaReduce (V x) = Nothing

-- L x M case -> try to reduce M
betaReduce (L x lM) = 
  case betaReduce lM of
    Just lM' -> Just (L x lM')
    Nothing -> Nothing

-- A a b case : a is of form (λx.M) -> beta-reduction: (λx.M) N -> M[x := N]
betaReduce (A (L x lM) lN) = Just (substitute lM x lN)

-- A a b case : a is not of form (λx.M) -> try to reduce a, if not possible try to reduce b
betaReduce (A t1 t2) = 
  case betaReduce t1 of
    Just t1' -> Just (A t1' t2)
    Nothing  -> case betaReduce t2 of
                  Just t2' -> Just (A t1 t2')
                  Nothing  -> Nothing

-- Perform beta-reduction until normal form is reached
betaReduceNormal :: Lterm -> Lterm
betaReduceNormal term = 
  case betaReduce term of
    Nothing    -> term
    Just term' -> betaReduceNormal term'

-- ============================================================================
-- Question 6: alpha reduction (alpha conversion / alpha renaming)
-- ============================================================================

-- alpha-reduction: rename bound variables
-- alphaRename old new term: renames bound variable 'old' to 'new' in term
alphaRename :: Var -> Var -> Lterm -> Lterm
alphaRename old new (V x) = V x

alphaRename old new (L x body) = if x == old 
                                    then L new (substitute body old (V new))
                                 else L x (alphaRename old new body)
alphaRename old new (A t1 t2) = A (alphaRename old new t1) (alphaRename old new t2)

-- alpha-conversion: convert a term to an alpha-equivalent form with fresh variables
-- This systematically renames all bound variables to fresh ones
alphaConvert :: Lterm -> Lterm
alphaConvert term = alphaConvertHelper term []
  where
    alphaConvertHelper :: Lterm -> [Var] -> Lterm
    alphaConvertHelper (V x) _ = V x

    alphaConvertHelper (L x body) used =
      let fresh = freshVar (used `union` allVarsInLterm body)
          renamedBody = substitute body x (V fresh)
      in L fresh (alphaConvertHelper renamedBody (fresh : used))

    alphaConvertHelper (A t1 t2) used =
      A (alphaConvertHelper t1 used) (alphaConvertHelper t2 used)

-- ============================================================================
-- Question 7: beta reduction with alpha renaming
-- ============================================================================

-- Enhanced beta reduction that performs alpha renaming when necessary
-- This ensures that variable capture is avoided during reduction
betaReduceWithAlpha :: Lterm -> Maybe Lterm
betaReduceWithAlpha (V x) = Nothing

-- beta-reduction with automatic alpha-renaming
betaReduceWithAlpha (A (L x body) arg) = 
  let freeInArg = freeVars arg
      freeInBody = freeVars body
      boundInBody = boundVars body
      -- Check if any free variable in arg would be captured
      captured = freeInArg `intersect'` boundInBody
  in if null captured
     then Just (substitute body x arg)
     else -- Need to alpha-rename to avoid capture
          let converted = alphaConvert (L x body)
          in case converted of
               L x' body' -> Just (substitute body' x' arg)
               _          -> Nothing
  where
    intersect' xs ys = [x | x <- xs, x `elem` ys]

-- Try to reduce the function part
betaReduceWithAlpha (A t1 t2) = 
  case betaReduceWithAlpha t1 of
    Just t1' -> Just (A t1' t2)
    Nothing  -> case betaReduceWithAlpha t2 of
      Just t2' -> Just (A t1 t2')
      Nothing  -> Nothing

-- Try to reduce the body of abstraction
betaReduceWithAlpha (L x body) = 
  case betaReduceWithAlpha body of
    Just body' -> Just (L x body')
    Nothing    -> Nothing

-- Full beta reduction with alpha renaming until normal form
betaReduceNormalWithAlpha :: Lterm -> Lterm
betaReduceNormalWithAlpha term = 
  case betaReduceWithAlpha term of
    Nothing    -> term
    Just term' -> betaReduceNormalWithAlpha term'

-- ============================================================================
-- Testing and Example Usage
-- ============================================================================

-- Test cases
test1 :: IO ()
test1 = do
  putStrLn "=== Question 2 and 3: Lambda Lterm Representations with Pretty Print==="
  putStrLn $ "2a. (λc.cc) = " ++ show lterm2a
  putStrLn $ "2b. (λc.cd) = " ++ show lterm2b
  putStrLn $ "2c. (λx.xy)(λy.xy) = " ++ show lterm2c
  putStrLn $ "2d. (λy.x)y = " ++ show lterm2d
  putStrLn $ "2e. (λy.x)a = " ++ show lterm2e
  putStrLn ""

test2 :: IO ()
test2 = do
  putStrLn "=== Question 4: Substitution Test ==="
  let lterm = L 'y' (A (V 'x') (V 'y'))
  let s = V 'z'
  putStrLn $ "Original: " ++ show lterm
  putStrLn $ "Substitute x with z: " ++ show (substitute lterm 'x' s)
  putStrLn ""
  
  putStrLn "Testing variable capture prevention:"
  let lterm2 = L 'y' (A (V 'x') (V 'y'))
  let s2 = V 'y'
  putStrLn $ "Original: " ++ show lterm2
  putStrLn $ "Substitute x with y (should rename bound y): " ++ show (substitute lterm2 'x' s2)
  putStrLn ""

test3 :: IO ()
test3 = do
  putStrLn "=== Question 5: Beta Reduction Test ==="
  let lterm = A (L 'x' (V 'x')) (V 'y')
  putStrLn $ "Original: " ++ show lterm
  putStrLn $ "After beta-reduction: " ++ show (betaReduceNormal lterm)
  putStrLn ""

  let lterm2 = A (L 'x' (A (V 'x') (V 'x'))) (V 'y')
  putStrLn $ "Original: " ++ show lterm2
  putStrLn $ "After beta-reduction: " ++ show (betaReduceNormal lterm2)
  putStrLn ""

test4 :: IO ()
test4 = do
  putStrLn "=== Question 6: Alpha Reduction Test ==="
  let lterm = L 'x' (A (V 'x') (V 'y'))
  putStrLn $ "Original: " ++ show lterm
  putStrLn $ "After alpha-renaming x to z: " ++ show (alphaRename 'x' 'z' lterm)
  putStrLn $ "After alpha-conversion: " ++ show (alphaConvert lterm)
  putStrLn ""

test5 :: IO ()
test5 = do
  putStrLn "=== Question 7: Beta Reduction with Alpha Renaming ==="
  -- Example where alpha-renaming is needed
  let lterm = A (L 'x' (L 'y' (A (V 'x') (V 'y')))) (V 'y')
  putStrLn $ "Original: " ++ show lterm
  putStrLn $ "After beta-reduction with alpha-renaming: " ++ show (betaReduceNormalWithAlpha lterm)
  putStrLn ""

  let lM = (L 'x' (A (V 'x') (V 'x')))
      lP = (L 'x' (L 'y' (V 'x')))
      lterm2 = (A (A (A (L 'x' (L 'y' (L 'z' (A (A (V 'x') (V 'z')) (A (V 'y') (V 'z')))))) lP) lM) lM)
  putStrLn $ "Original: " ++ show lterm2
  putStrLn $ "After beta-reduction with alpha-renaming: " ++ show (betaReduceNormalWithAlpha lterm2)
  putStrLn ""

test6 :: IO ()
test6 = do
  putStrLn "=== Additional Test: Infinite reductions 1 ==="
  let omega = A (L 'x' (A (V 'x') (V 'x'))) (L 'y' (A (V 'y') (V 'y')))
  putStrLn $ "Original: " ++ show omega
  putStrLn $ "After beta-reduction with alpha-renaming: " ++ show (betaReduceNormalWithAlpha omega)
  putStrLn ""

test7 :: IO ()
test7 = do
  putStrLn "=== Additional Test: Infinite reductions 2 ==="
  let omega = A (L 'x' (A (V 'x') (A (V 'x') (V 'x')))) (L 'y' (A (V 'y') (A (V 'y') (V 'y'))))
  putStrLn $ "Original: " ++ show omega
  putStrLn $ "After beta-reduction with alpha-renaming: " ++ show (betaReduceNormalWithAlpha omega)
  putStrLn ""

-- Rename bound variable in a nested abstraction
testAlpha1 :: IO ()
testAlpha1 = do
  let term = L 'x' (L 'y' (A (V 'x') (V 'y')))
  putStrLn $ "Original: " ++ show term
  putStrLn $ "Rename x to z: " ++ show (alphaRename 'x' 'z' term)
  putStrLn $ "Rename y to w: " ++ show (alphaRename 'y' 'w' term)
  putStrLn $ "Alpha convert: " ++ show (alphaConvert term)
  putStrLn ""

-- Check renaming when free and bound variable overlap
testAlpha2 :: IO ()
testAlpha2 = do
  let term = L 'x' (A (V 'x') (V 'y'))
  putStrLn $ "Original: " ++ show term
  putStrLn $ "Rename x to y (should avoid conflict): " ++ show (alphaRename 'x' 'y' term)
  putStrLn $ "Alpha convert: " ++ show (alphaConvert term)
  putStrLn ""

-- Reduction forcing alpha-renaming in argument capture
testBetaAlpha1 :: IO ()
testBetaAlpha1 = do
  let term = A (L 'x' (L 'y' (A (V 'x') (V 'y')))) (V 'y')
  putStrLn $ "Original: " ++ show term
  putStrLn $ "After beta-reduction with alpha: " ++ show (betaReduceNormalWithAlpha term)
  putStrLn ""

-- Application with nested abstractions and overlapping variables
testBetaAlpha2 :: IO ()
testBetaAlpha2 = do
  let term = A (L 'x' (A (L 'y' (A (V 'x') (V 'y'))) (V 'x'))) (V 'y')
  putStrLn $ "Original: " ++ show term
  putStrLn $ "After beta-reduction with alpha: " ++ show (betaReduceNormalWithAlpha term)
  putStrLn ""

-- Self-application of abstraction with shared free/bound name
testBetaAlpha3 :: IO ()
testBetaAlpha3 = do
  let term = A (L 'x' (A (V 'x') (V 'y'))) (V 'x')
  putStrLn $ "Original: " ++ show term
  putStrLn $ "After beta-reduction with alpha: " ++ show (betaReduceNormalWithAlpha term)
  putStrLn ""

-- Run all tests
runAllTests :: IO ()
runAllTests = do
  test1
  test2
  test3
  test4
  test5
  -- test6
  -- test7
  testAlpha1
  testAlpha2
  testBetaAlpha1
  testBetaAlpha2
  testBetaAlpha3

-- Main function for quick testing
main :: IO ()
main = runAllTests

