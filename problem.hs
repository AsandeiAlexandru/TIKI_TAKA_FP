module Main where

-- Pitch dimensions (105m x 68m)
pitchL, pitchW :: Double
pitchL = 105.0
pitchW = 68.0

precision :: Int
precision = 3

type Point = (Double, Double)

-- 1. Fast Corecursive PRNG using `iterate` (64-bit Knuth LCG, zero external imports)
randomDoubles :: Int -> [Double]
randomDoubles seed =
  map (\s -> fromIntegral (s `div` 65536) / 4294967296.0) $
    iterate
      (\s -> (6364136223846793005 * s + 1442695040888963407) `mod` (2 ^ (48 :: Int)))
      (fromIntegral seed :: Integer)

-- Infinite corecursive stream of random points on the 105 x 68 pitch
randomPoints :: Int -> [Point]
randomPoints seed = pairPoints (randomDoubles seed)
  where
    pairPoints (u : v : rest) = (u * pitchL, v * pitchW) : pairPoints rest
    pairPoints _              = []

distance :: Point -> Point -> Double
distance (x1, y1) (x2, y2) =
  sqrt ((x1 - x2) ^ (2 :: Int) + (y1 - y2) ^ (2 :: Int))

-- 2. Infinite corecursive Tiki-Taka game state stream via `iterate`
-- State: (posC, posD, cHasBall, remainingRandomPoints)
passStream :: Int -> [Double]
passStream seed =
  let (p0 : p1 : pts) = randomPoints seed
      step (c, d, True,  r : rs) = (r, d, False, rs) -- C passes & moves to r; D freezes
      step (c, d, False, r : rs) = (c, r, True,  rs) -- D passes & moves to r; C freezes
      step st                    = st
      states = iterate step (p0, p1, True, pts)
   in map (\(c, d, _, _) -> distance c d) states

-- 3. Strict 3-ary Reduction Tree (matches your C++ `evaluate_tree` & `combine_children`)
data TernaryTree a
  = Leaf !a
  | Node !(TernaryTree a) !(TernaryTree a) !(TernaryTree a)

-- Unfolds a ternary tree of height `h` from the infinite pass stream
buildTree :: Int -> [Double] -> (TernaryTree [Double], [Double])
buildTree 0 xs =
  let leafData = take precision xs
   in leafData `seq` (Leaf leafData, drop precision xs)
buildTree h xs =
  let (c1, xs1) = buildTree (h - 1) xs
      (c2, xs2) = buildTree (h - 1) xs1
      (c3, xs3) = buildTree (h - 1) xs2
   in (Node c1 c2 c3, xs3)

-- Averages 3 child lists element-by-element (your C++ `combine_children`)
combineChildren :: [Double] -> [Double] -> [Double] -> [Double]
combineChildren = zipWith3 (\a b c -> (a + b + c) / 3.0)

-- Folds the ternary tree bottom-up into the root list
evaluateTree :: TernaryTree [Double] -> [Double]
evaluateTree (Leaf xs)    = xs
evaluateTree (Node l m r) =
  combineChildren (evaluateTree l) (evaluateTree m) (evaluateTree r)

averageArray :: [Double] -> Double
averageArray xs = sum xs / fromIntegral (length xs)

main :: IO ()
main = do
  putStrLn "Enter tree height (recommended 11 to 14):"
  input <- getLine
  let height = read input :: Int
      (tree, _) = buildTree height (passStream 123456789)
      root = evaluateTree tree
  putStrLn $ "Root elements: " ++ show root
  putStrLn $ "Estimated average pass length: " ++ show (averageArray root) ++ " m"