module Main where

-- dimensiuniile terenului (105m x 68m)
pitchL, pitchW :: Double
pitchL = 105.0
pitchW = 68.0

precision :: Int
precision = 3

type Point = (Double, Double)

-- 1. generatoru de numere random cu iterate (LCG pe 64 biti, fara importuri externe)
randomDoubles :: Int -> [Double]
randomDoubles seed =
  map (\s -> fromIntegral (s `div` 65536) / 4294967296.0) $
    iterate
      (\s -> (6364136223846793005 * s + 1442695040888963407) `mod` (2 ^ (48 :: Int)))
      (fromIntegral seed :: Integer)

-- sir infinit de puncte random pe terenul de 105 pe 68
randomPoints :: Int -> [Point]
randomPoints seed = pairPoints (randomDoubles seed)
  where
    pairPoints (u : v : rest) = (u * pitchL, v * pitchW) : pairPoints rest
    pairPoints _              = []

distance :: Point -> Point -> Double
distance (x1, y1) (x2, y2) =
  sqrt ((x1 - x2) ^ (2 :: Int) + (y1 - y2) ^ (2 :: Int))

-- 2. stream infinit pt pasele tiki-taka cu iterate
-- starea e (pozC, pozD, cAreMingea, restuDePuncte)
passStream :: Int -> [Double]
passStream seed =
  let (p0 : p1 : pts) = randomPoints seed
      step (c, d, True,  r : rs) = (r, d, False, rs) -- C paseaza si se duce la r, D ramane pe loc
      step (c, d, False, r : rs) = (c, r, True,  rs) -- D paseaza si se duce la r, C sta pe loc
      step st                    = st
      states = iterate step (p0, p1, True, pts)
   in map (\(c, d, _, _) -> distance c d) states

-- 3. arbore ternar strict pt reducere
data TernaryTree a
  = Leaf !a
  | Node !(TernaryTree a) !(TernaryTree a) !(TernaryTree a)

-- construieste arborele de inaltime h din streamu de pase
buildTree :: Int -> [Double] -> (TernaryTree [Double], [Double])
buildTree 0 xs =
  let leafData = take precision xs
   in leafData `seq` (Leaf leafData, drop precision xs)
buildTree h xs =
  let (c1, xs1) = buildTree (h - 1) xs
      (c2, xs2) = buildTree (h - 1) xs1
      (c3, xs3) = buildTree (h - 1) xs2
   in (Node c1 c2 c3, xs3)

-- face media pe fiecare pozitie din cele 3 liste copil
combineChildren :: [Double] -> [Double] -> [Double] -> [Double]
combineChildren = zipWith3 (\a b c -> (a + b + c) / 3.0)

-- evalueaza arborele de jos in sus pana la radacina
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