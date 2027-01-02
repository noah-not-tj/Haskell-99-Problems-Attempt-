--46 Truth tables for logical expressions
import Text.Printf (printf)

type BoolFunc = Bool -> Bool -> Bool

and' :: BoolFunc
and' a b 
  | a && b    = True
  | otherwise = False

nand' :: BoolFunc
nand' a b = not $ and' a b
  
or' :: BoolFunc
or' a b 
  | a         = True
  | b         = True
  | otherwise = False

nor' :: BoolFunc
nor' a b = not $ or' a b

xor' :: BoolFunc
xor' a b 
  | a && b    = False
  | otherwise = or' a b

table :: BoolFunc -> [(Bool, Bool, Bool)]
table f = [(False, False, f False False),
              (False, True, f False True),
              (True, False, f True False),
              (True, True, f True True)]
              
printRow :: (Bool, Bool, Bool) -> IO ()
printRow (a,b,o) = do
  printf "| %-6s | %-6s | %-6s |\n" (show a) (show b) (show o)
  printf "| %-6d | %-6d | %-6d |\n" (fromEnum a) (fromEnum b) (fromEnum o)

  putStrLn "|--------------------------|"
                    
printTable :: [(Bool, Bool, Bool)] -> IO ()
printTable xs = do
  mapM_ printRow xs 

  
main :: IO () 
main = do 
    putStrLn "| A      |B       |O       |"
    putStrLn "|--------------------------|"
    let cp = table (\a b -> (and' a b))
    printTable cp 
    --putStrLn "|--------------------------|"

--47 Universal Logic Gates (ABSOLUTE INSANITY)
nand' :: Bool -> Bool -> Bool
nand' a b = not (a && b)

evaluateCircuit :: [(Int, Int)] -> Bool -> Bool -> Bool
evaluateCircuit gates a b = last $ evaluateNodes gates []
  where 
    evaluateNodes :: [(Int, Int)] -> [Bool] -> [Bool]
    evaluateNodes [] list = list
    evaluateNodes ((x,y):xs) list =
      let valX = check x
          valY = check y
          curr_result = valX `nand'` valY
      in evaluateNodes xs $ list ++ [curr_result]
      where 
        check :: Int -> Bool
        check (-1) = a
        check (-2) = b
        check x    = list !! (x-1)
        
main :: IO ()
main = do
  let cp = evaluateCircuit [(-1,-1),(-2,-2),(1,2)] False False
  print cp

--49 Gray Codes (binary is sooooo fun in haskell)
intToBinary :: Integral a => a -> [a]
intToBinary 0 = [0]
intToBinary n = reverse $ helper n
  where
    helper 0 = []
    helper x = let (d, m) = x `divMod` 2
               in m : helper d 
               
-- G = B ^ (B >> 1)
binaryToGray :: Integral a => [a] -> [a]
binaryToGray [] = []
binaryToGray bin = xor $ lsl bin
  where 
    lsl ys = 0 : init ys
    
    xor = zipWith (\x y -> if x /= y then 1 else 0) bin 

gray :: Int -> [String]
gray x = map (concat . map show . pad ) (map blah [0..(2^x - 1)])
  where 
    blah n = binaryToGray $ intToBinary n
    pad xs = replicate (x - length xs) 0 ++ xs

main :: IO() 
main = do
  print $ gray 3

--50 Huffman Codes (shrug shrug shrug fun)
import Data.List (sortBy)
import Data.Ord (comparing)

data Huffman a = Leaf Int a | Fork Int (Huffman a) (Huffman a)
  deriving (Show, Eq)
  
weight :: Huffman Char -> Int
weight (Leaf w _)   = w
weight (Fork w _ _) = w

merge :: Huffman Char -> Huffman Char -> Huffman Char
merge x y = Fork (weight x + weight y) x y

huffman :: [(Char, Int)] -> [(Char, String)]
huffman xs = format (encode (sortBy (comparing weight) (list xs)))
  where 
    list = map (\(x, y) -> Leaf y x)
    
format :: Huffman Char -> [(Char, String)]
format (Leaf _ x) = [(x, "")];
format (Fork _ xl xr) = map (\(c, s) -> (c, "0" ++ s)) (format xl) ++
                        map (\(c, s) -> (c, "1" ++ s)) (format xr)

encode :: [(Huffman Char)] -> Huffman Char
encode [x] = x
encode list = 
  -- get two lowest
  let (x:y:xs) = list
  -- merge
      t = merge x y
  -- readjust weights
     in encode $ sortBy (comparing weight) (t : xs)

main :: IO() 
main = do
  print $ huffman [('a',45),('b',13),('c',12),('d',16),('e',9),('f',5)] 
  
--51 politics 
import System.Random 
import Data.List (sortOn)

shuffleList :: RandomGen g => [a] -> g -> ([a], g)
shuffleList xs gen =
  let (g1, g2) = split gen
      weights = take (length xs) (randoms g1 :: [Int])
      shuffled = map snd (sortOn fst (zip weights xs))
  in (shuffled, g2)
      
corrupt :: RandomGen g => g -> Int -> [Bool] -> [Bool]
corrupt g num list = 
  let (shuffled, _) = shuffleList [1..(length list)] g
      indexes = take num shuffled
      zipped = zip [1..(length list)] list
      flipped = map (\(id, val) -> if (id notElem indexes) then (id, val) else (id, not val)) (zipped)
  in (map snd flipped)
  
errorCorrectingEncode :: [Bool] -> [Bool]
errorCorrectingEncode = concatMap (replicate 3)

group :: Int -> [Bool] -> [[Bool]]
group _ [] = []
group n xs = as : group n bs
  where (as, bs) = splitAt n xs
  
check :: [Bool] -> Bool
check (a:b:c:[]) = (a && b) || (b && c) || (a && c)

errorCorrectingDecode :: [Bool] -> [Bool]
errorCorrectingDecode xs =
  let sorted = group 3 xs
  in map check sorted

main :: IO() 
main = do
  print $ errorCorrectingDecode $ corrupt (mkStdGen 111) 2 $ errorCorrectingEncode [False, True, True, False, True]


-- 52 conjunctive normal form

import Data.List (nub)

data Formula
  = Value Bool
  | Variable String
  | Complement Formula
  | Disjoin [Formula]
  | Conjoin [Formula]
  deriving (Eq, Ord, Show)

cleanup :: Formula -> Formula
cleanup = deTaut . deDup . flatten

deDup :: Formula -> Formula
deDup (Disjoin xs) = (Disjoin (nub (map deDup xs))) -- ??? doesn't seem right, not recursive idk
deDup (Conjoin xs) = (Conjoin (nub (map deDup xs))) -- ??? 
deDup x            = x

deTaut :: Formula -> Formula
deTaut (Disjoin xs) 
  | any (\x -> (Complement x) elem xs' || x == Value True) xs' = Value True
  | otherwise = (Disjoin (filter (/= Value False) xs'))
    where xs' = map deTaut xs  
deTaut (Conjoin xs)
  | any (\x -> Complement x elem xs' || x == Value False) xs' = Value False
  | otherwise = (Conjoin (filter (/= Value True) xs'))
    where xs' = map deTaut xs
deTaut x = x

flatten :: Formula -> Formula
flatten (Conjoin xs) = (Conjoin (concatMap (unwrapConjoin . flatten) xs))
flatten (Disjoin xs) = (Disjoin (concatMap (unwrapDisjoin . flatten) xs))
flatten x            = x

cartesian :: [[a]] -> [[a]]
cartesian [] = [[]]
cartesian (xs:xss) = [x : ys | x <- xs, ys <- cartesian xss]

unwrapDisjoin :: Formula -> [Formula]
unwrapDisjoin (Disjoin xs) = xs
unwrapDisjoin x = [x]

unwrapConjoin :: Formula -> [Formula]
unwrapConjoin (Conjoin xs) = xs
unwrapConjoin x = [x]
  
distribute :: Formula -> Formula
distribute (Conjoin xs) = Conjoin (map distribute xs)
distribute (Disjoin xs) = (Conjoin (map Disjoin combinations))
  where
    children = map distribute xs
    conjunctLists = map unwrapConjoin children
    combinations = cartesian conjunctLists
distribute x = x

nnf :: Formula -> Formula
nnf (Complement (Value a))      = (Value (not a))
nnf (Complement (Complement x)) = nnf x
nnf (Complement (Disjoin xs))   = Conjoin (map (nnf . Complement) xs)
nnf (Complement (Conjoin xs))   = Disjoin (map (nnf . Complement) xs)
nnf (Disjoin xs)                = Disjoin (map nnf xs)
nnf (Conjoin xs)                = Conjoin (map nnf xs)
nnf x                           = x

toConjunctiveNormalForm :: Formula -> Formula
toConjunctiveNormalForm = pretty . cleanup . distribute . nnf

pretty :: Formula -> Formula
pretty (Conjoin xs) = Conjoin (map wrapDis xs)
  where
    wrapDis d@(Disjoin _) = d
    wrapDis literal = (Disjoin [literal])
    
pretty d@(Disjoin _) = (Conjoin [d])
pretty literal = (Conjoin [Disjoin [literal]])

main :: IO() 
main = do
  print $ toConjunctiveNormalForm $ Complement $ Disjoin [Variable "X", Variable "Y"]

-- Resolution rule
import Data.List (nub)

data Formula
  = Value Bool
  | Variable String
  | Complement Formula
  | Disjoin [Formula]
  | Conjoin [Formula]
  deriving (Eq, Ord, Show)

cleanup :: Formula -> Formula
cleanup = deTaut . deDup . flatten

deDup :: Formula -> Formula 
deDup (Disjoin xs) = (Disjoin (nub (map deDup xs))) -- ??? doesn't seem right, not recursive idk
deDup (Conjoin xs) = (Conjoin (nub (map deDup xs))) -- ??? 
deDup x            = x

deTaut :: Formula -> Formula
deTaut (Disjoin xs) 
  | any (\x -> (Complement x) `elem` xs' || x == Value True) xs' = Value True
  | otherwise = (Disjoin (filter (/= Value False) xs'))
    where xs' = map deTaut xs  
deTaut (Conjoin xs)
  | any (\x -> Complement x `elem` xs' || x == Value False) xs' = Value False
  | otherwise = (Conjoin (filter (/= Value True) xs'))
    where xs' = map deTaut xs
deTaut x = x

flatten :: Formula -> Formula
flatten (Conjoin xs) = (Conjoin (concatMap (unwrapConjoin . flatten) xs))
flatten (Disjoin xs) = (Disjoin (concatMap (unwrapDisjoin . flatten) xs))
flatten x            = x

cartesian :: [[a]] -> [[a]]
cartesian [] = [[]]
cartesian (xs:xss) = [x : ys | x <- xs, ys <- cartesian xss]

unwrapDisjoin :: Formula -> [Formula]
unwrapDisjoin (Disjoin xs) = xs
unwrapDisjoin x = [x]

unwrapConjoin :: Formula -> [Formula]
unwrapConjoin (Conjoin xs) = xs
unwrapConjoin x = [x]
  
distribute :: Formula -> Formula
distribute (Conjoin xs) = Conjoin (map distribute xs)
distribute (Disjoin xs) = (Conjoin (map Disjoin combinations))
  where
    children = map distribute xs
    conjunctLists = map unwrapConjoin children
    combinations = cartesian conjunctLists
distribute x = x

nnf :: Formula -> Formula
nnf (Complement (Value a))      = (Value (not a))
nnf (Complement (Complement x)) = nnf x
nnf (Complement (Disjoin xs))   = Conjoin (map (nnf . Complement) xs)
nnf (Complement (Conjoin xs))   = Disjoin (map (nnf . Complement) xs)
nnf (Disjoin xs)                = Disjoin (map nnf xs)
nnf (Conjoin xs)                = Conjoin (map nnf xs)
nnf x                           = x

toConjunctiveNormalForm :: Formula -> Formula
toConjunctiveNormalForm =  pretty . cleanup . distribute . nnf

pretty :: Formula -> Formula
pretty (Conjoin xs) = Conjoin (map wrapDis xs)
  where
    wrapDis d@(Disjoin _) = d
    wrapDis literal = (Disjoin [literal])
    
pretty d@(Disjoin _) = (Conjoin [d])
pretty literal = (Conjoin [Disjoin [literal]])



res :: [Formula] -> [Formula]
res [] = []
res xs = 
  let total = concatMap unwrapDisjoin xs  
      potential = [x | x <- total, (nnf (Complement x)) `elem` total] 
  in case potential of
    [] -> [(Value False)]
    (x:_) -> 
      let nx = nnf (Complement x)
          pX = concatMap unwrapDisjoin [g | g <- xs, x `elem` (unwrapDisjoin g)] 
          nX = concatMap unwrapDisjoin [g | g <- xs, nx `elem` (unwrapDisjoin g)] 
          
          combined = filter (\y -> y /= x && y/= nx) (nX ++ pX) 
          final = [a | a <- xs, 
                      (not (x `elem` unwrapDisjoin a))
                    && (not (nx `elem` unwrapDisjoin a))]   
                      
      in if null combined
        then []
        else
        res $ (Disjoin combined) : final
          
  

isTheorem :: [Formula] -> Formula -> Bool
isTheorem kb x = null $ res $ concatMap unwrapConjoin $ (nnf (Complement x) : map toConjunctiveNormalForm kb)

main :: IO ()
main = do
  print $ isTheorem [Disjoin [Variable "P", Variable "Q"], 
                     Disjoin [Complement (Variable "P"), Variable "R"]] 
                     
                    (Disjoin [Variable "Q", Variable "R"])
 
