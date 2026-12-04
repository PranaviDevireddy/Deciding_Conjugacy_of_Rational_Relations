module Main where

import Data.Char (isSpace)
import Data.List (isInfixOf, isSuffixOf)
import Data.Maybe (isJust)
import System.IO


type Pair = (String, String)
data Expr = Expr [Pair] [Expr] 
          deriving (Eq, Show)

data Kind = Inner | Outer 
          deriving (Eq, Show)

data Wset = No_witness
  | Unique Kind String   
  | Infinite Pair        
  deriving (Eq, Show)


primroot :: String -> String
primroot "" = ""
primroot w  = head [ r | n <- [1 .. length w]
                       , length w `mod` n == 0
                       , let r = take n w
                       , concat (replicate (length w `div` n) r) == w ]

primpair :: Pair -> Pair
primpair (u, v) = (primroot u, primroot v)

conj :: String -> String -> Bool
conj u v = length u == length v && (u == v || v `isInfixOf` (u ++ u))

conjpair :: Pair -> Bool
conjpair = uncurry conj

swap :: Pair -> Pair
swap (a, b) = (b, a)

add_pair :: Pair -> Pair -> Pair
add_pair (a, b) (c, d) = (a ++ c, b ++ d)

sum_pairs :: [Pair] -> Pair
sum_pairs = foldl add_pair ("", "")


holds :: Kind -> Pair -> String -> Bool
holds Inner (u, v) z = u ++ z == z ++ v
holds Outer p       z = holds Inner (swap p) z


cutpair :: Pair -> Pair
cutpair (u, v) =
  head [ (x, y) | i <- [0 .. length u - 1]
                , let x = take i u
                , let y = drop i u
                , y ++ x == v ]


wit_cands_till_bound :: Pair -> Int -> [String]
wit_cands_till_bound p bound =
  let (x, y) = cutpair p
      unit   = x ++ y
  in takeWhile ((<= bound) . length)
       [ concat (replicate n unit) ++ x | n <- [0 ..] ]


unique_wit :: Pair -> Pair -> Maybe (Kind, String)
unique_wit p1 p2 =
  let bound = 2 * max (length (fst p1)) (length (fst p2))
      ins   = [ z | z <- wit_cands_till_bound p1 bound,        holds Inner p2 z ]
      outs  = [ z | z <- wit_cands_till_bound (swap p1) bound, holds Outer p2 z ]
  in case (ins, outs) of
       (z : _, _) -> Just (Inner, z)
       (_, z : _) -> Just (Outer, z)
       _          -> Nothing


meet :: Wset -> Wset -> Wset
meet No_witness _ = No_witness
meet _ No_witness = No_witness
meet (Infinite ("", "")) w = w
meet w (Infinite ("", "")) = w
meet (Infinite r1) (Infinite r2) = Infinite r2
meet (Unique k z) (Infinite r) = Unique k z
meet (Infinite r) (Unique k z) = Unique k z 
meet (Unique k1 z1) (Unique k2 z2) = if z1 == z2 && (k1 == k2 || null z1) then Unique k1 z1 else No_witness


flip_kind :: Wset -> Wset
flip_kind (Unique Inner z) = Unique Outer z
flip_kind (Unique Outer z) = Unique Inner z
flip_kind w                = w


convert_inner :: Pair -> String -> Wset
convert_inner (a0, b0) z' =
  let w = a0 ++ z'
  in if length w >= length b0
       then if b0 `isSuffixOf` w
              then Unique Inner (take (length w - length b0) w)
              else No_witness
       else if w `isSuffixOf` b0
              then Unique Outer (take (length b0 - length w) b0)
              else No_witness


convert :: Pair -> Kind -> String -> Wset
convert p Inner z' = convert_inner p z'
convert p Outer z' = flip_kind (convert_inner (swap p) z')



singleton :: Pair -> Wset -> Pair -> Wset
singleton pre wg suf
    | redux == ("", "") = wg
    | otherwise =
        case wg of
            No_witness -> No_witness

            Infinite rho
                | rho == ("", "") -> Infinite (primpair redux)
                | rs == rho       -> Infinite (primpair redux)
                | otherwise       ->
                    case unique_wit rho rs of
                        Nothing      -> No_witness
                        Just (k, z') -> convert pre k z'

            Unique k z ->
                if holds k shifted z
                    then convert pre k z
                    else No_witness

    where
        redux   = add_pair pre suf
        shifted = add_pair suf pre
        rs      = primpair shifted



witness_set :: Expr -> Wset
witness_set (Expr alphas gs)
  | not (conjpair redux)     = No_witness
  | null gs                  = Infinite (primpair redux)
  | any (== No_witness) subs = No_witness
  | otherwise                = foldr1 meet results
  where
    redux   = sum_pairs alphas
    subs    = map witness_set gs
    results = [ singleton (sum_pairs (take j alphas)) w (sum_pairs (drop j alphas))
              | (j, w) <- zip [1 ..] subs ]


-- ---------------------------------------------------------------
-- Conjugacy of a sum-free expression
-- E = (a0,b0) G1* (a1,b1) ... Gk* (ak,bk)
-- ---------------------------------------------------------------

-- primitive-root pair of a starred sub-expression G*, if G is conjugate
root_pair :: Expr -> Maybe Pair
root_pair g@(Expr alphas _)
  | conjpair r && conjugacy g = Just (primpair r)
  | otherwise                 = Nothing
  where r = sum_pairs alphas

rotate1 :: [a] -> [a]
rotate1 []       = []
rotate1 (x : xs) = xs ++ [x]

-- cyclic rotation of E: (ak a0) G1* (a1) ... G(k-1)* (a(k-1)) Gk* (eps,eps)
rotate_expr :: Expr -> Expr
rotate_expr e@(Expr alphas gs)
  | null gs   = e
  | otherwise = Expr (add_pair (last alphas) (head alphas)
                      : init (tail alphas) ++ [("", "")]) gs

conjugacy :: Expr -> Bool
conjugacy e@(Expr alphas gs)
  -- Step 1: a common witness exists -> YES
  | witness_set e /= No_witness = True
  -- (a) the redux must be a conjugate pair
  | not (conjpair (sum_pairs alphas)) = False
  | otherwise =
      -- (b) every Gi* is conjugate and has a primitive-root pair
      case mapM root_pair gs of
        Nothing    -> False
        Just roots ->
          let rhos  = map fst roots     -- unprimed roots
              rhos' = map snd roots     -- primed roots
              as    = map fst alphas
              bs    = map snd alphas
              k     = length gs
              -- (c) all unprimed roots conjugate to each other
              condC = and [ conj r s | r <- rhos, s <- rhos ]
              -- alpha-bar = (a1,...,a(k-1), ak a0); beta-bar likewise
              abar  = if k == 0 then [] else init (tail as) ++ [last as ++ head as]
              bbar  = if k == 0 then [] else init (tail bs) ++ [last bs ++ head bs]
              -- (d) at most one alpha-bar_i is not an inner witness of (rho_i, rho_{i+1})
              failsA = length [ () | (z, r, r2) <- zip3 abar rhos (rotate1 rhos)
                                   , not (holds Inner (r, r2) z) ]
              -- (e) same test for the primed roots
              failsB = length [ () | (z, r, r2) <- zip3 bbar rhos' (rotate1 rhos')
                                   , not (holds Inner (r, r2) z) ]
          in if not condC || failsA > 1 || failsB > 1
               then False
               else if failsA == 0 && failsB == 0
                      then True
                      -- final decision: additional common-witness test
                      else witness_set (rotate_expr e) /= No_witness

describe_conj :: Expr -> String
describe_conj e = "Conjugate: " ++ (if conjugacy e then "YES" else "NO")


type Item = Either Pair Expr

parse_items :: String -> Either String ([Item], String)
parse_items [] = Right ([], [])
parse_items s@(')' : _ )= Right ([], s)
parse_items ('(' : '(' : rest) = do
  -- a group:  ( items )*
  (items, after) <- parse_items ('(' : rest)
  case after of
    (')' : '*' : more) -> do
      (others, final) <- parse_items more
      Right (Right (build_expr items) : others, final)
    (')' : _) -> Left "a group in brackets must be followed by *"
    _         -> Left "missing closing bracket"
parse_items ('(' : xs) =
  let (left, comma_part) = break (== ',') xs
  in case comma_part of
       [] -> Left "Missing comma in pair"
       (_ : ys) ->
         let (right, close_part) = break (== ')') ys
         in case close_part of
              [] -> Left "Missing closing parenthesis in pair"
              (_ : rest) ->
                if null left || null right
                  then Left "Empty words must be written as eps"
                  else
                    let pair = (decode_word left, decode_word right)
                    in case rest of
                         ('*' : more) -> do
                           (others, final) <- parse_items more
                           Right (Right (Expr [pair] []) : others, final)
                         _ -> do
                           (others, final) <- parse_items rest
                           Right (Left pair : others, final)
parse_items _ = Left "Expected a pair in the form (word,word)"

decode_word :: String -> String
decode_word "ε" = ""
decode_word w     = w


build_expr :: [Item] -> Expr
build_expr items = go ("", "") [] [] items
  where
    go cur as ss []             = Expr (reverse (cur : as)) (reverse ss)
    go cur as ss (Left p : xs)  = go (add_pair cur p) as ss xs
    go cur as ss (Right e : xs) = go ("", "") (cur : as) (e : ss) xs

parse_relation :: String -> Either String Expr
parse_relation input = do
  (items, rest) <- parse_items (filter (not . isSpace) input)
  if null rest
    then Right (build_expr items)
    else Left "extra closing bracket"


describe :: Wset -> String
describe No_witness   = "No common witness"
describe (Unique k z) = "Unique common witness (" ++ show k ++ "): " ++ show z
describe (Infinite (r, r')) =
  "Infinitely many common witnesses " ++
  " (" ++ r ++ "," ++ r' ++ ")"

main :: IO ()
main = do
  input <- getContents
  mapM_ run (filter (not . all isSpace) (lines input))
  where
    run l = do
      putStrLn l
      case parse_relation l of
        Left err -> putStrLn ("  ERROR: " ++ err)
        Right e  -> do
          putStrLn ("  " ++ describe (witness_set e))
          putStrLn ("  " ++ describe_conj e)