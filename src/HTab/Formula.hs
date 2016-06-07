module HTab.Formula
    ( Prefix
    , Formula(..)
    , PrFormula(..)
    , neg
    , conj
    , disj
    , prefix
    , negPr
    , firstPrefixedFormulas
    , parse
    , hasKn
    ) where

import Data.List ( nub )

import Data.List.Split ( splitOn )

import Text.Read ( Read(..) )

import Text.ParserCombinators.ReadP ( string, skipSpaces, )
import Text.ParserCombinators.ReadPrec ( ReadPrec, (<++), choice,
                                         lift, prec, pfail, reset )
import Control.Applicative    ( (<$>) )

import Data.Char (isSpace)

type Prefix = Int

data Formula
     = Con   [Formula]
     | Dis   [Formula]
     | Box    Formula
     | Dia    Formula
     | Known
     | NotKnown
     | Top
     | Bot
  deriving (Eq, Ord)

instance Show Formula where
 show (Con fs)   = "^" ++ show fs
 show (Dis fs)   = "v" ++ show fs
 show (Box f)    = "[]" ++ show f
 show (Dia f)    = "<>" ++ show f
 show Known      = "k"
 show NotKnown   = "!k"
 show Top        = "T"
 show Bot        = "F"

instance Read Formula where
    readPrec = choice [do t <- left; infixOps t,
                       do t <- paren readPrec; infixOps t]


left :: ReadPrec Formula
left = choice [
           do token "T" ; return Top,
           do token "F"; return Bot,
           do token "k"; return Known,
           prec 9 $ do token "!"; neg <$> readPrec,
           prec 9 $ do token "<>"; Dia <$> readPrec,
           prec 9 $ do token "[]"; Box <$> readPrec
          ]

infixOps :: Formula -> ReadPrec Formula
infixOps f = first [onPrec 4 $
                      do token "^"   ; f' <- readPrec; infixOps (f `conj` f'),
                    onPrec 4 $
                      do token "&"   ; f' <- readPrec; infixOps (f `conj` f'),
                    onPrec 3 $
                      do token "v"   ; f' <- readPrec; infixOps (f `disj` f'),
                    onPrec 2 $
                      do token "-->" ; f' <- readPrec; infixOps (f `imp` f'),
                    onPrec 1 $
                      do token "<-->"; f' <- readPrec; infixOps (f `dimp` f'),
                    return f
                   ]

onPrec :: Int -> ReadPrec t -> ReadPrec t
onPrec p a  = do r <- first [prec 0 $ Just <$> a,
                             prec (p - 1) $ return Nothing,
                             prec p $ Just <$> a]
                 maybe pfail return r

first :: [ReadPrec t] -> ReadPrec t
first = foldr1 (<++)

token :: String -> ReadPrec ()
token s = blanks >> lift (string s) >> blanks

blanks :: ReadPrec ()
blanks = lift skipSpaces

paren :: ReadPrec a -> ReadPrec a
paren a = do token "("; r <- reset a; token ")"; return r

-- parsing of the input file

parse :: String -> [Formula]
parse s = map read $ filter (not . all isSpace) $ splitOn ";" s

-- CONSTRUCTORS

{- Conjunction and disjunction -}

conj, disj :: Formula -> Formula -> Formula

conj    (Con xs) (Con ys) = Con (nub $ xs ++ ys)
conj     f     c@(Con  _) = conj c f
conj c@(Con xs)   f
    | isTrue f            = c
    | isFalse f           = Bot
    | otherwise           = Con (f:xs)
conj     f        f'
    | isTrue f            = f'
    | isFalse f           = Bot
    | isTrue f'           = f
    | isFalse f'          = Bot
    | otherwise           = skipSingleton Con ([f,f'])

disj   (Dis xs)   (Dis ys) = Dis (nub $ xs ++ ys)
disj    f       c@(Dis  _) = disj c f
disj c@(Dis xs)    f
    | isTrue f             = Top
    | isFalse f            = c
    | otherwise            = Dis (f:xs)
disj    f          f'
    | isTrue f             = Top
    | isFalse f            = f'
    | isTrue f'            = Top
    | isFalse f'           = f
    | otherwise            = skipSingleton Dis ([f,f'])

dimp :: Formula -> Formula -> Formula
dimp f1 f2 = (neg f1 `disj` f2) `conj` (f1 `disj` neg f2)
-- this form is preferred so as to enhance lazy branching

-- TODO
-- ala Spartacus:
-- when there is no literal in the double implication,
-- use the following form:
--dimp f1 f2 = (f1 `conj` f2) `disj` (neg f1 `conj` neg f2)

imp :: Formula -> Formula -> Formula
imp f1 f2 = neg f1 `disj` f2

skipSingleton :: ([Formula] -> Formula) -> [Formula] -> Formula
skipSingleton _ [f] = f
skipSingleton c xs = c xs

isTrue, isFalse :: Formula -> Bool
isTrue  Top = True
isTrue   _  = False
isFalse Bot = True
isFalse  _  = False

neg :: Formula -> Formula
neg (Con l)   = Dis (map neg l)
neg (Dis l)   = Con (map neg l)
neg (Box f)   = Dia  (neg f)
neg (Dia f)   = Box  (neg f)
neg Top       = Bot
neg Bot       = Top
neg Known     = NotKnown
neg NotKnown  = Known

-- prefixed formula

data PrFormula = PrFormula Prefix [Prefix] Formula
 deriving (Ord,Eq)

instance Show PrFormula where
 show (PrFormula pr prs f)
   = show pr ++ ":" ++ show prs ++ ":" ++ show f

prefix :: Prefix -> [Prefix] -> [Formula] -> [PrFormula]
prefix p prs fs = [PrFormula p prs formula|formula <- fs]

firstPrefixedFormulas :: [Formula] -> [PrFormula]
firstPrefixedFormulas fs = go 0 fs
 where go n (f:fs_)= (PrFormula n [] f:go (n+1) fs_)
       go _ [] = []

negPr :: PrFormula -> PrFormula
negPr (PrFormula p ps (Con _)) = PrFormula p ps Top
negPr (PrFormula p ps f) = PrFormula p ps (neg f)

hasKn :: Formula -> Bool
hasKn Top = False
hasKn Bot = False
hasKn (Con fs) = any hasKn fs
hasKn (Dis fs) = any hasKn fs
hasKn Known    = True
hasKn NotKnown = True
hasKn (Box f) = hasKn f
hasKn (Dia f) = hasKn f
