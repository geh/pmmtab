module HTab.Formula
    ( Prefix
    , Formula(..)
    , PrFormula(..)
    , neg
    , conj
    , disj
    , prefix
    , negPr
    , firstPrefixedFormula
    , parse
    , simpleParse
    , HyLoFormula
    , hasKn
    ) where

import Data.List ( delete, nub )

import qualified HyLo.Signature.String as S

import qualified HyLo.InputFile as InputFile
import qualified HyLo.InputFile.Parser as P
import qualified HyLo.Formula as F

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

-- parsing of the input file

parse :: String -> Formula
parse s = theory
    where parseOutput = InputFile.myparse s       -- direct parse from hylolib
          theory      = convert $ P.theory parseOutput

simpleParse :: String -> Formula
simpleParse s =
 parse $ "signature { automatic } theory { " ++ removeBeginEnd s ++ "}"
 where removeBeginEnd = unwords . delete "begin" . delete "end" . words

convert :: [F.Formula S.NomSymbol S.PropSymbol S.RelSymbol] -> Formula
convert = conv_ . foldr (F.:&:) F.Top

conv_ :: F.Formula S.NomSymbol S.PropSymbol S.RelSymbol -> Formula
conv_ F.Top             = Top
conv_ F.Bot             = Bot
conv_ (F.Prop _)        = Known
conv_ (F.Neg  f)        = neg $ conv_ f
conv_ (f1 F.:&:    f2)  = conv_ f1 `conj` conv_  f2
conv_ (f1 F.:|:    f2)  = conv_ f1 `disj` conv_  f2
conv_ (f1 F.:-->:  f2)  = conv_ f1 `imp`  conv_  f2
conv_ (f1 F.:<-->: f2)  = conv_ f1 `dimp` conv_  f2
conv_ (F.Diam _ f)      = Dia (conv_ f)
conv_ (F.Box  _ f)      = Box (conv_ f)
conv_ f                 = error (show f ++ "not supported")

type HyLoFormula = F.Formula S.NomSymbol S.PropSymbol S.RelSymbol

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

firstPrefixedFormula :: Formula -> PrFormula
firstPrefixedFormula = PrFormula 0 []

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
