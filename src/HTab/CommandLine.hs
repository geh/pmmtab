{-# OPTIONS_GHC -fno-warn-missing-fields #-}
module HTab.CommandLine
    ( Params(..)
    , defaultParams
    , configureStats
    , checkParams
    ) where

import System.Console.CmdArgs
import Data.List ( sort )
import HTab.Statistics( StatisticsState, setPrintOutInterval )

data Params = Params {
           filename        :: FilePath,
           genModel        :: Maybe FilePath,
           pdf             :: Bool,
           timeout         :: Int,
           maxDepth        :: Int,
           stats           :: Int,
           strategy        :: String,
           semBranch       :: Bool,
           showFormula     :: Bool
         } deriving (Show, Data, Typeable)

defaultParams :: Annotate Ann
defaultParams
 = record Params{}
     [ filename    := "" += name "f" += typFile += help "input file",
       genModel    := Nothing += name "m" += typFile += help "output model file",
       pdf         := True    += help "output model in pdf format (otherwise: only dot)",
       timeout     := 0       += name "t" += help "timeout (in seconds, default=none)",
       maxDepth    := 0 += name "d" += help "return open branch when depth reached (default=none)",
       stats       := 0       += help "display statistics every n steps (default=none)",
       strategy    := strategyVal += help "specify rule order",
       semBranch   := True    += help "enable semantic branching (default)",
       showFormula := False   += help "display formula"
      ] += verbosity

strategyVal :: String
strategyVal = "<k|"

checkParams :: Params -> IO Bool
checkParams p
 | strategy p `notPermutationOf` strategyVal =
    do putStrLn
        $ unlines ["ERROR",
                   "strategy should contain all of the following characters: ",
                   "  | = or      k = known       < = diamond",
                   "",
                   "The default is `" ++ strategyVal ++ "'",
                   "The rules conjunction and box are immediate,",
                   "thus do not belong to the strategy."]
       return False
 | null (filename p) =
    do putStrLn $ unlines ["ERROR: No input specified.","Run with --help for usage options"]
       return False
 | otherwise = return True
  where notPermutationOf l1 l2 = sort l1 /= sort l2

configureStats :: Params -> StatisticsState ()
configureStats p = setPrintOutInterval $ stats p
