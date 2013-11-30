module HTab.Tableau
    ( OpenFlag(..)
    , tableauStart
    ) where

import System.Console.CmdArgs ( whenLoud )
import Control.Monad.State(StateT,lift,modify)
import HTab.Statistics(Statistics,updateStep,printOutMetrics,
                       recordClosedBranch,recordFiredRule)
import HTab.Branch(BranchInfo(..))
import HTab.CommandLine(Params,configureStats, maxDepth)
import HTab.Rules(applyRule,applicableRule,ruleToId)
import HTab.ModelGen ( Model, buildModel )

type Depth = Int
data OpenFlag = OPEN Model | CLOSED
type TableauMonad a = StateT Statistics IO a

tableauStart :: Params -> BranchInfo -> TableauMonad OpenFlag
tableauStart p bi = configureStats p >> tableauDown p 0 bi

tableauDown :: Params -> Depth -> BranchInfo -> TableauMonad OpenFlag
tableauDown p depth branchInfo =
      do let verbose = lift . whenLoud . putStrLn
         printOutMetrics
         modify updateStep
         verbose $ ">> Depth " ++ show depth
         case branchInfo of
            BranchClash br pr f ->
             do verbose $ show br ++ "Clasher : " ++ show (pr,depth,f)
                recordClosedBranch
                return CLOSED
            BranchOK br -> if (maxDepth p /= 0 && depth == maxDepth p)
              then return $ OPEN $ buildModel br
              else do
                verbose (show br)
                case applicableRule br p of
                  Nothing  ->
                      do verbose ">> Saturated open branch"
                         return $ OPEN $ buildModel br
                  Just (rule,newBranch)  ->
                      do verbose $ ">> Rule : " ++ show rule
                         recordFiredRule $ ruleToId rule
                         case applyRule rule newBranch of
                          [newBi] -> tableauDown  p (depth + 1) newBi
                          bis     -> tableauRight p (depth + 1) bis

tableauRight :: Params -> Depth -> [BranchInfo] -> TableauMonad OpenFlag
tableauRight p depth (hd:tl) =
 do res <- tableauDown p depth hd
    case res of
     o@(OPEN _)    -> return o
     CLOSED ->
          tableauRight p depth tl

tableauRight _ _ [] = return CLOSED
