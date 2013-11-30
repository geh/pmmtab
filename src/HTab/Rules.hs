module HTab.Rules
    ( Rule(..)
    , applicableRule
    , applyRule
    , ruleToId
    ) where

import Data.Maybe ( mapMaybe )

import HTab.Formula( Formula(..), PrFormula(..),
                     prefix, negPr )
import HTab.Branch( Branch(..), BranchInfo(..), Todo(..),
                    -- for rules
                    createNewNode,
                    addFormulas, addAccFormula,
                    addDiaRuleCheck,
                    merge, getUrfather,
                    -- for choosing rule in todo list
                    diaAlreadyDone
                    )
import HTab.CommandLine(Params,
                        semBranch, strategy )
import HTab.RuleId(RuleId(..))
import qualified HTab.DisjSet as DS

-- rule constructors contain the data needed to modify a branch

data Rule =  DiaRule    PrFormula                 -- creates a prefix
           | DisjRule   PrFormula [PrFormula]
           | SemBrRule  PrFormula [PrFormula]
           | KnownRule  PrFormula
           | DiscardDiaDoneRule PrFormula


instance Show Rule where
   show (KnownRule pf)                    = "known:              " ++ show pf
   show (DiaRule   todelete)              = "diamond:            " ++ show todelete
   show (DisjRule  todelete _ )           = "disjunction:        " ++ show todelete
   show (SemBrRule todelete _ )           = "semantic branching: " ++ show todelete
   show (DiscardDiaDoneRule todelete)     = "Discard done:       " ++ show todelete

--
ruleToId :: Rule -> RuleId
ruleToId r = case r of
              (KnownRule _)      -> R_Known
              (DiaRule _ )       -> R_Dia
              (DisjRule _ _)     -> R_Disj
              (SemBrRule _ _)    -> R_SemBr
              (DiscardDiaDoneRule _) -> R_DiscardDiaDone

-- the rules application strategy is defined here:
-- the first rule is the one that will be applied at the next tableau step
applicableRule :: Branch -> Params -> Maybe (Rule,Branch)
applicableRule br p =
 case mapMaybe (ruleByChar br p) (strategy p) of
   [] -> Nothing
   ((rule,newtodo):_) -> Just (rule,br{todoList = newtodo})

ruleByChar :: Branch -> Params -> Char -> Maybe (Rule,Todo)
ruleByChar br p char =
 case char of
  'k' -> applicableKnownRule
  '|' -> applicableDisjRule
  '<' -> applicableDiaRule
  _   -> error "ruleByChar"
 where
  todos  = todoList br

  applicableDiaRule
   = case diaTodo todos of
       [] -> Nothing 
       (f:tl) ->
        if diaAlreadyDone br f
          then Just ( DiscardDiaDoneRule f,    todos{diaTodo = tl})
          else Just ( DiaRule f,               todos{diaTodo = tl})
  applicableKnownRule
   = case knownTodo todos of
      [] -> Nothing
      (f:tl) -> Just (KnownRule f, todos{knownTodo = tl})
  applicableDisjRule
   = case disjTodo todos of
      [] -> Nothing
      (f:tl) -> Just (disjRule p f, todos{disjTodo = tl})

(>>?) :: BranchInfo -> (Branch -> BranchInfo) -> BranchInfo
clash@(BranchClash _ _ _) >>? _ = clash
(BranchOK br) >>? f = f br

applyRule :: Rule -> Branch -> [BranchInfo]
applyRule rule br
 = case rule of
    DiaRule (PrFormula pr prs (Dia f)) -> [ createNewNode br >>?
                                            addAccFormula (ur, newPr) >>?
                                            addFormulas [PrFormula newPr (pr:prs) f] >>?
                                            addDiaRuleCheck pr (prs,f) ]
                                            where newPr      = lastPref br + 1
                                                  ur = getUrfather br (DS.Prefix pr)
    DisjRule _ prFormulas  ->   [ addFormulas [toadd] br |  toadd <- prFormulas ]
    SemBrRule _ prFormulas ->   [ addFormulas toadds br |  toadds <- go prFormulas [] ]
                                   where go (hd:tl) negs = (hd:negs):(go tl (negPr hd:negs))
                                         go [] _ = []
    DiscardDiaDoneRule _   ->   [BranchOK br]

    KnownRule (PrFormula pr prs Known) -> [merge pr pr2 br | pr2 <- prs]
    _ -> error $ "applyRule with bad argument: " ++ show rule

disjRule :: Params -> PrFormula -> Rule
disjRule p df@(PrFormula pr prs (Dis fs))
  = rule df $ prefix pr prs fs
    where rule = if semBranch p then SemBrRule else DisjRule
-- todo: if only one conjunct remaining, do not add d , but still create a DisjRule
disjRule _ _ = error "disjRule"

