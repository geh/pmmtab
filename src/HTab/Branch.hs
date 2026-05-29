module HTab.Branch
    ( Branch(..)
    , BranchInfo(..)
    , Todo(..)
    , createNewNode
    , addFormulas
    , addAccFormula
    , addDiaRuleCheck
    , initialBranch
    , merge
    , getUrfather
    , getModelRepresentative
    , diaAlreadyDone
    , prefixes
    , isInTheModel
    ) where

import qualified Data.Map as Map
import Data.Set ( Set )
import qualified Data.Set as Set
import Data.IntMap ( IntMap)
import qualified Data.IntMap as I

import qualified HTab.DisjSet as DS
import HTab.Formula
import HTab.Relations ( OutRels, emptyRels, insertRelation, mergePrefixes,
                        successors )

data BranchInfo = BranchOK Branch |
                  BranchClash Branch Prefix Formula

type BoxConstraints = IntMap {- Prefix -} [(Formula,[Prefix])]
type EquivClasses = DS.DisjSet DS.Pointer

type Memory = [Prefix]  -- saved states

data Branch = Branch {
                 -- the premodel
                        accStr :: OutRels,
                 -- constraints
                        boxFwd :: BoxConstraints,
                         diffs :: IntMap {- Prefix -} Memory,
                 -- pending formulas
                      todoList :: Todo,
                 -- saturation of rules
                       diaRlCh :: IntMap {- Prefix -} (Set (Memory,Formula)),
                 -- prefix equivalence classes
                  equivClasses :: EquivClasses,
                 -- book keeping
                      lastPref :: Prefix
                     }

instance Show Branch where
 show br = unlines [
     "Relations: " ++  showIMap show "\n " (accStr br),
     "Boxes: " ++ show (boxFwd br),
     "Differences: " ++ show (diffs br),
     show (todoList br),
     "Dia rule chart: " ++ show (diaRlCh br),
     "Equiv classes : " ++ showMap ", " (equivClasses br),
     "lastPref : " ++ show (lastPref br) ]
   where
    showIMap :: (a -> String) -> String -> IntMap a -> String
    showIMap vShow sep
     = I.foldrWithKey (\k v -> (++ sep ++ show k ++ " -> " ++ vShow v )) ""
    showMap sep = Map.foldrWithKey (\k v -> (++ sep ++ show k ++ " -> " ++ show v )) ""

data Todo = Todo{disjTodo :: [PrFormula],
                  diaTodo :: [PrFormula],
                knownTodo :: [PrFormula] }
 deriving Show

emptyTodo :: Todo
emptyTodo =
      Todo     {  disjTodo = [],
                   diaTodo = [],
                 knownTodo = []
               }

addFormulas :: [PrFormula] -> Branch -> BranchInfo
addFormulas fs br =
 foldr (\f bi ->
          case bi of
           BranchOK br2 -> addFormula br2 f
           clash -> clash
       )
       (BranchOK br)
       fs

addFormula :: Branch -> PrFormula -> BranchInfo
addFormula br pf@(PrFormula pr prs f2) =
 case f2 of
   Con fs   -> addFormulas (prefix pr prs fs) br
   Dis _    -> BranchOK $ addToTodo pf br
   Dia _    -> BranchOK $ addToTodo pf br
   Known    -> BranchOK $ addToTodo pf br
   Box f    -> addBoxConstraint pr (pr:prs) f br
   NotKnown -> notKnown pr prs br
   Top      -> BranchOK br
   Bot      -> BranchClash br pr Bot
  
{- not known immediate rule -}

notKnown :: Prefix -> Memory -> Branch -> BranchInfo
notKnown pr prs br =
   checkDiff ur br{diffs = newDiff}
  where ur = getUrfather br (DS.Prefix pr)
        concatWithDep prs_ prs2_ = prs_ ++ prs2_
        newDiff = I.insert ur (concatWithDep prs $ get [] ur (diffs br)) (diffs br)

checkDiff :: {-Urfather -} Prefix -> Branch -> BranchInfo
checkDiff pr br =
   if any (inSameClass br pr) prs
    then BranchClash br pr NotKnown
    else BranchOK br
  where prs = get [] pr (diffs br)

inSameClass :: Branch -> Prefix -> Prefix -> Bool
inSameClass br p1 p2
 = case fst $ DS.find (DS.Prefix p2) (equivClasses br) of
    DS.Prefix u2 -> getUrfather br (DS.Prefix p1) == u2


{- todo list functions -}

addToTodo :: PrFormula -> Branch -> Branch
addToTodo pf@(PrFormula _ _ f2) br =
   br{todoList = newTodoList}
  where
   utodo = todoList br
   newTodoList =
     case f2 of
       Dis _ -> utodo{ disjTodo = pf:( disjTodo utodo)}
       Dia _ -> utodo{  diaTodo = pf:(  diaTodo utodo)}
       Known -> utodo{knownTodo = pf:(knownTodo utodo)}
       _     -> error $ "addToTodo: " ++ show f2

{-    helper functions for equivalence class merge     -}

merge :: Prefix -> Prefix -> Branch -> BranchInfo
merge pr1 pr2 br
 = let
       (DS.Prefix ur1,classes1) = DS.find  (DS.Prefix pr1) (equivClasses br)
       (DS.Prefix ur2,classes2) = DS.find  (DS.Prefix pr2) classes1
       classes3                 = DS.union (DS.Prefix pr1) (DS.Prefix pr2) classes2
   in
      if ur1 == ur2 then BranchOK br
       else
          let
           oldUr           = max ur1 ur2
           newUr           = min ur1 ur2
           -- structures that merge
           newBoxFwd = moveInMap (boxFwd br) oldUr newUr mergeBoxes
           mergeBoxes bs1 bs2  = bs1 ++ bs2
           newAccStr       = mergePrefixes (accStr br) oldUr newUr
           newDiaRlCh      = moveInMap (diaRlCh br)  oldUr newUr Set.union
           newDiffs        = moveInMap (diffs br) oldUr newUr (++)

           -- structures that combine
           mapBoxFwd = map (\idx -> get [] idx (boxFwd br) ) [ur1,ur2]
           mapAccFwd = map (successors (accStr br)) [ur1,ur2]
           formulasToAdd = concatMap (boxRule) $ combine mapBoxFwd mapAccFwd

           newBr           = br{equivClasses = classes3,
                                boxFwd         = newBoxFwd,
                                accStr         = newAccStr,
                                diaRlCh        = newDiaRlCh
                               , diffs = newDiffs
                               }
           in
              case checkDiff newUr newBr of
               BranchOK newBrOk -> addFormulas formulasToAdd newBrOk
               clash -> clash

-- May look redundant with getUrfatherAndDeps, but it is important not
-- to make the test isRoot for performance
getUrfather :: Branch -> DS.Pointer -> Prefix
getUrfather br p = ur
  where  (DS.Prefix ur) = DS.onlyFind p (equivClasses br)

{-     box-related constraints     -}

boxRule :: ([(Formula,[Prefix])], [Prefix] ) -> [PrFormula]
boxRule (mapBox, mapAcc) = [PrFormula p prs f | (f,prs) <- mapBox , p <- mapAcc ]

combine :: [a] -> [b] -> [(a,b)]
combine [] _  = error "combine: first list empty"
combine _  [] = error "combine: second list empty"
combine as bs = [(a,b) | (idxA,a) <- zip [(0::Int)..] as,
                         (idxB,b) <- zip [(0::Int)..] bs,
                         idxA /= idxB]

-- recorded prefixes already include the prefix at which constraint holds
addBoxConstraint :: Prefix -> [Prefix] -> Formula -> Branch
                     -> BranchInfo
addBoxConstraint pr_ prs f br
 | boxAlreadyDone br pr prs f = BranchOK br
 | otherwise
    = let newBr = br{boxFwd = updateBoxConstr pr prs f (boxFwd br)}
          succs  = successors (accStr br) pr
          toAdd = map (\pr2 -> PrFormula pr2 prs f) succs
      in
         addFormulas toAdd newBr
 where pr = getUrfather br (DS.Prefix pr_)

updateBoxConstr :: Prefix -> [Prefix] -> Formula -> BoxConstraints
                    -> BoxConstraints
updateBoxConstr p1_ ps_ f_ boxConstr_ =
    I.insertWith (++) p1_ [(f_,ps_)] boxConstr_

boxAlreadyDone :: Branch -> Prefix -> [Prefix] -> Formula -> Bool
boxAlreadyDone br ur prs f =
  (f,prs) `elem` get [] ur (boxFwd br)

-- accessibility Formulas

addAccFormula :: (Prefix,Prefix) -> Branch -> BranchInfo
addAccFormula (p1_, p2_) br
   = addFormulas toAdd newBr
     where
      toAdd = map (\(f,ps) -> PrFormula p2 ps f) toSendFwd
      p1 = getUrfather br (DS.Prefix p1_)
      p2 = getUrfather br (DS.Prefix p2_)
      toSendFwd = get [] p1 (boxFwd br)
      newBr = insertRelationBranch br p1 p2


insertRelationBranch :: Branch -> Prefix -> Prefix -> Branch
insertRelationBranch br p1 p2
 = br{accStr = insertRelation (accStr br) p1 p2}

{- model building -}

isInTheModel :: Branch -> Prefix -> Bool
isInTheModel br pr | DS.isRoot (DS.Prefix pr) (equivClasses br) = True
isInTheModel _ _ = False

getModelRepresentative :: Branch -> Prefix -> Prefix
getModelRepresentative br pr
 = getUrfather br (DS.Prefix pr)

{-     modifications done by rule application     -}

addDiaRuleCheck :: Prefix -> ([Prefix],Formula) -> Branch -> BranchInfo
addDiaRuleCheck pr (prs,f) br =
  BranchOK br{diaRlCh=newDiaRlCh}
   where
     ur = getUrfather br (DS.Prefix pr)
     check = if hasKn f then Set.singleton ((pr:prs), f)
                        else Set.singleton ([],f)
     newDiaRlCh = I.insertWith Set.union ur check (diaRlCh br)

diaAlreadyDone :: Branch -> PrFormula -> Bool
diaAlreadyDone br (PrFormula pr prs (Dia f)) =
  case I.lookup ur (diaRlCh br) of
     Nothing  -> False
     Just fset -> if hasKn f then Set.member ( (pr:prs), f) fset
                             else Set.member ( [], f) fset
 where ur = getUrfather br (DS.Prefix pr)

diaAlreadyDone _ _ = error "dia already done : wrong formula kind"

createNewNode :: Branch -> BranchInfo
createNewNode br
 = BranchOK newBr
   where newPr = lastPref br + 1
         newBr = br{lastPref = newPr}

initialBranch :: [Formula]  -> BranchInfo
initialBranch fs
 = addFormulas pfs emptyBr
    where
      n = length fs
      pfs = firstPrefixedFormulas fs
      initClasses = DS.mkDSet
      emptyBr =
       Branch{ accStr            = emptyRels,
               todoList          = emptyTodo,
               boxFwd            = I.empty,
               diffs             = I.empty,
               diaRlCh           = I.empty,
               lastPref          = n - 1,
               equivClasses      = initClasses
             }

{-     other functions     -}
prefixes :: Branch -> [Prefix]
prefixes br = [0..(lastPref br)]

moveInMap :: IntMap b -> Int -> Int -> (b -> b -> b) -> IntMap b
moveInMap m origKey destKey mergeF
 = case I.lookup origKey m of
    Nothing -> m
    Just origValue
     -> I.insertWith mergeF destKey origValue $ I.delete origKey m

get :: a -> Int -> IntMap a -> a
get = I.findWithDefault
