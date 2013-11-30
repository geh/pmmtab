module HTab.Relations

( OutRels, emptyRels, insertRelation, mergePrefixes,
  successors, allRels, null )

where

import qualified Data.IntMap as I
import Data.IntMap ( IntMap )

import HTab.Formula (Prefix )
import Prelude hiding (id, pred, succ, null)

type OutRels = IntMap {- Prefix -} [Prefix]

emptyRels :: OutRels
emptyRels = I.empty

null :: OutRels -> Bool
null = I.null

allRels :: OutRels -> [(Prefix,Prefix)]
allRels rels = [ (p1,p2) | (p1,p_out_s) <-  I.assocs rels,
                           p2 <- p_out_s ]

successors :: OutRels -> Prefix -> [Prefix]
successors rels p = I.findWithDefault [] p rels

-- assumes you never add twice the same relation
insertRelation :: OutRels -> Prefix -> Prefix -> OutRels
insertRelation rels p1 p2 =
  case I.lookup p1 rels of
      Nothing
        -> I.insert p1 [p2] rels
      Just innerList
        -> I.insert p1 ([p2] ++ innerList) rels

mergePrefixes :: OutRels -> Prefix -> Prefix -> OutRels
mergePrefixes r pr ur | pr == ur = r
mergePrefixes r pr ur =
 case I.lookup pr r of
   Nothing -> r
   Just innerList -> I.insertWith (++) ur innerList r2
 where
  r2 = I.delete pr r 
