module HTab.ModelGen (Model, buildModel, toDotFrame )

where

import qualified Data.Set as Set
import HyLo.Model.Herbrand ( inducedModel )
import HyLo.Model.PrettyPrint ( toDotFrame )
import qualified HyLo.Model.Herbrand as H
import qualified HyLo.Model as M

import qualified HyLo.Signature.Simple as S

import HTab.Formula( Prefix)
import HTab.Branch( Branch(..), prefixes,
                    isInTheModel, getModelRepresentative )
import HTab.Relations ( allRels )

type Model = M.Model S.NomSymbol S.NomSymbol S.PropSymbol S.RelSymbol

buildModel :: Branch -> Model
buildModel br =
  inducedModel $ H.herbrand es ps rs
 where
  es = Set.fromList $
         [(S.N p, S.N p)
            | p <- prefixes br, isInTheModel br p]
  ps = Set.empty
  rels = allRels $ accStr br
  inModel = flip getModelRepresentative
  rs = Set.fromList
        $ map toSimpSig
        $ map (\(p1,p2) -> (p1 `inModel` br, p2 `inModel` br))
          rels

toSimpSig :: (Prefix,Prefix) -> (S.NomSymbol,S.RelSymbol,S.NomSymbol)
toSimpSig (p1,p2) = (S.N p1, S.RelSymbol 0, S.N p2)
