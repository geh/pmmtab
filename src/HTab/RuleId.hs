----------------------------------------------------
--                                                --
-- RuleId.hs:                               --
-- Miscelaneous rule data/info, that probably     --
-- should go in Rules.hs but didn't work due to   --
-- mutually recursive modules and the 'deriving'  --
-- clause....                                     --
--                                                --
----------------------------------------------------
module HTab.RuleId(RuleId(..))

where

import Control.DeepSeq ( NFData, rnf )

data RuleId = R_Dia
            | R_Disj
            | R_SemBr
            | R_DiscardDiaDone
            | R_Known
        deriving(Eq, Ord, Show)


instance NFData RuleId where
 rnf ruleId = ruleId `seq` ()
