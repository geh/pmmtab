module HTab.Main
    ( runWithParams
    , TaskRunFlag(..)
    ) where

import Control.Applicative ( (<$>) )
import Control.Monad       ( when )
import Control.Monad.State( runStateT )

import System.Cmd ( system )
import System.Console.CmdArgs ( whenNormal, whenLoud )

import System.CPUTime( getCPUTime )
import qualified System.Timeout as T
import System.IO.Strict ( readFile )
import Prelude hiding ( readFile )

import HTab.CommandLine( filename, timeout, Params, genModel, pdf, showFormula )
import HTab.Branch( BranchInfo(..), initialBranch)
import HTab.Statistics( Statistics, initialStatisticsStateFor, printOutMetricsFinal )
import HTab.Tableau( OpenFlag(..), tableauStart )
import HTab.Formula( Formula )
import qualified HTab.Formula as F
import HTab.ModelGen ( Model, toDotFrame )

data TaskRunFlag = SUCCESS | FAILURE

runWithParams :: Params -> IO (Maybe TaskRunFlag)
runWithParams p =
 time "Total time: "
  $ do
     let parse i = if head (words i)  == "begin"
                        then F.simpleParse i else F.parse i
     allTasks <- parse <$> readFile (filename p)
     --
     result <- if timeout p == 0
                then Just <$> runTasks allTasks p
                else T.timeout (timeout p * (10::Int)^(6::Int))
                               (runTasks allTasks p)
     --
     case result of
        Nothing      -> myPutStrLn "\nTimeout.\n"
        Just SUCCESS -> myPutStrLn "\nAll tasks successful.\n"
        Just FAILURE -> myPutStrLn "\nOne task failed.\n"
     --
     return result

--

runTasks :: Formula -> Params -> IO TaskRunFlag
runTasks f p =
 do
    myPutStrLn "== Checking theory satisfiability =="
    --
    when (showFormula p)
       $ myPutStrLn
              $ unlines ["Input for SAT test:",
                         "{ " ++ show f ++ " }",
                         "End of input"]
    --
    (result,stats) <- tableauInit p $ initialBranch f
    --
    whenNormal $ printOutMetricsFinal stats
    --
    case result of
       OPEN m   -> do myPutStrLn "The formula is satisfiable."
                      saveGenModel (genModel p) p m
                      return SUCCESS
       CLOSED   -> do myPutStrLn "The formula is unsatisfiable."
                      return FAILURE

saveGenModel :: Maybe FilePath -> Params -> Model -> IO ()
saveGenModel mOutFile p m = maybe (return ()) doWrite mOutFile
    where doWrite f = do writeFile f output
                         when (pdf p) $ do _ <- system ("dot -Tpdf " ++ f ++ "> " ++f ++ ".pdf") 
                                           return ()
                         myPutStrLn ("Model saved as " ++ f)
          output = toDotFrame m

tableauInit :: Params -> BranchInfo -> IO (OpenFlag,Statistics)
tableauInit p bi =
        do whenLoud $ putStrLn ">> Starting rules application"
           initStatsState $ tableauStart p bi
 where initStatsState  = initialStatisticsStateFor runStateT

--

time :: String -> IO a -> IO a
time message action =
  do start  <- getCPUTime
     result <- action
     end <- getCPUTime
     let elapsedTime = fromInteger (end - start) / 1000000000000.0
     myPutStrLn $ message ++ show (elapsedTime :: Double)
     return result


myPutStrLn :: String -> IO ()
myPutStrLn str = whenNormal $ putStrLn str

