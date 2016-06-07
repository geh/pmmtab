module Main (main) where

import Control.Monad ( when )
import System.Console.CmdArgs

import HTab.Main ( runWithParams )
import HTab.CommandLine( defaultParams, checkParams )

main :: IO ()
main = do clp   <- cmdArgs_ $ defaultParams += summary header += details gplTag
          clpOK <- checkParams clp
          when clpOK $ runWithParams clp

header :: String
header = unlines ["pmmtab 1.6.0",
                  "based on HTab",
                  "G. Hoffmann, C. Areces, D.Gorin and J. Heguiabehere. (c) 2002-2013.",
                  "http://code.google.com/p/intohylo/"]

gplTag :: [String]
gplTag = [
    "This program is distributed in the hope that it will be useful,",
    "but WITHOUT ANY WARRANTY; without even the implied warranty of",
    "MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the",
    "GNU General Public License for more details."]


