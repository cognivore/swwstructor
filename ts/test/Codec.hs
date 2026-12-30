-- Round-trip SDK fixtures through the same content codec used by the server.
module Main (main) where

import StickyWM (JSON (JArr), decode, encode, jarr)
import System.Exit (die)
import Webmonad.Contrib.Content (siteSpecFromJSON, siteSpecToJSON)

main :: IO ()
main = do
  input <- getContents
  sites <- either die pure (decode input >>= jarr >>= traverse siteSpecFromJSON)
  putStrLn (encode (JArr (map siteSpecToJSON sites)))
