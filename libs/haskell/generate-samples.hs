-- This program generates samples of all categories, with all data bits set to
-- 0 and 1.

import           Control.Monad      (forM_)
import           Data.Map           as Map
import           Data.Text.IO       as T
import           System.Environment (getArgs)

import           Asterix.Coding
import qualified Asterix.Generated  as GenReal
import qualified Generated          as GenTest

import           Common             (hexlify, sampleRecords)

main :: IO ()
main = do
    args <- getArgs
    let manifest = case args of
            []              -> GenReal.manifest
            ["--testspecs"] -> GenTest.manifest
            _               -> error "Unexpected argument"
        lst = Map.assocs $ latestEditionsBasic manifest
    forM_ lst $ \(cat, (ed, uap)) -> do
        let ast = GAsterixBasic cat ed uap
        forM_ (sampleRecords ast) $ \(_cat, ((name, _sch), (r1, r2))) -> do
            dump cat name r1
            dump cat name r2
  where
    dump :: VInt -> Maybe VText -> URecord -> IO ()
    dump cat mName r =
        let records = [(mName, r)]
            bld = datablockBuilder cat (fmap snd records)
            db = UDatablock bld records
        in T.putStrLn $ hexlify $ builderToByteStringSlow $ sbData $ unparse db

