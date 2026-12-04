{- cabal:
build-depends:
    base,
    bytestring,
    cryptohash-md5
-}

import qualified Crypto.Hash.MD5 as MD5
import Data.Bits ((.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import System.Environment (getArgs)

has5Zeroes :: B.ByteString -> Bool
has5Zeroes h =
  B.index h 0 == 0 &&
  B.index h 1 == 0 &&
  (B.index h 2 .&. 0xF0) == 0

has6Zeroes :: B.ByteString -> Bool
has6Zeroes h =
  B.index h 0 == 0 &&
  B.index h 1 == 0 &&
  B.index h 2 == 0

solution :: (B.ByteString -> Bool) -> BS.ByteString -> Int -> Int
solution f start suffix =
  let h = MD5.hash (start <> (intToBS suffix))
   in if (f h)
        then suffix
        else
          solution f start (suffix + 1)

intToBS :: Int -> B.ByteString
intToBS = BL.toStrict . BB.toLazyByteString . BB.intDec

solution1 :: BS.ByteString -> Int
solution1 start = solution has5Zeroes start 0

solution2 :: BS.ByteString -> Int -> Int
solution2 start suffix = solution has6Zeroes start suffix

main :: IO ()
main = do
  args <- getArgs
  case args of
    (f : _) -> do
      let packed = BS.pack f
      	  sol1 = solution1 packed
          sol2 = solution2 packed sol1
      print sol1
      print sol2
    [] -> putStrLn "no arg"
