import Data.Char (isSpace)
import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..))
import System.Environment (getArgs)

data Color = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Show, Eq, Enum)

parseColor :: Char -> Maybe Color
parseColor c = lookup c (zip "roygbv" [Red ..])

distanceFromPos :: Color -> Color -> Int
distanceFromPos cur targ
  | cur == targ = 6
  | otherwise = (fromEnum targ - fromEnum cur) `mod` 6

solution1 :: [Color] -> Color -> Int -> Int
solution1 [] cur sum = sum
solution1 (x : xs) cur sum =
  solution1 xs x sum + distanceFromPos cur x

solution2 :: [Color] -> Color -> Int -> Int
solution2 lst cur sum =
  let sorted = sortOn (Down . distanceFromPos cur) lst
   in solution1 sorted cur sum

parseFile :: String -> Maybe [Color]
parseFile = traverse parseColor . filter (not . isSpace)

main :: IO ()
main = do
  mContents <- getArgs >>= traverse readFile . listToMaybe
  case mContents >>= parseFile of
    Nothing -> putStrLn "bad file"
    Just dirs -> do
      print $ solution1 dirs Red 0
      print $ solution2 dirs Red 0
