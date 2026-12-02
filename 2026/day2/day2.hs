import Data.Char (isSpace)
import Data.List (sortOn)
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
parseFile contents = do
  let cleaned = filter (not . isSpace) contents
  traverse parseColor cleaned

readFileFromArg :: IO (Maybe String)
readFileFromArg = do
  args <- getArgs
  case args of
    (firstArg : _) -> Just <$> readFile firstArg
    [] -> return Nothing

main :: IO ()
main = do
  maybeContents <- readFileFromArg
  case maybeContents >>= parseFile of
    Nothing -> putStrLn "bad file"
    Just dirs -> do
      let sol = solution1 dirs Red 0
      let sol2 = solution2 dirs Red 0
      print sol
      print sol2
