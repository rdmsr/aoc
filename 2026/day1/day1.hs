import Data.List (group, sort, sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Text.Read (readMaybe)

solution :: Int -> [Int] -> [Int]
solution n numbers = 
  let grouped = group (sort numbers)
      sortedBySize = reverse (sortOn length grouped)
      topGroups = take n sortedBySize
  in mapMaybe listToMaybe topGroups
  
solution2 :: Int -> [Int] -> [Int]
solution2 n numbers = 
  let grouped = group (sort numbers)
      sortedBySize = sortOn length grouped
      topGroups = take n sortedBySize
  in mapMaybe listToMaybe topGroups

parseNumbers :: String -> Maybe [Int]
parseNumbers = traverse readMaybe . lines

readNumbers :: FilePath -> IO (Maybe [Int])
readNumbers path = do
  contents <- readFile path
  return (parseNumbers contents)
  
main :: IO ()
main = do
  maybeNums <- readNumbers "day1.txt"
  case maybeNums of
    Nothing -> putStrLn "bad file"
    Just nums -> do
      let sol = solution 3 nums
      let sol2 = solution2 3 nums
      print $ product sol
      print $ product sol2
  
