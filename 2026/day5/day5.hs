import Data.Char (digitToInt, isDigit)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Maybe (listToMaybe)
import Numeric (showOct)
import System.Environment (getArgs)

data Command = Num Int | Mul Int | Div Int | Replace Char Char | Oct | Back | Empty
  deriving (Show, Eq)

parseCommand :: String -> Command
parseCommand ['[', c, ']']
  | isDigit c = Num (digitToInt c)
parseCommand ['[', '*', c, ']']
  | isDigit c = Mul (digitToInt c)
parseCommand ['[', '/', c, ']']
  | isDigit c = Div (digitToInt c)
parseCommand ['[', a, '-', '>', b, ']']
  | isDigit a && isDigit b =
      Replace a b
parseCommand "[oct]" = Oct
parseCommand "[bksp]" = Back
parseCommand _ = Empty

evalCmd :: Command -> Int -> Int
evalCmd (Num x) i = i * 10 + x
evalCmd (Mul x) i = i * x
evalCmd (Div x) i = i `div` x
evalCmd (Replace a b) i = read $ map (\x -> if x == a then b else x) $ show i
evalCmd Oct i = read $ showOct i ""
evalCmd Back i = i `div` 10
evalCmd Empty i = i

step :: [Command] -> IntSet -> IntSet
step cmds states =
  IntSet.fromList [evalCmd c s | s <- IntSet.toList states, c <- cmds]

solution1 :: [Command] -> Int
solution1 cmds =
  IntSet.foldl' (+) 0 $ iterate (step cmds) (IntSet.singleton 0) !! 3

reachable :: [Command] -> IntSet
reachable cmds = go (IntSet.singleton 0) (IntSet.singleton 0)
  where
    go visited frontier
      | IntSet.null next = visited
      | otherwise = go (visited <> next) next
      where
        next = IntSet.filter (<= 9999) (step cmds frontier) IntSet.\\ visited

solution2 :: [Command] -> Int
solution2 cmds = IntSet.foldl' (+) 0 (reachable cmds)

parseFile :: String -> [Command]
parseFile = (++ [Empty]) . map parseCommand . words

main :: IO ()
main = do
  mContents <- getArgs >>= traverse readFile . listToMaybe
  case mContents of
    Nothing -> putStrLn "bad file"
    Just s -> do
      let c = parseFile s
      print $ solution1 c
      print $ solution2 c
