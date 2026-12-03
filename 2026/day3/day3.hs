import Data.List (elemIndices, tails)
import Data.Set (Set)
import Data.Set qualified as Set
import System.Environment (getArgs)

solution1 :: [[(Int, Int)]] -> Set (Int, Int) -> Int
solution1 ls set =
  length
    [ ()
    | linePts <- ls, -- for each line
      (r, c) : xs <- tails linePts, -- for each point
      (_, c') <- xs, -- pair it with each subsequent point
      let r' = r + c' - c,
      all (`Set.member` set) [(r', c), (r', c')] -- bottom corners
    ]

solution2 :: [(Int, Int)] -> Set (Int, Int) -> Int
solution2 pts set =
  length
    [ ()
    | (r, c) : xs <- tails pts, -- for each point A
      (r', c') <- xs, -- pair it with each subsequent point B
      let dy = r' - r -- dy
          dx = c' - c -- dx
          p3 = (r + dx, c - dy) -- rotate 90deg to find C
          p4 = (r' + dx, c' - dy), -- rotate 90deg to find D
      dx > 0,
      all (`Set.member` set) [p3, p4] -- C and D both exist, add
    ]

parseFile :: String -> [[(Int, Int)]]
parseFile = zipWith (map . (,)) [0 ..] . map (elemIndices '#') . lines

main :: IO ()
main = do
  args <- getArgs
  case args of
    (f : _) -> do
      l <- parseFile <$> readFile f
      let fl = concat l
          sl = Set.fromList fl
      print $ solution1 l sl
      print $ solution2 fl sl
    [] -> putStrLn "no file"
