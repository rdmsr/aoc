import Data.List (find, isPrefixOf, nub, transpose)
import Data.Maybe (mapMaybe)
import Debug.Trace (trace)
import System.Environment (getArgs)

solve :: String -> Int
solve "" = 0
solve s =
  head
    [ p
    | p <- [1 .. length s], -- for each possible period of length p
    -- Split the string into chunks of length p, e.g "?rv", p = 2
    -- gives ["?r", "v"], then transpose this into columns so we get
    -- ["?v", "r"], if the unique colors in a given column is smaller or equal
    -- to 1 (i.e one color matches all positions or it's just '?'), then this
    -- column is good. If this works for all columns, then we've got a solution,
    -- return it.
      all ((< 2) . length . nub . filter (/= '?')) . transpose $ chunksOf p s
    ]
  where
    chunksOf _ [] = []
    chunksOf n xs = take n xs : chunksOf n (drop n xs)

solution1 :: [String] -> Int
solution1 = sum . map solve

main :: IO ()
main = do
  args <- getArgs
  case args of
    (f : _) -> do
      l <- lines <$> readFile f
      print $ solution1 l
      print $ solve (concat l)
    [] -> putStrLn "no file"
