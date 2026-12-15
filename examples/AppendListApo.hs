module Main (main) where

import Poison.Algorithms.Utils (appendListCoRAlg)
import Poison.DataStructures.Fix (Fix (In), apo, out)
import Poison.DataStructures.ListF (ListF (ConsF, NilF), ListF')

main :: IO ()
main = do
    let leftList = fromList [1, 2]
        rightList = fromList [3, 4]
        seed = (leftList, rightList)
        result = apo appendListCoRAlg seed

    putStrLn "Example: apo appendListCoRAlg ([1,2], [3,4])"
    putStrLn ""
    putStrLn "apo rCoalg = In . fmap fanin . rCoalg"
    putStrLn "  where fanin = either id (apo rCoalg)"
    putStrLn ""
    traceApo seed
    putStrLn ""
    putStrLn "The In constructors wrap the layers into Fix (ListF Int):"
    putStr (indent 2 (show result))
    putStrLn ""
    putStrLn "Left [4] inserted this existing Fix subtree, unchanged:"
    putStrLn "  In (ConsF 4 (In NilF))"
    putStrLn "Right layers are recursively built by apo; no call uses NilF here."

traceApo :: (ListF' Int, ListF' Int) -> IO ()
traceApo seed@(leftList, rightList) = do
    let layer = appendListCoRAlg seed
        tailLayer = fmap fanin layer
        outputLayer = In tailLayer

    putStrLn ("Call with seed (" ++ prettyList leftList ++ ", " ++ prettyList rightList ++ ")")
    putStrLn ("  appendListCoRAlg seed = " ++ show layer)
    putStrLn ("  fmap fanin layer      = " ++ show tailLayer)
    putStrLn ("  In (fmap fanin layer) = " ++ show outputLayer)
    putStrLn ("  output layer inserted = " ++ prettyList outputLayer)
    putStrLn ""
    case layer of
        NilF -> pure ()
        ConsF _ (Left _) -> pure ()
        ConsF _ (Right nextSeed) -> traceApo nextSeed
  where
    fanin = either id (apo appendListCoRAlg)

fromList :: [a] -> ListF' a
fromList = foldr (\a rest -> In (ConsF a rest)) (In NilF)

toList :: ListF' a -> [a]
toList list = case out list of
    NilF -> []
    ConsF a rest -> a : toList rest

prettyList :: Show a => ListF' a -> String
prettyList = show . toList

indent :: Int -> String -> String
indent spaces = unlines . map (replicate spaces ' ' ++) . lines
