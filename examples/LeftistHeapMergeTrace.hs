module Main (main) where

import Control.Monad (forM_)
import Poison.Algorithms.LeftistHeap
    ( buildMergeCoAlg
    , mergeHeapAlg
    , mergeHeaps
    )
import Poison.DataStructures.Fix (Fix (In), para)
import Poison.DataStructures.LeftistHeapF
    ( LeftistHeap'
    , LeftistHeapF (EmptyHeapF, HeapNodeF)
    , emptyHeap
    )

main :: IO ()
main = do
    putStrLn "LAZY DEMAND-DRIVEN CALL STACK"
    putStrLn "para mergeHeapAlg (apo buildMergeCoAlg (left, right))"
    putStrLn ""
    putStrLn "This is not an eager apo pass followed by a para pass."
    putStrLn "para starts at 2, then demands child computations as their ranks are needed."
    putStrLn "Each nested frame shows its own LEFT, RIGHT, and returned RESULT."
    putStrLn "At entry RESULT is <thunk>; children are not computed by fmap immediately."
    putStrLn "A returned RESULT is the subtree repaired by para at that frame."
    putStrLn "The full heap diagrams force suspended subtrees for display only;"
    putStrLn "the source algorithm itself need not evaluate those descendants."
    putStrLn ""
    result <- lazyMerge 0 1 leftHeapToMerge rightHeapToMerge
    putStrLn ""
    putStrLn "FINAL RESULT"
    forM_ (drawHeap "RESULT" result) putStrLn
    putStrLn ""
    putStrLn ("Matches mergeHeaps: " ++ show (result == mergeHeaps leftHeapToMerge rightHeapToMerge))

lazyMerge :: Int -> Int -> LeftistHeap' Int -> LeftistHeap' Int -> IO (LeftistHeap' Int)
lazyMerge depth level left right = do
    let layer = buildMergeCoAlg (left, right)
    traceLine depth ("para " ++ layerRoot layer
        ++ " → demand apo (" ++ heapLabel left ++ "-tree, " ++ heapLabel right ++ "-tree)")
    traceLine (depth + 1) "para needs out (apo ...), so demand ONE apo layer"
    printThreeTrees (depth + 2) left right Nothing
    case layer of
        EmptyHeapF -> do
            traceLine (depth + 1) "buildMergeCoAlg returns EmptyHeapF"
            traceLine (depth + 1) "<-- para returns ∅"
            pure emptyHeap
        HeapNodeF value rank reused leftEither rightEither -> do
            traceLine (depth + 1)
                ("apo returns outer node " ++ show value ++ "; children remain thunks")
            traceLine (depth + 2) ("LEFT child layer  = " ++ describeChild leftEither)
            traceLine (depth + 2) ("RIGHT child layer = " ++ describeChild rightEither)
            traceLine (depth + 1) ("para applies mergeHeapAlg at " ++ show value)
            if reused
                then traceLine (depth + 2)
                    "True: original children suffice; recursive para thunks are discarded"
                else traceLine (depth + 2)
                    "False: child ranks are needed; demand left then right folded children"
            leftResult <- lazyChild (depth + 3) (level + 1) "left" leftEither
            rightResult <- lazyChild (depth + 3) (level + 1) "right" rightEither
            let result = para mergeHeapAlg
                    (In (HeapNodeF value rank reused leftResult rightResult))
            traceLine (depth + 1) (explainResult value leftResult rightResult)
            traceLine (depth + 1) ("return " ++ heapLabel result ++ "-tree from para frame " ++ show level)
            printThreeTrees (depth + 2) left right (Just result)
            pure result

lazyChild
    :: Int
    -> Int
    -> String
    -> Either (LeftistHeap' Int) (LeftistHeap' Int, LeftistHeap' Int)
    -> IO (LeftistHeap' Int)
lazyChild depth level childName child = do
    traceLine depth ("DEMAND " ++ childName ++ " folded child")
    case child of
        Left subtree -> do
            traceLine (depth + 1) "Left: fanin = id; no further apo recursion"
            case subtree of
                In (HeapNodeF value _ True _ _) ->
                    traceLine (depth + 1)
                        ("para at reused " ++ show value
                            ++ " uses original children; descendants are not folded")
                _ -> pure ()
            let result = para mergeHeapAlg subtree
            traceLine (depth + 1) ("<-- " ++ childName ++ " child root = " ++ heapLabel result)
            pure result
        Right (left, right) -> do
            traceLine (depth + 1) "Right: fanin = apo ...; demand the nested apo layer"
            result <- lazyMerge (depth + 2) level left right
            traceLine (depth + 1) ("<-- " ++ childName ++ " child root = " ++ heapLabel result)
            pure result

describeChild
    :: Either (LeftistHeap' Int) (LeftistHeap' Int, LeftistHeap' Int)
    -> String
describeChild (Left subtree) = "Left <reused subtree; para thunk> " ++ heapLabel subtree
describeChild (Right (left, right)) =
    "Right <apo thunk> (" ++ heapLabel left ++ ", " ++ heapLabel right ++ ")"

heapLabel :: LeftistHeap' Int -> String
heapLabel (In EmptyHeapF) = "∅"
heapLabel (In (HeapNodeF value _ reused _ _)) =
    (if reused then "*" else "") ++ show value

layerRoot :: Show a => LeftistHeapF a r -> String
layerRoot EmptyHeapF = "∅"
layerRoot (HeapNodeF value _ _ _ _) = show value

data PartialHeap = PartialEmpty | PartialNode Int PartialHeap PartialHeap

fromHeap :: LeftistHeap' Int -> PartialHeap
fromHeap (In EmptyHeapF) = PartialEmpty
fromHeap (In (HeapNodeF value _ _ left right)) =
    PartialNode value (fromHeap left) (fromHeap right)

printThreeTrees
    :: Int
    -> LeftistHeap' Int
    -> LeftistHeap' Int
    -> Maybe (LeftistHeap' Int)
    -> IO ()
printThreeTrees depth left right result = do
    traceLine depth (case result of
        Nothing -> "ON ENTRY: RESULT is a thunk"
        Just _ -> "ON RETURN: all three trees are shown together")
    forM_ (sideBySide
        (drawHeap "LEFT" left)
        (drawHeap "RIGHT" right)
        (maybe ["RESULT", "<thunk>"] (drawHeap "RESULT") result))
        (traceLine (depth + 1))

explainResult :: Int -> LeftistHeap' Int -> LeftistHeap' Int -> String
explainResult value left right =
    "para at " ++ show value ++ " receives children ("
        ++ heapLabel left ++ ", " ++ heapLabel right ++ "); " ++ repairDescription left right
  where
    repairDescription (In EmptyHeapF) (In EmptyHeapF) = "rank = 1"
    repairDescription (In EmptyHeapF) _ = "swap nonempty child left; rank = 1"
    repairDescription _ (In EmptyHeapF) = "rank = 1"
    repairDescription (In (HeapNodeF _ leftRank _ _ _)) (In (HeapNodeF _ rightRank _ _ _))
        | leftRank >= rightRank = "no swap; rank = " ++ show (rightRank + 1)
        | otherwise = "swap children; rank = " ++ show (leftRank + 1)

traceLine :: Int -> String -> IO ()
traceLine depth message = putStrLn (replicate (depth * 2) ' ' ++ message)

data Diagram = Diagram
    { diagramRows :: [String]
    , diagramRoot :: Int
    , diagramWidth :: Int
    }

drawHeap :: String -> LeftistHeap' Int -> [String]
drawHeap heading heap = heading : diagramRows (drawNode (fromHeap heap))

drawNode :: PartialHeap -> Diagram
drawNode PartialEmpty = Diagram ["∅"] 0 1
drawNode (PartialNode value left right) =
    Diagram (rootRow : branchRow : childRows) rootPosition totalWidth
  where
    label = show value
    leftDiagram = drawNode left
    rightDiagram = drawNode right
    leftWidth = diagramWidth leftDiagram
    rightWidth = diagramWidth rightDiagram
    leftRoot = diagramRoot leftDiagram
    rightRoot = leftWidth + gap + diagramRoot rightDiagram
    rootPosition = (leftRoot + rightRoot) `div` 2
    totalWidth = leftWidth + gap + rightWidth
    rootRow = replicate (rootPosition - labelHalf) ' ' ++ label
    labelHalf = length label `div` 2
    branchRow = padTo leftRoot "" ++ "┌"
        ++ dashes (rootPosition - leftRoot - 1) ++ "┴"
        ++ dashes (rightRoot - rootPosition - 1) ++ "┐"
    childRows = zipRows leftWidth rightWidth
        (diagramRows leftDiagram) (diagramRows rightDiagram)
    gap = 4
    dashes count = replicate (max 0 count) '─'

zipRows :: Int -> Int -> [String] -> [String] -> [String]
zipRows leftWidth rightWidth leftRows rightRows =
    zipWith combine (pad leftRows) (pad rightRows)
  where
    rowCount = max (length leftRows) (length rightRows)
    pad rows = rows ++ replicate (rowCount - length rows) ""
    combine leftRow rightRow = padTo leftWidth leftRow
        ++ replicate rightGap ' ' ++ padTo rightWidth rightRow
    rightGap = 4

sideBySide :: [String] -> [String] -> [String] -> [String]
sideBySide left right result =
    zipWith3 joinRows (pad left) (pad right) (pad result)
  where
    rowCount = maximum (map length [left, right, result])
    widths = map (maximum . map length) [left, right]
    pad rows = rows ++ replicate (rowCount - length rows) ""
    joinRows leftRow rightRow resultRow =
        padTo (head widths) leftRow ++ "   │   "
            ++ padTo (widths !! 1) rightRow ++ "   │   " ++ resultRow

padTo :: Int -> String -> String
padTo width text = text ++ replicate (max 0 (width - length text)) ' '

leftHeapToMerge :: LeftistHeap' Int
leftHeapToMerge =
    In (HeapNodeF 2 2 False
        (In (HeapNodeF 4 1 False
            (In (HeapNodeF 8 1 False
                (In EmptyHeapF)
                (In EmptyHeapF)))
            (In EmptyHeapF)))
        (In (HeapNodeF 5 1 False
            (In EmptyHeapF)
            (In EmptyHeapF))))

rightHeapToMerge :: LeftistHeap' Int
rightHeapToMerge =
    In (HeapNodeF 3 2 False
        (In (HeapNodeF 6 1 False
            (In (HeapNodeF 9 1 False
                (In EmptyHeapF)
                (In EmptyHeapF)))
            (In EmptyHeapF)))
        (In (HeapNodeF 7 1 False
            (In EmptyHeapF)
            (In EmptyHeapF))))
