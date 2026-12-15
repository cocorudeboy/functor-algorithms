module Main (main) where

import Poison.Algorithms.LeftistHeap
    ( buildMergeCoAlg
    , mergeHeapAlg
    , mergeHeaps
    )
import Poison.DataStructures.Fix (Fix (In), apo, out, para)
import Poison.DataStructures.LeftistHeapF
    ( LeftistHeap'
    , LeftistHeapF (EmptyHeapF, HeapNodeF)
    , emptyHeap
    , singletonHeap
    )

main :: IO ()
main = do
    let leftHeap = singletonHeap 1
        rightHeap = singletonHeap 2
        seed = (leftHeap, rightHeap)
        intermediate = apo buildMergeCoAlg seed

    putStrLn "Example: apo buildMergeCoAlg (singletonHeap 1, singletonHeap 2)"
    putStrLn ""
    putStrLn "Input heaps:"
    putStrLn ("  left  = " ++ prettyHeap leftHeap)
    putStrLn ("  right = " ++ prettyHeap rightHeap)
    putStrLn ""
    putStrLn "apo rCoalg = In . fmap fanin . rCoalg"
    putStrLn "  where fanin = either id (apo rCoalg)"
    putStrLn ""
    traceApo seed
    putStrLn "Intermediate tree: apo buildMergeCoAlg seed"
    putStrLn ("  " ++ show intermediate)
    putStrLn ""
    putStrLn "para mergeHeapAlg then repairs rank and clears the temporary True flags:"
    putStrLn ("  " ++ show (para mergeHeapAlg intermediate))
    putStrLn ""
    putStrLn "mergeHeaps leftHeap rightHeap gives the same final heap:"
    putStrLn ("  " ++ show (mergeHeaps leftHeap rightHeap))
    putStrLn ""
    putStrLn "================ CALL STACK ================"
    putStrLn "Indentation is call depth; <-- marks a return."
    putStrLn ""
    putStrLn "Phase 1: construction (top-down)"
    tracedApo 0 seed
    putStrLn ""
    putStrLn "Phase 2: fold (children before parent)"
    tracedPara 0 intermediate
    putStrLn ""
    putStrLn "Note: True nodes are reused without traversing their children."
    putStrLn ""
    putStrLn "========= LAZY DEMAND-DRIVEN CALL STACK ========="
    putStrLn "Nested indentation shows which pending computation is being demanded."
    putStrLn "<thunk> means a child computation is stored but not yet run."
    putStrLn ""
    lazyResult <- lazyMerge 0 seed
    putStrLn ("Final result: " ++ show lazyResult)
    putStrLn ("Matches mergeHeaps: " ++ show (lazyResult == mergeHeaps leftHeap rightHeap))

traceApo :: (LeftistHeap' Int, LeftistHeap' Int) -> IO ()
traceApo seed@(leftHeap, rightHeap) = do
    let layer = buildMergeCoAlg seed
        childLayer = fmap fanin layer
        outputLayer = In childLayer

    putStrLn ("Call with seed (" ++ prettyHeap leftHeap ++ ", " ++ prettyHeap rightHeap ++ ")")
    putStrLn ("  buildMergeCoAlg seed = " ++ show layer)
    putStrLn "  fmap fanin applies fanin to BOTH recursive child positions:"
    putStrLn ("    " ++ show childLayer)
    putStrLn ("  In (fmap fanin layer) = " ++ show outputLayer)
    putStrLn ""
    case layer of
        EmptyHeapF -> pure ()
        HeapNodeF _ _ _ (Left _) (Left _) -> pure ()
        HeapNodeF _ _ _ leftChild rightChild -> do
            continue "left" leftChild
            continue "right" rightChild
  where
    fanin = either id (apo buildMergeCoAlg)
    continue _ (Left _) = pure ()
    continue childName (Right nextSeed) = do
        putStrLn ("The " ++ childName ++ " child was Right, so apo continues:")
        traceApo nextSeed

lazyMerge :: Int -> (LeftistHeap' Int, LeftistHeap' Int) -> IO (LeftistHeap' Int)
lazyMerge depth seed = do
    traceLine depth "DEMAND para mergeHeapAlg (apo buildMergeCoAlg seed)"
    traceLine depth "--> para needs the outer Fix layer"
    lazyApoLayer (depth + 1) seed lazyParaAt
  where
    lazyParaAt value rank reused leftThunk rightThunk
        | reused = do
            traceLine depth "    mergeHeapAlg True: demand original children, not folded results"
            left <- leftThunk
            right <- rightThunk
            traceLine depth "<-- return reused node with False flag"
            pure (In (HeapNodeF value rank False left right))
        | otherwise = do
            traceLine depth "    mergeHeapAlg False: demand both folded child results"
            left <- leftThunk
            right <- rightThunk
            traceLine depth ("    apply mergeHeapAlg at value " ++ show value)
            let result = para mergeHeapAlg (In (HeapNodeF value rank False left right))
            traceLine depth ("<-- para returns " ++ prettyHeap result)
            pure result

lazyApoLayer
    :: Int
    -> (LeftistHeap' Int, LeftistHeap' Int)
    -> (Int -> Int -> Bool -> IO (LeftistHeap' Int) -> IO (LeftistHeap' Int) -> IO (LeftistHeap' Int))
    -> IO (LeftistHeap' Int)
lazyApoLayer depth seed@(leftHeap, rightHeap) consumeLayer = do
    traceLine depth "--> apo: demand buildMergeCoAlg seed"
    traceLine depth ("    seed = (" ++ prettyHeap leftHeap ++ ", " ++ prettyHeap rightHeap ++ ")")
    case buildMergeCoAlg seed of
        EmptyHeapF -> do
            traceLine depth "    coalgebra returns EmptyHeapF"
            traceLine depth "<-- In EmptyHeapF; para applies mergeHeapAlg EmptyHeapF"
            pure emptyHeap
        HeapNodeF value rank reused leftEither rightEither -> do
            traceLine depth ("    coalgebra returns one layer at value " ++ show value)
            traceLine depth "<-- In layer; both fmapped children remain <thunk>"
            consumeLayer value rank reused
                (lazyFanin (depth + 1) "left" leftEither)
                (lazyFanin (depth + 1) "right" rightEither)

lazyFanin
    :: Int
    -> String
    -> Either (LeftistHeap' Int) (LeftistHeap' Int, LeftistHeap' Int)
    -> IO (LeftistHeap' Int)
lazyFanin depth childName child = do
    traceLine depth ("DEMAND fmap fanin/fanout result for " ++ childName ++ " child")
    case child of
        Left subtree -> do
            traceLine depth "    Left: fanin = id; original subtree already available"
            traceLine depth "    fanout stores (original, para original) as <thunk>"
            traceLine depth ("<-- para mergeHeapAlg subtree = " ++ prettyHeap subtree)
            pure (para mergeHeapAlg subtree)
        Right nextSeed -> do
            traceLine depth "    Right: fanin = apo; demand that recursive apo layer"
            lazyApoLayer (depth + 1) nextSeed (lazyParaChild depth)

lazyParaChild
    :: Int
    -> Int
    -> Int
    -> Bool
    -> IO (LeftistHeap' Int)
    -> IO (LeftistHeap' Int)
    -> IO (LeftistHeap' Int)
lazyParaChild depth value rank reused leftThunk rightThunk
    | reused = do
        traceLine depth "    True child: mergeHeapAlg reuses originals; no para recursion"
        left <- leftThunk
        right <- rightThunk
        pure (In (HeapNodeF value rank False left right))
    | otherwise = do
        traceLine depth "    False child: recursively demand its para-folded children"
        left <- leftThunk
        right <- rightThunk
        let result = para mergeHeapAlg (In (HeapNodeF value rank False left right))
        traceLine depth ("<-- child para returns " ++ prettyHeap result)
        pure result

tracedApo :: Int -> (LeftistHeap' Int, LeftistHeap' Int) -> IO ()
tracedApo depth seed@(leftHeap, rightHeap) = do
    traceLine depth ("--> apo buildMergeCoAlg (" ++ prettyHeap leftHeap ++ ", " ++ prettyHeap rightHeap ++ ")")
    let layer = buildMergeCoAlg seed
    traceLine depth ("    buildMergeCoAlg returns " ++ shortLayer showEither layer)
    case layer of
        EmptyHeapF -> traceLine depth "<-- In EmptyHeapF"
        HeapNodeF _ _ _ leftChild rightChild -> do
            continueApo depth "left" leftChild
            continueApo depth "right" rightChild
            traceLine depth "<-- In current layer, with completed children"
  where
    showEither (Left subtree) = "Left (" ++ prettyHeap subtree ++ ")"
    showEither (Right (nextLeft, nextRight)) =
        "Right (" ++ prettyHeap nextLeft ++ ", " ++ prettyHeap nextRight ++ ")"

continueApo :: Int -> String -> Either (LeftistHeap' Int) (LeftistHeap' Int, LeftistHeap' Int) -> IO ()
continueApo depth childName (Left subtree) =
    traceLine depth ("    fanin " ++ childName ++ " (Left subtree) = id subtree = " ++ prettyHeap subtree)
continueApo depth childName (Right nextSeed) = do
    traceLine depth ("    fanin " ++ childName ++ " (Right seed) = apo buildMergeCoAlg seed")
    tracedApo (depth + 1) nextSeed

tracedPara :: Int -> LeftistHeap' Int -> IO ()
tracedPara depth tree = do
    traceLine depth ("--> para mergeHeapAlg " ++ prettyHeap tree)
    case out tree of
        EmptyHeapF -> traceLine depth "<-- mergeHeapAlg EmptyHeapF = Empty"
        HeapNodeF value rank reused left right -> do
            if reused
                then traceLine depth "    True node: reuse original children; no recursive para calls"
                else do
                    traceLine depth "    fmap fanout: recursively fold left child"
                    tracedPara (depth + 1) left
                    traceLine depth "    fmap fanout: recursively fold right child"
                    tracedPara (depth + 1) right
            let originalLayer = HeapNodeF value rank reused left right
                layer = fmap (\child -> (child, para mergeHeapAlg child)) originalLayer
                result = mergeHeapAlg layer
            traceLine depth ("    mergeHeapAlg receives " ++ shortLayer showFanout layer)
            traceLine depth ("<-- mergeHeapAlg returns " ++ prettyHeap result)
  where
    showFanout (original, result) = "(" ++ prettyHeap original ++ ", " ++ prettyHeap result ++ ")"

shortLayer :: (r -> String) -> LeftistHeapF Int r -> String
shortLayer _ EmptyHeapF = "EmptyHeapF"
shortLayer showChild (HeapNodeF value rank reused left right) =
    "HeapNodeF " ++ show value ++ " " ++ show rank ++ " " ++ show reused
        ++ " (" ++ showChild left ++ ") (" ++ showChild right ++ ")"

traceLine :: Int -> String -> IO ()
traceLine depth message = putStrLn (replicate (depth * 4) ' ' ++ message)

prettyHeap :: LeftistHeap' Int -> String
prettyHeap heap = case out heap of
    EmptyHeapF -> "Empty"
    HeapNodeF value rank reused left right ->
        "Node" ++ (if reused then "*" else "") ++ " " ++ show value
            ++ " (rank " ++ show rank ++ ") "
            ++ "[" ++ prettyHeap left ++ "] [" ++ prettyHeap right ++ "]"
