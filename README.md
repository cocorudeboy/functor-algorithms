# Functor Algorithms

Computer science algorithms implemented using functor algebras in Haskell.

## 🚀 Overview

This project explores the implementation of classic data structures and algorithms by leveraging functor-based recursion schemes and fixed-point types. By separating the structure of the data (the functor) from the recursive traversal, the code achieves a high degree of modularity and elegance.

## 🛠️ Implementation Details

### Data Structures (`Poison.DataStructures`)
- **Fixed Point Types**: Implementation of `Fix` for recursive structures.
- **Tree Variants**: 
    - `ATreeF` (Algebraic Trees)
    - `RedBlackTreeF` (Red-Black Trees)
    - `BranchBTreeF` & `LeafBTreeF`
    - `BranchRoseTreeF`
    - `LeftistHeapF` (Leftist Min Heaps)
- **Lists**: `ListF` functor.

### Algorithms (`Poison.Algorithms`)
- **Sorting**:
    - QuickSort
    - MergeSort
    - BubbleSort
    - InsertionSort
- **Priority Queues**:
    - LeftistHeap (merge-based min heap)
- **Graph Theory**:
    - Breadth-First Search (BFS)
    - Depth-First Search (DFS)
- **Advanced Techniques**:
    - Dynamic Programming
    - Memoization
    - Decrease and Conquer
    - Helper Method Recursion

## 📦 Installation & Usage

This project uses `cabal`.

### Build
```bash
cabal build
```

### Test
```bash
cabal test
```

## ⚖️ License
Currently set to `NONE`.
