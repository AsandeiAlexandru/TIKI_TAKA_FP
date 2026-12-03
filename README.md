# Tiki-Taka Pass Length Estimation (Haskell)

Estimates the average pass length between two players on a 105m x 68m football pitch using a corecursive PRNG, an infinite pass-distance stream (`iterate`), and a strict 3-ary reduction tree.

## Files

- `problem.hs` — Haskell implementation (`Main` module, zero external dependencies).
- `problem.exe` — Precompiled Windows executable (`ghc -O2`).

## Build & Run

Using GHC:

```bash
ghc -O2 problem.hs -o problem
./problem
```

Or interactively with GHCi:

```bash
ghci problem.hs
> main
```

## Inputs

When prompted, enter two integers:

1. **Tree height** (recommended `8` to `14`) — The height of the 3-ary (ternary) reduction tree. A tree of height $h$ creates $3^h$ leaf nodes and averages their results bottom-up to the root.
2. **Precision** (recommended `1` to `5`) — The number of consecutive passes taken from the pass stream at each leaf node (this is also the number of elements in `Root elements` whose mean is printed as `Average`).
