# Tiki-Taka Pass Length Estimation (Haskell)

Estimates the average pass length between two players on a 105m x 68m football pitch using a corecursive PRNG, an infinite pass-distance stream (`iterate`), and a strict 3-ary reduction tree.

## Files

- `problem.hs` — Haskell implementation (`Main` module, zero external dependencies).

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

When prompted, enter a tree height (recommended `11` to `14`).
