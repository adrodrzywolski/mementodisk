# mementodisk

Disk-backed memoization with dependency signatures for fast, reproducible pipelines.

## Installation

```r
# install.packages("remotes")
remotes::install_github("adrodrzywolski/mementodisk")
```

## Why?

- Cache results of expensive expressions to disk (via `{cachem}`).
- Keys are robust: AST of the expression + dependency signature (+ optional function-body fingerprints).
- Simple infix operators for convenient assignment.
- Utilities to prune old cache entries by logical object name.

## Quick start

```r
library(mementodisk)

# Basic memoized assign
{ Sys.sleep(1); 1 + 1 } %->% x
x
# Re-running is instant unless code or deps change
{ Sys.sleep(1); 1 + 1 } %->% x

# With explicit dependencies (objects or file paths)
a <- 10
{ a + 5 } %->deps% y(deps = "a")
a <- 11
{ a + 5 } %->deps% y(deps = "a")  # recomputes

# Leftwards variant
z %<-% { 2 * 21 }

# Prune cache
memo_cache_keep_latest_per_name()
memo_cache_prune_name("x", keep_n = 1)
```

## Notes

- The cache directory defaults to `cache-memo` in the working directory.
- Dependencies:
  - Object names present in the evaluation environment are hashed by value.
  - File paths contribute modification time and size.
  - Unknown names are recorded but do not trigger recompute (they are marked `sym:...:NA`).
- Set `include_fn_bodies = TRUE` to include fingerprints of any functions referenced by the expression.

## License

MIT
