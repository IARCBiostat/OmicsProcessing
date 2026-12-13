# Unregister a parallel cluster used for parallel processing

Stops a previously registered parallel cluster (if provided) and resets
the foreach backend to sequential execution via
[`foreach::registerDoSEQ()`](https://rdrr.io/pkg/foreach/man/registerDoSEQ.html).
If the cluster cannot be stopped, a warning is issued and the backend is
still reset.

## Usage

``` r
unregister_cluster(cluster = NULL)
```

## Arguments

- cluster:

  The parallel cluster object to stop and unregister (default is
  `NULL`).

## Value

Invisibly returns `NULL`.
