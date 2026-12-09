# Configure or query sits parallel processing

`sits_parallel` starts, restarts, stops, or gets a persistent `PSOCK`
cluster used by `sits` functions that support parallel processing.

To stop the cluster and free resources, call
`sits_parallel(workers = 0)` (recommended). Calling with `workers = 1`
has the same effect (parallel disabled).

When called with no arguments, `sits_parallel()` returns the current
cluster object. If no cluster is active, it returns `NULL`.

## Usage

``` r
sits_parallel(workers, log = FALSE, output_dir = NULL)
```

## Arguments

- workers:

  Number of workers to use (integer).

  - `workers >= 2`: start or restart a `PSOCK` cluster with `workers`
    workers.

  - `workers <= 1`: stop any active cluster.

- log:

  Logical. If `TRUE`, enables worker log/debug mode.

- output_dir:

  Output directory where log files are written when `log = TRUE`.

## Value

If called with no arguments, returns the current `parallel` cluster
object or `NULL` if no cluster is active.

If called with `workers`, returns `invisible(NULL)`.

## Note

This function is intended for long pipelines and production environments
where repeatedly creating and stopping clusters inside each `sits` call
is expensive. After `sits_parallel(workers = N)` is called, `sits`
functions can reuse the same cluster across multiple calls.

When `workers >= 2`, worker processes inherit the current library paths
([`.libPaths()`](https://rdrr.io/r/base/libPaths.html)) and selected
environment variables required for data access (for example, variables
starting with `AWS_`).

## See also

Other utilities:
[`sits_config()`](https://e-sensing.github.io/sits/reference/sits_config.md),
[`sits_config_show()`](https://e-sensing.github.io/sits/reference/sits_config_show.md),
[`sits_config_user_file()`](https://e-sensing.github.io/sits/reference/sits_config_user_file.md),
[`sits_factory_function()`](https://e-sensing.github.io/sits/reference/sits_factory_function.md),
[`sits_list_collections()`](https://e-sensing.github.io/sits/reference/sits_list_collections.md),
[`sits_run_examples()`](https://e-sensing.github.io/sits/reference/sits_run_examples.md),
[`sits_run_tests()`](https://e-sensing.github.io/sits/reference/sits_run_tests.md)

## Author

Rolf Simoes, <rolf.simoes@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    # Start a persistent cluster
    sits_parallel(workers = 2)

    # Query the current cluster
    cl <- sits_parallel()
    cl

    # Stop the cluster (recommended)
    sits_parallel(workers = 0)

    # Alternative stop (also disables parallel)
    sits_parallel(workers = 1)
}
```
