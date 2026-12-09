# List the cloud collections supported by sits

Prints the collections available in each cloud service supported by
sits. Users can select to get information only for a single service by
using the `source` parameter.

## Usage

``` r
sits_list_collections(source = NULL)
```

## Arguments

- source:

  Data source to be shown in detail.

## Value

Prints collections available in each cloud service supported by sits.

## See also

Other utilities:
[`sits_config()`](https://e-sensing.github.io/sits/reference/sits_config.md),
[`sits_config_show()`](https://e-sensing.github.io/sits/reference/sits_config_show.md),
[`sits_config_user_file()`](https://e-sensing.github.io/sits/reference/sits_config_user_file.md),
[`sits_factory_function()`](https://e-sensing.github.io/sits/reference/sits_factory_function.md),
[`sits_parallel()`](https://e-sensing.github.io/sits/reference/sits_parallel.md),
[`sits_run_examples()`](https://e-sensing.github.io/sits/reference/sits_run_examples.md),
[`sits_run_tests()`](https://e-sensing.github.io/sits/reference/sits_run_tests.md)

## Examples

``` r
if (sits_run_examples()) {
    # show the names of the colors supported by SITS
    sits_list_collections()
}
```
