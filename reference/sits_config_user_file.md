# Create a user configuration file.

Creates a user configuration file.

## Usage

``` r
sits_config_user_file(file_path, overwrite = FALSE)
```

## Arguments

- file_path:

  file to store the user configuration file

- overwrite:

  replace current configuration file?

## Value

Called for side effects

## See also

Other utilities:
[`sits_config()`](https://e-sensing.github.io/sits/reference/sits_config.md),
[`sits_config_show()`](https://e-sensing.github.io/sits/reference/sits_config_show.md),
[`sits_factory_function()`](https://e-sensing.github.io/sits/reference/sits_factory_function.md),
[`sits_list_collections()`](https://e-sensing.github.io/sits/reference/sits_list_collections.md),
[`sits_parallel()`](https://e-sensing.github.io/sits/reference/sits_parallel.md),
[`sits_run_examples()`](https://e-sensing.github.io/sits/reference/sits_run_examples.md),
[`sits_run_tests()`](https://e-sensing.github.io/sits/reference/sits_run_tests.md)

## Examples

``` r
user_file <- paste0(tempdir(), "/my_config_file.yml")
sits_config_user_file(user_file)
#> Warning: save default user configuratiin
#>  - please update your SITS_CONFIG_USER_FILE environmental variable 
#>  to point to the chosen file
```
