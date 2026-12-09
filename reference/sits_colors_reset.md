# Function to reset sits color table

Resets the color table

## Usage

``` r
sits_colors_reset()
```

## Value

No return, called for side effects

## See also

Other visualization:
[`sits_colors()`](https://e-sensing.github.io/sits/reference/sits_colors.md),
[`sits_colors_qgis()`](https://e-sensing.github.io/sits/reference/sits_colors_qgis.md),
[`sits_colors_set()`](https://e-sensing.github.io/sits/reference/sits_colors_set.md),
[`sits_colors_show()`](https://e-sensing.github.io/sits/reference/sits_colors_show.md),
[`sits_sankey()`](https://e-sensing.github.io/sits/reference/sits_sankey.md),
[`sits_view()`](https://e-sensing.github.io/sits/reference/sits_view.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    # reset the default colors supported by SITS
    sits_colors_reset()
}
```
