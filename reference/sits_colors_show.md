# Function to show colors in SITS

Shows the default SITS colors

## Usage

``` r
sits_colors_show(legend = NULL, font_family = "sans")
```

## Arguments

- legend:

  One of the accepted legends in sits

- font_family:

  A font family loaded in SITS

## Value

no return, called for side effects

## See also

Other visualization:
[`sits_colors()`](https://e-sensing.github.io/sits/reference/sits_colors.md),
[`sits_colors_qgis()`](https://e-sensing.github.io/sits/reference/sits_colors_qgis.md),
[`sits_colors_reset()`](https://e-sensing.github.io/sits/reference/sits_colors_reset.md),
[`sits_colors_set()`](https://e-sensing.github.io/sits/reference/sits_colors_set.md),
[`sits_sankey()`](https://e-sensing.github.io/sits/reference/sits_sankey.md),
[`sits_view()`](https://e-sensing.github.io/sits/reference/sits_view.md)

## Author

Gilberto Camara, <gilberto.camara@inpe.br>

## Examples

``` r
if (sits_run_examples()) {
    # show the colors supported by SITS
    sits_colors_show()
}
```
