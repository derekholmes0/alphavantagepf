# Extract data from Alpha Vantage retuned data

Extract data from Alpha Vantage retuned data

## Usage

``` r
av_reset_defaults(fileopts = FALSE, keep_apikeys = TRUE, resetgrep = "*")
```

## Arguments

- fileopts:

  (default: FALSE) If TRUE, then remove all files and subdirectories

- keep_apikeys:

  (default: TRUE) Keep whatever API keys are stored

- resetgrep:

  (default "\*") Only reset grepped default variables

## Value

No return

## Details

Resets
[`av_runShiny()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.md)
defaults to original (newly installed) state

## See also

[`av_runShiny()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.md)

## Examples

``` r
if (FALSE) { # \dontrun{
av_reset_defaults()
} # }
```
