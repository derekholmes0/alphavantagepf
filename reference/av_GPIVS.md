# Graph Implied Volatilite Spreads

Graph ATM Implied Volatilites

## Usage

``` r
av_GPIVS(todo, rv)
```

## Arguments

- todo:

  Data structure containing command and assets

- rv:

  Copy of internal av_runShiny() state

## Value

List of output items displayed within to
[`av_runShiny()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.md)

## Details

Graphs Spread of first option less second option

## See also

[`av_runShiny_addFunctions()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny_addFunctions.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Plot 50 delta calls 1 month out for three tickers
# From App command line: IBM;SPY GPIVS
} # }
```
