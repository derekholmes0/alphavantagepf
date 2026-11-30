# Graph Implied Volatilites Term Structures

Graph Implied Volatility term structures

## Usage

``` r
av_IVTS(todo, rv)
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

Graphs a scatterplot of implied volatilities vs strike and tenor

## See also

[`av_runShiny_addFunctions()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny_addFunctions.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Plot 50 delta calls 1 month out for three tickers
# From App command line: IBM;SPY;QQQ IVTS
} # }
```
