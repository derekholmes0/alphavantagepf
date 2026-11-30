# Graph Implied Volatilites

Graph Implied Volatilites by Symbol, expiration code, and moneyness

## Usage

``` r
av_GPIV(todo, rv)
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

Graphs times series of Implied volatilties. By default, 50 delta 1mo
options are graphed, but can be overridden in the parmaeters following
the `GPIV` function, or within the asset set as shown in the examples
below:

## See also

[`av_runShiny_addFunctions()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny_addFunctions.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Plot 50 delta calls 1 month out for three tickers
# From App command line: IBM;SPY;QQQ GPIV
# Plot  25 delta calls 2 months out for three tickers
# From App command line: IBM;SPY;QQQ GPIV mo_2 C25
# Plot 2 month options and 1 month 25 delta options for SPY, along with 1 month 50delta default
# From App command line: SPY,mo_2,C25;SPY,mo_1,C25;SPY GPiV
} # }
```
