# ShinyApp Function Reference

## Functions included in the `av_runShiny()` app

This vignette will give details about included functions in the
[`av_runShiny()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.md)
app. It will describe usage (including parameters) and formulas behind
the outputs, and provide pointers and examples as needed. This vignette
is not comprehensive, as many of the functions are self-evident from the
documentation or help strings.

## Review of broad function categories

## Ease of Use Functions

Functions which can help keep track of your thought processes. Each
command run is saved for future reference:

| Function | Options | Description                                          |
|:--------:|:-------:|:-----------------------------------------------------|
|   AV.H   | grepstr | Summary of available functions                       |
| AV.HIST  |         | History of asset-specific commands run               |
|   AV.R   |  nitem  | Recall a specific recent command to the command line |

## Graphing Functions

Most of the graphing options are self explanatory. A few notes:

- Ending commands with a “2” are meant to place a graph below the most
  recently generated graph without a “2”
- *RV*
  - This command produces a set of graphs designed to understand the
    relative behaviors of assets on the main line against a
    counterasset.
- *SCAT*
  - `SCAT 0.2` will (for example) produce a scattperplot of returns with
    a piecewise linear regression, with each slope determined in three
    categories: X axis returns below the 20th percentile of all returns,
    X axis returns above the 80th percentile of returns, and all others.
- *SEAS*
  - `SEAS qtr` will produce (for example) a quyarterly seasonality
    graph. If the number of categories (seasonal periods) are high,
    hexplots will be used instead. See
    [FinanceGraphs](https://github.com/derekholmes0/FinanceGraphs) for
    further details.
- *GV*
  - Historical Volatility calculations are performed using the
    [`TTR::volatility`](https://rdrr.io/pkg/TTR/man/volatility.html)
    function with parameters taken from the `Histvolparams` field in
    AVOPTS. The default is to use the Yang Zhang formula which uses
    open, high, low and close values. with a 20 day window and a 252
    period year.
  - Relative volatlities vs a counterasset is slwo

## Equity Specific Functions

- *DES*
  - **Note that two tabs are used**: MAIN for equities and ETF for ETFs
- *DIV*
  - Function *DVD* is an alias for the same analysis.

## Options Functions

- See Separate Options vignette.
