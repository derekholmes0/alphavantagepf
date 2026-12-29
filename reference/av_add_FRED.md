# Add data directly from FRED

Adds FRED tickers to
[`av_runShiny()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.md)
internal data.

## Usage

``` r
av_add_FRED(fredsymbol = NULL, symbol = NULL, delay = 0)
```

## Arguments

- fredsymbol:

  A string or list of strings with FRED symbols. If null or blank,
  updates all previously downloaded FRED series

- symbol:

  An optional string or list of strings (matching the length of
  `fredsymbol` with symbol names to be used in AV data. Symbols used
  default to FRED symbols.

- delay:

  (default: 0) delay between each call to FRED

## Value

Nothing

## Details

Add FRED DATA

Requires the user key `FRED_key `to be set in AVOPTS page

## See also

[`av_runShiny()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.md)

## Examples

``` r
if (FALSE) { # \dontrun{
av_add_FRED("SOFR", symbol=c("SOFRON"))
} # }
```
