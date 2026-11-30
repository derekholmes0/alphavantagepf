# Add or download Descriptive Data

Adds descriptive data to
[`av_runShiny()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.md)
internal data by download

## Usage

``` r
av_add_descriptives(
  equitylist = NULL,
  maxage = 0,
  n_holdings = 15,
  flush_freq = 500
)
```

## Arguments

- equitylist:

  (default NULL) A list with tickers for which to retrieve earnings
  (from AlphaVantage) If NULL, downloads data for all tickers in Price
  history If "all_in_listings", downloads data for all listings. **Note
  this will take a very long time. COnsider breaking it up** If
  "all_prev" redownloads all data wwith valid dexcriptive information
  previously downloaded if "burst", downloads listings for which
  Alphavantage thought there was a burst pattern. If a list, only those
  in list will be updated

- maxage:

  (default: 0) Maxmium number of days since last downloaded to skip
  reloading

- n_holdings:

  (default: 15) Number of top holdings (by weight) for ETFs to save

- flush_freq:

  (default: 500) Number of consecutive calls between disk saves

## Value

Summary of what was added

## Details

Add Descriptive Data

## See also

[`av_runShiny()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# To add earnings for a set of tickers
av_add_descriptives(c("SPY","QQQ"))
} # }
```
