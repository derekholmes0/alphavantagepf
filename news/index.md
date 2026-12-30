# Changelog

## alphavantagepf 0.9.27

### Code

- User defined functions can return a list of signatures, so one
  function can provide multiple commands.
- Options page has setting for user functions directory
  - [`av_load_shinydata()`](https://derekholmes0.github.io/alphavantagepf/reference/av_load_shinydata.md)
    now adds all user functions in a given directory, as long as they
    have signatures.
- Space for two `gt()` tables after dygraphs and plots added to main
  page.

### Shiny Interface

- Can save API keys for multiple data sources. Interface to manage these
  no longer line-item text boxes, but a text input area. See updated
  README and vignettes.

### Data Management

- Download/maintenance of Descriptive data using
  [`av_add_descriptives()`](https://derekholmes0.github.io/alphavantagepf/reference/av_add_descriptives.md)
- Download/maintenance of FRED economic and rate data using
  [`av_add_FRED()`](https://derekholmes0.github.io/alphavantagepf/reference/av_add_FRED.md)
- Option database maintenance using Arrow via function
  [`av_add_options()`](https://derekholmes0.github.io/alphavantagepf/reference/av_add_options.md)
  - Lazy loading of implied volatility data
  - SSVI Implied volatility surface calculations. See
    [vignette](file:///C:/Users/DFH/alphavantagepf/docs/articles/ShinyApp_3A_Options_Data.md)

### Internal Functions

- Implied Volatility functions: `GPIV`, `GPIVN`, `GPIVS`, `IVTS`, `OINV`
- Drawdowns graphing `GPDD` (Needs latest version of
  [FinanceGraphs](https://github.com/derekholmes0/FinanceGraphs) )
- Dividends changed to `DVD`, includes Dividend return
- Reload a function: `AV.RELOAD`
- Spreads: `GS`, `GSI`

### New Features: External Functions

New Functions added to separate [GitHub
repository](https://github.com/derekholmes0/avpfshinyFuncs).

- `RCOR` for rolling correlation analysis
- `GOTP`, `GOTI` for optimal trend fitting. See documentation for
  details
- `AV.ECO` for Economic Data links
- `ASV.LPNL` Live PnL given portfolio.

#### Bug Fixes

- [`av_get_pf()`](https://derekholmes0.github.io/alphavantagepf/reference/av_get_pf.md)
  now works when constants not initially set up.
- Reduced save state calls on data download
- Issue with corruption of state files when outputs are too large fixed.
- Multiple speed enhancements by reducing caching calls.

## alphavantagepf 0.9.1

### API interface

#### New features

- New pacing strategy: Use `[avpf_set_request_pace()]` to set a request
  pace (e.g. 75 requests/minute) to ensure data is returned as
  requested.
- New datemap to identify weekly options vs daily options.
- Add API signatures for REALTIME_BULK_BID_ASK_PRICES,
  REALTIME_OPTIONS_FMV, CONGRESS_TRADES, POLITICIAN_METADATA
- Placeholders for API function calls COMPANY_OVERVIEW,
  GOLD_SILVER_SPOT, GOLD_SILVER_HISTORY

#### Bug Fixes

- Option expiration now correct for 1/19/2029, and all other dates with
  short first weeks of the year.

### Shiny interface

- Options page (AVOPTS) has new fields:
  - Request pacing to consistently get data given any API pricing tier
  - Field for setting a directory with new functions.
- Collection of options data and summary of vol surface by date, see
  Data Management vignette
- New format for writing user options. See New Functionality vignette.

## alphavantagepf 0.9.0

CRAN release: 2026-09-02

### Major Changes

The Shiny interface has been completely redesigned (and recoded) to have
an extendable command line interface for all analytics. New functions
have been added for adding and managing data outside the app. Users can
also add their own analytics and interface with the GUI using several
“helper” functions. See vignettes for details.

### New Features in API interface

- [`av_get_pf()`](https://derekholmes0.github.io/alphavantagepf/reference/av_get_pf.md)
  returns a date column for melted data.
- [`av_runShiny()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.md)
  now returns a `ShinyAppHandle` object and does not block execution
- All helper functions (e.g. `av_extract_df`) now return an empty
  data.table if there is nothing to extract. Set
  `empty_dt_onerror=FALSE` to throw an error.
- [`av_extract_fx()`](https://derekholmes0.github.io/alphavantagepf/reference/av_extract_df.md)
  timestamps always returned in
  [`Sys.timezone()`](https://rdrr.io/r/base/timezones.html) time zone.
- Functions which return multiple types as strings (specifically
  `av_get_pf(.,"OVERVIEW")`) now properly produce type-separated tables.

### Bug fixes

- Fixed app crash if no earnings transcript available.
- Fixed graphing so that stepPlots are chosen appropriately, not always.
- `splitfirst` ignored for single name plots.
- `av_opt_helper_cols` better determines and communicates spot levels.

### Breaking changes

- `av_api_key()` has been renamed to
  [`avpf_api_key()`](https://derekholmes0.github.io/alphavantagepf/reference/avpf_api_key.md)
  which has an additional parameter `entitlement`. `av_api_key()` is
  also in the `alphavantager` package. Usage of that function is still
  compatible with this package, but an additional step to set
  entitlement status is necessary.

## alphavantagepf 0.8.1 (RELEASE)

CRAN release: 2026-06-24

- Fixed initial user directory creation problem.

## alphavantagepf 0.8.0

CRAN release: 2026-06-22

- Release to CRAN

## alphavantagepf 0.7.8

- CRAN Ready
- av_extract_df now only extracts non-empty data.frames.

## alphavantagepf 0.7.7

- Documentation, refactors, small fixes in DES and av_add_data
- Formatting changes, fix live feeds for user and Crypto Data
- Added support for user supplied data.

## alphavantagepf 0.7.5

- Fixed cryptocurrency download conventions
- Enhanced Shiny data capture to external data and crypto.

## alphavantagepf 0.7.4

- Added timing delay to av_get_pf for multiple small requests.

## alphavantagepf 0.7.3

- Added support for INDEX_DATA and FX
- Refactored AV capture
- Redesigned NEWS page
- Eliminated hash package dependencies

## alphavantagepf 0.7.2

- Fixed parameter mapping for NEWS_SENTIMENT given ticker
- Added av_runShiny()
- Added av_extract_divs_or_splits()

## alphavantagepf 0.7.0

- Updated function maps, including INDEX
- Added new options to av_grep_opts
- Fixed Juneteenth option expiration calculation

## alphavantagepf 0.6.1

- Start of Shiny interface

## alphavantagepf 0.4.0

- Make sure empty columns are returned as reals
- Use default user-agent

## alphavantagepf 0.3.2

CRAN release: 2026-01-22

- CRAN feedback addressed

## alphavantagepf 0.3.1

- Filters NULL inputs from url creation.

## alphavantagepf 0.3.0

- Documentation changes

## alphavantagepf 0.2.1

- Initial CRAN submission.
