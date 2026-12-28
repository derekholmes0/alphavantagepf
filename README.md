
<!-- README.md is generated from README.Rmd. Please edit that file -->

# [alphavantagepf](https://derekholmes0.github.io/alphavantagepf/index.html): A Financial Data Platform

<!-- badges: start -->

<!-- badges: end -->

This package contains a comprehensive R and Shiny interface for using,
visualizing, and analyzing financial data based on the [Alpha Vantage
API](https://www.alphavantage.co/).\
There are two major parts. First, a functional interface and several
associated helper functions extracts data directly from API calls, and
can be used as a stand-alone source to build a finance data stores.\
Those calls are integrated into a Shiny (and functional) interface which
seamlessly downloads and manages data across multiple asset classes,
including Equities, FX, indices, options or any other user-specified
data. Second, a Shiny app (modeled after modern professional tools) with
a simple one-line interface can be used to display, visualize and
analyze downloaded data. Both user data and user analytics can be added
easily.

## Installation and First Steps

You can install the development version of alphavantagepf from Github,
or the production version from CRAN using either of the following. I’m
continually improving the shiny app, so if you are a frequent user, you
may want to install the development version.

    #pak::pak("derekholmes0/alphavantagepf")
    install.packages("alphavantagepf")

Load the package.

``` r
library(alphavantagepf)
```

Set your API key obtained from [Alpha
Vantage](https://www.alphavantage.co/). If you have paid access, include
an additional argument with your entitlement status, which is one of two
strings “delayed” or “realtime”. “delayed” may be needed for some
historical quotes. You may also want to set a request pace consistent
with your data plan, using
[avpf_set_request_pace()](https://derekholmes0.github.io/alphavantagepf/reference/avpf_set_request_pace.html)

``` r
avpf_api_key("YOUR_API_KEY","delayed")
print(avpf_api_key())
#> [1] "YOUR_API_KEY" "delayed"
avpf_set_request_pace(60)
#> [32mRestored state (all) from c:/t/avsh set_request_pace[0m
#> [31mSetting Max requests per minute to 60 and saving to constants[0m
#> [32mSave State (the) or ( const) from 'avpf_set_request_pace' at 28-11:52:S[0m
#> NULL
```

If you want to use the Shiny interface, you can launch it using the
command
[av_runShiny()](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.html),
which will fill in the API keys if they have been set, or direct you to
set them if not.

## Functional Interfaces

Once the API key has been set, use the function
[av_get_pf()](https://derekholmes0.github.io/alphavantagepf/reference/av_get_pf.html)
which requires at minimum two arguments, a `symbol` (put first to
facilitate usage in pipes) and an Alphavantage “function” `av_fun`.\
The `symbol` parameter is required, but can be a simple empty string for
functions that don’t require a symbol, e.g. `TOP_GAINERS_LOSERS`, or a
list of symbols for bulk data, e.g. `REALTIME_BULK_QUOTES`. Data is
turned as a `data.table()`, with a `symbol` column if relevant. (Data
can be cast into other forms, e.g. `tibble`s or `xts` from there.)

Parameters for each call follow exactly the conventions as on the API
web`av_funhelp()`.

``` r
av_funhelp("TIME_SERIES_INTRADAY")
av_get_pf("IBM","TIME_SERIES_INTRADAY") |> head()

   symbol           timestamp  open  high   low close volume
   <char>              <POSc> <num> <num> <num> <num>  <int>
1:    IBM 2026-01-02 11:00:00   292   293   291   292 141979
2:    IBM 2026-01-02 11:15:00   293   293   292   292 117760
```

Additional parameters can be passed both to the API itself
(e.g. parameters for technical indicators, or download windows) and to
the `av_get_pf()` function (e.g. verbosity, delays in calls, etc.) See
vignette for details.

### Extracting data from API calls.

Calls to the API frequently return complex data structures, such as
embedded data.frames (for earnings, lists, etc.). Data may be in a
format that may not be as useful (e.g. FX) or quite large
(e.g. Options). Several helper functions are available to get to the
actual data desired. A partial list is

| Function | Description |
|:--:|:---|
| [av_extract_df()](https://derekholmes0.github.io/alphavantagepf/reference/av_extract_df.html) | Extract an embedded `data.table()` |
| [av_extract_fx()](https://derekholmes0.github.io/alphavantagepf/reference/av_extract_df.html) | Extract FX quotes |
| [av_extract_av_extract_divs_or_splits()](https://derekholmes0.github.io/alphavantagepf/reference/av_extract_df.html) | Extract Dividends or Splits |
| [av_grep_opts()](https://derekholmes0.github.io/alphavantagepf/reference/av_grep_opts.html) | Filter an option list |

For example, market movers can be extracted in the following way:

``` r
av_get_pf("","TOP_GAINERS_LOSERS") |> av_extract_df("top_losers")

    <char>   <num>         <num>            <char>     <num>             <char>
 1:    OCG  0.0378       -0.0654         -63.3721% 216078762 TOP_GAINERS_LOSERS
 2:   ZBIO 16.6100      -17.8900         -51.8551%   8034469 TOP_GAINERS_LOSERS
```

or currency quotes using

``` r
av_get_pf("USD/BRL","CURRENCY_EXCHANGE_RATE") |> av_extract_fx()

Key: <symbol>
    symbol   Ask   Bid      QuoteTimestamp   Mid
    <char> <num> <num>              <POSc> <num>
1: USD/BRL  5.37  5.37 2026-01-06 15:47:46  5.37
```

## A powerful interactive interface using Shiny

An interactive Shiny interface is included in the package to manage,
analyze and visualize data. Some key features of the interface are:

- **The app abstracts out the asset-specific bias of the Alphavantage
  data.** You can analyze a stock, a crypto, and an FX pair all in one
  line. All price data is collected, cached, and maintained in one data
  set, which can easily be accessed outside of the app.
- **The app utlizes a single command line to do everything.** For
  example, to plot total returns for four asset classes, just type
  `NDX;IBM;BTC/USD;USD/BRL GPI`. If the data isn’t there, the app gets
  it from [Alpha Vantage API](https://www.alphavantage.co/) and saves
  it. If realtime quotes are necessary (and you have the right
  permissionings), the app gets them automatically. See
  [Usage](https://derekholmes0.github.io/alphavantagepf/articles/ShinyApp_1_setup_and_usage.html)
  for further details.
- **Typing and mousing are minimized.** by using a command lines sets of
  assets which can be saved and recalled at any time, or added as a
  `data.frame()` externally.
- **The app is expandable.** User time series data can be added using
  one function, which is then accessible just like any other data. Users
  can code and add their own analytics, as long as the function returns
  a list of tables ([gt](https://gt.rstudio.com/reference/index.html)
  objects), [dygraphs](https://rstudio.github.io/dygraphs/), or
  [ggplots](https://ggplot2.tidyverse.org/reference/index.html). Details
  are in [New Functionality
  Vignette](https://derekholmes0.github.io/alphavantagepf/articles/ShinyApp_4_New_Functionality.html).

To launch the app, run
[av_runShiny()](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.html),
and start with the first step of setting your API key. (See [Setup
Vignette](https://derekholmes0.github.io/alphavantagepf/articles/ShinyApp_1_setup_and_usage.html)
for other items you can set) Once the API key is set, it’s easy to start
building a data set and analyzing it in real time.

### Initial setup

The first time
[av_runShiny()](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.html)
is run, a temporary data directory is created and a local copy of
applications defaults (and other data) is created. The app will start in
the
<span style="border: 1px solid #000000; padding: 2px 6px;">AVOPTS</span>
tab, where you can set up and maintain all aspects of the app behavior.

**At a minimum**, fill in your API key and permissionings status, unless
already saved with `avpf_api_key()`. By default, all of the data
downloaded and used by the app is kept in a default caching directory. I
would highly recommend creating a more friendly location for data to be
saved, which in the example below is set to a temp directory
`c:/t/avsh`. To change any of the options, set them as needed and hit
the <span style="background-color: #003366; color: #FFFFFF;">Set
Opts</span> button. A table showing those selections (along with all
other saved internal data) will be shown, with changed options
highlighted.

A full description of the options available is given in the options
vignette [Options
Vignette](https://derekholmes0.github.io/alphavantagepf/articles/ShinyApp_2_Graphs_and_Options.html)

<figure>
<img src="man/figures/InitialSetup.jpg" alt="Initial Setup" />
<figcaption aria-hidden="true">Initial Setup</figcaption>
</figure>

Now you have the ability to get data form AlphaVantage and can get
started with analyses.

### Finding and running commands

The app seeks to minimize the amount of typing or mousework to get
analyses done by using short commands, with options, that operate on
sets of symbols. Critical options are set outside the command line, but
overrides after the commands are possible. Commands have one of three
forms:

- **Single name commands** do not need any particular set of assets, and
  all start with the prefix `AV.`. The first command you should run is
  `AV.H` to show what commands are available[^1]. Single name commands
  are used mostly to query the internal state of the app or to remember
  and recall previous commands.

- **Commands on a list of assets** are applied to a semi-colon delimited
  set of assets, and are of the form
  `Symbol_1;Symbol_2;...;Symbol_n [Command] [Options]` As an example,
  `SPY;DIA;QQQ GPI` will produce a time series graph of total return
  indices for the three market ETFs listed.

- **Commands on saved asset groups.** Groups of assets can be saved as
  new identifiers by adding a new name of an asset group in the Asset
  Groups dropdown, and then selecing `Save` in the box to the right of
  that dropdown. Whatever is in the command line will be saved as that
  new name, which can then be used in place of the list along with any
  other command. For example, if the asset set `SPY;DIA;QQQ` is saved as
  `my_indices`, then running on the command line `my_indices GPI` will
  produce the exact same graph as above.

If an asset or commmand is invalid, the app will tell you, otherwise it
will download (and save) what it needs using
[av_get_pf()](https://derekholmes0.github.io/alphavantagepf/reference/av_get_pf.html),
save the data and and run the analysis. The app will redownload what it
may need to ensure that the most recent value (price) is shown.

For example, to get a simple total return graph of a set of ETFs, just
enter `QQQ;SPY;DIA;EEM GPI` in the yellow line, and get a dygraph
(created with
[fgts_dygraph()](https://derekholmes0.github.io/FinanceGraphs/reference/fgts_dygraph.html)):

<figure>
<img src="man/figures/av_indexgraph1.jpg" alt="Indices" />
<figcaption aria-hidden="true">Indices</figcaption>
</figure>

A brief outline of *some* of the functions available is shown in the
table below. All functions can be seen by running `AV.H` in the command
line.

| Category | Example(s) | Functionality |
|:--:|:--:|:---|
| Time Series | `QQQ;DIA GPI`,`SPY GPI2` | Asset prices or rebased indices, possibly in the middle of the time series |
|  | `QQQ GV` | Rolling volatilities |
| Scatter | `QQQ SCATI` | Scatter plot of assets against counterasset |
| Relative Value | `QQQ RV` | Active return indices and statistics against counterasset |
| Financials | `IBM EA` | Dividends, earnings/transcripts, Descriptions |
| Historical Financials | `IBM GEP` | Time series of (e.g.) Earnings Yield |
| News | `IBM;MU CN` | Table of news stories, with links |
| Ticker Search | `mining S` | Search on symbol or name |
| Options | `QQQ OS` | Table of options, implied Vols, etc |
| Miscellaneous | `av.mov`,`av.inv`,`av.h` | Market movers, data inventory, help |

Note that

- Some commands compare the assets in the main line with a
  *counterasset* specified in a different box.\
- Commands that end in `2` put their graphs (etc) below any main graph.
  This allows two independent time series to be visualized.
- Neither commands nor symbols are case sensitive.

As an example, suppose we wish to find simple excess returns (over
`SPY`) and betas for two asset classes proxied by `HYG` and `EEM`. Just
type in `HYG;EEM RV` to get:

<figure>
<img src="man/figures/eemhygrv.jpg" alt="ETF RV" />
<figcaption aria-hidden="true">ETF RV</figcaption>
</figure>

This app seeks to facilitate quick ad-hoc analyses by minimizing typing
and providing command persistence.

- **Asset Lists** are groups of assets saved or recalled by name. To do
  so, type in your list name in the box to the right of the yellow asset
  line, and click
  <span style="background-color: #003366; color: #FFFFFF;">save</span>.
  The asset list will be replaced by the new name, and **each list name
  can subsequently be used in lieu of the individual assets** for any of
  the analyses. Internally, the list is expanded to the full set. If you
  would like to expand the list on the command line, just hit the
  <span style="background-color: #003366; color: #FFFFFF;">expand</span>
  option in the options box.\
- **Command persistence** is availble using the `AV.HIST` commands and
  `AV.R <n>` commands, which list the last several commands used and
  recalls them by number.

### Data management and adding new commands

Price, dividend and earnings data are all stored internally in
`data.table()` format[^2], with columns coming directly from relevant
the relevant
[av_get_pf()](https://derekholmes0.github.io/alphavantagepf/reference/av_get_pf.html)
calls. One of the key contributions of this package is to standardize
different [Alpha Vantage API](https://www.alphavantage.co/) output forms
into one common format. That effort requires knowing what asset class
each ticker belongs to, since there are different API calls for each.
Asset classes are determined by comparing them with pre-downloaded[^3]
symbol lists, or asssumed to be currencies if they are of the standard
`[[:alpha:]]*3/[[:alpha:]]*3` format.\
[Options
data](https://derekholmes0.github.io/alphavantagepf/articles/ShinyApp_3A_Options_Data.html)
can also be stored and summarized into fair value implied volatilities.

#### Adding data

Those files can be read (*and written to*) outside the shiny app, so the
data can be used for other analyses (e.g. RMarkdown runs) or added to
externally as user data or indices. Time series data (kept in a file
called `avpf_px.fst`) can be added using the
[av_add_px()](https://derekholmes0.github.io/alphavantagepf/reference/av_add_px.html)
function. Historical earnings (kept in `avpf_earn.fst`) or forecasts
(kept in `avpf_earnest.fst`) are managed separately using
[av_add_earn()](https://derekholmes0.github.io/alphavantagepf/reference/av_add_earn.html).
Those functions can be called independently without user data to source
the data from Alphavantage. These are especially useful if you require
more complete (or larger) datasets than can be downloaded for one-off
analyses.

This package has several functions which can help users to download and
maintain large sets of financial data. Details are in [Data Management
Vignette](https://derekholmes0.github.io/alphavantagepf/articles/ShinyApp_3_Data_Management.html)
and [Options Management
Vignette](https://derekholmes0.github.io/alphavantagepf/articles/ShinyApp_3A_Options_Data.html).
Current functions available include

| R Function | Description |
|:--:|:---|
| [av_add_px()](https://derekholmes0.github.io/alphavantagepf/reference/av_add_px.html) | Maintain price or time series data |
| [av_add_earn()](https://derekholmes0.github.io/alphavantagepf/reference/av_add_earn.html) | Maintain historical and forecast earnings data |
| [av_add_descriptives()](https://derekholmes0.github.io/alphavantagepf/reference/av_add_descriptives.html) | Maintain descriptive data |
| [av_add_FRED()](https://derekholmes0.github.io/alphavantagepf/reference/av_add_FRED.html) | Add data from Federal Reserves FRED service |
| [av_add_options()](https://derekholmes0.github.io/alphavantagepf/reference/av_add_options.html) | Maintain options data and calculate IV surfaces |

As an example of using the first function, suppose we wish to plot two
fixed income ETFs against Fed Funds. We can use e.g. `quantmod` to
download and add Fed Funds data. All we need to do is ensure that we
have the symbol, a `Date`-classed field and a `close` field. To add the
data directly, use the following:

``` r
suppressMessages(require(quantmod))
ffdta <- as.data.table(quantmod::getSymbols("FEDFUNDS",src="FRED",auto.assign=FALSE))
ffdta <- ffdta[,.(DT_ENTRY=index,close=FEDFUNDS,symbol="FEDFUNDS")]
av_add_px(ffdta)
```

Another way would be to call `av_add_FRED()` as a ticker called `SOFRON`
would be to call

``` r
av_add_FRED("SOFR",symbol="SOFRON")
```

![Combining two data sources](man/figures/FIwFEDFUNDS.jpg) \#### Getting
data and interacting with the app from the console

In addition to reading the price files directly, data can be captured
for use in other apps or ad-hoc analyses in in two ways:

- **Copy to cliboard:** Any data that goes into a graph or table is
  automatically copied to the clipboard if the **data2clipboard** option
  is set.

- **Function call capture:** Each individual call to `av_get_pf()` can
  be cached to the `AV dump Directory` which *optionally* can be set
  also in
  <span style="border: 1px solid #000000; padding: 2px 6px;">AVOPTS</span>.
  Data is saved in a named (by Alphavantage function) list of
  data.tables, and can be keyed (and upserted) or appended to a saved
  `.Rd` file. See [Data Management
  Vignette](https://derekholmes0.github.io/alphavantagepf/articles/ShinyApp_3_Data_Management.html)

Running the Shiny app will load all of the data the app has collected up
until the invocation of `av_runShiny()`. However, you may want to load
the collected data without actually running the app. To do, run
[av_load_shinydata()](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny_userdata.html).
A list of data collected can be retrieved using
[dump_state()](https://derekholmes0.github.io/alphavantagepf/reference/av_state_interface.html).

#### Adding new Functionality

New commands can be added by writing yur own functions and “registering”
them with the app. New functions have two arguments: (1) a string with
the command and any subsequent options, and (2) A list of all current
(de-reactive’d) values of the input fields. They must return a (possibly
named) list of `gt()` tables, `dygraphs()`, or `ggplots()` to be
displayed when the command is run. See [New Functionality
Vignette](https://derekholmes0.github.io/alphavantagepf/articles/ShinyApp_4_New_Functionality.html)

[^1]: Note that more explanatory notes are given in the details tab.

[^2]: Larger data sets (e.g. price data) is stored in a
    [fst](https://www.fstpackage.org/) file. Smaller data is kept in
    standard `.Rd` files. A database interface is planned at some point.

[^3]: Lists of equities, ETFs and available indices (see `av.tickers`)
    are downloaded each time the `av_runShiny()` is run.
    Cryptocurrencies tickers are hard-coded into the package.
