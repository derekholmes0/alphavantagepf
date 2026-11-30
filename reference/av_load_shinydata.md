# Load av_runShiny() internal data.

Loads internal data (prices, earnings, etc.

## Usage

``` r
av_load_shinydata(item = NULL, addfuncs = TRUE)
```

## Arguments

- item:

  Any data name as seen by running
  [`dump_state()`](https://derekholmes0.github.io/alphavantagepf/reference/av_state_interface.md).
  **If blank, loads entire database**

- addfuncs:

  (default TRUE) Readd and re-source any user defined functions

## Value

Data item specified by `item` or a nothing (but a message) if left blank

## Details

Load ShinyApp data from Cache

## See also

[`av_runShiny()`](https://derekholmes0.github.io/alphavantagepf/reference/av_runShiny.md)
