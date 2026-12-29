# ==========================================================================================================
# DATA FROM ALPHAVANTAGE
# ==========================================================================================================

#'
#' @name av_add_px
#' @title Add or download Price or Time Series Data
#' @description Adds price data to [av_runShiny()] internal data.
#' @param indta (default: NULL) A data.frame with the following minimal columns: `c(symbol,timestamp,close)`.
#' Other variables added could be `c(adjusted_close,open,high,low,volume,dividend_amount,split_coefficient)`
#' If `adjusted_close` is not in the dataset, it will be set to `close`
#' @param assettypes (default NULL)  An optional data.frame containing descriptive data for the assets given in `indta`.
#' If not specified, a call to `av_get_pf(.,"SYMBOL_SEARCH")` is necessary to determine the asset type
#' (one of `c("Equity","ETF","FX","Index","Crypto")`) for subsequent calls to [av_get_pf()].  If specified, must contain
#' the following columns
#'
#' |Column Name|Required|Description|
#' |:---------:|:-:|:----------------------|
#' |`symbol`|Y|Identifier to be used in all analytics, e.g. an Equity Ticker|
#' |`name`|Y|A descriptive name for the series|
#' |`type`||Type of time series, defaults to `"user"`|
#' |`currency`||Currency of denomination, defaults to `USD`|
#' |`src`||Source for the data, if needed|
#' |`ext_ticker`||Alternative identifier to be used for downloading|
#'
#' @param equitylist (default NULL) If specified, function will get equity prices from `av_get_pf`.  `indta` can be
#' null or is otherwise ignored.
#' @param dtstr (default `"-30y::"`). Date range to download if applicable.
#' @returns Nothing
#' @seealso [av_runShiny()]
#' @details Entire set of columns from [av_get_pf()] can be added. First date column renamed to `timestamp` internally.
#' @examples
#' \dontrun{
#' # To add known symbols outside the app
#' av_load_shinydata()  # Make sure most recent data is loaded
#' av_add_px(equitylist=c("IBM","GS","JPM"))
#'
#' # To add ad-hoc data from Alphavantage (e.g. Natgas spot at Henry Hub)
#' # Note that "symbol" in indta must match same in assettypes
#' asset_df <- data.frame(symbol=c("GAS_HH"),type=c("user"),currency=c("USD"), name=c("GAS_HH"))
#' ng_data <- av_get_pf("","NATURAL_GAS")[,.(symbol="GAS_HH",timestamp,close=value)]
#' av_add_px(ng_data, assettypes=asset_df)
#'
#' # To data from other sources
#' suppressMessages(require(quantmod))
#' ffdta <- as.data.table(quantmod::getSymbols("FEDFUNDS",src="FRED",auto.assign=FALSE))
#' ffdta <- ffdta[,.(DT_ENTRY=index,close=FEDFUNDS,adjusted_close=FEDFUNDS,symbol="FEDFUNDS")]
#' av_add_px(ffdta)
#' }
#' @importFrom fst read_fst write_fst
#' @importFrom lubridate is.instant
#' @import data.table
#' @importFrom stats setNames
#' @export
av_add_px <- function(indta=NULL,assettypes=NULL,equitylist=NULL,dtstr="-30y::") {
  src=ext_ticker=list_ts=NULL
  av_load_shinydata(addfuncs=FALSE)
  if(!is.null(assettypes)) {
    assettypes <- as.data.table(assettypes)[,symbol:=toupper(symbol)]
    if( message_if_red(length(setdiff(s("symbol;name"),colnames(assettypes)))>0,
                   "av_add_px: Asettypes needs minimial set of columns") ) return()
    assettypes_defaults <- data.table(type="user",currency="USD",ext_ticker=NA_character_,src="user")
    assettypes <- coalesce_DT_byentry(assettypes,assettypes_defaults)
  }
  if(!is.null(indta)) {
    indta <- as.data.table(indta)
    firstdate <- find_col_bytype(indta,lubridate::is.instant)
    if (is.null(firstdate)) stop("av_add_data: Need a timestamp column")
    indta <- data.table(indta)[,symbol:=toupper(symbol)][]
    setnames(indta,firstdate,"timestamp")
    check_min_colset(indta,s("symbol;timestamp;close"))
    if(!"adjusted_close" %in% names(indta)) {
      indta <- indta[,adjusted_close:=close][]
    }
    symbolset <- unique(indta$symbol)
    dtstr <- paste0(min(indta$timestamp),"::")
    # manage_px now updates inventory and should save... not sure why not
    manage_px(symbolset,dtstr,substitute_data=indta,substitute_symset=assettypes)
  }
  else if (is.vector(s(equitylist))) {
    symbolset <- lapply(s(equitylist),\(x) manage_px(x,dtstr))
    symbolset <- s(equitylist)
  }
  else {
    message_if_red(verbosity("all|px|imp"),"av_add_px: without any data or an equitylist, have nothing to do")
    return()
  }
  # need (symbol=TICKER,type="user",currency="USD",name=TICKER)
  newinv <- get_inv(symbolset,override_symset=assettypes)[]
  the_av$pxinv <- DTUpsert(the_av$pxinv, newinv, c("symbol"),fill=TRUE)
  the_av$tickerlist <- DTUpsert(the_av$tickerlist,
                                assettypes[type=="user",][,.(symbol,name,type,currency,src,ext_ticker,list_ts)],
                                c("symbol","src","currency"), fill=TRUE)
  save_avs_state("the,nonpx",msg="av_add_px",ts_update=FALSE)
}

#' Add Earnings Data
#'
#' @name av_add_earn
#' @title Add or download Earnings Data
#' @description Adds earnings data to [av_runShiny()] internal data, either by download or with user data
#' @param substitute_earn A (default NULL)  data.frame with past earnings
#' @param substitute_earnest  (default NULL)  A data.frame with  earnings estimates
#' @param equitylist (default NULL)  A list with tickers for which to retrieve earnings (from AlphaVantage)
#' @param delay (default 0)  A numeric value specifying delay between Alphavantage calls (in seconds)
#' @returns Data.table with summary of downloaded or added earnings
#' @seealso [av_runShiny()]
#' @details Entire set of columns from [av_get_pf()] can be added. First date column renamed to `timestamp`.
#' If just assetypes is given, the function downloads earnings as needed (respecting maximum age parameters defined
#' in the app's `AVOPTS` tab.)
#' **Note that price data must always be added first**
#' @examples
#' \dontrun{
#' # To add earnings for a set of tickers
#' av_load_shinydata()  # Make sure most recent data is loaded
#' av_add_earn(equitylist=data.table(symbol=c("IBM","GS")))
#' }
#' @export
av_add_earn <- function(substitute_earn=NULL,substitute_earnest=NULL,equitylist=NULL,delay=0) {
  # Age taken care of by manage_earn
  av_load_shinydata(addfuncs=FALSE)
  symset <- list()
  if(!is.null(substitute_earn) && length(symset)<=0) { symset <- unique(substitute_earn$symbol) }
  if(!is.null(substitute_earnest) && length(symset)<=0) { symset <- unique(substitute_earnest$symbol) }
  if(!is.null(equitylist) && length(symset)<=0) { symset <- unique(s(equitylist)) }
  if(length(symset)<=0) {
    message_if_red(verbosity("all|imp|px"),"av_add_earn cannot find any symbols")
    return(NULL)()
  }
  rtnpx <- the_av$pxinv[data.table(symbol=symset),on=.(symbol)][,.(symbol,type)][type=="Equity",]
  rtniv <- manage_earn(rtnpx,substitute_earn=substitute_earn,substitute_earnest=substitute_earnest)
  the_av$pxinv <- DTUpsert(the_av$pxinv, get_inv(symset), c("symbol"),fill=TRUE)
  save_avs_state("px",msg="av_add_earn",ts_update=FALSE)
  return(rtniv)
}

#' Add Descriptive Data
#'
#' @name av_add_descriptives
#' @title Add or download Descriptive Data
#' @description Adds descriptive data to [av_runShiny()] internal data by download
#' @param equitylist (default NULL)  A list with tickers for which to retrieve earnings (from AlphaVantage)
#' If NULL, downloads data for all tickers in Price history
#' If "all_in_listings", downloads data for all listings.  **Note this will take a very long time. COnsider breaking it up**
#' If "all_prev" redownloads all data wwith valid dexcriptive information previously downloaded
#' if "burst", downloads listings for which Alphavantage thought there was a burst pattern.
#' If a list, only those in list will be updated
#' @param maxage (default: 0) Maxmium number of days since last downloaded to skip reloading
#' @param flush_freq (default: 500) Number of consecutive calls between disk saves
#' @param n_holdings (default: 15) Number of top holdings (by weight) for ETFs to save
#' @returns Summary of what was added
#' @seealso [av_runShiny()]
#'
#' @examples
#' \dontrun{
#' # To add earnings for a set of tickers
#' av_add_descriptives(c("SPY","QQQ"))
#' }
#'
#' @importFrom stats na.omit
#' @export
av_add_descriptives <- function(equitylist=NULL, maxage=0, n_holdings=15,  flush_freq=500) {
  # Notes to add new fst: 1) Add desc to avsd$defaults[var=="fn_list"], 2) av_reset_defaults("des")
  assetType=status=ts=maxts=tat=description=NULL
  avpf_set_request_pace(50)
  av_load_shinydata(addfuncs=FALSE)
  s_eql <- as.vector(na.omit(s(equitylist)))
  list_to_get <- the_av$listings[data.table(assetType=s("ETF;Stock")), on=.(assetType)][status=="Active",]
  if(is.null(equitylist)) {
    list_to_get <- list_to_get[the_av$pxinv[,.(symbol)], on=.(symbol)][!is.na(assetType),]  }
  else if(s_eql[1]=="burst") {
    list_to_get <- list_to_get[the_av$des[grepl("Burst pattern",value_str),.(symbol)], on=.(symbol)]
    message_if_red(TRUE,"Retrying ",nrow(list_to_get), " symbols that may have been rejected by Alphavantage")
  }
  else if(s_eql[1]=="all_prev") {
    tmpdt <- data.table(symbol=unique(the_av$des[!value_str=="Nothing Returned",]$symbol))
    list_to_get <- list_to_get[tmpdt,on=.(symbol)]
  }
  else if(s_eql[1]=="all_in_listings") {
    message_if_red(TRUE,"Requesting ALL listings... Go watch Dr Zhivago....")
  }
  else if(is.vector(s_eql)) {
    list_to_get <- list_to_get[data.table(symbol=s_eql), on=.(symbol)]   }
  else {
    message_if_red(TRUE,"Warnings all of ",nrow(list_to_get)," will be attempted")
    }

  if( "des" %in% names(the_av) && nrow(the_av$des)>0 ) {
    des_inv <- the_av$des[,.(maxts=max(ts)), by=.(symbol)]
    list_to_get <- des_inv[list_to_get,on=.(symbol)][is.na(maxts) | maxts<=(Sys.Date()-maxage)]
  }
  pb <- progress::progress_bar$new(format = paste0("AVDesc [:bar] :percent [:elapsed]"), total = ,nrow(list_to_get), clear = FALSE, width= 60)
  desc_list <- list()
  save_n <- min(flush_freq,nrow(list_to_get))
  save_set <-  (seq(1,nrow(list_to_get)) %% save_n)==(nrow(list_to_get) %% save_n)
  #cAssign("list_to_get;save_set")
  for( ii in seq(1,nrow(list_to_get)) ) {  # Loop form for future expansion
    tsym <- list_to_get[ii,]$symbol
    tassettype <- list_to_get[ii,]$assetType
    tfunc <- data.table(tat=c("Stock","ETF"), tfunc=c("OVERVIEW","ETF_PROFILE"))[tat==tassettype,]$tfunc
    t_des <- av_get_pf(tsym,tfunc,verbose="suppress")
    if( !is.data.table(t_des) || nrow(t_des)<=0 ) {
      message_if(verbosity("all|px"), "DESC(",tsym, " , ",tassettype,") request ",ii,"/",nrow(list_to_get)," returns no data, skipping")
      desc_list[[tsym]]<-data.table(symbol=tsym,variable="av_response",value_str="Nothing Returned",ts=Sys.Date())
    }
    else {
      if( tassettype=="Stock" ) {
        desc_list[[tsym]] <- t_des[, ts:=Sys.Date()][]
        }
      if( tassettype=="ETF" ) {
        t_des1 <- t_des[!(ltype=="list"),.(symbol,field=variable,value_str,value_num)]
        if(nrow( t_des2 <- av_extract_df(t_des,"holdings") )>0) {  t_des2 <- t_des2[,.SD[order(-weight)][1:n_holdings,]][,.(symbol,field=paste0("holdings_",.I), value_str=description,value_num=weight)] }
        if(nrow( t_des3 <- av_extract_df(t_des,"sectors") )>0) {  t_des3 <- t_des3[,.SD[order(-weight)]][,.(symbol,field=paste0("sector_",.I), value_str=sector,value_num=weight)] }
        desc_list[[tsym]] <- rbindlist(list(t_des1,t_des2,t_des3))[, ts:=Sys.Date()][]
        }
    }
    pb$tick()
    if( save_set[ii] ) {
      descdt <- rbindlist(unname(desc_list),fill=TRUE, use.names=TRUE) |> setnames("field","variable",skip_absent=TRUE)
      descdt <- descdt[!is.na(symbol)]
      if(nrow(descdt)>0) {
        setkeyv(descdt,c("symbol","variable"))
        the_av$des <- DTUpsert(the_av$des %||% data.table(), descdt, key(descdt),fill=TRUE)
        save_avs_state("fst",alt_fst_set="des", msg=paste0("Descriptions saved at item ",ii))
      }
      else {
        message_if_green(verbosity("all|px"),"No updates to Descriptions, use av_add_descriptives(maxage=-1) to refresh all")
      }
      desc_list<-list()
    }
  }
  avpf_set_request_pace(the_av$max_requests_per_min)
  return(list_to_get)
}

# ==========================================================================================================
# USER DATA
# ==========================================================================================================

#' Load ShinyApp data from Cache
#'
#' @name av_load_shinydata
#' @title Load av_runShiny() internal data.
#' @description Loads internal data (prices, earnings, etc.
#' @param item Any data name as seen by running [dump_state()].  **If blank, loads entire database**
#' @param addfuncs (default TRUE) Readd and re-source any user defined functions
#' @returns Data item specified by `item` or a nothing (but a message) if left blank
#' @seealso [av_runShiny()]
#' @export
av_load_shinydata <- function(item=NULL,addfuncs=TRUE) {
  var=NULL
  if(is.null(item)) {
    restore_avs_state("all")
    the_av$outcopy<-list()
    options(av_api_key = dump_userkeys("av_key"))
    options(av_api_entitlement = dump_userkeys("av_entitlement"))
    update_tickerlists( is.null(the_av$tickerlist) || nrow(the_av$tickerlist)<=0 ||
                          max(the_av$tickerlist$list_ts,na.rm=TRUE)<=(Sys.Date()-4) )
    message_if(verbosity("all|state"),"Loading avShiny Internal data.  Use dump_state() to see what's available")
    if(addfuncs==TRUE) {
      oo <- av_runShiny_addFunctions(the_av$userfuncdir)
    }
  }
  else {
    if(!(item %in% names(the_av))) {
      if ( item %in% s(avsd$defaults[var=="fn_list_lazy",]$value_str) ) {
        restore_avs_state("lazy",lazyloadnames=item)
      }
      else {
        message_if_red(verbosity("all|px|imp"),"av_load_shinydata: ",item," not in memory")
        return()
      }
    }
    return(get(item,envir=the_av))
  }
}

#' Add Asset Groups
#'
#' @name av_add_assetgroups
#' @title Add asset lists
#' @description Adds asset lists to [av_runShiny()] internal data.
#' @param indta A data.frame with a minimum of two columns `c("listnm","ticker")` with one or more lines for each `"listnm"` and possibly a column `weight` for weightings
#' @returns Nothing
#' @seealso [av_runShiny()]
#' @details Lists are specified in normalized form.  Duplicate list names with those currently in use are replaced.
#' @examples
#' \dontrun{
#' newtickers <- c("QQQ","QQQE","NDX")
#' av_add_assetgroups(data.table(listnm=rep("nasdaq",length(newtickers)),ticker=newtickers))
#' # To remove an asset list, just use an empty string for the ticker
#' av_add_assetgroups(data.table(listnm=c("new"),ticker=c("")))
#' }
#' @export
av_add_assetgroups <- function(indta) {
  av_load_shinydata(addfuncs=FALSE)
  indta <- as.data.table(indta)
  check_min_colset(indta,s("listnm;ticker"))
  if(!("weight" %in% colnames(indta))) { indta[, weight:=1/.N, by=.(listnm)]  }
  restore_avs_state("constants")
  the_av$assetgroups <- DTUpsert(the_av$assetgroups,indta,c("listnm"))
  the_av$assetgroups <- the_av$assetgroups[nchar(ticker)>0,]
  save_avs_state("the,nonpx",msg="add_assetgroups")
}

#' Add FRED DATA
#'
#' @name av_add_FRED
#' @title Add data directly from FRED
#' @description Adds FRED tickers to [av_runShiny()] internal data.
#' @param fredsymbol A string or list of strings with FRED symbols.  If null or blank, updates all previously downloaded FRED series
#' @param symbol An optional string or list of strings (matching the length of `fredsymbol` with symbol names to be used in AV data.  Symbols used default to FRED symbols.
#' @param delay (default: 0) delay between each call to FRED
#' @returns Nothing
#' @seealso [av_runShiny()]
#' @details Requires the user key `FRED_key `to be set in <span style="border: 1px solid #000000; padding: 2px 6px;">AVOPTS</span> page
#' @examples
#' \dontrun{
#' av_add_FRED("SOFR", symbol=c("SOFRON"))
#' }
#' @importFrom curl curl_fetch_memory
#' @importFrom jsonlite fromJSON
#' @export
av_add_FRED <- function(fredsymbol=NULL, symbol=NULL, delay=0) {
  src=realtime_end=NULL
  fredkey <- dump_userkeys("FRED_key")
  if(is.null(fredsymbol)) {
    ext_symlist <- the_av$tickerlist[src=="fred",]$ext_ticker
    int_symlist <- the_av$tickerlist[src=="fred",]$symbol
    message_if_green(TRUE,"av_add_FRED updating ",length(ext_symlist)," previously downloaded tickers ")
  }
  else {
    ext_symlist <- s(fredsymbol)
    int_symlist <- s(symbol) %||% ext_symlist
  }
  if( message_if_red(length(int_symlist)!=length(ext_symlist),"INternal name list different length from input list.  Aborting data add.") ) return()
  if( message_if_red(fredkey=="notset","av_add_FRED: Need a FRED API key.  Aborting data add.") ) return()
  dwnld_one <- function(insym,outsym) {  # Reversed from what you think it might be
    res <- tryCatch({
      res1 <- curl::curl_fetch_memory(paste0("https://api.stlouisfed.org/fred/series/observations?series_id=",insym,"&file_type=json&api_key=",fredkey))
      res2 <- jsonlite::fromJSON(rawToChar(res1$content))
      if ( message_if_red(res1$status_code != 200L,"FRED invalid request for ",insym," Error code: ",res2$error_message %||% res1$status_code) ) return()
      res3 <- as.data.table(res2$observations)[,.(symbol=outsym,timestamp=as.IDate(date,format="%Y-%m-%d"),close=suppressWarnings(as.numeric(value)),
                                                  ts=as.POSIXct(as.Date(realtime_end,"%Y-%m-%d")))]
      setkeyv(res3,c("symbol","timestamp"))
    }, error = function(e) { message_if_red(TRUE,"Unable to import ", insym, ": ", conditionMessage(e), call. = FALSE); return(NULL) })
    url2  <- paste0("https://api.stlouisfed.org/fred/series?series_id=",insym,"&file_type=json&api_key=",fredkey)
    thissym <- data.table(symbol=outsym,name=jsonlite::fromJSON(url2)$seriess$title,type="user",currency="USD",src="fred",ext_ticker=insym,list_ts=Sys.Date())
    if(delay>0) {
      Sys.sleep(delay)
      message_if(grepl("all",verbosity) & length(ext_symlist)>20,"FRED Updating ",insym," and saving as ",outsym)
    }
    return(list(res3,thissym))
  }
  avres_x <- Map(dwnld_one,ext_symlist,int_symlist)  # includes load Save State
  fred_dta <- rbindlist(lapply(avres_x,\(x) x[[1]]))
  fred_sym <- rbindlist(lapply(avres_x,\(x) x[[2]]))
  av_add_px(fred_dta,assettypes=fred_sym)
}

# fredtickers <- fread("c:\\t\\fredtickers.csv")
# av_add_FRED(fredtickers$localcode,symbol=fredtickers$SHORTID)


# ==========================================================================================================
# FUNCTIONS
# ==========================================================================================================

#' Adds or removes a new command to the av_runShiny app
#'
#' @title av_add_analytic
#' @description Adds a user-defined function to the av Shiny app
#' @param runcode Code string user must run to call the function.
#' @param func_name Name of function run when analytic is called.  **If an empty string is supplied, the runcode will be de-registered.**
#' @param helpstr (default: "user function"): A string comment to ad to the av.h (help) command
#' @param focus (default: "MAIN")  String with tab name to set focus to when command is run
#' @param data_req (default: "pxd;earn;earnest")  A semicolon list of required data tables.  Used for Lazy data loading.
#' @param delay_save_state (default: FALSE) Do not save state to cache files.  Used for speed optimization
#' @param message_str (default "") Additional string to add to output messages
#' @returns String message with success or failure of function addition.
#' @seealso [av_runShiny()]
#' @details When the [av_runShiny()] app is run, users can call functions to provide analytics based on asset strings in the command line.
#' This function allows users to add their own analytics by registering a function which takes, as inputs
#'  1. `todo`: The command line and any subsequent parameters as a space delimited string
#'  2. `rv`: Reactive values supplied by the Shiny app.  In particular the parameter `rv$istr1` contains the semicolon delimited set of assets
#'  prior to the command invocation.
#' The registered function should return a (possibly named, see vignette)
#' list containing one or more `gt()` tables, `dygraphs()`, or `ggplots()` to be displayed when the command is run.  See vignette for specfic details
#' * The function specified must be available (i.e in `.GlobalENv()`) to the Shiny app when the command is run.  Otherwise an error message will be displayed.
#' * If the specified command has already been registered, a message will be given and the internal data will be overridden.
#' @examples
#' \dontrun{
#' my_testfunc <- function(todo,rv) {
#'   message("todO: ",todo," with asset string ",rv$istr1)
#'   n_to_return <- c(strsplit(todo," "),"3")[[2]] |> as.numeric()
#'   table1 <- head(mtcars,n_to_return) |> gt()
#'   table2 <- data.table(asset=strsplit(rv$istr1,";")) |> gt()
#'   plot1 <- ggplot(mtcars,aes(mpg,disp)) + geom_point()
#'   return(list(table1, table2, plot1))
#' }
#' av_add_analytic("TEST","my_testfunc",helpstr="a test func")
#' # From the app; run "QQQ;SPY test 5"
#' # From the app: run "av.h"
#' }
#' @export
av_add_analytic <- function(runcode,func_name,helpstr="user function",focus="MAIN",data_req="pxd;earn;earnest",
                            message_str="", delay_save_state=FALSE) {
  runcode=toupper(runcode)
  msg <- paste0("code ",runcode," new function ",func_name," to Command Line",message_str)
  if(!exists("avsh_funcs",envir=the_av)) {  av_load_shinydata() }
  if( toupper(runcode) %in% the_av$avsh_funcs$runcode) {
    if( nchar(func_name)<=0) {
      msg <- paste0(runcode, " removed from function list")
      the_av$avsh_funcs <- the_av$avsh_funcs[!runcode==runcode,]
      save_avs_state("the,nonpx",msg="Remove function")
    }
    else {
      msg <- paste0(runcode, " registered: Code replaced ",message_str)
    }
  }
  if( nchar(func_name)<=0) {
    message_if_red(verbosity("all|imp|func"),"Invalid function name: ",func_name," skipping operation")
    return()
  }
  new_analytics <- data.table(category="user",runcode=runcode, func_src="user", func_name=func_name, focus=focus, data_req=data_req, helpstr=helpstr)
  the_av$avsh_funcs <- DTUpsert(the_av$avsh_funcs,new_analytics,keys=c("runcode"),fill=TRUE)
  if(!delay_save_state) {   save_avs_state("nonpx",msg=paste0("Add FUnction ",runcode)) }
  return(paste0("av_add_analytic: ",msg," at ",format(Sys.time(),"%d-%H:%M%:%S")))
}

#' Add a set of analytics from a code direcory
#'
#' @name av_runShiny_addFunctions
#' @title Add experimental functions from a given directory
#' @description Adds analytics in code taken from single directory.
#' @param fun_dir Directory containing functions with input signatures to add
#' @returns Nothing
#' @details  Each file will be read in the specified directory and any function with a valid signature will be added to the list of available functions in the shiny app.
#' The function signature is a call to the function with a single argument "signature" which returns a list of four items:
#' 1) a short name for the function,
#' 2) the function name,
#' 3) a help string for the function.
#' 4) A semicolon delimited list of data tables necessary to run the function.  Used for Lazy Loading
#' If those conditions obtain, the function will be added to [av_runShiny()]
#' @importFrom purrr list_flatten
#' @export
av_runShiny_addFunctions <- function(fun_dir=NULL) {
  if(is.null(fun_dir) || !dir.exists(fun_dir) ) {
    return("No Additional functions")
  }
  message_if_red(verbosity("all|func"),"av_runShiny_addFunctions 0.5 gathering functions from", fun_dir)
  allfiles <-list.files(fun_dir,pattern="*\\.r",ignore.case=TRUE,full.names=TRUE)
  is_fn_def_with_params <- function(e, params = c("todo", "rv")) {
    if (!(is.call(e) &&
          as.character(e[[1]]) %in% c("<-", "=", "<<-") &&
          is.call(e[[3]]) &&
          identical(e[[3]][[1]], as.name("function")))) {
      return(FALSE)
    }
    fn_formals <- e[[3]][[2]]          # pairlist of formal args
    identical(names(fn_formals), params)
  }

  check_fn <- function(thisfn) {
    exprs <- parse(thisfn)
    matching_exprs <- Filter(is_fn_def_with_params, as.list(exprs))
    if(length(matching_exprs)>0) {
      message_if_red(verbosity("all|func|imp"),"sourcing: ",thisfn); source(thisfn)
    }
    fn_res <- invisible(sapply(matching_exprs, eval, envir = environment()))
    fn_names <- sapply(matching_exprs, function(e) as.character(e[[2]]))
    fnadded<- lapply(fn_names, \(nm) {
      toadd <- do.call(nm,list("signature"))
      if( length(toadd) == 4 ) { toadd=list(toadd)}
      sapply(toadd, \(onefunc) {
        if( length(onefunc) != 4 ) { # Add if signature is returned
          message_if_red(verbosity("all|func|imp"),paste0("Function ",onefunc," does not have a valid signature"))
          return(NULL)
        } else {
          omsg <- av_add_analytic(onefunc[[1]],onefunc[[2]],helpstr=onefunc[[3]],data_req=onefunc[[4]],
                                  delay_save_state=TRUE, message_str=paste(" from:",gsub(the_av$userfuncdir,"~",thisfn)))
          message_if(verbosity("all|func|imp"), omsg )
          return(nm)
        }
      } # sapply
      )
    })
    return(fnadded)
  }
  fileset_added <- list()
  fileset_added[allfiles]  <- sapply(allfiles, \(thisfn) check_fn(thisfn))
  write_help_file <- av_help("",NULL)
  save_avs_state("nonpx",msg="Added FUnction(s) using av_runShiny_addFunctions")
}

# ==========================================================================================================
# OPTIONS
# ==========================================================================================================
#' Manage option data
#'
#' @title av_add_options
#' @description Manages option database and creates vol surfaces
#' @param todo What to do to add options.  Choices are in the table below
#' |`todo`|Description|
#' |:----:|:-------------------|
#' |`update`|Download and add or update full option runs by symbol over periods in `dtstr`|
#' |`inventory`|Create/update inventory of options that have been downloaded|
#' |`reconstruct_inventory`|Reconstruct inventory of all options that have been downloaded|
#' |`iv_nearest`|Updates internal data.table (`iv_nearest`) of options nearest to defined deltas for a given symbol, tenor and date.|
#' |`iv_fv`|Updates internal data.table (`iv`) of fair vlaue volatilities for defined deltas for a given symbol and date.|
#' |`copy_external`|Copies identical directory structures from `external_path` to siny app internal data|
#' @param dtstr (default `"-1w::"`)  How far back to load options. ONly data needed within timeframe is downloaded, unless `replace_data=TRUE`
#' @param symbols (default: NULL) List of symbols to download
#' @param freq (Default `"d"`) Granularity of data downloaded ("d" for daily, "w" for weekly, "m" for monthly)
#' @param replace_data (Default `FALSE`) Update or replace data
#' @param baddates_limits (default 3): Consecutive business days of null data beyond which options are assumed not to exist.
#' @param verbosity (default `"basic"`) What to display as data is added. Options may be comma delimited and are
#' |`verbosity`|Description|
#' |:----:|:-------------------|
#' |`basic`|Most basic information|
#' |`timing`|Timing information|
#' |`iv`|Implied volatility surface calculation progress|
#' |`ivprobs`|Implied volatility surface calculation errors (e.g. not enough data, etc.)|
#' @param external_path (default NULL) Path from which to replace existing data
#' @returns nothing
#' @seealso [av_runShiny()]
#' @details **This function can take a long time to run**.  Full option quotes are stored by symbol in arrow/parquet format by symbol
#' day, and contract.
#' * Unless `replace_data==TRUE`, only dates and symbols that need to be downloaded will.
#' * Except the `OS S` function, all analytics run in the app require options data to be downloaded using this function.
#' * SOFR rates are downloaded directly from FRED using [av_add_FRED()].  Make sure a FRED key is set in `AVOPTS` tab
#' @examples
#' \dontrun{
#' av_add_options("update",dtstr="-1y::",symbols=c("SPY","QQQ"))
#' av_add_options("inventory")
#' av_add_options("iv",dtstr="-1w::",symbols=c("SPY"))
#' av_add_options("iv_nearest",dtstr="-2w::")
#' }
#' @importFrom progress progress_bar
#' @importFrom dplyr filter
#' @importFrom fs dir_copy
#' @export
av_add_options <- function(todo, dtstr="-1w::", symbols=NULL, freq="d", replace_data=FALSE, baddates_limits=3, verbosity="basic",
                           external_path=NULL) {
  moneyn=yrwk=tfreq=ts=expcode=ov=open_interest=ask=bid=mark=iv=indtcopy=strike=ww=index=SOFR=status=NULL
  dcat=cutlevel=new_max_DT_ENTRY=max_DT_ENTRY=NULL
  eo_path <- paste0(the_av$cachedir,"/eqopt")
  closest_deltamap <- avsd$deltamap[listnm=="closest",][,.(dcat,moneyn,cutlevel)]
  if(!dir.exists(eo_path)) {
    stop("Please Create ",eo_path," first.  CRAN would prefer the package does not.")
  }
  if(!exists("eqoptinv",envir=the_av)) {
    tsymlist <- symbols
    if(is.null(symbols)) {
      message_if_red(!(todo=="reconstruct_inventory"),"No symbols specified and we're just starting out, so adding SPY only")
      tsymlist <- c("SPY")
    }
    eqoptinv <- list("datelist"=data.table(),"inv"=data.table(),"last"=data.table())
    ds <- NULL
  }
  else {
    eqoptinv <- the_av$eqoptinv
    tsymlist <- eqoptinv[["inv"]][the_av$listings[status=="Active",],on=.(symbol), nomatch=NULL]
    tsymlist <- symbols %||%  tsymlist$symbol
    ds <- arrow::open_dataset(eo_path,partitioning=c("symbol"))
  }

  eqoptdb_keys=s("symbol;expcode;contractid;ts")
  freqmap <- data.table(tfreq=s("d;w;m"),freqcol=s("DT_ENTRY;yrwk;yrmo"))
  t_dates <- dtmap[isbday==TRUE & DT_ENTRY<Sys.Date(),.(DT_ENTRY,yrwk,yrmo)] |> narrowbydtstr(dtstr)
  t_dates<- t_dates[,.SD[.N], by=get(freqmap[tfreq==freq,]$freqcol)][order(-DT_ENTRY)]
  # all: CJ of what could be done, raw: What needs to be done that isnt in datelist, loaded, what is in datelist
  dt_todo_all <- CJ(symbol=tsymlist,ts=t_dates$DT_ENTRY,sorted=FALSE)
  dt_todo_raw <- copy(dt_todo_all)
  if(nrow(eqoptinv[["datelist"]])>0) {
    dt_todo_raw <- eqoptinv[["datelist"]][dt_todo_all,on=.(symbol,ts)][is.na(n) | replace_data==TRUE]
    dt_todo_loaded <- eqoptinv[["datelist"]][dt_todo_all,on=.(symbol,ts)][!is.na(n)]
    }
  timelist <- list()
  setTimeStamp <- function(x) {  timelist[[x]] <<- Sys.time(); }
  if(todo=="todo") {
    return(dt_todo_raw)
  }
  setTimeStamp("start")
  # SSVI IMplied surfaces -----------------
  if(todo=="iv_fv") {
    restore_avs_state("lazy",lazyloadnames="iv")
    eqopt_iv <- the_av$iv %||% data.table()
    sofrdata <- the_av$pxd[symbol=="SOFRON",]
    if(nrow(sofrdata)<=0 || fcoalesce(max(sofrdata$timestamp), as.Date("1970-01-01"))<Sys.Date()-1) {
      message_if_red(verbosity("all|px"),"Updating SOFR levels from FRED")
      av_add_FRED("SOFR", symbol=c("SOFRON"))
    }
    todo_iv <- dt_todo_loaded
    if(replace_data==FALSE & nrow(eqopt_iv)>0) {
      todo_iv <- todo_iv[!eqopt_iv[,.N,by=.(symbol,ts)], on=.(symbol,ts)]
    }
    pb <- progress::progress_bar$new(format = paste0("AV IV  [:bar] :percent [:elapsed]"), total=length(tsymlist), clear = FALSE, width= 60)
    for(x in unique(todo_iv$symbol)) {
      #message_if_green("basic" %in% verbosity, "Calculating IMplied Vol surfaces for ",x,"-----")
      dtstodo <- todo_iv[symbol==x,]$ts
      thisiv <- iv_one_symbol(x,dtstodo,ds=ds)
      the_av$iv <-DTUpsert(the_av$iv,thisiv,s("symbol;ts;expcode;moneyn"),fill=TRUE)
      if(length(dtstodo)>300) { save_avs_state("the,fst",alt_fst_set="iv",msg="Implied surfaces saved partially")  }  # Save if a long job.
      pb$tick()
    }
    # Update Inventory
    the_av$iv <- the_av$iv[!is.na(ts)]
    iv_inv <- the_av$iv[,.(min_iv_dt=min(ts), max_iv_dt=max(ts)), by=.(symbol)]
    the_av$eqoptinv$inv <- coalesce_DT_byentry(the_av$eqoptinv$inv,iv_inv)
    save_avs_state("the,fst",alt_fst_set="iv",msg="Implied surfaces created")
  }
  if(todo=="iv_nearest") {
    restore_avs_state("lazy",lazyloadnames="iv_nearest")
    eqopt_ivn <- the_av$iv_nearest %||% data.table()
    deltaset <- closest_deltamap$cutlevel
    deltalabels <-  closest_deltamap[!(moneyn=="NA"),]$moneyn

    # Original approach: Just find option that is closest to the delta
    one_symbol_n <- function(thissymbol,dtset) {
      message_if_green(grepl("all",verbosity),"Implied Vols:",thissymbol," from ",as.Date(min(dtset))," to ",as.Date(max(dtset)), " (",length(dtset)," days)")
      # FOllowing paradigm is fastest, by far
      u1 <- ds |> filter(symbol==thissymbol) |> dplyr::inner_join(data.frame(ts=dtset), by="ts") |>  dplyr::collect() |> as.data.table()
      u1 <- u1[,moneyn:=cut(delta,deltaset,labels=deltalabels)][!is.na(moneyn)]
      thisiv_call <- u1[type=="call",][,.SD[.N], by=.(symbol,ts,expcode,type,moneyn)]
      thisiv_put <- u1[type=="put",][,.SD[1], by=.(symbol,ts,expcode,type,moneyn)]
      return(rbindlist(list(thisiv_call,thisiv_put)))
      }
    todo_iv <- dt_todo_loaded
    if(replace_data==FALSE & nrow(eqopt_ivn)>0) {
      todo_iv <- todo_iv[!eqopt_ivn[,.N,by=.(symbol,ts)], on=.(symbol,ts)]
    }
    pb <- progress::progress_bar$new(format = paste0("AV IV NEAR  [:bar] :percent [:elapsed]"), total=length(tsymlist), clear = FALSE, width= 60)
    symbols_todo <- unique(todo_iv$symbol)
    lastdt_iv <- lapply(symbols_todo, \(x) { pb$tick(); one_symbol_n(x,todo_iv[symbol==x,]$ts) } )
    eqopt_ivn <- DTUpsert(eqopt_ivn,rbindlist(lastdt_iv),s("symbol;ts;expcode;moneyn;type"),fill=TRUE)
    the_av$iv_nearest <- eqopt_ivn

    # Update Inventory
    iv_inv <- eqopt_ivn[,.(min_ivn_dt=min(ts), max_ivn_dt=max(ts)), by=.(symbol)]
    the_av$eqoptinv$inv <- coalesce_DT_byentry(the_av$eqoptinv$inv,iv_inv)
    save_avs_state("the,fst",alt_fst_set="iv_nearest",msg="Implied nearest options created")
  }
  if(todo=="update") {
    dtall <- data.table()
    timelist[["est_end_time"]] <- NULL
    for(s in tsymlist) {
      setTimeStamp("start_sym")
      indates <- dt_todo_raw[symbol==s,]$ts
      if(length(indates)>0) {
        message_if_red(verbosity("px|time"),"Option data to get:",s," from ",as.Date(min(indates))," to ",as.Date(max(indates)), " (",length(indates)," days)",
                       print_time(timelist,"start_sym","est_end_time",msg=", Secs Left") )
        pb <- progress::progress_bar$new(format = paste0("AVOpt:",s," (",min(indates),"::",max(indates),")"," [:bar] :percent [:elapsed]"),
                               total = length(indates), clear = FALSE, width= 60)
        dtnew <- data.table() #much as I love lapply here, need to cancel early if options didn't trade
        nconseq_nulls <- 0
        for(dt in indates) {
          opt_for_one_date <- getData.optchain_all(s,indate=as.Date(dt),verbose=FALSE)
          pb$tick()
          nconseq_nulls <- nconseq_nulls + fifelse(nrow(opt_for_one_date)<=0,1,0)
          if(nconseq_nulls>baddates_limits) {
            message_if_red(verbosity("all|px|time"),"mange_optdb_arrow: ",s," has ",nconseq_nulls," conseq requests with no options, skipping the rest")
            break
          }
          dtnew <- rbindlist(list(dtnew,opt_for_one_date))
        }
        dtall <- rbindlist(list(dtall,dtnew),fill=TRUE)
        setTimeStamp("end_sym")
        if ( is.null(timelist[["est_end_time"]])) {
          timelist[["est_end_time"]] <- Sys.time()+length(tsymlist)*print_time(timelist,"start_sym","end_sym")
          message_if_red(verbosity("all|px|time")," Now: ",format(Sys.time(),"%H:%M:%S")," Estimated end time data collection from AV: ", format(timelist[["est_end_time"]],"%H:%M:%S"))
        }
        message_if(verbosity("all|px|time") & length(indates)>1,"Option Symbol: ",s,"multiple dates gathered in ",print_time(timelist,"start_sym","end_sym")," sec")
      }
    }
    message_if_red(verbosity("all|px") & nrow(dtall)<=0," Symbols ",paste(tsymlist,collapse=","),": NOTHING TO UPDATE .. ") && return();
    setTimeStamp("start_upsert")
    message_if_red(verbosity("all|px"),"Option update: Adding ",nrow(dtall)," rows to partitioned parquet set")
    addedopts <- upsert_DT_arrow( dtall, eo_path, dst=ds, partition_keys="symbol",dt_keys=c("ts","contractid")) # weird, now fast
    #addedopts <-  upsert_DT_arrow_par(dtall,eo_path,partition_keys="symbol",dt_keys=c("ts","contractid"))
    setTimeStamp("end_upsert")
    pb$terminate()
    message_if_green(verbosity("all|px"),"Returned ",nrow(addedopts)," new options, refreshing inventory, took ",print_time(timelist,"start_upsert","end_upsert")," secs")
  }
  # Create invntory structures
  if(todo=="update" | todo=="inventory" | todo=="reconstruct_inventory") {
    setTimeStamp("end_upsert")
    ds <- arrow::open_dataset(eo_path,partitioning=c("symbol")) # REopen dataset
    if(todo=="reconstruct_inventory") {
      eqoptinv <- optdb_inventory(ds)
    }
    else if (todo=="update") {  # ALready have new data in dtall, 1 sec vs 60 secs
      lastdates <- dtall[,.(new_max_DT_ENTRY=as.Date(max(ts))),by=.(symbol)]
      eqoptinv[["datelist"]] <- DTUpsert(eqoptinv[["datelist"]],  dtall[,.(n=.N),by=.(symbol,ts)], c("symbol","ts"),fill=TRUE)
      eqoptinv[["inv"]] <- lastdates[ eqoptinv[["inv"]], on=.(symbol)][,
                          let(max_DT_ENTRY=fifelse(is.null(new_max_DT_ENTRY),max_DT_ENTRY,new_max_DT_ENTRY)), by=.I][,
                          new_max_DT_ENTRY:=NULL][]
      eqoptinv[["last"]] <- dtall[lastdates,on=c("symbol",c("ts"="new_max_DT_ENTRY"))]
    }
    else { # Create from scratch
      eqoptinv_toadd <- optdb_inventory(ds, tsymlist)
      eqoptinv[["datelist"]] <- DTUpsert(eqoptinv[["datelist"]], eqoptinv_toadd[["datelist"]], c("symbol","ts"),fill=TRUE)
      eqoptinv[["inv"]] <- DTUpsert(eqoptinv[["inv"]], eqoptinv_toadd[["inv"]], c("symbol"),fill=TRUE)
      eqoptinv[["last"]] <- DTUpsert(eqoptinv[["last"]], eqoptinv_toadd[["last"]], c("symbol","contractid"),fill=TRUE)
    }
    the_av$eqoptinv <- copy(eqoptinv)
    save_avs_state("nonpx",msg="Update Options")
    setTimeStamp("end_inventory")
    message_if_green(verbosity("all|px"),"Updated option inventory in ",print_time(timelist,"end_upsert","end_inventory"), "sec")
  }
  # Get a summarized data.table of inventory
  if(todo=="getinv") {
    inv1 <- the_av$eqoptinv$last[expcode=="MO_1" & type=="call",][,.SD[which.min(abs(delta-0.5))], by=.(symbol)][,
                  .(symbol,iv_1mo50d=iv,oi_1mo50d=open_interest,bopct=round(100*(ask-bid)/mark,0))]
    inv2 <- the_av$eqoptinv$inv
    inv3 <- the_av$iv[expcode=="MO_1"][,.(niv=.N,mindt_iv=min(ts),maxdt_iv=max(ts)), by=.(symbol)]
    inv4 <- inv3[inv2[inv1,on=.(symbol)],on=.(symbol)]
    setcolorder(inv4,unique(c(names(inv1),names(inv2),names(inv3))))
    return(inv4)
  }
  if(todo=="copy_external" && dir.exists(external_path)) {
    fs::dir_copy(path=external_path,new_path=eo_path,overwrite=TRUE)
    av_add_options("inventory",dtstr=dtstr)
    av_add_options("iv",dtstr=dtstr)
  }
  return()
}

# daily_set <- s("BND;DIA;EEM;EMB;EMXC;EWC;EWW;EWY;EWZ;HYG;KBE;MAGS;MCHI;QQQ;QQQE;SPY;RSP;SOXX;TLT;VO")
# weekly_set <- setdiff(dump_inv("opt")$symbol, daily_set)
# av_add_options("update",dtstr="-4d::",symbols=daily_set)
# av_add_options("update",dtstr="-2w::",symbols=weekly_set, freq="w")

#[active][otm|itm][[front][mo|qtr]]
# optchain = getData.optchain("QQQ",opttypegrep="put",grepstring="activeotmfrontmo",pctlimit=0.25)

#' @noRd
getData.optchain_all <- function(ticker,spot=NULL,expiration=NULL,rtn="",indate=NULL,verbose=FALSE) {
  iv=ts=strike=mark=NULL
  timelist = list()
  setTimeStamp <- function(x) {  timelist[[x]] = Sys.time()}
  chaindt = data.table()
  chaindt_bad = list()
  setTimeStamp("optchainstart")
  chaindta = alphavantagepf::av_get_pf(ticker,"HISTORICAL_OPTIONS",date=indate,verbose=FALSE)
  if( message_if(verbosity("all|px") & nrow(chaindta)<=0, paste0("AV_optchain(",ticker,"/",indate,") empty return")) ) {  return(data.table()) }
  if( message_if(verbosity("all|px") & "value_str" %in% colnames(chaindta),
                 paste("AV_optchain(",ticker,"/",indate,") err:", chaindta[variable %in% c("message","Information"),]$value_str) )) {  return(data.table()) }
  setnames(chaindta,colnames(chaindta),tolower(colnames(chaindta)),skip_absent=TRUE)
  setnames(chaindta,c("implied_volatility","date"),c("iv","ts"),skip_absent=TRUE)
  # Now get last date and spot
  new_indate <- max(chaindta$ts)
  if(!is.numeric(spot)) {
    spot <- av_load_shinydata("pxd")[symbol==ticker & timestamp == new_indate,]$close
  }
  numcols <- intersect(colnames(chaindt),s("delta;gamma;vega;theta;rho;iv"))
  chaindt[,(numcols):=lapply(.SD, as.numeric),.SDcols=numcols]
  chaindt <- chaindta[,let('iv'=100*iv,'dtoexp'=as.numeric(difftime(expiration,as.Date(ts),units="days"),'spot'=spot))]

  setTimeStamp("optchainend")

  # Add expiration codes
  expmap <- opt_expmap(indate,alldates=sort(unique(chaindt$expiration)))
  chaindt <- expmap[chaindt,on=.(expiration)][,let(ITM=fifelse(type=="call",strike>=mark,strike<=mark))]

  setTimeStamp("end")
  message_if(verbosity("all|px|tim"),"optchain(",ticker,"/",new_indate,") returns ",length(unique(chaindt$expiration)), " expirations for ",nrow(chaindt)," options: ",
             print_time(timelist,"optchainstart","optchainend"," total"))
  return(chaindt)
}

#' @noRd
opt_expmap <- function(indate,alldates=NULL,maxdate=NULL) {
  optexpstr=NULL
  maxdate <- maxdate %||% indate+10*365
  chaindt0 = dtmap[between(DT_ENTRY,indate,maxdate) & nchar(optexp)>0,.(expiration=DT_ENTRY,optexp)]
  if(is.data.frame(alldates)) {
    chaindt0 <- chaindt0[alldates,on=.(expiration)][expiration<=max(alldates$expiration)]
  }
  chaindt0 <- chaindt0[order(optexp,expiration)][,.(expiration,optexpstr=paste0(optexp,"_",.I-min(.I)+1)),by=.(optexp)]
  return(chaindt0[,.(expiration,expcode=toupper(optexpstr))])
}

#' @noRd
#' @importFrom dplyr group_by inner_join count
optdb_inventory <- function(ds,symbolset=NULL) {
  ts=cnt=nYrs=max_DT_ENTRY=NULL
  if(is.null(symbolset)) {
    dsa <- ds
  }
  else {
    dsa <-ds |> dplyr::inner_join(data.frame(symbol=symbolset))
  }
  eoinv3 <- dsa |> dplyr::group_by(symbol,ts) |> dplyr::count() |> as.data.table()
  eoinv1 <- eoinv3[,.(min_DT_ENTRY=min(ts),max_DT_ENTRY=max(ts), cnt=.N, nYrs=as.numeric(max(ts)-min(ts))/365), by=.(symbol)]
  eoinv1 <- eoinv1[,let(nperYr=cnt/nYrs)][]
  eoinv2 <- ds |> dplyr::inner_join(eoinv1[,.(symbol,ts=max_DT_ENTRY)],.by=c("symbol","ts")) |> as.data.table()
  return(list("inv" =  eoinv1, "last"=eoinv2, "datelist"=eoinv3))
}

fix_optchains<- function() {
  eo_path <- paste0(the_av$cachedir,"/eqopt")
  ds <- arrow::open_dataset(eo_path,partitioning=c("symbol"))
  tsymlist <- the_av$eqoptinv[["inv"]]$symbol[]
  numcols=s("delta;gamma;vega;theta;rho")
  for(tsym in tsymlist) {
    message("... sym :",tsym, "start")
    optset <- ds |> filter(symbol==tsym) |> dplyr::collect() |> as.data.table()
    optset[,(numcols):=lapply(.SD, as.numeric),.SDcols=numcols]
    arrow::write_dataset(optset, eo_path, partition=c("symbol"), format = "parquet", existing_data_behavior = "delete_matching" )
    message("... sym :",tsym, "end")
  }
}

#' Load Options data from parquet files
#'
#' @name av_load_cached_opts
#' @title Load cached options data previously downloaded using av_add_options()
#' @description Returns a data.table of options data given a data.table of keys desired or a set of parameters.
#' @param optsDT (default: NULL) A data.frame of symbols and optional keys (ts, expiration, expcode, type) to join with data.
#' @param symbols (default: NULL) Ticker or list of tickers for which option data is returned.
#' @param dtstr (default: "") Dates for which to return options.  Works with both optsDT and symbols specfication.
#' @returns data.table with full option data.
#' @seealso [av_runShiny()]
#' @examples
#' \dontrun{
#' opttest1=av_load_cached_opts(symbols="JPM;GS",dtstr="-2m::")
#' loadcj = CJ(symbol=c("JPM","GS"), expcode=c("MO_1","MO_2"), type=c("call"))
#' opttest2=av_load_cached_opts(optsDT=loadcj, dtstr="-1y::")
#' opttest2[,.(min(ts),max(ts)), by=.(expcode,symbol,type)]
#' }
#' @import data.table
#' @export
av_load_cached_opts <- function(optsDT=NULL,symbols=NULL,dtstr="") {
  tsymlist=.NATURAL=NULL
  if (is.data.frame(optsDT)) {
    if( !("symbol" %in% names(optsDT))) {
      message_if_red(TRUE,"Input data.frame must contain symbol.")
      return(NULL)
    }
    tsymlist <- unique(optsDT$symbol)
    optsDT <- as.data.table(optsDT)
    setkeyv(optsDT,names(optsDT))
  }
  else if (is.vector(s(symbols))) {
    tsymlist <- unique(s(symbols))
  }
  if( is.null(tsymlist)) { message_if_red(TRUE,"Must narrow data request somehow. No symbols"); return(NULL) }
  ds <- arrow::open_dataset(paste0(the_av$cachedir,"/eqopt"),partitioning=c("symbol"))
  outp <- lapply(tsymlist, \(sym) {
    oo <- ds |> filter(symbol==sym) |>  dplyr::collect() |> as.data.table()
    if( is.data.frame(optsDT) ) {    oo <- oo[optsDT, on=.NATURAL, nomatch=NULL] }
    if( nchar(dtstr)>1 ) { oo <- narrowbydtstr(oo,dtstr) }
    return(oo)
  }
  )
  ds<-NULL
  return(rbindlist(outp))
}


