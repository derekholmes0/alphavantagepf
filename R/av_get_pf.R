#' Get financial data from the Alpha Vantage API
#'
#' @name av_get_pf
#' @description Interface to alphavantage API.
#'
#' @param symbol A character string of an appropriate stock, fund, or currency
#' See parameter "symbol" in [Alpha Vantage API documentation](https://www.alphavantage.co/documentation/).
#' @param av_fun A character string matching an appropriate Alpha Vantage "function".
#' See parameter "function" in [Alpha Vantage API documentation](https://www.alphavantage.co/documentation/).
#' @param symbolvarnm (default: `symbol`) Variable name which has the `symbol` requested.  Set to a blank string if not wanted.
#' @param dfonerror (default: TRUE) Return an empty data.table when any error occurs
#' @param verbose (default: FALSE) Print debug information helpful for errors.  Also copies full url to clipboard.
#' Note that errors will still print a message on occurance.  **If verbose=`suppress` NO errors messages will be printed.**
#' @param melted  (default: "default") String specifying when to melt, "default" is chosen by the package, "TRUE|always" always melt, "FALSE|never" never melts
#' @param delay  (default: 0) Delay in seconds after API call, used to embed within large single-symbol calls.  **If delay <=0** then delays are scheduled to keep within the request pace specified in [avpf_set_request_pace()].
#' @param ... Additional parameters or overrides passed to the Alpha Vantage API.
#' For a list of parameters, visit the [Alpha Vantage API documentation](https://www.alphavantage.co/documentation/).
#'
#' @returns Returns a data.table with results dependent on the function called.
#' Mixed data is returned as a melted data.table, possibly with nested data.frames.  Time series are returned as data.tables.
#'
#' @seealso [avpf_api_key()], [av_extract_df()], [av_extract_fx()], [av_grep_opts()],[av_funhelp()], [avpf_set_request_pace()]
#'
#' @details
#'
#' __The `av_fun` argument replaces the API parameter “function”__ because function is a reserved name in R. All other arguments match the Alpha Vantage API parameters.
#'
#' __There is no need to specify the `apikey`, `datatype`, `outputsize` or `entitlement` parameters__ as arguments to av_get_pf(). Before using, you must set the API key using av_api_key("YOUR_API_KEY"). `outputsize` defaults to "full" unless overridden with "compact in `...`."
#'
#' __Required parameters other than `symbol`__ must be passed as named arguments via `...`.
#'
#' __Optional parameters have defaults__ which can be obtained  by calling  [av_funhelp()] and overridden via `...`.
#'
#' __There is no need to specify the datatype parameter__ as an argument to [av_get_pf()]. The function will return a data.table.
#'
#' __ForEx "FROM/TO" symbol details.__ FOREX symbols in the `av_get_pf()` function are
#' supplied in `"FROM/TO"` format, which are then parsed in the Alpha Vantage API
#' into `from_currency` and `to_currency` API parameters. Usage example:
#' `av_get_pf("USD/BRL", "FX_DAILY")`
#'
#'
#' @examples
#' \dontrun{
#' avpf_api_key("YOUR_API_KEY","delayed") # or "realtime" if you have such access
#'
#' # example code
#'
#' # ---- 1.0 SINGLE NAME EQUITY SUMMARY INFORMATION AND SEARCH ----
#'
#' av_get_pf("IBM","OVERVIEW") |> str()
#' av_get_pf("EWZ","ETF_PROFILE")
#' av_get_pf("EWZ","ETF_PROFILE") |> av_extract_df("holdings")
#' av_get_pf("","SYMBOL_SEARCH",keywords="COMMERCE")
#'
#' # ---- 2.0 MARKET QUOTES  ----
#'
#' av_get_pf("IBM","GLOBAL_QUOTE")
#' av_get_pf("USD/BRL","CURRENCY_EXCHANGE_RATE") |> av_extract_fx()
#' av_get_pf(c("ORCL","IBM","EWZ","ARGT"),"REALTIME_BULK_QUOTES",melt=FALSE)
#' # Note you need advanced permissioning for REALTIME_BULK_QUOTES
#'
#' # ---- 3.0 SINGLE NAME HISTORICAL DATA  ----
#'
#' av_get_pf("IBM","TIME_SERIES_DAILY")
#' av_get_pf("IBM","TIME_SERIES_INTRADAY")
#'
#' # ---- 4.0 MARKET PRICING DATA  ----
#'
#' av_get_pf("","MARKET_STATUS")  |> av_extract_df()
#' av_get_pf("","TOP_GAINERS_LOSERS") |> av_extract_df("top_losers")
#' av_get_pf("","TREASURY_YIELD",maturity='7year')
#'
#' # ---- 4.0 SINGLE NAME NON-PRICING DATA  ----
#'
#' av_get_pf("IBM","DIVIDENDS")
#' av_get_pf("IBM","EARNINGS")  |> av_extract_df("quarter",melt=TRUE)
#' av_get_pf("IBM","NEWS_SENTIMENT") |> av_extract_df("feed")
#'
#' av_get_pf("IBM","EARNINGS_CALL_TRANSCRIPT",quarter="2024Q3")  |> av_extract_df("transcript")
#'  # Note that quarter is a required parameter, not specifying will throw an error
#'
#'  # ---- 5.0 SINGLE NAME OPTION PRICING DATA  ----
#'
#' av_get_pf("IBM","HISTORICAL_OPTIONS") |> av_grep_opts("F,M,put",mindays=2)
#'
#' # ---- 6.0 TECHNICAL INDICATORS  ----
#'
#' av_funhelp("SMA")  # Shows parameters and defaults chosen by this package.
#' av_get_pf("IBM","SMA",time_period=20)
#'
#' # ---- 7.0 WINDOW ANALYTICS  ----
#'
#' av_get_pf(c("ORCL","IBM","EWZ","ARGT"),"ANALYTICS_FIXED_WINDOW",verbose=TRUE) |>
#'             av_extract_analytics(separate_vars=TRUE)
#' }
#'
#' @export
av_get_pf <- function(symbol, av_fun, symbolvarnm="symbol",dfonerror=TRUE,melted="default",delay=0,verbose=FALSE, ...) {


    if (missing(symbol)) symbol <- NULL
    if (any(is.na(symbol))) {
      message_if_red(!(verbose=="suppress"),"av_get_pf: Symbol is NA, returning empty data.table")
      return(data.table())
    }

    # Checks
    if (is.null(avpf_api_key())) {
        stop("Set API key using avpf_api_key(). If you do not have an API key, please claim your free API key on (https://www.alphavantage.co/support/#api-key). It should take less than 20 seconds, and is free permanently.",
             call. = FALSE)
    }
    ua   <- httr::user_agent("http://httpbin.org/user-agent")

    # parameterss
    dots          <- list(...)
    dots$symbol   <- symbol
    dots$apikey   <- avpf_api_key()[1]

    # New: DIstinction betweebn FX and Crypto
    # Forex
    is_forex <- !is.null(symbol) && stringr::str_detect(symbol[1], "\\/") &&
      nrow(av_funcmap[category=="fx" & av_fn==av_fun,])>0
    if (is_forex) {
        currencies  <- symbol |> stringr::str_split_fixed("\\/", 2) |> as.vector()
        dots[c("from_currency","to_currency","from_symbol","to_symbol")] <- currencies[c(1,2,1,2)]
        dots$symbol <- NULL
    }

    # Forex
    is_crypto <- !is.null(symbol) && stringr::str_detect(symbol[1], "\\/") &&
                nrow(av_funcmap[category=="crypto" & av_fn==av_fun,])>0
    if (is_crypto) {
      currencies  <- symbol |> stringr::str_split_fixed("\\/", 2) |> as.vector()
      dots[c("symbol","market","from_symbol","to_symbol")] <- currencies[c(1,2,1,2)]
    }
    # Generate URL
    pset <- av_funcmap[get("av_fn")==av_fun,]
    url_params <-  av_form_param_url(av_fun,dots,t_entitlement=avpf_api_key()[2])

    if(is.null(url_params)) { # Missing something required
        stop("av_get_pf cannot create url; are you missing a required parameter?")
    }
    url <- paste0("https://www.alphavantage.co/query?function=",av_fun,"&",url_params)

    #Keep track of times
    timelist <- unlist(the_av$timelist) %||% list()
    calls_in_last_min <- timelist[which(as.numeric(timelist)>=as.numeric(Sys.time()-60))]
    last_delay <- the_av$lastdelay %||% 0
    new_delay <- 0
    rpm <- the_av$max_requests_per_min %||% 20
    #message(">> rpm", rpm, " len: ",length(calls_in_last_min))
    if(delay<=0 && length(calls_in_last_min)>=rpm) {
      new_delay <- 60/as.numeric(rpm)
      message_if_green(last_delay<=0 & verbose==TRUE,"av_get_pf: Pacing ", round(new_delay,1), " second(s)")
      Sys.sleep(new_delay)
    }
    the_av$lastdelay <- new_delay

    # Alpha Advantage API call
    response <- httr::GET(url, ua)
    content_type <- httr::http_type(response)

    the_av$timelist <- as.list(as.numeric(c(calls_in_last_min,Sys.time())))
    if(!(verbose=="suppress")) {
        urlset = strsplit(url,"&")[[1]]
        zz=lapply(urlset, \(x) message(sprintf("%-45s",strsplit(x,"=")[[1]])))
        message("> response: ",httr::status_code(response), " type: ",content_type, "... url copied to clipboard")
        utils::write.table(url, file="clipboard", row.names = FALSE, col.names=FALSE)

    }

    # Handle bad status codes errors
    if ((httr::status_code(response) > 200 && httr::status_code(response) < 300)) {
        stop(httr::content(response, as="text"), call. = FALSE)
    }

    # # Clean data
    if (content_type == "application/json") {
        # JSON returned, valid call
        content <- httr::content(response, as = "text", encoding = "UTF-8")
        content_list <- content |> jsonlite::fromJSON()
        if ("Error Message" %in% names(content_list)) {
            message_if_red(!(verbose=="suppress"),"av_get_pf:", content_list[[1]])
            return(data.frame())
        }
        # Detect good/bad call
        if (length(content_list)>0) {
          if(content_list[1] |> names() == "meta_data") {  # Good call with Metadata returned
                message_if_green(verbose %||% FALSE," av_get_pf: Reurning raw output; send to appropriate helper ---------------------------- ")
                return(content_list)
            }
            else {  # Mixed results, process as best as possible
                dt_types = data.table::data.table(ltype=c("character","list"),varnm=c("value_str","value_df"))
                # data.table 3.33 ms vs xibble 9.4 ms
                    if(is_forex) {
                        content_list <- purrr::flatten(content_list)
                    }
                    lm0 <- data.table::data.table(variable=names(content_list),value=lapply(names(content_list), \(x) content_list[[x]]))  #unlist breaks apart too much
                    lm0$ltype <- purrr::map_chr(lm0$value,typeof)
                    lm0 <- dt_types[lm0, on=.(ltype)]
                    content <- data.table::dcast(lm0,variable + ltype ~ varnm,value.var=c("value"))
                    if("value_str" %in% names(content)) {
                        content <- content[,let('value_str'=as.character(get("value_str")))][,`:=`('value_num'=as.vector(suppressWarnings(readr::parse_number(get("value_str")))))]
                        content <- content[,`:=`(ltype = data.table::fifelse(is.na(get("value_num")), get("ltype"),"numeric"))][]
                    }
                if(is_forex) {
                    content <- content[,let(variable=gsub("^[0-9]. ","",variable))]  #Mutate does not work
                }
            }
        }
        else {     # Bad Call
            params_list <- c(symbol = data.table::fifelse(is.null(symbol),"NULL",symbol), av_fun = av_fun, dots)
            params_list <- params_list[setdiff(names(params_list),c("apikey","datatype"))]
            params <- paste(names(params_list), params_list, sep = "=", collapse = ", ")
            params <- gsub("av_fun","function",params)
            content <- content  |> paste(". API params used: ", params)
            message_if_red(!(verbose=="suppress"),"av_get_pf Error: ", content)
            return(data.table::data.table())
        }
    }
    else { #  application/x-download
        # CSV Returned - Good Call - Time Series CSV file
      contx <- httr::content(response, as = "text", encoding = "UTF-8")
      content <- gsub("%", "",contx) |> data.table::fread(na.strings=c(".","NA","None"), tz="UTC")
      datatypes<-data.table(colnm=names(content),allna = lapply(content,\(x) all(is.na(x))),
                        coltypes=lapply(content,typeof), colclass=lapply(content,\(x) class(x)[[1]]))
      # COnvert all nas to doubles
      toconvert<-datatypes[coltypes=="logical" & allna==TRUE,]$colnm
      content[,(toconvert):=lapply(.SD,as.numeric),.SDcols=toconvert]
      # Adjust timestamps to correct timezone
      toconvert <- datatypes[colclass=="POSIXct",]$colnm
      content[,(toconvert):=lapply(.SD,\(x) as.POSIXct(x-the_av$NY_local_hrs,tz=Sys.timezone())),.SDcols=toconvert]
      # Rearrange content if melted
      if((melted=="default" &  pset[1,]$outform=="melt") | (as.character(melted) %in% c("always","TRUE"))) {
        if(!(symbolvarnm %in% colnames(content))) {
          content[,c(symbolvarnm):=symbol]  # Need to do before melt
          }
        content <- content |> melt_tobasetype(idvar=symbolvarnm)
      }
      if(melted=="default" & pset[1,]$outform=="tobase") {
        content <- content |> df_tobasetype(idvar=symbolvarnm)
      }
    }
    if( !pset[1,]$hassymbol ) {
      content$symbol = av_fun
    }
    # Return desc
    if ("timestamp" %in% names(content)) {
        data.table::setorder(content,timestamp)
    }
    # Delay if needed.
    if(delay>0) {
      Sys.sleep(delay)
    }
    # Deal with permissionings messages
    if("variable" %in% names(content)) {
      if(nrow(msgset <- content[variable=="message",]) >0 ) {
        message_if(!(verbose=="suppress"),msgset[1,"value_str"])
        return(content[])
      }
    }
    if(nchar(symbolvarnm)>0) {
      if(!(symbolvarnm %in% colnames(content))) {
        content <- content[,c(symbolvarnm):=symbol]
      }
      data.table::setcolorder(content,c(symbolvarnm))
    }

    return(content[])
}

#  narrow  format to basetype: 4.72 ms
df_tobasetype <- function(dta,idvar="symbol",valname="value") {  # Keep original value
  value_date<-value_num<-NULL
  # 10pct faster: dta <- dta[,ltype:=suppressWarnings(fcase(!is.na(as.numeric(get(valname))),"value_num",!is.na(as.Date(get(valname),format="%Y-%m-%d")),"value_date",default="value_str"))][]
  cnames = setdiff(colnames(dta),valname)
  dtacopy <- copy(dta)
  dta$ltype <- sapply(dta[[valname]], \(x) readr::guess_parser(x)[[1]])
  dta <- dta[,ltype:=fcase(ltype=="character","value_str", ltype=="date","value_date",default="value_num")]
  dtatr <- dcast(dta,...~ltype,value.var=valname)
  dta <- dtatr[,let(value_num=as.numeric(value_num),value_date=as.Date(value_date,format="%Y-%m-%d"))]
  dta <- dtacopy[dta,on=cnames] # Restore value
  return(dta)
}

#  wide format to basetype

melt_tobasetype <- function(dta,idvar="symbol",varname="variable") {
    value_date=NULL
    # idvar must always be in input
    if( !(idvar %in% names(dta))) {
        stop(paste0("melt_tobasetype> Need ",idvar," in input dta"))
    }
    char_cols <- setdiff(names(which(sapply(dta, is.character))),idvar)
    num_cols <- c(names(which(sapply(dta, \(x) !is.character(x)))))
    date_cols <- c(names(which(sapply(dta, \(x) is.instant(x)))))
    tortn <- data.table::data.table()
    if(length(char_cols)>0) {
      tortn <- data.table::melt(dta, id.vars=idvar,measure.vars=char_cols,variable.name=varname,value.name="value_str")
    }
    # Warning will always be given for numeric-like objects coerced into numeric
    if(length(num_cols)>0) {
      mm2 <- suppressWarnings(data.table::melt(dta,id.vars=idvar,measure.vars=num_cols,variable.name=varname,value.name="value_num"))
      tortn <- data.table::rbindlist(list(tortn,mm2),use.names=TRUE,fill=TRUE)
    }
    tortn[data.table(variable=date_cols),on=.(variable),value_date:=as.Date(value_num)][]
    return(tortn)
}

av_form_param_url<- function(this_av_fn,dots,t_entitlement=NA_character_) {
    pset <- av_funcmap[get("av_fn")=="defaultparam" | get("av_fn")==this_av_fn,]
    dtargs <- data.table::data.table(`paramname`=names(dots),`newval`= sapply(names(dots),\(x) paste(dots[[x]],collapse=",")))
    # Entitlements
    if("entitlement" %in% pset$paramname) {
      if (!is.na(t_entitlement)) {
        pset <- pset[get("paramname")=="entitlement",':='(def_value=t_entitlement)]
        }
      else {  # Take out if not needed or not entitled
        pset <- pset[!(get("paramname")=="entitlement"),]
        }
    }
    # copies of arguments, for Analytics windows, watch out for API case sensitivity
    dcopies <- pset[get("ro")=="C",]
    if(nrow(dcopies)>0) {
        toadd <- dcopies[,.(paramname,newname=def_value)][dtargs,on=c("paramname"),nomatch=NULL][,.(paramname=get("newname"),newval=get("newval"))]
        dtargs <- data.table::rbindlist(list(dtargs,toadd),fill=TRUE)
    }
    pset <- dtargs[pset[!get("ro")=="C",],on=c("paramname")]
    pset <- pset[,.(`paramname`=get("paramname"),`ro`=get("ro"),'value'=data.table::fcoalesce(get("newval"),get("def_value")))]
    pset <- pset[nchar(value)>0,]
    missing_required = pset[get("ro")=="R" & is.na(value),] # get marginally faster
    if(nrow(missing_required)>0) {
        message_if_red(verbosity("all|av"),"av_form_param_url: ERROR ",this_av_fn," missing required parameters: ", paste0(missing_required$paramname,collapse=", "))
        return(NULL)
    }
    url_list <- pset[!is.na(get("value")),]
    paste0(url_list$paramname,"=",url_list$value,collapse="&")
}

