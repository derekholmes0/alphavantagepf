# =======================================================================================================
#' App database functions
#' Update any lists from Alphavnatage.
#' @noRd
update_tickerlists <- function(reallydoingthis=TRUE,reset=FALSE) {
  from_currency=to_currency=list_ts=Abbrev=NULL
  if(reallydoingthis==FALSE || (dump_userkeys("av_key") %||% "notset") =="notset") { return() }
  if(reset==TRUE || is.null(the_av$tickerlist) ) {
    the_av$tickerlist <- data.table()
    message_if_red(verbosity("all|list"),"Resetting ticker lists  at ",format(Sys.time(),"%d-%H:%M%:S"))
  }
  # Tickers
  if(dump_userkeys("av_key") %||% "notset" =="notset") {
    message_if_red(TRUE,"Need to set API Key: App Will update ticker list on second running of app")
    return()
  }
  indexlist <- av_get_pf("","INDEX_CATALOG")[,let(type="Index",src="AV",ext_ticker=symbol)][]
  cryptolist <- avsd$crypto_list[,.(symbol=paste0(from_currency,"/",to_currency),type="Crypto",src="AV",currency=to_currency)][,
                    let(name=symbol,ext_ticker=symbol)]
  indexlist <- rbindlist(list(indexlist,cryptolist),use.names=TRUE,fill=TRUE)[,list_ts:=Sys.Date()][]
  the_av$tickerlist <- DTUpsert(the_av$tickerlist,indexlist,c("symbol"),fill=TRUE)

  # Names
  listings <- av_get_pf("","LISTING_STATUS")[,list_ts:=Sys.Date()][]
  setkeyv(listings,c("symbol"))
  if(grepl("useAbbreviations",the_av$logopts)) {
    otherabbs <- avsd$abbreviations[Abbrev!="",]
    for (ibrev in seq(1,nrow(otherabbs))) {
      listings <- listings[, name:=gsub(otherabbs[ibrev,]$Word,otherabbs[ibrev,]$Abbrev,paste0(name," "),ignore.case=TRUE)]
    }
    emptyabbrevs <- paste(avsd$abbreviations[Abbrev=="",]$Word,collapse="|")
    emptyabbrevs <- gsub("\\\\","\\",emptyabbrevs,fixed=TRUE)
    listings <- listings[,name:=gsub(emptyabbrevs,"",name,ignore.case=TRUE)]
    listings <- listings[,name:=stringr::str_squish(name)][]
  }
  the_av$listings <- listings
  message_if_red(verbosity("all|list"),"Reconstructed index (",nrow(indexlist),"), crypto (",nrow(cryptolist),
            "), and listing status (",nrow(the_av$listings),") lists at ",format(Sys.time(),"%d-%H:%M%:S"))
  save_avs_state("the,nonpx",msg="updatetickers") # must use all with any inventory data
}

# epx_get_avfn : Which function to call given type
# --------------------------------------------------
epx_get_avfn <- function(intype,live=FALSE) {
  av_live=av_hist=NULL
  return(data.table(type=s("Equity;ETF;Index;FX;Crypto"),
                       av_hist=s("TIME_SERIES_DAILY_ADJUSTED;TIME_SERIES_DAILY_ADJUSTED;INDEX_DATA;FX_DAILY;DIGITAL_CURRENCY_DAILY"),
                       av_live=s("GLOBAL_QUOTE;GLOBAL_QUOTE;NOTAVAIL;FX_INTRADAY;CRYPTO_INTRADAY"))[type==intype,.(avf=fifelse(live,av_live,av_hist))]$avf)

}

# epx_fmt_to_hist : Convert quotes to same schema as historical data
# --------------------------------------------------
epx_fmt_to_hist <- function(inquote,intype,live=FALSE) {
  latestDay=high=low=volume=extended_hours_quote=EH_mid=NULL
  if(live==FALSE & (intype=="Equity" | intype=="ETF")) {
    tortn <- inquote
  }
  else if(live==FALSE & intype=="Index") {
    tortn <- inquote[,.(symbol,timestamp=date,open,high,low,close,adjusted_close=close,volume=0,dividend_amount=0,split_coefficient=1)]
  }
  else if(live==FALSE & (intype=="FX" | intype=="Crypto")) {
    tortn <- inquote[,.(symbol,timestamp,open,high,low,close,adjusted_close=close,volume=0,dividend_amount=0,split_coefficient=1)]
  }
  else if(live==TRUE & (intype=="Equity" | intype=="ETF")) {
    # GLOBAL_QUOTEtortn <- inquote[,.(symbol,timestamp=latestDay,open,high,low,close=price,adjusted_close=price,volume,dividend_amount=0,split_coefficient=1)]
    # REALTIME_BULK_QUOTES
    tortn <- inquote[,.(symbol,timestamp,open,high,low,close=fcoalesce(close,EH_mid),
                  adjusted_close=fcoalesce(close,EH_mid),volume,dividend_amount=0,split_coefficient=1)]
  }
  else if(live==TRUE & (intype=="Index" | intype=="user")) {
    tortn <- data.table()
  }
  else if(live==TRUE & (intype=="FX" | intype=="Crypto")) {
    tortn <- inquote[,.SD[.N]][,.(symbol,timestamp=as.Date(timestamp),open,high,low,close,adjusted_close=close)]
  }
  else {
    message_if_red(TRUE,"epx_fmt_to_hist invalid input combinations (",live,intype)
  }
  return(tortn)
}

# ================================================================================================================
# Manage_epx: DOwnload (or redownload) all relevant data: Only use form withing SHiny
# manage_epx only accepts more than one ticker if called with substitute_data
# mange_eps will download repeatedly before market opens, no real way to avoid it without time of day logic
# 260703:  Splitting price and earnings, and keeping manage_epx as wrapper
# If sub data exists, but sub_earn is null, this will download it automatically
manage_epx <- function(inticker, dtstr,
                       substitute_data=NULL, substitute_symset=NULL, substitute_earn=NULL, substitute_earnest=NULL,
                       addlive=FALSE, force=FALSE, delay=0.1) {
  if(nrow(the_av$tickerlist)<=0) { update_tickerlists() }
  # Get data
  # rtnpx returns list (messge,dta_downloaded).  manage_px also saves to disk if needed
  rtnpx   <- manage_px(inticker,dtstr,substitute_data=substitute_data,substitute_symset=substitute_symset,addlive=addlive,force=force,delay=delay)
  if(is.character(rtnpx) | is.null(rtnpx)) {
    quick_message("Cannot find Data for ",inticker)
    return()
  }
  rtnearn <- manage_earn(rtnpx,substitute_earn=substitute_earn,substitute_earnest=substitute_earnest,delay=delay)
}

# ================================================================================================================
# epx_livepx returns raw list of assets and quotes
# assets must have [symbol, type], outformat in [hist,live]
# Generalized previously, but decided to de-generalize here
livepx_epx <- function(assets,outformat="live") {
  src=EH_mid=chgpct=NULL
  df_list <- list()
  # EQuity|ETF: 0.26ms hist, 0.13ms live
  ts<-Sys.time()
  if( length( tmp_syms <- assets[(type=="Equity" | type=="ETF"),]$symbol)>0)   {
    df_eq <- av_get_pf(tmp_syms,"REALTIME_BULK_QUOTES",melted=FALSE)[,src:="live"]
    setnames(df_eq, s("change_percent;extended_hours_quote;extended_hours_change;extended_hours_change_percent;previous_close"),
             s("chgpct;EH_mid;EH_chg;EH_chgpct;prevclose"),skip_absent=TRUE)
    df_eq <- df_eq[,close:=fcoalesce(EH_mid,close)]
    if(outformat=="hist") {
      df_eq <- df_eq[,timestamp:=as.Date(timestamp)] |> epx_fmt_to_hist("Equity",live=TRUE)
    }
    df_list <- c(df_list,list(df_eq))
  }
  # FX|Cryto 0.34ms hist, 0.2ms live
  if( length( tmp_syms <- assets[(type=="FX" | type=="Crypto"),]$symbol)>0)   {
    df_live_fx <- lapply(tmp_syms, \(x) av_get_pf(x,"CURRENCY_EXCHANGE_RATE",melted=FALSE) |> av_extract_fx(cols="symbol;timestamp;close") )
    df_live_fx <- rbindlist(df_live_fx)[,let(open=close,low=close,high=close,volume=NA_integer_,src="live")]
    if(outformat=="hist") {
      df_live_fx <- df_live_fx[,timestamp:=as.Date(timestamp)] |> epx_fmt_to_hist("FX",live=TRUE)
    }
    df_list <- c(df_list,list(df_live_fx))
  }
  # Index, use manage_epx, then get last value: 0.4/0.6ms
  if( length( tmp_syms <- assets[(type=="Index"),]$symbol)>0)   {
    opx <- lapply(tmp_syms,\(x) manage_epx(x,"-1m::"))
  }
  # All Others: deminimus
  if( length( tmp_syms <- assets[(type=="Index" | type=="user"),]$symbol)>0) {
    df_hist <- the_av$pxd[data.table(symbol=tmp_syms),.SD[.N],on=.(symbol),by=.(symbol), nomatch=NULL]
    if(!(outformat=="hist") & nrow(df_hist)>0) {
      df_hist <-df_hist[,.SD,.SDcols=c("symbol","timestamp","close","open","high","low")][,                                                                                          let(src="hist",timestamp=as.POSIXct(timestamp))]
    }
    df_list <- c(df_list,list(df_hist))
  }
  df_all <- rbindlist(df_list,use.names=TRUE,fill=TRUE)
  if("chgpct" %notin% names(df_all)) { df_all[,chgpct:=NA_real_]}
  return(df_all[])
}


# ------------------------------------------------------------------ INventories
# symset must be given to update names etc of user data in pxinv
get_inv <- function(tickerlist=NULL,override_symset=NULL) {
  matchScore=list_ts=dividend_amount=reportedEPS=horizon=ts=eps_estimate_average=NULL
  if(nrow(the_av$pxinv)<=0) {
    tickerlist <-unique(the_av$pxd$symbol)
  }
  if(is.null(tickerlist)) { #Might want to redo this
    rtnpx = the_av$pxinv[data.table(type=s("Equity;ETF")),on=.(type),nomatch=NULL][,.(symbol,type,currency,name,matchScore,list_ts)]
  }
  else if (is.data.frame(override_symset)) {
    rtnpx = coalesce_DT(override_symset,data.table(type="user",currency="USD",matchScore=1,list_ts=Sys.Date()))
  }
  else {
    rtnpx = form_symset(s(tickerlist),force=TRUE)[,.(symbol,type,currency,name,matchScore,list_ts)]
  }
  thisinv_dta <- the_av$pxd[rtnpx,on=.(symbol)]
  thisinv_div<- thisinv_dta[abs(dividend_amount)>0,.SD[which.max(timestamp),.(div_lastdt=timestamp,div_lastval=dividend_amount)],by=.(symbol)]
  thisinv_px <- thisinv_dta[,.(beg_dt=min(timestamp),end_dt=max(timestamp),age=Sys.Date()-max(timestamp),lastpx=last(adjusted_close),
                           medgap=median(diff(as.numeric(timestamp)))),by=.(symbol,type)]

  earn_past <- data.table(symbol=tickerlist)[,let(lastearn_dt=NA_real_, lastearn_eps=NA_real_)]
  earn_fwd <- data.table(symbol=tickerlist)[,let(earnf_ts=NA_real_,earnf_nextdt=NA_real_,earnf_next=NA_real_)]
  rtnpx_eqonly <- rtnpx[type %in% c("Equity","ETF")]
  if(nrow(the_av$earn)>0 & nrow(rtnpx_eqonly)>0) {
    earn_past <- the_av$earn[rtnpx_eqonly,on=.(symbol)][,.SD[which.max(reportedDate)],by=.(symbol)][,.(symbol,lastearn_dt=reportedDate,lastearn_eps=reportedEPS)]
  }
  if(nrow(the_av$earnest)>0 & nrow(rtnpx_eqonly)>0) {
    earn_fwd <- the_av$earnest[rtnpx_eqonly,on=.(symbol)][horizon=="fiscal quarter",.SD[which.max(date)],by=.(symbol)][,
                      .(symbol,earnf_ts=ts,earnf_nextdt=date,earnf_next=eps_estimate_average)]
  }
  thisinv_id <- rtnpx[,.(symbol,currency,name,matchScore,list_ts)] # Tricky

  thisinv <- Reduce(function(x,y) merge(x,y,by="symbol",all=TRUE),list(thisinv_div,thisinv_px,earn_past,earn_fwd,thisinv_id))
  thisinv[,name:=fcoalesce(name,symbol)]
  setcolorder(thisinv,s("symbol;end_dt;lastearn_dt;earnf_nextdt;earnf_ts;div_lastdt;lastpx;earnf_next;div_lastval"))
  return(thisinv)
}

# ------------------------------------------------------------------ PRICES
#' @importFrom stats median
manage_px <- function(inticker, dtstr, substitute_data=NULL, substitute_symset=NULL, addlive=FALSE, force=FALSE, delay=0.1) {
  symbol=beg_dt=medgap=i.enddt=volume=NULL
  # Determine dates needed
  dtstoget <- gendtstr(dtstr,rtn="list") # Dates to get
  if(nrow(the_av$pxinv)>0 & is.null(substitute_data) & is.null(substitute_symset)) {
    #TO do: IUmplement max age and integrate market hours
    edates <- the_av$pxinv[data.table(symbol=s(inticker)),on=.(symbol),nomatch=NULL]
    if(nrow(edates[!is.na(end_dt),])>0) {  # Some tickers may be added externally without price data.
      earlystarts <- edates[beg_dt>dtstoget[1],]
      if(nrow(earlystarts)>0) {
        force <- TRUE
        message_if(verbosity("all|data"),"av_one_px(",paste0(earlystarts$symbol,collapse=" "),"): Start Date requested earlier than series start, redownloading ")
      }
      dtstoget[1] <- min(edates$end_dt)
    }
  }
  # If exists, then check if data is up to date
  #   if it doesn't exist or is too old, use full download
  # Note that downloads will occur anyway if market has not opened yet, as history only returns up to yeasterday, but we always want up to today
  # ** Could reduce this by adding 1 to max_age_days before market opens

  symset <- form_symset(inticker,force=force)[,let(loadts=Sys.time())][!is.na(type),]
  if( nrow(symset)<=0 ) { return(data.table())}
  tortn <- symset[,.(symbol,type)]
  nbdays = nrow(dtmap[between(DT_ENTRY,dtstoget[1],dtstoget[2])])
  if(nbdays<=(floor(the_av$maxage_px_hrs/24)+1) & !force) { # Always have today (last date) in set
    src <- "Cached"
    tortn <- the_av$pxinv[,.(symbol,minaddt=end_dt,maxadddt=end_dt)][tortn,on=.(symbol)]
    dta <- data.table()
    outmsg <- paste0("Using cached data for: ",dtstoget[1], "::",dtstoget[2])
  }
  else {  # Time Series Externally given or downloaded
    if(is.data.table(substitute_data)) {
      dta <- data.table::copy(substitute_data)
      if("low" %notin% colnames(dta)) {   dta <- dta[,let(open=close,high=close,low=close)]  }
      src <- outmsg <-"userdata"
      tickers <- unique(substitute_data$symbol)
      if(is.data.table(substitute_symset)) {
        check_min_colset(substitute_symset,s("symbol;type;currency;name"))
        symset <- copy(substitute_symset)
      }
      else {
        symset <- form_symset(tickers,force=force,delay=delay)
      }
      symset = symset[data.table(symbol=unique(dta$symbol)), on=.(symbol)] # If subst is a superset
      symset[,let(loadts=Sys.time())]
    }
    else { # DOwnloadable, but one at a time
      if(nrow(symset)<=0) {
          message_if_red(TRUE,"av_one_px(",inticker,") Not Found Anywhere")
          return("ERROR: cannot find ticker")
      }
      tickertype <- symset[1,]$type
      if(tickertype=="user") {
        src <- "userdata"
        lastinv <- the_av$pxinv[symbol==inticker,]
        daysmissing <- as.numeric(dtstoget[2]-lastinv$end_dt)
        message_if_red(verbosity("all|px|imp"),"avs_update(",inticker,") is User data that is  ",daysmissing," days out of date; Update outside of ShinyApp")
        return(tortn[, ':='(minadddt=lastinv$beg_dt, maxadddt=lastinv$end_dt)][])
      }
      else {
        avfun <- epx_get_avfn(tickertype,live=FALSE)
        dta <- av_get_pf(inticker,avfun,outputsize=fifelse(nbdays<=20 & !force,"compact","full"),verbose=FALSE)
        if(nrow(dta)<=0) {
          tortn <-paste0("ERROR: ",inticker," returns no price data")
          message_if_red(verbosity("all|px|imp"),tortn)
          return(tortn)
        }
        dta <- dta |> save_av_data(avfun)
        dta <- epx_fmt_to_hist(dta,tickertype,live=FALSE)
        src <- "downloaded"
      }
      tickers <- c(inticker)
      dta <- dta[,let(ts=Sys.time())]
      dtrg <- lapply(range(dta$timestamp),\(x) format(x,"%Y-%m-%d"))
      tortn = tortn[dta[,.(minadddt=min(timestamp),maxadddt=max(timestamp)),by=.(symbol)],on=.(symbol)]
      outmsg <- paste0(nrow(dta)," rows w/ range ",dtrg[1],"::",dtrg[2]," filling gap of ",nbdays," days (",dtstoget[1], "::",dtstoget[2],")")

    } # Downloaded
  } # DOwnloaded or external
  # Add Live if requested
  if(addlive==TRUE) { # Live date does not change until market opens
    livedta <- livepx_epx(symset,outformat="hist")
    src <- paste0(src,"+live")
    outmsg <- paste0(outmsg, " w/ Live px @ ",format(Sys.time(),"%d-%H:%M%:S"))
    dta <- DTUpsert(dta,livedta,c("symbol","timestamp"),fill=TRUE)
  }
  if(nrow(dta)>0) {
    message_if_green(verbosity("all|px")," >> av_one_px(",inticker," @ ",Sys.time(),"): Last:",paste(dta[timestamp==max(timestamp),][,.(close,volume)],collapse=","))
    the_av$pxd <- DTUpsert(the_av$pxd,dta,c("symbol","timestamp"),fill=TRUE)
    if(nrow(the_av$pxinv)>0) {
      the_av$pxinv[dta[,.(enddt=max(timestamp)),by=.(symbol)],end_dt:=i.enddt,on=.(symbol)]
    } # If not, will get created later
    save_avs_state("fst,the",alt_fst_set="pxd") # New 10/23
  }
  message_if(verbosity("all|px|imp"),"av_one_px(",paste_trunc(tortn$symbol)," @ ",src,") ", outmsg)
  return(tortn)
}

# ------------------------------------------------------------------ EARNINGS
# Assumes price data already downloaded and ticker is in pxinv
#   -- ao call this second!
# todo:  only download earnings when you think you might need to
#' @importFrom purrr map
#' @importFrom lubridate NA_Date_
#' @importFrom progressr handlers
manage_earn <- function(tickerdt, substitute_earn=NULL, substitute_earnest=NULL, delay=0.05) {
  todo=ts=horizon=eps_estimate_average=assetType=NULL
  called_from_console <- as.character(sys.call(-1)[[1]])
  src<-outmsg<-""; rtniv<-data.table()
  if(nrow(tickerdt)<=0) { return() }
  earntickers <- the_av$listings[assetType=="Stock",][tickerdt,on=.(symbol),nomatch=NULL]
  if(nrow(earntickers)<=0) { return() }
  # Kick out bad tickers
  if( length( badtickers <- setdiff(tickerdt$symbol,earntickers$symbol))>0) {
    message_if_red(verbosity(),"Earnings skipping invalid or non-equity tickers: ",paste_trunc(badtickers))
    earntickers <- earntickers[!data.table(symbol=badtickers),on=.(symbol)]
  }
  n_beg <- nrow(earntickers)
  # Determine what we have, but replace anyway if substitutes are given
  if(nrow(the_av$earn)>0 && is.null(substitute_earn) & nrow(earntickers)>0) {
    alreadyhave_earn <-the_av$earn[earntickers,on=.(symbol),nomatch=NULL][,.(age=as.numeric(Sys.Date()-max(ts,na.rm=T))),by=.(symbol)][,
                                      todo:=fcase(age<=the_av$maxage_earn_days,"skip",default="get")][]
    skipped_tickers <- alreadyhave_earn[todo=="skip",]$symbol
    message_if(verbosity("all|px|imp") && length(skipped_tickers)>0,"Earnings Skipping ",length(skipped_tickers), " of ",n_beg," with age<=",the_av$maxage_earn_days)
    earntickers <- earntickers[!data.table(symbol=skipped_tickers),on=.(symbol)]
  }
  if(nrow(the_av$earnest)>0 && is.null(substitute_earnest)  & nrow(earntickers)>0) {
    alreadyhave_earnest <-the_av$earnest[earntickers,on=.(symbol),nomatch=NULL][,.(age=as.numeric(Sys.Date()-max(ts,na.rm=T))),by=.(symbol)][,
                                         todo:=fcase(age<=the_av$maxage_earn_days,"skip",default="get")][]
    skipped_tickers <- alreadyhave_earnest[todo=="skip",]$symbol
    message_if(verbosity("all|px|imp") && length(skipped_tickers)>0,"Earnings Estimates Skipping ",length(skipped_tickers), " of ",n_beg," with age<=",the_av$maxage_earn_days)
    earntickers <- earntickers[!data.table(symbol=skipped_tickers),on=.(symbol)]
  }
  if( nrow(earntickers)>0) {
    earn_past <- earn_fwd <- data.table()
    if(is.data.table(substitute_earn)) {
      src<-"subs earnings"
      earn_past <- copy(substitute_earn)
    }
    if(is.data.table(substitute_earnest)) {
      src<-paste(src, "subs estimates")
      earn_fwd <- copy(substitute_earnest)
    }
    if(src=="") {
      src <- "Downloaded"
      if(called_from_console=="av_add_earn") {
        show_progress <- !shiny::isRunning()
        message_if_red(TRUE,"manage_earn: Progress bars are turned ",fifelse(show_progress,"on","off")," when shiny app is runnning")
        earn_past <-purrr::map(earntickers$symbol, \(x) av_get_pf(x,"EARNINGS",delay=delay) |> av_extract_df("quarterlyEarnings"),.progress=show_progress)
        earn_fwd <- purrr::map(earntickers$symbol, \(x) av_get_pf(x,"EARNINGS_ESTIMATES",delay=delay) |> av_extract_df("estimates"), .progress=show_progress)
      }
      else {
        message("Not Called from Console, no progress")
        earn_past <-purrr::map(earntickers$symbol, \(x) av_get_pf(x,"EARNINGS",delay=delay) |> av_extract_df("quarterlyEarnings"))
        earn_fwd <- purrr::map(earntickers$symbol, \(x) av_get_pf(x,"EARNINGS_ESTIMATES",delay=delay) |> av_extract_df("estimates"))
      }
      earn_past <- rbindlist(earn_past,fill=TRUE)
      earn_fwd <- rbindlist(earn_fwd,fill=TRUE)
    }
    if(!is.null(earn_past) && nrow(earn_past)>0) {
      setkeyv(earn_past,s("symbol;reportedDate;fiscalDateEnding"))
      earn_past <- earn_past[,ts:=Sys.Date()]
      rtninv_past = earn_past[,.(lastearndt=max(reportedDate,na.rm=T)),by=.(symbol)]
      the_av$earn <- DTUpsert(the_av$earn,earn_past,key(earn_past))
      outmsg <- paste0(" adds ",nrow(earn_past), " past")
    }
    else {
      rtniv <- rtninv_past <- earntickers[,.(symbol,lastearndt=lubridate::NA_Date_)]
    }
    if(!is.null(earn_fwd) && nrow(earn_fwd)>0) {
      earn_fwd <- earn_fwd[,ts:=Sys.Date()]
      setkeyv(earn_fwd,s("symbol;date;horizon;ts"))  # Possibly want evolution.
      the_av$earnest <- DTUpsert(the_av$earnest,earn_fwd,key(earn_fwd))
      rtninv_fwd <- earn_fwd[horizon=="fiscal quarter",.SD[which.max(date)],by=.(symbol)][,
                            .(symbol,earnf_ts=ts,earnf_nextdt=date,earnf_next=eps_estimate_average)]
      rtniv =  rtninv_fwd[rtninv_past,on=.(symbol)]
      outmsg <- paste0(outmsg, " adds ",nrow(earn_fwd), " fwd earnings")
    }
    if( grepl("adds",outmsg) ) save_avs_state("the")
    message_if_green(verbosity("all|px"),"earnings(",paste_trunc(earntickers$symbol),") from ",src, outmsg)
    message_if_red(src=="" & verbosity("all|px|imp"),"manage_earn: No tickers to update.  Have they been priced?")
  }
  return(rtniv)
}

redownload_all <- function() {
  u1=lapply(the_av$pxinv$symbol,\(x) manage_epx(x,"-30y::",force=TRUE))
  save_avs_state("px",msg="redownload_px")
  save_avs_state("asset",msg="redownload_asset")
}


#' @noRd
restore_avs_state <- function(todo="all",skip=FALSE,msg="",lazyloadnames="") {
  pxinv=vartype=var=allnonfst=NULL
  if(skip) { return() }
  # defaults and non-fst datasets
  if(grepl("all|constants",todo) & file.exists(the_av$constants_fn)) {
    load(the_av$constants_fn, envir=the_av)
  }
  if(!("fn_list" %in% names(the_av))) {
    message_if_red(TRUE,"NOTE: AVS state appears new and/or reset.  Skipping all other data restore operations, and run av_runShiny to start")
    return()
  }
  if(grepl("all|inv",todo) & file.exists(the_av$fn_list[["nonfst"]] %||% "returnfalse")) {
    list_names <- names(grepv(".RD", the_av$fn_list, ignore.case=TRUE))
    lapply(setdiff(list_names,"nonfst"), \(x) { load(the_av$fn_list[[x]],envir=the_av) })
    load(the_av$fn_list[["nonfst"]]) # loads allnonfst
    lapply(names(allnonfst),\(x) assign(x,allnonfst[[x]],envir=the_av))
  }
  if(grepl("all|px",todo)) {
    fst_names <- names(grepv("fst$", the_av$fn_list))
    fst_names <- setdiff(fst_names,s(avsd$defaults[var=="fn_list_lazy",]$value_str))
    rtn <- lapply(fst_names, \(x)
      if( file.exists( the_av$fn_list[[x]] )) {
          assign(x, fst::read_fst(the_av$fn_list[[x]], as.data.table=TRUE), envir=the_av) # pxd, earn to fst
    })
  }
  if(grepl("lazy",todo)) { # If not valid name, just ignore
    valid_lazy_names <- s(avsd$defaults[var=="fn_list_lazy",]$value_str)
    if(length(s(lazyloadnames))<=0) { lazyloadnames <- valid_lazy_names }
    message_if_green(verbosity("all|state"),"restore_avs_state restoring lazy loaded datasets ",s(lazyloadnames))
    rtn <- lapply(intersect(s(lazyloadnames),valid_lazy_names),  \(x) {
      if(file.exists(the_av$fn_list[[x]])) {
        assign(x, fst::read_fst(the_av$fn_list[[x]], as.data.table=TRUE), envir=the_av) # pxd, earn to fst
      }
      else {
        message_if_red(TRUE,"restore_avs_state Trying to restore nonexistent file: ",x,".  Make sure to run data collection.")
      }
    })
  }
  if(nchar(the_av$av_dump_dir %||% "")>0) {
    avdatafn <- paste0(the_av$av_dump_dir,"/av_download.RD")
    if(grepl("all|capture",todo) & file.exists(avdatafn)) {
      message_if_green(verbosity("all|capture"),"Loading cumulative capture data from ",avdatafn)
      load(avdatafn,envir=the_av)
    }
  }
  message_if_green(verbosity("all|state"),"Restored state (",todo,") from ",the_av$cachedir, " ",msg)
  return(NULL)
}

# =========================================================
# save_avs_state:
# in separate fst: eleemts in fn_list
# in nonfst.Rd : All other data.tables.  Some along for the ride
# in constants: All non-data.tables in the_av
# =========================================================

#' @importFrom stats setNames
#' @importFrom data.table fcoalesce
save_avs_state <- function(todo="all",msg="", alt_fst_set=NULL, ts_update=TRUE) {
  classtype=rtn=vartype=var=NULL
  shortmsg <- ""
  # Price and earnings in one fst file, everythign else in inventory file
  fst_names <- alt_fst_set %||% setdiff( names(the_av$fn_list), "nonfst")
  nonfst_names <-  dump_state()[classtype=="data.table" & !(nm %in% fst_names),]$nm
  # All data in fst files
  if(grepl("all|px|fst",todo)) {
    # Skip this if data is coming from OUTSIDE the app.  Login on command run will then reload the data
    if(ts_update) {
      the_av$inv_fn_ts <- as.POSIXct( file.info(the_av$fn_list[["nonfst"]])$mtime) # NO need to reload again...
    }
    fst_names <- intersect(fst_names,dump_state()[classtype=="data.table",]$nm) # Skip lazy loads if not there
    rtn <- lapply(fst_names, \(x) {
      fst::write_fst(get(x,envir=the_av),the_av$fn_list[[x]],compress=20) # pxd, earn to fst
    })
    shortmsg <- paste(shortmsg," fst ")
  }
  # All larger data.tables in separate files, All smaller data.tables in one file, all must be specified in constants
  if(grepl("all|nonpx",todo)) {
    list_names <- intersect(s(avsd$defaults[var=="fn_list_rds",]$value_str),dump_state()[classtype=="list",]$nm)
    rtn <- lapply(list_names, \(x) { save(list=x,envir=the_av,file=the_av$fn_list[[x]])  })
    allnonfst <- setNames(lapply(nonfst_names,\(x) get(x,envir=the_av)), nonfst_names) # So we save a few extra things
    save(allnonfst,file=the_av$fn_list[["nonfst"]])
    shortmsg <- paste(shortmsg,"nonfst")
  }
  if(grepl("all|the",todo)) {
    unames <- setdiff(names(the_av),union(fst_names,nonfst_names))
    nottosave <- s(avsd$defaults[data.table(var=s("fn_list_rds;fn_list_nosave")),on=.(var)]$value_str)
    unames <- setdiff(unames,nottosave)
    # eqoptinv may want to put in a different file.
    #sizes <- vapply(unames, function(o) as.numeric(object.size(get(o,envir=the_av))), numeric(1))
    #sizes <- data.frame(name = names(sizes), MB = round(sizes / 1024^2, 2))
    save(list=unames,envir=the_av,file=the_av$constants_fn)
    shortmsg <- paste(shortmsg,"const")
  }
  msg_out <- paste0("Save State (",todo,") or (",shortmsg,") from '",msg,"' at ",format(Sys.time(),"%d-%H:%M%:S"))
  message_if_green(verbosity("all|state"),msg_out)
  return(msg_out)
}


# =========================================================
# save_av_data:  Capture all outputs from alphavantage calls, possibly keyed appropriately
# capture_av_what
# cumulative: Add to data
# May need ot use fst if this gets too big

#   selectInput(inputId="capture_av_what",label="CaptureAVData",c("none","pricesonly","noprices","all"),multiple=FALSE),
#   selectInput(inputId="capture_av_update",label="Update or Cumulative",c("update","cum"),multiple=FALSE),
#   checkboxInput(inputId="cleanonstart","Clean Capture files on startup",value=the_av$cleanonstart)


save_av_data <- function(indta, in_av_fun) {
  av_download=skipreason=NULL
  avdatafn <- paste0(the_av$av_dump_dir,"/av_download.RD")
  dtakeys <- s(av_funcmap[av_fn==in_av_fun,.SD[1]]$savekey)
  # REDRUM capture files no matter what
  if(in_av_fun=="KILL") {
    if(file.exists(avdatafn)) {
      if(exists("av_download",envir=the_av)) { the_av$av_download<-list() }
      suppressWarnings(file.remove(avdatafn))
      message_if_red(TRUE,"save_av_data: Removing  capture file", avdatafn)
    }
    return()
  }
  # Do we need to do this?
  skipreason <- fcase(is.null(the_av$av_dump_dir) || the_av$av_dump_dir=="", "no Dump Directory",
                      the_av$capture_av_what=="none", "captured turned off",
                      nrow(indta)<=0, "no data to save",
                      length(dtakeys)<=0, "No save keys specified",
                      default=""
                      )
  if(nchar(skipreason)>0 & !(skipreason=="none")) {
    return(indta)
  }
  # Special events
  # Is Valid FUnciton
  if(!(in_av_fun %in% av_funcmap$av_fn || in_av_fun=="savenow")) {
    message_if_red(verbosity("all|imp"),"save_av_data: Invalid function name: ",in_av_fun, " must be valid AV call")
    return(indta)
  }
  is_price_data <-  grepl("TIME_SERIES|FX_DAILY|DIGITAL_CURRENCY",in_av_fun)
  # No technical analysis
  if(av_funcmap[av_fn==in_av_fun,.SD[1]]$category=="ta") {
    message_if_red(verbosity("all|ta"),"save_av_data: Technical analysis data",in_av_fun, " not saved")
    return(indta)
  }
  cpy_indta <- copy(indta)[,let(load_ts=Sys.time())]  # Need to copy in case colnames are changed susequent to call
  # Determine if we're saving
  savingcode <-
    fcase(the_av$capture_av_what %chin% c("pricesonly") & is_price_data==TRUE, "timeseries",
          the_av$capture_av_what %chin% c("noprices") & is_price_data==FALSE, "other",
          the_av$capture_av_what %chin% c("all"), "all",
          default=""
    )

  if(nchar(savingcode)>0 & nrow(cpy_indta)>0) {
    if(!exists("av_download",envir=the_av) & file.exists(avdatafn)) {
      message_if_green(verbosity("all|cap"),"Loading cumulative capture data from ",avdatafn)
      load(avdatafn,envir=the_av)
    }
    the_av$av_download[[in_av_fun]] <- the_av$av_download[[in_av_fun]] %||% data.table()
    if(the_av$capture_av_update=="cum") {
      the_av$av_download[[in_av_fun]] <- rbindlist(list(the_av$av_download[[in_av_fun]], cpy_indta),fill=TRUE)
      message_if_green(verbosity("all|cap"),"ADD ",nrow(cpy_indta), " ", savingcode, " rows to ",avdatafn)
    }
    else {  # Update
      the_av$av_download[[in_av_fun]] <- DTUpsert(the_av$av_download[[in_av_fun]], cpy_indta, dtakeys)
      message_if_green(verbosity("all|cap"),"UPSERT ",nrow(cpy_indta), " rows ", savingcode, " to ",avdatafn)
    }
  }

  if ("SaveEveryAVCall" %in% the_av$capture_av_save || "SaveNowOnOptUpdate" %in% the_av$capture_av_save) {
    save(av_download,file=avdatafn,envir=the_av)
    message_if_green(verbosity("all|cap"),"Saving results of ",in_av_fun," call  to ",avdatafn, " now at ",
                     file.info(avdatafn)$size/1000, "kB")
    if("SaveNowOnOptUpdate" %in% the_av$capture_av_save) {
      the_av$capture_av_save <- setdiff(the_av$capture_av_save,"SaveNowOnOptUpdate")
    }
  }
  return(indta)
}

# Database helpers

check_min_colset <- function(indta,colsneeded) {
  if( length(intersect(colsneeded,names(indta))) <length(colsneeded) ) {
    stop(paste0("ERROR: Need at minimum columns ",paste0(colsneeded,collapse=" "), " to continue"))
  }
}

kill_symbol <- function(inticker) {
  the_av$pxd <- the_av$pxd[!(symbol==inticker),]
  the_av$pxinv <- the_av$pxinv[!(symbol==inticker),]
  the_av$earn <- the_av$earn[!(symbol==inticker),]
  the_av$earnest <- the_av$earnest[!(symbol==inticker),]
  message_if_red(TRUE,"Removed ",inticker," from price database")
  save_avs_state("all,nonpx",msg=" Ttticker RRREdrum")
}

kill_userdata <-function() {
  tickerset <- the_av$pxinv[type=="user",]$symbol
  oo<-sapply(tickerset,\(x) kill_symbol(x))
}



