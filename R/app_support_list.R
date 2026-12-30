
# ==========================================================================================================
# APP functions
# ==========================================================================================================

#' Display a user message in the av_runShiny app
#'
#' @title avsh_quick_message
#' @description Displays a message underneath an input box
#' @param this_message (default "")  A text message to  be used. If empty string, the current message is cleared.
#' @param eval (default TRUE) OPtional parameter to suppress execution.
#' @param color Optional text color
#' @returns logical value of `eval`
#' @export
avsh_quick_message <- function(this_message,eval=TRUE,color="#1f78b4") {
  if(eval) {  the_av$user_feedback <- this_message }
}

# Not working, plan B
quick_message <- function(this_message="",eval=TRUE,color="#1f78b4",wh="msg", session = shiny::getDefaultReactiveDomain()) {
  shinyFeedback::hideFeedback(inputId=wh, session=session)
  if(nchar(this_message)>0 & eval==TRUE) {
    the_av$user_feedback <- this_message
    #this_message <- paste0("<small>",this_message,"</small>")
    shinyFeedback::showFeedback(inputId=wh, text=this_message,color=color)
  }
  return(eval)
}

#' Copy data to clipboard
#'
#' @title avsh_clipboard
#' @description Copies a data.frame to the clipboard, with a status message if relevant
#' @param x A `data.frame` or equivalent.
#' @param title String to add to a message printed if relevant
#' @returns Nothing
#' @import clipr
#' @export
avsh_clipboard <- function(x,title="") {
  if(grepl("data2clipboard",the_av$logopts)) {
    write_clip(as.data.frame(x))
    message_if_green(verbosity(),"to Clipboard: ",title," w/ ",nrow(x)," rows")
    quick_message("Data copied to Clipboad")
  }
}

#' Set an av_runShiny Tab Title
#'
#' @title avsh_set_tabtitle
#' @description Sets the title for the Details tab
#' @param newtext (default"DETAIL") What to name the tab as
#' @param tabnm (default "detail") inputID of relevant tab
#' @param makefocus (default: TRUE) Upon setting the tab title, select the tab.
#' @returns Nothing
#' @importFrom shinyjs runjs
#' @export
avsh_set_tabtitle <- function(newtext="DETAIL",tabnm="detail",makefocus=TRUE) {
  shpf <- sprintf('$(\'#inTabset li a[data-value="%s"]\').text("%s");',tabnm,newtext)
  if(makefocus==TRUE) av_set_defaults("starttab",tabnm)
  shinyjs::runjs(shpf)
}

#' Return av_runShiny data and states
#'
#' @name av_state_interface
#' @title av_state_interface
#' @description retrieves internal data state of [av_runShiny()]
#' `dump_state(typegrep="*")`
#' `dump_inv(invgrep="*")`
#' `dump_assetgroups()`
#' `dump_captured(todo="byfunction")`
#' `dump_userkeys(inkey=NULL)`
#' `av_shiny_px()`
#' @param stategrep : Grep string for internal state parameters, either a class or a name
#' @param todo : One of c("byfunction","pxhist",any av function name)
#' @param invgrep : A regular expression string
#' @param inkey : If specified, key value for `inkey` as string.
#' @param trunc_length : (default: 35)  Maximumlength of character values returned.
#' @returns data.table with desired data.
#' @seealso [av_runShiny()]
#' @examples
#' \dontrun{
#' `dump_state()`
#' `dump_inv()`
#' `dump_av_funcs()`
#' `dump_assetgroups()`
#' `dump_captured(todo="byfunction")`
#' }
#' @export
dump_state <- function(stategrep="*", trunc_length=35) {
  classtype=nm=NULL
  outdump<-data.table()
  for (x in ls(envir=the_av)) {
    toget <- get(x,envir=the_av)
    type <- class(toget)
    if(any(grepl(stategrep,type)) | grepl(stategrep,x,ignore.case=TRUE)) {
      if("data.frame" %in% type) {
        toget<-paste0("<<data.table>> with ",sprintf("%8d",nrow(toget)), " rows")
      }
      if("list" %in% type) {
        toget<-paste0("<<list>> with ",length(toget), " items")
      }
      if("POSIXct" %in% type) { # KILLER
        toget<-as.character(toget)
      }
      if("character" %in% type) {
        toget <- paste0(substr(toget,1,trunc_length),fifelse(nchar(toget)>trunc_length,"...",""))
      }
      outdump<-rbindlist(list(outdump,data.table(nm=x,classtype=type[1], toget=toget)),ignore.attr=TRUE,fill=TRUE)
    }
  }
  # Comment out after creating vignettes
  #-------------------
  return(outdump[order(classtype,nm)])
}

#'
#' @rdname av_state_interface
#' @export
dump_inv <- function(invgrep="*") {
  if(invgrep=="opt" & "eqoptinv" %in% names(the_av)) {
    return(the_av$eqoptinv$inv)
  }
  if("des" %in% names(the_av)) {
    if( invgrep=="inv" ) {
      return( the_av$listings[the_av$des[,.(nlines=.N), by=.(symbol)], on=.(symbol)] )
    }
    if( invgrep=="invmissing" ) {
      return( the_av$des[,.(nlines=.N), by=.(symbol)][the_av$listings, on=.(symbol)] )
    }
  }
  return(the_av$pxinv[grepl(invgrep,symbol,ignore.case=TRUE),][order(-end_dt)])
}

#'
#' @rdname av_state_interface
#' @export
dump_assetgroups <- function() {
  return(the_av$assetgroups[,.(tickers=paste0(.SD$ticker,collapse=" ")), by=.(listnm)])
}

#'
#' @rdname av_state_interface
#' @export
dump_av_funcs <- function() {
  return(the_av$avsh_funcs)
}

#'
#' @rdname av_state_interface
#' @export
dump_userkeys <- function(inkey=NULL) {
  valname=NULL
  tortn <- the_av$userkeys
  if(is.character(inkey)) {
    tortn <- NULL
    udt <- the_av$userkeys[valname==inkey,]$value
    if(length(udt)>0) tortn <- udt
  }
  return(tortn)
}

#'
#' @rdname av_state_interface
#' @export
dump_captured <- function(todo="byfunction") {
  nr=fn=load_ts=NULL
  if(is.null(the_av$av_download)) { return("No Data downloaded")}
  if(todo=="byfunction") {
    rtn <- data.table(fn=names(the_av$av_download))[,nr:=nrow(the_av$av_download[[fn]]), by=.I][]
  }
  if(todo=="pxhist" & "TIME_SERIES_DAILY_ADJUSTED" %in% names(the_av$av_download)) {
    rtn <- the_av$av_download[["TIME_SERIES_DAILY_ADJUSTED"]][,
                                                              .(lastpx=last(close), lastts=max(load_ts), mindate=min(timestamp), maxdate=max(timestamp)), by=.(symbol)]
  }
  if(todo %in% names(the_av$av_download)) {
    tkeys <- setdiff(key(the_av$av_download[[todo]]),s("contractID;timestamp;timestamp"))
    rtn <- the_av$av_download[[todo]][,.(n=.N,lastts=max(load_ts)),by=tkeys]
  }
  return( rtn )
}


toggle_llm <- function(llm_on=FALSE) {
  if(llm_on==TRUE) {
    the_av$logopts = paste0(union(s(the_av$logopts),"useLLM"),collapse=";")
    message_if_red(TRUE,"LLM Available on restart")
  }
  else {
    the_av$logopts = paste0(setdiff(s(the_av$logopts),"useLLM"),collapse=";")
    message_if_red(TRUE,"LLM Turned off on Restart")
  }
  save_avs_state("the",msg="toggle_llm")
}
