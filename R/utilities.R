# =======================================================================================================
#' av_runShiny utilities
#'
#' @name message_if
#' @description Prints message if condition met
#' @param reallydothis Condition to be met
#' @param ... Additional items to be passed to `message`
#'
message_if <- function(reallydothis,...) {  if(reallydothis) { message(...) }; reallydothis }
message_if_red <- function(reallydothis,...) {  if(reallydothis) { message("\033[31m",...,"\033[0m") }; reallydothis }
message_if_green <- function(reallydothis,...) {  if(reallydothis) { message("\033[32m",...,"\033[0m") }; reallydothis }

#' @noRd
s<-function(x,sep=";",fixed=NULL,rtn=NULL,pad=0) {
    if(is.null(x) || is.logical(x)) { return(x) }
    y=unlist(strsplit(x,sep,fixed=fixed %||% nchar(sep)==1))
    if(pad>0) { y<-c(y,rep("",pad)) }
    if(is.numeric(rtn)) { if(length(y)>=rtn) { y=y[rtn] } }
    return(y)
}

#' @noRd
#' @importFrom utils head
paste_trunc <- function(x,nlen=10) {
  return(paste(paste(head(x,nlen),collapse=" ",sep=" "),fifelse(length(x)>nlen,"...","")))
}



#' @noRd
find_col_bytype <- function(indt,typeoffn,firstonly=TRUE,takeout=NA_character_) {
    rtn <- names(indt)[sapply(indt, typeoffn)]
    if(length(rtn)==0) { return(NULL)}
    rtn=setdiff(rtn,takeout)
    if(firstonly) return (rtn[1])
    else return(rtn)
}

# =======================================================================================================
#' data table utilities
#' @noRd
DTappend <- function(indta,newdta) { data.table::rbindlist(list(indta,newdta),use.names=TRUE,fill=TRUE) }
DTUpsert<-function(a,b,keys, fill=FALSE,verbose="",replaceifbempty=NULL) { # DT kind of tough to use this replaces old data
  if(!data.table::is.data.table(b)) {   b<- data.table::data.table(b) }
  if (is.character(a)) { aandb <- b }
  else if(nrow(a)<=0) { aandb <- b }
  else if(nrow(b)<=0 | length(setdiff(keys,colnames(b)))>0) {
    if( is.data.table(replaceifbempty) ) { aandb <- replaceifbempty }
    else { aandb <-a }
  }
  else {
    data.table::setkeyv(a,keys)
    data.table::setkeyv(b,keys)
    aandb<- data.table::rbindlist(list(a[!b],b),use.names=TRUE,fill=fill)
    if(nchar(verbose)>1) { message("DTUpsert(",verbose,"): adds ",nrow(b)," rows, now ",nrow(aandb)) }
    if(  any(grepl(".x",colnames(aandb),fixed=TRUE)) ) {
      stop(" ERORR Multiple cols in DTUpsert: ",paste0(colnames(aandb),collapse=","))
    }
  }
  data.table::setkeyv(aandb,keys)
  return(aandb)
}

#' @noRd
coalesce_DT<-function(DT1,DT2) { # Adds columns as necessary, either row by row or single row
  `.` <- jrep <- NULL
  if (!(nrow(DT2)==1 | nrow(DT1)==nrow(DT2))) {
    stop("coalesce_dt incompatile sizes")
  }
  DT1cols <- colnames(DT1)
  DT2 <-data.table::copy(DT2)[,let(jrep=.I)]
  DT2 <- DT2[,.SD,.SDcols=setdiff(colnames(DT2),colnames(DT1))]  # Should always include jrep
  DT1 <-data.table::copy(DT1)[,let(jrep=seq(1,nrow(DT2)))]
  DT3 <- DT2[DT1,on=.(jrep)][,let(jrep=NULL)]
  setcolorder(DT3,DT1cols)
  return(DT3[])
}

#' @noRd
coalesce_DT_byentry<-function(DT1,DT2) { # Adds columns as necessary, either row by row or single row
  `.` <- jrep <- NULL
  if (!(nrow(DT2)==1 | nrow(DT1)==nrow(DT2))) {
    stop("coalesce_DT_byentry incompatible sizes, either DT2 must be 1 row or nrow(DT1) rows")
  }
  DT1cols <- colnames(DT1)
  DT2cols <- colnames(DT2)
  DTcommoncols <- intersect(DT1cols,DT2cols)
  DTfinalcols <- setdiff(union(DT1cols,DT2cols),c("jrep"))
  DT1copy <- data.table::copy(DT1)
  DT3 <-  data.table::merge.data.table(DT1copy[,let(jrep=seq(1,nrow(DT2)))],DT2[,let(jrep=.I)],by=c("jrep"))
  DT3 <- DT3[,(DTcommoncols):=lapply(DTcommoncols, \(x) data.table::fcoalesce(.SD[[paste0(x,".x")]],.SD[[paste0(x,".y")]])), by=.(jrep)] # Common columns
  DT3 <- DT3[,.SD,.SDcols=DTfinalcols]
  return(DT3[])
}

#' @noRd
partition_path <- function(base_path, keys) {
  # keys: named vector, e.g. c(symbol = "AAPL", year = "2024")
  segments <- paste0(names(keys), "=", keys)
  do.call(file.path, as.list(c(base_path, segments)))
}

#' @noRd
#' @importFrom arrow open_dataset write_dataset
#' @importFrom dplyr filter collect
#' @importFrom purrr imap
upsert_DT_arrow <- function(new_data, part_path, dst=NULL, partition_keys="symbol", dt_keys = NULL, use_progress_bar=TRUE) {
  imap=NULL
  key_combos <- unique(new_data[, .SD, .SDcols=partition_keys]) # unique combinations of partition key values present in new_data
  all_keys <- union(partition_keys, dt_keys)
  if(use_progress_bar) {
    pb <- progress::progress_bar$new(format = "arrow upsert:  [:bar] :percent [:elapsed]", total = nrow(key_combos), clear = FALSE, width= 60)
  }
  for (i in seq_len(nrow(key_combos))) {
    vals <- as.list(key_combos[i])
    expanded_part_path <- partition_path(part_path, unlist(vals))
    # build filter expr for this combo: key1 == val1 & key2 == val2 ... Yeah, I cheated
    exprs <- purrr::imap(vals, ~ expr(.data[[.y]] == !!.x))
    if (dir.exists(expanded_part_path)) {
      if(is.null(dst)) { dst <- arrow::open_dataset(part_path,format = "parquet", partitioning=partition_keys) }
      existing <- dst |> dplyr::filter(!!!exprs) |> dplyr::collect() |> as.data.table()
      new_rows <- new_data[key_combos[i], on = partition_keys]
      merged <- rbindlist(list(existing, new_rows), fill = TRUE)
      setkeyv(merged, all_keys)  # extend with a row-id/date col if needed for true uniqueness
      merged <- unique(merged, by = all_keys, fromLast = TRUE) # New
    } else {
      merged <- new_data[key_combos[i], on = partition_keys]
    }
    setorderv(merged, all_keys)
    #arrow::write_dataset(merged, expanded_part_path, partition=partition_keys, format = "parquet", existing_data_behavior = "delete_matching" )
    arrow::write_dataset(merged, expanded_part_path, format = "parquet", existing_data_behavior = "delete_matching" )
    if(use_progress_bar) { pb$tick() }
  }
  setkeyv(new_data, union(partition_keys, dt_keys))
  if(use_progress_bar) { pb$terminate() }
  return(new_data)
  # Must reopen ds to refresh
}


#  CAnt get this oto work from within shiny app
#' @noRd
#' @importFrom purrr map2
lineAssign<-function(xline) {
  if("data.table" %in% class(xline)) {
    if(nrow(xline)>1) message("lineAssign cannot assigm more than oneline")
    aaa1 <- purrr::map2(names(as.list(xline[1,])),as.list(xline[1,]), function(x,y){assign(x,y,envir=sys.frame(1))})
  }
  if("list" %in% class(xline)) {
    aaa1<-lapply(names(xline),\(x) {  assign(x,xline[[x]],envir=sys.frame(1))})
  }
}

#' @noRd
print_time <- function(timelist,startnm,endnm,msg="") {
  timediff <- round(difftime(timelist[[endnm]],timelist[[startnm]],units="secs"),2)
  if(all(c(startnm,endnm) %in% names(timelist))) {
    return(ifelse(nchar(msg)>1,paste0(msg, ":",timediff),timediff))
  }
}


#' @noRd
conv_textstr_dt <- function(instr=NULL,indt=NULL, hidevals=FALSE) {
  valname=NULL
  if(hidevals==TRUE) {
    return("Set hidepw to OFF to Edit")
  }
  if(is.character(instr) && nchar(instr)>0) {
    s_instr <- s(instr,sep="\n")
    return( data.table(valname=sapply(s_instr,\(x) s(x,sep=",")[[1]]), value=sapply(s_instr,\(x) s(x,sep=",")[[2]])) )
  }
  if( is.data.frame(indt) ) {
    #indtcp <- copy(indt)[,.(ostr=paste0(valname,",",fifelse(hidevals==TRUE & !(value=="notset"),"<redacted>",value)))]
    indtcp <- copy(indt)[,.(ostr=paste0(valname,",",value))]
    return( paste0(indtcp$ostr,collapse="\n") )
  }
}


sAssign<-function(x,...) { cAssign(x,copytodisk=TRUE,pframe=4,...)}
#' @noRd
#' @importFrom fst write.fst
cAssign<-function(x,dbg=TRUE,silent=FALSE,copytodisk=FALSE,copysilent=FALSE,trace=FALSE,dpath="c:\\t",dbgkey="zz",suffix="",
                  envir=.GlobalEnv, skipsaveiftoday=FALSE, nbig=10000,title="",usefst=TRUE,pframe=3,tmp=F) {
  #if(nchar(title)>1) { message("cAssign ---------------------------------------: ",title) }
  newfilename=""
  if(!is.character(x)) { stop("cAssign x must be character string for a variable name, not the actual variable..") }
  if(tmp || dpath=="t") { dpath="c:/t/" }
  if(copytodisk | copysilent) { silent=TRUE } # eliminated redundancy
  reallydoingthis = (dbgkey=="zz" & dbg) | !(mget(dbgkey,envir = parent.frame(n=4),ifnotfound="notfound")=="notfound")
  if(reallydoingthis) {
    if(x=="all") { x=paste0(ls(envir=sys.frame(-1)),collapse=";") }
    x=unlist(strsplit(x,";")[[1]])
    ppp=lapply(x,function(y){
      if(exists(y,envir=parent.frame(n=pframe))) {
        cadtmp=get(y,pos=parent.frame(n=pframe))
        if(nchar(suffix)>0) {
          ynew = paste0(y,"_",suffix)
          ymessage = sprintf("%10s as %10s",y,ynew)
        }
        else{
          ynew=y
          ymessage = sprintf("%10s",y)
        }
        if(!silent) {
          thistrace=ifelse(trace,try(traceback(max.lines=1),silent=T),"--notrace--")
          message("Assigning: ",ymessage, "(",paste(dim(cadtmp),collapse=";"),") ",paste(class(cadtmp),collapse=";"), " from ",tail(thistrace,1),">",title); }
        assign(ynew,cadtmp,envir=envir)}
      else {
        if(!silent) { print(paste("cAssign: CANNOT FIND ",y)) } }
    } )
  }
  if(copytodisk) {
    ppp=lapply(x,function(y){
      fname=paste0(dpath,"/",y,".RD")
      splitmsg=""
      if(skipsaveiftoday & as.Date(file.info(fname)[['mtime']]) >= Sys.Date()) {
        if(!copysilent) { message("skipping save, already saved for today...") }
      }
      else {
        if(usefst) {
          cadtmp=get(y,pos=parent.frame(n=pframe))
          if("list" %in% class(cadtmp)) {
            listonames = c(names(cadtmp),paste0("A",1:length(cadtmp)))[1:length(cadtmp)]
            for(i in 1:length(listonames)) {
              if("data.frame" %in% class(cadtmp[[i]]) && nrow(cadtmp[[i]])>=nbig) {
                splitmsg=paste0("(fst:",listonames[[i]],")")
                newfilename=paste0(y,"_",listonames[[i]],".fst")
                write.fst(cadtmp[[i]], paste0(dpath,"/",newfilename),compress=20)
                cadtmp[[i]]=newfilename
              }
            }
          }
          if("data.frame" %in% class(cadtmp)) {
            if(nrow(cadtmp)>=nbig) {
              newfilename=paste0(y,".fst")
              write.fst(cadtmp, paste0(dpath,"/",newfilename),compress=20)
              splitmsg = "(as fst)"
              cadtmp=newfilename
            }
          }
          e1<-new.env()
          assign(y,cadtmp,envir=e1)
          save(list=c(y),envir=e1,file=fname)
        }
        else {
          save(list=c(y),file=fname)  }
        if(!copysilent) { message("GlobalAssign and Saving ", y, " ",splitmsg," (filesize:",file.size(fname),") to file:",fname, ",",newfilename) }
      }
    })
  }
}





