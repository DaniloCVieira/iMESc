# Anonymous usage statistics: on by default, documented in the help and the README, announced
# once in the R console, and turned off in Home > Version (no question when the app opens).
# A random ID is created on the first run and kept in the R user folder of iMESc
# (tools::R_user_dir), so it survives new downloads of the app: each installation counts once.
# While on, iMESc sends one request per run to the GoatCounter counter of iMESc:
#   /install  once, on the first run
#   /run      once per run (per R process)
# The request carries the random ID (title), the iMESc version and the operating system
# (user agent); GoatCounter derives the country/region from the connection and does not
# store the IP address. No data, file names or analysis results are ever sent.
# Never sent from a git clone (development: the author's and contributors' runs are not counted),
# on a server (Shiny Server/shinyapps, where all users share one installation), in Docker (each
# container would get a new ID) or when the environment variable IMESC_NO_STATS is set. runGitHub and the ZIP download have no .git folder.
usage_stats_url<-"https://imesc.goatcounter.com/count"

usage_stats_file<-function(){
  file.path(tools::R_user_dir("iMESc","config"),"usage_stats.rds")
}

usage_stats_disabled<-function(){
  dir.exists(".git")||file.exists("/.dockerenv")||nzchar(Sys.getenv("IMESC_NO_STATS"))||nzchar(Sys.getenv("SHINY_PORT"))
}

# state: id (random), consent (TRUE = on, the default; FALSE = turned off), pending (runs not sent: offline)
usage_stats_read<-function(){
  f<-usage_stats_file()
  st<-if(file.exists(f)) try(readRDS(f),silent=TRUE) else NULL
  if(inherits(st,"try-error")||!is.list(st)||is.null(st$id)){
    st<-list(id=paste(sample(c(0:9,letters[1:6]),16,replace=TRUE),collapse=""),consent=TRUE,pending=0)
  }
  st
}

usage_stats_write<-function(st){
  try({
    dir.create(dirname(usage_stats_file()),recursive=TRUE,showWarnings=FALSE)
    saveRDS(st,usage_stats_file())
  },silent=TRUE)
}

usage_stats_os<-function(){
  s<-Sys.info()[["sysname"]]
  if(identical(s,"Windows")) return("Windows NT 10.0; Win64; x64")
  if(identical(s,"Darwin")) return("Macintosh; Mac OS X")
  if(identical(s,"Linux")) return("X11; Linux x86_64")
  s
}

# one request; TRUE when the counter answered. Fails silently (offline, firewall, timeout).
usage_stats_hit<-function(path,id){
  u<-paste0(usage_stats_url,"?p=",utils::URLencode(path,reserved=TRUE),"&t=",id,
            "&rnd=",paste(sample(letters,8,replace=TRUE),collapse=""))
  tf<-tempfile()
  old<-options(timeout=3)
  on.exit({options(old); unlink(tf)})
  ok<-try(utils::download.file(u,tf,method="libcurl",quiet=TRUE,mode="wb",
                               headers=c("User-Agent"=paste0("iMESc/",version," (",usage_stats_os(),")"))),silent=TRUE)
  identical(ok,0L)
}

# called once per run; runs not sent before (offline) are sent now
usage_stats_send<-function(){
  if(usage_stats_disabled()) return(invisible(FALSE))
  st<-usage_stats_read()
  if(isFALSE(st$consent)) return(invisible(FALSE))
  first<-!isTRUE(st$installed)
  if(first){
    st$installed<-TRUE
    message("iMESc sends anonymous usage statistics (a random ID, the iMESc version, the operating system and the country/region; never your data). To turn them off: Home > Version.")
  }
  if(first&&!usage_stats_hit("/install",st$id)){
    st$pending_install<-TRUE
  } else if(isTRUE(st$pending_install)&&usage_stats_hit("/install",st$id)){
    st$pending_install<-NULL
  }
  n<-1+min(st$pending%||%0,50)
  sent<-0
  for(i in seq_len(n)){
    if(!usage_stats_hit("/run",st$id)) break
    sent<-sent+1
  }
  st$pending<-n-sent
  usage_stats_write(st)
  invisible(sent>0)
}

usage_stats_set_consent<-function(consent){
  st<-usage_stats_read()
  st$consent<-consent
  usage_stats_write(st)
}

usage_stats_text<-"To measure how much iMESc is used, each run sends anonymous usage statistics: a random ID created on this computer, the iMESc version, the operating system and the country/region of the connection. Your data, files and results are never sent, and the IP address is not stored."
