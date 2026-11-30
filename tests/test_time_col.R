# Temporal column of the temporal tools: a full date by default and a warning for a part of the date
# (a student built a 7-day lead ordered by 'Day', so the lead was the same day of a later month)
d<-seq(as.Date("2005-01-02"),by="day",length.out=400)
tm<-data.frame(Year=as.integer(format(d,"%Y")),Month=as.integer(format(d,"%m")),Day=as.integer(format(d,"%d")),Date=d)
check("default temporal column: the Date column, not the first one (Year)",identical(default_time_col(tm),"Date"))
tm_txt<-data.frame(Year=tm$Year,Day=tm$Day,When=format(d,"%d/%m/%Y"))
check("default temporal column: text read as a date",identical(default_time_col(tm_txt),"When"))
check("default temporal column without a date: the one with most distinct values",
      identical(default_time_col(data.frame(Month=tm$Month,Year=tm$Year)),"Month"))
w<-time_col_warning(tm,"Day")
check("warning when 'Day' is selected and 'Date' exists",is.character(w)&&grepl("'Day' has only 31 distinct values",w)&&grepl("Select 'Date'",w))
check("no warning for the date column",is.null(time_col_warning(tm,"Date")))
check("no warning without a full date column (Year and Month only)",is.null(time_col_warning(data.frame(Month=tm$Month,Year=tm$Year),"Year")))
check("custom consequence in the warning",grepl("temporal blocks",time_col_warning(tm,"Month",consequence="the temporal blocks mix dates")))

# Temporal Features (Pre-processing): Date selected by default, warning for Day
dat<-data.frame(Discharge=sin(seq_along(d)/10)+1,row.names=format(d,"%m/%d/%Y"))
attr(dat,"time")<-data.frame(tm,row.names=rownames(dat))
vals<-shiny::reactiveValues(saved_data=list(ts=dat),cur_data="ts")
shiny::testServer(tool2_tab10$server,args=list(vals=vals),{
  session$setInputs(data_x="ts")
  check("Temporal Features: 'Date' is the default temporal column",grepl("<option value=\"Date\" selected>",output$time_col_ui$html,fixed=TRUE))
  session$setInputs(time_col="Day")
  check("Temporal Features: warning when 'Day' is selected",grepl("'Day' has only 31 distinct values",out_text(output$time_col_check)))
  session$setInputs(time_col="Date")
  check("Temporal Features: no warning with 'Date'",is.null(tryCatch(output$time_col_check,error=function(e) NULL)))
})
