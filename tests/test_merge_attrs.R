# Merge Datalists: the factors, coords and Temporal-Attribute of every Datalist are merged
# (data_migrate used to keep only those of the first Datalist; the time kept the first Datalist's rows)
mk_dl<-function(ids,cols,fac,co=TRUE,tm=TRUE,d0="2020-01-01"){
  x<-data.frame(matrix(seq_len(length(ids)*length(cols)),length(ids)),row.names=ids)
  colnames(x)<-cols
  attr(x,"factors")<-data.frame(site=factor(rep(fac,length(ids))),row.names=ids)
  if(co) attr(x,"coords")<-data.frame(x=seq_along(ids),y=seq_along(ids)*10,row.names=ids)
  if(tm) attr(x,"time")<-data.frame(Date=as.Date(d0)+seq_along(ids),Year=2020L,row.names=ids)
  x
}
a<-mk_dl(c("s1","s2","s3"),c("A","B"),"a")
b<-mk_dl(c("s4","s5"),c("A","C"),"b",d0="2021-06-01")
c0<-mk_dl(c("s1","s9"),c("D"),"c",co=FALSE,tm=FALSE)

# by rows
m<-imesc_merge(list(a=a,b=b),"row",TRUE)
tm<-imesc_merge_attr(list(a=a,b=b),m,"time","row")
check("merge rows: time has the rows of the merged Datalist",identical(rownames(tm),rownames(m)))
check("merge rows: Date kept as Date",inherits(tm$Date,"Date"))
check("merge rows: time of the second Datalist kept",identical(tm["s5","Date"],as.Date("2021-06-01")+2))
fc<-imesc_merge_attr(list(a=a,b=b),m,"factors","row")
check("merge rows: factors of the second Datalist kept",identical(as.character(fc$site),c("a","a","a","b","b")))
co<-imesc_merge_attr(list(a=a,b=b),m,"coords","row")
check("merge rows: coords of the second Datalist kept",isTRUE(co["s4","y"]==10))
# repeated IDs become unique in the merged Datalist and each keeps its own time
m2<-imesc_merge(list(a=a,c0=c0),"row",TRUE)
tm2<-imesc_merge_attr(list(a=a,c0=c0),m2,"time","row")
check("merge rows: repeated ID made unique, time NA for a Datalist without time",
      identical(rownames(tm2),rownames(m2)) && identical(tm2["s1","Date"],as.Date("2020-01-02")) && is.na(tm2["s1.1","Date"]))

# by columns
m3<-imesc_merge(list(a=a,c0=c0),"col",TRUE)
tm3<-imesc_merge_attr(list(a=a,c0=c0),m3,"time","col")
check("merge columns: time follows the rows; rows only in a Datalist without time are NA",
      identical(rownames(tm3),rownames(m3)) && identical(tm3["s2","Date"],as.Date("2020-01-03")) && is.na(tm3["s9","Date"]))
co3<-imesc_merge_attr(list(c0=c0,a=a),m3,"coords","col")
check("merge columns: coords taken from the Datalist that has them",identical(co3["s3","x"],3L))
check("merge: NULL when no Datalist has the attribute",is.null(imesc_merge_attr(list(c0=c0,c1=c0),m3,"time","col")))
# incompatible types of the same column: kept as text
b_txt<-b; attr(b_txt,"time")$Date<-format(attr(b,"time")$Date,"%d/%m/%Y")
tm4<-imesc_merge_attr(list(a=a,b=b_txt),m,"time","row")
check("merge rows: Date and text in the same column kept as text",is.character(tm4$Date)&&nrow(tm4)==5)

# the Merge tool
vals<-shiny::reactiveValues(saved_data=list(a=a,b=b))
shiny::testServer(tool2_tab2$server,args=list(vals=vals),{
  session$setInputs(tomerge=c("a","b"),mergeby="row",fill=TRUE)
  session$setInputs(run_merge=1)
  r<-r_merge()
  check("Merge tool (rows): Temporal-Attribute merged",!is.null(attr(r,"time"))&&nrow(attr(r,"time"))==5&&inherits(attr(r,"time")$Date,"Date"))
  check("Merge tool (rows): factors and coords of both Datalists",
        identical(as.character(attr(r,"factors")$site),c("a","a","a","b","b"))&&!anyNA(attr(r,"coords")))
})
