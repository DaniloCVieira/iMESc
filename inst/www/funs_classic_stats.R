# Classic Statistics (Options, tool 15): classic statistical tests of the Datalist variables.
# Functions used by tool2_tab15 (module00_preprocess.R). Base R (stats), ggplot2 and vegan only.
# Every analysis returns a list with:
#   tables:      named list of data.frames (shown and downloaded in the Results box)
#   plots:       named character vector of the plot types
#   plot_vars:   choices of the 'Variables' picker of the plots (NULL when not used)
#   plot_fun:    function(type, vars, base_size) returning a ggplot
#   plot_height: function(type, vars) returning the height of the plot in pixels
#   messages:    interpretation lines; notes: what could not be computed

# ---- helpers ----------------------------------------------------------------------------------

#' @export
cs_transform<-function(x,transf="none"){
  switch(transf,
         log10={
           if(any(x<=0,na.rm=TRUE)) stop("log10 needs positive values (use log(x+1))")
           log10(x)
         },
         log1p={
           if(any(x<=-1,na.rm=TRUE)) stop("log(x+1) needs values greater than -1")
           log1p(x)
         },
         sqrt={
           if(any(x<0,na.rm=TRUE)) stop("the square root needs values >= 0")
           sqrt(x)
         },
         x)
}

# levels of a Factor-Attribute column aligned to the rows of the Datalist
#' @export
cs_factor<-function(d,col){
  fac<-attr(d,"factors")
  if(is.null(fac)||!isTRUE(col%in%colnames(fac))) stop("Factor '",col,"' not found in the Factor-Attribute")
  droplevels(as.factor(fac[match(rownames(d),rownames(fac)),col]))
}

#' @export
cs_fmt_p<-function(p){
  ifelse(is.na(p),"",ifelse(p<0.001,"< 0.001",formatC(p,format="f",digits=3)))
}

# columns of p-values (formatted as < 0.001) and numbers with 4 significant digits, for display
#' @export
cs_display<-function(df){
  if(is.null(df)||!nrow(df)) return(df)
  for(nm in colnames(df)){
    x<-df[[nm]]
    if(!is.numeric(x)) next
    if(nm%in%c("p","p adj","p (perm)")||startsWith(nm,"p ")){
      df[[nm]]<-cs_fmt_p(x)
    } else{
      df[[nm]]<-vapply(x,function(v) if(is.na(v)) "" else format(signif(v,4),scientific=abs(v)>=1e6||(abs(v)<1e-4&&v!=0)),character(1))
    }
  }
  df
}

#' @export
cs_theme<-function(base_size=12){
  ggplot2::theme_bw(base_size=base_size)+
    ggplot2::theme(panel.grid.minor=ggplot2::element_blank(),
                   strip.background=ggplot2::element_rect(fill="gray92"),
                   legend.position="bottom")
}

cs_skew<-function(x){
  x<-x[!is.na(x)]
  n<-length(x)
  if(n<3||stats::sd(x)==0) return(NA_real_)
  m<-mean(x)
  (sum((x-m)^3)/n)/((sum((x-m)^2)/n)^1.5)
}

cs_shapiro<-function(x){
  x<-x[!is.na(x)]
  if(length(x)<3) return(c(W=NA,p=NA,note=1))
  if(length(x)>5000) return(c(W=NA,p=NA,note=2))
  if(length(unique(x))<2) return(c(W=NA,p=NA,note=3))
  s<-stats::shapiro.test(x)
  c(W=unname(s$statistic),p=s$p.value,note=0)
}

# Levene test centred on the median (Brown & Forsythe 1974): ANOVA of |x - median of the group|
#' @export
cs_levene<-function(x,g){
  ok<-!is.na(x)&!is.na(g)
  x<-x[ok]
  g<-droplevels(as.factor(g[ok]))
  if(nlevels(g)<2) return(c(F=NA,df1=NA,df2=NA,p=NA))
  z<-abs(x-stats::ave(x,g,FUN=stats::median))
  a<-stats::anova(stats::lm(z~g))
  c(F=a[1,"F value"],df1=a[1,"Df"],df2=a[2,"Df"],p=a[1,"Pr(>F)"])
}

cs_ci_mean<-function(x,conf=0.95){
  x<-x[!is.na(x)]
  n<-length(x)
  if(n<2) return(c(mean(x),NA,NA))
  h<-stats::qt(1-(1-conf)/2,n-1)*stats::sd(x)/sqrt(n)
  c(mean(x),mean(x)-h,mean(x)+h)
}

# descriptive statistics of y in each level of g (or of each combination of the factors)
cs_describe<-function(y,g,variable){
  ok<-!is.na(y)&!is.na(g)
  sp<-split(y[ok],droplevels(as.factor(g[ok])))
  do.call(rbind,lapply(names(sp),function(lv){
    x<-sp[[lv]]
    data.frame(Variable=variable,Group=lv,N=length(x),Mean=mean(x),SD=if(length(x)>1) stats::sd(x) else NA,
               Median=stats::median(x),IQR=stats::IQR(x),Min=min(x),Max=max(x),check.names=FALSE)
  }))
}

cs_nfacets<-function(n) max(1,n)
cs_height<-function(n,row=260,min=380){
  n<-max(1,n)
  max(min,row*ceiling(n/ceiling(sqrt(n)))+80)
}

# ---- 1. Assumptions -----------------------------------------------------------------------------

#' @export
cs_assumptions<-function(d,vars,group=NULL,transf="none",alpha=0.05){
  g<-if(is.null(group)) factor(rep("All",nrow(d))) else group
  norm<-list(); homo<-list(); long<-list(); notes<-character(0)
  why<-c("1"="n < 3","2"="n > 5000","3"="constant values")
  for(v in vars){
    x<-tryCatch(cs_transform(d[[v]],transf),error=function(e){
      notes<<-c(notes,paste0(v,": ",conditionMessage(e)))
      NULL
    })
    if(is.null(x)) next
    long[[v]]<-data.frame(variable=v,group=g,value=x)
    for(lv in levels(droplevels(g[!is.na(x)]))){
      xi<-x[!is.na(x)&!is.na(g)&g==lv]
      sw<-cs_shapiro(xi)
      res<-if(is.na(sw[["p"]])) paste0("Not tested (",why[as.character(sw[["note"]])],")") else
        if(sw[["p"]]>=alpha) "Consistent with normality" else "Departs from normality"
      norm[[length(norm)+1]]<-data.frame(Variable=v,Group=lv,N=length(xi),Mean=mean(xi),SD=if(length(xi)>1) stats::sd(xi) else NA,
                                         Skewness=cs_skew(xi),W=sw[["W"]],p=sw[["p"]],Result=res,check.names=FALSE)
    }
    if(!is.null(group)){
      ok<-!is.na(x)&!is.na(g)
      gg<-droplevels(g[ok]); xx<-x[ok]
      if(nlevels(gg)<2||any(table(gg)<2)){
        notes<-c(notes,paste0(v,": homogeneity not tested (each group needs 2 or more values)"))
      } else{
        lev<-cs_levene(xx,gg)
        bt<-tryCatch(stats::bartlett.test(xx,gg),error=function(e) NULL)
        fl<-tryCatch(stats::fligner.test(xx,gg),error=function(e) NULL)
        row<-function(test,stat,df,p) data.frame(Variable=v,Test=test,Statistic=stat,df=df,p=p,
                                                 Result=if(is.na(p)) "Not computed" else if(p>=alpha) "Homogeneous" else "Heterogeneous",check.names=FALSE)
        homo[[length(homo)+1]]<-rbind(
          row("Levene (median)",lev[["F"]],paste0(lev[["df1"]],", ",lev[["df2"]]),lev[["p"]]),
          row("Bartlett",if(is.null(bt)) NA else unname(bt$statistic),if(is.null(bt)) "" else as.character(unname(bt$parameter)),if(is.null(bt)) NA else bt$p.value),
          row("Fligner-Killeen",if(is.null(fl)) NA else unname(fl$statistic),if(is.null(fl)) "" else as.character(unname(fl$parameter)),if(is.null(fl)) NA else fl$p.value))
      }
    }
  }
  if(!length(long)) stop(paste(c("No variable could be analysed.",notes),collapse=" "))
  norm<-do.call(rbind,norm)
  homo<-if(length(homo)) do.call(rbind,homo) else NULL
  long<-do.call(rbind,long)
  long$variable<-factor(long$variable,levels=unique(long$variable))
  tested<-norm[!is.na(norm$p),,drop=FALSE]
  msg<-paste0("Normality (Shapiro-Wilk, alpha = ",alpha,"): ",sum(tested$p>=alpha)," of ",nrow(tested),
              if(is.null(group)) " variable(s)" else " variable-group combination(s)"," consistent with a normal distribution.")
  if(!is.null(homo)){
    lv<-homo[homo$Test=="Levene (median)"&!is.na(homo$p),,drop=FALSE]
    msg<-c(msg,paste0("Homogeneity of variances (Levene): ",sum(lv$p>=alpha)," of ",nrow(lv)," variable(s) with homogeneous variances among the groups."))
  }
  if(nrow(tested)&&any(tested$p<alpha)||(!is.null(homo)&&any(homo$p<alpha,na.rm=TRUE))){
    msg<-c(msg,"When the assumptions fail: try a transformation, or use Welch's t / Mann-Whitney (2. Two groups) and Welch's ANOVA / Kruskal-Wallis (3. ANOVA).")
  }
  tables<-list("Normality (Shapiro-Wilk)"=norm)
  if(!is.null(homo)) tables[["Homogeneity of variances"]]<-homo
  pvars<-levels(long$variable)
  list(tables=tables,
       plots=c("Q-Q plot"="qq","Histogram"="hist","Boxplot"="box"),
       plot_vars=pvars,
       plot_fun=function(type,vars,base_size=12) gg_cs_assumptions(long,type,vars,base_size,grouped=!is.null(group)),
       plot_height=function(type,vars) cs_height(length(if(length(vars)) vars else pvars)),
       messages=msg,notes=notes)
}

gg_cs_assumptions<-function(long,type="qq",vars=NULL,base_size=12,grouped=FALSE){
  if(length(vars)) long<-long[long$variable%in%vars,,drop=FALSE]
  long<-long[!is.na(long$value)&!is.na(long$group),,drop=FALSE]
  long$variable<-droplevels(long$variable)
  p<-switch(type,
            hist=ggplot2::ggplot(long,ggplot2::aes(x=value,fill=group))+
              ggplot2::geom_histogram(bins=20,alpha=if(grouped) 0.55 else 0.9,position="identity",color="white")+
              ggplot2::labs(x="Value",y="Count",fill=NULL),
            box=ggplot2::ggplot(long,ggplot2::aes(x=group,y=value,fill=group))+
              ggplot2::geom_boxplot(outlier.shape=NA,alpha=0.6)+
              ggplot2::geom_jitter(width=0.15,height=0,size=1,alpha=0.5)+
              ggplot2::labs(x=NULL,y="Value",fill=NULL),
            ggplot2::ggplot(long,ggplot2::aes(sample=value,color=group))+
              ggplot2::stat_qq(size=1.3,alpha=0.8)+ggplot2::stat_qq_line()+
              ggplot2::labs(x="Theoretical quantiles",y="Sample quantiles",color=NULL))
  p<-p+ggplot2::facet_wrap(~variable,scales="free")+cs_theme(base_size)
  if(!grouped) p<-p+ggplot2::theme(legend.position="none")
  p
}

# ---- 2. Two groups ------------------------------------------------------------------------------

cs_two_test_label<-c(welch="Welch's t test",student="Student's t test",paired_t="Paired t test",
                     mannwhitney="Mann-Whitney U (Wilcoxon rank-sum)",wilcoxon_paired="Wilcoxon signed-rank (paired)")

#' @export
cs_two_groups<-function(d,vars,g,levels,test="welch",alternative="two.sided",conf=0.95,pair=NULL,alpha=0.05){
  levels<-as.character(levels)
  if(length(levels)!=2||levels[1]==levels[2]) stop("Choose two different levels of the factor")
  paired<-test%in%c("paired_t","wilcoxon_paired")
  if(paired&&is.null(pair)) stop("Paired tests need the factor that identifies the pairs")
  rows<-list(); desc<-list(); long<-list(); notes<-character(0); msg<-character(0); pairs_long<-list()
  nonpar<-test%in%c("mannwhitney","wilcoxon_paired")
  for(v in vars){
    x<-d[[v]]
    in2<-!is.na(x)&!is.na(g)&as.character(g)%in%levels
    if(paired){
      pr<-as.character(pair)
      w<-data.frame(pair=pr[in2],grp=as.character(g[in2]),value=x[in2])
      if(anyDuplicated(w[,c("pair","grp")])){
        notes<-c(notes,paste0(v,": each pair must have one observation in each level (duplicated pairs)"))
        next
      }
      a<-w[w$grp==levels[1],]; b<-w[w$grp==levels[2],]
      common<-intersect(a$pair,b$pair)
      if(length(common)<3){
        notes<-c(notes,paste0(v,": fewer than 3 complete pairs"))
        next
      }
      x1<-a$value[match(common,a$pair)]; x2<-b$value[match(common,b$pair)]
      pairs_long[[v]]<-data.frame(variable=v,pair=rep(common,2),group=factor(rep(levels,each=length(common)),levels=levels),value=c(x1,x2))
    } else{
      x1<-x[in2&as.character(g)==levels[1]]; x2<-x[in2&as.character(g)==levels[2]]
      if(length(x1)<2||length(x2)<2){
        notes<-c(notes,paste0(v,": each level needs 2 or more values"))
        next
      }
    }
    r<-tryCatch(suppressWarnings(switch(test,
                                         welch=stats::t.test(x1,x2,var.equal=FALSE,alternative=alternative,conf.level=conf),
                                         student=stats::t.test(x1,x2,var.equal=TRUE,alternative=alternative,conf.level=conf),
                                         paired_t=stats::t.test(x1,x2,paired=TRUE,alternative=alternative,conf.level=conf),
                                         mannwhitney=stats::wilcox.test(x1,x2,alternative=alternative,conf.int=TRUE,conf.level=conf,exact=FALSE),
                                         wilcoxon_paired=stats::wilcox.test(x1,x2,paired=TRUE,alternative=alternative,conf.int=TRUE,conf.level=conf,exact=FALSE))),
                error=function(e) e)
    if(inherits(r,"error")){
      notes<-c(notes,paste0(v,": ",conditionMessage(r)))
      next
    }
    n1<-length(x1); n2<-length(x2)
    if(nonpar){
      p2<-suppressWarnings(stats::wilcox.test(x1,x2,paired=paired,exact=FALSE)$p.value)
      es<-abs(stats::qnorm(p2/2))/sqrt(if(paired) n1 else n1+n2)
      es_lab<-"r"
    } else if(paired){
      dd<-x1-x2
      es<-mean(dd)/stats::sd(dd)
      es_lab<-"Cohen's dz"
    } else{
      sp<-sqrt(((n1-1)*stats::var(x1)+(n2-1)*stats::var(x2))/(n1+n2-2))
      es<-(mean(x1)-mean(x2))/sp
      es_lab<-"Cohen's d"
    }
    est<-if(!is.null(r$estimate)) unname(if(length(r$estimate)==2) r$estimate[1]-r$estimate[2] else r$estimate[1]) else NA
    ci<-if(!is.null(r$conf.int)) as.numeric(r$conf.int) else c(NA,NA)
    sig<-r$p.value<alpha
    cen<-if(nonpar) stats::median else mean
    rows[[length(rows)+1]]<-data.frame(
      Variable=v,Test=cs_two_test_label[[test]],
      `Group 1`=levels[1],`N 1`=n1,`Centre 1`=cen(x1),
      `Group 2`=levels[2],`N 2`=n2,`Centre 2`=cen(x2),
      Difference=est,`CI lower`=ci[1],`CI upper`=ci[2],
      Statistic=unname(r$statistic),df=if(!is.null(r$parameter)) unname(r$parameter) else NA,p=r$p.value,
      `Effect size`=es,Effect=es_lab,
      Result=if(sig) "Significant difference" else "No significant difference",check.names=FALSE)
    gg<-factor(c(rep(levels[1],n1),rep(levels[2],n2)),levels=levels)
    long[[v]]<-data.frame(variable=v,group=gg,value=c(x1,x2))
    desc[[v]]<-cs_describe(c(x1,x2),gg,v)
    msg<-c(msg,paste0(v,": ",levels[1]," (",if(nonpar) "median " else "mean ",signif(cen(x1),4),") vs ",levels[2]," (",signif(cen(x2),4),"); ",
                      cs_two_test_label[[test]],", p ",ifelse(r$p.value<0.001,"< 0.001",paste0("= ",formatC(r$p.value,format="f",digits=3))),
                      if(sig) ": significant difference." else ": no significant difference."))
  }
  if(!length(rows)) stop(paste(c("No variable could be tested.",notes),collapse=" "))
  tab<-do.call(rbind,rows)
  colnames(tab)[colnames(tab)=="Centre 1"]<-if(nonpar) "Median 1" else "Mean 1"
  colnames(tab)[colnames(tab)=="Centre 2"]<-if(nonpar) "Median 2" else "Mean 2"
  long<-do.call(rbind,long)
  long$variable<-factor(long$variable,levels=unique(long$variable))
  pl<-if(length(pairs_long)) do.call(rbind,pairs_long) else NULL
  plots<-c("Boxplot"="box","Mean and CI"="mean")
  if(!is.null(pl)) plots<-c(plots,"Paired lines"="pairs")
  pvars<-levels(long$variable)
  list(tables=list("Test results"=tab,"Descriptives"=do.call(rbind,desc)),
       plots=plots,plot_vars=pvars,
       plot_fun=function(type,vars,base_size=12) gg_cs_groups(long,type,vars,base_size,conf=conf,pairs=pl,
                                                              ptab=tab[,c("Variable","p")]),
       plot_height=function(type,vars) cs_height(length(if(length(vars)) vars else pvars)),
       messages=msg,notes=notes)
}

# boxplot / mean and CI by group (one panel per variable), with the p-value in the panel title
gg_cs_groups<-function(long,type="box",vars=NULL,base_size=12,conf=0.95,pairs=NULL,ptab=NULL,x_lab=NULL){
  if(length(vars)) long<-long[long$variable%in%vars,,drop=FALSE]
  long$variable<-droplevels(long$variable)
  if(!is.null(ptab)){
    lab<-stats::setNames(paste0(ptab$Variable," (p ",ifelse(ptab$p<0.001,"< 0.001",paste0("= ",formatC(ptab$p,format="f",digits=3))),")"),ptab$Variable)
    levels(long$variable)<-ifelse(levels(long$variable)%in%names(lab),lab[levels(long$variable)],levels(long$variable))
    if(!is.null(pairs)) pairs$variable<-factor(ifelse(pairs$variable%in%names(lab),lab[as.character(pairs$variable)],as.character(pairs$variable)),levels=levels(long$variable))
  }
  if(identical(type,"mean")){
    s<-do.call(rbind,lapply(split(long,list(long$variable,long$group),drop=TRUE),function(a){
      ci<-cs_ci_mean(a$value,conf)
      data.frame(variable=a$variable[1],group=a$group[1],mean=ci[1],lower=ci[2],upper=ci[3])
    }))
    p<-ggplot2::ggplot(s,ggplot2::aes(x=group,y=mean,color=group))+
      ggplot2::geom_point(size=3)+
      ggplot2::geom_errorbar(ggplot2::aes(ymin=lower,ymax=upper),width=0.15)+
      ggplot2::labs(x=x_lab,y=paste0("Mean (",round(100*conf),"% CI)"),color=NULL)
  } else if(identical(type,"pairs")&&!is.null(pairs)){
    if(length(vars)) pairs<-pairs[pairs$variable%in%levels(long$variable),,drop=FALSE]
    p<-ggplot2::ggplot(pairs,ggplot2::aes(x=group,y=value,group=pair))+
      ggplot2::geom_line(color="gray60")+
      ggplot2::geom_point(ggplot2::aes(color=group),size=2)+
      ggplot2::labs(x=x_lab,y="Value",color=NULL)
  } else{
    p<-ggplot2::ggplot(long,ggplot2::aes(x=group,y=value,fill=group))+
      ggplot2::geom_boxplot(outlier.shape=NA,alpha=0.6)+
      ggplot2::geom_jitter(width=0.15,height=0,size=1.2,alpha=0.6)+
      ggplot2::labs(x=x_lab,y="Value",fill=NULL)
  }
  p+ggplot2::facet_wrap(~variable,scales="free_y")+cs_theme(base_size)+ggplot2::theme(legend.position="none")
}

# ---- 3. ANOVA (fixed and random factors, crossed or nested) ------------------------------------

cs_anova_label<-c(anova="ANOVA",welch="Welch's ANOVA",kruskal="Kruskal-Wallis")

# one factor: Welch's ANOVA or Kruskal-Wallis, with pairwise tests (p-value correction)
cs_anova_oneway<-function(y,f,f_name="Factor",method="kruskal",adjust="holm"){
  dd<-data.frame(y=y,f1=f)
  dd<-dd[stats::complete.cases(dd),,drop=FALSE]
  dd$f1<-droplevels(as.factor(dd$f1))
  if(nlevels(dd$f1)<2) stop("the factor needs 2 or more levels with values")
  out<-list()
  if(method=="kruskal"){
    k<-stats::kruskal.test(y~f1,data=dd)
    n<-nrow(dd)
    out$table<-data.frame(Term=f_name,Statistic=unname(k$statistic),df=unname(k$parameter),p=k$p.value,
                          `Effect size`=unname(k$statistic)/(n-1),Effect="epsilon squared",check.names=FALSE)
    pw<-suppressWarnings(stats::pairwise.wilcox.test(dd$y,dd$f1,p.adjust.method=adjust,exact=FALSE))
    out$posthoc<-cs_pairwise_table(pw$p.value,f_name,paste0("Wilcoxon rank-sum (",adjust,")"))
    return(out)
  }
  w<-stats::oneway.test(y~f1,data=dd,var.equal=FALSE)
  out$table<-data.frame(Term=f_name,F=unname(w$statistic),`df 1`=unname(w$parameter[1]),`df 2`=unname(w$parameter[2]),p=w$p.value,check.names=FALSE)
  pw<-stats::pairwise.t.test(dd$y,dd$f1,pool.sd=FALSE,p.adjust.method=adjust)
  out$posthoc<-cs_pairwise_table(pw$p.value,f_name,paste0("Welch t (",adjust,")"))
  res<-dd$y-stats::ave(dd$y,dd$f1)
  out$residuals<-data.frame(fitted=dd$y-res,residual=res)
  out
}

cs_pairwise_table<-function(pm,term,method){
  if(is.null(pm)) return(NULL)
  rows<-list()
  for(i in rownames(pm)) for(j in colnames(pm)) if(!is.na(pm[i,j])) rows[[length(rows)+1]]<-data.frame(Term=term,Comparison=paste0(i," - ",j),`p adj`=pm[i,j],Method=method,check.names=FALSE)
  if(!length(rows)) return(NULL)
  do.call(rbind,rows)
}

# Post-hoc comparisons of the means of the levels of g with a given mean square (ms, df): the
# denominator of the term in the ANOVA (EMS), so that, as in Underwood (1997) and the GAD package,
# the comparisons of a fixed factor tested over a random term use that term.
# Tukey HSD (Tukey-Kramer for unequal n) or Student-Newman-Keuls (stepwise: no comparison is made
# within a range of means found non-significant)
#' @export
cs_posthoc<-function(y,g,ms,df,method="tukey",alpha=0.05,conf=0.95){
  ok<-!is.na(y)&!is.na(g)
  y<-y[ok]; g<-droplevels(as.factor(g[ok]))
  m<-tapply(y,g,mean); n<-tapply(y,g,length)
  k<-length(m)
  if(k<2) return(NULL)
  sef<-function(i,j) sqrt(ms/2*(1/n[[i]]+1/n[[j]]))
  if(identical(method,"snk")){
    o<-order(m)
    lv<-names(m)[o]; mo<-m[o]
    ns_ranges<-list(); rows<-list()
    for(r in k:2) for(i in seq_len(k-r+1)){
      j<-i+r-1
      s<-sef(lv[i],lv[j])
      q<-(mo[[j]]-mo[[i]])/s
      p<-stats::ptukey(q,r,df,lower.tail=FALSE)
      inside<-any(vapply(ns_ranges,function(z) z[1]<=i&&z[2]>=j,logical(1)))
      res<-if(inside) "ns (within a non-significant range)" else if(p<alpha) "Significant" else "ns"
      if(!inside&&p>=alpha) ns_ranges[[length(ns_ranges)+1]]<-c(i,j)
      rows[[length(rows)+1]]<-data.frame(Comparison=paste(lv[j],"-",lv[i]),Difference=mo[[j]]-mo[[i]],q=q,`Means in range`=r,
                                         p=if(inside) NA else p,Result=res,check.names=FALSE)
    }
    out<-do.call(rbind,rows)
    attr(out,"order")<-lv
    return(out)
  }
  lv<-names(m)
  qc<-stats::qtukey(conf,k,df)
  rows<-list()
  for(i in seq_len(k-1)) for(j in (i+1):k){
    s<-sef(lv[i],lv[j])
    dif<-m[[j]]-m[[i]]
    rows[[length(rows)+1]]<-data.frame(Comparison=paste0(lv[j],"-",lv[i]),Difference=dif,`CI lower`=dif-qc*s,`CI upper`=dif+qc*s,
                                       q=abs(dif)/s,`p adj`=stats::ptukey(abs(dif)/s,k,df,lower.tail=FALSE),check.names=FALSE)
  }
  do.call(rbind,rows)
}

# Cochran's C test of the homogeneity of variances (largest variance / sum of the variances of the k
# cells); p-value from the F approximation (as in the GAD package), for balanced designs
#' @export
cs_cochran<-function(y,cells){
  ok<-!is.na(y)&!is.na(cells)
  y<-y[ok]; cells<-droplevels(as.factor(cells[ok]))
  v<-tapply(y,cells,stats::var); n<-tapply(y,cells,length)
  keep<-!is.na(v)
  v<-v[keep]; n<-n[keep]
  k<-length(v)
  if(k<2||sum(v)==0) return(c(C=NA,k=k,n=NA,p=NA,balanced=NA))
  nn<-round(mean(n))
  C<-max(v)/sum(v)
  f<-(1/C-1)/(k-1)
  p<-min(1,max(0,k*stats::pf(f,(nn-1)*(k-1),nn-1)))
  c(C=C,k=k,n=nn,p=p,balanced=as.numeric(length(unique(n))==1))
}

# ANOVA of each variable for a design with fixed and random factors, crossed or nested (Underwood
# 1997; as the GAD package): sums of squares and expected mean squares of cs_permanova_core on the
# Euclidean distances of one variable (identical to the univariate ANOVA), F with the denominator
# given by the EMS and p-value from the F distribution (Satterthwaite df for a linear combination of
# mean squares). With fixed factors only it is the classical ANOVA (every F over the residual).
# Welch's ANOVA and Kruskal-Wallis: the first factor of the design (one-way)
#' @export
cs_anova<-function(d,vars,dsg,factors,method="anova",ss="I",exclude=NULL,posthoc="tukey",ph_factor=NULL,ph_within=NULL,
                   adjust="holm",alpha=0.05,sum_zero=TRUE){
  fn<-as.character(factors$name)
  if(!length(fn)) stop("choose at least one factor")
  if(anyDuplicated(fn)) stop("the same Factor-Attribute column was chosen twice")
  dsg<-dsg[,fn,drop=FALSE]
  for(f in fn) dsg[[f]]<-as.factor(dsg[[f]])
  tabs<-list(); post<-list(); checks<-list(); desc<-list(); long<-list(); res<-list(); ems<-list(); comps<-list()
  notes<-character(0); msg<-character(0)
  first_p<-list()
  if(method!="anova"){
    f<-dsg[[fn[1]]]
    if(length(fn)>1) notes<-c(notes,paste0(cs_anova_label[[method]]," uses one factor: ",fn[1]))
    for(v in vars){
      r<-tryCatch(cs_anova_oneway(d[[v]],f,fn[1],method,adjust),error=function(e) e)
      if(inherits(r,"error")){ notes<-c(notes,paste0(v,": ",conditionMessage(r))); next }
      tabs[[v]]<-cbind(Variable=v,r$table)
      if(!is.null(r$posthoc)) post[[v]]<-cbind(Variable=v,r$posthoc)
      if(!is.null(r$residuals)){
        res[[v]]<-cbind(variable=v,r$residuals)
        sw<-cs_shapiro(r$residuals$residual)
        ok<-!is.na(d[[v]])&!is.na(f)
        lev<-cs_levene(d[[v]][ok],f[ok])
        checks[[v]]<-data.frame(Variable=v,`Shapiro-Wilk W (residuals)`=sw[["W"]],`p normality`=sw[["p"]],`Levene F`=lev[["F"]],`p homogeneity`=lev[["p"]],check.names=FALSE)
      }
      desc[[v]]<-cs_describe(d[[v]],f,v)
      long[[v]]<-data.frame(variable=v,group=f,group2=NA,value=d[[v]])
      first_p[[v]]<-data.frame(Variable=v,p=r$table$p[1])
      msg<-c(msg,paste0(v,": ",cs_anova_label[[method]],if(r$table$p[1]<alpha) paste0(" - significant effect of ",fn[1]," (p < ",alpha,").") else paste0(" - no significant effect (p >= ",alpha,").")))
    }
  } else{
    for(v in vars){
      y<-d[[v]]
      ok<-!is.na(y)&stats::complete.cases(dsg)
      yy<-y[ok]; dd<-droplevels(dsg[ok,,drop=FALSE])
      core<-tryCatch(cs_permanova_core(stats::dist(yy),dd,factors,NULL,ss,"raw",perm=0,sum_zero=sum_zero,exclude=exclude),error=function(e) e)
      if(inherits(core,"error")){ notes<-c(notes,paste0(v,": ",conditionMessage(core))); next }
      nt<-length(core$labels)
      tb<-core$table
      dendf<-core$den_df
      Fv<-tb$`Pseudo-F`[seq_len(nt)]
      p<-stats::pf(Fv,tb$df[seq_len(nt)],dendf,lower.tail=FALSE)
      ssres<-tb$SS[nt+1]
      tabs[[v]]<-data.frame(Variable=v,Term=tb$Source,Df=tb$df,`Sum Sq`=tb$SS,`Mean Sq`=tb$MS,F=c(Fv,NA,NA),`Den df`=c(dendf,NA,NA),
                            Denominator=c(core$ems$Denominator[seq_len(nt)],"",""),p=c(p,NA,NA),
                            `Partial eta squared`=c(tb$SS[seq_len(nt)]/(tb$SS[seq_len(nt)]+ssres),NA,NA),check.names=FALSE)
      ems[[v]]<-cbind(Variable=v,core$ems)
      comps[[v]]<-cbind(Variable=v,core$components)
      rr<-as.vector(yy-core$H%*%yy)
      res[[v]]<-data.frame(variable=v,fitted=yy-rr,residual=rr)
      # cells for the homogeneity of variances: those of all the factors or, in designs without
      # replication, of the largest term of the model whose cells have 2 or more observations
      sets<-unique(c(list(fn),lapply(core$terms,function(t) t$full)))
      sets<-sets[vapply(sets,length,integer(1))>0]
      ncell<-vapply(sets,function(z) nlevels(interaction(dd[,z,drop=FALSE],drop=TRUE)),numeric(1))
      sets<-sets[order(-ncell)]
      repl<-vapply(sets,function(z) all(table(interaction(dd[,z,drop=FALSE],drop=TRUE))>=2),logical(1))
      cset<-if(any(repl)) sets[[which(repl)[1]]] else fn
      cells<-interaction(dd[,cset,drop=FALSE],drop=TRUE)
      sw<-cs_shapiro(rr)
      lev<-cs_levene(yy,cells)
      co<-cs_cochran(yy,cells)
      checks[[v]]<-data.frame(Variable=v,`Shapiro-Wilk W (residuals)`=sw[["W"]],`p normality`=sw[["p"]],`Variances among`=paste(cset,collapse=" x "),
                              `Levene F`=lev[["F"]],`p homogeneity`=lev[["p"]],`Cochran C`=co[["C"]],`p Cochran`=co[["p"]],check.names=FALSE)
      if(isTRUE(co[["balanced"]]==0)) notes<-c(notes,paste0(v,": Cochran's C assumes equal sample sizes (mean n used)"))
      # post-hoc of a fixed factor (within the levels of another one): SE from the denominator of the term
      f<-ph_factor
      if(is.null(f)){
        fx<-factors$name[factors$type=="fixed"&is.na(factors$nest)]
        f<-if(length(fx)) fx[1] else NULL
      }
      if(!is.null(f)&&f%in%fn){
        within<-if(!is.null(ph_within)&&ph_within%in%fn&&ph_within!=f) ph_within else NULL
        tset<-c(f,within)
        idx<-which(vapply(core$terms,function(t) setequal(t$S,tset),logical(1)))
        if(length(idx)){
          ms<-core$den_ms[idx[1]]; dfd<-core$den_df[idx[1]]; term_lab<-sub("^1\\*","",core$ems$Denominator[idx[1]])
        } else{
          ms<-tb$MS[nt+1]; dfd<-tb$df[nt+1]; term_lab<-"Res"
          notes<-c(notes,paste0(v,": term ",paste(tset,collapse="x")," not in the model; post-hoc with the residual mean square"))
        }
        wl<-if(is.null(within)) NA else levels(dd[[within]])
        for(w in wl){
          sel<-if(is.na(w)) rep(TRUE,length(yy)) else dd[[within]]==w
          ph<-cs_posthoc(yy[sel],dd[[f]][sel],ms,dfd,posthoc,alpha)
          if(is.null(ph)) next
          post[[length(post)+1]]<-cbind(Variable=v,Within=if(is.na(w)) "" else w,Term=f,`SE from`=term_lab,ph,
                                        Method=if(identical(posthoc,"snk")) "SNK" else "Tukey HSD")
        }
      }
      desc[[v]]<-cs_describe(yy,cells,v)
      long[[v]]<-data.frame(variable=v,group=dd[[fn[1]]],group2=if(length(fn)>1) dd[[fn[2]]] else NA,value=yy)
      first_p[[v]]<-data.frame(Variable=v,p=p[1])
      sig<-tb$Source[seq_len(nt)][!is.na(p)&p<alpha]
      msg<-c(msg,paste0(v,": ANOVA - ",if(length(sig)) paste0("significant effect of ",paste(sig,collapse=", ")," (p < ",alpha,").") else paste0("no significant effect (p >= ",alpha,").")))
      if(length(core$notes)) notes<-c(notes,paste0(v,": ",core$notes))
    }
    if(length(ems)){
      e<-ems[[1]]
      over<-e$Source[e$Denominator!=""&e$Denominator!="1*Res"]
      if(length(over)) msg<-c(msg,paste0("Random factors in the design: ",paste(paste0(over," tested over ",e$Denominator[match(over,e$Source)]),collapse="; "),
                                         " (expected mean squares; see the EMS table)."))
    }
  }
  if(!length(tabs)) stop(paste(c("No variable could be analysed.",unique(notes)),collapse=" "))
  long<-do.call(rbind,long)
  long<-long[!is.na(long$value)&!is.na(long$group),,drop=FALSE]
  long$variable<-factor(long$variable,levels=unique(long$variable))
  res<-if(length(res)) do.call(rbind,res) else NULL
  if(!is.null(res)) res$variable<-factor(res$variable,levels=unique(res$variable))
  checks<-if(length(checks)) do.call(rbind,checks) else NULL
  if(!is.null(checks)&&any(c(checks$`p normality`,checks$`p homogeneity`,checks$`p Cochran`)<alpha,na.rm=TRUE)){
    msg<-c(msg,"Residuals not normal or variances not homogeneous in some variables (see Residual checks): consider a transformation, Welch's ANOVA or Kruskal-Wallis.")
  }
  tables<-list(do.call(rbind,tabs))
  names(tables)<-paste(cs_anova_label[[method]],"table")
  if(length(ems)) tables[["Expected mean squares"]]<-do.call(rbind,ems)
  if(length(comps)) tables[["Components of variation"]]<-do.call(rbind,comps)
  if(length(post)) tables[["Post-hoc comparisons"]]<-do.call(rbind,post)
  if(!is.null(checks)) tables[["Residual checks"]]<-checks
  tables[["Descriptives"]]<-do.call(rbind,desc)
  plots<-c("Boxplot"="box","Mean and CI"="mean")
  if(!is.null(res)) plots<-c(plots,"Residuals vs fitted"="resfit","Residual Q-Q"="resqq")
  pvars<-levels(long$variable)
  first_p<-do.call(rbind,first_p)
  two<-method=="anova"&&length(fn)>1
  list(tables=tables,plots=plots,plot_vars=pvars,
       plot_fun=function(type,vars,base_size=12){
         if(type%in%c("resfit","resqq")) return(gg_cs_residuals(res,type,vars,base_size))
         if(two) return(gg_cs_twoway(long,type,vars,base_size,fn[1],fn[2]))
         gg_cs_groups(long[,c("variable","group","value")],type,vars,base_size,ptab=first_p,x_lab=fn[1])
       },
       plot_height=function(type,vars) cs_height(length(if(length(vars)) vars else pvars)),
       messages=msg,notes=unique(notes))
}

gg_cs_twoway<-function(long,type,vars,base_size,f1_name,f2_name){
  if(length(vars)) long<-long[long$variable%in%vars,,drop=FALSE]
  long<-long[!is.na(long$group2),,drop=FALSE]
  long$variable<-droplevels(long$variable)
  if(identical(type,"mean")){
    s<-do.call(rbind,lapply(split(long,list(long$variable,long$group,long$group2),drop=TRUE),function(a){
      ci<-cs_ci_mean(a$value)
      data.frame(variable=a$variable[1],group=a$group[1],group2=a$group2[1],mean=ci[1],lower=ci[2],upper=ci[3])
    }))
    pd<-ggplot2::position_dodge(width=0.3)
    p<-ggplot2::ggplot(s,ggplot2::aes(x=group,y=mean,color=group2,group=group2))+
      ggplot2::geom_line(position=pd)+ggplot2::geom_point(size=2.5,position=pd)+
      ggplot2::geom_errorbar(ggplot2::aes(ymin=lower,ymax=upper),width=0.15,position=pd)+
      ggplot2::labs(x=f1_name,y="Mean (95% CI)",color=f2_name)
  } else{
    p<-ggplot2::ggplot(long,ggplot2::aes(x=group,y=value,fill=group2))+
      ggplot2::geom_boxplot(outlier.size=0.8,alpha=0.7)+
      ggplot2::labs(x=f1_name,y="Value",fill=f2_name)
  }
  p+ggplot2::facet_wrap(~variable,scales="free_y")+cs_theme(base_size)
}

gg_cs_residuals<-function(res,type,vars,base_size){
  if(length(vars)) res<-res[res$variable%in%vars,,drop=FALSE]
  res$variable<-droplevels(res$variable)
  p<-if(identical(type,"resqq")){
    ggplot2::ggplot(res,ggplot2::aes(sample=residual))+ggplot2::stat_qq(size=1.3)+ggplot2::stat_qq_line(color="#D7301F")+
      ggplot2::labs(x="Theoretical quantiles",y="Residual quantiles")
  } else{
    ggplot2::ggplot(res,ggplot2::aes(x=fitted,y=residual))+ggplot2::geom_hline(yintercept=0,linetype=2,color="gray50")+
      ggplot2::geom_jitter(width=0,height=0,size=1.3,alpha=0.7)+
      ggplot2::labs(x="Fitted values",y="Residuals")
  }
  p+ggplot2::facet_wrap(~variable,scales="free")+cs_theme(base_size)
}

# ---- 4. Association -----------------------------------------------------------------------------

#' @export
cs_correlation<-function(d,vars,method="pearson",adjust="holm",conf=0.95,alpha=0.05){
  if(length(vars)<2) stop("Choose 2 or more variables")
  cb<-utils::combn(vars,2)
  rows<-list()
  for(k in seq_len(ncol(cb))){
    a<-cb[1,k]; b<-cb[2,k]
    ok<-!is.na(d[[a]])&!is.na(d[[b]])
    n<-sum(ok)
    if(n<4){
      rows[[k]]<-data.frame(`Variable 1`=a,`Variable 2`=b,N=n,r=NA,`CI lower`=NA,`CI upper`=NA,Statistic=NA,p=NA,check.names=FALSE)
      next
    }
    ct<-tryCatch(suppressWarnings(stats::cor.test(d[[a]][ok],d[[b]][ok],method=method,conf.level=conf,exact=FALSE)),error=function(e) NULL)
    rows[[k]]<-data.frame(`Variable 1`=a,`Variable 2`=b,N=n,r=if(is.null(ct)) NA else unname(ct$estimate),
                          `CI lower`=if(!is.null(ct$conf.int)) ct$conf.int[1] else NA,`CI upper`=if(!is.null(ct$conf.int)) ct$conf.int[2] else NA,
                          Statistic=if(is.null(ct)) NA else unname(ct$statistic),p=if(is.null(ct)) NA else ct$p.value,check.names=FALSE)
  }
  tab<-do.call(rbind,rows)
  tab$`p adj`<-stats::p.adjust(tab$p,method=adjust)
  coef_name<-c(pearson="r",spearman="rho",kendall="tau")[[method]]
  colnames(tab)[colnames(tab)=="r"]<-coef_name
  mat<-matrix(1,length(vars),length(vars),dimnames=list(vars,vars))
  for(k in seq_len(nrow(tab))){
    mat[tab$`Variable 1`[k],tab$`Variable 2`[k]]<-mat[tab$`Variable 2`[k],tab$`Variable 1`[k]]<-tab[[coef_name]][k]
  }
  matdf<-cbind(Variable=vars,as.data.frame(mat,check.names=FALSE))
  nsig<-sum(tab$`p adj`<alpha,na.rm=TRUE)
  msg<-paste0(nsig," of ",nrow(tab)," pair(s) with a significant ",c(pearson="Pearson",spearman="Spearman",kendall="Kendall")[[method]],
              " correlation (adjusted p < ",alpha,", ",adjust," correction).")
  if(nsig){
    top<-tab[!is.na(tab$`p adj`)&tab$`p adj`<alpha,,drop=FALSE]
    top<-top[order(-abs(top[[coef_name]])),,drop=FALSE][seq_len(min(3,nrow(top))),,drop=FALSE]
    msg<-c(msg,paste0("Strongest: ",paste0(top$`Variable 1`," ~ ",top$`Variable 2`," (",coef_name," = ",round(top[[coef_name]],2),")",collapse="; "),"."))
  }
  pairs<-paste(tab$`Variable 1`,"~",tab$`Variable 2`)
  list(tables=list("Correlation tests"=tab,"Correlation matrix"=matdf),
       plots=c("Heatmap"="heat","Scatter plot"="scatter"),
       plot_vars=pairs,
       plot_fun=function(type,vars2,base_size=12){
         if(identical(type,"scatter")) return(gg_cs_scatter(d,tab,if(length(vars2)) vars2 else pairs[1],method,base_size))
         gg_cs_corheat(tab,coef_name,vars,alpha,base_size)
       },
       plot_height=function(type,vars2) if(identical(type,"scatter")) cs_height(length(if(length(vars2)) vars2 else 1)) else max(420,32*length(vars)+160),
       messages=msg,notes=character(0))
}

gg_cs_corheat<-function(tab,coef_name,vars,alpha,base_size){
  h<-rbind(data.frame(a=tab$`Variable 1`,b=tab$`Variable 2`,r=tab[[coef_name]],p=tab$`p adj`),
           data.frame(a=tab$`Variable 2`,b=tab$`Variable 1`,r=tab[[coef_name]],p=tab$`p adj`))
  h$a<-factor(h$a,levels=vars); h$b<-factor(h$b,levels=rev(vars))
  h$lab<-paste0(round(h$r,2),ifelse(!is.na(h$p)&h$p<alpha,"*",""))
  ggplot2::ggplot(h,ggplot2::aes(x=a,y=b,fill=r))+
    ggplot2::geom_tile(color="white")+
    ggplot2::geom_text(ggplot2::aes(label=lab),size=base_size/4)+
    ggplot2::scale_fill_gradient2(low="#2166AC",mid="white",high="#B2182B",limits=c(-1,1),name=coef_name)+
    ggplot2::labs(x=NULL,y=NULL,caption=paste0("* adjusted p < ",alpha))+
    cs_theme(base_size)+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=45,hjust=1),legend.position="right")
}

gg_cs_scatter<-function(d,tab,pairs,method,base_size){
  dd<-do.call(rbind,lapply(pairs,function(pr){
    ab<-strsplit(pr," ~ ",fixed=TRUE)[[1]]
    k<-which(tab$`Variable 1`==ab[1]&tab$`Variable 2`==ab[2])
    coef<-tab[k,4]
    lab<-paste0(pr,"\n",colnames(tab)[4]," = ",round(coef,2),", p ",ifelse(tab$p[k]<0.001,"< 0.001",paste0("= ",formatC(tab$p[k],format="f",digits=3))))
    data.frame(pair=lab,x=d[[ab[1]]],y=d[[ab[2]]])
  }))
  dd<-dd[!is.na(dd$x)&!is.na(dd$y),,drop=FALSE]
  p<-ggplot2::ggplot(dd,ggplot2::aes(x=x,y=y))+ggplot2::geom_point(alpha=0.7)
  if(identical(method,"pearson")) p<-p+ggplot2::geom_smooth(method="lm",formula=y~x,color="#D7301F",se=TRUE)
  p+ggplot2::facet_wrap(~pair,scales="free")+ggplot2::labs(x="Variable 1",y="Variable 2")+cs_theme(base_size)
}

#' @export
cs_contingency<-function(a,b,a_name="Factor 1",b_name="Factor 2",test="chisq",simulate=FALSE,B=2000,alpha=0.05,seed=NULL){
  ok<-!is.na(a)&!is.na(b)
  tab<-table(droplevels(as.factor(a[ok])),droplevels(as.factor(b[ok])))
  if(nrow(tab)<2||ncol(tab)<2) stop("each factor needs 2 or more levels")
  names(dimnames(tab))<-c(a_name,b_name)
  if(!is.null(seed)&&!is.na(seed)) set.seed(seed)
  ch<-suppressWarnings(stats::chisq.test(tab,simulate.p.value=isTRUE(simulate),B=B))
  n<-sum(tab)
  v<-sqrt(unname(ch$statistic)/(n*(min(dim(tab))-1)))
  low<-mean(ch$expected<5)
  if(test=="fisher"){
    ft<-tryCatch(stats::fisher.test(tab,simulate.p.value=isTRUE(simulate),B=B),error=function(e) e)
    if(inherits(ft,"error")) stop("Fisher's exact test failed (",conditionMessage(ft),"): check 'Simulated p-value'")
    res<-data.frame(Test="Fisher's exact test",Statistic=NA,df=NA,p=ft$p.value,N=n,`Cramer's V`=v,`Cells with expected < 5 (%)`=100*low,check.names=FALSE)
    p<-ft$p.value
  } else{
    res<-data.frame(Test=paste0("Chi-square",if(isTRUE(simulate)) " (simulated p)" else if(all(dim(tab)==2)) " (Yates correction)" else ""),
                    Statistic=unname(ch$statistic),df=if(isTRUE(simulate)) NA else unname(ch$parameter),p=ch$p.value,N=n,
                    `Cramer's V`=v,`Cells with expected < 5 (%)`=100*low,check.names=FALSE)
    p<-ch$p.value
  }
  as_df<-function(m,digits=NULL){
    m<-as.matrix(m)
    out<-cbind(data.frame(x=rownames(m),check.names=FALSE),as.data.frame.matrix(m,optional=TRUE))
    colnames(out)[1]<-paste(a_name,"/",b_name)
    out
  }
  msg<-paste0(a_name," and ",b_name,": ",res$Test,", p ",ifelse(p<0.001,"< 0.001",paste0("= ",formatC(p,format="f",digits=3))),
              if(p<alpha) " - the factors are associated" else " - no significant association",
              " (Cramer's V = ",round(v,2),").")
  if(test=="chisq"&&low>0.2) msg<-c(msg,paste0(round(100*low),"% of the cells have expected counts below 5: use Fisher's exact test or the simulated p-value."))
  rowp<-100*prop.table(tab,1)
  list(tables=list("Test"=res,"Observed counts"=as_df(tab),"Expected counts"=as_df(ch$expected),
                   "Standardized residuals"=as_df(ch$stdres),"Row percentages"=as_df(rowp)),
       plots=c("Proportions"="prop","Standardized residuals"="resid"),
       plot_vars=NULL,
       plot_fun=function(type,vars,base_size=12) gg_cs_contingency(tab,ch$stdres,type,a_name,b_name,base_size),
       plot_height=function(type,vars) 450,
       messages=msg,notes=character(0))
}

gg_cs_contingency<-function(tab,stdres,type,a_name,b_name,base_size){
  if(identical(type,"resid")){
    h<-as.data.frame(as.table(stdres))
    colnames(h)<-c("a","b","res")
    return(ggplot2::ggplot(h,ggplot2::aes(x=b,y=a,fill=res))+ggplot2::geom_tile(color="white")+
             ggplot2::geom_text(ggplot2::aes(label=round(res,1)),size=base_size/4)+
             ggplot2::scale_fill_gradient2(low="#2166AC",mid="white",high="#B2182B",name="Std. residual")+
             ggplot2::labs(x=b_name,y=a_name,caption="|residual| > 2: more (red) or fewer (blue) observations than expected")+
             cs_theme(base_size)+ggplot2::theme(legend.position="right"))
  }
  h<-as.data.frame(tab)
  colnames(h)<-c("a","b","n")
  ggplot2::ggplot(h,ggplot2::aes(x=a,y=n,fill=b))+ggplot2::geom_col(position="fill")+
    ggplot2::scale_y_continuous(labels=function(x) paste0(100*x,"%"))+
    ggplot2::labs(x=a_name,y="Proportion",fill=b_name)+cs_theme(base_size)
}

# ---- 5. Regression ------------------------------------------------------------------------------

#' @export
cs_regression<-function(d,y,xnum=character(0),xfac=character(0),standardize=FALSE,alpha=0.05,conf=0.95){
  if(!length(xnum)&&!length(xfac)) stop("Choose at least one predictor")
  xnum<-setdiff(xnum,y)
  dd<-data.frame(d[,c(y,xnum),drop=FALSE],check.names=FALSE)
  for(f in xfac) dd[[f]]<-cs_factor(d,f)
  n0<-nrow(dd)
  dd<-dd[stats::complete.cases(dd),,drop=FALSE]
  if(nrow(dd)<length(c(xnum,xfac))+3) stop("Too few complete observations for the number of predictors")
  if(isTRUE(standardize)) for(v in xnum) dd[[v]]<-as.numeric(scale(dd[[v]]))
  bq<-function(v) paste0("`",v,"`")
  form<-stats::as.formula(paste(bq(y),"~",paste(bq(c(xnum,xfac)),collapse=" + ")))
  fit<-stats::lm(form,data=dd)
  s<-summary(fit)
  cf<-s$coefficients
  ci<-suppressMessages(stats::confint(fit,level=conf))
  coef<-data.frame(Term=gsub("`","",rownames(cf)),Estimate=cf[,1],SE=cf[,2],t=cf[,3],p=cf[,4],`CI lower`=ci[,1],`CI upper`=ci[,2],check.names=FALSE)
  fs<-s$fstatistic
  pf<-if(is.null(fs)) NA else stats::pf(fs[1],fs[2],fs[3],lower.tail=FALSE)
  fit_tab<-data.frame(N=nrow(dd),`Excluded (missing values)`=n0-nrow(dd),`R squared`=s$r.squared,`Adjusted R squared`=s$adj.r.squared,
                      `Residual SE`=s$sigma,F=if(is.null(fs)) NA else unname(fs[1]),`df 1`=if(is.null(fs)) NA else unname(fs[2]),
                      `df 2`=if(is.null(fs)) NA else unname(fs[3]),p=unname(pf),AIC=stats::AIC(fit),check.names=FALSE)
  a<-stats::anova(fit)
  an<-data.frame(Term=gsub("`","",trimws(rownames(a))),Df=a$Df,`Sum Sq`=a$`Sum Sq`,`Mean Sq`=a$`Mean Sq`,F=a$`F value`,p=a$`Pr(>F)`,check.names=FALSE)
  res<-stats::residuals(fit); fv<-stats::fitted(fit)
  sw<-cs_shapiro(res)
  # Breusch-Pagan (studentized, Koenker): n R^2 of the regression of the squared residuals on the predictors
  X<-stats::model.matrix(fit)
  bp_fit<-stats::lm.fit(X,res^2)
  r2<-1-sum(bp_fit$residuals^2)/sum((res^2-mean(res^2))^2)
  bp<-nrow(dd)*r2; bp_df<-ncol(X)-1
  checks<-data.frame(Check=c("Normality of residuals (Shapiro-Wilk)","Constant variance (Breusch-Pagan)"),
                     Statistic=c(sw[["W"]],bp),df=c(NA,bp_df),p=c(sw[["p"]],stats::pchisq(bp,bp_df,lower.tail=FALSE)),check.names=FALSE)
  checks$Result<-ifelse(is.na(checks$p),"Not computed",ifelse(checks$p>=alpha,"OK","Violated"))
  tables<-list("Coefficients"=coef,"Model fit"=fit_tab,"ANOVA (sequential)"=an,"Residual checks"=checks)
  if(length(xnum)>=2){
    vif<-vapply(xnum,function(v){
      o<-setdiff(xnum,v)
      r2<-summary(stats::lm(stats::as.formula(paste(bq(v),"~",paste(bq(o),collapse="+"))),data=dd))$r.squared
      1/(1-r2)
    },numeric(1))
    tables[["Collinearity (VIF)"]]<-data.frame(Predictor=xnum,VIF=vif,Result=ifelse(vif>10,"High collinearity",ifelse(vif>5,"Moderate","OK")),check.names=FALSE)
  }
  sig<-coef$Term[coef$Term!="(Intercept)"&coef$p<alpha]
  msg<-c(paste0("Model: ",y," ~ ",paste(c(xnum,xfac),collapse=" + ")," (n = ",nrow(dd),"). R squared = ",round(s$r.squared,3),
                " (adjusted ",round(s$adj.r.squared,3),"); F test p ",ifelse(pf<0.001,"< 0.001",paste0("= ",formatC(pf,format="f",digits=3))),"."),
         if(length(sig)) paste0("Significant terms (p < ",alpha,"): ",paste(sig,collapse=", "),".") else paste0("No term significant at p < ",alpha,"."))
  if(any(checks$p<alpha,na.rm=TRUE)) msg<-c(msg,"Some residual checks failed (see Residual checks): consider transforming the response or a GLM.")
  if(!is.null(tables[["Collinearity (VIF)"]])&&any(tables[["Collinearity (VIF)"]]$VIF>5)) msg<-c(msg,"Some predictors are collinear (VIF > 5): their coefficients are unstable.")
  simple<-length(xnum)==1&&!length(xfac)
  plots<-c(if(simple) c("Fitted line"="line"),"Observed vs fitted"="obsfit","Residuals vs fitted"="resfit","Residual Q-Q"="resqq","Cook's distance"="cook")
  diag<-data.frame(id=rownames(dd),observed=dd[[y]],fitted=fv,residual=res,std=stats::rstandard(fit),cook=stats::cooks.distance(fit))
  list(tables=tables,plots=plots,plot_vars=NULL,
       plot_fun=function(type,vars,base_size=12) gg_cs_regression(dd,y,xnum,diag,type,base_size,conf),
       plot_height=function(type,vars) 450,
       messages=msg,notes=character(0))
}

gg_cs_regression<-function(dd,y,xnum,diag,type,base_size,conf){
  p<-switch(type,
            line=ggplot2::ggplot(data.frame(x=dd[[xnum[1]]],y=dd[[y]]),ggplot2::aes(x=x,y=y))+ggplot2::geom_point(alpha=0.7)+
              ggplot2::geom_smooth(method="lm",formula=y~x,color="#D7301F",level=conf)+ggplot2::labs(x=xnum[1],y=y),
            resfit=ggplot2::ggplot(diag,ggplot2::aes(x=fitted,y=residual))+ggplot2::geom_hline(yintercept=0,linetype=2,color="gray50")+
              ggplot2::geom_point(alpha=0.7)+ggplot2::labs(x="Fitted values",y="Residuals"),
            resqq=ggplot2::ggplot(diag,ggplot2::aes(sample=std))+ggplot2::stat_qq()+ggplot2::stat_qq_line(color="#D7301F")+
              ggplot2::labs(x="Theoretical quantiles",y="Standardized residuals"),
            cook=ggplot2::ggplot(transform(diag,idx=seq_len(nrow(diag))),ggplot2::aes(x=idx,y=cook))+ggplot2::geom_col(fill="gray40")+
              ggplot2::geom_hline(yintercept=4/nrow(diag),linetype=2,color="#D7301F")+
              ggplot2::labs(x="Observation",y="Cook's distance",caption="Dashed line: 4/n"),
            ggplot2::ggplot(diag,ggplot2::aes(x=fitted,y=observed))+ggplot2::geom_abline(intercept=0,slope=1,linetype=2,color="gray50")+
              ggplot2::geom_point(alpha=0.7)+ggplot2::labs(x="Fitted values",y=paste("Observed",y)))
  p+cs_theme(base_size)
}

# ---- 6. PERMANOVA -------------------------------------------------------------------------------
# Permutational multivariate analysis of variance as described by Anderson (2001, 2017) and
# Anderson, Gorley & Clarke (2008, PERMANOVA+ for PRIMER):
#  - partitioning of Gower's centred matrix G = (I - 11'/N)(-d^2/2)(I - 11'/N): SS = tr(Q G), where
#    Q is the projector of the term (difference of the hat matrices of two models);
#  - fixed and random factors, crossed or nested; sums of squares Type I (sequential), II or III
#    (sum-to-zero coding of the effects);
#  - expected mean squares (EMS) after Cornfield & Tukey (1956), with fixed effects summing to zero
#    (option), coefficients by the synthesis of Hartley (1967) (also for unbalanced designs);
#    pseudo-F with the denominator (a mean square or a linear combination of mean squares) that
#    matches the EMS of the term under its null hypothesis;
#  - P-values by permutation of the exchangeable units given by the denominator (Anderson & ter
#    Braak 2003): raw data, residuals under a reduced model (Freedman & Lane 1983) or residuals under
#    the full model (ter Braak 1992); P = (no. F* >= F + 1)/(no. permutations + 1); number of unique
#    values of F* under permutation;
#  - Monte Carlo P-values from the asymptotic permutation distribution (Anderson & Robinson 2003):
#    numerator and denominator as linear forms in chi-square variables with the PCO eigenvalues;
#  - components of variation (S() fixed, V() random) from the mean squares and the EMS;
#  - pair-wise pseudo-t tests (no correction, as in PERMANOVA+), PERMDISP (Anderson 2006, vegan
#    betadisper) and the pseudo-F2 for heterogeneous dispersions (Anderson et al. 2017, one-way).

# Gower's centred matrix of a distance matrix
#' @export
cs_gower<-function(D){
  A<--0.5*as.matrix(D)^2
  A-outer(rowMeans(A),colMeans(A),"+")+mean(A)
}

# terms of a design: the factors and their interactions; a factor nested in another one does not
# interact with it (or with the factors it is nested in)
#' @export
cs_pm_terms<-function(fnames,nest){
  nest<-stats::setNames(as.character(nest),fnames)
  nest[is.na(nest)|!nest%in%fnames]<-""
  anc<-function(f){
    a<-character(0); p<-nest[[f]]
    while(nzchar(p)&&!p%in%a){ a<-c(a,p); p<-nest[[p]] }
    a
  }
  lab1<-function(f) if(nzchar(nest[[f]])) paste0(f,"(",lab1(nest[[f]]),")") else f
  terms<-list()
  for(size in seq_along(fnames)){
    for(S in utils::combn(fnames,size,simplify=FALSE)){
      if(any(vapply(S,function(f) any(anc(f)%in%S),logical(1)))) next
      A<-setdiff(unique(unlist(lapply(S,anc))),S)
      terms[[length(terms)+1]]<-list(S=S,A=A,full=c(S,A),label=paste(vapply(S,lab1,""),collapse="x"))
    }
  }
  terms
}

# columns of a term with sum-to-zero coding; a nested term is coded within each cell of the
# factors it is nested in (levels present in that cell only)
cs_pm_cols<-function(dsg,S,A){
  N<-nrow(dsg)
  code<-function(f,rows){
    x<-droplevels(factor(dsg[[f]][rows]))
    if(nlevels(x)<2) return(NULL)
    stats::contr.sum(nlevels(x))[as.integer(x),,drop=FALSE]
  }
  rowkron<-function(a,b){
    out<-matrix(0,nrow(a),ncol(a)*ncol(b)); k<-0
    for(i in seq_len(ncol(a))) for(j in seq_len(ncol(b))){ k<-k+1; out[,k]<-a[,i]*b[,j] }
    out
  }
  build<-function(rows){
    M<-matrix(1,length(rows),1)
    for(f in S){
      cf<-code(f,rows)
      if(is.null(cf)) return(NULL)
      M<-rowkron(M,cf)
    }
    M
  }
  if(!length(A)){
    M<-build(seq_len(N))
    return(if(is.null(M)) matrix(0,N,0) else M)
  }
  cell<-interaction(dsg[,A,drop=FALSE],drop=TRUE)
  blocks<-list()
  for(cl in levels(cell)){
    rows<-which(cell==cl)
    M<-build(rows)
    if(is.null(M)) next
    B<-matrix(0,N,ncol(M)); B[rows,]<-M
    blocks[[length(blocks)+1]]<-B
  }
  if(!length(blocks)) return(matrix(0,N,0))
  do.call(cbind,blocks)
}

# hat matrix of the model with an intercept and the columns X
cs_hat<-function(X,N){
  X<-cbind(1,X)
  q<-qr(X,tol=1e-7)
  Q<-qr.Q(q)[,seq_len(q$rank),drop=FALSE]
  list(H=tcrossprod(Q),rank=q$rank)
}

cs_cells<-function(dsg,full) if(length(full)) interaction(dsg[,full,drop=FALSE],drop=TRUE) else factor(rep(1,nrow(dsg)))

# block permutation: units (cells) exchanged among units of the same size, within 'strata'
cs_block_perm<-function(units,strata=NULL){
  N<-length(units)
  u<-as.integer(factor(units))
  rows<-split(seq_len(N),u)
  size<-lengths(rows)
  st<-if(is.null(strata)) rep(1,length(rows)) else vapply(rows,function(r) as.integer(strata[r[1]]),integer(1))
  key<-paste(size,st)
  pi<-seq_len(N)
  for(k in unique(key)){
    idx<-which(key==k)
    if(length(idx)<2) next
    to<-idx[sample.int(length(idx))]
    for(j in seq_along(idx)) pi[rows[[idx[j]]]]<-rows[[to[j]]]
  }
  pi
}

#' @export
# exclude: labels of terms removed from the model (their variation goes to the residual), as
# 'Pooling or excluding terms' in PERMANOVA+ (e.g. the highest-order interaction of a design
# without replication)
cs_permanova_core<-function(D,dsg,factors,cov=NULL,ss="III",method="reduced",perm=999,seed=NULL,mc=FALSE,sum_zero=TRUE,exclude=NULL){
  D<-as.matrix(D)
  N<-nrow(D)
  G<-cs_gower(D)
  fn<-as.character(factors$name)
  ftype<-stats::setNames(as.character(factors$type),fn)
  terms<-cs_pm_terms(fn,factors$nest)
  for(i in seq_along(terms)){
    terms[[i]]$X<-cs_pm_cols(dsg,terms[[i]]$S,terms[[i]]$A)
    terms[[i]]$random<-any(ftype[terms[[i]]$S]=="random")
    terms[[i]]$cov<-FALSE
  }
  notes<-character(0)
  dropped<-vapply(terms,function(t) ncol(t$X)==0,logical(1))
  if(any(dropped)) notes<-c(notes,paste0("Terms without degrees of freedom (removed): ",paste(vapply(terms[dropped],function(t) t$label,""),collapse=", ")))
  terms<-terms[!dropped]
  excl<-vapply(terms,function(t) t$label%in%exclude,logical(1))
  if(any(excl)){
    notes<-c(notes,paste0("Excluded terms (pooled with the residual): ",paste(vapply(terms[excl],function(t) t$label,""),collapse=", ")))
    terms<-terms[!excl]
  }
  if(!is.null(cov)&&ncol(cov)){
    cterms<-lapply(colnames(cov),function(v) list(S=v,A=character(0),full=character(0),label=v,random=FALSE,cov=TRUE,
                                                     X=matrix(cov[[v]]-mean(cov[[v]]),ncol=1)))
    terms<-c(cterms,terms)
  }
  nt<-length(terms)
  if(!nt) stop("no term to test")
  labels<-vapply(terms,function(t) t$label,"")
  Xall<-function(set) if(length(set)) do.call(cbind,lapply(terms[set],function(t) t$X)) else matrix(0,N,0)
  cache<-new.env()
  hat<-function(set){
    key<-paste0("k",paste(sort(set),collapse=","))
    if(is.null(cache[[key]])) cache[[key]]<-cs_hat(Xall(set),N)
    cache[[key]]
  }
  contains<-function(u,t){ # term u contains term t (u is of higher order)
    if(terms[[t]]$cov||terms[[u]]$cov) return(FALSE)
    u!=t&&all(terms[[t]]$full%in%terms[[u]]$full)
  }
  full<-hat(seq_len(nt))
  df_res<-N-full$rank
  if(df_res<1) stop("no residual degrees of freedom: the design has no replication within the cells; exclude the highest-order interaction (Exclude terms)")
  Qres<-diag(N)-full$H
  # projector of each term (difference of two models) and its reduced model
  for(t in seq_len(nt)){
    a<-switch(ss,
              I=seq_len(t),
              II={M<-setdiff(which(!vapply(seq_len(nt),function(u) contains(u,t),logical(1))),t); c(M,t)},
              seq_len(nt))
    b<-setdiff(a,t)
    ha<-hat(a); hb<-hat(b)
    terms[[t]]$Q<-ha$H-hb$H
    terms[[t]]$b<-b
    terms[[t]]$df<-ha$rank-hb$rank
  }
  keep<-vapply(terms,function(t) t$df>0,logical(1))
  if(!all(keep)){
    notes<-c(notes,paste0("Terms aliased with others (no degrees of freedom left, removed): ",paste(labels[!keep],collapse=", ")))
    terms<-terms[keep]; nt<-length(terms); labels<-labels[keep]
  }
  SS<-vapply(terms,function(t) sum(t$Q*G),numeric(1))
  df<-vapply(terms,function(t) t$df,numeric(1))
  SSres<-sum(Qres*G)
  MS<-SS/df; MSres<-SSres/df_res
  # ---- EMS: coefficients of the components (columns: terms, then the residual)
  nc<-nt+1
  C<-matrix(0,nc,nc,dimnames=list(c(labels,"Res"),c(labels,"Res")))
  C[,nc]<-1
  for(t in seq_len(nt)){
    for(u in seq_len(nt)){
      inc<-if(u==t) TRUE else if(terms[[t]]$cov||terms[[u]]$cov) FALSE else{
        sup<-all(terms[[t]]$full%in%terms[[u]]$full)
        live<-setdiff(terms[[u]]$S,terms[[t]]$full)
        sup&&(!isTRUE(sum_zero)||all(ftype[live]=="random"))
      }
      if(!inc) next
      Z<-if(terms[[u]]$cov) terms[[u]]$X else stats::model.matrix(~cell-1,data.frame(cell=cs_cells(dsg,terms[[u]]$full)))
      C[t,u]<-sum(terms[[t]]$Q*tcrossprod(Z))/df[t]
    }
  }
  comp_name<-c(ifelse(vapply(terms,function(t) t$random,logical(1)),paste0("V(",labels,")"),paste0("S(",labels,")")),"V(Res)")
  MSall<-c(MS,MSres); dfall<-c(df,df_res)
  # ---- denominator of each pseudo-F (a mean square or a linear combination of mean squares)
  den<-vector("list",nt)
  for(t in seq_len(nt)){
    target<-C[t,]; target[t]<-0
    sup<-abs(target)>1e-10
    cand<-setdiff(which(vapply(seq_len(nc),function(d) all(abs(C[d,!sup])<1e-10),logical(1))),t)
    w<-NULL
    for(d in cand) if(max(abs(C[d,]-target))<1e-8*max(1,max(abs(target)))){ w<-stats::setNames(1,d); break }
    if(is.null(w)&&length(cand)){
      sol<-tryCatch(qr.solve(t(C[cand,,drop=FALSE]),target),error=function(e) NULL)
      if(!is.null(sol)&&max(abs(colSums(C[cand,,drop=FALSE]*sol)-target))<1e-6*max(1,max(abs(target)))){
        sol[abs(sol)<1e-10]<-0
        w<-stats::setNames(sol[sol!=0],cand[sol!=0])
      }
    }
    if(is.null(w)){
      notes<-c(notes,paste0(labels[t],": no exact denominator from the EMS; the residual was used"))
      w<-stats::setNames(1,nc)
    }
    d<-as.integer(names(w))
    dms<-sum(w*MSall[d])
    ddf<-if(length(d)==1) dfall[d] else dms^2/sum((w*MSall[d])^2/dfall[d])
    # exchangeable units: the cells of the denominator term (of the largest weight), or the samples
    main<-d[which.max(abs(w))]
    units<-if(main==nc) seq_len(N) else as.integer(cs_cells(dsg,terms[[main]]$full))
    den[[t]]<-list(w=w,d=d,ms=dms,df=ddf,units=units)
  }
  Fval<-vapply(seq_len(nt),function(t) MS[t]/den[[t]]$ms,numeric(1))
  # ---- permutations
  if(!is.null(seed)&&!is.na(seed)) set.seed(seed)
  P<-U<-PMC<-rep(NA_real_,nt)
  Qof<-function(d) if(d==nc) Qres else terms[[d]]$Q
  for(t in seq_len(nt)){
    if(perm<1) break
    dn<-den[[t]]
    # the random terms in the EMS of the term are its errors: they stay in the residuals that are
    # permuted (Anderson & ter Braak 2003); the other terms are removed (reduced or full model)
    err<-setdiff(which(abs(C[t,seq_len(nt)])>1e-10),t)
    Gm<-switch(method,
               raw=G,
               full={R<-diag(N)-hat(setdiff(seq_len(nt),err))$H; R%*%G%*%R},
               {R<-diag(N)-hat(setdiff(terms[[t]]$b,err))$H; R%*%G%*%R})
    Qt<-terms[[t]]$Q
    Qd<-lapply(dn$d,Qof)
    strata<-if(identical(method,"raw")&&length(terms[[t]]$A)) cs_cells(dsg,terms[[t]]$A) else NULL
    stat<-function(Gp){
      num<-sum(Qt*Gp)/df[t]
      dd<-sum(vapply(seq_along(dn$d),function(k) dn$w[k]*sum(Qd[[k]]*Gp)/dfall[dn$d[k]],numeric(1)))
      num/dd
    }
    Fp<-numeric(perm)
    for(i in seq_len(perm)){
      pi<-cs_block_perm(dn$units,strata)
      Fp[i]<-stat(Gm[pi,pi])
    }
    Fp[!is.finite(Fp)]<--Inf
    P[t]<-(sum(Fp>=Fval[t]-1e-10*abs(Fval[t]))+1)/(perm+1)
    U[t]<-length(unique(round(Fp,8)))
    if(isTRUE(mc)){
      ev<-eigen(Gm,symmetric=TRUE,only.values=TRUE)$values
      ev<-ev[abs(ev)>1e-10*max(abs(ev))]
      K<-length(ev)
      num<-matrix(stats::rchisq(perm*K,df[t]),perm,K)%*%ev/df[t]
      dd<-matrix(stats::rchisq(perm*K,dn$df),perm,K)%*%ev/dn$df
      Fmc<-as.vector(num/dd)
      PMC[t]<-(sum(Fmc>=Fval[t])+1)/(perm+1)
    }
  }
  # ---- components of variation
  comp<-tryCatch(solve(C,MSall),error=function(e) rep(NA_real_,nc))
  tab<-data.frame(Source=c(labels,"Res","Total"),df=c(df,df_res,N-1),SS=c(SS,SSres,sum(diag(G))),MS=c(MS,MSres,NA),
                  `Pseudo-F`=c(Fval,NA,NA),`p (perm)`=c(P,NA,NA),`Unique perms`=c(U,NA,NA),check.names=FALSE)
  if(isTRUE(mc)) tab$`p (MC)`<-c(PMC,NA,NA)
  ems_txt<-vapply(seq_len(nc),function(t){
    idx<-c(nc,rev(seq_len(nt)))
    idx<-idx[abs(C[t,idx])>1e-10]
    paste(paste0(signif(C[t,idx],4),"*",comp_name[idx]),collapse=" + ")
  },"")
  den_txt<-vapply(seq_len(nt),function(t){
    dn<-den[[t]]
    paste(paste0(signif(dn$w,4),"*",c(labels,"Res")[dn$d]),collapse=" + ")
  },"")
  ems<-data.frame(Source=c(labels,"Res"),EMS=ems_txt,Denominator=c(den_txt,""),`Num df`=c(df,NA),
                  `Den df`=c(vapply(den,function(x) x$df,numeric(1)),NA),check.names=FALSE)
  comps<-data.frame(Source=c(labels,"Res"),Component=comp_name,Type=c(ifelse(vapply(terms,function(t) t$random,logical(1)),"Random","Fixed"),"Random"),
                    Estimate=comp,`Sq. root`=ifelse(is.na(comp),NA,sign(comp)*sqrt(abs(comp))),check.names=FALSE)
  list(table=tab,ems=ems,components=comps,terms=terms,G=G,notes=notes,labels=labels,H=full$H,
       den_ms=vapply(den,function(x) x$ms,numeric(1)),den_df=vapply(den,function(x) x$df,numeric(1)),
       factor_terms=labels[!vapply(terms,function(t) t$cov,logical(1))])
}

# pseudo-F2 of Anderson et al. (2017) for heterogeneous dispersions (one-way), P by permutation
#' @export
cs_permanova_f2<-function(D,g,perm=999,seed=NULL){
  D2<-as.matrix(D)^2
  g<-droplevels(as.factor(g))
  N<-length(g)
  sst<-sum(D2)/(2*N)
  f2<-function(gg){
    lv<-split(seq_len(N),gg)
    n<-lengths(lv)
    W<-vapply(lv,function(i) sum(D2[i,i])/(2*length(i)),numeric(1))
    (sst-sum(W))/sum((1-n/N)*W/(n-1))
  }
  F0<-f2(g)
  if(!is.null(seed)&&!is.na(seed)) set.seed(seed)
  Fp<-vapply(seq_len(perm),function(i) f2(g[sample.int(N)]),numeric(1))
  data.frame(Test="Pseudo-F2 (heterogeneous dispersions)",`Pseudo-F2`=F0,`p (perm)`=(sum(Fp>=F0-1e-10*abs(F0))+1)/(perm+1),
             `Unique perms`=length(unique(round(Fp,8))),check.names=FALSE)
}

# PCO of a Gower matrix: the first k axes and the percentage of the total variation
cs_pco<-function(G,k=2){
  e<-eigen(G,symmetric=TRUE)
  pos<-which(e$values>1e-10*max(abs(e$values)))
  k<-min(k,length(pos))
  sc<-e$vectors[,seq_len(k),drop=FALSE]%*%diag(sqrt(e$values[seq_len(k)]),k)
  if(k<2) sc<-cbind(sc,0)
  list(scores=sc,pct=100*e$values[1:2]/sum(e$values))
}

# distances among the centroids of groups (rows of each group), from the Gower matrix
cs_centroid_dist<-function(G,groups){
  k<-length(groups)
  Gb<-matrix(0,k,k)
  for(a in seq_len(k)) for(b in seq_len(k)) Gb[a,b]<-mean(G[groups[[a]],groups[[b]]])
  d<-outer(diag(Gb),diag(Gb),"+")-2*Gb
  stats::as.dist(sqrt(pmax(d,0)))
}

#' @export
cs_permanova<-function(x,dsg,factors,cov=NULL,method_dist="bray",transf="none",ss="III",perm_method="reduced",perm=999,seed=NULL,
                       mc=FALSE,sum_zero=TRUE,pair_factor=NULL,pair_within=NULL,disp_factor=NULL,disp_type="centroid",f2=FALSE,alpha=0.05,D=NULL,exclude=NULL){
  fn<-as.character(factors$name)
  if(!length(fn)) stop("choose at least one factor")
  if(anyDuplicated(fn)) stop("the same Factor-Attribute column was chosen twice")
  ok<-stats::complete.cases(dsg[,fn,drop=FALSE])
  if(is.null(D)) ok<-ok&stats::complete.cases(x)
  if(!is.null(cov)) ok<-ok&stats::complete.cases(cov)
  if(sum(ok)<4) stop("fewer than 4 complete observations")
  dsg<-droplevels(dsg[ok,fn,drop=FALSE])
  for(f in fn) dsg[[f]]<-as.factor(dsg[[f]])
  if(!is.null(cov)) cov<-cov[ok,,drop=FALSE]
  D<-if(is.null(D)) cs_dist(x[ok,,drop=FALSE],method_dist,transf) else stats::as.dist(as.matrix(D)[ok,ok])
  core<-cs_permanova_core(D,dsg,factors,cov,ss,perm_method,perm,seed,mc,sum_zero,exclude)
  tables<-list("PERMANOVA table"=core$table,"Expected mean squares"=core$ems,"Components of variation"=core$components)
  notes<-c(core$notes,if(sum(!ok)) paste0(sum(!ok)," observation(s) with missing values excluded"))
  msg<-character(0)
  tb<-core$table[seq_along(core$labels),,drop=FALSE]
  sig<-tb$Source[!is.na(tb$`p (perm)`)&tb$`p (perm)`<alpha]
  msg<-c(msg,paste0("PERMANOVA (",method_dist,if(transf!="none") paste0(", ",transf),"; Type ",ss," SS; ",perm," permutations): ",
                    if(length(sig)) paste0("significant terms (p < ",alpha,"): ",paste(sig,collapse=", "),".") else paste0("no term significant at p < ",alpha,".")))
  few<-tb$Source[!is.na(tb$`Unique perms`)&tb$`Unique perms`<100]
  if(length(few)) msg<-c(msg,paste0("Fewer than 100 unique permutations for ",paste(few,collapse=", "),": prefer the Monte Carlo p-value (p (MC))."))
  # pair-wise tests
  pw<-NULL; avgd<-NULL
  if(!is.null(pair_factor)&&pair_factor%in%fn){
    within<-if(!is.null(pair_within)&&pair_within%in%fn&&pair_within!=pair_factor) pair_within else NULL
    Dm<-as.matrix(D)
    wl<-if(is.null(within)) NA else levels(dsg[[within]])
    rows_pw<-list(); rows_av<-list()
    for(w in wl){
      base<-if(is.na(w)) seq_len(nrow(dsg)) else which(dsg[[within]]==w)
      lv<-levels(droplevels(dsg[[pair_factor]][base]))
      if(length(lv)<2) next
      for(l in lv){
        i<-base[dsg[[pair_factor]][base]==l]
        rows_av[[length(rows_av)+1]]<-data.frame(Within=if(is.na(w)) "" else w,Groups=paste(l,"-",l),`Average dissimilarity`=if(length(i)>1) mean(Dm[i,i][lower.tri(Dm[i,i])]) else NA,check.names=FALSE)
      }
      for(pr in utils::combn(lv,2,simplify=FALSE)){
        r<-base[dsg[[pair_factor]][base]%in%pr]
        sub<-droplevels(dsg[r,,drop=FALSE])
        keepf<-fn[vapply(fn,function(f) nlevels(sub[[f]])>1,logical(1))]
        fac2<-factors[factors$name%in%keepf,,drop=FALSE]
        # a factor nested in a removed factor is no longer nested
        fac2$nest[!fac2$nest%in%keepf]<-NA
        res<-tryCatch(cs_permanova_core(stats::as.dist(Dm[r,r]),sub,fac2,if(is.null(cov)) NULL else cov[r,,drop=FALSE],ss,perm_method,perm,seed,mc,sum_zero,exclude),
                      error=function(e) e)
        avg<-mean(Dm[dsg[[pair_factor]]==pr[1]&seq_len(nrow(dsg))%in%r,dsg[[pair_factor]]==pr[2]&seq_len(nrow(dsg))%in%r,drop=FALSE])
        if(inherits(res,"error")){
          rows_pw[[length(rows_pw)+1]]<-data.frame(Within=if(is.na(w)) "" else w,Groups=paste(pr,collapse=", "),t=NA,`p (perm)`=NA,`Unique perms`=NA,
                                                   `Average dissimilarity between`=avg,Note=conditionMessage(res),check.names=FALSE)
          next
        }
        k<-which(res$table$Source==res$labels[vapply(res$terms,function(t) identical(t$S,pair_factor),logical(1))][1])
        rows_pw[[length(rows_pw)+1]]<-data.frame(Within=if(is.na(w)) "" else w,Groups=paste(pr,collapse=", "),t=sqrt(res$table$`Pseudo-F`[k]),
                                                 `p (perm)`=res$table$`p (perm)`[k],`Unique perms`=res$table$`Unique perms`[k],
                                                 `p (MC)`=if(isTRUE(mc)) res$table$`p (MC)`[k] else NA,
                                                 `Average dissimilarity between`=avg,Note="",check.names=FALSE)
      }
    }
    if(length(rows_pw)){
      pw<-do.call(rbind,rows_pw)
      if(!isTRUE(mc)) pw$`p (MC)`<-NULL
      if(is.null(within)) pw$Within<-NULL
      if(all(pw$Note=="")) pw$Note<-NULL
      tables[["Pair-wise tests"]]<-pw
      avgd<-do.call(rbind,rows_av)
      if(is.null(within)) avgd$Within<-NULL
      tables[["Average dissimilarity within groups"]]<-avgd
      nsig<-sum(pw$`p (perm)`<alpha,na.rm=TRUE)
      msg<-c(msg,paste0("Pair-wise tests (",pair_factor,if(!is.null(within)) paste0(" within levels of ",within),"): ",nsig," of ",nrow(pw),
                        " pairs differ (p < ",alpha,", no correction for multiple tests, as in PERMANOVA+)."))
    }
  }
  # PERMDISP
  disp<-NULL
  if(!is.null(disp_factor)&&disp_factor%in%fn){
    g<-dsg[[disp_factor]]
    bd<-vegan::betadisper(D,g,type=disp_type,bias.adjust=FALSE)
    if(!is.null(seed)&&!is.na(seed)) set.seed(seed)
    pt<-vegan::permutest(bd,pairwise=TRUE,permutations=perm)
    a<-pt$tab
    tables[["PERMDISP"]]<-data.frame(Factor=disp_factor,Type=disp_type,F=a[1,"F"],`df 1`=a[1,"Df"],`df 2`=a[2,"Df"],`p (perm)`=a[1,"Pr(>F)"],check.names=FALSE)
    md<-tapply(bd$distances,g,mean); se<-tapply(bd$distances,g,function(z) stats::sd(z)/sqrt(length(z)))
    tables[["PERMDISP means"]]<-data.frame(Group=names(md),N=as.vector(table(g)[names(md)]),`Mean distance`=as.vector(md),SE=as.vector(se),check.names=FALSE)
    pp<-pt$pairwise$permuted
    if(length(pp)) tables[["PERMDISP pair-wise"]]<-data.frame(Groups=gsub("-"," - ",names(pp),fixed=TRUE),`p (perm)`=as.vector(pp),check.names=FALSE)
    disp<-data.frame(group=g,distance=bd$distances)
    msg<-c(msg,paste0("PERMDISP (",disp_factor,", ",disp_type,"): p = ",signif(a[1,"Pr(>F)"],3),
                      if(a[1,"Pr(>F)"]<alpha) " - the dispersions differ: significant PERMANOVA effects may reflect differences in dispersion and/or location." else " - homogeneous dispersions."))
  }
  if(isTRUE(f2)){
    if(length(fn)==1&&is.null(cov)&&factors$type[1]=="fixed"){
      tables[["Pseudo-F2"]]<-cs_permanova_f2(D,dsg[[fn]],perm,seed)
    } else notes<-c(notes,"Pseudo-F2 is available for one-way designs with a fixed factor only")
  }
  G<-core$G
  ft<-core$factor_terms
  color_by<-fn[1]
  plot_fun<-function(type,vars,base_size=12){
    sel<-if(length(vars)) vars[vars%in%ft] else character(0)
    if(identical(type,"centroids")){
      if(!length(sel)) sel<-ft[vapply(core$terms[match(ft,core$labels)],function(t) length(t$S)==1,logical(1))]
      grp<-list(); lab<-character(0); term<-character(0)
      for(s in sel){
        tt<-core$terms[[match(s,core$labels)]]
        cl<-cs_cells(dsg,tt$full)
        for(l in levels(cl)){ grp[[length(grp)+1]]<-which(cl==l); lab<-c(lab,l); term<-c(term,s) }
      }
      validate(need(length(grp)>=2,"Choose terms with 2 or more levels"))
      dc<-cs_centroid_dist(G,grp)
      sc<-stats::cmdscale(dc,k=min(2,length(grp)-1))
      if(ncol(sc)<2) sc<-cbind(sc,0)
      df<-data.frame(x=sc[,1],y=sc[,2],label=lab,Term=term)
      return(ggplot2::ggplot(df,ggplot2::aes(x=x,y=y,color=Term,label=label))+ggplot2::geom_point(size=3)+
               ggplot2::geom_text(vjust=-0.8,size=base_size/3.5,show.legend=FALSE)+
               ggplot2::labs(x="PCO 1",y="PCO 2",title="Distances among centroids",color=NULL)+cs_theme(base_size))
    }
    if(identical(type,"components")){
      cp<-core$components
      cp<-cp[!is.na(cp$Estimate),,drop=FALSE]
      cp$Source<-factor(cp$Source,levels=rev(cp$Source))
      return(ggplot2::ggplot(cp,ggplot2::aes(x=Source,y=`Sq. root`,fill=Type))+ggplot2::geom_col()+ggplot2::coord_flip()+
               ggplot2::labs(x=NULL,y="Square root of the component (dissimilarity units)",fill=NULL)+cs_theme(base_size))
    }
    if(identical(type,"permdisp")&&!is.null(disp)){
      return(ggplot2::ggplot(disp,ggplot2::aes(x=group,y=distance,fill=group))+ggplot2::geom_boxplot(alpha=0.6,outlier.shape=NA)+
               ggplot2::geom_jitter(width=0.15,height=0,size=1.2,alpha=0.6)+
               ggplot2::labs(x=disp_factor,y=paste("Distance to",disp_type))+cs_theme(base_size)+ggplot2::theme(legend.position="none"))
    }
    Gp<-G; ttl<-"PCO of the samples"
    col<-color_by
    if(identical(type,"residual")&&length(sel)){
      X<-do.call(cbind,lapply(core$terms[match(sel,core$labels)],function(t) t$X))
      R<-diag(nrow(G))-cs_hat(X,nrow(G))$H
      Gp<-R%*%G%*%R
      ttl<-paste("PCO after removing:",paste(sel,collapse=", "))
      rest<-setdiff(fn,unique(unlist(lapply(core$terms[match(sel,core$labels)],function(t) t$S))))
      if(length(rest)) col<-rest[1]
    }
    p<-cs_pco(Gp)
    df<-data.frame(x=p$scores[,1],y=p$scores[,2],group=dsg[[col]])
    ggplot2::ggplot(df,ggplot2::aes(x=x,y=y,color=group))+ggplot2::geom_point(size=2,alpha=0.8)+
      ggplot2::labs(x=paste0("PCO 1 (",round(p$pct[1],1),"%)"),y=paste0("PCO 2 (",round(p$pct[2],1),"%)"),title=ttl,color=col)+cs_theme(base_size)
  }
  plots<-c("PCO of the samples"="pco","Distances among centroids"="centroids","Residual PCO (effects removed)"="residual","Components of variation"="components")
  if(!is.null(disp)) plots<-c(plots,"PERMDISP distances"="permdisp")
  # main effects of the factors selected by default (centroids plot)
  main<-ft[vapply(core$terms[match(ft,core$labels)],function(t) length(t$S)==1&&!length(t$A),logical(1))]
  list(tables=tables,plots=plots,plot_vars=ft,plot_var_label="Terms:",plot_vars_selected=if(length(main)) main else ft[1],
       plot_fun=plot_fun,plot_height=function(type,vars) 480,messages=msg,notes=notes)
}

# ---- 7. ANOSIM and Mantel -----------------------------------------------------------------------

#' @export
cs_community_transf<-function(x,transf="none"){
  x<-as.matrix(x)
  switch(transf,
         sqrt=sqrt(x),
         fourth=x^0.25,
         log1p=log1p(x),
         pa=(x>0)*1,
         hellinger=as.matrix(vegan::decostand(x,"hellinger")),
         standardize=scale(x),
         x)
}

#' @export
cs_dist<-function(x,method="bray",transf="none"){
  x<-cs_community_transf(x,transf)
  if(method%in%c("bray","jaccard","kulczynski")&&any(x<0,na.rm=TRUE)) stop("the ",method," distance needs non-negative values")
  d<-suppressWarnings(vegan::vegdist(x,method=method,binary=identical(method,"jaccard")))
  if(any(!is.finite(d))) stop("the ",method," distance is not defined for observations with only zeros: remove them or choose another distance")
  d
}

# distances between the coordinates: great-circle distance (km) for longitude/latitude in degrees,
# Euclidean distance otherwise
#' @export
cs_geo_dist<-function(coords){
  co<-as.matrix(coords[,1:2])
  if(all(abs(co[,1])<=180,na.rm=TRUE)&&all(abs(co[,2])<=90,na.rm=TRUE)){
    rad<-co*pi/180
    n<-nrow(co)
    m<-matrix(0,n,n,dimnames=list(rownames(coords),rownames(coords)))
    for(i in seq_len(n-1)){
      j<-(i+1):n
      dlat<-rad[j,2]-rad[i,2]; dlon<-rad[j,1]-rad[i,1]
      a<-sin(dlat/2)^2+cos(rad[i,2])*cos(rad[j,2])*sin(dlon/2)^2
      m[i,j]<-m[j,i]<-2*6371*asin(pmin(1,sqrt(a)))
    }
    d<-stats::as.dist(m)
    attr(d,"unit")<-"km"
    return(d)
  }
  d<-stats::dist(co)
  attr(d,"unit")<-"coordinate units"
  d
}

#' @export
cs_anosim<-function(x,g,method="bray",transf="none",perm=999,seed=NULL,adjust="holm",alpha=0.05){
  ok<-stats::complete.cases(x)&!is.na(g)
  x<-x[ok,,drop=FALSE]; g<-droplevels(as.factor(g[ok]))
  if(nlevels(g)<2) stop("the factor needs 2 or more levels")
  d<-cs_dist(x,method,transf)
  if(!is.null(seed)&&!is.na(seed)) set.seed(seed)
  a<-vegan::anosim(d,g,permutations=perm)
  glob<-data.frame(Test="ANOSIM",R=unname(a$statistic),`p (perm)`=a$signif,Permutations=perm,N=length(g),Groups=nlevels(g),
                   Distance=method,Transformation=transf,check.names=FALSE)
  dm<-as.matrix(d)
  cb<-utils::combn(levels(g),2)
  pw<-do.call(rbind,lapply(seq_len(ncol(cb)),function(k){
    idx<-which(g%in%cb[,k])
    if(!is.null(seed)&&!is.na(seed)) set.seed(seed)
    ak<-vegan::anosim(stats::as.dist(dm[idx,idx]),droplevels(g[idx]),permutations=perm)
    data.frame(Comparison=paste(cb[1,k],"-",cb[2,k]),R=unname(ak$statistic),`p (perm)`=ak$signif,check.names=FALSE)
  }))
  pw$`p adj`<-stats::p.adjust(pw$`p (perm)`,method=adjust)
  R<-unname(a$statistic)
  # separation of the groups after Clarke & Gorley (2001)
  sep<-if(R>0.75) "well separated" else if(R>0.5) "separated, with some overlap" else if(R>0.25) "overlapping but distinguishable" else "barely separable"
  msg<-paste0("ANOSIM: R = ",round(R,3),", p ",ifelse(a$signif<0.001,"< 0.001",paste0("= ",formatC(a$signif,format="f",digits=3))),
              if(a$signif<alpha) paste0(" - the groups differ in composition; R indicates groups ",sep,".") else " - no significant difference among groups.",
              " (R near 1: groups well separated; near 0: no separation.)")
  if(nlevels(g)>2) msg<-c(msg,paste0(sum(pw$`p adj`<alpha)," of ",nrow(pw)," pairs of groups differ (adjusted p < ",alpha,")."))
  ranks<-data.frame(rank=a$dis.rank,class=a$class.vec)
  list(tables=list("Global test"=glob,"Pairwise tests"=pw),
       plots=c("Ranked dissimilarities"="ranks"),plot_vars=NULL,
       plot_fun=function(type,vars,base_size=12)
         ggplot2::ggplot(ranks,ggplot2::aes(x=class,y=rank,fill=class=="Between"))+
         ggplot2::geom_boxplot(alpha=0.7,varwidth=TRUE)+
         ggplot2::scale_fill_manual(values=c("TRUE"="gray70","FALSE"="#74A9CF"),guide="none")+
         ggplot2::labs(x=NULL,y="Rank of dissimilarity",title=paste0("R = ",round(R,3),", p = ",signif(a$signif,3)))+
         cs_theme(base_size),
       plot_height=function(type,vars) 450,
       messages=msg,notes=character(0))
}

#' @export
cs_mantel<-function(dx,dy,dz=NULL,labels=c("X","Y","Z"),method="pearson",perm=999,seed=NULL,alpha=0.05){
  if(!is.null(seed)&&!is.na(seed)) set.seed(seed)
  m<-if(is.null(dz)) vegan::mantel(dx,dy,method=method,permutations=perm) else vegan::mantel.partial(dx,dy,dz,method=method,permutations=perm)
  test<-if(is.null(dz)) paste("Mantel:",labels[1],"x",labels[2]) else paste0("Partial Mantel: ",labels[1]," x ",labels[2]," | ",labels[3])
  tab<-data.frame(Test=test,r=unname(m$statistic),`p (perm)`=m$signif,Method=method,Permutations=perm,N=attr(dx,"Size"),check.names=FALSE)
  msg<-paste0(test,": r = ",round(m$statistic,3),", p ",ifelse(m$signif<0.001,"< 0.001",paste0("= ",formatC(m$signif,format="f",digits=3))),
              if(m$signif<alpha) " - the distance matrices are correlated" else " - no significant correlation",
              if(!is.null(dz)) paste0(" (controlling for ",labels[3],").") else ".")
  sc<-data.frame(x=as.vector(dx),y=as.vector(dy))
  list(tables=list("Mantel test"=tab),
       plots=c("Distance scatter"="scatter"),plot_vars=NULL,
       plot_fun=function(type,vars,base_size=12)
         ggplot2::ggplot(sc,ggplot2::aes(x=x,y=y))+ggplot2::geom_point(alpha=0.35,size=1)+
         ggplot2::geom_smooth(method="loess",formula=y~x,color="#D7301F",se=FALSE)+
         ggplot2::labs(x=paste("Distance:",labels[1]),y=paste("Distance:",labels[2]),title=paste0("r = ",round(m$statistic,3),", p = ",signif(m$signif,3)))+
         cs_theme(base_size),
       plot_height=function(type,vars) 450,
       messages=msg,notes=character(0))
}

# ---- Non-parametric: Friedman test (groups within blocks) ------------------------------------------
# one value per block and group (the mean when there are replicates); blocks without every group are
# left out. Effect size: Kendall's W. Post-hoc: Wilcoxon signed-rank tests paired by block
#' @export
cs_friedman<-function(d,vars,g,block,g_name="Groups",block_name="Blocks",adjust="holm",alpha=0.05){
  tabs<-list(); post<-list(); desc<-list(); long<-list(); notes<-character(0); msg<-character(0); first_p<-list()
  for(v in vars){
    ok<-!is.na(d[[v]])&!is.na(g)&!is.na(block)
    y<-d[[v]][ok]; gg<-droplevels(as.factor(g[ok])); bb<-droplevels(as.factor(block[ok]))
    rep_cells<-any(table(bb,gg)>1)
    m<-tapply(y,list(bb,gg),mean)
    m<-m[stats::complete.cases(m),,drop=FALSE]
    if(nrow(m)<2||ncol(m)<2){
      notes<-c(notes,paste0(v,": fewer than 2 complete blocks (each block needs every group)"))
      next
    }
    if(rep_cells) notes<-c(notes,paste0(v,": several observations per block and group: their mean was used"))
    ft<-stats::friedman.test(m)
    b<-nrow(m); k<-ncol(m)
    W<-unname(ft$statistic)/(b*(k-1))
    tabs[[v]]<-data.frame(Variable=v,Term=g_name,Blocks=b,Groups=k,`Friedman chi-squared`=unname(ft$statistic),df=unname(ft$parameter),p=ft$p.value,
                          `Kendall's W`=W,check.names=FALSE)
    cb<-utils::combn(colnames(m),2)
    pw<-do.call(rbind,lapply(seq_len(ncol(cb)),function(j){
      a<-cb[1,j]; c2<-cb[2,j]
      w<-suppressWarnings(stats::wilcox.test(m[,c2],m[,a],paired=TRUE,exact=FALSE))
      data.frame(Variable=v,Comparison=paste(c2,"-",a),`Median difference`=stats::median(m[,c2]-m[,a]),V=unname(w$statistic),p=w$p.value,check.names=FALSE)
    }))
    pw$`p adj`<-stats::p.adjust(pw$p,adjust)
    pw$Method<-paste0("Wilcoxon signed-rank paired by ",block_name," (",adjust,")")
    post[[v]]<-pw
    lg<-data.frame(variable=v,group=factor(rep(colnames(m),each=b),levels=colnames(m)),value=as.vector(m),block=rep(rownames(m),k))
    long[[v]]<-lg
    desc[[v]]<-cs_describe(lg$value,lg$group,v)
    first_p[[v]]<-data.frame(Variable=v,p=ft$p.value)
    msg<-c(msg,paste0(v,": Friedman chi-squared = ",signif(ft$statistic,4)," (",b," blocks), p ",ifelse(ft$p.value<0.001,"< 0.001",paste0("= ",formatC(ft$p.value,format="f",digits=3))),
                      if(ft$p.value<alpha) " - the groups differ (consistent ranks within the blocks)." else " - no significant difference among the groups.",
                      " Kendall's W = ",round(W,2),"."))
  }
  if(!length(tabs)) stop(paste(c("No variable could be tested.",notes),collapse=" "))
  long<-do.call(rbind,long)
  long$variable<-factor(long$variable,levels=unique(long$variable))
  pvars<-levels(long$variable)
  fp<-do.call(rbind,first_p)
  list(tables=list("Friedman table"=do.call(rbind,tabs),"Post-hoc comparisons"=do.call(rbind,post),"Descriptives (block values)"=do.call(rbind,desc)),
       plots=c("Boxplot"="box","Block lines"="pairs"),plot_vars=pvars,
       plot_fun=function(type,vars,base_size=12){
         pl<-if(identical(type,"pairs")) data.frame(variable=long$variable,pair=long$block,group=long$group,value=long$value) else NULL
         gg_cs_groups(long[,c("variable","group","value")],type,vars,base_size,pairs=pl,ptab=fp,x_lab=g_name)
       },
       plot_height=function(type,vars) cs_height(length(if(length(vars)) vars else pvars)),
       messages=msg,notes=unique(notes))
}

# ---- Parametric: generalized linear models ---------------------------------------------------------
# families of stats::glm and the negative binomial (MASS::glm.nb; MASS is distributed with R)
cs_glm_families<-c("Gaussian (normal)"="gaussian","Poisson (counts)"="poisson","Quasi-Poisson (overdispersed counts)"="quasipoisson",
                   "Negative binomial (overdispersed counts)"="negbin","Binomial (presence/absence, proportions)"="binomial",
                   "Quasi-binomial (overdispersed proportions)"="quasibinomial","Gamma (positive continuous)"="Gamma",
                   "Inverse Gaussian (positive continuous)"="inverse.gaussian")
cs_glm_links<-list(gaussian=c("identity","log","inverse"),poisson=c("log","identity","sqrt"),quasipoisson=c("log","identity","sqrt"),
                   negbin=c("log","identity","sqrt"),binomial=c("logit","probit","cloglog","log"),quasibinomial=c("logit","probit","cloglog","log"),
                   Gamma=c("inverse","log","identity"),inverse.gaussian=c("1/mu^2","inverse","log","identity"))

#' @export
cs_glm<-function(d,y,xnum=character(0),xfac=character(0),family="poisson",link=NULL,offset=NULL,standardize=FALSE,alpha=0.05,conf=0.95){
  if(!length(xnum)&&!length(xfac)) stop("Choose at least one predictor")
  xnum<-setdiff(xnum,c(y,offset))
  if(is.null(link)||!link%in%cs_glm_links[[family]]) link<-cs_glm_links[[family]][1]
  dd<-data.frame(d[,c(y,xnum),drop=FALSE],check.names=FALSE)
  for(f in xfac) dd[[f]]<-cs_factor(d,f)
  if(!is.null(offset)) dd[[".offset"]]<-d[[offset]]
  n0<-nrow(dd)
  dd<-dd[stats::complete.cases(dd),,drop=FALSE]
  yy<-dd[[y]]
  if(family%in%c("poisson","quasipoisson","negbin")&&(any(yy<0)||any(abs(yy-round(yy))>1e-8))) stop(paste0("the ",family," family needs counts (non-negative integers); for other values use Gaussian or Gamma"))
  if(family%in%c("binomial","quasibinomial")&&(any(yy<0)||any(yy>1))) stop("the binomial family needs values between 0 and 1 (presence/absence 0/1 or proportions)")
  if(family%in%c("Gamma","inverse.gaussian")&&any(yy<=0)) stop(paste0("the ",family," family needs positive values"))
  if(!is.null(offset)&&any(dd[[".offset"]]<=0)) stop("the offset needs positive values (log(offset) is used)")
  if(nrow(dd)<length(c(xnum,xfac))+3) stop("Too few complete observations for the number of predictors")
  if(isTRUE(standardize)) for(v in xnum) dd[[v]]<-as.numeric(scale(dd[[v]]))
  bq<-function(v) paste0("`",v,"`")
  rhs<-paste(bq(c(xnum,xfac)),collapse=" + ")
  if(!is.null(offset)) rhs<-paste(rhs,"+ offset(log(.offset))")
  form<-stats::as.formula(paste(bq(y),"~",rhs))
  fit<-if(identical(family,"negbin")){
    if(!requireNamespace("MASS",quietly=TRUE)) stop("the negative binomial needs the MASS package (distributed with R)")
    suppressWarnings(do.call(MASS::glm.nb,list(formula=form,data=dd,link=as.name(link))))
  } else{
    # do.call: the family functions read the name of the link argument
    fam<-do.call(switch(family,gaussian=stats::gaussian,poisson=stats::poisson,quasipoisson=stats::quasipoisson,binomial=stats::binomial,
                        quasibinomial=stats::quasibinomial,Gamma=stats::Gamma,inverse.gaussian=stats::inverse.gaussian),list(link=link))
    suppressWarnings(stats::glm(form,family=fam,data=dd))
  }
  s<-summary(fit)
  cf<-s$coefficients
  quasi<-family%in%c("gaussian","quasipoisson","quasibinomial","Gamma","inverse.gaussian")
  z<-stats::qnorm(1-(1-conf)/2)
  ci_l<-cf[,1]-z*cf[,2]; ci_u<-cf[,1]+z*cf[,2]
  coef<-data.frame(Term=gsub("`","",rownames(cf)),Estimate=cf[,1],SE=cf[,2],Statistic=cf[,3],p=cf[,4],`CI lower`=ci_l,`CI upper`=ci_u,check.names=FALSE)
  colnames(coef)[4]<-if(quasi) "t" else "z"
  if(link%in%c("log","logit")){
    coef[[if(link=="log") "exp(Estimate) (rate ratio)" else "exp(Estimate) (odds ratio)"]]<-exp(coef$Estimate)
  }
  rdf<-stats::df.residual(fit)
  disp<-sum(stats::residuals(fit,type="pearson")^2)/rdf
  dev_expl<-1-fit$deviance/fit$null.deviance
  aic<-tryCatch(stats::AIC(fit),error=function(e) NA)
  fit_tab<-data.frame(N=nrow(dd),`Excluded (missing values)`=n0-nrow(dd),Family=family,Link=link,`Null deviance`=fit$null.deviance,`df null`=fit$df.null,
                      `Residual deviance`=fit$deviance,`df residual`=rdf,`Deviance explained`=dev_expl,`Dispersion (Pearson)`=disp,AIC=aic,check.names=FALSE)
  if(identical(family,"negbin")) fit_tab$theta<-fit$theta
  test<-if(quasi) "F" else "Chisq"
  dr<-tryCatch(suppressWarnings(stats::drop1(fit,test=test)),error=function(e) NULL)
  lrt<-NULL
  if(!is.null(dr)){
    pcol<-grep("^Pr",colnames(dr))
    lrt<-data.frame(Term=gsub("`","",rownames(dr))[-1],Df=dr$Df[-1],Deviance=dr$Deviance[-1],
                    Statistic=if(quasi) dr$`F value`[-1] else dr$LRT[-1],p=dr[[pcol]][-1],check.names=FALSE)
    colnames(lrt)[4]<-if(quasi) "F" else "LR chi-squared"
  }
  tables<-list("Coefficients"=coef,"Model fit"=fit_tab)
  if(!is.null(lrt)) tables[[if(quasi) "F tests of the terms (drop1)" else "Likelihood-ratio tests of the terms (drop1)"]]<-lrt
  sig<-if(!is.null(lrt)) lrt$Term[!is.na(lrt$p)&lrt$p<alpha] else character(0)
  msg<-c(paste0("GLM ",family," (",link," link): ",y," ~ ",paste(c(xnum,xfac),collapse=" + "),if(!is.null(offset)) paste0(" + offset(log(",offset,"))"),
                " (n = ",nrow(dd),"). Deviance explained = ",round(100*dev_expl,1),"%."),
         if(length(sig)) paste0("Significant terms (p < ",alpha,", ",if(quasi) "F" else "likelihood-ratio"," test): ",paste(sig,collapse=", "),".")
         else paste0("No term significant at p < ",alpha,"."))
  if(family%in%c("poisson","binomial")&&disp>1.5) msg<-c(msg,paste0("Overdispersion: Pearson dispersion = ",round(disp,2)," (> 1): the p-values are too small; use the ",
                                                                   if(family=="poisson") "quasi-Poisson or negative binomial" else "quasi-binomial"," family."))
  if(!fit$converged) msg<-c(msg,"The model did not converge: check the family, the link and the predictors.")
  mu<-stats::fitted(fit)
  diag<-data.frame(observed=yy,fitted=mu,residual=stats::residuals(fit,type="deviance"),
                   std=suppressWarnings(stats::rstandard(fit)),cook=suppressWarnings(stats::cooks.distance(fit)))
  simple<-length(xnum)==1&&!length(xfac)&&is.null(offset)
  plots<-c(if(simple) c("Fitted curve"="line"),"Observed vs fitted"="obsfit","Residuals vs fitted"="resfit","Residual Q-Q"="resqq","Cook's distance"="cook")
  list(tables=tables,plots=plots,plot_vars=NULL,
       plot_fun=function(type,vars,base_size=12){
         if(identical(type,"line")){
           xs<-seq(min(dd[[xnum[1]]]),max(dd[[xnum[1]]]),length.out=100)
           nd<-stats::setNames(data.frame(xs),xnum[1])
           pr<-stats::predict(fit,newdata=nd,type="link",se.fit=TRUE)
           inv<-fit$family$linkinv
           cv<-data.frame(x=xs,fit=inv(pr$fit),lwr=inv(pr$fit-z*pr$se.fit),upr=inv(pr$fit+z*pr$se.fit))
           return(ggplot2::ggplot()+ggplot2::geom_point(data=data.frame(x=dd[[xnum[1]]],y=yy),ggplot2::aes(x=x,y=y),alpha=0.6)+
                    ggplot2::geom_ribbon(data=cv,ggplot2::aes(x=x,ymin=pmin(lwr,upr),ymax=pmax(lwr,upr)),fill="#D7301F",alpha=0.2)+
                    ggplot2::geom_line(data=cv,ggplot2::aes(x=x,y=fit),color="#D7301F",linewidth=1)+
                    ggplot2::labs(x=xnum[1],y=y,title=paste0(family," (",link,")"))+cs_theme(base_size))
         }
         p<-switch(type,
                   resfit=ggplot2::ggplot(diag,ggplot2::aes(x=fitted,y=residual))+ggplot2::geom_hline(yintercept=0,linetype=2,color="gray50")+
                     ggplot2::geom_point(alpha=0.7)+ggplot2::labs(x="Fitted values",y="Deviance residuals"),
                   resqq=ggplot2::ggplot(diag,ggplot2::aes(sample=std))+ggplot2::stat_qq()+ggplot2::stat_qq_line(color="#D7301F")+
                     ggplot2::labs(x="Theoretical quantiles",y="Standardized deviance residuals"),
                   cook=ggplot2::ggplot(transform(diag,idx=seq_len(nrow(diag))),ggplot2::aes(x=idx,y=cook))+ggplot2::geom_col(fill="gray40")+
                     ggplot2::geom_hline(yintercept=4/nrow(diag),linetype=2,color="#D7301F")+
                     ggplot2::labs(x="Observation",y="Cook's distance",caption="Dashed line: 4/n"),
                   ggplot2::ggplot(diag,ggplot2::aes(x=fitted,y=observed))+ggplot2::geom_abline(intercept=0,slope=1,linetype=2,color="gray50")+
                     ggplot2::geom_point(alpha=0.7)+ggplot2::labs(x="Fitted values",y=paste("Observed",y)))
         p+cs_theme(base_size)
       },
       plot_height=function(type,vars) 450,
       messages=msg,notes=character(0))
}
