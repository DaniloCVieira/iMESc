# Cluster diagnostics without factoextra: the same computations as factoextra 2.2.0
# (hcut, fviz_nbclust, fviz_gap_stat and the internals .get_withinSS / .get_ave_sil_width),
# written with stats, cluster and ggplot2. Plots are drawn with ggplot2 (no ggpubr).

# Silhouette information of a partition, as stored by hcut in $silinfo
imesc_silinfo<-function(cluster,diss){
  silinfo<-list()
  if(length(unique(cluster))>1){
    sil<-cluster::silhouette(cluster,diss)
    widths<-as.data.frame(sil[,1:3])
    rownames(widths)<-colnames(as.matrix(diss))
    widths<-widths[order(widths$cluster,-widths$sil_width),]
    widths$cluster<-as.factor(widths$cluster)
    silinfo$widths<-widths
    silinfo$clus.avg.widths<-as.vector(tapply(widths$sil_width,widths$cluster,mean))
    silinfo$avg.width<-mean(widths$sil_width)
  }
  silinfo
}

# Hierarchical clustering cut into k groups (hclust, agnes or diana), as factoextra::hcut
imesc_hcut<-function(x,k=2,isdiss=inherits(x,"dist"),hc_func=c("hclust","agnes","diana"),
                     hc_method="ward.D2",hc_metric="euclidean",stand=FALSE,...){
  if(!inherits(x,c("matrix","data.frame","dist")))
    stop("The data must be of class matrix, data.frame, or dist")
  if(!is.numeric(k)||length(k)!=1L||is.na(k)||k%%1!=0||k<2)
    stop("k must be a single integer >= 2")
  if(isdiss&&!inherits(x,"dist"))
    stop("When isdiss = TRUE, x must be an object of class dist")
  if(isdiss&&(anyNA(x)||any(!is.finite(unclass(x)))))
    stop("The distance matrix contains NA/NaN/Inf values. Check for constant columns or non-finite values.")
  if(stand&&!inherits(x,"dist")){
    x<-scale(x)
    if(anyNA(x)) stop("Scaling produced NA values. Check for constant columns or non-finite values.")
  }
  data<-x
  hc_func<-match.arg(hc_func)
  if(!isdiss) x<-stats::dist(x,method=hc_metric)
  if(hc_func=="hclust"){
    hc<-stats::hclust(x,method=hc_method)
  } else if(hc_func=="agnes"){
    if(hc_method%in%c("ward.D","ward.D2")) hc_method<-"ward"
    hc<-cluster::agnes(x,method=hc_method)
  } else {
    hc<-cluster::diana(x)
  }
  hc.cut<-stats::cutree(hc,k=k)
  hc$cluster<-hc.cut
  hc$nbclust<-k
  hc$silinfo<-imesc_silinfo(hc.cut,x)
  hc$size<-as.vector(table(hc.cut))
  hc$data<-data
  class(hc)<-c(class(hc),"hcut")
  hc
}

# Total within-cluster sum of squares from a distance matrix (sum of squared distances / n per cluster)
imesc_get_withinSS<-function(d,cluster){
  dmat<-as.matrix(stats::as.dist(d))
  clusterf<-as.factor(cluster)
  if(max(cluster)!=length(levels(clusterf))){
    warning("cluster renumbered because maximum != number of clusters")
    cluster<-as.integer(clusterf)
  }
  idx<-split(seq_along(cluster),cluster)
  sum(vapply(idx,function(i){
    if(length(i)<=1) return(0)
    di<-dmat[i,i,drop=FALSE]
    sum(di[lower.tri(di)]^2)/length(i)
  },numeric(1)))
}

# Average silhouette width of a partition
imesc_get_ave_sil_width<-function(d,cluster){
  ss<-cluster::silhouette(cluster,d)
  if(length(ss)==1&&is.na(ss)) return(NA_real_)
  mean(ss[,3])
}

# k of the elbow: the point of the scaled WSS curve farthest from the line joining its ends
imesc_wss_elbow<-function(k_values,wss){
  n<-length(k_values)
  if(n<3||any(!is.finite(wss))) return(NA_integer_)
  rx<-range(k_values); ry<-range(wss)
  if(diff(rx)==0||diff(ry)==0) return(NA_integer_)
  x<-(k_values-rx[1])/diff(rx); y<-(wss-ry[1])/diff(ry)
  num<-abs((y[n]-y[1])*x-(x[n]-x[1])*y+x[n]*y[1]-y[n]*x[1])
  dd<-num/sqrt((y[n]-y[1])^2+(x[n]-x[1])^2)
  interior<-2:(n-1)
  if(max(dd[interior])<1e-08) return(NA_integer_)
  k_values[interior][which.max(dd[interior])]
}

# line + points chart used by the k diagnostics (replaces ggpubr::ggline)
imesc_kline<-function(df,y,linecolor,ylab,title){
  ggplot2::ggplot(df,ggplot2::aes(x=.data[["clusters"]],y=.data[[y]],group=1))+
    ggplot2::geom_line(colour=linecolor)+
    ggplot2::geom_point(colour=linecolor)+
    ggplot2::labs(x="Number of clusters k",y=ylab,title=title)+
    ggplot2::theme_classic(base_size=12)+
    ggplot2::theme(axis.text=ggplot2::element_text(colour="black"))
}

# Elbow (wss) and silhouette curves for k = 1/2 to k.max, as factoextra::fviz_nbclust 2.2.0
imesc_nbclust<-function(x,FUNcluster,method=c("silhouette","wss"),diss=NULL,k.max=10,
                        linecolor="steelblue",mark_optimal=NULL,...){
  method<-match.arg(method)
  if(k.max<2) stop("k.max must be >= 2")
  if(is.null(mark_optimal)) mark_optimal<-method!="wss"
  if(is.data.frame(x)) x<-as.matrix(x)
  if(is.null(diss)) diss<-stats::dist(x)
  v<-rep(0,k.max)
  if(method=="silhouette"){
    for(i in 2:k.max) v[i]<-imesc_get_ave_sil_width(diss,FUNcluster(x,i,...)$cluster)
    df<-data.frame(clusters=as.factor(2:k.max),y=v[2:k.max])
    p<-imesc_kline(df,"y",linecolor,"Average silhouette width","Optimal number of clusters (method = \"silhouette\")")
    if(mark_optimal){
      valid<-which(!is.na(v[-1]))+1L
      if(length(valid)) p<-p+ggplot2::geom_vline(xintercept=match(as.character(valid[which.max(v[valid])]),levels(df$clusters)),linetype=2,colour=linecolor)
    }
  } else {
    v[1]<-imesc_get_withinSS(diss,rep(1L,attr(diss,"Size")))
    for(i in 2:k.max) v[i]<-imesc_get_withinSS(diss,FUNcluster(x,i,...)$cluster)
    df<-data.frame(clusters=as.factor(1:k.max),y=v)
    p<-imesc_kline(df,"y",linecolor,"Total Within Sum of Square","Optimal number of clusters")
    if(mark_optimal){
      ek<-imesc_wss_elbow(seq_len(k.max),v)
      if(!is.na(ek)) p<-p+ggplot2::geom_vline(xintercept=match(as.character(ek),levels(df$clusters)),linetype=2,colour=linecolor)
    }
  }
  p
}

# Gap statistic curve with SE bars and the k chosen by cluster::maxSE, as factoextra::fviz_gap_stat
imesc_gap_plot<-function(gap_stat,linecolor="steelblue",maxSE=list(method="firstSEmax",SE.factor=1),mark_optimal=TRUE){
  if(!inherits(gap_stat,"clusGap")) stop("Only an object of class clusGap is allowed. (cluster package)")
  if(!is.list(maxSE)) stop("The argument maxSE must be a list containing the parameters method and SE.factor")
  if(is.null(maxSE$method)) maxSE$method<-"firstSEmax"
  if(is.null(maxSE$SE.factor)) maxSE$SE.factor<-1
  gap<-gap_stat$Tab[,"gap"]; se<-gap_stat$Tab[,"SE.sim"]
  k<-cluster::maxSE(gap,se,method=maxSE$method,SE.factor=maxSE$SE.factor)
  df<-as.data.frame(gap_stat$Tab)
  df$clusters<-as.factor(seq_len(nrow(df)))
  df$ymin<-gap-se; df$ymax<-gap+se
  p<-imesc_kline(df,"gap",linecolor,"Gap statistic (k)","Optimal number of clusters (method = \"gap_stat\")")+
    ggplot2::geom_errorbar(ggplot2::aes(ymin=.data[["ymin"]],ymax=.data[["ymax"]]),width=0.2,colour=linecolor)
  if(mark_optimal) p<-p+ggplot2::geom_vline(xintercept=k,linetype=2,colour=linecolor)
  p
}
