# Scale bar of the ggplot maps: in every corner it keeps its length (distance) and height and
# stays inside the map (at the top it was flipped and stretched; on the left it was longer)
px<-c(-53,-43); py<-c(-2,8)
h<-(diff(py)*0.3)/10
for(pos in c("bottomright","bottomleft","topright","topleft")){
  y0<-if(grepl("top",pos)) max(py)-h else min(py)
  bs<-bar_scale_coordinates(n_bins=2,bins_km=50,pos_y=y0,pos_x=max(px),bar_height=h,crs=NULL)
  w<-bs$xmax-bs$xmin
  out<-position_barscale(bs,pos,px,py,2,0.01,0.01)
  ok<-isTRUE(all.equal(out$xmax-out$xmin,w))&&isTRUE(all.equal(out$ymax-out$ymin,bs$ymax-bs$ymin))&&
    min(out$xmin)>=min(px)&&max(out$xmax)<=max(px)&&min(out$ymin)>=min(py)&&max(out$ymax)<=max(py)
  corner<-(if(grepl("top",pos)) max(out$ymax)>mean(py) else min(out$ymin)<mean(py))&&
    (if(grepl("left",pos)) min(out$xmin)<mean(px) else max(out$xmax)>mean(px))
  check(paste0("scale bar ",pos,": same length and height, inside the map, in its corner"),ok&&corner)
}
# labels: numbers on the ticks, the unit after the last number; numbers that would overlap are dropped
bar<-data.frame(xmin=c(-46,-45),xmax=c(-45,-44),ymin=0,ymax=0.2)
lab<-data.frame(x=c(-46,-45,-44),y=0.5,label=c("0","50","100 km"))
l1<-scale_bar_label_layout(lab,"km",bar,c(-2,8),3)
check("scale bar labels: numbers on the ticks and the unit after the last one",
      identical(l1$label,c("0","50","100","km"))&&l1$hjust[4]==0&&l1$x[4]>-44)
l2<-scale_bar_label_layout(lab,"km",bar,c(-2,8),30)
check("scale bar labels: overlapping numbers keep only the first and the last",identical(l2$label,c("0","100","km")))
# panel limits of the map (coord_sf), not the range of the data
pp<-ggplot2::ggplot(data.frame(x=c(-50,-46),y=c(0,4)),ggplot2::aes(x,y))+ggplot2::geom_point()+ggplot2::coord_sf(xlim=c(-53,-43),ylim=c(-2,8),expand=FALSE)
check("scale bar: corners from the map limits",identical(map_panel_limits(pp),list(x=c(-53,-43),y=c(-2,8))))
# the labels show the real distances, in a readable unit
check("scale bar labels: 4 bins of 100000 m are 0 ... 400 km (not 400 m)",identical(scale_bar_label_values(100,4,"m")$labels,c("0","100","200","300","400 km")))
check("scale bar labels: the unit chosen is kept when it is readable",identical(scale_bar_label_values(0.5,2,"m")$labels,c("0","500","1000 m")))
check("scale bar labels: small bars in metres",identical(scale_bar_label_values(0.1,2,"km")$labels,c("0","100","200 m")))
# the length of the bar is the distance it shows (geodesic distance at its latitude)
for(lat in c(-23.8,6)){
  bs<-bar_scale_coordinates(n_bins=4,bins_km=100,pos_y=lat,pos_x=-44,bar_height=0.1,crs=NULL)
  d<-geodist::geodist(cbind(x=c(min(bs$xmin),max(bs$xmax)),y=lat),measure="geodesic")[1,2]
  check(paste0("scale bar of 400 km at latitude ",lat,": length within 1% of 400 km"),abs(d/400000-1)<0.01)
}
