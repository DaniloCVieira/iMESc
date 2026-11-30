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
