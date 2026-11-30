# Legend title of the ggplot maps (Spatial tools > ggplot > Legend > "Legend title")
pal<-list(viridis=function(n) grDevices::hcl.colors(n,"viridis"))
set.seed(3)
pts<-data.frame(x=runif(20),y=runif(20),z=runif(20,0,10))
rst<-data.frame(v=pts$z)
p<-gg_circles(ggplot2::ggplot(),pts,rst,pal,"viridis",1,FALSE,"v",custom_breaks=c(2,5,8),
              min_radius=1,max_radius=3,scale_radius=TRUE,light=0,leg_title="My title")
check("numeric points map: the size legend (the one shown) uses the legend title",
      identical(p$scales$get_scales("size")$name,"My title")&&!inherits(try(print(p),silent=TRUE),"try-error"))
rstf<-data.frame(v=factor(sample(c("a","b"),20,TRUE)))
ptsf<-data.frame(x=pts$x,y=pts$y,z=rstf$v)
pf<-gg_circles(ggplot2::ggplot(),ptsf,rstf,pal,"viridis",1,FALSE,"v",custom_breaks=NULL,
               min_radius=1,max_radius=3,scale_radius=TRUE,light=0,leg_title="Groups")
check("factor points map: the colour legend uses the legend title",
      identical(pf$scales$get_scales("colour")$name,"Groups")&&!inherits(try(print(pf),silent=TRUE),"try-error"))
