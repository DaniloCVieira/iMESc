# Temporal and spatiotemporal CV: blocks (and spatial folds) saved in the Factor-Attribute give
# the same splits when another model rebuilds the scheme from them
set.seed(4)
d<-rep(seq(as.Date("2020-01-15"),by="month",length.out=24),each=6)
n<-length(d)
ids<-paste0("o",seq_len(n))
lon<-rep(c(-48.1,-48.3,-48.5,-48.7,-48.9,-49.1),24); lat<-rep(c(-25.1,-25.4,-25.2,-25.6,-25.3,-25.5),24)
tdf<-data.frame(Lon=lon,Lat=lat,Tempo=stcv_fixed_blocks(d,"month",1),.response=rnorm(n))
pre<-list(initial_train_blocks=6,horizon_blocks=2,gap_blocks=1,step_blocks=3,temporal_window="expanding")
cv1<-do.call(make_st_validation,c(list(df=tdf,spattime_names=c("Lon","Lat","Tempo"),response=".response",
                                        validation_type="time_block_prequential",k_time=24,verbose=FALSE),pre))
cf1<-stcv_to_caret(cv1)
fac<-stcv_blocks_to_factors(cv1,ids,"tcv",existing="tcv_block")
check("temporal blocks saved as one factor column (name made unique)",identical(colnames(fac),"tcv_block_1")&&nlevels(fac[[1]])==24&&!anyNA(fac[[1]]))
b<-stcv_blocks_from_factor(fac,"tcv_block_1",ids)
check("blocks read back in the order of their names (T2 before T10)",identical(attr(b,"levels")[1:3],c("T1","T2","T3"))&&identical(as.integer(b),as.integer(tdf$Tempo)))
tdf2<-tdf; tdf2$Tempo<-as.integer(b)
cv2<-do.call(make_st_validation,c(list(df=tdf2,spattime_names=c("Lon","Lat","Tempo"),response=".response",
                                        validation_type="time_block_prequential",k_time=length(attr(b,"levels")),verbose=FALSE),pre))
cf2<-stcv_to_caret(cv2)
check("temporal: the same splits from the saved blocks",identical(unname(cf1$index),unname(cf2$index))&&identical(unname(cf1$indexOut),unname(cf2$indexOut)))
check("temporal: the same horizon map (By Horizon)",identical(unname(make_horizon_map(cf1)),unname(make_horizon_map(cf2))))
# a block missing for a training observation, or a single block
fac_na<-fac; fac_na[3,1]<-NA
check("message when a training observation has no block",grepl("has no temporal block for 1 training",tryCatch(stcv_blocks_from_factor(fac_na,"tcv_block_1",ids),error=conditionMessage)))
check("message when there is a single block",grepl("needs at least 2",tryCatch(stcv_blocks_from_factor(data.frame(a=factor(rep("T1",n)),row.names=ids),"a",ids),error=conditionMessage)))
check("an ID column is refused as spatial folds",grepl("does not look like a column of spatial folds",
      tryCatch(stcv_blocks_from_factor(data.frame(id=factor(ids),row.names=ids),"id",ids,"spatial folds",max_levels=50),error=conditionMessage)))
# spatiotemporal: the spatial folds (random part, seed) are saved too
st<-list(validation_type="spatiotemporal_contiguous_block_cv",spatial_selection="contiguous",k_spat=2,cellsize=20000,
         grid_shape="square",contiguity="rook",verbose=FALSE)
cs1<-tryCatch(do.call(make_st_validation,c(list(df=tdf,spattime_names=c("Lon","Lat","Tempo"),response=".response",k_time=4,seed=7),st)),error=function(e) e)
if(inherits(cs1,"error")){
  check(paste("spatiotemporal scheme created:",conditionMessage(cs1)),FALSE)
} else {
  fs<-stcv_blocks_to_factors(cs1,ids,"stcv",spatial=TRUE)
  check("spatiotemporal: block and space columns",identical(colnames(fs),c("stcv_block","stcv_space"))&&!anyNA(fs$stcv_space))
  sp<-stcv_blocks_from_factor(fs,"stcv_space",ids,"spatial folds")
  tb<-stcv_blocks_from_factor(fs,"stcv_block",ids)
  tdf3<-tdf; tdf3$Tempo<-as.integer(tb)
  cs2<-do.call(make_st_validation,c(list(df=tdf3,spattime_names=c("Lon","Lat","Tempo"),response=".response",
                                         k_time=length(attr(tb,"levels")),fold_sp=as.integer(sp)),st))
  a<-stcv_to_caret(cs1); z<-stcv_to_caret(cs2)
  check("spatiotemporal: the same splits from the saved blocks and spatial folds",
        identical(unname(a$index),unname(z$index))&&identical(unname(a$indexOut),unname(z$indexOut)))
}
