# Global objects and sources

#' @import kohonen sf ggplot2 data.table shinyBS
#' @import viridis
#' @importFrom shinyWidgets updatePickerInput pickerInput radioGroupButtons updateRadioGroupButtons dropdownButton tooltipOptions toggleDropdownButton switchInput
#' @importFrom shinyjs hide show hidden addClass removeClass toggle runjs toggleState extendShinyjs useShinyjs delay onclick
#' @importFrom raster crs mask rasterToPoints coordinates extent ratify raster rasterize `crs<-` values `values<-` `extent<-`


# matlab.like2 palette of colorRamps (Keitt), rebuilt here so the package is not needed:
# each channel is a trapezoid ramp over the n colours (colorRamps::table.ramp)
table_ramp<-function(n,mid=0.5,sill=0.5,base=1,height=1){
  y<-rep(0,n)
  sill.min<-max(c(1,round((n-1)*(mid-sill/2))+1))
  sill.max<-min(c(n,round((n-1)*(mid+sill/2))+1))
  y[sill.min:sill.max]<-1
  base.min<-round((n-1)*(mid-base/2))+1
  base.max<-round((n-1)*(mid+base/2))+1
  xi<-base.min:sill.min; yi<-seq(0,1,length.out=length(xi)); k<-which(xi>0&xi<=n); y[xi[k]]<-yi[k]
  xi<-sill.max:base.max; yi<-seq(1,0,length.out=length(xi)); k<-which(xi>0&xi<=n); y[xi[k]]<-yi[k]
  height*y
}
matlab_like2<-function(n){
  grDevices::rgb(table_ramp(n,0.8,0.2,1),table_ramp(n,0.5,0.4,0.8),table_ramp(n,0.2,0.2,1))
}

inicio<-Sys.time()
if(dir.exists("inst")){
  root='inst'
} else{
  root=""
}

# raster (attached by the app) masks these base functions with S4 generics. A req()/validate()
# raised while the generic evaluates its argument to select the method becomes a real error
# ("error in evaluating the argument 'x' in selecting a method for function 'unique'"), which closes
# the session inside an observer, e.g. unique(my_reactive()) when my_reactive() calls req().
# These versions evaluate the argument first and then call the function found on the search path
# (raster's generic when raster is attached, base otherwise), so req() stays silent and raster
# objects keep their methods. Functions that name results after the argument expression
# (as.data.frame, plot, ...) are not included.
imesc_s4_safe<-function(name,arg="x"){
  f<-function() NULL
  formals(f)<-c(stats::setNames(alist(a=),arg),alist(...=))
  body(f)<-bquote({
    .(as.name(arg))
    get(.(name),envir=parent.env(globalenv()),mode="function")(.(as.name(arg)),...)
  })
  environment(f)<-baseenv()
  f
}
local({
  for(n in c("unique","nrow","ncol","%in%","levels","is.factor","as.factor","match","mean","head","tail",
             "split","cut","t","quantile","as.matrix","print")){
    assign(n,imesc_s4_safe(n),envir=globalenv())
  }
  for(n in c("summary","predict")){
    assign(n,imesc_s4_safe(n,"object"),envir=globalenv())
  }
})




version<-"1.0.4"
# environment where iMESc is developed and tested (Home > Version); update it with R
tested_with<-c("R version"="4.6.1","Operating system"="Windows 11 x64")
SL_models<-readRDS("inst/www/SL_models.rds")
# kernlab::predict fails for a gausspr classifier when newdata has more rows than the training data
# ("subscript logical too long" in votematrix): predict the classes in blocks of at most n_train rows.
# Models trained with SL_models$gaussprRadial carry this function in their modelInfo.
gausspr_predict_blocks<-function(modelFit,newdata,submodels=NULL){
  newdata<-as.matrix(newdata)
  n_train<-tryCatch(nrow(kernlab::xmatrix(modelFit)),error=function(e) 100)
  blocks<-split(seq_len(nrow(newdata)),ceiling(seq_len(nrow(newdata))/max(1,n_train)))
  out<-lapply(blocks,function(i){
    p<-kernlab::predict(modelFit,newdata[i,,drop=FALSE])
    if(is.matrix(p)) p<-p[,1]
    p
  })
  if(is.factor(out[[1]])) factor(unlist(lapply(out,as.character),use.names=FALSE),levels=levels(out[[1]])) else unlist(out,use.names=FALSE)
}
SL_models$gaussprRadial$predict<-gausspr_predict_blocks
# models added after SL_models.rds was built, read from caret's model library: lda (MASS) and gam (mgcv),
# both recommended packages distributed with R
sl_add_caret_model<-function(SL_models,method,fun,help){
  if(method%in%SL_models$models) return(SL_models)
  info<-tryCatch(caret::getModelInfo(method,regex=FALSE)[[1]],error=function(e) NULL)
  if(is.null(info)) return(SL_models)
  lab<-paste0(method," - ",info$label)
  SL_models$model_fits[[method]]<-deparse(info$fit)
  SL_models$model_grid[[method]]<-info$grid
  SL_models$model_labels[method]<-info$label
  SL_models$model_labels2<-c(SL_models$model_labels2,lab)
  SL_models$model_labels3<-c(SL_models$model_labels3,lab)
  SL_models$model_library[[method]]<-info$library
  SL_models$model_parameters[[method]]<-info$parameters
  SL_models$model_tags[[method]]<-info$tags
  SL_models$model_varImp[method]<-list(info$varImp)
  SL_models$models<-c(SL_models$models,stats::setNames(method,lab))
  SL_models$newmodels<-c(SL_models$newmodels,method)
  SL_models$train_functions[[method]]<-fun
  SL_models$train_functions2[[method]]<-help
  SL_models
}
SL_models<-sl_add_caret_model(SL_models,"lda","MASS::lda",list(package="MASS",topic="lda"))
SL_models<-sl_add_caret_model(SL_models,"gam","mgcv::gam",list(package="mgcv",topic="gam"))
# caret's gam importance is -log10(p-value): p-values that underflow to 0 give Inf and NaN after scaling, so
# gam uses the model-independent importance (2.4.1) and the permutation importance (2.4.2)
SL_models$model_varImp["gam"]<-list(NULL)
sl_tips<-readRDS("inst/www/sl_tips.rds")
sl_formals<-readRDS("inst/www/sl_formals.rds")
sl_ctl_formals<-readRDS("inst/www/sl_ctl_formals.rds")
# lda and gam: no extra arguments (gam tunes select and method)
for(.m in c("lda","gam")) if(is.null(sl_formals[[.m]])) sl_formals[[.m]]<-stats::setNames(list(),character(0))
rm(.m)
#sl_tips<-sl_tips2

# Date of the last commit on GitHub, shown in the footer.
# inst/www/last_update.txt holds "$Format:%ci$", which git fills with the commit date
# in GitHub archives (export-subst in .gitattributes), i.e. when the app is run with
# shiny::runGitHub or from the downloaded ZIP. In a local clone the placeholder is not
# filled, so the date comes from git itself, or from the newest code file as a last resort.
get_last_update<-function(){
  x<-try(readLines("inst/www/last_update.txt",n=1,warn=FALSE),silent=TRUE)
  if(!inherits(x,"try-error")&&length(x)&&grepl("^\\d{4}-\\d{2}-\\d{2}",trimws(x))){
    return(substr(trimws(x),1,10))
  }
  if(dir.exists(".git")){
    d<-try(suppressWarnings(system2("git",c("log","-1","--format=%ci"),stdout=TRUE,stderr=FALSE)),silent=TRUE)
    if(!inherits(d,"try-error")&&length(d)&&grepl("^\\d{4}-\\d{2}-\\d{2}",d[1])){
      return(substr(d[1],1,10))
    }
  }
  code_files<-list.files(c("inst/R","inst/www"),pattern="\\.R$",full.names=TRUE)
  format(max(file.mtime(code_files)),"%Y-%m-%d")
}
last_update<-get_last_update()

model_fits=SL_models$model_fits
model_grid=SL_models$model_grid
model_labels=SL_models$model_labels
model_labels3=SL_models$model_labels3
model_library=SL_models$model_library
model_parameters=SL_models$model_parameters
model_tags=SL_models$model_tags
model_varImp=SL_models$model_varImp
models=SL_models$models
train_functions=SL_models$train_functions
train_functions2=SL_models$train_functions2
# R documentation of rfGA in the model help: caret::gafs
train_functions2$rfGA<-list(package="caret",topic="gafs")
available_models<-SL_models$models

jscode_screen<-'var dimension = [0, 0];
                                $(document).on("shiny:connected", function(e) {
                                    dimension[0] = window.innerWidth;
                                    dimension[1] = window.innerHeight;
                                    Shiny.onInputChange("dimension", dimension);
                                });
                                $(window).resize(function(e) {
                                    dimension[0] = window.innerWidth;
                                    dimension[1] = window.innerHeight;
                                    Shiny.onInputChange("dimension", dimension);
                                });
                            '

#last_update<-"2022-11-08"
if(getwd()=="C:/R4/iMESc-Dev/imesc_2025"){
  qsave=T


  # rstudio<- rstudioapi::versionInfo()

}


#last_update<-format(Sys.Date(),"%d-%m-%Y")








#deps<-tools::package_dependencies(packages = list.of.packages,recursive = TRUE)
#which(unlist(lapply(deps,function(x){ 'rgdal'%in%x})))

transf_df<-list(

  list(label="None", value="None", tooltip="No transformation"),
  list(label = "log2", value = "log2", tooltip = "logarithmic base 2 transformation as suggested by Anderson et al. (2006): log_b (x) + 1 for x > 0, where b is the base of the logarithm. Zeros are left as zeros. Higher bases give less weight to quantities and more to presences, and logbase = Inf gives the presence/absence scaling. Please note this is not log(x+1). Anderson et al. (2006) suggested this for their (strongly) modified Gower distance, but the standardization can be used independently of distance indices."),
  list(label = "log10", value = "log10", tooltip = " logarithmic base 10 transformation as suggested by Anderson et al. (2006): log_b (x) + 1 for x > 0, where b is the base of the logarithm. Zeros are left as zeros. Higher bases give less weight to quantities and more to presences, and logbase = Inf gives the presence/absence scaling. Please note this is not log(x+1). Anderson et al. (2006) suggested this for their (strongly) modified Gower distance, but the standardization can be used independently of distance indices."),
  list(label = "Total", value = "total", tooltip = "divide by the line (observation) total"),
  list(label = "Max", value = "max", tooltip = "divide by column (variable) maximum"),
  list(label = "Frequency", value = "frequency", tooltip = "divide by column (variable) total and multiply by the number of non-zero items, so that the average of non-zero entries is one"),
  list(label = "Range", value = "range", tooltip = "standardize column (variable) values into range 0 ... 1. Constant columns (max = min) become NaN: remove them first"),
  list(label = "Presence/Absence", value = "pa", tooltip = "scale x to presence/absence scale (0/1)"),
  list(label = "Chi.square", value = "chi.square", tooltip = "divide by row sums and square root of column sums, and adjust for square root of matrix total"),
  list(label = "Hellinger", value = "hellinger", tooltip = "square root of method = total"),
  list(label = "Sqrt2", value = "sqrt2", tooltip = "square root"),
  list(label = "Sqrt4", value = "sqrt4", tooltip = "4th root"),
  list(label = "Log2(x+1)", value = "log2(x+1)", tooltip = " logarithmic base 2 transformation (x+1)"),
  list(label = "Log10(x+1)", value = "log10(x+1)", tooltip = "logarithmic base 10 transformation (x+1)"),
  list(label = "BoxCox", value = "BoxCox", tooltip = "Designed for non-negative responses. boxcox transforms nonnormally distributed data to a set of data that has approximately normal distribution. The Box-Cox transformation is a family of power transformations."),
  list(label = "YeoJohnson", value = "YeoJohnson", tooltip = "Similar to the Box-Cox model but can accommodate predictors with zero and/or negative values "),
  list(label = "expoTrans", value = "expoTrans", tooltip = "Exponential transformation")

)
mytips<-paste0(do.call(paste0,args=list("'",lapply(transf_df,function(x) x$tooltip), sep="'")),collapse=",")


source("inst/www/funs_ordination_plot.R")
source("inst/www/funs_usage_stats.R")
# runs counted in this R process (one per run, not per browser session)
usage_stats_done<-new.env()
source('inst/www/funs_texts.R')
source("inst/www/funs_pre_treat.R")
source("inst/www/funs_cluster_diag.R")
source("inst/www/funs_sominter.R")
source("inst/www/funs_somplot.R")
source("inst/www/funs_mapplot.R")
source("inst/www/funs_rf_inter.R")
source("inst/www/funs_ensemble.R")
source("inst/www/funs_interp.R")
source("inst/www/funs_autocorr.R")
source("inst/www/funs_spd.R")
source("inst/www/funs_som2.R")
source("inst/www/funs_desc.R")
source("inst/www/funs_toolbar.R")
source("inst/www/funs_models.R")
source("inst/www/funs_mananger.R")
source("inst/www/funs_SL.R")
source("inst/www/funs_sl_help.R")
source("inst/www/fun_gg_rst.R")
source("inst/www/funs_leaflet.R")
source("inst/www/sankey.R")
source("inst/www/funs_spatial_validation.R")
source("inst/www/funs_spatiotemporal_validation.R")
source("inst/www/funs_smote.R")
source("inst/www/funs_classic_stats.R")

#source("inst/www/funs_keras.R")
#file.remove(paste0(getwd(), "/", 'bookmarks.rds'))
js<-'$(document).keyup(function(event) {
    if (event.keyCode == 13) {
        $("#data_confirm").click()'


unsup_icon<-base64enc::dataURI(file = "inst/www/unsup_icon.png", mime = "image/png")
sup_icon<-base64enc::dataURI(file = "inst/www/sup_icon.png", mime = "image/png")
sup_icon2<-base64enc::dataURI(file = "inst/www/sup_icon2.png", mime = "image/png")
imesc_name<-base64enc::dataURI(file = "inst/www/imesc_name.png", mime = "image/png")
#imesc_name<-base64enc::dataURI(file = "inst/www/imesc_name.png", mime = "image/png")


b64<-base64enc::dataURI(file = "inst/www/logo.png", mime = "image/png")
split_icon<-base64enc::dataURI(file = "inst/www/split_icon2.png", mime = "image/png")
split_icon_white<-base64enc::dataURI(file = "inst/www/split_icon3.png", mime = "image/png")
smw_icon<-base64enc::dataURI(file = "inst/www/smw_icon.png", mime = "image/png")

pw_icon<-base64enc::dataURI(file = "inst/www/pwrda_icon.png", mime = "image/png")
na_icon<-base64enc::dataURI(file = "inst/www/na_icon2.png", mime = "image/png")

tutor_icon<-base64enc::dataURI(file = "inst/www/tutor_icon.png", mime = "image/png")

nb_icon<-base64enc::dataURI(file = "inst/www/nb_icon.png", mime = "image/png")
nb_icon2<-base64enc::dataURI(file = "inst/www/nb_icon2.png", mime = "image/png")

svm_icon<-base64enc::dataURI(file = "inst/www/smv_icon.png", mime = "image/png")
svm_icon2<-base64enc::dataURI(file = "inst/www/smv_icon2.png", mime = "image/png")

agg_icon2<-base64enc::dataURI(file = "inst/www/agg_icon2.png", mime = "image/png")

knn_icon<-base64enc::dataURI(file = "inst/www/knn_icon.png", mime = "image/png")
knn_icon2<-base64enc::dataURI(file = "inst/www/knn_icon2.png", mime = "image/png")

comp_icon<-base64enc::dataURI(file = "inst/www/comp_icon.png", mime = "image/png")
comp_icon2<-base64enc::dataURI(file = "inst/www/comp_icon2.png", mime = "image/png")
sim_icon<-base64enc::dataURI(file = "inst/www/sim_icon.png", mime = "image/png")

compare_icon<-base64enc::dataURI(file = "inst/www/compare_icon.png", mime = "image/png")
ensemble_icon<-base64enc::dataURI(file = "inst/www/ensemble_icon.png", mime = "image/png")
sgboost_icon<-base64enc::dataURI(file = "inst/www/sgboost_icon.png", mime = "image/png")
sgboost_icon2<-base64enc::dataURI(file = "inst/www/sgboost_icon2.png", mime = "image/png")


kmeans_icon<-base64enc::dataURI(file = "inst/www/kmeans_icon.png", mime = "image/png")
kmeans_icon2<-base64enc::dataURI(file = "inst/www/kmeans_icon2.png", mime = "image/png")

div_icon<-base64enc::dataURI(file = "inst/www/div_icon.png", mime = "image/png")


icon_360_hor<-base64enc::dataURI(file = "inst/www/icon_360_hor.png", mime = "image/png")


icon_360_ver<-base64enc::dataURI(file = "inst/www/icon_360_ver.png", mime = "image/png")

rf_icon<-base64enc::dataURI(file = "inst/www/rf_icon.png", mime = "image/png")

rf_icon2<-base64enc::dataURI(file = "inst/www/rf_icon2.png", mime = "image/png")

xyf_icon<-base64enc::dataURI(file = "inst/www/xyf_icon.png", mime = "image/png")



js_getid<-paste0("$(document).on('click', '.needed', function () {debugger;
           Shiny.onInputChange('", 'last_btn', "', this.id);
        });")


symbols<-c("pch1","pch2","pch3","pch4",'pch5','pch6','pch7',"pch8")
df_symbol<-data.frame(
  val = c(16,15,17,18,8,1,5,3)
)
for(i in 1:length(symbols))
{
  symbol1<-base64enc::dataURI(file = paste0('inst/www/pch',i,".png"), mime = "image/png")
  df_symbol$img[i]<- sprintf(paste0(img(src = symbol1, width = '10')))}





ns_dl_box<-NS("dlm_box")
ns_dl_name<-NS("dlm_name")
ns_dl_trash<-NS("dlm_trash")
ns_dl_out<-NS("dlm_out")
ns_attr_name<-NS("dlm_attr_name")
ns_attr_trash<-NS("dlm_attr_trash")
ns_attr_out<-NS("dlm_attr_out")
ns_model_name<-NS("dlm_model_name")
ns_model_out<-NS("dlm_model_out")
ns_model_trash<-NS("dlm_model_trash")
ns_feature_trash<-NS("dlm_feature_trash")
ns_attr_down<-NS("dlm_attr_down")
ns_feature_down<-NS("dlm_feat_down")
