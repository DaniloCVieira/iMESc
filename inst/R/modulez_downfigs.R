
# module for downloading the figures
#print.ggmatrix<-GGally:::print.ggmatrix
print.ggmatrix<-function (x, newpage = is.null(vp), vp = NULL, ...) {
  if (newpage) {
    grid::grid.newpage()
  }
  grDevices::recordGraphics(requireNamespace("GGally", quietly = TRUE),
                            list(), getNamespace("GGally"))
  gtable <- GGally::ggmatrix_gtable(x, ...)
  ggplot2::set_last_plot(x)
  if (is.null(vp)) {
    grid::grid.draw(gtable)
  }  else {
    if (is.character(vp)) {
      grid::seekViewport(vp)
    }    else {
      grid::pushViewport(vp)
    }
    grid::grid.draw(gtable)
    grid::upViewport()
  }
  invisible(data)
}
module_ui_figs<- function(id){
  ns<-NS(id)
  uiOutput(ns("go"))
}
# builds the figure to download: a figure that fails shows a notification and gives NULL instead
# of closing the session (a req() inside the figure stays silent)
#' @export
imesc_plot_or_null<-function(x){
  tryCatch(x,error=function(e){
    if(inherits(e,"shiny.silent.error")) stop(e)
    showNotification(paste("The figure could not be created:",conditionMessage(e)),type="error")
    NULL
  })
}

# the same for a computation started by a button (inside an observer): an error becomes a
# notification and NULL instead of closing the session (req()/validate() stay silent)
imesc_run_or_null<-function(x,what="The analysis"){
  tryCatch(x,error=function(e){
    if(inherits(e,"shiny.silent.error")) stop(e)
    showNotification(paste(what,"failed:",conditionMessage(e)),type="error",duration=10)
    NULL
  })
}



#' @export
module_server_figs<-function (input, output, session,vals,file="",datalist_name=T, message=NULL, name_c=NULL, generic=NULL,fun=NULL,args_plot=NULL,gif=FALSE,formats=c("png","tiff","jpeg","pdf","svg")){
  ns<-session$ns
  # the window is created again at each download click: the observers of the previous window
  # are removed, so that they do not act on the buttons of this one
  .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe
  if(is.null(message)){
    message<-vals$hand_plot
  }
  if(is.null(name_c)){
    name_c<-vals$hand_plot
  }
  if(vals$hand_plot%in%c("generic_gg","generic_replay")){
    # the figure may be built only here (lazy argument)
    generic<-imesc_plot_or_null(generic)
    req(generic)
  }


  if(isTRUE(datalist_name)){
    datalist_name=vals$cur_data
  }



  # Pointsize acts on every kind of plot as a scale (like the 'scale' of ggsave): the figure is
  # drawn on a page pointsize/12 times smaller at pointsize/12 times the resolution, so a PNG,
  # TIFF or JPEG keeps its size in cm and in pixels while text, points and lines grow or shrink
  # together (12 = the size seen in the app). The device pointsize stays 12: on its own it changed
  # only base graphics drawn directly (ggplot sets its fonts in the theme and ignored it; replayed
  # plots got larger margins and symbols but not larger text, and could fail with "invalid
  # graphics state"). PDF and SVG have no resolution: their page is the size divided by the scale.
  # size, resolution and pointsize typed in the window (NULL while one of them is empty or invalid)
  fig_args_now<-function(){
    a<-list(fheight=input$fheight,fwidth=input$fwidth,fres=input$fres,pointsize=input$pointsize)
    ok<-all(vapply(a,function(x) length(x)==1&&is.numeric(x)&&is.finite(x)&&x>0,logical(1)))
    if(ok) a else NULL
  }
  # the preview is drawn with the values confirmed by "Update preview" (the values of the window
  # when it opened, at first), not at each key typed in the boxes
  preview_args<-reactiveVal(NULL)
  observe({
    a<-fig_args_now()
    if(is.null(isolate(preview_args()))&&!is.null(a)) preview_args(a)
  })
  preview_outdated<-reactive({
    !identical(fig_args_now(),preview_args())
  })
  observe({
    outdated<-isTRUE(preview_outdated())&&!isFALSE(vals$fig_preview)
    shinyjs::toggle("update_preview_btn",condition=outdated)
    shinyjs::toggle("download_btn",condition=!outdated)
  })
  observeEvent(input$update_preview,ignoreInit=TRUE,{
    a<-fig_args_now()
    if(is.null(a)){
      showNotification("Height, width, resolution and pointsize must be numbers greater than 0.",type="warning")
      return()
    }
    preview_args(a)
    # the confirmed values are kept for the next figures (also written when downloading)
    vals$fheight<-a$fheight
    vals$fwidth<-a$fwidth
    vals$fres<-a$fres
    vals$pointsize<-a$pointsize
  })

  fig_device<-function(file,format,args=NULL){
    if(is.null(args)) args<-list(fheight=input$fheight,fwidth=input$fwidth,fres=input$fres,pointsize=input$pointsize)
    ps<-suppressWarnings(as.numeric(args$pointsize))
    s<-if(length(ps)!=1||!is.finite(ps)||ps<=0) 1 else ps/12
    fheight<-args$fheight/s
    fwidth<-args$fwidth/s
    fres<-as.numeric(args$fres)*s
    if(format%in%c("pdf","svg")){
      fheight<-fheight*0.3937
      fwidth<-fwidth*0.3937
    }
    switch(format,
           "png"=png(file, height=fheight, width=fwidth, res=fres, units="cm", pointsize=12),
           "tiff"=tiff(file, height=fheight, width=fwidth, res=fres, units="cm", compression="lzw", pointsize=12),
           "jpeg"=jpeg(file, height=fheight, width=fwidth, res=fres, units="cm", quality=100, pointsize=12),
           "pdf"=pdf(file, height=fheight, width=fwidth, pointsize=12),
           "svg"=svg(file, height=fheight, width=fwidth, pointsize=12))
  }

  fn_download<-function()
  {
    vals$fres<-input$fres
    vals$fwidth<-input$fwidth
    vals$fheight<-input$fheight
    vals$pointsize<-input$pointsize
    vals$fformat<-input$fformat
    fn_downloadf<-fn_downloadf()
    #saveRDS(fn_downloadf,"fn_downloadf.rds")
    #saveRDS(reactiveValuesToList(input),'input.rds')


    #fn_downloadf<-readRDS("fn_downloadf.rds")
    #input<-readRDS("input.rds")
    #vals<-readRDS("vals.rds")
    fig_device(fn_downloadf(),input$fformat)



    if(inherits(generic,'gtable')){
      return(grid::grid.draw(generic))
    }
    switch (
      vals$hand_plot,
      "plot_funcion"=do.call(fun,args_plot),
      "generic_ggmatrix"={print.ggmatrix(generic)},
      "generic_gg"={plot(generic)},
      "generic_replay"={replayPlot(generic)},
      "Feature plot"=plot(vals$fm_downplot),
      "EBNB"=plot(vals$plot_niche),
      'Confusion Matrix Post-Shuffling'=plot(vals$feature_cm_plot),
      'Correlation Plot'=replayPlot(vals$plot_correlation),
      'Corr plot'=replayPlot(vals$corplot),
      "k-means (pca reprentation)"= plot(vals$kmeans_plot_data),
      "k-means (codebook)"=plot(vals$psom_plot),
      "codebook clusters"=plot(vals$hc_tab4_plot),
      "Ridge plot"=plot(vals$rid_plot),
      "variable summary"={
        replayPlot(vals$varplot)
      },
      "Factor plot"={plot(vals$factorsplot)},
      "boxplot"={plot(vals$pbox_plot)},
      "mds"= {plot(vals$pmds_plot)},
      "rda"={plot(vals$rda_plot)},
      "cca"={plot(vals$cca_plot)},
      "dp"={replayPlot(vals$plot_dp)},
      "segrda"={plot(vals$seg_rda_plot)}
    )


  }






  output$bn_download<-downloadHandler(
    filename = fn_downloadf,
    content = function(file) {
      removeModal()

      fn_download()
      dev.off()

      # a grid map set its own size: after its download the size used before it comes back
      # (it was set to 20 x 15, height and width swapped in relation to the default 15 x 20)
      if(isTRUE(vals$hw_changed)){
        before<-vals$hw_before_grid
        vals$fheight<-if(is.null(before$fheight)) 15 else before$fheight
        vals$fwidth<-if(is.null(before$fwidth)) 20 else before$fwidth
        vals$hw_changed<-F
      }
      file.copy(fn_downloadf(), file, overwrite=T)


    }
  )
  fn_downloadf<-reactive({
    name_a<-ifelse(!is.null(datalist_name),paste0(datalist_name,"_"),"")
    name_b<-ifelse(file!="",paste0(file,"_"),"")

    name_file<-paste0(name_a,name_b,name_c)
    if(input$fformat=="png") filename<-paste0(name_file,".png",sep="")
    if(input$fformat=="tiff") filename<-paste0(name_file,".tif",sep="")
    if(input$fformat=="jpeg") filename<-paste0(name_file,".jpg",sep="")
    if(input$fformat=="pdf") filename<-paste0(name_file,".pdf",sep="")
    if(input$fformat=="svg") filename<-paste0(name_file,".svg",sep="")
    return(filename)
  })




  get_args_dims<-reactive({
    fheight<-input$fheight
    req(fheight)
    fwidth<-input$fwidth
    req(fwidth)
    c(fwidth,fheight)
  })

  output$plotoutput<-renderImage({
    req(length(input$fig_preview)>0)
    req(isTRUE(input$fig_preview))
    req(length(vals$hand_plot)>0)
    args<-preview_args()
    req(args)

    withProgress( message = "Rendering preview",
                  {

                    # the preview uses the same scale as the download
                    fig_device(paste0(name_c,".png",sep=""),"png",args)
                    if(inherits(generic,'gtable')){
                      grid::grid.draw(generic)
                    } else{
                      switch(
                        vals$hand_plot,
                        "plot_funcion"=do.call(fun,args_plot),
                        "generic_ggmatrix"={print.ggmatrix(generic)},
                        "generic_gg"={plot(generic)},
                        "generic_replay"={replayPlot(generic)},
                        "Feature plot"=plot(vals$fm_downplot),
                        "EBNB"=plot(vals$plot_niche),
                        'Confusion Matrix Post-Shuffling'=plot(vals$feature_cm_plot),
                        'Correlation Plot'=replayPlot(vals$plot_correlation),
                        'Corr plot'=replayPlot(vals$corplot),
                        "k-means (pca reprentation)"= plot(vals$kmeans_plot_data),
                        "k-means (codebook)"=plot(vals$psom_plot),
                        "codebook clusters"=plot(vals$hc_tab4_plot),
                        "Ridge plot"=plot(vals$rid_plot),
                        "variable summary"={
                          replayPlot(vals$varplot)
                        },
                        "Factor plot"={plot(vals$factorsplot)},
                        "boxplot"={plot(vals$pbox_plot)},
                        "mds"= {plot(vals$pmds_plot)},
                        "rda"={plot(vals$rda_plot)},
                        "cca"={plot(vals$cca_plot)},
                        "dp"={replayPlot(vals$plot_dp)},
                        "segrda"={plot(vals$seg_rda_plot)}
                      )
                    }



                    dev.off()

                    list(src = paste0(name_c,".png",sep=""),
                         contentType = "image/png",
                         width = "auto",   # Scale it to fit the modal
                         height = "100%" ,
                         alt = "plot")



                  }
    )

  },deleteFile=TRUE)

  observeEvent(input$fheight,{})
  observeEvent(input$fwidth,{})
  observeEvent(input$fres,{

  })
  observeEvent(input$pointsize,{})
  observeEvent(input$fformat,{})


  output$out_fheight<-renderUI({})
  output$out_fwidth<-renderUI({

  })



  output$fig_setup<-renderUI({
    dims<-vals$dimension_display

    div(
      tags$script(HTML(
        "$(document).on('shown.bs.modal','#shiny-modal', function () {
       Shiny.setInputValue(id = 'modal_visible', value = true);
      });
     $(document).on('hidden.bs.modal','#shiny-modal', function () {
       Shiny.setInputValue(id = 'modal_visible', value = false);
     });"
      )),
      div(
        box_caret(
          ns("box_fig"),
          title="Data setup",
          color="#374061ff",
          inline=F,
          show_tittle = F,
          div(
            div( class="picker-flex fig_setup",style="display: flex; gap: 5px",class="spatial_tools spatial_setup",
                 numericInput(ns("fheight"), strong("Height (cm)"), min=2,  step=1, value = vals$fheight),
                 numericInput(ns("fwidth"), strong("Width (cm)"), min=2,  step=1, value = vals$fwidth),
                 numericInput(ns("fres"), strong("Resolution",tipright("The nominal resolution in ppi which will be recorded in the bitmap file")), value=vals$fres,step=50),
                 numericInput(ns("pointsize"), strong("Pointsize",tipright("Size of text, points and lines relative to the figure. 12 keeps the size seen in the app; 18 makes them 50% larger and 6 half as large, while the figure keeps its height, width and resolution. In PDF and SVG the page becomes 12/Pointsize times the height and width (vector files can be enlarged without loss).")),value=vals$pointsize,min=1,step=1),
                 pickerInput(ns("fformat"), strong("File type"), choices=formats,selected=vals$fformat),
            ),
            div(style="display: flex; align-items: center; gap:3px;",
                class="fig_tools",


            )
          )
        )
      )
    )
  })


  output$figview<-renderUI({
    box_caret("box_fig",
              title=NULL,
              show_tittle = T,
              # after a change of size, resolution or pointsize the preview must be updated before
              # downloading: "Update preview" takes the place of Download until it is clicked
              button_title = div(style="display: inline-block",
                                 div(id=ns("download_btn"),style="display: inline-block",class="fig-btn-down save_changes",downloadButton(ns("bn_download"),"Download")),
                                 shinyjs::hidden(div(id=ns("update_preview_btn"),style="display: inline-block",class="fig-btn-down save_changes",
                                                     actionButton(ns("update_preview"),"Update preview",icon("fas fa-sync"),style="width: auto; padding: 3px 8px")))),
              ab = inline(div(
                style="display: flex; align-items: center; gap:3px;",
                class="fig_tools",
                div(strong("Preview"),style="margin-left: 15px; margin-right: 10px"),
                uiOutput(ns("btn_view")),
                uiOutput(ns("btn_zoom")),
              )),
              div(class="figview_body",
                  imageOutput(ns("plotoutput")))
    )

  })



  observe({
    if(is.null(vals$fheight)){vals$fheight<-15}
    if(is.null(vals$fwidth)){vals$fwidth<-20}
    if(is.null(vals$fres)){vals$fres<-100}
    if(is.null(vals$pointsize)){vals$pointsize<-12}
    if(is.null(vals$fformat)){vals$fformat<-"png"}
  })
  observeEvent(input$remove_modal,ignoreInit = T,{
    if(input$remove_modal%%2)
      removeModal()
  })
  output$header<-renderUI({
    div(p(strong("action:"),"download", message),
        div(class="remove_modal", actionLink(ns("remove_modal"),"[x] close",style="position: absolute; top: 0px; right: 0px; padding: 10px; ")))
  })

  observeEvent(input$zoom_full,{
    vals$zoom_full<-input$zoom_full
  })


  observeEvent(input$zoom_full,{
    update
  })



  observe({
    if(is.null(vals$zoom_full)){
      vals$zoom_full<-F
    }
  })
  output$btn_zoom<-renderUI({

    div(
      actionButton(ns("toggle_zoom"), div(
        class="i_zoom_full0 zoom_full",tip="Preview at final size",
        icon(NULL, class="fas fa-solid fa-compress-arrows-alt")
      )),
      tags$style(HTML(
        "


div[tip]:hover:after{
content: attr(tip);

color: white;
position: absolute;
width: fit-content;
top: 23px;
left: 15px;
display: block;
z-index: 9999999;
background-color: MidnightBlue;
font-size: 12px;
padding: 3px;
padding-left: 10px;
padding-right: 10px;
border-radius: 3px 3px 3px 3px;
}
.i_zoom_full0 {
position: relative
}



        "
      )),

      tags$script(HTML(paste0("
        // The script runs each time the modal opens: the state lives on window and the wheel
        // listener is registered once per page (top-level let failed from the 2nd modal on).
        (function(){
        var fz = window.__imescFigZoom = {scale: 1, full: false};

        // Scroll-based zooming
        if (!window.__imescFigWheel) {
          window.__imescFigWheel = true;
          document.addEventListener('wheel', function(event) {
            const image = document.querySelector('.figview_body img');
            var z = window.__imescFigZoom;
            if (image && z) {
              event.preventDefault();
              if (event.deltaY < 0) {
                z.scale += 0.5;
              } else {
                z.scale -= 0.5;
                if (z.scale < 1) z.scale = 1;  // Prevent zoom out below original size
              }
              image.style.transform = 'scale(' + z.scale + ')';
            }
          }, {passive: false});
        }

        // Toggle zoom when the button is clicked
        var btn = document.getElementById('",ns('toggle_zoom'),"');
        if (btn) btn.addEventListener('click', function() {
          const image = document.querySelector('.figview_body img');
          if (image) {
            if (fz.full) {
              // Reset to initial scale
              fz.scale = 1;
              image.style.transform = 'scale(1)';
              // Update button icon and toggle state
              document.getElementById('",ns('toggle_zoom'),"').innerHTML = '<div class=\"i_zoom_full0\"><div  class=\"i_zoom_full\"  tip=\"Preview at final size\"><i class=\"fas fa-solid fa-compress-arrows-alt\"></i></div></div>';
              fz.full = false;
            } else {
              // Zoom to full size
              const originalWidth = image.naturalWidth;
              const displayedWidth = image.clientWidth;
              const fullScale = originalWidth / displayedWidth;

              fz.scale = fullScale;
              image.style.transform = 'scale(' + fullScale + ')';
              // Update button icon and toggle state
              document.getElementById('",ns('toggle_zoom'),"').innerHTML = '<div class=\"i_zoom_full0\"><div  class=\"i_zoom_expand\" tip=\"Preview fitting to screen\"><i class=\"fas fa-solid fa-expand\"></i></div></div>';
              fz.full = true;
            }
          }
        });
        })();
      ")))
    )
  })
  modal_downfig<-function(){
    showModal({
      tags$div(
        tags$div(class="figview_dialog",
                 modalDialog(

                   div(
                     tags$head(tags$style(HTML(
                       ".figview_body  {background: white;
          height: calc(100vh - 240px);

margin: 4px; overflow-y: auto; overflow-x: auto;

          }
.fig_setup .form-control {
height: 30px;
border-radius: 0px;
}
  .box_title .fig_tools .btn {
height: 20px;
width: 30px;
font-size: 13px;
 # color: #696969;
 }
  .box_title .fig_tools .btn i{
 color: #696969;
padding-top: 2px;
font-size: 13px
 }

.fig-btn-down .btn  {
width: 100px;
margin-top: -2px;
margin-right: -3px;
box-sizing: content-box;
border:0px solid;
padding: 3px;
height: 20px;
}


"
                     ))),
                     uiOutput(ns('fig_setup')),
                     uiOutput(ns("figview")),

                   ),
                   title=uiOutput(ns("header")),

                   tags$style(HTML("
        .figview_body img {
          transition: transform 0.05s ease;  /* Smooth zoom transition */
          transform-origin: center center;   /* Zoom from the center */
        }
      ")),

                   easyClose = T

                 )
        )
      )
    })
  }



modal_downfig()

observeEvent(input$fig_preview,{
  vals$fig_preview<-input$fig_preview
})
icon_showfig<-reactive({
  i<-if(isFALSE(vals$fig_preview)){
    icon(NULL,class='fas fa-solid fa-eye-slash')
  } else{
    icon(NULL,class='fas fa-solid fa-eye')
  }
  div(class='i_zoom_full0',i,tip="Toggle preview")
})
output$btn_view<-renderUI({
  bsButton(ns("fig_preview"),icon_showfig(),type="toggle",value=vals$fig_preview,class="background: red")
})

observeEvent(input$fig_preview,{
  shinyjs::toggle(selector=".figview_body",condition=isTRUE(vals$fig_preview))
  shinyjs::toggle("btn_zoom",condition=isTRUE(vals$fig_preview))
})
observe({
  if(is.null(vals$fig_preview)){vals$fig_preview<-T}
})







}
