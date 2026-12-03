

#' @export

# Application server
app_server<-server<-function(input, output, session) {
  # anonymous usage statistics (funs_usage_stats.R): one count per run, sent after the page is
  # shown (a slow or absent connection never delays the app); turned off in Home > Version
  session$onFlushed(function(){
    if(is.null(usage_stats_done$sent)){
      usage_stats_done$sent<-TRUE
      usage_stats_send()
    }
  },once=TRUE)
# Load required packages and update the loading message to indicate progress.

  session$sendCustomMessage("update_loading_message", "initializing packages...")

  base_packs<-c("ggplot2","sf","kohonen","raster")
  sapply(seq_along(base_packs),function(i){
    message <- paste0(
      "<span>Initializing packages... <span style='color: orange;'>",
      base_packs[[i]],
      "</span></span>"
    )
    session$sendCustomMessage("update_loading_message", message)
    library(base_packs[[i]],character.only = T)

  })


  session$sendCustomMessage("update_loading_message", "almost ready...")



  t0<-Sys.time()
# Stop the R process when the Shiny session ends to prevent zombie processes.
  # session$onSessionEnded(function() {    stopApp()  })



  #server_init<-Sys.time()

  #ns_tab5<-NS('hc_tab5')
  once_load<-reactiveValues(df=0)

# Add custom event listeners to enhance interactivity, such as tooltips and dynamic tabs.
  shinyjs::onevent("mouseenter", "savepoint_out", hide(selector=".tooltip"))

  observeEvent(input$savepoint_out,ignoreInit = T,{

    vals$update_pp<-'tool10'
    updateTabsetPanel(session,"disable_tool",selected=vals$update_pp)
  })
  # Configure maximum file upload size to 100GB to handle large datasets.
  options(shiny.maxRequestSize=100*1024^3)



  myBookmarks<-vals<-reactiveValues(
    cur_tool_menu="menu_intro",
    cur_unsup_menu="menu_som",
    cur_sup_menu="menu_nb",
    cur_cc_menu="menu_compare",
    curpage002=1,
    curpage001=1,
    lock_change=F,
    cur_fheight=15,
    cur_fwidth=20,
    cur_fres="100",
    cur_pointsize=12,
    cur_fformat="png",
    cutfacs=F,
    map_data_raster=NULL,
    saved_data=list(),
    saved_model=NULL,
    saved_kcustom=NULL,

    saved_divset_value=0,
    som_unsaved=0,


    shptool="upload",
    bmu_points=T,
    bmuleg=F,
    # bags
    bagdata=c(T,T),
    bagmodel=FALSE,
    baghc=F,
    bagpart0=0,
    baghc0=0,
    bagbp0=0,
    bagshp=F,
    bag_submenu=0,
    bag_user_bp=NULL,


    # hands
    hand_plot=0,
    hand_save=0,
    hand_save2=NULL,
    hand_save3=NULL,
    hand_down=0,

    #results
    bmu_p_results=0,
    cm_rf=0,
    conf_rf=0,
    som_results=NULL,
    pcorr_results=0,

    map_data_disc=NULL,
    map_data_interp=NULL,
    map_fac_disc=NULL,
    map_fac_interp=NULL,
    smw_dp=NULL,
    rfd_res=0,
    rfm_res=0,
    RF_results=NULL,
    rf_unsaved=0,
    map_res=0,

    ##plot
    conf_som=0,
    bmus_pred_plot=0,
    rda_plot=0,
    cca_plot=0,
    seg_rda_plot=0,
    pbox_plot=0,
    pclus_plot=0,
    bmus_plot=0,
    pprop_plot=0,
    varplot=0,
    pmds_plot=0,
    ppca_plot=0,
    pdend_plot=0,



    ##Map



    showcoords=F,
    showfactors=F,
    nmax=4,
    nmax_idp=NA,
    nmin_idp=3,
    omax=0,
    maxdist=NA,
    idp=4,
    scalesize_color=T,
    scalesize_size=T,
    pt_factor=1,
    pt_coords=1,
    pt_points_min=0,
    pt_points=1,
    pt_legend=12,
    pt_titlemap=12,
    showguides=F,
    lwd_guides=1,
    scale_map=T,
    colored_map=F,

    #internal
    new_facts=NULL,

    segrda_windows=NULL,
    plot_we=0,
    plot_dp=NULL,
    splitBP=F,
    insertbmu=F,
    sidebar=T,

# Define default color palettes for visualizations, including continuous and categorical scales.
    newcolhabs=list(
      "turbo" = viridis::turbo,
      "matlab.like2"= colorRamps::matlab.like2,
      "viridis" = viridis::viridis,
      "plasma" = viridis::plasma,
      "Rushmore1"=colorRampPalette(wesanderson::wes_palette("Rushmore1",100,type ="continuous")),
      "FantasticFox1"=colorRampPalette(wesanderson::wes_palette("FantasticFox1",100,type ="continuous")),
      "inferno"=viridis::inferno,
      "heat"=grDevices::heat.colors,
      "Blues"=colorRampPalette(RColorBrewer::brewer.pal(9,"Blues")),
      "Purples"=colorRampPalette(RColorBrewer::brewer.pal(9,"Purples")),
      "Greens"=colorRampPalette(RColorBrewer::brewer.pal(9,"Greens")),
      "Grays"=colorRampPalette(c("gray90","gray10")),
      "gray" = colorRampPalette("gray"),
      "white" = colorRampPalette("white"),
      "black" = colorRampPalette("black"),
      "midnight" = colorRampPalette("#112446"),
      "royalblue" = colorRampPalette("royalblue"),
      "firebrick" = colorRampPalette("firebrick"),
      "forestGreen" = colorRampPalette("forestGreen"),
      "goldenrod3" =  colorRampPalette("goldenrod3"),
      'spectral'=colorRampPalette(RColorBrewer::brewer.pal(11,name='Spectral')),
      'RdYlGn'=colorRampPalette(RColorBrewer::brewer.pal(11,name='RdYlGn')),
      'RdYlBu'=colorRampPalette(RColorBrewer::brewer.pal(11,name='RdYlBu')),
      'RdGy'=colorRampPalette(RColorBrewer::brewer.pal(11,name='RdGy')),
      'RdBu'=colorRampPalette(RColorBrewer::brewer.pal(11,name='RdBu')),
      'PuOr'=colorRampPalette(RColorBrewer::brewer.pal(11,name='PuOr')),
      'PRGn'=colorRampPalette(RColorBrewer::brewer.pal(11,name='PRGn')),
      'PiYG'=colorRampPalette(RColorBrewer::brewer.pal(11,name='PiYG')),
      'BrBG'=colorRampPalette(RColorBrewer::brewer.pal(11,name='BrBG')),



      "BuGn"=colorRampPalette(RColorBrewer::brewer.pal(9,"BuGn")),
      "BuPu"=colorRampPalette(RColorBrewer::brewer.pal(9,"BuPu")),
      "GnBu"=colorRampPalette(RColorBrewer::brewer.pal(9,"GnBu")),


      "Oranges"=colorRampPalette(RColorBrewer::brewer.pal(9,"Oranges")),
      "OrRd"=colorRampPalette(RColorBrewer::brewer.pal(9,"OrRd")),
      "PuBu"=colorRampPalette(RColorBrewer::brewer.pal(9,"PuBu")),


      "PuBuGn"=colorRampPalette(RColorBrewer::brewer.pal(9,"PuBuGn")),
      "PuRd"=colorRampPalette(RColorBrewer::brewer.pal(9,"PuRd")),
      "Purples"=colorRampPalette(RColorBrewer::brewer.pal(9,"Purples")),

      "RdPu"=colorRampPalette(RColorBrewer::brewer.pal(9,"RdPu")),
      "Reds"=colorRampPalette(RColorBrewer::brewer.pal(9,"Reds")),
      "YlGn"=colorRampPalette(RColorBrewer::brewer.pal(9,"YlGn")),


      "YlGnBu"=colorRampPalette(RColorBrewer::brewer.pal(9,"YlGnBu")),
      "YlOrBr"=colorRampPalette(RColorBrewer::brewer.pal(9,"YlOrBr")),
      "YlOrRd"=colorRampPalette(RColorBrewer::brewer.pal(9,"YlOrRd"))









    ) ## in global
  )


# Utility function to invert RGB colors for better contrast in visualizations.
  invert_color <- function(color) {
    # Convert the color to RGB
    rgb_val <- col2rgb(color)

    # Invert the RGB values (255 - original value)
    inverted_rgb <- 255 - rgb_val

    # Convert the inverted RGB values back to hexadecimal color
    inverted_hex <- rgb(inverted_rgb[1], inverted_rgb[2], inverted_rgb[3], maxColorValue = 255)

    return(inverted_hex)
  }
# Generate preview images for color palettes and store them for rendering in the UI.
  get_colorimages<-reactive({

    vals$colors_img<-NULL
    for(i in 1:length(vals$newcolhabs)) {
      palname<-names(vals$newcolhabs)[i]
      palette_name<-paste("palette",i)
      outfile<-tempfile(fileext = ".png")

      png(outfile, height =70, width=300)
      par(mar=c(0,0,0,0),mai=c(0,0,0,0),mgp=c(0,0,0),oma=c(0,0,0,0),omi=c(0,0,0,0),xpd=T,ann=F, bg=NA, fg=NA)
      colors<-getcolhabs(vals$newcolhabs,names(vals$newcolhabs)[i],256)
      image(t(matrix(seq(0,1,length.out=256), nrow=1)), axes=F,col=  colors)
     # rect(0.3,0.3,0.7,0.8, col=adjustcolor("white",0.5))
     # text(0.5,.5,label=i,cex=5,col="black")

      style=   paste0("background:",adjustcolor("white",0.3),";position: absolute; left: 10px; z-index: 9999; top: 3px; padding: 3px; font-size:11px;color: black")





      dev.off()
      palette1<-base64enc::dataURI(file =outfile,mime = "image/png")
      vals$colors_img<-rbind(vals$colors_img,
                             data.frame(
                               val=palname,img= sprintf(
                                 HTML(
                                   paste0(
                                     img(src = palette1, height = '20',width = '100',style="margin-top:-40px;margin-bottom:-40px;margin-left:-20px;margin-right:-20px;"),
                                     div(em(palname),style=style)
                                   )
                                 )
                               )
                             ))
      vals$newcolhabs[[palname]]<-colorRampPalette(colors,alpha=T)

    }
    vals$once_cols<-T

  })
  observeEvent(vals$newcolhabs,{
    req(is.null(vals$once_cols))
    get_colorimages()

  })

# Allow users to create and save comments for specific Datalists for improved documentation.
  last_btn<-reactiveValues(df='tools_drop1')
  output$note_target<-renderUI({
    # selected=NULL
    # selected=ifelse(input$tabs=='menu_upload',input$data_bank,vals$cur_data)
    tags$div(style="max-width: 250px",pickerInput("note_targ","1. Select the target Datalist:",names(vals$saved_data), selected=NULL))
  })
  modal_comment<-reactive({
    modalDialog(
      title="Create a comment",
      easyClose = T,
      footer=div(modalButton("Cancel"), inline(uiOutput("confirm_note"))),
      div(
        uiOutput("note_target"),
        uiOutput("note_create")
      )
    )
  })
  observeEvent(ignoreInit = T,input$qnote_open,{
    showModal( modal_comment())
  })
  observeEvent(ignoreInit = T,input$confirm_note,{
    vals$note<-gsub("\n",'<br/>',input$note_new)
    attr(vals$saved_data[[input$note_targ]],"notes")<-vals$note
    vals$note<-NULL
    showModal(removeModal())
  })
  output$confirm_note<-renderUI({
    actionButton("confirm_note","3. Confirm")
  })
  output$note_create<-renderUI({
    req(input$note_targ)
    textAreaInput("note_new", "2. Comments:", value = gsub("<br/>","\n",attr(vals$saved_data[[input$note_targ]],"notes")), width = '500px',
                  height = '150px', cols = NULL, rows = NULL, placeholder = NULL,
                  resize = "both")
  })

  observeEvent(ignoreInit = T,input$tabs,{
    vals$cur_tab<-input$tabs
  }, priority=0)

  observeEvent(vals$newdata,{
    req(isTRUE(vals$newdata))
    vals$newdata<-NULL
    updateTabsetPanel(session,"tabs",selected="menu_upload")
  })
  observeEvent(ignoreInit = T,input$tabs,{
    # remove_unsaved_models()
  })


  output$imesc_title<-renderUI({
    gettitle()
  })
  gettitle<-reactive({
    div(style="color: #05668D", id="menu-title",


        switch(input$tabs,
               "menu_intro"={""},
               "menu_upload"={},
               'menu_explore'={},
               'menu_sl'={},

               'menu_som'={},

               'menu_som2'={},


               "menu_compare"={},

               'menu_kmeans'={},
               'menu_dbscan'={},
               'menu_hc'={},

               'menu_maps2'={},
               'menu_box'={},

               'menu_div'={},
               'menu_down'={
                 h4(strong("Download Center"))
               }

        )

    )
  })








  output$map_header<-renderUI({
    sptools_data$server('sptools_data',vals)
    NULL
  })

  output$map_panels<-renderUI({
    div(
      sptools_data$ui("sptools_data"),
      uiOutput('map_header'),
      sptools_panels$ui("sptools_panels"),
      uiOutput("sptools_panels_server")
    )


  })

  output$sptools_panels_server<-renderUI({
    sptools_panels$server('sptools_panels',vals=vals)
    NULL
  })



# Validate input data for mapping modules and toggle UI elements accordingly.
  validate_data_map<-reactive({
    validate_data(vals$data_map)
  })




  observeEvent(validate_data_map(),{
    if(isTRUE(validate_data_map())){
      shinyjs::hide("invalid_data_map")
      shinyjs::show("map_data_out")
    } else{
      shinyjs::show("invalid_data_map")
      shinyjs::hide("map_data_out")
    }
  })



  savereac<-reactive({
    tosave<-isolate(reactiveValuesToList(vals))
    tosave<-tosave[-which(names(vals)%in%c("saved_data","newcolhabs",'colors_img'))]
    tosave<-tosave[-which(unlist(lapply(tosave,function(x) object.size(x)))>1000)]
    tosave$saved_data<-vals$saved_data
    tosave$newcolhabs<-vals$newcolhabs
    tosave$colors_img<-vals$colors_img
    tosave$ssom_tab0<-vals$ssom_tab0

    tosave$saved_ensemble<-vals$saved_ensemble
    tosave$screeplot_results<-vals$screeplot_results

    #saveRDS(reactiveValuesToList(input),"input.rds")
    #saveRDS(tosave,"savepoint.rds")
    beepr::beep(10)

  })
  observeEvent(ignoreInit = T,input$flashsave,{
    savereac()

  })
  delay(500,{
    if(!length(grep("connect/apps",getwd()))>0) {
      if(file.exists(paste0(getwd(),'/savepoint.rds'))){
        #showModal(load_qsave_modal()        )
      }
    }
  })



  observeEvent(ignoreInit = T,input$quick_load,{
    showModal(  load_qsave_modal())
  })
  load_qsave_modal<-reactive({
    modalDialog(
      size="m",
      easyClose =T,
      title="Load savepoint",
      footer=div(
        actionButton("load_qsave","Yes"),
        modalButton("No")
      ),
      div(

        div("There is a",em('savepoint', style="color: Grey"),"file in your working directory. Would you like to load it?"),
        div(strong('Directory:'),getwd()),
        div(strong('File:'),'savepoint.rds'),


      ))
  })
  load_qsave<-reactive({
    req(once_load$df==0)
    action<-0
    if(length(input$load_qsave)>0){
      if(input$load_qsave %% 2|input$lastkeypresscode == 13){action<-1} else  if(input$lastkeypresscode == 27){ action<-0 }
    }


    action
  })
  output$qsave_btn<-renderUI({
    req(getwd()=="D:/R3/imesc/imesc3")
    req(length(vals$saved_data)>0)
    div(id="quick_save",tiphelp_icon(actionButton("flashsave",icon(verify_fa = FALSE,name=NULL,class="fas fa-bolt")),"Creates savepoint file in your working directory","top"))
  })
  exist_save<-reactiveValues(df=0)
  observe({
    if(file.exists(paste0(getwd(),'/savepoint.rds'))){
      exist_save$df<-1
    }
  })
  output$qload_btn<-renderUI({
    req(!length(grep("connect/apps",getwd()))>0)
    req( exist_save$df==1)
    tiphelp_icon(actionButton("quick_load",icon(verify_fa = FALSE,name=NULL,class="fas fa-spinner")),"Load savepoint file from your working directory","top")
  })
  output$qcomment_btn<-renderUI({
    req(length(vals$saved_data)>0)
    div(tiphelp_icon(actionButton("qnote_open",icon(verify_fa = FALSE,name=NULL,class="fas fa-comment")),"Creates a comment for the Datalist","top"))
  })
  output$footer_qsave<-renderUI({
    div(class="footer_buttons",
        #p(em("by: Danilo C Vieira")),
        style="background: transparent; color: white",
        # contact (plain text) just left of the buttons, or at the right end when there are none
        inline(span(style="margin-right: 10px; white-space: nowrap",em("Contact:"),imesc_contact_email)),
        inline(uiOutput("imesc_footer"))
    )
  })
  output$imesc_footer<-renderUI({

    div(id="qsave_btns",
        inline(uiOutput("qsave_btn"))
        #inline(uiOutput("qload_btn")),
        # comment button removed from the footer (it sat next to the contact): comments are
        # written in the Data bank
        #inline(uiOutput("qcomment_btn"))
    )
  })


  observeEvent(input$dimension,{
    delay(500,{vals$dimension_display<-input$dimension})
  })




  output$preprocess<-renderUI({
    pre_process$server("preproc", vals)
    NULL
  })
  output$publication_pdf<-renderUI({
    req(identical(input$intro_tabs,"intro7"))
    tags$iframe(
      src = "paper.pdf#zoom=100",
      width = "100%",
      height = "600px",
      style = "border: none;"
    )
  })
# Dynamically render side panel modules based on the current user selections.
  output$menu_intro_out<-renderUI({
    div(style="background: white",
        tabsetPanel(
          id="intro_tabs",
          tabPanel("Welcome",
                   value="intro1",
                   column(12,
                          style="background: white",
                          textintro(),
                          uiOutput("license")
                   )),
          tabPanel("Authors",
                   value="intro2",
                   textauthors()),
          tabPanel("Version",value="intro5",
                   column(12, style="background: white",
                          div(
                            p(h4(style="margin-top 25px",span("iMESc", style="font-family: 'Alata', sans-serif;")),version),
                            p(strong("Last update:"),last_update)

                          ),
                          uiOutput("sys_info"),
                          div(em("developed by Danilo C Vieira"))


                   )
          ),
          tabPanel(
            "Documentation",value="intro5",
            column(6, style="background: white",
                   div("Access the complete documentation at",tags$a(href="https://danilocvieira.github.io/iMESc_help",target="_blank",HTML("iMESc<sup>help!</sup>")),"for detailed guides and support. It provides everything needed to effectively utilize iMESc."),
                   #HTML("Access the complete documentation at <a href='https://danilocvieira.github.io/iMESc_help' target='_blank'>iMESc<sup>help!</sup></a> for detailed guides and support. It provides everything needed to effectively utilize iMESc."),
            )),
          tabPanel(
            "Video Tutorials",value="intro6",
            column(
              12, style="background: white",
              column(
                3,class="mp0",
                radioGroupButtons(
                  "video_tab",NULL,
                  direction ="vertical",
                  justified = FALSE,
                  choices=c(
                    "Creating Datalists"="video1",
                    "Pre-processing tools"="video2",
                    "Descriptive tools"="video3",
                    "Biodiversity tools"="video4",
                    "Spatial tools"="video5",
                    "Self-Organizing Maps"="video6",
                    "Hierarchical Clustering"="video7",
                    "K-Means"="video8",
                    "Density-based clustering"="video13",
                    "Supervised Algorithms"="video9",
                    "Validation schemes"="video14",
                    "Compare Models"="video10",
                    "Exchange Attributes"="video11",
                    "SHP toolbox"="video12"
                  )
                )),
              column(9,class="mp0",uiOutput("videos"))
            )),
          tabPanel(
            "Publication", value = "intro7",
            column(
              12, style = "background: white",
              h4("Published Article"),
              p(
                tags$a(
                  href = "https://www.frontiersin.org/journals/environmental-science/articles/10.3389/fenvs.2025.1533292/full",
                  target = "_blank",
                  "click here to access the online version at *Frontiers in Environmental Science*."
                )
              ),

              uiOutput("publication_pdf")


            )
          ),
          tabPanel(
            title = tagList(
              icon("newspaper"),
              "News"
            ),
            value = "news",
            tags$style(HTML("
    .news-card {
      padding: 20px;
      margin-bottom: 20px;
      border-radius: 14px;
      color: #ffffff;
      box-shadow: 0 4px 12px rgba(0, 0, 0, 0.15);
    }

    .news-card h4 {
      margin-top: 10px;
      margin-bottom: 15px;
      font-weight: 700;
    }

    .news-card p {
      font-size: 15px;
      line-height: 1.5;
    }

    .news-date {
      display: inline-block;
      padding: 4px 10px;
      border-radius: 20px;
      font-size: 12px;
      font-weight: 600;
      background-color: rgba(255, 255, 255, 0.25);
    }

    .news-card-blue {
      background: linear-gradient(135deg, #1f77b4, #0b3c5d);
    }

    .news-card-green {
      background: linear-gradient(135deg, #2ca25f, #006d2c);
    }

    .news-card-orange {
      background: linear-gradient(135deg, #e66101, #8c2d04);
    }

    .news-list > .news-card:nth-child(6n+1) {
      background: linear-gradient(135deg, #2f8f83, #14524d);
    }

    .news-list > .news-card:nth-child(6n+2) {
      background: linear-gradient(135deg, #3867b7, #162f63);
    }

    .news-list > .news-card:nth-child(6n+3) {
      background: linear-gradient(135deg, #b65f2a, #693016);
    }

    .news-list > .news-card:nth-child(6n+4) {
      background: linear-gradient(135deg, #6d5aa8, #35265f);
    }

    .news-list > .news-card:nth-child(6n+5) {
      background: linear-gradient(135deg, #8a7a23, #4c4210);
    }

    .news-list > .news-card:nth-child(6n+6) {
      background: linear-gradient(135deg, #27719a, #10394f);
    }
  ")),
            div(
              class = "news-list",
              style="padding: 10px; font-size: 12px",
              div(
                class = "news-card news-card-green",
                div(class = "news-date", "3 December 2026"),
                h4(icon("book-open"), " Help for each supervised algorithm"),
                div("The help of ", strong("Supervised Algorithms"), " has an overview of the module and one page per algorithm: how it works, a schematic, its result on the same toy data, the tuning parameters, strengths, cautions and a link to its R documentation (including rfGA)."),
                div("The SOM has an overview help next to the module title, and its suggested grid size now follows Vesanto et al. (2000): the ratio of the sides comes from the PCA eigenvalues of the training data.")
              ),
              div(
                class = "news-card news-card-blue",
                div(class = "news-date", "2 December 2026"),
                h4(icon("circle-question"), " Revised in-app help"),
                div("The help windows of the pre-processing tools, supervised validation, SOM, hierarchical clustering, k-means, density-based clustering, spatial tools, diversity, descriptive tools and Compare Models were rewritten, starting from the concepts and with explanatory figures.")
              ),
              div(
                class = "news-card news-card-orange",
                div(class = "news-date", "2 December 2026"),
                h4(icon("object-group"), " Merge Datalists keeps every attribute"),
                div("Merge Datalists now merges the Temporal-Attribute and keeps the factors and coordinates of every merged Datalist (before, those of the first Datalist were used).")
              ),
              div(
                class = "news-card news-card-green",
                div(class = "news-date", "30 November 2026"),
                h4(icon("calculator"), " Classic Statistics"),
                div("A new tool, ", strong("Options > 15. Classic Statistics",.noWS="after"), ", runs classic tests on the Numeric- and Factor-Attributes of a Datalist, with tables, plots and an interpretation of the results."),
                div("Parametric: assumptions, t tests, ANOVA, correlation, regression and GLM. Non-parametric: two groups, several groups, rank correlation and contingency tables. Multivariate: PERMANOVA, ANOSIM and Mantel.")
              ),
              div(
                class = "news-card news-card-blue",
                div(class = "news-date", "30 November 2026"),
                h4(icon("map"), " Time filter and Grid Maps panels"),
                div("In Spatial Tools, maps can be filtered by a date range of the Temporal-Attribute, and ", strong("Grid Maps"), " builds its panels from the levels of a factor or from time periods (e.g. seasons), with editable subtitles, the same colours in every map and a layout preview.")
              ),
              div(
                class = "news-card news-card-orange",
                div(class = "news-date", "24-30 November 2026"),
                h4(icon("timeline"), " Reuse of validation folds"),
                div("Spatial (24 November), temporal and spatiotemporal (30 November) folds can be saved in the Factor-Attribute and used again in other models, so that models trained on the same Datalist are compared with the same splits.")
              ),
              div(
                class = "news-card news-card-green",
                div(class = "news-date", "24 November 2026"),
                h4(icon("map-location-dot"), " Spatial autocorrelation"),
                div("Spatial Tools has a new ", strong("Autocorrelation"), " tab: global Moran's I, Local Moran (LISA) cluster maps and correlograms, with the spatial weights chosen by the user.")
              ),
              div(
                class = "news-card news-card-blue",
                div(class = "news-date", "24 November 2026"),
                h4(icon("draw-polygon"), " Shapefiles as Base and Layer shapes"),
                div("Base and Layer shapes accept the files of a shapefile as well as .rds files, in Create Datalist and in the Data Bank.")
              ),
              div(
                class = "news-card news-card-orange",
                div(class = "news-date", "23-24 November 2026"),
                h4(icon("image"), " Figure downloads"),
                div("Figure downloads show a preview, remember the size, scale text, points and lines of every plot with the point size, and offer JPEG. Map downloads include the background tiles."),
                div("The SOM network plot now replays the real training of the model, from the starting codebook.")
              ),
              div(
                class = "news-card news-card-green",

                div(
                  class = "news-date",
                  "9 October 2026"
                ),

                h4(
                  icon("circle-nodes"),
                  " Density-based clustering (DBSCAN / HDBSCAN)"
                ),

                div(
                  "A new ",
                  strong("Density-based clustering"),
                  " module was added to ",
                  strong("Unsupervised Algorithms",.noWS="after"),
                  ". It finds groups separated by low-density regions, without setting the number of clusters, and marks isolated points as noise."
                ),

                div(
                  "It runs on the Numeric-Attribute or on a SOM codebook, with automatic parameter suggestions (validated with simulated data), principal axes for many variables, the DBCV quality index, condensed tree and dendrogram views, GLOSH outlier scores, cluster sorting, saved models and prediction of new data."
                )
              ),
              div(
                class = "news-card news-card-blue",

                div(
                  class = "news-date",
                  "9 October 2026"
                ),

                h4(
                  icon("shield-halved"),
                  " Forecast horizons without data leakage"
                ),

                div(
                  strong("Supervised Algorithms"),
                  " now checks the temporal validation for data leakage: derived temporal predictors (lags, rolling windows) are compared with the validation scheme, and horizons that would use future information are flagged."
                ),

                div(
                  "A new ",
                  strong("Recursive"),
                  " horizon evaluation forecasts step by step from each origin, recomputing the lags from the model's own predictions. Direct forecasts with lead targets are checked for the required gap, and temporal blocks can follow calendar units (week, month, year)."
                )
              ),
              div(
                class = "news-card news-card-orange",

                div(
                  class = "news-date",
                  "9 October 2026"
                ),

                h4(
                  icon("magnifying-glass-chart"),
                  " Outlier Handling tool"
                ),

                div(
                  "A new ",
                  strong("Outlier Handling"),
                  " tool was added to Pre-processing. Outliers can be detected with univariate (robust z, IQR, z-score, percentiles, Rosner's ESD), temporal (Hampel filter) or multivariate (Mahalanobis) methods, by variable and group."
                ),

                div(
                  "Flagged values can be inspected and then replaced by NA, capped at the limits, replaced by the median, or removed."
                )
              ),
              div(
                class = "news-card",

                div(
                  class = "news-date",
                  "9 October 2026"
                ),

                h4(
                  icon("chart-column"),
                  " Scatter plots with regression and Histograms"
                ),

                div(
                  strong("Descriptive Tools"),
                  " has a new ",
                  strong("Scatter plot"),
                  " tab with linear and multiple regression (fit line, coefficients and diagnostics), and a new ",
                  strong("Histogram"),
                  " tab (single histogram or one panel per variable)."
                )
              ),
              div(
                class = "news-card",

                div(
                  class = "news-date",
                  "8 October 2026"
                ),

                h4(
                  icon("chart-area"),
                  " Temporal predictions in Supervised Algorithms"
                ),

                div(
                  "A new ",
                  strong("Temporal"),
                  " tab was added to ",
                  strong("Predict"),
                  " for models trained with a Datalist that has a Temporal-Attribute."
                ),

                div(
                  "Users can plot observed and predicted values through time, map predicted, observed, or error values (RMSE, MAE, bias or accuracy) with north arrow and scale bar, inspect residuals by location and time (Hovmoller diagram), follow error metrics through time, compare observed vs predicted values by season, month or year, and check the autocorrelation of the residuals. All plots and tables can be downloaded."
                )
              ),
              div(
                class = "news-card",

                div(
                class = "news-card news-card-green",
                div(class = "news-date", "8 October 2026"),
                h4(icon("fill-drip"), " Imputation by group and Exchange Attributes"),
                div("Data imputation can impute by group, with the grouping factor taken from the same or from another Datalist, and ", strong("Exchange Attributes"), " moves columns between the Numeric- and the Factor-Attribute.")
              ),
              div(
                  class = "news-date",
                  "3 September 2026"
                ),

                h4(
                  icon("chart-line"),
                  " Temporal Descriptives in Descriptive Tools"
                ),

                div(
                  "A new ",
                  strong("Temporal Descriptives"),
                  " tab was added to the ",
                  strong("Descriptive Tools"),
                  " module."
                ),

                div(
                  "Users can now summarize, plot, and inspect temporal patterns with time series plots, period summaries, autocorrelation, trend estimates, and change-through-time tables, with plot and table downloads."
                )
              ),
              div(
                class = "news-card news-card-green",

                div(
                  class = "news-date",
                  "3 September 2026"
                ),

                h4(
                  icon("shuffle"),
                  " SMOTE for classification and regression"
                ),

                div(
                  "A new ",
                  strong("SMOTE"),
                  " tool was added to the preprocessing toolbox for creating synthetic observations from imbalanced datasets."
                ),

                div(
                  "The tool supports classification with classic SMOTE and Borderline-SMOTE, plus regression with SMOTER for rare low and/or high values of a numeric response. Users can combine predictor and response variables from compatible Datalists and optionally interpolate coordinate and temporal attributes from Datalist X."
                )
              ),
              div(
                class = "news-card news-card-blue",

                div(
                  class = "news-date",
                  "3 September 2026"
                ),

                h4(
                  icon("satellite"),
                  " FZA satellite temporal example data"
                ),

                div(
                  "The example data menu now includes ",
                  strong("FZA satellite temporal data",.noWS="after"),
                  ", a temporal dataset from the Foz do Amazonas region."
                ),

                div(
                  "This example includes Numeric, Coords, Temporal, Base-Shape, and Layer-Shape attributes, with monthly satellite-derived variables such as chlorophyll, primary productivity, sea-surface temperature, and related oceanographic predictors."
                )
              ),
              div(
                class = "news-card news-card-blue",

                div(
                  class = "news-date",
                  "26 June 2026"
                ),

                h4(
                  icon("clock"),
                  " Temporal attributes and preprocessing tools"
                ),

                div(
                  strong("Temporal-Attribute"),
                  " is now supported as a dedicated Datalist component for dates, date-times, time-only values, years, months, seasons, and other temporal descriptors."
                ),

                div(
                  "The preprocessing module now includes tools to format/edit temporal attributes, filter rows by temporal attributes, and preserve temporal information when datasets are transformed or aggregated."
                )
              ),
              div(
                class = "news-card news-card-green",

                div(
                  class = "news-date",
                  "26 June 2026"
                ),

                h4(
                  icon("wand-magic-sparkles"),
                  " Temporal and spatio-temporal feature engineering"
                ),

                div(
                  "New preprocessing tools can create temporal and spatio-temporal predictors from ",
                  strong("Numeric-Attribute",.noWS="after"),
                  ", ",
                  strong("Coords-Attribute",.noWS="after"),
                  ", and ",
                  strong("Temporal-Attribute"),
                  " information."
                ),

                div(
                  "These tools help users derive modelling-ready variables from time, space, and their interaction while keeping the original Datalist structure organized."
                )
              ),
              div(
                class = "news-card news-card-orange",

                div(
                  class = "news-date",
                  "26 June 2026"
                ),

                h4(
                  icon("timeline"),
                  " Temporal and spatio-temporal validation"
                ),

                div(
                  "The ",
                  strong("Supervised Algorithms"),
                  " module now supports temporal validation and spatio-temporal validation schemes for model training and evaluation."
                ),

                div(
                  "Users can create temporal block CV, prequential temporal CV, spatiotemporal contiguous block CV, and prequential spatiotemporal block CV schemes, including rolling or expanding temporal windows."
                )
              ),
              div(
                class = "news-card news-card-blue",

                div(
                  class = "news-date",
                  "12 May 2026"
                ),

                h4(
                  icon(
                    name = NULL,
                    class="custom_side-icon sup-icon"
                  ),
                  " Spatial Block Cross-Validation"
                ),

                div(
                  "Spatial block cross-validation was implemented in the ",
                  strong("Supervised Algorithms"),
                  " menu, inside the ",
                  strong("Resampling"),
                  " box."
                ),

                div(
                  "To use this option, select ",
                  strong("\"Spatial Block CV\""),
                  " and create a spatial validation scheme before running the analysis."
                )
              ),
              div(
                class = "news-card news-card-green",

                div(
                  class = "news-date",
                  "12 May 2026"
                ),

                h4(
                  icon("bug-slash"),
                  " Leaflet bug fixes"
                ),

                div(
                  "Bugs related to Leaflet maps in the ",
                  strong("Spatial Tools"),
                  " menu were fixed."
                ),

                div(
                  "This update improves map rendering and spatial visualization stability inside iMESc."
                )
              )

            )

          )


        )
    )
  })

# Tutorial videos
  get_video<-reactive({
    switch(input$video_tab,
           "video1"={'https://danilocvieira.github.io/iMESc_help/images/t1-creating-datalist.mp4'},
           "video2"={'https://danilocvieira.github.io/iMESc_help/images/pre-processing.mp4'},
           "video3"={'https://danilocvieira.github.io/iMESc_help/images/module02-descriptive-tools.mp4'},
           "video4"={'https://danilocvieira.github.io/iMESc_help/images/module03-biodiversity-tools.mp4'},
           "video5"={'https://danilocvieira.github.io/iMESc_help/images/module04-spatial-tools.mp4'},
           "video6"={'https://danilocvieira.github.io/iMESc_help/images/module05-supersom.mp4'},
           "video7"={'https://danilocvieira.github.io/iMESc_help/images/module06-hierarchical-clustering.mp4'},
           "video8"={'https://danilocvieira.github.io/iMESc_help/images/module07-kmeans.mp4'},
           "video9"={'https://danilocvieira.github.io/iMESc_help/images/module08-supervised-algorithms.mp4'},
           "video10"={'https://danilocvieira.github.io/iMESc_help/images/module09-compare-models.mp4'},
           "video11"={'https://danilocvieira.github.io/iMESc_help/images/options-exchange-factors-variables.mp4'},
           "video12"={'https://danilocvieira.github.io/iMESc_help/images/options-shp-toolbox.mp4'},
           "video13"={'https://danilocvieira.github.io/iMESc_help/images/module06b-density-based-clustering.mp4'},
           "video14"={'https://danilocvieira.github.io/iMESc_help/images/module08b-supervised-validation.mp4'})
  })

  output$videos<-renderUI({
    tags$video(
      id = "myVideo",
      height="400px",
      src = get_video(),
      type = "video/mp4",
      autoplay=FALSE,
      muted=TRUE,
      playsinline=TRUE,
      loop=F,
      controls=T)

  })
  output$license<-renderUI({
    column(12,
           column(12, h4(strong('Copyright Notice'), style="color: #05668D;"),
                  p(icon('copyright'),'2023 Danilo Candido Vieira and Gustavo Fonseca. All rights reserved.'),
                  p('The content, coding, and related assets associated with the iMESc project are the sole property of the authors, Danilo Candido Vieira and Gustavo Fonseca. Redistribution, modification, commercial use, or any other form of utilization of this project is strictly prohibited without the express written consent of the authors.'),

                  h4(strong('License'), style="color: #05668D;"),
                  p("This project is licensed under the Creative Commons Attribution-NonCommercial-NoDerivatives 4.0 International (CC BY-NC-ND 4.0) license. This license allows others to download the project and share it with others as long as they credit the authors, but they can't change it in any way or use it commercially."),

                  h4(strong("Disclaimer"), style="color: #05668D;"),
                  p("The iMESc application ('the software') is provided 'as-is', without warranty of any kind, express or implied, including but not limited to the warranties of merchantability, fitness for a particular purpose, and non-infringement. In no event shall the authors or copyright holders be liable for any claim, damages or other liability, whether in an action of contract, tort or otherwise, arising from, out of, or in connection with the software or the use or other dealings in the software."),

                  p("While efforts have been made to ensure the accuracy and reliability of the software, the authors cannot guarantee that the software will always operate error-free or that it is completely secure. Users are advised to exercise their own skill and care with respect to their use of the software."),

                  p("The software may contain links to other websites or resources. The authors are not responsible for the availability of such external sites or resources, and do not endorse and are not responsible or liable for any content, advertising, products, or other materials on or available from such sites or resources.")
           ))
  })
  # Home > Version: the environment iMESc is tested with (tested_with, z_global.R) and that of this
  # session, read when the tab is shown (useful in bug reports)
  output$sys_info<-renderUI({
    row<-function(label,value){
      div(style="display: table-row",
          div(style="display: table-cell; padding-right: 5px; text-align: right",strong(label)),
          div(style="display: table-cell; color: #05668D;",value))
    }
    os<-utils::osVersion
    if(is.null(os)) os<-R.version$os
    div(
      h5(strong("Developed and tested with:")),
      div(style="display: table",
          lapply(names(tested_with),function(i) row(paste0(i,":"),tested_with[[i]]))),
      h5(strong("This session:"),style="margin-top: 15px"),
      div(style="display: table",
          row("R version:",paste(R.version$major,R.version$minor,sep=".")),
          row("Operating system:",os),
          row("Platform:",R.version$platform),
          row("shiny:",as.character(utils::packageVersion("shiny")))),
      h5(strong("Usage statistics:"),style="margin-top: 15px"),
      uiOutput("usage_stats_status")
    )
  })
  output$usage_stats_status<-renderUI({
    vals$usage_stats_choice
    if(usage_stats_disabled()) return(div(em("Not sent from this copy (git clone, server, Docker or IMESC_NO_STATS).")))
    on<-!isFALSE(usage_stats_read()$consent)
    div(
      span(style="color: #05668D;",if(on) "on" else "off"),
      actionLink("usage_stats_toggle",if(on) "turn off" else "turn on",style="margin-left: 8px"),
      div(em(usage_stats_text),style="max-width: 600px; font-size: 12px; color: #555555")
    )
  })
  observeEvent(input$usage_stats_toggle,{
    usage_stats_set_consent(isFALSE(usage_stats_read()$consent))
    vals$usage_stats_choice<-Sys.time()
  })

  validate_datatalist<-reactive({
    if(!length(vals$saved_data)>0){

      div(style="padding: 40px",
          div(icon("triangle-exclamation", style="color: gold"),emgray('No',strong('Datalist',style="color: #05668D"),' found.')),
          div(emgray('iMESc requires at least one Datalist to access its modules.')),
          div(emgray('Please',strong('create a Datalist',style="color: #05668D"),' using the plus button in the',strong("Pre-Processing Tools",style="color: #05668D"))),
      )

    } else{
      NULL
    }
  })

  session$sendCustomMessage("update_loading_message", "Finishing...")
  observe({

    cond<-length(vals$saved_data)>0
    shinyjs::toggle('module_databank',condition=cond)
    shinyjs::toggle('module_desctools',condition=cond)
    shinyjs::toggle('module_divtools',condition=cond)
    shinyjs::toggle('module_spatialtools',condition=cond)
    shinyjs::toggle('module_supersom',condition=cond)
    shinyjs::toggle('module_hc',condition=cond)
    shinyjs::toggle('module_kmeans',condition=cond)
    shinyjs::toggle('module_dbscan',condition=cond)
    shinyjs::toggle('module_sl',condition=cond)
    shinyjs::toggle('module_compare',condition=cond)

  })

  output$validate_databank<-renderUI({validate_datatalist()})
  output$validate_desctools<-renderUI({validate_datatalist()})
  output$validate_divtools<-renderUI({validate_datatalist()})
  output$validate_spatialtools<-renderUI({validate_datatalist()})
  output$validate_supersom<-renderUI({validate_datatalist()})
  output$validate_hc<-renderUI({validate_datatalist()})
  output$validate_kmeans<-renderUI({validate_datatalist()})
  output$validate_dbscan<-renderUI({validate_datatalist()})
  output$validate_sl<-renderUI({validate_datatalist()})
  output$validate_comp<-renderUI({validate_datatalist()})
  output$menu_bank_out<-renderUI({
    #validate(need(length(vals$saved_data)>0,"No Datalist found"))
    div(

      databank_module$ui("module_databank"),
      uiOutput("databank_module_server")
    )



  })
  output$databank_module_server<-renderUI({
    databank_module$server('module_databank', vals=vals)

    NULL
  })



  output$menu_div_out<-renderUI({
    div(
      diversity_tool$ui("module_div"),
      uiOutput("module_div_server")
    )

  })

  output$module_div_server<-renderUI({
    mod_div<-diversity_tool$server("module_div",  vals=vals)
    NULL
  })
  output$menu_hc_out<-renderUI({

    div( hc_module$ui("module_hc"),
         uiOutput('module_hc_server'))

  })
  output$module_hc_server<-renderUI({
    hc_module$server('module_hc', vals=vals)
    NULL
  })
  output$menu_kmeans_out<-renderUI({
    div(
      k_means_module$ui("module_kmeans"),
      uiOutput("module_kmeans_out")
    )

  })
  output$module_kmeans_out<-renderUI({
    k_means_module$server('module_kmeans',vals)
    NULL
  })
  output$menu_dbscan_out<-renderUI({
    div(
      dbscan_module$ui("module_dbscan"),
      uiOutput("module_dbscan_out")
    )
  })
  output$module_dbscan_out<-renderUI({
    dbscan_module$server('module_dbscan',vals)
    NULL
  })


  output$menu_upload_out<-renderUI({
    div(
      desctools$ui("module_desctools"),
      uiOutput("module_desctools_server")
    )

  })


  output$module_desctools_server<-renderUI({
    desctools$server("module_desctools",  vals=vals)
    NULL
  })



  output$menu_sl_out<-renderUI({
    div(
      sl_module$ui("module_sl"),
      uiOutput("module_sl_server")
    )

  })
output$module_sl_server<-renderUI({
  sl_module$server("module_sl",vals)
  NULL
})



  output$menu_som_out<-renderUI({
    div(imesc_supersom$ui("module_supersom"),
        uiOutput('som_out'))


  })
  output$som_out<-renderUI({
    imesc_supersom$server("module_supersom",vals=vals)
    NULL
  })


  output$menu_keras_out<-renderUI({
    # module_keras$server("keras",vals=vals)
    NULL
  })




  output$menu_spd_out<-renderUI({
    #validate(need(length(vals$saved_data)>0,"No Datalist found"))
    res<-module_ui_spd("module_spd")
    mod_spd<-callModule(module_server_spd, "module_spd",  vals=vals, df_colors=vals$colors_img,newcolhabs=newcolhabs,df_symbol=df_symbol)
    removeModal()
    res
  })

  output$menu_ensemble_out<-renderUI({
    #validate(need(length(vals$saved_data)>0,"No Datalist found"))
    #res<-module_ui_comp2("ensemble")
    #callModule(module_server_comp2, "ensemble",  vals=vals, df_colors=vals$colors_img,newcolhabs=newcolhabs)
    #res
  })
  output$menu_compare_out<-renderUI({

    column(12,
      compare_models$ui("module_comp"),
      uiOutput("module_comp_server")
    )

  })


  output$module_comp_server<-renderUI({
    compare_models$server("module_comp",  vals)
    NULL
  })

  observeEvent(vals$update_curtab,{
    updateTabsetPanel(session,"tabs",selected=vals$update_curtab)
    vals$update_curtab<-NULL
  })

  once_savepoint<-reactiveVal(F)
  observeEvent(input$savepoint_yes,{
    req(file.exists("savepoint.rds"))
    req(isFALSE(once_savepoint()))
    once_savepoint(TRUE)


    newvals0<-newvals<-readRDS('savepoint.rds')

    newvals <-newvals0[!names(newvals)%in%c('newcolhabs','colors_img')]


    newvals$module_states<-NULL
    newvals$update_state<-NULL


    if(is.null(newvals$cur_data)){newvals$cur_data<-names(vals$saved_data)[[1]]}
    vals<-myBookmarks
    for (var in names(newvals) ) {
      vals[[var]]<-newvals[[var]]
    }


    delay(500,{
      # updateTextInput(session, "tabs", value = newvals$cur_tab)
      runjs("Shiny.setInputValue('last_btn', 'fade');")
    })

    removeModal()
  })

  observeEvent(vals$saved_data,{
    if(length(vals$saved_data)>0){
      shinyjs::hide("disable_tool")
    }
  })

  t1<-Sys.time()
  #print(t1-t0)




  observeEvent(vals$collectInputs,{
    req(vals$collectInputs==1)
    input_ids<- names(input)
    state <- collectInputs(session, input_ids)  # Collect all inputs dynamically
    vals$input_state<-state  # Save the current state
    vals$collectInputs<-2

  })

  module_ids<-c('module_databank','module_desctools','module_div', 'sptools_data','sptools_panels','module_supersom','module_hc','module_kmeans','module_dbscan','module_sl','module_comp')
  observe({
    if(is.null(vals$fheight)){vals$fheight<-15}
    if(is.null(vals$fwidth)){vals$fwidth<-20}
    if(is.null(vals$fres)){vals$fres<-100}
    if(is.null(vals$pointsize)){vals$pointsize<-12}
    if(is.null(vals$fformat)){vals$fformat<-"png"}
  })

  observeEvent(vals$saved_data,{
    datalist_names_in<-as.character(sapply(vals$saved_data,function(x){
      attr(x,"datalist")
    }))
    if(any(datalist_names_in!=names(vals$saved_data))){
      for(i in seq_along(vals$saved_data) ){
        attr(vals$saved_data[[i]],"datalist")<-names(vals$saved_data)[i]
      }
    }
  })

  output$preprocessing<-renderUI({

  })


 # time000<-readRDS('inst/www/time000.rds')
  #timeend<-Sys.time()
  #print(timeend-time000)
  session$sendCustomMessage("hideSpinner", list())
  message("Ready")
}


