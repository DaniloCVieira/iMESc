
#' The desctools module provides a comprehensive suite of tools for descriptive analysis and visualization of datasets in the iMESc application.
#'
#' ## Key Features:
#' 1. Interactive Descriptive Analysis:
#'    - Modular structure for various descriptive statistics and visualizations.
#'    - Includes tabs for summaries, boxplots, ridge plots, pair plots, correlation plots, MDS, PCA, RDA, and segmented RDA (segRDA).
#'
#' 2. Dynamic Data Handling:
#'    - Seamlessly integrates with saved datasets for reactive and interactive analysis.
#'    - Automatically updates the available datasets when changes are made to the saved data.
#'
#' 3. Advanced Visualization Tools:
#'    - Summaries: Display numeric summaries of datasets.
#'    - Boxplots: Visualize distributions across variables.
#'    - Ridge Plots: Compare distributions across multiple categories.
#'    - Pair Plots: Generate scatterplots and correlations for variable pairs.
#'    - Correlation Plots: Visualize relationships between variables.
#'    - MDS (Multidimensional Scaling): Project high-dimensional data into 2D space.
#'    - PCA (Principal Component Analysis): Decompose data variance into principal components.
#'    - RDA (Redundancy Analysis): Perform constrained ordination.
#'    - segRDA: Advanced segmented redundancy analysis.
#'
#' 4. User Interaction:
#'    - Select datasets for analysis through a user-friendly dropdown menu.
#'    - Toggle visibility of tools and inputs dynamically based on the selected analysis tab.
#'
#' 5. Extensibility and Integration:
#'    - Each descriptive tool is implemented as a separate submodule, enabling easy customization and extension.
#'    - Fully integrated with the iMESc application for preprocessing, visualization, and advanced analytics workflows.
#'
#' @export
desctools<-list()
#' @export
desctools$ui<-function(id){
  module_progress("Loading module: Descriptive Tools")
  ns<-NS(id)
  tagList(
    div(



      h4("Descriptive Tools",title_help(ns("desc_help"),"What each tab does: click for details"), class="imesc_title"),

      div(
        style="background: white",
        #actionLink(ns("teste_comb"),"SAVE"),
        # uiOutput(ns("bug")),

        div(

          tabsetPanel(
            id=ns('desc_options'),
            selected="tab1",
            tabPanel('1. Summaries',
                     value="tab1",
                     desctools_tab1$ui(ns("summaries")),
                     uiOutput(ns("desc_tab1"))
            ),
            tabPanel('2. Boxplot',
                     value="tab2",

                     uiOutput(ns("desc_tab2"))
            ),
            tabPanel('3. Ridges',
                     value="tab3",

                     uiOutput(ns("desc_tab3"))
            ),

            tabPanel(
              '4. Pair plot',
              value="tab4",
              uiOutput(ns("desc_tab4"))
            ),
            #  tabPanel('Histogram',value="tab_histo",uiOutput(ns("dtab_histogram"))),

            tabPanel('5. Correlation plot',
                     value="tab5",

                     uiOutput(ns("desc_tab5"))
            ),
            tabPanel(
              '6. MDS',
              value="tab6",

              uiOutput(ns("desc_tab6"))

            ),
            tabPanel(
              '7. PCA',
              value="tab7",

              uiOutput(ns("desc_tab7"))
            ),
            tabPanel(
              '8. RDA',
              value="tab8",

              uiOutput(ns("desc_tab8"))
            ),
            tabPanel(
              '9. segRDA',
              value="tab9",

              uiOutput(ns("desc_tab9"))

            ),
            tabPanel(
              '10. CCA',
              value="tab_cca",

              uiOutput(ns("desc_tab_cca"))

            ),
            tabPanel(
              '11. Temporal Descriptives',
              value="tab10",

              uiOutput(ns("desc_tab10"))

            ),
            tabPanel(
              '12. Scatter plot',
              value="tab11",

              uiOutput(ns("desc_tab11"))

            ),
            tabPanel(
              '13. Histogram',
              value="tab12",

              uiOutput(ns("desc_tab12"))

            )


          )


        )


      ))
  )

}
#' @export
desctools$server<-function (id,vals ){

  moduleServer(id,function(input,output,session){
    box_caret_server("box_setup1")

    ns<-session$ns

    observeEvent(input$desc_help,{
      showModal(modalDialog(
        title="Descriptive Tools: what each tab does",
        easyClose=TRUE,size="l",
        footer=modalButton("Close"),
        div(style="font-size: 13px; line-height: 1.45",
            p("Descriptive tools summarise and visualise the data of a Datalist: distributions, relations between variables, ordinations and time series. The ordinations (MDS, PCA, RDA and CCA) are descriptive: iMESc runs no permutation test of these models. A few tabs do report tests: the significance of the correlations (Correlation plot), of the fitted vectors (envfit, in MDS), of the breaks and of the piecewise model (segRDA) and of the trends (Mann-Kendall, in Temporal Descriptives). For hypothesis tests on groups and models, see Classic Statistics in the Pre-processing tools."),
            help_tabs_table(list(
              c("1. Summaries","Summary statistics of the Datalist and of its Numeric, Factor and Temporal attributes.","check the data: ranges, missing values, levels and sampling periods."),
              c("2. Boxplot","The distribution of variables (median, quartiles, outliers), optionally by the levels of a factor.","compare groups and spot outliers."),
              c("3. Ridges","Density curves of the variables, optionally by the levels of a factor.","compare the shape of the distributions (skewness, several modes)."),
              c("4. Pair plot","Scatter plots of every pair of variables, with their distributions and correlations.","see the relations among a few variables at once."),
              c("5. Correlation plot","The correlation matrix of the variables as a coloured grid.","find groups of correlated (redundant) variables."),
              c("6. MDS","Non-metric multidimensional scaling: the observations placed so that their distances reflect the chosen dissimilarity (e.g. Bray-Curtis); optional fitted vectors of variables (envfit).","see how similar the observations are, e.g. the species composition of the samples."),
              c("7. PCA","Principal component analysis: the main gradients of the numeric variables and the contribution of each variable.","reduce many correlated variables to a few axes and see which variables drive them."),
              c("8. RDA","Redundancy analysis (or distance-based RDA): the part of the variation of a set of variables (Y) explained by other variables (X).","see how much the environment explains, e.g., the species composition."),
              c("9. segRDA","Piecewise RDA along an ordered gradient (e.g. depth or distance), with the dissimilarity profile that locates the breaks.","find thresholds and transitions (ecotones) along a gradient."),
              c("10. CCA","Canonical correspondence analysis: species composition constrained by explanatory variables, assuming unimodal responses.","relate species to the environment along long gradients."),
              c("11. Temporal Descriptives","Time series of a variable: trend, Mann-Kendall test, seasonal decomposition (STL) and cross-correlation between two series (needs a Temporal-Attribute).","describe trends, seasonality and lags between variables."),
              c("12. Scatter plot","Two variables against each other, with a fitted regression (e.g. linear or polynomial), its confidence band and equation, and colours or panels by a factor.","look at one relationship in detail."),
              c("13. Histogram","The frequency distribution of a variable.","check skewness and choose a transformation.")
            )),
            p(style="margin-top: 10px; color: #5f6b75",em("Each tab has its own setup; most plots have a Download link and Plot options. The Descriptive tools section of the help describes every option."))
        )
      ))
    })

    vals$rid_plot<-NULL
    vals$rda_plot <-NULL
    vals$cca_plot <-NULL
    vals$smw_dp<-NULL
    vals$segrda_model<-NULL
    vals$mds<-NULL
    vals$corr_plot<-NULL
    vals$plot_dp<-NULL
    vals$seg_rda_plot<-NULL
    vals$pbox_plot<-NULL
    vals$dp_smw<-NULL
    vals$splitBP<-NULL




    output$desc_tab1<-renderUI({
      desctools_tab1$server("summaries",vals)
      NULL
    })


    output$desc_tab2<-renderUI({
      div(
        desctools_tab2$ui(ns("boxplot")),
        uiOutput(ns('boxplot_server'))
      )
    })
    output$boxplot_server<-renderUI({
      desctools_tab2$server("boxplot",vals)
      NULL
    })



    output$desc_tab3<-renderUI({
      div(
        desctools_tab3$ui(ns("ridges")),
        uiOutput(ns('ridges_server'))
      )
    })
    output$ridges_server<-renderUI({
      desctools_tab3$server("ridges",vals)
      NULL
    })

    output$desc_tab4<-renderUI({
      div(
        desctools_tab4$ui(ns("ggpair")),
        uiOutput(ns('ggpair_server'))
      )
    })
    output$ggpair_server<-renderUI({
      desctools_tab4$server("ggpair",vals)
      NULL
    })


    output$desc_tab5<-renderUI({
      div(
        desctools_tab5$ui(ns("corr")),
        uiOutput(ns('corr_server'))
      )
    })
    output$corr_server<-renderUI({
      desctools_tab5$server("corr",vals)
      NULL
    })


    output$desc_tab6<-renderUI({
      div(
        desctools_tab6$ui(ns("mds")),
        uiOutput(ns('mds_server'))
      )
    })
    output$mds_server<-renderUI({
      desctools_tab6$server("mds",vals)
      NULL
    })

    output$desc_tab7<-renderUI({
      div(
        desctools_tab7$ui(ns("pca")),
        uiOutput(ns('pca_server'))
      )
    })
    output$pca_server<-renderUI({
      desctools_tab7$server("pca",vals)
      NULL
    })



    output$desc_tab8<-renderUI({
      div(
        desctools_tab8$ui(ns("rda")),
        uiOutput(ns('rda_server'))
      )
    })
    output$rda_server<-renderUI({
      desctools_tab8$server("rda",vals)
      NULL
    })

    output$desc_tab9<-renderUI({
      div(
        desctools_tab9$ui(ns("segrda")),
        uiOutput(ns('segrda_server'))
      )
    })
    output$segrda_server<-renderUI({
      desctools_tab9$server("segrda",vals)
      NULL
    })

    # CCA: same module as the RDA, run with vegan::cca
    output$desc_tab_cca<-renderUI({
      div(
        desctools_tab8$ui(ns("cca"),method="cca"),
        uiOutput(ns('cca_server'))
      )
    })
    output$cca_server<-renderUI({
      desctools_tab8$server("cca",vals,method="cca")
      NULL
    })

    output$desc_tab10<-renderUI({
      div(
        desctools_tab10$ui(ns("temporal_descriptives")),
        uiOutput(ns('temporal_descriptives_server'))
      )
    })
    output$temporal_descriptives_server<-renderUI({
      desctools_tab10$server("temporal_descriptives",vals)
      NULL
    })

    output$desc_tab11<-renderUI({
      div(
        desctools_tab11$ui(ns("scatter")),
        uiOutput(ns('scatter_server'))
      )
    })
    output$scatter_server<-renderUI({
      desctools_tab11$server("scatter",vals)
      NULL
    })

    output$desc_tab12<-renderUI({
      div(
        desctools_tab12$ui(ns("histogram")),
        uiOutput(ns('histogram_server'))
      )
    })
    output$histogram_server<-renderUI({
      desctools_tab12$server("histogram",vals)
      NULL
    })



    observe({
      shinyjs::toggle('box_data_descX',condition=!input$desc_options%in%c('tab9','tab8','tab_cca','tab10','tab11','tab12',"tab_omi",'tab2'))
    })
    getdata_descX<-reactive({
      req(input$data_descX)
      vals$saved_data[[input$data_descX]]})
    observeEvent(input$data_descX,{
      vals$desc_data_x<-vals$saved_data[[input$data_descX]]
    })
    observeEvent(vals$saved_data,{
      choices=names(vals$saved_data)
      selected=vals$cur_data
      selected=get_selected_from_choices(selected,choices)
      updatePickerInput(session,'data_descX',choices=choices, selected=selected)
    })

    observeEvent(input$data_descX,{
      vals$cur_data<-input$data_descX
    })


    observe({
      req(vals$update_state)
      update_state<-vals$update_state
      ids<-names(update_state)
      update_on<-grepl(id,ids)
      names(update_on)<-ids
      to_loop<-names(which(update_on))
      withProgress(min=1,max=length(to_loop),message="Restoring",{
        for(i in to_loop) {
          idi<-gsub(paste0(id,"-"),"",i)
          incProgress(1)
          restored<-restoreInputs2(session, idi, update_state[[i]])

          if(isTRUE(restored)){
            vals$update_state[[i]]<-NULL
          }

        }
      })

    })


  })
}


## Logic for Tranforming data
transform_module<-list()
transform_module$ui<-function(id, label="Transformation"){
  ns<-NS(id)
  transf_label<-sapply(transf_df,function(x) x$label)
  transf_value<-sapply(transf_df,function(x) x$value)
  names(transf_value)<-transf_label
  pickerInput_fromtop_live(ns("transf"),label,choices=transf_value)
}
transform_module$server<-function(id,data){
  moduleServer(id,function(input,output,session){



    return(transf_data(data,input$transf,colnames(data)))

  })
}

## Variable used to color the points of the ordination plots (PCA, RDA, segRDA).
## Any Datalist holding all analysed observations can be the source, from its
## Factor-Attribute (categorical colors) or Numeric-Attribute (continuous gradient
## with editable breaks). Values are matched by observation ID.
points_color_source<-list()
points_color_source$ui<-function(id){
  ns<-NS(id)
  div(
    pickerInput_fromtop(ns("datalist"),tiphelp5("Color by Datalist","Datalist with the variable used to color the points. It must contain all observations of the analysed Datalist."),choices=NULL,options=shinyWidgets::pickerOptions(liveSearch=TRUE)),
    radioButtons(ns("attr"),NULL,c("Factor-Attribute"="factor","Numeric-Attribute"="numeric"),selected="factor",inline=TRUE),
    pickerInput_fromtop(ns("var"),"Variable:",choices=NULL,options=shinyWidgets::pickerOptions(liveSearch=TRUE)),
    div(id=ns("breaks_box"),
        textInput(ns("breaks"),tiphelp5("Breaks","Values shown in the color legend of the continuous gradient, separated by commas. Edit them to change the legend."),value=""))
  )
}
points_color_source$server<-function(id,vals,data){
  moduleServer(id,function(input,output,session){
    observeEvent(list(vals$saved_data,data()),{
      # only Datalists containing every observation of the analysed data
      ids<-rownames(data())
      choices<-names(vals$saved_data)[vapply(vals$saved_data,function(d) all(ids%in%rownames(d)),logical(1))]
      selected<-get_selected_from_choices(isolate(input$datalist)%||%attr(data(),"datalist"),choices)
      if(!length(selected)) selected<-get_selected_from_choices(attr(data(),"datalist"),choices)
      updatePickerInput(session,"datalist",choices=choices,selected=selected)
    })
    source_table<-reactive({
      req(input$datalist%in%names(vals$saved_data))
      d<-vals$saved_data[[input$datalist]]
      if(identical(input$attr,"numeric")){
        d<-d[,vapply(d,is.numeric,logical(1)),drop=FALSE]
      } else{
        d<-attr(d,"factors")
      }
      validate(need(!is.null(d)&&ncol(d)>0,"The selected attribute has no columns."))
      d
    })
    observeEvent(source_table(),{
      choices<-colnames(source_table())
      updatePickerInput(session,"var",choices=choices,selected=get_selected_from_choices(isolate(input$var),choices))
    })
    observe({
      shinyjs::toggle("breaks_box",condition=identical(input$attr,"numeric"))
    })
    # automatic breaks whenever a new numeric variable is chosen
    observeEvent(list(input$var,input$attr,input$datalist),{
      req(identical(input$attr,"numeric"),input$var%in%colnames(source_table()))
      v<-source_table()[[input$var]]
      br<-pretty(range(v,na.rm=TRUE),n=5)
      br<-br[br>=min(v,na.rm=TRUE)&br<=max(v,na.rm=TRUE)]
      updateTextInput(session,"breaks",value=paste(br,collapse=", "))
    })
    reactive({
      req(input$var)
      tab<-source_table()
      req(input$var%in%colnames(tab))
      ids<-rownames(data())
      validate(need(all(ids%in%rownames(tab)),paste0("Datalist '",input$datalist,"' does not contain all observations of the analysed Datalist.")))
      out<-tab[ids,input$var,drop=FALSE]
      if(identical(input$attr,"numeric")){
        b<-suppressWarnings(as.numeric(trimws(unlist(strsplit(input$breaks%||%"",",")))))
        b<-sort(unique(b[!is.na(b)]))
        attr(out,"breaks")<-if(length(b)>=2) b else NULL
      } else{
        # a factor keeps all its levels, so each class keeps its colour (palettes named by level)
        if(!is.factor(out[,1])) out[,1]<-factor(out[,1])
      }
      out
    })
  })
}

## Logic for tab 1 - Summaries
desctools_timeattr<-list()
desctools_timeattr$ui<-function(id){
  ns<-NS(id)
  div(
    column(
      4,class="mp0",style="max-height: 400px; overflow-y: auto",
      box_caret(
        ns("box_timeattr_a"),
        color="#c3cc74ff",
        title="Options",
        div(
          pickerInput_fromtop_live(ns("time_var"),"Time variable:",choices=NULL),
          numericInput(ns("time_bins"),"Bins:",value=30,min=2,step=1),
          numericInput(ns("time_base_size"),"Base size:",value=12,min=6,step=1),
          colourpicker::colourInput(ns("time_fill"),"Fill:",value="#77AADD",showColour="background",allowTransparent=T),
          colourpicker::colourInput(ns("time_border"),"Border:",value="black",showColour="background",allowTransparent=T),
          textInput(ns("time_title"),"Title:",value="Temporal Attribute Distribution"),
          textInput(ns("time_xlab"),"X lab:",value="Time"),
          textInput(ns("time_ylab"),"Y lab:",value="Number of Observations")
        )
      )
    ),
    column(
      8,class="mp0",
      box_caret(
        ns("box_timeattr_b"),
        title="Plot",button_title=actionLink(ns("downp_timeattr"),"Download",icon("download")),
        div(plotOutput(ns("time_plot"),height="390px"))
      ),
      box_caret(
        ns("box_timeattr_c"),
        title="Summary",
        div(tableOutput(ns("time_summary")))
      )
    )
  )
}
desctools_timeattr$server<-function(id, vals, data){
  moduleServer(id,function(input,output,session){
    box_caret_server("box_timeattr_a")
    box_caret_server("box_timeattr_b")
    box_caret_server("box_timeattr_c")

    time_data<-reactive({
      time<-attr(data(),"time")
      req(time)
      validate(need(ncol(time)>0,"No Time-Attribute found."))
      time
    })

    infer_time_type<-function(x, varname){
      x_no_na<-na.omit(x)
      if(length(x_no_na)==0) return("Empty")

      varname<-tolower(varname)
      x_chr<-as.character(x_no_na)
      x_num<-suppressWarnings(as.numeric(x_no_na))

      if(inherits(x,c("POSIXct","POSIXlt"))) return("Date-Time")
      if(inherits(x,"Date")) return("Date")
      if(all(grepl("^\\d{4}-\\d{2}$", x_chr))) return("Year-Month")
      if(all(grepl("^\\d{4}$", x_chr)) && all(x_num>=1000 & x_num<=3000, na.rm=TRUE)) return("Year")
      if(all(grepl("^\\d{1,2}$", x_chr)) && all(x_num>=1 & x_num<=12, na.rm=TRUE)) return("Month")
      if(all(grepl("^\\d{1,2}:\\d{2}(:\\d{2})?$", x_chr))) return("Time")
      if(grepl("year.*month|month.*year|year_month|month_year|ym", varname) && all(grepl("^\\d{4}[-_/]\\d{1,2}$", x_chr))) return("Year-Month")
      if(grepl("year", varname)) return("Year")
      if(grepl("month", varname)) return("Month")
      if(grepl("date", varname)) return("Date")
      if(is.numeric(x)) return("Temporal index")

      "Temporal label"
    }

    time_summary_df<-reactive({
      time<-time_data()
      data.frame(
        Variable=colnames(time),
        Type=mapply(infer_time_type,time,colnames(time),USE.NAMES=FALSE),
        Class=sapply(time,function(x) paste(class(x),collapse="/")),
        Missing=sapply(time,function(x) sum(is.na(x))),
        Unique=sapply(time,function(x) length(unique(na.omit(x)))),
        Min=sapply(time,function(x) {
          x<-na.omit(x)
          if(length(x)==0) return(NA)
          if(inherits(x,c("Date","POSIXct","POSIXlt")) || is.numeric(x)) as.character(min(x)) else as.character(x[1])
        }),
        Max=sapply(time,function(x) {
          x<-na.omit(x)
          if(length(x)==0) return(NA)
          if(inherits(x,c("Date","POSIXct","POSIXlt")) || is.numeric(x)) as.character(max(x)) else as.character(x[length(x)])
        }),
        stringsAsFactors=FALSE,
        row.names=NULL
      )
    })

    observeEvent(time_data(),{
      choices<-colnames(time_data())
      selected<-get_selected_from_choices(input$time_var,choices)
      updatePickerInput(session,"time_var",choices=choices,selected=selected)
    })

    time_plot<-reactive({
      req(input$time_var,input$time_fill,input$time_border)
      time<-time_data()
      x<-time[[input$time_var]]
      df<-data.frame(time=x)
      unique_n<-length(unique(na.omit(x)))

      if((inherits(x,c("Date","POSIXct","POSIXlt")) || is.numeric(x)) && unique_n>30){
        p<-ggplot(df, aes(x=time))+
          geom_histogram(bins=input$time_bins,fill=input$time_fill,color=input$time_border,na.rm=TRUE)
      } else {
        df$time<-as.factor(df$time)
        p<-ggplot(df, aes(x=time))+
          geom_bar(fill=input$time_fill,color=input$time_border,na.rm=TRUE)+
          theme(axis.text.x=element_text(angle=45,hjust=1))
      }

      p<-p+
        labs(title=input$time_title,x=input$time_xlab,y=input$time_ylab)+
        theme_bw(base_size=input$time_base_size)

      vals$timeattr_plot<-p
      p
    })

    output$time_plot<-renderPlot({
      time_plot()
    })

    output$time_summary<-renderTable({
      time_summary_df()
    },striped=TRUE,bordered=TRUE,spacing="xs")

    observeEvent(ignoreInit=T,input$downp_timeattr,{
      vals$hand_plot<-"generic_gg"
      generic<-imesc_plot_or_null(time_plot())
      module_ui_figs("downfigs")
      callModule(
        module_server_figs,
        "downfigs",
        vals=vals,
        generic=generic,
        message="Time-Attribute plot",
        name_c="time_attribute",
        datalist_name=attr(data(),"datalist")
      )
    })
  })
}

desctools_tab1<-list()
desctools_tab1$ui<-function(id){
  ns<-NS(id)
  div(
    box_caret(ns("box_setup1"),inline=F,show_tittle=F,
              color="#374061ff",
              title="Setup",
              div(style="display: flex; gap: 20px;align-items: center",
                  div(class="setup_box picker-flex",style="margin-top: -10px",

                      pickerInput_fromtop(ns("data_descX"),strong("Datalist:"),choices = NULL, options=shinyWidgets::pickerOptions(liveSearch =T))),
                  uiOutput(ns("summary_all"))

              )),
    div(tabsetPanel(
      id=ns("summ_options"),
      tabPanel(
        value="Datalist",
        title = "1.1. Datalist",
        uiOutput(ns('render_datalist'))),
      tabPanel(
        value="Variables",
        title = "1.2. Numeric-Attribute",
        #uiOutput(ns("stats_data")),

        column(4,class="mp0",style="max-height: 400px; overflow-y: auto",
               box_caret(
                 ns("box_tab1_2_a"),
                 color="#c3cc74ff",
                 title="Select the Variables",
                 div(
                   class="virtual-130",
                   virtualPicker(ns('histo_var_x'),NULL,choices=NULL,searchPlaceholderText=NULL,styles="font-size: 11px")
                 )

               ),
               box_caret(
                 ns("box_tab1_2_b"),
                 color="#c3cc74ff",
                 title="Metrics",
                 div(
                   virtualPicker_unique(ns("varhisto_metric"),NULL,choices=c(
                     'Min.' ,'1st Qu.',"Mean",'Median','3rd Qu.','Max.'
                   ), selected=c('Min.' ,"Mean",'Max.'),multiple = T),
                   numericInput(ns("varhisto_ps_round"),"Round:", value=2, step=1)
                 )
               ),
               box_caret(
                 ns("box_tab1_2_c"),
                 color="#c3cc74ff",
                 title="Plot params",
                 div(

                   colourpicker::colourInput(inputId=ns("varhisto_palette"),label = "Background:",showColour ="background",allowTransparent =T, value="black"),
                   colourpicker::colourInput(inputId=ns("varhisto_border_col"),label = "Border",showColour ="background",allowTransparent =T, value="black"),
                   numericInput(ns("cextext"),"Text size:", value= 2, step=1),

                   numericInput(ns("varhisto_w1"),"Var width", value=  0.2, step=0.05),
                   numericInput(ns("varhisto_w2"),"Metric width", value= 0.35, step=0.05),
                   numericInput(ns("varhisto_w3"),"Histo width", value= 0.35, step=0.05)


                 )
               ),
               box_caret(
                 ns("box_tab1_2_d"),
                 color="#c3cc74ff",
                 title="Plot size",
                 div(
                   numericInput(ns("varhisto_ps_width"),"Width", value=  550, step=10),
                   numericInput(ns("varhisto_ps_height"),"Height", value=  400, step=10)
                 )
               )

        ),
        column(8,class="mp0",
               box_caret(
                 ns("box_tab1_2_e"),
                 title="Plot",button_title =actionLink(ns('downp_summ_num'),"Download",icon("download")),
                 div(uiOutput(ns("histovar_main")))
               )
        )


      ),
      tabPanel(
        value="3. Factor-Attribute",
        title = "1.3. Factor-Attribute",
        div(
          column(
            4,class="mp0",
            box_caret(
              ns("box_tab1_3_a"),
              color="#c3cc74ff",
              title="Options",
              div(
                div(

                  numericInput(ns('pfac_width'),'Bar width:',value=0.6, step=0.05, max=1),
                  numericInput(ns('pfac_base_size'),"Base size:",value=12),
                  div(style="display: flex",
                      checkboxInput(ns('pfac_show_levels'),"Show levels:",value=T, width="130px"),
                      div(colourpicker::colourInput(ns('pfac_col_lev'),"","lightsteelblue","background"),style="width: 80px")
                  ),

                  div(style="display: flex",
                      checkboxInput(ns('pfac_show_obs'),"Show obs/levels:",value=T, width="150px"),
                      div(colourpicker::colourInput(ns('pfac_col_obs'),NULL,"lightcyan","background"), style="width: 80px")
                  ),
                  pickerInput_fromtop_live(
                    inputId = ns('pfac_border_palette'),
                    label = 'Border:',
                    choices=NULL),
                  pickerInput_fromtop_live(
                    inputId = ns('pfac_fill_palette'),
                    label = 'Fill:',
                    choices =    NULL),
                  numericInput(ns('pfac_pastel'),"Fill light:",0.4),
                  textInput(ns('pfac_title'),'Title:',value="Observation Totals by Factor and Level"),
                  textInput(ns('pfac_xlab'),"X label:",value="Factors"),
                  textInput(ns('pfac_ylab'),"Y label:",value='Number of Observations'),


                )
              )
            )
          ),
          column(8,class="mp0",
                 box_caret(
                   ns("box_tab1_3_b"),
                   title="Plot",button_title =actionLink(ns('downp_stats_fac'),"Download",icon("download")),
                   div(uiOutput(ns("factorsplot")))
                 )
          ),


          div(
            h5(strong("Factors:")),
            h5(strong("Structure:")),
            verbatimTextOutput(ns('strlabels')))
        )
      )
    ))
  )
}
desctools_tab1$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    ns<-session$ns
    observeEvent(vals$saved_data,{
      choices=names(vals$saved_data)
      selected=vals$cur_summ_x
      selected=get_selected_from_choices(selected,choices)
      updatePickerInput(session,'data_descX',choices=choices, selected=selected)
    })


    output$summary_all<-renderUI({
      get_summary_datalist(getdata_descX())
    })


    observeEvent(input$data_descX,{
      vals$cur_summ_x<-input$data_descX
    })
    getdata_descX<-reactive({
      req(input$data_descX)
      vals$saved_data[[input$data_descX]]
    })

    desctools_timeattr$server("timeattr",vals,getdata_descX)

    time_tab_inserted<-reactiveVal(FALSE)
    time_attr_available<-reactive({
      time<-attr(getdata_descX(),"time")
      !is.null(time) && ncol(time)>0
    })

    observeEvent(time_attr_available(),{
      has_time<-time_attr_available()

      if(isTRUE(has_time) && !isTRUE(time_tab_inserted())){
        insertTab(
          inputId="summ_options",
          target="3. Factor-Attribute",
          position="after",
          tabPanel(
            value="4. Time-Attribute",
            title="1.4. Time-Attribute",
            desctools_timeattr$ui(ns("timeattr"))
          ),
          select=FALSE,
          session=session
        )
        time_tab_inserted(TRUE)
      }

      if(isFALSE(has_time) && isTRUE(time_tab_inserted())){
        if(identical(input$summ_options,"4. Time-Attribute")){
          updateTabsetPanel(session,"summ_options",selected="Datalist")
        }
        removeTab(
          inputId="summ_options",
          target="4. Time-Attribute",
          session=session
        )
        time_tab_inserted(FALSE)
      }
    },ignoreInit=FALSE)

    observeEvent(ignoreInit = T,input$downp_stats_fac,{
      vals$hand_plot<-"Factor plot"
      module_ui_figs("downfigs")

      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,datalist_name=attr(getdata_descX(),"datalist"))
    })

    observeEvent(vals$newcolhabs,{
      choices =     vals$colors_img$val
      choicesOpt = list(content =vals$colors_img$img)


      updatePickerInput(session,"pfac_border_palette",choices=choices,choicesOpt=choicesOpt)
      updatePickerInput(session,"pfac_fill_palette",choices=choices,choicesOpt=choicesOpt)
    })

    box_caret_server('box_tab1_2_a')
    box_caret_server('box_tab1_2_b')
    box_caret_server('box_tab1_2_c')
    box_caret_server('box_tab1_2_d')
    box_caret_server('box_tab1_2_e')
    box_caret_server('box_tab1_3_a')
    box_caret_server('box_tab1_3_b')


    output$render_datalist<-renderUI({
      datalist_overview(getdata_descX(),available_models)

      #datalist_render(getdata_descX())
    })
    output$stats_data<-renderUI({
      data=getdata_descX()
      df<-data.frame(nas=sum(is.na(unlist(data))),
                     nrow=nrow(data),
                     ncol=ncol(data))
      colnames(df)<-c("Missing values",
                      "Number of rows",
                      "Number of columns")
      rownames(df)<-""
      renderTable(df)


    })



    observeEvent(getdata_descX(),{
      data<-getdata_descX()

    })

    observeEvent(input$histo_var_x,{
      vals$cur_histo_var_x<-input$histo_var_x
    })

    observe({

    })

    observeEvent(getdata_descX(),{
      data<-getdata_descX()
      if(is.null(vals$cur_histo_var_x)){
        vals$cur_histo_var_x<-colnames(data)[1:10]


      }
      selected=get_selected_from_choices(vals$cur_histo_var_x,colnames(data))
      # none of the previous variables is in this Datalist: the first ten, as when the tab opens
      if(!length(selected)){
        selected<-colnames(data)[seq_len(min(10,ncol(data)))]
      }


      shinyWidgets::updateVirtualSelect("histo_var_x",choices=colnames(data),selected=selected)
    })





    observeEvent(ignoreInit = T,input$downp_summ_num,{
      vals$hand_plot<-"variable summary"
      module_ui_figs("downfigs")
      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,datalist_name=attr(getdata_descX(),"datalist"))
    })


    factor_level_limit <- 200

    filtered_factors <- reactive({
      factors <- attr(getdata_descX(), "factors")
      req(factors)

      nlevels <- sapply(factors, function(x) length(unique(na.omit(x))))
      keep <- nlevels <= factor_level_limit

      list(
        data = factors[, keep, drop = FALSE],
        excluded = names(nlevels)[!keep],
        nlevels = nlevels
      )
    })

    prepare_ggfactors<-reactive({
      filtered <- filtered_factors()
      if (ncol(filtered$data) == 0) {
        vals$factorsplot <- NULL
      }

      validate(
        need(
          ncol(filtered$data) > 0,
          paste0("Factor plot was not generated: all factor columns have more than ", factor_level_limit, " levels.")
        )
      )

      prepare_factors(filtered$data)
    })

    pfactors<-reactive({
      req(input$pfac_pastel)
      args<-list(
        ggfactors=prepare_ggfactors(),
        width=input$pfac_width,
        base_size=input$pfac_base_size,
        show_levels=input$pfac_show_levels,
        col_lev=input$pfac_col_lev,
        show_obs=input$pfac_show_obs,
        col_obs=input$pfac_col_obs,
        title=input$pfac_title,
        xlab=input$pfac_xlab,
        ylab=input$pfac_ylab,
        border_palette=vals$newcolhabs[[input$pfac_border_palette]],
        fill_palette=vals$newcolhabs[[input$pfac_fill_palette]],
        pastel=input$pfac_pastel
      )
      vals$factorsplot<-do.call(gg_factors,args)
      vals$factorsplot

    })
    output$pfac_levels_warning <- renderUI({
      filtered <- filtered_factors()
      req(length(filtered$excluded) > 0)

      excluded_levels <- filtered$nlevels[filtered$excluded]
      msg <- paste0(
        "Factor plot ignores columns with more than ",
        factor_level_limit,
        " levels. Excluded: ",
        paste(paste0(names(excluded_levels), " (", excluded_levels, ")"), collapse = ", "),
        "."
      )

      div(
        class = "alert alert-warning",
        style = "margin-bottom: 8px;",
        msg
      )
    })

    output$factorsplot<-renderUI({
      div(
        uiOutput(ns("pfac_levels_warning")),
        renderPlot(pfactors())
      )
    })
    output$strlabels<-renderPrint({

      ppsummary("----------------")
      ppsummary(paste("Missing values:",sum(is.na(attr(getdata_descX(),"factors")))))
      ppsummary("----------------")
      str(attr(getdata_descX(),"factors")[rownames(getdata_descX()),,drop=F])
    })








    observeEvent(ignoreInit = T,input$varhisto_border_col,{
      vals$varhisto_border_col<-input$varhisto_border_col
    })
    output$histovar_main<-renderUI({
      plotOutput(ns('histovar_plot'), height=paste0(input$varhisto_ps_height,"px"), width=paste0(input$varhisto_ps_width,"px"))
    })
    output$histovar_plot<-renderPlot({
      req(input$varhisto_palette)
      req(input$varhisto_border_col)
      req(input$varhisto_metric)
      req(input$varhisto_w1)
      req(input$varhisto_w2)
      req(input$varhisto_w3)
      req(input$varhisto_w3)
      req(input$cextext)
      data=getdata_descX()
      req(length(input$histo_var_x)>0)

      col<-input$varhisto_palette
      col_border<-input$varhisto_border_col
      # right after a Datalist change the selection still holds the variables of the previous one
      selected<-input$histo_var_x[input$histo_var_x%in%colnames(data)]
      req(length(selected)>0)
      data<-data[,selected, drop=F]
      str_numerics(data, cextext=input$cextext, col=col, border=col_border, show=input$varhisto_metric,width_varname=input$varhisto_w1, width_metrics=input$varhisto_w2, width_histo=input$varhisto_w3, round=input$varhisto_ps_round)
      vals$varplot<-recordPlot()
    })









    observe({
      shinyjs::toggle('pfac_col_obs', condition=isTRUE(input$pfac_show_obs))
      shinyjs::toggle('pfac_col_lev', condition=isTRUE(input$pfac_show_levels))
    })


    observeEvent(ignoreInit = T,input$downp_hist,{
      vals$hand_plot<-"histogram"
      module_ui_figs("downfigs")
      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,datalist_name=attr(getdata_descX(),"datalist"))
    })







  })
}

## Logic for tab 2 - Boxplots
desctools_tab2<-list()
desctools_tab2$ui<-function(id){
  ns<-NS(id)
  div(div(class="model_setup",
          box_caret(ns("box_setup2"),inline=F,
                    color="#374061ff",
                    title="Setup",
                    div(
                      div(style="display: flex;gap: 10px;height: 50px",class="setup_box",
                          div(class="picker-flex picker-before-x",
                              pickerInput_fromtop(ns("bbox_x_datalist"),span("Datalist:",tiphelp("Datalist for selecting the Factor (X)")),choices = NULL, options=shinyWidgets::pickerOptions(liveSearch =T))
                          ),

                          div(class="picker-flex",
                              pickerInput_fromtop(ns("boxplot_X"),"Factor",choices =NULL, options=shinyWidgets::pickerOptions(liveSearch =T))
                          ),
                          div(class="picker-flex",
                              pickerInput_fromtop(ns("filter_box1"),"Filter:",choices = NULL, options=shinyWidgets::pickerOptions(liveSearch =T))),
                          div(class="picker-flex",
                              pickerInput_fromtop(ns("filter_box2"),
                                                  "Class:",choices=NULL, options=shinyWidgets::pickerOptions(liveSearch =T)))
                      ),
                      div(style="display: flex;gap: 10px;height: 50px",class="setup_box picker-flex",
                          div(class="setup_box picker-flex picker-before-y", pickerInput_fromtop(ns("bbox_y_datalist"),span("Datalist:",tiphelp("Datalist for selecting the numeric variables (Y)")),choices = NULL, options=shinyWidgets::pickerOptions(liveSearch =T))
                          ),

                          div(class="picker-flex",
                              virtualPicker_unique( ns("box_y"),span("Variable",tiphelp("The numeric variables to be split into groups by the Factor")),choices = NULL, multiple=T))




                      )

                    )
          )
  ),




  column(4,class='mp0',
         box_caret(ns('box_2a'),auto_overflow=T,
                   title="Plot options",
                   color="#c3cc74ff",
                   div(style="height:  calc(100vh - 230px)",
                       div(id=ns("side_boxplot"),

                           div(
                             div(

                               transform_module$ui(ns("box_transf"),span("Transf Y", tiphelp6("Apply a transformation to the Y-axis values."))),
                               checkboxInput(ns('box_horiz'),span("Horizontal:", tiphelp6("Display the box plot horizontally.")),value=F),

                               pickerInput_fromtop(ns("box_theme"),span("Theme:", tiphelp6("Select a theme to customize the plot\\'s appearance.")),c('theme_bw','theme_grey','theme_linedraw','theme_light','theme_minimal','theme_classic')),
                               pickerInput_fromtop(ns("box_facetwrap"),span("Facet wrap:", tiphelp6("Choose a variable to create separate panels for subsets of the data.")),c("None")),

                               pickerInput_fromtop_live(ns("box_palette"),
                                                        label = span("Palette:", tiphelp6("Select a color palette for the box plot.")),
                                                        choices=NULL),
                               numericInput(ns('box_alpha'),span("Lighten:", tiphelp6("Adjust the transparency of the box plot colors.")), .3, step=0.05),
                               colourpicker::colourInput(ns("box_linecol"),label =span("Line color:", tiphelp6("Specify the color for the box plot\\'s outline.")),value ="black",showColour="background"),
                               numericInput(ns('box_linewidth'),span("Line width:", tiphelp6("Set the width of the box plot\\'s outline.")), .5,step=.1),

                               numericInput(ns('box_base_size'),span("Base size:", tiphelp6("Define the base font size for the plot text.")), 12,step=1),
                               numericInput(ns('box_cex.main'),span("Title size:", tiphelp6("Adjust the font size for the plot title.")), 1.5,step=.1),
                               numericInput(ns('box_cex.label_panel'),span("Panel Title Size:", tiphelp6("Set the font size for the facet panel titles.")), 1.5,step=.1),
                               selectInput(ns("box_title_font"),span("Title font", tiphelp6("Choose the font style for the plot title.")),c("italic","bold","plain")),

                               numericInput(ns('box_cex.lab'),span("Label size:", tiphelp6("Adjust the font size for the axis labels.")), 1.5,step=.1),
                               numericInput(ns('box_cex.axes'),"Axis size:", 1.5,step=.1),
                               textInput(ns('box_title'),span("Title:", tiphelp6("Enter a title for the box plot.")),NULL),

                               numericInput(ns('box_xlab_rotate'),span("x text angle:", tiphelp6("Set the angle of the X-axis text labels.")), 0,step=5),
                               numericInput(ns('box_ylab_rotate'),span("y text angle:", tiphelp6("Set the angle of the Y-axis text labels.")), 0,step=5),

                               textInput(ns('box_xlab'),span("x label:", tiphelp6("Specify a label for the X-axis.")),NULL),
                               textInput(ns('box_ylab'),span("y label:", tiphelp6("Specify a label for the Y-axis.")),NULL),
                               checkboxInput(ns('box_grid'),span("Grid lines:", tiphelp6("Toggle the display of grid lines on the plot.")),value=T),

                               checkboxInput(ns("box_varwidth"),span("Varwidth:",tiphelp6("Drawn boxes with widths proportional to the square-roots of the number of observations in the groups","right")),F),
                               checkboxInput(ns('box_violin'),span("Violin:", tiphelp6("Display violin plots instead of box plots.")),value=F),

                               numericInput(ns('box_width'),span("Plot width:", tiphelp6("Set the width of the plot in pixels.")),550, step=50),
                               numericInput(ns('box_heigth'),span("Plot height:", tiphelp6("Set the height of the plot in pixels.")),400, step=50),
                               numericInput(ns('box_ncol'),span("N columns", tiphelp6("Specify the number of columns for arranging facets.")),2),
                               numericInput(ns('box_nrow'),span("N rows", tiphelp6("Specify the number of rows for arranging facets.")),NA),)
                           ))
                   )

         )

  ),
  column(8,class="mp0",
         box_caret(
           ns("box_2b"),
           title="Plot",

           button_title = actionLink(
             ns("downp_box"),span("Download",icon("fas fa-download"))),
           div(uiOutput(ns("box_btn")),
               uiOutput(ns("stats_pbox")))
         )
  )

  )
}
desctools_tab2$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    box_caret_server("box_setup2")
    box_caret_server("box_2a")
    box_caret_server("box_2b")
    ns<-session$ns
    bbox_x_datalist<-reactive({
      req(input$bbox_x_datalist)
      vals$saved_data[[input$bbox_x_datalist]]

    })

    observeEvent(bbox_x_datalist(),{
      data<-bbox_x_datalist()
      selected=vals$cur_box_facetwrap
      choices<-c("None",colnames(attr(data,"factors")))
      selected<-get_selected_from_choices(selected,choices)
      updatePickerInput(session,'box_facetwrap',choices=choices,selected=selected)
    })

    observeEvent(input$box_facetwrap,{
      vals$cur_box_facetwrap<-input$box_facetwrap
    })


    getbox<-reactive({
      req(length(vals$saved_data)>0)

      req(input$boxplot_X)
      req(input$box_y)
      req(input$filter_box1)



      result<-try(silent=T,{

        datax<-bbox_x_datalist()
        labels<-factors<-attr(datax,"factors")

        data<-datay<-bbox_y_datalist()[rownames(datax),,drop=F]



        pic<-1:nrow(data)
        req(any(input$boxplot_X%in%colnames(labels)))
        x<-labels[input$boxplot_X]
        req(any(input$box_y%in%colnames(datay)))
        y<-data[input$box_y]


        common_ids<-intersect(rownames(x),rownames(y))
        req(length(common_ids)>0)
        x<-x[common_ids,,drop=F]
        y<-y[common_ids,,drop=F]

        if (input$filter_box1 != "none") {
          filtro<-as.character(input$filter_box1)
          filtro2<-as.character(input$filter_box2)
          pic<-which(as.character(labels[, filtro]) == filtro2)


        }

        res = data.frame(x,y)[pic,,drop=F]


        res[2:ncol(res)]<-transform_module$server('box_transf',data=res[2:ncol(res)])
        colnames(res)[-1]<-colnames(y)
        res[,1]<-res[,1]


        res

      })
      req(!inherits(result,"try-error"))
      if(input$box_facetwrap!="None"){
        result$group<-attr(bbox_x_datalist(),"factors")[rownames(result),input$box_facetwrap]
        attr(result,"group_name")<-input$box_facetwrap
      }

      result

    })
    bbox_y_datalist<-reactive({
      req(input$bbox_y_datalist)
      req(input$bbox_y_datalist%in%names(vals$saved_data))
      res<-vals$saved_data[[input$bbox_y_datalist]]
      req(res)

    })

    observeEvent(ignoreInit = T,input$downp_box,{
      vals$hand_plot<-'boxplot'
      module_ui_figs("downfigs")
      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,datalist_name=attr(bbox_y_datalist(),"datalist"))
    })

    output$stats_pbox<-renderUI({
      req(input$box_width)
      req(input$box_width>10)
      req(input$box_heigth)
      req(input$box_heigth>10)


      div(renderPlot({

        vals$pbox_plot
      },
      width =input$box_width,
      height =input$box_heigth
      ))
    })
    get_samerows_datalist<-function(current,list_data){
      cid<-rownames(current)
      lid<-lapply(list_data,rownames)
      pic<-sapply(lid,function(x) sum(x%in%cid))==length(cid)
      names(list_data[pic])
    }

    observeEvent(bbox_x_datalist(),{
      datax<-attr(bbox_x_datalist(),"factors")
      choices<-get_samerows_datalist(datax,vals$saved_data)

      selected=vals$cur_bbox_y_datalist
      selected=get_selected_from_choices(selected,choices)

      updatePickerInput(session,'bbox_y_datalist',choices=choices,selected=selected)
    })
    observeEvent(input$bbox_y_datalist,{
      vals$cur_bbox_y_datalist<-input$bbox_y_datalist
    })




    observeEvent(bbox_x_datalist(),{
      data<-bbox_x_datalist()
      factors<-attr(data,"factors")
      choices = c("none", colnames(factors))
      selected=vals$cur_filter_box1
      selected=get_selected_from_choices(selected,choices)

      updatePickerInput(session,'filter_box1',choices=choices,selected=selected,options=shinyWidgets::pickerOptions(liveSearch=T))
    })

    observeEvent(input$filter_box1,{
      vals$cur_filter_box1<-input$filter_box1
    })
    observeEvent(bbox_x_datalist(),{
      choices=rev(colnames(attr(bbox_x_datalist(),"factors")))
      selected=vals$cur_boxplot_X
      selected=get_selected_from_choices(selected,choices)


      updatePickerInput(session,'boxplot_X',choices=choices,selected=selected,options=shinyWidgets::pickerOptions(liveSearch=T))
    })

    observeEvent(input$boxplot_X,{
      vals$cur_boxplot_X<-input$boxplot_X
    })
    observeEvent(bbox_y_datalist(),{
      data<-bbox_y_datalist()
      choices = colnames(data)
      selected=vals$cur_box_y
      selected=get_selected_from_choices(selected,choices)
      if(is.null(selected)){
        selected=choices[1]
      }
      shinyWidgets::updateVirtualSelect('box_y',choices=choices,selected= selected)
    })

    observeEvent(input$box_y,{
      vals$cur_box_y<-input$box_y
    })

    observeEvent(input$filter_box1,{
      req(input$filter_box1 != "none")
      data<-bbox_x_datalist()
      factors<-attr(data,"factors")
      labels<-factors[rownames(data), input$filter_box1]
      choices = c(levels(droplevels(as.factor(labels))))
      selected=vals$cur_filter_box2
      selected=get_selected_from_choices(selected,choices)


      updatePickerInput(session,'filter_box2',choices=choices,selected = selected)
    })

    observeEvent(input$filter_box2,{
      vals$cur_filter_box2<-input$filter_box2
    })
    observeEvent(vals$saved_data,{
      choices=names(vals$saved_data)
      selected=vals$cur_bbox_x_datalist
      selected=get_selected_from_choices(selected,choices)
      updatePickerInput(session,'bbox_x_datalist',choices=choices,selected=selected)
    })

    observeEvent(input$bbox_x_datalist,{
      vals$cur_bbox_x_datalist<-input$bbox_x_datalist
    })

    observeEvent(vals$newcolhabs,{
      selected<-get_selected_from_choices(vals$cur_boxplot_args$cur_box_palette,vals$colors_img$val)

      updatePickerInput(session,'box_palette', choices = vals$colors_img$val,
                        choicesOpt = list(content = vals$colors_img$img),selected=selected)
    })
    observeEvent(list(input$boxplot_X,input$box_y),{
      req(input$boxplot_X)
      req(input$box_y)
      value=ifelse(length(input$box_y)>1,"",paste(input$box_y,"~",input$boxplot_X))
      updateTextInput(session,'box_title',value=value)
    })
    observeEvent(list(input$boxplot_X,input$box_y),{
      req(input$boxplot_X)
      req(input$box_y)
      value=ifelse(length(input$box_y)>1,"",input$boxplot_X)
      updateTextInput(session,'box_xlab',value=value)
    })
    observeEvent(input$box_y,{

      req(input$box_y)
      value=ifelse(length(input$box_y)>1,"Value",input$box_y)
      updateTextInput(session,'box_ylab',value=value)
    })
    observeEvent(input$box_reset,{
      shinyjs::reset("side_boxplot")
    })
    observeEvent(input$run_boxplot,{
      # empty boxes of the plot options (alpha, base size, label angles...)
      num<-list(Lighten=input$box_alpha,"Base size"=input$box_base_size,"x text angle"=input$box_xlab_rotate,"y text angle"=input$box_ylab_rotate)
      empty<-names(num)[vapply(num,function(x) length(x)>0&&!isTRUE(is.finite(as.numeric(x[1]))),logical(1))]
      if(length(empty)){
        showNotification(paste("Fill in:",paste(empty,collapse=", ")),type="warning")
        return()
      }
      args<-args_boxplot()
      p<-tryCatch(do.call(ggbox,args),error=function(e){
        if(inherits(e,"shiny.silent.error")) stop(e)
        showNotification(paste("The boxplot could not be created:",conditionMessage(e)),type="error",duration=8)
        NULL
      })
      req(p)
      vals$pbox_plot<-p
      runval$box<-"btn_nice"
    })

    output$box_btn<-renderUI({
      div(class=runval$box,actionButton(ns("run_boxplot"),"RUN",icon=icon("fas fa-sync")))
    })
    args_boxplot<-reactive({
      if(length(input$box_cex.label_panel)>0){
        cex.label_panel=input$box_cex.label_panel*input$box_base_size
      } else{
        cex.label_panel=1
      }
      res=getbox()
      req(length(res)>0)
      base_size=input$box_base_size
      args<-list(
        res=res,
        violin=input$box_violin,
        horiz=input$box_horiz,
        base_size=base_size,
        cex.axes=input$box_cex.axes*base_size,
        cex.lab=input$box_cex.lab*base_size,
        cex.main=input$box_cex.main*base_size,
        pal=input$box_palette,
        box_alpha=input$box_alpha,
        main=input$box_title,
        xlab=input$box_xlab,
        ylab=input$box_ylab,
        box_linecol=input$box_linecol,
        varwidth=input$box_varwidth,
        cex.label_panel=cex.label_panel,
        linewidth=input$box_linewidth,
        theme=input$box_theme,
        grid=input$box_grid,
        xlab_rotate=input$box_xlab_rotate,
        ylab_rotate=input$box_ylab_rotate,
        newcolhabs=vals$newcolhabs,
        nrow=input$box_nrow,
        ncol=input$box_ncol,
        box_title_font=input$box_title_font,
        width=input$box_width
      )
      #saveRDS(args,"args_box.rds")
      args
    })
    observeEvent(args_boxplot(),{
      req(!is.null(vals$pbox_plot))
      runval$box<-"save_changes_nice"
    })

    runval<-reactiveValues(
      box="save_changes_nice"
    )
    observe(shinyjs::toggle("filter_box2",condition = input$filter_box1!="none"))




  })
}


## Logic for tab 3 - Ridge Plot
desctools_tab3<-list()
desctools_tab3$ui<-function(id){
  ns<-NS(id)
  div(
    box_caret(ns("box_setup1"),inline=F,show_tittle=F,
              color="#374061ff",
              title="Setup",
              div(
                div(class="setup_box picker-flex picker-before-x",

                    pickerInput_fromtop(ns("data_descX"),span("Datalist:",tiphelp("Datalist with the numeric variables (Y) and the factor (X) of the ridge plot")),choices = NULL, options=shinyWidgets::pickerOptions(liveSearch =T))))),
    column(4,class="mp0",  style="height:  calc(100vh - 200px);overflow: auto",
           box_caret(ns("box_3a"),
                     title="Setup",
                     color="#c3cc74ff",
                     div(

                       div(
                         div(
                           pickerInput_fromtop(inputId=ns("rid_y"),label = "Factor (y axis)",choices =NULL, options=shinyWidgets::pickerOptions(liveSearch =T)),

                           div(tags$label("Variables (x axis)")),
                           div(
                             class="virtual-130",
                             virtualPicker(ns("ridge_variables"),label=NULL,NULL,SelectedText="Variables selected",optionHeight='22px',style="font-size: 12px; ")
                           ),
                           transform_module$ui(ns("rid_transf"),span("Transf Y", tiphelp6("Apply a transformation to the Y-axis values."))),
                         ),



                       )
                     )),
           box_caret(ns("box_3b"),
                     title="Plot Options",
                     color="#c3cc74ff",
                     div(
                       pickerInput_fromtop(inputId=ns("rid_col"),label = "Palette:",NULL, options=shinyWidgets::pickerOptions(liveSearch =T)),
                       textInput(ns('rid_tittle'),"Title",""),
                       numericInput(ns('rid_base_size'),"Base size",11),
                       numericInput(ns('rid_ncol'),"N columns",3),
                       numericInput(ns('rid_width'),"Plot width",700),
                       numericInput(ns('rid_heigth'),"Plot height",300),




                     )
           )

    ),
    column(8,box_caret(
      ns('box_3c'),
      title="Ridges plot",

      button_title =
        actionLink(ns("rid_downp"),"Download",icon("download")),
      div(uiOutput(ns('run_ridges_btn')),
          uiOutput(ns('rid_out')))
    ))
  )
}
desctools_tab3$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    box_caret_server("box_3a")
    box_caret_server("box_3b")
    box_caret_server('box_3c')
    ns<-session$ns
    observeEvent(vals$saved_data,{
      choices=names(vals$saved_data)
      selected=vals$cur_x_ridge
      selected=get_selected_from_choices(selected,choices)
      updatePickerInput(session,'data_descX',choices=choices, selected=selected)
    })

    observeEvent(input$data_descX,{
      vals$cur_x_ridge<-input$data_descX
    })
    getdata_descX<-reactive({
      req(input$data_descX)
      vals$saved_data[[input$data_descX]]
    })


    runval<-reactiveValues(
      rid="save_changes_nice"
    )
    output$run_ridges_btn<-renderUI({
      div(class=runval$rid,
          actionButton(ns('run_ridges'), 'RUN', icon=icon("fas fa-sync")),
      )
    })






    output$rid_out<-renderUI({
      req(!is.null(vals$rid_plot))
      width=paste0(input$rid_width,"px")
      height=paste0(input$rid_heigth,"px")
      renderPlot(vals$rid_plot, width=input$rid_width,height=input$rid_heigth)

    })

    observeEvent(getdata_descX(),{
      choices=colnames(getdata_descX())
      selected=choices[1:3]
      if(!is.null(vals$cur_ridge_variables)){
        if(all(vals$cur_ridge_variables%in%choices)){
          selected=vals$cur_ridge_variables
        }
      }
      shinyWidgets::updateVirtualSelect('ridge_variables',choices=choices,selected=selected)
    })

    observeEvent(input$ridge_variables,{
      vals$cur_ridge_variables<-input$ridge_variables

    })
    observeEvent(args_ridges(),{
      req(input$rid_heigth)
      req(input$run_ridges)
      runval$rid<-"save_changes_nice"
    })

    observeEvent(vals$newcolhabs,{
      selected<-get_selected_from_choices(vals$cur_rid_args$cur_rid_col,vals$colors_img$val)

      updatePickerInput(session,'rid_col',choices = vals$colors_img$val,choicesOpt = list(content = vals$colors_img$img),selected=selected)
    })


    args_ridges<-reactive({
      req(input$rid_heigth)
      req(input$rid_y)
      data=getdata_descX()
      factors<-attr(data,"factors")

      req(input$ridge_variables%in%colnames(data))
      result<-try({



        x<-data<-data[,input$ridge_variables, drop=F]
        req(input$rid_y%in%colnames(factors))
        y<-factors[input$rid_y]
        data<-transform_module$server('rid_transf',data=x)
        common_ids<-intersect(rownames(x),rownames(y))
        req(length(common_ids)>0)
        data<-data[common_ids,,drop=F]
        fac<-factors[common_ids,input$rid_y]
        #savereac()
        data$class<-fac

        args<-list(data=data,
                   fac=input$rid_y,
                   palette=input$rid_col,
                   newcolhabs=vals$newcolhabs,
                   ncol=input$rid_ncol,
                   title=input$rid_tittle,
                   base_size=input$rid_base_size)
        #args<-readRDS("args_ridges.rds")
        args

      },silent=TRUE)
      req(!inherits(result,"try-error"))

      result
    })

    observeEvent(getdata_descX(),{
      data<-getdata_descX()
      factors<-attr(data,"factors")
      choices =rev(colnames(factors))
      selected=get_selected_from_choices(vals$cur_rid_y,choices)
      updatePickerInput(session,'rid_y',choices=choices,selected=selected)
    })

    observeEvent(input$rid_y,{
      vals$cur_rid_y<-input$rid_y
    })


    observeEvent(input$run_ridges,{
      args<-args_ridges()

      vals$rid_plot<-do.call(plot_ridges,args)
      runval$rid<-"btn_nice"
    })
    observeEvent(ignoreInit = T,input$rid_downp,{
      vals$hand_plot<-"Ridge plot"
      module_ui_figs("downfigs")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,datalist_name=attr(getdata_descX(),"datalist"))})

  })
}

## Logic for tab 4 - Pair Plots
desctools_tab4<-list()
desctools_tab4$ui<-function(id){
  ns<-NS(id)
  div(
    box_caret(ns("box_setup1"),inline=F,show_tittle=F,
              color="#374061ff",
              title="Setup",
              div(
                div(class="setup_box picker-flex picker-before-x",

                    pickerInput_fromtop(ns("data_descX"),span("Datalist:",tiphelp("Datalist with the numeric variables of the pair plot (its factors can group the observations)")),choices = NULL, options=shinyWidgets::pickerOptions(liveSearch =T))))),
    column(4,class="mp0",
           style="height:  calc(100vh - 200px);overflow: auto",

           box_caret(ns("box_4a"),

                     title=strong("Variables & Panels"),
                     color="#c3cc74ff",
                     div(class="half-drop-inline",
                         div(
                           class="virtual-100",
                           div(span("Variables:",class='text_alert')),

                           virtualPicker(ns("ggpair.variables"),label=NULL,NULL,SelectedText="Variables selected")
                         ),



                         pickerInput_fromtop(ns("ggpair.upper"), "Upper panel",
                                             choices = list(
                                               "Correlation" = "corr",
                                               "Corr + group" = "corr+group",
                                               "none" = "blank"
                                             )),
                         pickerInput_fromtop(ns("ggpair.lower"), "Lower panel",
                                             choices = list(
                                               "Points" = "points",
                                               "Points + group" = "points+group",
                                               "none" = "blank"
                                             )),
                         pickerInput_fromtop(ns("ggpair.diag"), "Diagonal panel",
                                             choices = list(
                                               "Density" = "density",
                                               "Density + group" = "density+group",
                                               "Hist" = "hist",
                                               "Hist+group" = "hist+group",
                                               "none" = "blank"
                                             )),
                         checkboxInput(ns("ggpair.box.include"), "Y boxplot",F),
                         div(
                           style="border-bottom: 1px solid; margin-bottom: 5px; margin-left: 20px",
                           pickerInput_fromtop(ns("ggpair.y.variable"),strong("Grouping Factor:", class='text_alert'),NULL, options=shinyWidgets::pickerOptions(liveSearch =T))
                         ),
                         pickerInput_fromtop(ns("ggpair.method"), "Correlation method:", c("pearson", "kendall", "spearman", "none"))
                     )),
           box_caret(ns("box_4b"),
                     title = "General Options",
                     color="#c3cc74ff",
                     div(

                       pickerInput_fromtop_live(inputId = ns("fm_palette"),
                                                label = '+ Palette',
                                                choices=NULL),
                       numericInput(ns("msp_plot_width"), "Plot width",550),
                       numericInput(ns("msp_plot_height"), "Plot height",400),
                       numericInput(ns("msp_plot_base_size"),"Base size",12),

                       numericInput(ns("ggpair.round"), "Digits:", 3),
                       pickerInput_fromtop(ns("ggpair.switch"), "Switch:", list("default" = NULL, "x" = "x", "y" = "y", "both" = "both")),
                       numericInput(ns("ggpair.varnames.size"), "Variable name size:", 1),
                       numericInput(ns("ggpair.cor.size"), "Corr size:", 2),
                       pickerInput_fromtop(inputId = ns("ggpair.pch"),
                                           label = "Point shape",NULL),
                       numericInput(ns("ggpair.points.size"), "Points size", 1),
                       numericInput(ns("ggpair.legend.text.size"), "legend.text.size:", 1),
                       numericInput(ns("ggpair.legend.title.size"), "legend.title.size:", 1),
                       numericInput(ns("ggpair.alpha.curve"), "Curve transparency:", 0.8)
                     )
           ),

           box_caret(ns("box_4c"),
                     title="Title, Axes and Labels",
                     color="#c3cc74ff",
                     div(
                       textInput(ns("ggpair.title"), "Title:", ""),
                       numericInput(ns("ggpair.plot.title.size"), "Title size:", 1),
                       textInput(ns("ggpair.xlab"), "xlab:", ""),
                       textInput(ns("ggpair.ylab"), "ylab:", ""),
                       numericInput(ns("ggpair.axis.text.size"), "Axis tick size:", 1),
                       numericInput(ns("ggpair.axis.title.size"), "Axis label size:", 1),
                       textInput(ns("ggpair.title_corr"), "Title corr:", "")


                     ))
    ),
    column(8,class="mp0",
           box_caret(ns("box_4d"),
                     button_title = actionLink(
                       ns("fm_downplot4"), span("Download plot", icon("fas fa-download"), icon("fas fa-image")), style = "button_active"
                     ),
                     title="Pair plot",

                     div(class="run_pair_btn save_changes",
                         actionButton(ns("run_pair"),"RUN", icon=icon("fas fa-sync")),
                         shinycssloaders::withSpinner(uiOutput(ns("msp_pairs")),8)
                     )
           ))
  )
}
desctools_tab4$server<-function(id,vals){
  moduleServer(id,function(input,output,session){

    ns<-session$ns
    box_caret_server("box_4a")
    box_caret_server("box_4b")
    box_caret_server("box_4c")
    box_caret_server("box_4d")
    runval<-reactiveValues(pair="save_changes_nice")


    observeEvent(vals$saved_data,{
      choices=names(vals$saved_data)
      selected=vals$cur_pair_x
      selected=get_selected_from_choices(selected,choices)
      updatePickerInput(session,'data_descX',choices=choices, selected=selected)
    })

    observeEvent(input$data_descX,{
      vals$cur_pair_x<-input$data_descX
    })
    getdata_descX<-reactive({
      req(input$data_descX)
      vals$saved_data[[input$data_descX]]
    })



    observeEvent(ignoreInit = T,input$fm_downplot4,{
      vals$hand_plot<-"generic_ggmatrix"
      generic=imesc_plot_or_null(get_ggpair())
      message<-name_c<-"Pairs-plot"
      module_ui_figs("downfigs")
      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,message=message, name_c=name_c,generic=generic,datalist_name=attr(getdata_descX(),"datalist"))
    })
    observeEvent(getdata_descX(),{
      data<-getdata_descX()
      req(length(data)>0)

      factors<-attr(data,"factors")
      choices=colnames(factors)
      updatePickerInput(session,'ggpair.y.variable',choices=choices,options=shinyWidgets::pickerOptions(liveSearch=T))
    })
    observe(shinyjs::toggle("ggpair.y.variable",condition = isTRUE(yclude_y())))

    observeEvent(df_symbol$val,{
      updatePickerInput(session,'ggpair.pch', choices = df_symbol$val,
                        choicesOpt = list(content = df_symbol$img))
    })
    get_ggpair<-eventReactive(input$run_pair,ignoreInit = T,{
      shinyjs::removeClass("run_pair_btn","save_changes")
      args<-get_ggpair_args()
      class(args)=="iggpair"
      p<-do.call(gg_pairplot2,args)


      p
    })


    output$msp_pairs<-renderUI({
      req(get_ggpair())
      #req(input$msp_plot_width)
      #req(input$msp_plot_height)
      res<-div(


        renderPlot(get_ggpair()),
        em(attr(get_ggpair(),"row1"), style="color: gray")
      )
      # vals$show_ggrun<-F
      res
    })
    output$ggpair.title_corr<-renderUI({
      req(input$ggpair.method)
      textInput(ns("ggpair.title_corr"),"title_corr:",paste(input$ggpair.method,"corr"))
    })
    observeEvent(vals$newcolhabs,{
      selected<-get_selected_from_choices(vals$cur_ggpair_args$cur_fm_palette,vals$colors_img$val)

      updatePickerInput(session,'fm_palette', choices =     vals$colors_img$val,choicesOpt = list(content =vals$colors_img$img),selected=selected)
    })
    observe({
      shinyjs::toggle("ggpair.method",condition=input$ggpair.upper!='blank')
    })
    yclude_y<-reactive({
      req(input$ggpair.lower)
      req(input$ggpair.upper)
      req(input$ggpair.diag)
      req(length(input$ggpair.box.include)>0)
      input$ggpair.lower=='points+group'|input$ggpair.upper=='corr+group'|input$ggpair.diag%in%c("density+group","hist+group")| isTRUE( input$ggpair.box.include)
    })
    observeEvent(getdata_descX(),{
      choices=colnames(getdata_descX())
      selected=choices[1:3]
      if(!is.null(vals$cur_ggpair.variables)){
        if(all(vals$cur_ggpair.variables%in%choices)){
          selected=vals$cur_ggpair.variables
        }
      }
      shinyWidgets::updateVirtualSelect('ggpair.variables',choices=choices,selected=selected)


    })
    get_ggpair_args<-reactive({
      args<-try(silent = T,{
        req(getdata_descX())


        req(input$ggpair.variables)
        req(input$fm_palette)
        newdata<-getdata_descX()
        req(length(newdata)>0)
        req(input$ggpair.variables%in%colnames(newdata))
        data<-newdata[,input$ggpair.variables, drop=F]
        pred<-y<-NULL
        df=data
        cols<-vals$newcolhabs[[input$fm_palette]](1)
        my_cols<-cols



        if(yclude_y()){
          req(getdata_descX())
          req(input$ggpair.y.variable)

          factors<-attr(getdata_descX(),"factors")
          req(input$ggpair.y.variable %in% colnames(factors))
          y<-pred<-factors[rownames(data),input$ggpair.y.variable, drop=F]
          #validate(need(nlevels(pred[,1])<=50))
          df=cbind(data,pred)
          cols<-pal_levels(vals$newcolhabs[[input$fm_palette]],pred[,1])
          my_cols<-cols[pred[,1]]
        }
        include.y<-input$ggpair.box.include


        size=input$msp_plot_base_size*.09

        req(input$ggpair.method)

        args<-list(x=data,y=y,
                   cols=cols,
                   method=input$ggpair.method,
                   round=input$ggpair.round,
                   switch=input$ggpair.switch,
                   plot.title.size=input$ggpair.plot.title.size,
                   axis.text.size=input$ggpair.axis.text.size,
                   axis.title.size=input$ggpair.axis.title.size,
                   cor.size=input$ggpair.cor.size,
                   varnames.size=input$ggpair.varnames.size,
                   points.size=input$ggpair.points.size,
                   legend.text.size=input$ggpair.legend.text.size,
                   legend.title.size=input$ggpair.legend.title.size,
                   alpha.curve=input$ggpair.alpha.curve,

                   title=input$ggpair.title,
                   xlab=input$ggpair.xlab,
                   ylab=input$ggpair.ylab,

                   # an empty title would print ": 0.57***" in the panels
                   title_corr=if(isTRUE(nzchar(input$ggpair.title_corr))) input$ggpair.title_corr else "Corr",
                   # star thresholds used by GGally::ggally_cor (signif_stars)
                   subtitle="*** p< 0.001, ** p< 0.01, * p< 0.05 and . p< 0.1",
                   include.y=include.y,
                   pch=as.numeric(input$ggpair.pch),
                   upper=input$ggpair.upper,
                   lower=input$ggpair.lower,
                   diag=input$ggpair.diag


        )
        #  saveRDS(args,"args.rds")

        # req(   !any(sapply(args[-2],length)<1))
        # attach(args)
        #class(args)<-'iggpair'
        shinyjs::addClass("run_pair_btn","save_changes")

        args

      })

      req(!inherits(args,"try-error"))

      args

    })




  })
}

## Logic for tab 5 - Correlation plot
desctools_tab5<-list()
desctools_tab5$ui<-function(id){
  ns<-NS(id)
  div(
    box_caret(ns("box_setup1"),inline=F,show_tittle=F,
              color="#374061ff",
              title="Setup",
              div(
                div(class="setup_box picker-flex picker-before-x",

                    pickerInput_fromtop(ns("data_descX"),span("Datalist:",tiphelp("Datalist with the numeric variables to be correlated")),choices = NULL, options=shinyWidgets::pickerOptions(liveSearch =T))))),
    column(4,class='mp0', style="height:  calc(100vh - 200px);overflow: auto",
           box_caret(
             ns("box_5aa"),
             title="Correlation",
             color="#c3cc74ff",
             div(

               div(style="display: flex",
                   pickerInput_fromtop(ns("cor_method"),choices = c("pearson", "kendall", "spearman"),tiphelp5("Correlation","Select the correlation coefficient to be computed."))


               ),
               div(
                 pickerInput_fromtop(ns('cutoff_hl'),tiphelp5("Filter correlations:","Choose the pair-wise absolute correlation cutoff."),choices = list("All" = "all", "Lower than" = "lower", "Higher than" = "higher")),
                 uiOutput(ns('corr_cutoff'))
               ),

               pickerInput_fromtop(ns("cor_use"),
                                   tiphelp5("Use","Select the method for computing covariances in the presence of missing values."),choices = c( "complete.obs","everything", "all.obs", "na.or.complete", "pairwise.complete.obs")))

           ),
           box_caret(
             ns("box_5a"),
             title="Plot Options",
             color="#c3cc74ff",
             div(
               div(
                 id=ns("heatmap_options"),
                 pickerInput_fromtop(ns("cor_dendogram"),tiphelp5("Dendogram","Choose whether to draw none, row, column, or both dendrograms."),choices = c("both","row","column","none")),
                 pickerInput_fromtop(ns("cor_scale"),tiphelp5("Scale","Indicate if the values should be centered and scaled in the row direction, column direction, or none."),
                                     choices = c("none","row", "column")),
                 pickerInput_fromtop(ns("cor_Rowv"),
                                     tiphelp5("Rowv","If TRUE, the dendrogram is computed and reordered based on row means."),choices = c('TRUE','FALSE')),
                 pickerInput_fromtop(ns("cor_Colv"),tiphelp5("Colv","<code>Rowv</code>: the columns are treated like the rows. <code>TRUE</code>: a column dendrogram is computed and the columns are reordered by their means."),choices = c('Rowv',T,F)),
                 pickerInput_fromtop(ns("cor_revC"),tiphelp5("revC","Indicate if the column order should be reversed for plotting."),choices = c('TRUE','FALSE')),
                 pickerInput_fromtop(ns("cor_na.rm"),tiphelp5("na.rm","Indicate if NAs should be removed."),choices = c('TRUE','FALSE')),
                 pickerInput_fromtop(ns("cor_labRow"),tiphelp5("labRow","Choose whether to show observation labels."),choices = c('TRUE','FALSE')),
                 pickerInput_fromtop(ns("cor_labCol"),tiphelp5("labCol","Choose whether to show variable labels."),choices = c('TRUE','FALSE')),
                 pickerInput_fromtop(ns("cor_density.info"),tiphelp5("density.info","Indicate whether to superimpose a histogram, a density plot, or no plot on the color-key."),
                                     choices = c("histogram","density","none")),
                 pickerInput_fromtop_live(inputId = ns("cor_palette"),label = "Palette:",choices = NULL),
                 numericInput(ns("cor_mar_row"),"X margin",value = 5, min = 0, step = 1),
                 numericInput(ns("cor_mar_col"),"Y margin",value = 5, min = 0, step = 1),
                 numericInput(ns("cor_sepwidth_a"),tiphelp5("sep row width:","Set the space between rows."),value = 0.05, min = 0.1, max = 1, step = .01),
                 numericInput(ns("cor_sepwidth_b"),tiphelp5("sep col width:","Set the space between columns."),value = 0.05, min = 0.1, max = 1, step = .01),
                 colourpicker::colourInput(ns("cor_sepcolor"),label = tiphelp5("Sep color:","Choose the color between rows and columns."),value = "black", showColour = "background"),
                 colourpicker::colourInput(ns("cor_na.color"),label = tiphelp5("NA color:","Choose the color to use for missing value."),value = "gray", showColour = "background"),
                 pickerInput_fromtop(ns("cor_cellnote"),tiphelp5("Cell note","Choose whether to show correlation values as cell notes."),choices = c('TRUE','FALSE')),
                 colourpicker::colourInput(ns("cor_noteco"),label = tiphelp5("Note color:","Choose the color of the correlation value."),value = "black", showColour = "background"),
                 numericInput(ns("cor_notecex"),tiphelp5("Note size:","Set the size of the correlation value."),value = 1, step = 0.1),
                 div(),
                 div(
                   actionLink(ns('corr_down_results'), span("Download Results", icon("fas fa-table")), style = "button_active")
                 )

               ),
               div(
                 id=ns("corrplot_options"),
                 corrplot_module$ui(ns("module_corrplot"))
               )

             )

           )
    ),
    column(
      8,class='mp0',

      box_caret(
        ns('box_5b'),
        title="Correlation Plot",
        button_title2=
          radioGroupButtons(
            ns("corr_engenier"),NULL,
            c("heatmap","corrplot"),selected='heatmap'
          )
        ,button_title =actionLink(ns('corr_downp'), "Download",icon("download")),

        div(
          tabsetPanel(type="hidden",
                      id=ns('tab_corr'),
                      header=div(style="display: flex",
                                 div(id=ns("run_cor_btn"),class='save_changes',actionButton(ns("run_cor"),"RUN", icon=icon("fas fa-sync"))),
                                 hidden(div(id=ns("run_corrplot_btn"),class='save_changes',actionButton(ns("run_corrplot"),"RUN", icon=icon("fas fa-sync")))),
                                 hidden(div(id=ns("run_ggcorrplot_btn"),class='save_changes',actionButton(ns("run_ggcorrplot"),"RUN", icon=icon("fas fa-sync"))))
                      ),
                      tabPanel(
                        "heatmap",
                        div(
                          uiOutput(ns('corr_warning')),

                          uiOutput(ns("corr_plot"))
                        )

                      ),
                      tabPanel(
                        "corrplot",
                        div(
                          uiOutput(ns('corrplot'))
                        )

                      ),
                      tabPanel(
                        "ggcorrplot",
                        div(
                          uiOutput(ns('ggcorrplot'))
                        )

                      ))
        )


      )

    )



  )
}
desctools_tab5$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    ns<-session$ns



    observeEvent(vals$saved_data,{
      choices=names(vals$saved_data)
      selected=vals$cur_corr_x
      selected=get_selected_from_choices(selected,choices)
      updatePickerInput(session,'data_descX',choices=choices, selected=selected)
    })

    observeEvent(input$data_descX,{
      vals$cur_corr_x<-input$data_descX
    })
    getdata_descX<-reactive({
      req(input$data_descX)
      vals$saved_data[[input$data_descX]]
    })


    box_caret_server("box_5a")
    box_caret_server("box_5b")

    observe({
      shinyjs::toggle('run_cor_btn',condition=input$tab_corr=="heatmap")
      shinyjs::toggle('run_corrplot_btn',condition=input$tab_corr=="corrplot")
      shinyjs::toggle('run_ggcorrplot_btn',condition=input$tab_corr=="ggcorrplot")
    })






    observeEvent(input$corr_engenier,{
      updateTabsetPanel(session,"tab_corr",selected=input$corr_engenier)
    })
    observe({
      shinyjs::toggle('heatmap_options',condition=input$corr_engenier=='heatmap')
      shinyjs::toggle('corrplot_options',condition=input$corr_engenier=='corrplot')


    })


    plot_corrplot_args<-reactive({
      cordata<-get_corrdata()
      corrplot_module$server('module_corrplot',cordata,vals)
    })

    observeEvent(plot_corrplot_args(),{
      shinyjs::addClass('run_corrplot_btn',"save_changes")
    })

    plot_corrplot<-eventReactive(input$run_corrplot,ignoreInit = T,{
      #print("run")
      args<-plot_corrplot_args()
      # print(head(args$corr))
      shinyjs::removeClass('run_corrplot_btn',"save_changes")
      # p-values for the significance options (sig.level, insig, pch): corrplot ignores them without p.mat
      if(!identical(args$insig,"n")){
        pdata<-getdata_descX()[,colnames(args$corr),drop=FALSE]
        if(input$cor_use%in%c("complete.obs","na.or.complete")){
          pdata<-na.omit(pdata)
        }
        args$p.mat<-suppressWarnings(corrplot::cor.mtest(pdata,method=input$cor_method,exact=FALSE)$p)
      }
      title<-args$title
      args$title<-NULL
      mixed<-args$mixed
      args$mixed<-NULL


      if(mixed){

        args$col<-NULL
        args$method<-NULL
        args$diag<-NULL
        args$type<-NULL
        args$cl.pos<-NULL

        do.call(corrplot::corrplot.mixed,args)

      } else{
        do.call(corrplot:::corrplot,args)

      }






    })

    output$corrplot<-renderUI({


      renderPlot({
        plot_corrplot()
        vals$corr_plot<-recordPlot()
      })
    })

    corrplot_module$server_update('module_corrplot',vals)



    get_corrdata<-reactive({
      req(getdata_descX())
      req(input$cor_method)
      req(input$cor_use)
      req(input$cutoff_hl)

      args<-list(data=getdata_descX(),cor_method=input$cor_method,cor_cutoff=input$cor_cutoff,cor_use=input$cor_use,ret=input$cutoff_hl)

      cordata<-do.call(cordata_filter,args)
      cordata


    })

    output$corr_cutoff<-renderUI({
      req(input$cutoff_hl!="all")
      # isolate: the box must not be re-created at each change of its own value
      cutoff<-isolate(vals$cor_cutoff); if(is.null(cutoff)) cutoff<-0.9
      div(
        inline(numericInput(ns("cor_cutoff"),"Cutoff",value = cutoff,min = 0.1,max = 1,step = .1)),



      )
    })

    observeEvent(input$cor_cutoff,{
      vals$cor_cutoff<-input$cor_cutoff
    })

    corplot_val<-reactiveVal()
    output$corr_plot<-renderUI({
      req(corplot_val())
      renderPlot({
        do.call(i_corplot,corplot_val())
        vals$plot_correlation<-recordPlot()
      })
    })
    args_corrplot<-reactive({
      cordata=get_corrdata()
      args<-list(cordata=cordata,
                 newcolhabs=vals$newcolhabs,
                 cor_palette=input$cor_palette,
                 cor_sepwidth_a=input$cor_sepwidth_a,
                 cor_sepwidth_b=input$cor_sepwidth_b,
                 cor_notecex=input$cor_notecex,
                 cor_noteco=input$cor_noteco,
                 cor_na.color=input$cor_na.color,
                 cor_sepcolor=input$cor_sepcolor,
                 cor_dendogram=input$cor_dendogram,
                 cor_scale=input$cor_scale,
                 cor_Rowv=input$cor_Rowv,
                 cor_Colv=input$cor_Colv,
                 cor_revC=input$cor_revC,
                 cor_na.rm=input$cor_na.rm,
                 cor_labRow=input$cor_labRow,
                 cor_labCol=input$cor_labCol,
                 cor_cellnote=input$cor_cellnote,
                 cor_density.info=input$cor_density.info,
                 margins = c(input$cor_mar_row, input$cor_mar_col))
      req(!any(unlist(lapply(args,is.null))))

      args
    })
    observeEvent(vals$newcolhabs,{
      selected<-get_selected_from_choices(vals$cur_corr_args$cur_cor_palette,vals$colors_img$val)


      updatePickerInput(session,'cor_palette', choices = vals$colors_img$val,
                        choicesOpt = list(content = vals$colors_img$img),selected=selected)
    })
    observeEvent(ignoreInit = T,input$corr_down_results,{
      # the correlation matrix on screen (method, NA handling and cutoff filter applied);
      # vals$corr_results ("Corr result") was never filled, so the file came out empty
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      data<-data.frame(get_corrdata(),check.names=FALSE)
      name<-paste0(input$data_descX,"-",input$cor_method,"-correlations")
      mod_downcenter<-callModule(module_server_downcenter, "downcenter",  vals=vals,data=data,name=name)

    })
    observeEvent(ignoreInit = T,input$corr_downp,{
      if(input$corr_engenier=="corrplot"){

        vals$hand_plot<-"generic_replay"
        generic=vals$corr_plot
        message<-"corrplot"
        name_c<-'corrplot'
        datalist_name=attr(getdata_descX(),"datalist")
        module_ui_figs("downfigs")
        mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,message=message, name_c=name_c,generic=generic,datalist_name=datalist_name)
        return()
      } else if(input$corr_engenier=="ggcorrplot"){
        vals$hand_plot<-"generic_gg"
        generic=imesc_plot_or_null(ggplot_corrplot())
        message<-"ggcorrplot"
        name_c<-'ggcorrplot'
        datalist_name=attr(getdata_descX(),"datalist")
        module_ui_figs("downfigs")
        mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,message=message, name_c=name_c,generic=generic,datalist_name=datalist_name)
        return()
      }
      vals$hand_plot<-"Correlation Plot"
      module_ui_figs("downfigs")
      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,datalist_name=attr(getdata_descX(),"datalist"))

    })


    output$corr_warning<-renderUI({

      req(cor_war())
      div(style="padding: 5px; font-size:11px",
          class = "alert_warning",
          icon("triangle-exclamation",style="color: Dark yellow3"),
          strong("Note:"),cor_war()
      )

    })
    cor_war<-reactiveVal()
    observeEvent(input$run_cor,ignoreInit = T,{
      args<-args_corrplot()
      cor_war(attr(get_corrdata(),"war"))


      corplot_val(args)
      shinyjs::removeClass("run_cor_btn",'save_changes')
    })
    observeEvent(args_corrplot(),{
      shinyjs::addClass("run_cor_btn",'save_changes')
    })





  })
}
corrplot_module<-list()
corrplot_module$ui<-function(id){
  ns<-NS(id)

  div(
    checkboxInput(ns('mixed'),span('Mixed',tipright("whether use mixed methods to visualize the correlation matrix")),TRUE),
    pickerInput(ns('lower'),span('lower',tipright("lower visualization method")),choices=c("circle", "square", "ellipse", "number", "shade", "color", "pie"),selected="number"),
    pickerInput(ns('upper'),span('upper',tipright("upper visualization method")),choices=c("circle", "square", "ellipse", "number", "shade", "color", "pie"),selected="circle"),
    pickerInput_fromtop_live(
      inputId = ns('lower.col'),
      label = 'Lower palette:',
      choices="RdBu",
      selected='RdBu'),
    pickerInput_fromtop_live(
      inputId = ns('upper.col'),
      label = 'Upper palette:',
      choices="RdBu",
      selected='RdBu'),

    pickerInput(ns('method'),span('method',tipright("visualization method")),choices=c("circle", "square", "ellipse", "number", "shade", "color", "pie")),
    pickerInput_fromtop_live(
      inputId = ns('col'),
      label = 'Palette:',
      choices="RdBu",
      selected='RdBu'),
    pickerInput(ns('type'),'type',choices=c("full", "lower", "upper")),
    colourpicker::colourInput(ns('bg'),'bg',value="white"),
    textInput(ns("title"),"title",""),
    checkboxInput(ns('diag'),span('diag',tipright("whether display the correlation coefficients on the principal diagonal")),TRUE),
    checkboxInput(ns('outline'),span('outline',tipright("whether plot outline")),FALSE),
    pickerInput(ns('order'),span('order',tipright("<p>The ordering method of the correlation matrix.<li><strong>original</strong>for original order (default).</li><li><strong>AOE</strong>for the angular order of the eigenvectors.</li><li><strong>FPC</strong>for the first principal component order.</li><li><strong>hclust</strong>for the hierarchical clustering order.</li><li><strong>alphabet</strong>for alphabetical order.</li></p>")),choices=c("original", "AOE", "FPC", "hclust", "alphabet")),
    pickerInput(ns('hclust.method'),span('hclust.method',tipright('the agglomeration method to be used when order is hclust')),choices=c("complete", "ward", "ward.D", "ward.D2", "single", "average","mcquitty", "median", "centroid")),
    numericInput(ns('addrect'),span('addrect',tipright(" the number of rectangles draws on the graph according to the hierarchical cluster, only valid when order is hclust.")),NA),
    colourpicker::colourInput(ns('rect.col'),span('rect.col',tipright('
Color for rectangle border(s), only valid when addrect is equal or greater than 1')),value="black"),
    numericInput(ns('rect.lwd'),span('rect.lwd',tipright(' line width for borders for rectangle border(s), only valid when addrect is equal or greater than 1')),2),

    pickerInput(ns('tl.pos'),span('tl.pos',tipright('position of text labels')),
                choices=c("default",
                          'left'='l',
                          'topleft'='lt',

                          "diagonal"='d' ,
                          "None"='n'
                )),

    numericInput(ns('tl.cex'),span('tl.cex',tipright("size of text label (variable names)")),1),
    colourpicker::colourInput(ns('tl.col'),span('tl.col',tipright("The color of text label")),value="red"),
    numericInput(ns('tl.offset'),span('tl.offset',tipright("text label offset")),0.4),
    numericInput(ns('tl.srt'),span('tl.srt',tipright('text label rotation in degrees')),90),
    pickerInput(ns('cl.pos'),span('cl.pos',tipright("position of color-legend")),choices=c("default","right"="r", "bottom"="b", "None"="n")),
    numericInput(ns('cl.length'),span('cl.length',tipright("the number of number-text in color-legend")),NA),
    numericInput(ns('cl.cex'),span('cl.cex',tipright("text size of number-label in color-legend")),0.8),
    numericInput(ns('cl.ratio'),span('cl.ratio',tipright("<p>Numeric, to justify the width of color-legend, 0.1~0.2 is suggested.</p>")),0.15),
    pickerInput(ns('cl.align.text'),
                span('cl.align.text',tipright("alignment for number-label in color-legend")),
                choices=c(
                  "center"="c",
                  "left"="l",
                  "right"="r"
                )),
    numericInput(ns('cl.offset'),span('cl.offset',tipright("offset for number-label in color-legend")),0.5),
    numericInput(ns('number.cex'),span('number.cex',tipright("text size for correlation coefficients")),1),
    numericInput(ns('number.font'),span('number.font',tipright("text font for correlation coefficients")),2),
    numericInput(ns('number.digits'),span('number.digits',tipright("indicating the number of decimal digits to be added into the plot")),NA),
    pickerInput(ns('addshade'),span('addshade',tipright('shade style')),choices=c("negative", "positive", "all")),
    numericInput(ns('shade.lwd'),span('shade.lwd',tipright("line width of shade")),1),
    colourpicker::colourInput(ns('shade.col'),span('shade.col',tipright("color of shade line")),value="white"),
    numericInput(ns('sig.level'),span('sig.level',tipright("
Significant level,")),0.05),
    pickerInput(ns('insig'),span('insig',tipright('Character, specialized insignificant correlation coefficients')),choices=c("pch", "p-value", "blank", "n", "label_sig")),
    pickerInput(inputId = ns("pch"),
                label = span("pch:",tipright("<p>Add symbol on the glyphs of insignificant correlation coefficients (only valid when insig is \\'pch\\')</p>")),
                choices = df_symbol$val,
                choicesOpt = list(content = df_symbol$img),
                # corrplot's default cross (4) is not offered: the "+" cross
                selected=3,
                width = "100px"),
    colourpicker::colourInput(ns('pch.col'),span('pch.col',tipright("<p>The color of pch (only valid when insig is \\'pch\\')</p>")),value="black"),
    numericInput(ns('pch.cex'),span('pch.cex',tipright("<p>The cex of pch (only valid when insig is \\'pch\\')</p>")),3),
    #pickerInput(ns('plotCI'),span('plotCI',tipright("<p>method of ploting confidence interval. If \\'n\\', don\\'t plot confidence interval. If \\'rect\\', plot rectangles whose upper side means upper bound and lower side means lower bound, respectively. If \\'circle\\', first plot a circle with the bigger absolute bound, and then plot the smaller. Warning: if the two bounds are the same sign, the smaller circle will be wiped away, thus forming a ring. Method \\'square\\' is similar to \\'circle\\'.</p>")),choices=c("n", "square", "circle", "rect")),
    textInput(ns('na.label'),span('na.label',tipright("<p>Label to be used for rendering NA cells. Default is \\'?\\'. If \\'square\\', then the cell is rendered as a square with the na.label.col color</p>")),"?"),
    colourpicker::colourInput(ns('na.label.col'),span('na.label.col',tipright("Color used for rendering NA cells.")),value="black"),
    numericInput(ns('win.asp'),span('win.asp',tipright("Aspect ration for the whole plot.")),1)
  )


}
corrplot_module$server<-function(id,corr,vals){
  moduleServer(id,function(input,output,session){

    get_args<-reactive({
      req(input$col%in%names(vals$newcolhabs))

      args=list(
        mixed=input$mixed,
        corr=corr,
        col=vals$newcolhabs[[input$col]](256),
        method=input$method,
        type=input$type,
        title=input$title,
        diag=input$diag,
        outline=input$outline,
        order=input$order,
        hclust.method=input$hclust.method,
        addrect=if(is.na(input$addrect)){NULL} else{input$addrect},
        bg=input$bg,

        rect.col=input$rect.col,
        rect.lwd=input$rect.lwd,
        tl.pos=if(input$tl.pos=="default"){NULL} else{input$tl.pos},
        tl.cex=input$tl.cex,
        tl.col=input$tl.col,
        tl.offset=input$tl.offset,
        tl.srt=input$tl.srt,
        cl.pos=if(input$cl.pos=="default"){NULL} else{input$cl.pos},
        cl.length=if(is.na(input$cl.length)){NULL} else{input$cl.length},
        cl.cex=input$cl.cex,
        cl.ratio=input$cl.ratio,
        cl.align.text=input$cl.align.text,
        cl.offset=input$cl.offset,
        number.cex=input$number.cex,
        number.font=input$number.font,
        number.digits=if(is.na(input$number.digits)){NULL} else{input$number.digits},

        addshade=input$addshade,
        shade.lwd=input$shade.lwd,
        shade.col=input$shade.col,
        sig.level=input$sig.level,
        insig=input$insig,
        pch=as.numeric(input$pch),
        pch.col=input$pch.col,
        pch.cex=input$pch.cex,
        plotCI=input$plotCI,
        na.label=input$na.label,
        na.label.col=input$na.label.col,
        win.asp=input$win.asp

      )
      if(input$mixed){
        args$lower<-input$lower
        args$upper<-input$upper
        args$lower.col<-vals$newcolhabs[[input$lower.col]](256)
        args$upper.col<-vals$newcolhabs[[input$upper.col]](256)
      }


      args
    })
    return(get_args())








  })
}
corrplot_module$server_update<-function(id,vals){
  moduleServer(id,function(input,output,session){




    observeEvent(vals$newcolhabs,{
      choices =     vals$colors_img$val
      choicesOpt = list(content =vals$colors_img$img)

      selected<-get_selected_from_choices(vals$cur_corrplot_args$cur_col,vals$colors_img$val)
      updatePickerInput(session,"col",choices=choices,choicesOpt=choicesOpt,selected=selected)
      selected<-get_selected_from_choices(vals$cur_corrplot_args$cur_lower.col,vals$colors_img$val)
      updatePickerInput(session,"lower.col",choices=choices,choicesOpt=choicesOpt,selected='RdBu')
      selected<-get_selected_from_choices(vals$cur_corrplot_args$cur_upper.col,vals$colors_img$val)
      updatePickerInput(session,"upper.col",choices=choices,choicesOpt=choicesOpt,selected='RdBu')
    })








    observe({




      shinyjs::toggle('col',condition=isFALSE(input$mixed))
      shinyjs::toggle('method',condition=isFALSE(input$mixed))
      shinyjs::toggle('type',condition=isFALSE(input$mixed))
      shinyjs::toggle('diag',condition=isFALSE(input$mixed))
      shinyjs::toggle('cl.pos',condition=isFALSE(input$mixed))
      shinyjs::toggle('lower.col',condition=isTRUE(input$mixed))
      shinyjs::toggle('upper.col',condition=isTRUE(input$mixed))
      shinyjs::toggle('upper',condition=isTRUE(input$mixed))
      shinyjs::toggle('lower',condition=isTRUE(input$mixed))
      shinyjs::toggle('addrect',condition=input$order=="hclust")
      shinyjs::toggle('rect.lwd',condition=!is.na(input$addrect))
      shinyjs::toggle('rect.col',condition=!is.na(input$addrect))
    })

    return(NULL)

  })
}

## Logic for tab 6 - MDS
desctools_tab6<-list()
desctools_tab6$ui<-function(id){
  ns<-NS(id)
  div(
    column(12,class="mp0",
           box_caret(ns("box_setup1"),inline=F,show_tittle=F,
                     color="#374061ff",
                     title="Setup",
                     div(
                       div(class="setup_box picker-flex picker-before-x",

                           pickerInput_fromtop(ns("data_descX"),span("Datalist:",tiphelp("Datalist with the numeric variables used to compute the dissimilarities of the MDS")),choices = NULL, options=shinyWidgets::pickerOptions(liveSearch =T)))))),
    column(12,class="mp0",



           column(4,class="mp0",
                  box_caret(ns("box_6a"),title="Distance",
                            color="#c3cc74ff",
                            div(style="display: flex",
                                pickerInput_fromtop(ns("mds_distance"),# id: mds_distance
                                                    span("Distance:", tiphelp6("Dissimilarity between observations: bray (Bray-Curtis, for abundances), euclidean (for standardised environmental variables) or jaccard (quantitative Jaccard; the classic Jaccard for presence/absence data).")),choices = c('bray', "euclidean", 'jaccard')),
                                uiOutput(ns("mds_button"))
                            )),

                  div(id=ns("options_plot"),
                      box_caret(
                        ns("box_6b"),title="Plot options",
                        color="#c3cc74ff",
                        div(


                          numericInput(ns('mds_base_size') ,"Base size:",value=12),
                          pickerInput_fromtop(ns('mds_theme') ,"Theme:",choices=c('theme_bw','theme_grey','theme_linedraw','theme_light','theme_minimal','theme_classic'),selected='theme_bw'),
                          textInput(ns('mds_title') ,"Title:",value="Multidimensional scaling"),
                          numericInput(ns("mds_expandX"),"Expand X Axis",value=0.1,step=0.05),
                          numericInput(ns("mds_expandY"),"Expand Y Axis",value=0.1,step=0.05),
                          checkboxInput(ns('mds_show_intercept') ,"Intercepts",value=T),
                          checkboxInput(ns('mds_stress') ,"Display Stress",value=T)             )),
                      box_caret(
                        ns("box_6c"),title="Points",
                        color="#c3cc74ff",
                        div(checkboxInput(ns('mds_points') ,tiphelp5(strong("Scores - Points"),"Display mds scores as points"),value=T),
                            div(
                              id=ns('mds_points_out'),
                              pickerInput_fromtop_live(
                                inputId = ns('mds_points_palette'),
                                label = tiphelp5("Palette","Choose a gradient to represent colors based on the selected factor"),
                                choices =     NULL
                              ),
                              pickerInput_fromtop(ns('mds_points_factor')  ,"Factor:",choices=NULL,selected= NULL,options=shinyWidgets::pickerOptions(liveSearch=T)),
                              pickerInput_fromtop(inputId = ns("mds_points_shape"),
                                                  label = "Shape:",
                                                  choices = df_symbol$val,
                                                  choicesOpt = list(content = df_symbol$img),
                                                  selected=16,
                                                  width = "100px")
                            ),
                            checkboxInput(ns('mds_scale_shape') ,tiphelp5("Scale Shape", "Use different shapes to represent points based on the selected factor"),value=F),
                            numericInput (ns('mds_points_size') ,"Size:",value=2)
                        )

                      ),
                      box_caret(
                        ns("box_6d"),title="Text",
                        color="#c3cc74ff",
                        div(checkboxInput(ns('mds_text') ,strong("Scores - Text"),F),
                            uiOutput(ns("mds_text_out")),
                        )
                      ),
                      box_caret(
                        ns("box_6h"),title="Fitted vectors (envfit)",
                        color="#c3cc74ff",
                        div(checkboxInput(ns('mds_envfit'),tiphelp5(strong("Show vectors"),"Fit the numeric variables of another Datalist (e.g. environment) onto the MDS configuration (vegan::envfit) and draw them as arrows. Each arrow points to where the variable increases; its length is proportional to the correlation with the configuration (r). Significance is tested by permutation."),value=F),
                            div(id=ns("mds_envfit_out"),
                                pickerInput_fromtop(ns("mds_envfit_data"),tiphelp5("Datalist","Datalist with the variables to fit, matched to the MDS observations by ID."),choices=NULL,options=shinyWidgets::pickerOptions(liveSearch=T)),
                                pickerInput_fromtop(ns("mds_envfit_vars"),"Variables:",choices=NULL,multiple=TRUE,options=shinyWidgets::pickerOptions(actionsBox=TRUE,liveSearch=TRUE,selectedTextFormat="count > 3")),
                                numericInput(ns("mds_envfit_perm"),tiphelp5("Permutations","Number of permutations of the significance test."),value=999,min=99,step=100),
                                numericInput(ns("mds_envfit_p"),tiphelp5("Max p","Only the variables with a permutation p-value up to this value are drawn (1 draws all)."),value=0.05,min=0,max=1,step=0.01),
                                colourpicker::colourInput(ns("mds_envfit_color"),"Colour:",value="blue",showColour="background"),
                                numericInput(ns("mds_envfit_size"),"Text size:",value=4,min=1,step=0.5))
                        )
                      )


                  ),
                  div(
                    id=ns('options_summary'),

                    box_caret(
                      ns("box_6f"),title="Options",
                      color="#c3cc74ff",
                      div(
                        pickerInput_fromtop(ns("show_mds_results"),"Show Scores:", list("Sites"="sites","Species"="species","Fitted vectors (envfit)"="envfit"))
                      )
                    )
                  )
           ),

           column(8,class="mp0",
                  box_caret(
                    ns("box_6e"),title=span("Results",actionLink(ns("mds_help"),icon("fas fa-question-circle"))),

                    button_title = div(
                      actionLink(
                        ns('mds_downp'),span("Download",icon("fas fa-download"))),
                      actionLink(
                        ns('down_mds_results'),span("Download",icon("fas fa-table")))
                    ),
                    button_title2=radioGroupButtons(ns("mds_results"),NULL,c("Plot"="plot","Summary"="summary")),
                    tabsetPanel(
                      id=ns("mds_view"),
                      type="hidden",
                      tabPanel("plot",
                               uiOutput(ns("plot_mds")),
                      ),
                      tabPanel(
                        "summary",
                        uiOutput(ns("summary_mds"))
                      )
                    )
                  )),


    )


  )
}
desctools_tab6$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    box_caret_server("box_6a")
    box_caret_server("box_6b")
    box_caret_server("box_6c")
    box_caret_server("box_6d")
    box_caret_server("box_6e")
    box_caret_server("box_6f")
    box_caret_server("box_6g")
    desc_help<-function(title,...){
      showModal(modalDialog(title=title,easyClose=TRUE,footer=modalButton("Close"),size="l",
                            div(style="line-height: 1.45; font-size: 13px;",...)))
    }
    observeEvent(input$mds_help,{
      desc_help(
        "MDS (non-metric multidimensional scaling)",
        p("MDS draws the observations as points on a plane so that the distances between the points follow, as closely as possible, the ",strong("rank order")," of the dissimilarities between the observations (vegan::metaMDS). Similar observations end up close together. Because any dissimilarity can be used, it suits species data, where Bray-Curtis is usually better than the Euclidean distance of a PCA."),
        h4("Reading the plot"),
        tags$ul(
          tags$li("Only the relative positions matter: the axes have no units, no variance explained, and their orientation is arbitrary."),
          tags$li(strong("Stress: "),"how badly the plot distances match the dissimilarities. Rules of thumb: < 0.05 excellent, < 0.1 good, < 0.2 usable, > 0.2 interpret with caution."),
          tags$li(strong("Species scores: "),"weighted averages of the observations, so a species lies near the observations where it is abundant.")
        ),
        h4("Options"),
        tags$ul(
          tags$li(strong("Distance: "),"bray (abundances), jaccard (the quantitative Jaccard of vegan; the classic Jaccard when the data are presence/absence) or euclidean (standardised continuous variables)."),
          tags$li("metaMDS tries several random starting configurations and keeps the best. With large abundance values it may also transform the data (square root and Wisconsin standardisation) before computing the dissimilarities."),
          tags$li(strong("Fitted vectors (envfit): "),"fits the numeric variables of another Datalist (e.g. environment) onto the finished MDS (vegan::envfit). Each variable is drawn as an arrow pointing to where it increases, with a length proportional to its correlation with the configuration (r); its significance is tested by permutation, and only variables up to Max p are drawn. Unlike an RDA or CCA, the variables do not shape the ordination: they are only used to interpret it afterwards. The table (r2, p) is in Summary > Fitted vectors (envfit).")
        )
      )
    })
    ns<-session$ns
    observe({
      shinyjs::toggle('mds_downp',condition=input$mds_results=="plot")
      shinyjs::toggle('down_mds_results',condition=input$mds_results=="summary")
      shinyjs::toggle('options_plot',condition=input$mds_results=="plot")
      shinyjs::toggle('options_summary',condition=input$mds_results=="summary")
    })

    observeEvent(input$mds_results,{
      updateTabsetPanel(session,"mds_view",selected=input$mds_results)
    })
    observeEvent(vals$saved_data,{
      choices=names(vals$saved_data)
      selected=vals$cur_mds_x
      selected=get_selected_from_choices(selected,choices)
      updatePickerInput(session,'data_descX',choices=choices, selected=selected)
    })

    observeEvent(input$data_descX,{
      vals$cur_mds_x<-input$data_descX
    })
    getdata_descX<-reactive({
      req(input$data_descX)
      vals$saved_data[[input$data_descX]]
    })
    runval<-reactiveValues(mds="save_changes_nice")

    output$mds_button<-renderUI({

      div(class=vals$mds_btn_class,
          actionButton(ns("run_mds"),"RUN")
      )
    })

    output$summary_mds<-renderUI({
      req(!is.null(vals$mds))
      if(identical(input$show_mds_results,"envfit")){
        ef<-mds_envfit()
        validate(need(!is.null(ef),"Check Show vectors in Fitted vectors (envfit) and choose a Datalist and variables."))
        validate(need(!inherits(ef,"error"),if(inherits(ef,"error")) conditionMessage(ef) else ""))
        res<-envfit_table(ef)
      } else {
        res<-data.frame(vegan::scores(vals$mds,input$show_mds_results))
      }
      vals$mmds_summaryvals$mds_results<-res
      div(class="half-drop-inline",
          fixed_dt(vals$mmds_summaryvals$mds_results)
      )
    })
    # envfit: numeric variables of another Datalist fitted onto the MDS configuration
    box_caret_server("box_6h")
    observe({
      shinyjs::toggle("mds_envfit_out",condition=isTRUE(input$mds_envfit))
    })
    observeEvent(vals$saved_data,{
      choices<-names(vals$saved_data)
      sel<-get_selected_from_choices(isolate(input$mds_envfit_data),choices)
      if(is.null(sel)||!length(sel)) sel<-choices[min(2,length(choices))]
      updatePickerInput(session,"mds_envfit_data",choices=choices,selected=sel)
    })
    observeEvent(input$mds_envfit_data,{
      d<-vals$saved_data[[input$mds_envfit_data]]
      req(d)
      ch<-colnames(d)[vapply(d,is.numeric,logical(1))]
      updatePickerInput(session,"mds_envfit_vars",choices=ch,selected=ch)
    })
    mds_envfit<-reactive({
      if(!isTRUE(input$mds_envfit)||is.null(vals$mds)) return(NULL)
      req(input$mds_envfit_data%in%names(vals$saved_data))
      vars<-input$mds_envfit_vars
      if(!length(vars)) return(NULL)
      tryCatch({
        ids<-rownames(getdata_descX())
        env<-vals$saved_data[[input$mds_envfit_data]]
        miss<-setdiff(ids,rownames(env))
        if(length(miss)) stop(paste0(length(miss)," MDS observation(s) are missing in ",input$mds_envfit_data,", e.g. ",miss[1],". The Datalists must share the observation IDs."))
        env<-env[ids,intersect(vars,colnames(env)),drop=FALSE]
        if(anyNA(env)) stop(paste("The variables of",input$mds_envfit_data,"have missing values."))
        vegan::envfit(vals$mds,env,permutations=max(99,input$mds_envfit_perm%||%999))
      },error=function(e) e)
    })
    envfit_table<-function(ef){
      v<-ef$vectors
      data.frame(round(v$arrows,4),r2=round(v$r,4),p=v$pvals,check.names=FALSE)
    }
    # arrows of the significant variables, scaled to the spread of the observation scores
    envfit_layers<-function(ef){
      if(is.null(ef)||inherits(ef,"error")) return(NULL)
      v<-ef$vectors
      keep<-v$pvals<=(input$mds_envfit_p%||%0.05)
      if(!any(keep)) return(NULL)
      xy<-v$arrows[keep,1:2,drop=FALSE]*sqrt(v$r[keep])
      sites<-vegan::scores(vals$mds,display="sites")[,1:2,drop=FALSE]
      mult<-0.8*min(max(abs(sites[,1]))/max(abs(xy[,1])),max(abs(sites[,2]))/max(abs(xy[,2])),na.rm=TRUE)
      if(!is.finite(mult)) mult<-1
      df<-data.frame(x=xy[,1]*mult,y=xy[,2]*mult,label=rownames(xy))
      col<-input$mds_envfit_color%||%"blue"
      list(
        ggplot2::geom_segment(data=df,ggplot2::aes(x=0,y=0,xend=x,yend=y),inherit.aes=FALSE,color=col,
                              arrow=grid::arrow(length=grid::unit(0.2,"cm"))),
        ggplot2::geom_text(data=df,ggplot2::aes(x=x*1.08,y=y*1.08,label=label),inherit.aes=FALSE,color=col,size=input$mds_envfit_size%||%4)
      )
    }
    output$mds_envfit_note<-renderUI({
      ef<-mds_envfit()
      if(is.null(ef)) return(NULL)
      if(inherits(ef,"error")) return(div(style="font-size: 12px; color: #a94442; padding: 2px 5px",icon("triangle-exclamation")," envfit: ",conditionMessage(ef)))
      v<-ef$vectors
      pmax<-input$mds_envfit_p%||%0.05
      n<-sum(v$pvals<=pmax)
      div(style="font-size: 11px; color: #555555; padding: 2px 5px",icon("circle-info")," ",
          paste0(n," of ",length(v$r)," variables drawn (permutation p ≤ ",pmax,"). Arrow length is proportional to the correlation with the configuration (r). The vectors are fitted after the MDS and do not change it. The table is in Summary > Fitted vectors (envfit)."))
    })
    observe({
      shinyjs::toggle("mds_points_out",condition = isTRUE(input$mds_points))
    })

    observe({
      choices =vals$colors_img$val
      choicesOpt = list(content =vals$colors_img$img)
      updatePickerInput(session,'mds_points_palette', choices=choices,choicesOpt=choicesOpt)
    })

    observeEvent(input$mds_points_factor,{
      vals$cur_mds_points_factor<-input$mds_points_factor
    })

    observeEvent(attr(getdata_descX(),"factors"),{
      choices=colnames(attr(getdata_descX(),"factors"))
      selected=get_selected_from_choices(vals$cur_mds_points_factor,choices)
      updatePickerInput(session,'mds_points_factor', choices=choices,selected=selected)
    })

    output$mds_text_out<-renderUI({
      req(isTRUE(input$mds_text))
      choices=colnames(attr(getdata_descX(),"factors"))
      div(
        color_input(ns('mds_text_palette') ,"Palette:",selected="gray",vals),
        pickerInput_fromtop(ns('mds_text_factor') ,"Factor:",choices=choices,selected=NULL,options=shinyWidgets::pickerOptions(liveSearch=T)),

        numericInput(ns('mds_text_size') ,"Size:",value=4),
      )
    })
    mds_points_factor<-reactive({
      req(length(input$mds_points)>0)
      if(isTRUE(input$mds_points)){
        req(input$mds_points_factor)
        data<-getdata_descX()
        factors<-attr(data,"factors")
        factors[rownames(data),input$mds_points_factor, drop=F]
      } else{NULL}

    })
    mds_text_factor<-reactive({
      req(length(input$mds_text)>0)
      if(isTRUE(input$mds_text)){
        req(input$mds_text_factor)
        data<-getdata_descX()
        factors<-attr(data,"factors")
        factors[rownames(data),input$mds_text_factor, drop=F]
      } else{ NULL}

    })
    get_mds_ggplot<-reactive({
      text_palette<-input$mds_text_palette
      points_palette<-input$mds_points_palette
      if(is.null(text_palette)){text_palette<-"black"}
      if(is.null(points_palette)){points_palette<-"black"}
      req(length(input$mds_show_intercept)>0)
      model<-vals$mds
      validate(need(class(model)[1]=="metaMDS","You need to run MDS analysis first"))
      args<-list(
        model=model,
        points_factor=mds_points_factor(),
        points_palette=vals$newcolhabs[[points_palette]],
        points_shape=as.numeric(input$mds_points_shape),
        points_size=input$mds_points_size,
        text_factor=mds_text_factor(),
        text_palette=vals$newcolhabs[[text_palette]],
        text_size=input$mds_text_size,
        base_size=input$mds_base_size,
        theme=input$mds_theme,
        title=input$mds_title,
        show_intercept=input$mds_show_intercept,
        points=input$mds_points,
        text=input$mds_text,
        scale_shape=input$mds_scale_shape,
        mds_stress=input$mds_stress,
        expandX=input$mds_expandX,
        expandY=input$mds_expandY
      )
    })
    output$plot_mds<-renderUI({
      validate(need(!anyNA(getdata_descX()), "This functionality does not support missing values; Please use the transformation tool to the handle missing values."))

      div(uiOutput(ns("mds_envfit_note")),
          renderPlot({
            plot_mds()
          }))
    })

    observeEvent(list(getdata_descX(),input$mds_distance),ignoreInit = T,{
      vals$mds<-NULL
    })

    plot_mds<-reactive({
      if(is.null(vals$mds)){
        return(NULL)
      }
      args<-get_mds_ggplot()
      p<-do.call(ggmds,args)
      ly<-envfit_layers(mds_envfit())
      if(!is.null(ly)&&inherits(p,"ggplot")) p<-p+ly
      p
    })

    observeEvent(ignoreInit = T,input$mds_downp,{
      vals$hand_plot<-"generic_gg"
      generic=imesc_plot_or_null(plot_mds())
      message<-"MDS"
      name_c<-paste0("MDS-",input$mds_distance)
      datalist_name=attr(getdata_descX(),"datalist")
      module_ui_figs("downfigs")
      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,message=message, name_c=name_c,generic=generic,datalist_name=datalist_name)

    })


    observeEvent(input$run_mds,{
      req(input$mds_distance)
      # validate() inside an observer shows nothing: the messages go to notifications
      if(anyNA(getdata_descX())){
        showNotification("MDS does not support missing values: handle them first (Pre-processing > Data imputation or Filter observations).",type="error",duration=8)
        return()
      }
      # metaMDS on 2400 observations (FZA) took more than 20 minutes
      if(nrow(getdata_descX())>1000){
        showNotification(paste0("MDS of ",nrow(getdata_descX())," observations: this can take many minutes."),type="warning",duration=10)
      }
      withProgress(message="Running...",
                   min=NA,max=NA,{
                     mds<-try(vegan::metaMDS(getdata_descX(), distance = input$mds_distance),silent=TRUE)
                   })
      if(!inherits(mds,"try-error")){
        vals$mds<-mds
      } else {
        showNotification(paste("MDS could not be computed:",attr(mds,"condition")$message),type="error",duration=8)
      }
    })

    observeEvent(ignoreInit = T,input$down_mds_results,{
      # the table on screen (scores or envfit); "mds result" had no entry in the download center
      res<-vals$mmds_summaryvals$mds_results
      req(res)
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste0(input$data_descX,"-MDS-",input$show_mds_results)
      mod_downcenter<-callModule(module_server_downcenter, "downcenter",  vals=vals,data=data.frame(res,check.names=FALSE),name=name)

    })

    observe({
      if(is.null(vals$mds)){
        vals$mds_btn_class<-"save_changes_nice"
      } else{ vals$mds_btn_class<-"btn_nice"}
    })


  })
}

## Logic for tab 7 - PCA
desctools_tab7<-list()
desctools_tab7$ui<-function(id){
  ns<-NS(id)
  div(
    column(12,class="mp0",
           box_caret(ns("box_setup1"),inline=F,show_tittle=F,
                     color="#374061ff",
                     title="Setup",
                     div(
                       div(class="setup_box picker-flex picker-before-x",

                           pickerInput_fromtop(ns("data_descX"),span("Datalist:",tiphelp("Datalist with the numeric variables of the PCA")),choices = NULL, options=shinyWidgets::pickerOptions(liveSearch =T)),
                           div(style="display: flex; gap: 15px; padding-left: 15px; align-items: center",
                               checkboxInput(ns("pca_center"),span("Center",tiphelp("Subtract the mean of each variable (prcomp center). Recommended: without it, PC1 mostly reflects the variable means.")),value=TRUE),
                               checkboxInput(ns("pca_scale"),span("Scale",tiphelp("Divide each variable by its standard deviation (prcomp scale., PCA on the correlation matrix). Uncheck only when all variables share the same unit and their variances should count.")),value=TRUE)))))),
    div(
      column(4,class="mp0",style="height:  calc(100vh - 200px);overflow: auto",
             id=ns("options_plot"),
             box_caret(ns("box_7a"),title="General Options",
                       color="#c3cc74ff",
                       div(
                         div(
                           numericInput(ns('pca_base_size') ,"Base size:",value=12),
                           pickerInput_fromtop(ns('pca_theme') ,"Theme:",choices=c('theme_bw','theme_grey','theme_linedraw','theme_light','theme_minimal','theme_classic'),selected='theme_bw'),
                           textInput(ns('pca_title') ,"Title:",value="Principal Component analysis")
                         )

                       )
             ),
             box_caret(ns("box_7axes"),title="Score Axes",
                       color="#c3cc74ff",
                       hide_content = T,
                       div(
                         numericInput(ns("pca_expandX"),"Expand X Axis",value=0.1,step=0.05),
                         numericInput(ns("pca_expandY"),"Expand Y Axis",value=0.1,step=0.05),
                         checkboxInput(ns('pca_show_intercept') ,"Intercepts",value=T),
                         textInput(ns("xlab"), "xlab:", "PC I"),
                         textInput(ns("ylab"), "ylab:", "PC II"),
                         checkboxInput(ns("show_axis_explain"),"Show Explained Variance",T)

                       )
             ),
             box_caret(ns("box_7b"),
                       title=span(style="display: inline-block",
                                  class="checktitle",

                                  checkboxInput(ns("pca_points") ,label =strong("Points"),T,width="150px")
                       ),
                       color="#c3cc74ff",div(
                         id=ns("pca_points_out"),

                         pickerInput_fromtop_live(ns('pca_points_palette') ,tiphelp5("Palette","Choose a gradient to represent colors based on the selected factor"),"turbo"),
                         div(id=ns("pca_points_factor"),points_color_source$ui(ns("pca_pcol"))),
                         pickerInput_fromtop(inputId = ns("pca_points_shape"),
                                             label = "Shape:",
                                             choices = df_symbol$val,
                                             choicesOpt = list(content = df_symbol$img),
                                             selected=16,

                                             width = "100px"),
                         checkboxInput(ns('pca_scale_shape') ,tiphelp5("Scale Shape", "Use different shapes to represent points based on the selected factor"),value=F),
                         numericInput (ns('pca_points_size') ,"Size:",value=2),
                         checkboxInput(ns("show_points_legend"),"Show legend",T)



                       )),
             box_caret(ns("box_7c"),
                       title=span(style="display: inline-block",
                                  class="checktitle",

                                  checkboxInput(ns("pca_text") ,label =strong("Text"),F,width="150px")
                       ),
                       color="#c3cc74ff",div(
                         id=ns('pca_text_out'),
                         pickerInput_fromtop_live(ns('pca_text_palette') ,"Palette:","gray"),
                         pickerInput_fromtop_live(ns('pca_text_factor') ,"Factor:",choices=NULL,selected=NULL),

                         numericInput(ns('pca_text_size') ,"Size:",value=4),

                       )),
             box_caret(ns("box_7d"),
                       title=span(style="display: inline-block",
                                  class="checktitle",

                                  checkboxInput(ns("pca_biplot") ,label =strong("Biplot"),T,width="150px")
                       ),
                       color="#c3cc74ff",div(
                         id=ns('pca_biplot_out'),

                         numericInput(ns('pca_biplot_n') ,tiphelp5("Number of Variables", "Set the number of variables to display"),value=10, min=1),
                         div(colourpicker::colourInput(ns('pca_biplot_color') ,"Text Color",value="blue","background")),
                         div(colourpicker::colourInput(ns('pca_biplot_arrow_color') ,"Arrow Color",value="blue","background")),
                         numericInput(ns('pca_biplot_size') ,"Text Size",value=4),
                         checkboxInput(ns('pca_loading_axis'),"Axes",T),
                         checkboxInput(ns('pca_lo_axis_color'),"Axes color as Arrows",T),
                         textInput(ns('pca_lo_x.text'),"xlab","PC1 loadings"),
                         textInput(ns('pca_lo_y.text'),"ylab","PC2 loadings")




                       ))



      ),
      column(4,class="mp0",
             id=ns("options_summary"),
             box_caret(ns("box7_f"),
                       color="#c3cc74ff",
                       title="Options",
                       div(


                         pickerInput_fromtop(ns("show_pca_results"),"Show result:", c('Importance','Scores',"Standard deviations","Rotation","Centering","Scaling")),style="width: var(--parentHeight);"



                       )
             )),
      column(8,
             class='mp0',
             box_caret(
               ns("box_7e"),
               title=span("Results",actionLink(ns("pca_help"),icon("fas fa-question-circle"))),
               button_title =  div(
                 actionLink(ns('pca_downp'),span("Download Plot",icon("fas fa-download"))),
                 actionLink(ns('down_pca_results'),span("Download",icon("fas fa-table")))
               ),
               button_title2=radioGroupButtons(ns("pca_results"),NULL,c("Plot"="plot","Summary"="summary")),

               div(

                 actionButton(ns("run_pca"),"RUN", icon=icon("fas fa-sync")),
                 uiOutput(ns("pca_warning")),
                 tabsetPanel(
                   id=ns('pca_options'),
                   type="hidden",

                   tabPanel(
                     "plot",
                     uiOutput(ns("plot_pca"))
                   ),
                   tabPanel(
                     "summary",
                     uiOutput(ns('summary_pca'))

                   )
                 )
               )
             ))



    )


  )
}
desctools_tab7$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    ns<-session$ns
    desc_help<-function(title,...){
      showModal(modalDialog(title=title,easyClose=TRUE,footer=modalButton("Close"),size="l",
                            div(style="line-height: 1.45; font-size: 13px;",...)))
    }
    observeEvent(input$pca_help,{
      desc_help(
        "PCA (principal component analysis)",
        p("PCA replaces the variables by new, uncorrelated axes (principal components), ordered by how much of the variation of the data they capture. PC1 is the direction along which the observations differ most, PC2 the next one, and so on; the first two or three usually summarise the main gradients. PCA suits continuous variables (e.g. environmental) with roughly linear relationships; for species abundances, transform them first (e.g. Hellinger)."),
        p(strong("Center and Scale "),"(Setup box, both checked by default) are the center and scale. arguments of prcomp. Center subtracts the mean of each variable; without it, PC1 mostly reflects the variable means. Scale divides each variable by its standard deviation, so that all variables count equally (PCA on the correlation matrix); uncheck it only when all variables share the same unit and their variances should count (PCA on the covariance matrix)."),
        h4("Reading the results"),
        tags$ul(
          tags$li(strong("Importance: "),"the proportion (and cumulative proportion) of the variance captured by each component."),
          tags$li(strong("Rotation: "),"the loadings: the weight of each variable in each component. Large absolute values show which variables define an axis."),
          tags$li(strong("Scores: "),"the coordinates of the observations on the components."),
          tags$li(strong("Biplot: "),"observations as points and variables as arrows. Observations lie towards the arrows of the variables in which they have high values; arrows at small angles indicate positively correlated variables, opposite arrows negatively correlated ones.")
        )
      )
    })


    observeEvent(input$pca_results,ignoreInit = T,{
      updateTabsetPanel(session,"pca_options",selected=input$pca_results)
    })
    observe({
      shinyjs::toggle('options_plot',condition=input$pca_results=="plot")
      shinyjs::toggle('options_summary',condition=input$pca_results=="summary")
      shinyjs::toggle('pca_downp',condition=input$pca_results=="plot")
      shinyjs::toggle('down_pca_results',condition=input$pca_results=="summary")
    })
    observeEvent(vals$saved_data,{
      choices=names(vals$saved_data)
      selected=vals$cur_pca_x
      selected=get_selected_from_choices(selected,choices)
      updatePickerInput(session,'data_descX',choices=choices, selected=selected)
    })

    observeEvent(input$data_descX,{
      vals$cur_pca_x<-input$data_descX
    })
    getdata_descX<-reactive({
      req(input$data_descX)
      vals$saved_data[[input$data_descX]]
    })


    runval<-reactiveValues(pca="save_changes_nice")

    box_caret_server("box_7a")
    box_caret_server("box_7axes",hide_content=T)

    box_caret_server("box_7b")
    box_caret_server("box_7c")
    box_caret_server("box_7d")
    box_caret_server("box_7e")
    box_caret_server("box_7f")
    box_caret_server("box_7g")

    observeEvent(getdata_descX(),{
      choices=colnames(attr(getdata_descX(),"factors"))
      selected=get_selected_from_choices(vals$cur_pca_points_factor,choices)
      updatePickerInput(session,'pca_points_factor'  ,choices=choices,selected= selected)
    })

    observeEvent(getdata_descX(),{
      choices=colnames(attr(getdata_descX(),"factors"))
      selected=get_selected_from_choices(vals$cur_pca_text_factor,choices)
      updatePickerInput(session,'pca_text_factor'  ,choices=choices,selected= selected)
    })

    observeEvent(input$pca_text_factor,{
      vals$cur_pca_text_factor<-input$pca_text_factor
    })



    observe({
      shinyjs::toggle('pca_points_out',condition = isTRUE(input$pca_points))
      shinyjs::toggle('pca_text_out',condition = isTRUE(input$pca_text))
      shinyjs::toggle("pca_biplot_out",condition = isTRUE(input$pca_biplot))

    })



    observeEvent(vals$newcolhabs,{
      choices =vals$colors_img$val
      choicesOpt = list(content =vals$colors_img$img)

      selected<-get_selected_from_choices(vals$cur_pca_args$cur_pca_text_palette,vals$colors_img$val)


      updatePickerInput(session,'pca_text_palette', choices=choices,choicesOpt=choicesOpt,selected=selected)


      selected<-get_selected_from_choices(vals$cur_pca_args$cur_pca_points_palette,vals$colors_img$val)

      updatePickerInput(session,'pca_points_palette', choices=choices,choicesOpt=choicesOpt,selected=selected)

    })

    observeEvent(input$pca_points_factor,{
      vals$cur_pca_points_factor<-input$pca_points_factor
    })


    observeEvent(getdata_descX(),{
      value=ncol(getdata_descX())
      updateNumericInput(session,'pca_biplot_n',value=value)
    })


    pca_points_color<-points_color_source$server("pca_pcol",vals,reactive(getdata_descX()))
    pca_points_factor<-reactive({
      req(length(input$pca_points)>0)
      if(isTRUE(input$pca_points)){
        pca_points_color()
      } else{NULL}

    })
    pca_text_factor<-reactive({
      req(length(input$pca_text)>0)
      if(isTRUE(input$pca_text)){
        req(input$pca_text_factor)
        data<-getdata_descX()
        factors<-attr(data,"factors")
        factors[rownames(data),input$pca_text_factor, drop=F]
      } else{ NULL}

    })
    pca_model<-reactiveVal()




    observeEvent(input$pca_points_palette,{
      pal<-vals$newcolhabs[[input$pca_points_palette]](10)
      if(pal[1]==pal[2]){
        shinyjs::hide("pca_points_factor")
      } else{
        shinyjs::show("pca_points_factor")
      }


    })



    args_pca<-reactive({
      text_palette<-input$pca_text_palette
      points_palette<-input$pca_points_palette
      if(is.null(text_palette)){text_palette<-"black"}
      if(is.null(points_palette)){points_palette<-"black"}
      req(length(input$pca_show_intercept)>0)
      model<-pca_model()
      req(length(model)>0)
      validate(need(identical(rownames(model$x),rownames(getdata_descX())),"Click RUN to compute the PCA of the selected Datalist."))
      args<-list(
        model=model,
        points_factor=pca_points_factor(),
        points_palette=vals$newcolhabs[[points_palette]],
        points_shape=as.numeric(input$pca_points_shape),
        points_size=input$pca_points_size,
        text_factor=pca_text_factor(),
        text_palette=vals$newcolhabs[[text_palette]],
        text_size=input$pca_text_size,
        biplot_n=input$pca_biplot_n,
        biplot_size=input$pca_biplot_size,
        biplot_color=input$pca_biplot_color,
        biplot_arrow_color=input$pca_biplot_arrow_color,
        base_size=input$pca_base_size,
        theme=input$pca_theme,
        title=input$pca_title,
        show_intercept=input$pca_show_intercept,
        constr=input$pca_constr,
        points=input$pca_points,
        text=input$pca_text,
        biplot=input$pca_biplot,
        loading_axis=input$pca_loading_axis,
        lo_axis_color=input$pca_lo_axis_color,
        lo_x.text=input$pca_lo_x.text,
        lo_y.text=input$ pca_lo_y.text,
        scale_shape=input$pca_scale_shape,
        expandX=input$pca_expandX,
        expandY=input$pca_expandY,
        points_legend=input$show_points_legend,
        xlab=input$xlab,
        ylab=input$ylab,
        show_axis_explain=input$show_axis_explain
      )
    })

    get_plot_pca<-reactive({
      args<-args_pca()
      do.call(ggpca,args)
    })

    pca_na_msg<-"PCA does not support missing values: the selected Datalist has NA. Impute or remove them first (Pre-processing > Data imputation) and click RUN again."
    output$plot_pca<-renderUI({
      validate(need(!anyNA(getdata_descX()),pca_na_msg))
      div(
        renderPlot({
          get_plot_pca()
        })

      )
    })
    is_centered<-function(data) {
      if (all(abs(colMeans(data)) < 1e-5))
        TRUE
      else FALSE

    }

    # Center and Scale are checked by default; the warning is shown when Center is unchecked
    # and the column means are not zero; with NA the NA message is shown instead.
    output$pca_warning<-renderUI({
      data<-getdata_descX()
      req(!anyNA(data))
      if(isTRUE(input$pca_center)) return(NULL)
      if(isTRUE(is_centered(data))) return(NULL)
      p(icon("fas fa-exclamation-triangle"),"Center is unchecked and the data are not centered (column means are not zero): PC1 mostly reflects the variable means instead of the variation among observations.",
        style="color: #8a6d3b; padding: 5px 10px 0 10px; font-size: 12px")
    })
    output$pca_btn<-renderUI({
      validate(need(!anyNA(getdata_descX()), "This functionality does not support missing values; Please use the transformation tool to the handle missing values."))
      div(
        class=runval$pca,

      )
    })

    pic_pca_results<-reactive({
      req(input$show_pca_results)
      switch (input$show_pca_results,
              'Standard deviations' = 'sdev',
              'Rotation'='rotation',
              'Centering'='center',
              'Scaling'='scale',
              'Scores'='x',
              'Importance'='importance',
      )
    })

    output$summary_pca<-renderUI({
      validate(need(!anyNA(getdata_descX()),pca_na_msg))
      req(!is.null(pca_model()))
      res<- summary(pca_model())
      center<-res$center
      scale<-res$scale
      sdev<-res$sdev
      res$center<-data.frame(center)
      res$scale<-data.frame(scale)
      res$sdev<-data.frame(sdev)
      res<-lapply(res, data.frame)
      vals$pca_out<-res[[pic_pca_results()]]
      div(class="half-drop-inline",
          fixed_dt(vals$pca_out)
      )
    })


    observeEvent(list(input$pca_center,input$pca_scale),ignoreInit=TRUE,{
      req(!is.null(pca_model()))
      runval$pca<-"save_changes_nice"
    })

    observeEvent(getdata_descX(),{
      # only flags the RUN button: the plot of the previous model is not rebuilt here
      req(!is.null(pca_model()))
      runval$pca<-"save_changes_nice"
    })



    observeEvent(ignoreInit = T,input$down_pca_results,{
      vals$hand_down<-"PCA result"
      module_ui_downcenter("downcenter")
      mod_downcenter<-callModule(module_server_downcenter, "downcenter",  vals=vals)

    })





    observeEvent(ignoreInit = T,input$pca_downp,{
      vals$hand_plot<-"generic_gg"
      generic=imesc_plot_or_null(get_plot_pca())
      message<-name_c<-"PCA"
      datalist_name=attr(getdata_descX(),"datalist")
      module_ui_figs("downfigs")
      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,message=message, name_c=name_c,generic=generic,datalist_name=datalist_name)
    })


    observeEvent(input$run_pca,ignoreInit = T,{
      data<-getdata_descX()
      if(anyNA(data)){
        showNotification(pca_na_msg,type="warning",duration=10)
        return()
      }
      pca<-try(prcomp(data, center=isTRUE(input$pca_center), scale.=isTRUE(input$pca_scale)),silent=TRUE)
      if(inherits(pca,"try-error")){
        showNotification(paste("PCA failed:",conditionMessage(attr(pca,"condition"))),type="error",duration=10)
        return()
      }
      pca_model(pca)
      runval$pca<-"btn_nice"
    })



    return(NULL)


  })
}

## Logic for tab 8 - RDA
desctools_tab8<-list()
# method = "rda" (tab 8: RDA or dbRDA, chosen in Method) or "cca" (tab 10: CCA)
desctools_tab8$ui<-function(id,method="rda"){
  ns<-NS(id)
  is_cca<-identical(method,"cca")
  ax_lab<-if(is_cca) "CCA" else "RDA"
  div(div(class="model_setup",

          box_caret(ns("box_setup3"),inline=F,
                    color="#374061ff",
                    title=span("Model Setup",actionLink(ns("rda_help"),icon("fas fa-question-circle"))),
                    div(
                      div(style="display: flex; gap: 10px; margin-top: -10px",class="setup_box picker-flex",

                          div(style="display: flex;",
                              div(class="setup_box picker-flex picker-before-y",pickerInput_fromtop(ns("rda_X"),"", choices=NULL, options=shinyWidgets::pickerOptions(liveSearch =T))

                              ),
                          ),
                          div(style="height: 30px; margin-top: 20px",
                              div(strong("~")),
                              div(actionLink(ns("rev_rda"),icon("arrow-right-arrow-left")))),
                          div(style="display: flex;",
                              div(
                                class="setup_box picker-flex picker-before-x", pickerInput_fromtop(ns("rda_Y"),"", choices=NULL, options=shinyWidgets::pickerOptions(liveSearch =T))
                              )
                          ),
                          div(style="margin-top: 20px",
                              uiOutput(ns('rda_btn'))
                          )

                      ),
                      uiOutput(ns("rda_xy_check")),
                      if(is_cca){
                        div(style="font-size: 12px; color: #555555",
                            em("The response Datalist (left) must have non-negative values (e.g. species abundances), with no observation or variable summing to zero."))
                      } else {
                        div(style="display: flex; gap: 10px; align-items: flex-end; flex-wrap: wrap",
                            pickerInput_fromtop(ns("rda_method"),span("Method",tiphelp("RDA: Euclidean distance among the observations (linear relationships). dbRDA (distance-based RDA): the RDA is computed on a principal coordinate analysis of the chosen distance (vegan::dbrda), e.g. Bray-Curtis for species abundances.")),
                                                choices=c("RDA"="rda","dbRDA"="dbrda"),width="110px"),
                            div(id=ns("rda_dist_box"),
                                pickerInput_fromtop(ns("rda_dist"),"Distance:",choices=c("Bray-Curtis"="bray","Euclidean"="euclidean","Jaccard (presence/absence)"="jaccard","Manhattan"="manhattan","Gower"="gower","Canberra"="canberra","Kulczynski"="kulczynski"),width="190px")),
                            div(id=ns("rda_scale_box"),
                                checkboxInput(ns("rda_scale"),span("Scale variables",tiphelp("Scale the response variables to unit variance (correlation-based RDA). Use it when they have different units; leave it unchecked for species abundances on the same scale.")), value=F)))
                      }

                    )
          )
  ),
  column(4,class="mp0",style="height:  calc(100vh - 200px);overflow: auto",
         id=ns("options_plot"),
         box_caret(
           ns("box_8a"),title="General options",
           color="#c3cc74ff",
           div(

             numericInput(ns('rda_base_size') ,"Base size:",value=12),
             pickerInput_fromtop(ns('rda_theme') ,"Theme:",choices=c('theme_bw','theme_grey','theme_linedraw','theme_light','theme_minimal','theme_classic'),selected='theme_bw'),
             textInput(ns('rda_title') ,"Title:",value=if(is_cca) "Canonical correspondence analysis" else "Redundancy analysis")



           )
         ),
         box_caret(ns("box_8axes"),title="Score Axes",
                   color="#c3cc74ff",
                   hide_content = T,
                   div(
                     numericInput(ns("rda_expandX"),"Expand X Axis",value=0.1,step=0.05),
                     numericInput(ns("rda_expandY"),"Expand Y Axis",value=0.1,step=0.05),
                     checkboxInput(ns('rda_show_intercept') ,"Intercepts",value=T),
                     textInput(ns("xlab"), "xlab:", paste(ax_lab,"I")),
                     textInput(ns("ylab"), "ylab:", paste(ax_lab,"II")),
                     checkboxInput(ns("show_axis_explain"),"Show Explained Variance",T),
                     checkboxInput(ns("rda_constr"),"Constrained",TRUE)

                   )
         ),

         box_caret(
           ns("box_8b"),
           color="#c3cc74ff",
           title=span(style="display: inline-block",
                      class="checktitle",
                      tip="Display Predictor Scores as Points",
                      checkboxInput(ns("rda_points") ,label =strong("Points"),T,width="150px")
           ),
           div(

             div(
               id=ns('rda_points_out'),

               pickerInput_fromtop_live(ns('rda_points_palette') ,tiphelp5("Palette","Choose a gradient to represent colors based on the selected factor"),NULL),
               div(id=ns("rda_points_factor"),points_color_source$ui(ns("rda_pcol"))),
               pickerInput_fromtop(inputId = ns("rda_points_shape"),
                                   label = "Shape:",
                                   choices = df_symbol$val,
                                   choicesOpt = list(content = df_symbol$img),
                                   selected=16,

                                   width = "100px"),
               numericInput (ns('rda_points_size') ,"Size:",value=2),
               checkboxInput(ns("show_points_legend"),"Show legend",T),
               textInput(ns("rda_legend_points"),"Legend title:","")

             )


           )

         ),

         box_caret(
           ns("box_8c"),
           title=span(style="display: inline-block",
                      class="checktitle",
                      tip="Display Predictor Scores as Text",
                      checkboxInput(ns("rda_text") ,label =strong("Text"),F,width="150px")
           ),

           color="#c3cc74ff",
           div(

             div(id=ns('rda_text_out'),
                 pickerInput_fromtop_live(ns('rda_text_palette') ,"Palette:","gray"),
                 pickerInput_fromtop_live(ns('rda_text_factor') ,"Factor:",choices=NULL,selected=NULL),

                 numericInput(ns('rda_text_size') ,"Size:",value=4),
             ))
         ),

         box_caret(
           ns("box_8d"),
           color="#c3cc74ff",
           title=span(style="display: inline-block",
                      class="checktitle",
                      tip=NULL,
                      checkboxInput(ns("rda_biplot") ,label =strong("Predictor Scores"),T,width="200px")
           ),
           div(
             div(
               id=ns('rda_biplot_out'),
               numericInput(ns('rda_biplot_n') ,tiphelp5("Number of Variables", "Set the number of variables to display"),value=10, min=1),
               div(colourpicker::colourInput(ns('rda_biplot_color') ,"Text Color",value="blue","background")),
               div(colourpicker::colourInput(ns('rda_biplot_arrow_color') ,"Arrow Color",value="blue","background")),

               numericInput(ns('rda_biplot_size') ,"Text Size",value=4)

             )
           )

         ),
         box_caret(
           ns("box_8e"),
           color="#c3cc74ff",
           title=span(style="display: inline-block",
                      class="checktitle",
                      tip=NULL,
                      checkboxInput(ns("rda_species") ,label =strong("Response Scores"),T,width="200px")
           ),
           div(
             div(
               id=ns("rda_species_out"),
               div(
                 colourpicker::colourInput(ns('rda_species_color') ,"Colour:",value="red","background")
               ),
               pickerInput_fromtop(ns('rda_species_plot') ,"Display:",choices=c("points","text")),
               pickerInput_fromtop(inputId = ns("rda_species_shape"),
                                   label = "Shape:",
                                   choices = df_symbol$val,
                                   choicesOpt = list(content = df_symbol$img),
                                   selected=df_symbol$val[8],

                                   width = "100px"),
               numericInput(ns('rda_species_n') ,"sp number:",value=10),

               numericInput(ns('rda_species_size') ,"Size:",value=2),
               checkboxInput(ns("show_response_legend"),"Show legend",T),
               textInput(ns("rda_legend_response"),"Legend title:","Response")
             )
           ))

  ),
  column(4,class="mp0",
         id=ns("options_summary"),
         box_caret(
           ns("box_8g"),title="Options",
           color="#c3cc74ff",
           div(
             pickerInput_fromtop(ns("disp_rda_summ"),"Results:",choices=c("Importance (all axes)"='Importance (unconstrained)',"Importance (constrained axes)"="Importance (constrained)",'Variable scores','Observation scores','Linear constraints','Biplot')),
             numericInput(ns("rda_axes"),"Axes", value=2)


           ))
  ),
  column(8,class="mp0",
         box_caret(
           ns("box_8f"),title="Results",

           button_title = div(
             actionLink(ns('rda_downp'),span("Download Plot",icon("fas fa-download"))),
             actionLink(ns('downcenter_rda'),span("Download",icon("fas fa-download")))
           ),
           button_title2=radioGroupButtons(ns("rda_results"),NULL,c("Plot"="plot","Summary"="summary")),
           div(
             tabsetPanel(
               id=ns("rda_view"),
               type="hidden",
               tabPanel(
                 "8.1. Plot",value="plot",
                 div(
                   # actionLink(ns('save_bug'),"save_bug"),
                   uiOutput(ns("rda_plot"))


                 )
               ),
               tabPanel("8.2. Summary",value="summary",
                        uiOutput(ns("rda_print")))

             )
           )
         ))



  )
}
desctools_tab8$server<-function(id,vals,method="rda"){
  moduleServer(id,function(input,output,session){
    is_cca<-identical(method,"cca")
    # keys in vals (rda_X, rda_plot... or cca_X, cca_plot...) so that the RDA and CCA tabs keep their own state
    vk<-if(is_cca) "cca" else "rda"
    key<-function(x) paste0(vk,x)
    # method actually fitted: rda, dbrda or cca
    cur_method<-reactive({
      if(is_cca) "cca" else if(identical(input$rda_method,"dbrda")) "dbrda" else "rda"
    })
    method_label<-function(m) switch(m,rda="RDA",dbrda="dbRDA",cca="CCA")
    observe({
      shinyjs::toggle("rda_dist_box",condition=identical(input$rda_method,"dbrda"))
      shinyjs::toggle("rda_scale_box",condition=!identical(input$rda_method,"dbrda"))
    })
    observeEvent(input$rda_method,ignoreInit=TRUE,{
      lab<-method_label(cur_method())
      updateTextInput(session,"xlab",value=paste(lab,"I"))
      updateTextInput(session,"ylab",value=paste(lab,"II"))
    })
    observeEvent(input$rda_results,{
      updateTabsetPanel(session,'rda_view',selected=input$rda_results)
    })
    observe({
      shinyjs::toggle('options_plot',condition=input$rda_results=="plot")
      shinyjs::toggle('options_summary',condition=input$rda_results=="summary")
      shinyjs::toggle('rda_downp',condition=input$rda_results=="plot")
      shinyjs::toggle('downcenter_rda',condition=input$rda_results=="summary")
    })
    box_caret_server("box_setup3")
    box_caret_server("box_8a")
    box_caret_server("box_8b")
    box_caret_server("box_8axes",hide_content = T)
    desc_help<-function(title,...){
      showModal(modalDialog(title=title,easyClose=TRUE,footer=modalButton("Close"),size="l",
                            div(style="line-height: 1.45; font-size: 13px;",...)))
    }
    observeEvent(input$rda_help,{
      if(is_cca){
        return(desc_help(
          "CCA (canonical correspondence analysis)",
          p("CCA is the constrained form of correspondence analysis: it finds the gradients of the ",strong("response variables")," (Y, left, e.g. species abundances) that are best explained by the ",strong("explanatory variables"),
            " (X, right, e.g. environment) (vegan::cca). It uses chi-square distances and assumes unimodal responses (each species has an optimum along the gradient), so it suits long ecological gradients with many zeros."),
          p("The response values must be non-negative (counts, abundances or presence/absence), and no observation or variable may sum to zero. Observations are matched by ID."),
          p(strong("Rare species: "),"chi-square distances give a large weight to species with low totals, which can dominate the ordination. Consider removing rare species (Pre-processing > Filter variables) before the CCA. For abundance data, a dbRDA with Bray-Curtis (tab 8. RDA, Method = dbRDA) is a common alternative."),
          h4("Reading the results"),
          tags$ul(
            tags$li(strong("Importance (constrained): "),"the inertia explained by X, split among the CCA axes; the remaining (unconstrained) inertia is summarised by the CA axes."),
            tags$li(strong("Biplot: "),"arrows of the explanatory variables. Species lie near the conditions of their optimum (weighted averages), and observations near the species they contain."),
            tags$li(strong("Observation scores and Linear constraints: "),"the position of each observation computed from its species (weighted averages), and the position predicted from its explanatory variables."),
            tags$li(strong("R²: "),"the adjusted R² of a CCA is estimated by permutation (199 permutations), so it can change slightly between runs.")
          )
        ))
      }
      desc_help(
        "RDA (redundancy analysis)",
        p("RDA is a PCA of the part of the ",strong("response variables")," (Y, left, e.g. species) that is explained by the ",strong("explanatory variables"),
          " (X, right, e.g. environment), fitted by linear regression (vegan::rda). It answers: how much of the variation of Y is explained by X, and along which gradients?"),
        p("Observations are matched by ID. For species abundances, use transformed data (e.g. Hellinger, in Pre-processing > Transformations): RDA assumes linear relationships and Euclidean distances."),
        h4("Reading the results"),
        tags$ul(
          tags$li(strong("Importance (constrained): "),"the variance explained by X, split among the RDA axes; the remaining (unconstrained) variance is summarised by the PC axes."),
          tags$li(strong("Biplot: "),"arrows of the explanatory variables; long arrows are strongly related to the axes. Observations and response variables lie towards the arrows of the conditions where they have high values."),
          tags$li(strong("Observation scores and Linear constraints: "),"the position of each observation computed from its responses, and the position predicted from its explanatory variables."),
          tags$li(strong("Variable scores: "),"the positions of the response variables.")
        ),
        p(strong("Scale variables: "),"scales the response variables to unit variance (correlation-based RDA); use it when they have different units."),
        p(strong("Method = dbRDA: "),"distance-based RDA (vegan::dbrda). The chosen distance (e.g. Bray-Curtis) among the observations is turned into principal coordinates, and the RDA is computed on them, so the analysis respects that distance instead of the Euclidean one. Non-Euclidean distances (e.g. Bray-Curtis) can produce negative eigenvalues, reported by vegan as imaginary variation. The response scores are the projections of the response variables on the observation scores (vegan::sppscores) and are only a guide to which variables are associated with each axis. CCA, the third constrained method, is in tab 10.")
      )
    })

    box_caret_server("box_8c")
    box_caret_server("box_8d")
    box_caret_server("box_8e")
    box_caret_server("box_8f")
    box_caret_server("box_8g")
    box_caret_server("box_8h")
    observeEvent(input$save_bug,{
      saveRDS(reactiveValuesToList(input),"input.rds")
    })
    ns<-session$ns
    runval<-reactiveValues(rda="save_changes_nice")
    observeEvent(input$rda_points_factor,{
      vals$cur_rda_points_factor<-input$rda_points_factor
    })
    observeEvent(vals$newcolhabs,{
      choices =vals$colors_img$val
      choicesOpt = list(content =     vals$colors_img$img)
      selected<-get_selected_from_choices(vals$cur_rda_args$cur_rda_text_palette,vals$colors_img$val)


      updatePickerInput(session,'rda_text_palette', choices=choices,choicesOpt=choicesOpt,selected=selected)
      selected<-get_selected_from_choices(vals$cur_rda_args$cur_rda_points_palette,vals$colors_img$val)
      updatePickerInput(session,'rda_points_palette', choices=choices,choicesOpt=choicesOpt,selected=selected)

    })
    observeEvent(input$rda_Y,{
      req(input$rda_Y%in%names(vals$saved_data))
      updateNumericInput(session,'rda_biplot_n',value=ncol(vals$saved_data[[input$rda_Y]]))
    })
    observeEvent(input$rda_points_factor,{
      vals$cur_rda_points_factor<-input$rda_points_factor
    })
    observeEvent(input$rda_text_factor,{
      vals$cur_rda_text_factor<-input$rda_text_factor
    })
    getdata_descX<-reactive({
      req(input$rda_X)
      vals$saved_data[[input$rda_X]]
    })
    observeEvent(attr(getdata_descX(),"factors"),{
      choices=colnames(attr(getdata_descX(),"factors"))
      selected<-get_selected_from_choices(vals$cur_rda_text_factor,choices)
      updatePickerInput(session,'rda_text_factor',choices=choices,selected=selected)
      selected=get_selected_from_choices(vals$cur_rda_points_factor,choices)
      updatePickerInput(session,'rda_points_factor',choices=choices,selected=selected)

    })
    observe({
      shinyjs::toggle('rda_points_out',condition = isTRUE(input$rda_points))
      shinyjs::toggle('rda_text_out',condition = isTRUE(input$rda_text))
      shinyjs::toggle("rda_biplot_out",condition = isTRUE(input$rda_biplot))
      shinyjs::toggle("rda_species_out",condition = isTRUE(input$rda_species))

    })
    rda_points_color<-points_color_source$server("rda_pcol",vals,reactive(get_rdaX()))
    rda_points_factor<-reactive({
      req(length(input$rda_points)>0)
      if(isTRUE(input$rda_points)){
        rda_points_color()
      } else{NULL}

    })
    rda_text_factor<-reactive({
      req(length(input$rda_text)>0)
      if(isTRUE(input$rda_text)){
        req(input$rda_text_factor)
        data<-get_rdaX()
        factors<-attr(data,"factors")
        factors[rownames(data),input$rda_text_factor, drop=F]
      } else{ NULL}

    })
    get_rda_model<-reactive({

      req(input$rda_X)
      req(input$rda_Y)


      m<-cur_method()
      model<-try({
        data<-vals$saved_data[[input$rda_X]]
        x<-as.matrix(data)
        colnames(x)<-colnames(data)
        y<-na.omit(vals$saved_data[[input$rda_Y]][rownames(x),,drop=F])
        colnames(y)<-colnames(vals$saved_data[[input$rda_Y]])
        x<-na.omit(x[rownames(y),,drop=F])
        y<-data.frame(y)
        switch(m,
               rda=vegan::rda(x~.,data=y,scale=isTRUE(input$rda_scale)),
               cca=vegan::cca(x~.,data=y),
               dbrda={
                 dist<-input$rda_dist
                 if(is.null(dist)) dist<-"bray"
                 fit<-vegan::dbrda(x~.,data=y,distance=dist,binary=identical(dist,"jaccard"))
                 # response scores projected on the observation scores (dbrda has none of its own)
                 vegan::sppscores(fit)<-x
                 fit
               })
      },silent=TRUE)
      if(inherits(model,"try-error")){
        showNotification(paste(method_label(m),"failed:",attr(model,"condition")$message),type="error",duration=10)
      }
      req(!inherits(model,"try-error"))
      attr(model,"imesc_method")<-m
      model
    })
    rda_model<-reactiveVal()
    # adjusted R2; for CCA it is estimated by permutation
    rda_r2<-reactive({
      req(rda_model())
      r<-tryCatch(if(is_cca) vegan::RsquareAdj(rda_model(),permutations=199) else vegan::RsquareAdj(rda_model()),error=function(e) NULL)
      req(r)
      data.frame(r)
    })
    observeEvent(rda_r2(),{
      r2<-rda_r2()[1]
      lab<-method_label(attr(rda_model(),"imesc_method"))
      updateTextInput(session,"rda_title",value=paste0(lab,"(R²=",round(r2,3),")"))
    })


    rda_args<-reactive({

      text_palette<-input$rda_text_palette
      points_palette<-input$rda_points_palette
      if(is.null(text_palette)){text_palette<-"black"}
      if(is.null(points_palette)){points_palette<-"black"}
      req(length(input$rda_show_intercept)>0)
      args<-list(
        model=rda_model(),
        points_factor=rda_points_factor(),
        points_palette=vals$newcolhabs[[points_palette]],
        points_shape=as.numeric(input$rda_points_shape),
        points_size=input$rda_points_size,
        text_factor=rda_text_factor(),
        text_palette=vals$newcolhabs[[text_palette]],
        text_size=input$rda_text_size,
        biplot_n=input$rda_biplot_n,

        biplot_size=input$rda_biplot_size,
        biplot_color=input$rda_biplot_color,
        biplot_arrow_color=input$rda_biplot_arrow_color,
        species_n=input$rda_species_n,

        species_plot=input$rda_species_plot,
        species_size=input$rda_species_size,
        species_shape=as.numeric(input$rda_species_shape),
        species_color=input$rda_species_color,
        base_size=input$rda_base_size,
        theme=input$rda_theme,
        title=input$rda_title,
        show_intercept=input$rda_show_intercept,
        constr=input$rda_constr,
        points=input$rda_points,
        text=input$rda_text,
        biplot=input$rda_biplot,
        species=input$rda_species,
        expandX=input$rda_expandX,
        expandY=input$rda_expandY,
        legend_points=input$rda_legend_points,
        legend_response=input$rda_legend_response,
        show_response_legend=input$show_response_legend,
        show_points_legend=input$show_points_legend,
        xlab=input$xlab,
        ylab=input$ylab,
        show_axis_explain=input$show_axis_explain

      )


    })
    output$rda_btn<-renderUI({
      div(class=runval$rda,actionButton(ns("run_rda"),"RUN", icon=icon("fas fa-sync")))
    })
    output$rda_plot<-renderUI({
      req(input$rda_X%in%names(vals$saved_data))
      validate(need(length(vals$saved_data)>1, "This functionality requires at least two datalist as explanatory and response data."))
      validate(need(!anyNA(vals$saved_data[[input$rda_X]]), "Missing values (Datalist Y) not allowed"))

      validate(need(!anyNA(vals$saved_data[[input$rda_Y]]), "Missing values (Datalist X) not allowed"))

      args<-rda_args()

      req(length(args$model)>0)
      p<-tryCatch(do.call(ggrda,args),error=function(e) e)
      validate(need(!inherits(p,"error"),if(inherits(p,"error")) paste("The plot could not be drawn:",conditionMessage(p)) else ""))
      vals[[key("_plot")]]<-p
      renderPlot({
        p
      })
    })
    output$rda_print<-renderUI({

      div(
        div(

          renderPrint(rda_r2()),
        ),
        renderPrint(rda_summary())
      )

    })
    rda_summary<-reactive({
      req(input$disp_rda_summ)
      req(rda_model())
      m<-rda_model()
      axes<-max(1,input$rda_axes%||%2)
      # scores are taken with vegan::scores (vegan >= 2.7 no longer returns them in summary())
      sc<-function(display){
        n<-switch(display,species=,sites=,lc=,bp=m$CCA$rank)
        if(display%in%c("species","sites")) n<-m$CCA$rank+m$CA$rank
        vegan::scores(m,choices=seq_len(max(1,min(axes,n))),display=display)
      }
      res<-tryCatch(switch(input$disp_rda_summ,
                  "Variable scores"=sc("species"),
                  "Observation scores"=sc("sites"),
                  "Linear constraints"=sc("lc"),
                  "Biplot"=sc("bp"),
                  "Importance (unconstrained)"=summary(m)$cont$importance,
                  "Importance (constrained)"=summary(m)$concont$importance
      ),error=function(e) NULL)
      validate(need(!is.null(res)&&length(dim(res))==2,"Not available for this model."))
      res<-res[,seq_len(min(axes,ncol(res))),drop=FALSE]
      vals[[key("_summary")]]<-res
      res

    })
    get_rdaX<-reactive({
      req(input$rda_X)
      vals$saved_data[[input$rda_X]]
    })
    observeEvent(get_rdaX(),{
      updateNumericInput(session,'rda_species_n',   value=ncol(get_rdaX()))
    })
    observeEvent(ignoreInit = T,input$downcenter_rda,{
      vals$hand_down<-vk
      module_ui_downcenter("downcenter")
      mod_downcenter<-callModule(module_server_downcenter, "downcenter",  vals=vals)

    })
    observeEvent(ignoreInit = T,input$disp_rda_summ,
                 vals$disp_rda_summ<-input$disp_rda_summ)
    observeEvent(ignoreInit = T,input$rda_view,
                 vals$rda_view<-input$rda_view)
    observeEvent(ignoreInit = T,input$rda_downp,{
      vals$hand_plot<-vk
      module_ui_figs("downfigs")
      datalist_name=attr(get_rdaX(),"datalist")
      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,datalist_name=datalist_name)
    })
    observeEvent(input$rda_X,{
      ncol<-ncol(get_rdaX())
      value=10
      if(value>ncol){
        vals$rda_spnum<-ncol
      }
    })
    observeEvent(input$rev_rda,{
      updatePickerInput(session,"rda_Y",selected=input$rda_X)
      updatePickerInput(session,"rda_X",selected=input$rda_Y)
    })
    observe({
      if(is.null(vals[[key("_Y")]])){
        if(length(vals$saved_data)>1){
          vals[[key("_Y")]]<-names(vals$saved_data)[2]
        } else{
          vals[[key("_Y")]]<-names(vals$saved_data)[1]
        }
      }
      if(is.null(vals[[key("_X")]])){
        vals[[key("_X")]]<-names(vals$saved_data)[1]
      }

    })
    observeEvent(vals$saved_data,{
      choices=names(vals$saved_data)
      selected_y=get_selected_from_choices(vals[[key("_Y")]],choices)
      selected_x=get_selected_from_choices(vals[[key("_X")]],choices)
      updatePickerInput(session,'rda_Y',choices=choices,selected=selected_y)
      updatePickerInput(session,'rda_X',choices=choices,selected=selected_x)
    })
    observeEvent(input$rda_Y,{
      vals[[key("_Y")]]<-input$rda_Y
    })
    observeEvent(input$rda_X,{
      vals[[key("_X")]]<-input$rda_X
    })
    # response (rda_X) and explanatory (rda_Y) Datalists must be compatible
    rda_xy<-reactive({
      req(input$rda_X%in%names(vals$saved_data),input$rda_Y%in%names(vals$saved_data))
      desc_xy_issues(vals$saved_data[[input$rda_X]],vals$saved_data[[input$rda_Y]],input$rda_X,input$rda_Y)
    })
    output$rda_xy_check<-renderUI({
      desc_xy_issues_ui(rda_xy())
    })
    observeEvent(input$run_rda,{
      if(length(rda_xy()$block)){
        showNotification(paste(method_label(cur_method()),"was not run.",paste(rda_xy()$block,collapse=" ")),type="error",duration=10)
        return(NULL)
      }
      if(is_cca){
        xx<-vals$saved_data[[input$rda_X]]
        bad<-c(if(any(xx<0,na.rm=TRUE)) "has negative values",
               if(any(rowSums(xx,na.rm=TRUE)==0)) "has observations summing to zero",
               if(any(colSums(xx,na.rm=TRUE)==0)) "has variables summing to zero")
        if(length(bad)){
          showNotification(paste0("CCA was not run: the response Datalist (",input$rda_X,") ",paste(bad,collapse=" and "),". CCA requires non-negative values (e.g. abundances) with no zero totals."),type="error",duration=12)
          return(NULL)
        }
      }
      validate(need(length(vals$saved_data)>1, "This functionality requires at least two datalist as explanatory and response data."))
      validate(need(!anyNA(vals$saved_data[[input$rda_X]]), "Missing values (Datalist Y) not allowed"))

      validate(need(!anyNA(vals$saved_data[[input$rda_Y]]), "Missing values (Datalist X) not allowed"))


      rda_model(get_rda_model())
      runval$rda<-"btn_nice"
    })
    observeEvent(list(input$rda_X,
                      input$rda_Y,
                      input$rda_scale,
                      input$rda_method,
                      input$rda_dist),ignoreInit = T,{

                        runval$rda<-"save_changes_nice"
                      })


  })
}

## Logic for tab 9 - segRDA
desctools_tab9<-list()
desctools_tab9$ui<-function(id){
  ns<-NS(id)
  div(
    box_caret(
      ns("box_setup4"),inline=F,
      color="#374061ff",
      title=span("Model Setup",actionLink(ns("segrda_help"),icon("fas fa-question-circle"))),
      div(
        div(style="display: flex; gap: 10px; margin-top: -10px; margin-bottom: 10px",class="setup_box picker-flex",

            div(style="display: flex;",
                div(class="setup_box picker-flex picker-before-y",pickerInput_fromtop(ns("segrda_X"),"", choices=NULL, options=shinyWidgets::pickerOptions(liveSearch =T))

                ),
            ),
            div(style="height: 30px; margin-top: 20px",
                div(strong("~")),
                div(actionLink(ns("rev_segrda"),icon("arrow-right-arrow-left")))),
            div(style="display: flex;",
                div(class="setup_box picker-flex picker-before-x",pickerInput_fromtop(ns("segrda_Y"),"", choices=NULL, options=shinyWidgets::pickerOptions(liveSearch =T))),
            ),
            uiOutput(ns('segrda_btn'))

        ),
        uiOutput(ns("segrda_xy_check"))

      )

    ),
    tabsetPanel(
      id=ns("segrda_panels"),
      tabPanel(
        "9.1. Split Moving window",
        column(
          4,class='mp0',style="height:  calc(100vh - 200px);overflow: auto",
          box_caret(
            ns("box_9a"),title="Analysis setup",
            color="#c3cc74ff",
            div(
              div(strong("Data Ordination")),

              checkboxInput(ns("segrda_scale"),span("Scale variables",tiphelp("Scale variables to unit variance (like correlations)")), value=F),
              div(
                style="display: flex",

                checkboxInput(ns("segrda_ord"),strong("Axis",tipright("Axis Ordination. Both the SMW and pwRDA analyses depend on ordered datasets. Defaults to ordering both response and explanatory matrices using one of the axes of the RDA model. If unchecked,please make sure all your inputs are already ordered.")), value=T),

                numericInput(ns("axis_ord_segrda"),NULL, value=1, step=1),div(
                  id=ns("segrda_ord_run_btn"),
                  class="save_changes",
                  actionButton(ns('segrda_ord_run'),"Ordinate>>",style="height: 25px; padding: 3px")
                )
              ),
              div(id=ns("ord_out"),style="display: none",
                  div(strong("Split Moving Window")),

                  uiOutput(ns("ord_sure")),

                  textInput(ns('custom_windows'), span(tiphelp("Window sizes (number of observations), comma-separated: even numbers from 2 to the number of observations. Several sizes are averaged in the dissimilarity profile."),"Windows"), NULL),


                  pickerInput_fromtop(ns("smw_dist"),span(tiphelp("Dissimilarity index"),"Distance:"), choices=c("bray","euclidean","manhattan","jaccard")),
                  pickerInput_fromtop(ns("smw_rand"),span(tiphelp_icon(actionLink(ns("smw_rand_help"),icon("fas fa-question-circle")),"The type of randomization for significance computation. Click for details"),"Randomization:"), choices=c("shift","plot")),

                  numericInput(ns("smw_nrand"),span(tiphelp("The number of randomizations"),"n.rand:"), value=10),
                  numericInput(ns("smw_seed"),span(tiphelp("Seed of the randomizations: the same seed gives the same significant positions. Empty: a new random seed at each run."),"Seed:"), value=123),
                  uiOutput(ns("down_we_out"))


                  ,

                  uiOutput(ns('run_smw'))
              )
            )
          ),

        ),
        column(8, class="mp0",
               box_caret(
                 ns("box_9b"),title=NULL,
                 button_title2= radioGroupButtons(ns("ord_results"),NULL,c("Matrix plot"="swm_1","Window size effect "="swm_2")),
                 button_title = div(actionLink(
                   ns("downp_matrixplot"),span("Download",icon("fas fa-download"))),     actionLink(ns("downp_windowpool"),"Download plot")),
                 tabsetPanel(
                   id=ns("smw_panels"),
                   type="hidden",
                   tabPanel(
                     "9.1.1 Data ordination",value="swm_1",
                     div( plotOutput(ns("ordplot_matrix")))
                   ),
                   tabPanel("9.1.2 SMW results",
                            value="swm_2",

                            plotOutput(ns("poolplot")))

                 )


               ))



      ),
      tabPanel(
        "9.2. Dissimilarity Profile",

        div(strong("Save break points"),
            inline(uiOutput(ns("save_breakpoints")))),

        tabsetPanel(
          id=ns("dp_view"),
          tabPanel("9.2.1. Plot", value="Plot",

                   column(4,class='mp0',style="height:  calc(100vh - 200px);overflow: auto",
                          box_caret(
                            ns("box_9c"),title="Plot options",
                            color="#c3cc74ff",
                            div(

                              selectInput(ns("dp_w"),span(tiphelp("A target window size from which results will be extracted. If <code>average</code> return z-scores averaged over the set of window sizes"),'+ w:'), 'average'),

                              pickerInput_fromtop(ns("dp_index"),span(tiphelp_icon(actionLink(ns("dp_index_help"),icon("fas fa-question-circle")),"The result to be extracted. Click for details"),'+ index:'),choices=c("dp","rdp","md","sd","oem","osd","params")),

                              pickerInput_fromtop(ns("dp_sig"),span(tiphelp_icon(actionLink(ns("dp_sig_help"),icon("fas fa-question-circle")),"Significance test for detecting dissimilarity values that differs significantly from those appearing in a random pattern. Click for details"),'+ sig'),choices=c("z","sd","sd2","tail1")),

                              numericInput(ns("dp_z"),span(tiphelp("The critical value for the significance of z-values"),"z:"), value=1.85,step=0.01),

                              pickerInput_fromtop(ns("dp_BPs"),span(tiphelp("Defines if the breakpoints should be chosen as those sample positions corresponding to the maximum dissimilarity in a sequence of significant values (max) or as those sample positions corresponding to the median position of the sequence (median). Defaults to BPs=max. If empty the breakpoints are not computed"),"BPs:"),choices=c("","max","median"), selected = "max"),
                              uiOutput(ns('dp_seq.sig')),


                              pickerInput_fromtop_live(inputId=ns("dp_palette"),
                                                       label = "Palette",NULL),
                              numericInput(ns("dp_cex"), "size",value=1,min=0.1,step=0.1),
                              colourpicker::colourInput(inputId=ns("dp_dcol"),
                                                        label = "diss col",
                                                        value="Grey"
                              ),
                              colourpicker::colourInput(inputId=ns("dp_scol"),
                                                        label = "sig col",
                                                        value="darkblue"
                              ),
                              colourpicker::colourInput(inputId=ns("dp_bcol"),
                                                        label = "bp col",
                                                        value="black"
                              ),

                              div(numericInput(ns("dp_bg"), "bg",value=0.5,min=0,max=1,step=0.05))



                            )
                          )
                   ),
                   column(8, class="mp0",
                          box_caret(
                            ns("box_9d"),title="Dissimilarity profile plot",
                            button_title =   actionLink(
                              ns('downp_dp'),span("Download",icon("fas fa-download"))),
                            div(plotOutput(ns("plot_dp")))
                          ))

          ),
          tabPanel("9.2.2. DP results", value="DP results",
                   div(uiOutput(ns("dp_view_dp"))),
                   uiOutput(ns("dp_extract")))
        )



      ),

      tabPanel(
        "9.3. pwRDA",

        box_caret(
          ns("box_setup5"),inline=F,
          color="#374061ff",
          title = "Piecewise Redundancy Analysis",
          div(style="height: 65px",
              div(style="display: flex;",class="setup_box picker-flex",



                  div(style="display: flex;",
                      div(tiphelp_icon(inline(tags$div("BP",class="trailab")),"Factor-Attribute column of the Y Datalist that defines the segments (e.g. the breakpoints saved in 9.2)")),
                      pickerInput_fromtop(ns('bp_column'), NULL,NULL)),
                  div(style="display: flex;;margin-right: 20px",
                      div(

                        tiphelp_icon(inline(tags$div("n.rand",class="trailab")),"Number of randomizations")),
                      div(class="half-drop",
                          numericInput(ns("pw_nrand"), NULL, value=99))),

                  div(style="display: flex;;margin-left: 20px",
                      div(tiphelp_icon(inline(tags$div("Results",class="trailab")),"Saved pwRDA results")),
                      div(style="display: flex",
                          pickerInput_fromtop(ns("pwRDA_models"),NULL, choices=NULL, options=shinyWidgets::pickerOptions(liveSearch =T)),

                      )),
                  actionButton(ns("delete_pwRDA_models"),icon("fas fa-trash-alt")),

              ),
              div( div(style="display: flex;",

                       div(id=ns("run_pwRDA_btn"),
                           class="save_changes",
                           actionButton(ns('run_pwRDA'),"RUN pwRDA >>",style="margin-top: 5px;margin-left: 0px;padding-left: 5px;padding-right: 5px")
                       )
                       ,
                       div(style="margin-top: 5px",
                           id=ns("save_pwRDA_btn"),class="save_changes",
                           actionButton(ns("save_pwRDA"),icon("fas fa-save"), style="button_active")
                       )

              ))

          )

        ),

        column(4,class="mp0",style="height:  calc(100vh - 200px);overflow: auto",
               id=ns("options_plot"),
               box_caret(
                 ns("box_8a"),title="General options",
                 color="#c3cc74ff",
                 div(

                   numericInput(ns('segrda_base_size') ,"Base size:",value=12),
                   pickerInput_fromtop(ns('segrda_theme') ,"Theme:",choices=c('theme_bw','theme_grey','theme_linedraw','theme_light','theme_minimal','theme_classic'),selected='theme_bw'),
                   textInput(ns('segrda_title') ,"Title:",value="Redundancy analysis")

                 )
               ),
               box_caret(ns("box_8axes"),title="Score Axes",
                         color="#c3cc74ff",
                         hide_content = T,
                         div(
                           numericInput(ns("segrda_expandX"),"Expand X Axis",value=0.1,step=0.05),
                           numericInput(ns("segrda_expandY"),"Expand Y Axis",value=0.1,step=0.05),
                           checkboxInput(ns('segrda_show_intercept') ,"Intercepts",value=T),
                           textInput(ns("xlab"), "xlab:", "RDA I"),
                           textInput(ns("ylab"), "ylab:", "RDA II"),
                           checkboxInput(ns("show_axis_explain"),"Show Explained Variance",T),
                           checkboxInput(ns("segrda_constr"),"Constrained",TRUE)

                         )
               ),

               box_caret(
                 ns("box_8b"),
                 color="#c3cc74ff",
                 title=span(style="display: inline-block",
                            class="checktitle",
                            tip="Display Predictor Scores as Points",
                            checkboxInput(ns("segrda_points") ,label =strong("Points"),T,width="150px")
                 ),
                 div(

                   div(
                     id=ns('segrda_points_out'),

                     pickerInput_fromtop_live(ns('segrda_points_palette') ,tiphelp5("Palette","Choose a gradient to represent colors based on the selected factor"),"turbo"),
                     div(id=ns("segrda_points_factor"),points_color_source$ui(ns("segrda_pcol"))),
                     pickerInput_fromtop(inputId = ns("segrda_points_shape"),
                                         label = "Shape:",
                                         choices = df_symbol$val,
                                         choicesOpt = list(content = df_symbol$img),
                                         selected=16,

                                         width = "100px"),
                     numericInput (ns('segrda_points_size') ,"Size:",value=2),
                     checkboxInput(ns("show_points_legend"),"Show legend",T),
                     textInput(ns("segrda_legend_points"),"Legend title:","")


                   )


                 )

               ),

               box_caret(
                 ns("box_8c"),
                 title=span(style="display: inline-block",
                            class="checktitle",
                            tip="Display Predictor Scores as Text",
                            checkboxInput(ns("segrda_text") ,label =strong("Text"),F,width="150px")
                 ),

                 color="#c3cc74ff",
                 div(

                   div(id=ns('segrda_text_out'),
                       pickerInput_fromtop_live(ns('segrda_text_palette') ,"Palette:","gray"),
                       pickerInput_fromtop_live(ns('segrda_text_factor') ,"Factor:",choices=NULL,selected=NULL),

                       numericInput(ns('segrda_text_size') ,"Size:",value=4),
                   ))
               ),

               box_caret(
                 ns("box_8d"),
                 color="#c3cc74ff",
                 title=span(style="display: inline-block",
                            class="checktitle",
                            tip=NULL,
                            checkboxInput(ns("segrda_biplot") ,label =strong("Predictor Scores"),T,width="200px")
                 ),
                 div(
                   div(
                     id=ns('segrda_biplot_out'),
                     numericInput(ns('segrda_biplot_n') ,tiphelp5("Number of Variables", "Set the number of variables to display"),value=10, min=1),
                     div(colourpicker::colourInput(ns('segrda_biplot_color') ,"Text Color",value="blue","background")),
                     div(colourpicker::colourInput(ns('segrda_biplot_arrow_color') ,"Arrow Color",value="blue","background")),

                     numericInput(ns('segrda_biplot_size') ,"Text Size",value=4)

                   )
                 )

               ),
               box_caret(
                 ns("box_8e"),
                 color="#c3cc74ff",
                 title=span(style="display: inline-block",
                            class="checktitle",
                            tip=NULL,
                            checkboxInput(ns("segrda_species") ,label =strong("Response Scores"),T,width="200px")
                 ),
                 div(
                   div(
                     id=ns("segrda_species_out"),
                     div(
                       colourpicker::colourInput(ns('segrda_species_color') ,"Colour:",value="red","background")
                     ),
                     pickerInput_fromtop(ns('segrda_species_plot') ,"Display:",choices=c("points","text")),
                     pickerInput_fromtop(inputId = ns("segrda_species_shape"),
                                         label = "Shape:",
                                         choices = df_symbol$val,
                                         choicesOpt = list(content = df_symbol$img),
                                         selected=df_symbol$val[8],

                                         width = "100px"),
                     numericInput(ns('segrda_species_n') ,"sp number:",value=10),

                     numericInput(ns('segrda_species_size') ,"Size:",value=2),
                     checkboxInput(ns("show_response_legend"),"Show legend",T),
                     textInput(ns("segrda_legend_response"),"Legend title:","Response")
                   )
                 ))

        ),
        column(4,class="mp0",id=ns("options_summary"),
               box_caret(ns("box_9k"),
                         title="Options",
                         color="#c3cc74ff",
                         div(

                           div(
                             pickerInput_fromtop(ns("disegrda_sp_summ"),"Results:",choices=c('Summary stats',"Importance (all axes)"='Importance (unconstrained)',"Importance (constrained axes)"="Importance (constrained)",'Variable scores','Observation scores','Linear constraints','Biplot'))),
                           numericInput(ns("segrda_axes"),"Axes", value=2),

                           div(tiphelp_icon(downloadLink(ns('downmodel_segrda'),span("Download model"), style="button_active"),"Download model as .rds file"))

                         )

               )),
        column(
          8,class="mp0",
          box_caret(ns("box_9j"),

                    title="pwRDA Plot",
                    button_title = div(
                      actionLink(ns('segrda_downp'),span("Download Plot",icon("fas fa-download"))),div(tiphelp_icon(actionLink(ns('downcenter_segrda'),span("Download",icon("fas fa-table"))),"Download selected results"))
                    ),
                    button_title2=radioGroupButtons(ns("segrda_results"),NULL,c("Plot"="plot","Summary"="summary")),
                    tabsetPanel(
                      id=ns("segrda_view"),
                      type="hidden",

                      tabPanel(
                        "9.3.1. Plot", value="plot",
                        div(uiOutput(ns("segrda_plot")))

                      ),
                      tabPanel("9.3.2. Summary", value="summary",
                               div(uiOutput(ns("segrda_print")))

                      )

                    )


          )


        )



      )
    )

  )
}
desctools_tab9$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    box_caret_server("box_setup4")
    box_caret_server("box_setup5")
    desc_help<-function(title,...){
      showModal(modalDialog(title=title,easyClose=TRUE,footer=modalButton("Close"),size="l",
                            div(style="line-height: 1.45; font-size: 13px;",...)))
    }
    observeEvent(input$segrda_help,{
      desc_help(
        "segRDA (piecewise RDA)",
        p("Along a gradient (a transect, a depth or time series, or an environmental gradient), communities often change in steps rather than smoothly. segRDA (Vieira et al. 2019, segRDA package) finds where these steps (",strong("breakpoints"),") are and fits a separate RDA to each segment, to show how the relationship between the responses (Y, left, e.g. species) and the explanatory variables (X, right) changes along the gradient."),
        h4("Steps"),
        tags$ol(
          tags$li(strong("9.1 Split moving window (SMW). "),"The observations are ordered along the gradient (by an axis of the RDA, unless they are already ordered). A window of w consecutive observations slides along them; at each position the dissimilarity between the two halves of the window is computed. Peaks mark discontinuities. Several window sizes are used because the result depends on w."),
          tags$li(strong("9.2 Dissimilarity profile (DP). "),"The dissimilarity at each position compared with randomisations of the data (z-scores). Significant peaks define the breakpoints, which can be saved as a factor."),
          tags$li(strong("9.3 pwRDA. "),"An RDA fitted with the segments defined by the breakpoints, compared with a single RDA for the whole gradient and tested with randomisations.")
        )
      )
    })
    box_caret_server("box_8a")
    box_caret_server("box_8b")
    box_caret_server("box_8c")
    box_caret_server("box_8d")
    box_caret_server("box_8e")

    box_caret_server("box_8axes",hide_content = T)
    box_caret_server("box_9f")
    box_caret_server("box_9g")
    box_caret_server("box_9h")
    box_caret_server("box_9i")
    box_caret_server("box_9j")
    box_caret_server("box_9k")
    box_caret_server("box_9l")
    ns<-session$ns
    observeEvent(input$ord_results,{
      updateTabsetPanel(session,'smw_panels',selected=input$ord_results)
      shinyjs::toggle('downp_matrixplot',condition=input$ord_results=="swm_1")
      shinyjs::toggle('downp_windowpool',condition=input$ord_results=="swm_2")
    })


    observeEvent(input$segrda_results,{
      updateTabsetPanel(session,'segrda_view',selected=input$segrda_results)
    })

    observe({
      shinyjs::toggle('options_plot',condition=input$segrda_results=="plot")
      shinyjs::toggle('options_summary',condition=input$segrda_results=="summary")
      shinyjs::toggle('segrda_downp',condition=input$segrda_results=="plot")
      shinyjs::toggle('downcenter_segrda',condition=input$segrda_results=="summary")
    })



    ns<-session$ns

    getdata_descX<-reactive({
      req(input$segrda_Y)
      vals$saved_data[[input$segrda_Y]]
    })
    get_segrdaX<-reactive({
      req(input$segrda_X)
      vals$saved_data[[input$segrda_X]]
    })


    observeEvent(get_segrdaX(),{
      updateNumericInput(session,'segrda_species_n',   value=ncol(get_segrdaX()))
    })

    observe({
      shinyjs::toggle('segrda_points_out',condition = isTRUE(input$segrda_points))
      shinyjs::toggle('segrda_text_out',condition = isTRUE(input$segrda_text))
      shinyjs::toggle("segrda_biplot_out",condition = isTRUE(input$segrda_biplot))
      shinyjs::toggle("segrda_species_out",condition = isTRUE(input$segrda_species))

    })

    observeEvent(attr(get_segrdaX(),"factors"),{
      choices=colnames(attr(get_segrdaX(),"factors"))
      selected<-get_selected_from_choices(vals$cur_segrda_text_factor,choices)
      updatePickerInput(session,'segrda_text_factor',choices=choices,selected=selected)
      selected=get_selected_from_choices(vals$cur_segrda_points_factor,choices)
      updatePickerInput(session,'segrda_points_factor',choices=rev(choices),selected=selected)

    })

    observeEvent(vals$newcolhabs,{
      choices =vals$colors_img$val
      choicesOpt = list(content =     vals$colors_img$img)

      selected<-get_selected_from_choices(vals$cur_rda_args$cur_rda_text_palette,vals$colors_img$val)

      updatePickerInput(session,'segrda_text_palette', choices=choices,choicesOpt=choicesOpt,selected=selected)
      selected<-get_selected_from_choices(vals$cur_rda_args$cur_rda_points_palette,vals$colors_img$val)
      updatePickerInput(session,'segrda_points_palette', choices=choices,choicesOpt=choicesOpt,selected=selected)

    })


    pwmodels<-reactive({
      req(input$segrda_X)
      names(attr(vals$saved_data[[input$segrda_X]],"pwRDA"))
    })
    matrixplot<-reactive({
      req(isTRUE(input$segrda_ord))
      sim1o<-getord()

      mybreaks<-vals$window_pool

      xo<-sim1o$xo ## ordered explanatory matrix.
      yo<-sim1o$yo ## ordered community matrix (untransformed).
      x<-sim1o$y

      x<-apply(x,1,rev)
      yo<-apply(yo,1,rev)

      par(mfrow = c(1, 2), mgp = c(1, 1, 0), cex = 0.9)
      raster::image(raster::raster(as.matrix(x)), main = "Original response data", col = topo.colors(100), axes = F,

                    xlab = "Observations", ylab = "Variable values")
      # abline(v=scales::rescale(mybreaks,c(0,1)), col="red")


      raster::image(raster::raster(as.matrix(yo)), main = "Ordered response data", col = topo.colors(100), axes = F,
                    xlab = "Observations", ylab = "Variable values")
      #abline(v=scales::rescale(mybreaks,c(0,1)), col="red")
      res<-recordPlot()
      res
    })
    output$ordplot_matrix<-renderPlot({
      req(input$segrda_X)
      req(input$segrda_Y)
      validate(need(length(vals$saved_data)>1, "This functionality requires at least two datalist as explanatory and response data."))
      validate(need(!anyNA(vals$saved_data[[input$segrda_X]]), "Missing values (Datalist Y) not allowed"))

      validate(need(!anyNA(vals$saved_data[[input$segrda_Y]]), "Missing values (Datalist X) not allowed"))
      matrixplot()


    })
    saved_data_names<-reactiveVal()
    pw_icon<-base64enc::dataURI(file = "inst/www/pwrda_icon.png", mime = "image/png")
    smw_icon<-base64enc::dataURI(file = "inst/www/smw_icon.png", mime = "image/png")
    symbols<-c("pch1","pch2","pch3","pch4",'pch5','pch6','pch7',"pch8")
    df_symbol<-data.frame(
      val = c(16,15,17,18,8,1,5,3)
    )
    for(i in 1:length(symbols))
    {
      symbol1<-base64enc::dataURI(file = paste0('inst/www/pch',i,".png"), mime = "image/png")

      df_symbol$img[i]<- sprintf(paste0(img(src = symbol1, width = '10')))}





    bag_smw<-reactiveValues(df=F)

    observeEvent(input$segrda_points_factor,{
      vals$cur_segrda_points_factor<-input$segrda_points_factor
    })





    observeEvent(vals$segrda_model$rda.pw,{
      req(vals$segrda_model$rda.pw)
      r2<-data.frame(vegan::RsquareAdj(vals$segrda_model$rda.pw))[1]
      updateTextInput(session,"segrda_title",value=paste0("segrda(R²=",round(r2,3),")"))
    })



    segrda_points_color<-points_color_source$server("segrda_pcol",vals,reactive(get_segrdaX()))
    segrda_points_factor<-reactive({
      req(length(input$segrda_points)>0)
      if(isTRUE(input$segrda_points)){
        segrda_points_color()
      } else{NULL}

    })
    segrda_text_factor<-reactive({
      req(length(input$segrda_text)>0)
      if(isTRUE(input$segrda_text)){
        req(input$segrda_text_factor)
        data<-vals$saved_data[[input$segrda_X]]
        factors<-attr(data,"factors")
        factors[rownames(data),input$segrda_text_factor, drop=F]
      } else{ NULL}

    })

    get_segrda_ggplot<-reactive({
      req(input$segrda_X)
      req(input$pwRDA_models)
      all_models<-attr(vals$saved_data[[input$segrda_X]],"pwRDA")
      # input$pwRDA_models<-1
      req(length(all_models)>0)
      pwRDA_model<-all_models[[input$pwRDA_models]]
      req(length(pwRDA_model$rda.pw)>0)

      text_palette<-input$segrda_text_palette
      points_palette<-input$segrda_points_palette

      points_factor=segrda_points_factor()
      text_factor=segrda_text_factor()

      text_factor<-text_factor[rownames(vegan::scores(pwRDA_model$rda.pw)$sites),,drop=F]
      points_factor<-points_factor[rownames(vegan::scores(pwRDA_model$rda.pw)$sites),,drop=F]

      if(is.null(text_palette)){text_palette<-"black"}
      if(is.null(points_palette)){points_palette<-"black"}
      req(length(input$segrda_show_intercept)>0)
      args<-list(
        model=pwRDA_model$rda.pw,
        points_factor=points_factor,
        points_palette=vals$newcolhabs[[points_palette]],
        points_shape=as.numeric(input$segrda_points_shape),
        points_size=input$segrda_points_size,
        text_factor=text_factor,
        text_palette=vals$newcolhabs[[text_palette]],
        text_size=input$segrda_text_size,
        biplot_n=input$segrda_biplot_n,

        biplot_size=input$segrda_biplot_size,
        biplot_color=input$segrda_biplot_color,
        biplot_arrow_color=input$segrda_biplot_arrow_color,
        species_n=input$segrda_species_n,

        species_plot=input$segrda_species_plot,
        species_size=input$segrda_species_size,
        species_shape=as.numeric(input$segrda_species_shape),
        species_color=input$segrda_species_color,
        base_size=input$segrda_base_size,
        theme=input$segrda_theme,
        title=input$segrda_title,
        show_intercept=input$segrda_show_intercept,
        constr=input$segrda_constr,
        points=input$segrda_points,
        text=input$segrda_text,
        biplot=input$segrda_biplot,
        species=input$segrda_species,
        expandX=input$segrda_expandX,
        expandY=input$segrda_expandY,
        legend_points=input$segrda_legend_points,
        legend_response=input$segrda_legend_response,
        show_points_legend=input$show_points_legend,
        show_response_legend=input$show_response_legend,
        xlab=input$xlab,
        ylab=input$ylab,
        show_axis_explain=input$show_axis_explain


      )


    })
    output$segrda_plot<-renderUI({
      req(input$segrda_X)
      req(input$segrda_Y)
      validate(need(length(vals$saved_data)>1, "This functionality requires at least two datalist as explanatory and response data."))

      validate(need(!anyNA(vals$saved_data[[input$segrda_X]]), "Missing values (Datalist Y) not allowed"))

      validate(need(!anyNA(vals$saved_data[[input$segrda_Y]]), "Missing values (Datalist X) not allowed"))

      args<-get_segrda_ggplot()
      renderPlot({
        vals$seg_rda_plot<-do.call(ggrda,args)
        vals$seg_rda_plot
      })
    })
    getgrad_col<-reactive({
      res<-lapply(vals$newcolhabs, function(x) x(2))
      res1<-unlist(lapply(res, function(x) x[1]==x[2]))
      grad<-names(res1[res1==F])
      pic<-which(vals$colors_img$val%in%grad)
      pic
    })
    output$save_breakpoints<-renderUI({
      if(is.null(vals$bag_smw)){
        class="novo"
      } else{ class="save_changes_nice"}

      if(!isFALSE(vals$splitBP)){
        if(!any(unlist(lapply(attr(vals$saved_data[[input$segrda_X]],"factors"), function (x) identical(x,as.vector(vals$splitBP)))))){
          shinyBS::popify(
            div(class=class,id=ns("save_changes_nice_bp"),
                shinyBS::bsButton(ns('tools_saveBP'),icon("fas fa-save"),style='save_button')
            ),"Save breakpoints from DP",
            "this action divides the observations according to the breakpoints and assigns a factor to each split"
          )

        }
      }

    })
    output$databank_storage<-renderUI({

      div(
        column(12,
               div(strong("action:"),em("*",vals$hand_save,style="color: SeaGreen")),
               div(vals$hand_save2,style="color: gray"),
               div(vals$hand_save3))

      )
    })
    output$save_confirm<-renderUI({
      actionButton(ns("data_confirm"),strong("confirm"))
    })
    output$ord_sure<-renderUI({
      req(isFALSE(input$segrda_ord))
      div(style='white-space: normal;',
          strong("Warning:", style="color: SeaGreen"),"Make sure both X and Y are previously ordered")
    })
    output$run_smw<-renderUI({
      div(style="margin-left: 20px",
          class="go_smw_btn save_changes_nice",
          actionButton(ns("go_smw"),strong( img(src=smw_icon,height='20',width='20'),"run SMW"), style="button_active")
      )
    })
    get_windows<-eventReactive(input$segrda_X,{

      data<-vals$saved_data[[input$segrda_X]]
      req(nrow(data)>0)
      w<-1:(nrow(data)/2)
      w<-  w[which(( w %% 2) == 0)]
      w<-round(seq(10,w[length(w)], length.out=5))
      w[which(( w %% 2) != 0)]<-w[which(( w %% 2) != 0)]+1
      w
    })
    is.even<-function(x){ x %% 2 == 0}
    getpool<-reactive({
      mybreaks<-NULL
      req(input$segrda_X)
      req(length(input$custom_windows)>0)
      req(!is.na(input$custom_windows))
      mybreaks<-as.numeric(unlist(strsplit(input$custom_windows,",")))
      data<-vals$saved_data[[input$segrda_X]]
      cond0<-length(mybreaks)>0
      validate(need(cond0,"The windows vector is empty"))
      cond1<-sum(sapply(mybreaks,is.even))==length(mybreaks)
      cond2<-min(mybreaks)>=2
      cond2_res<-paste("The maximum window size cannot exceed the number of observations:", nrow(data))
      validate(need(cond1,"Window sizes must be even"))
      validate(need(cond2,"The minimum allowed size of the windows is 2"))
      validate(need(max(mybreaks)<=nrow(data),cond2_res))
      mybreaks

    })
    output$down_we_out<-renderUI({
      req(length(vals$smw_dp)>0)
      tiphelp_icon(
        actionLink(
          ns('downp_we'),span("Download",icon("fas fa-download")), style="button_active"
        ),
        "Download plot"
      )
    })
    windowpoolplot<-reactive({

      if(length(vals$window_pool)>1){w.effect=TRUE
      main="Window size effect"} else{w.effect=F
      main="Dissimilary Profile"}
      #saveRDS(vals$smw_dp,"smw_dp.rds")

      suppressWarnings(plot( vals$smw_dp, w.effect =w.effect  , main=main))
      res<-recordPlot()
      res
    })
    output$poolplot<-renderPlot({
      getpool()
      validate(need(!is.null(vals$window_pool),"The window pool is empty. Use the arrow button to include the window sizes"))
      validate(need(length(vals$smw_dp)>0,"Please click 'run SMW' button"))

      windowpoolplot()




    })
    max_seq<-reactive({
      req(DP_smw())
      validate(need(any(DP_smw()[,5]!='ns'),"DP without any significant dissimilarity value: no breakpoint could be determined."))

      df<-DP_smw()[,c(1,5)]
      colnames(df)<-c("a","b")
      new=transform(df, Counter = ave(a, rleid(b), FUN = seq_along))
      max_seq<-max(new[new[,2]=="*",3])
      attr(max_seq,"min")<-if(max_seq!=1){
        min( new[new[,2]=="*",3][new[new[,2]=="*",3]!=1])} else{
          min(new[new[,2]=="*",3])
        }



      vals$max_seq<-max_seq
    })
    output$dp_seq.sig<-renderUI({
      numericInput(ns("dp_seq.sig"),span(tiphelp("The maximum length of consecutive, significant values of dissimilarity that will be considered in defining the community breakpoints"),"seq.sig:"), value=3,step=1, min=1)
    })

    output$plot_dp<-renderPlot({
      validate(need(length(vals$saved_data)>1, "This functionality requires at least two datalist as explanatory and response data."))
      req(input$dp_seq.sig)
      req(input$dp_cex)
      req(input$dp_BPs)
      max_seq<-max_seq()
      validate(need(input$dp_seq.sig<=max_seq,paste(
        "DP shows '", sum(DP_smw()[,5]!="ns"),"' significant dissimilarity values but no breakpoint could be determined for seq.sig='",input$dp_seq.sig,"The maximum value for this input must be","max_seq"
      )))
      smw<- vals$smw_dp
      getDP()
      dp_BPs<-if(input$dp_BPs==""){NULL} else{input$dp_BPs}
      dp_w<-if(input$dp_w=="average"){NULL} else{as.numeric(input$dp_w)}
      par(cex=input$dp_cex)
      suppressWarnings(
        suppressMessages(
          plot(smw,w=dp_w, sig=input$dp_sig, z=input$dp_z,   BPs=dp_BPs,
               seq.sig=input$dp_seq.sig, bg= getcolhabs(vals$newcolhabs,input$dp_palette,nlevels(as.factor(vals$splitBP[,1]))),bg_alpha=input$dp_bg,cols=c(input$dp_dcol,input$dp_scol,input$dp_bcol))
        )
      )


      vals$plot_dp<-recordPlot()
    })
    output$dp_extract<-renderUI({

      dp<-getDP()
      div(class="half-drop-inline",
          renderTable(dp)
      )

    })
    output$dp_view_dp<-renderUI({

      tiphelp_icon(
        actionLink(
          ns('downcenter_dp_smw'),span("Download",icon("fas fa-table")), style="button_active"
        ),
        "Download DP results"
      )
    })
    get_breaks_from_factor<-reactive({
      x<-vals$saved_data[[input$segrda_X]]
      y<-vals$saved_data[[input$segrda_Y]]
      req(input$bp_column%in%colnames(attr(x,"factors")))
      # X and Y matched by observation ID (Y may be a subset or in another order); observations
      # without a class are left out
      fac<-attr(x,"factors")[rownames(x),input$bp_column]
      ids<-rownames(x)[rownames(x)%in%rownames(y)&!is.na(fac)]
      validate(need(length(ids)>2,"X and Y need observations in common (same IDs) with a class in the chosen factor."))
      # classes without observations would hide a break (codes jumping by 2)
      bp<-droplevels(as.factor(attr(x,"factors")[ids,input$bp_column]))
      x<-x[ids,,drop=F]
      y<-y[ids,,drop=F]
      xord<-x[order(as.numeric(bp)),,drop=F]
      yord<-y[order(as.numeric(bp)),,drop=F]
      breaks<-bp[order(as.numeric(bp))]
      breaks<-which(diff(as.numeric(breaks))==1)
      pw_in<-list(
        breaks=breaks,
        xord=xord,
        yord=yord
      )
    })
    choices_bp_column<-reactive({
      req(input$segrda_X)
      x<-attr(vals$saved_data[[input$segrda_X]],"factors")
      colnames(x)
    })
    output$user_bp<-renderPrint(vals$bag_user_bp)
    output$getDP<-renderPrint({
      req(!isFALSE(vals$splitBP))
      suppressWarnings(segRDA::bp(getDP()))})
    lenght_ok<-function(x){
      length(x)>0
    }
    output$downmodel_segrda<-{
      downloadHandler(
        filename = function() {
          paste0("pwRDA","_", Sys.Date(),".rds")
        }, content = function(file) {
          model<-attr(vals$saved_data[[input$segrda_X]],"pwRDA")[[input$pwRDA_models]]
          saveRDS(model,file)
        })

    }
    output$segrda_print<-renderPrint({
      # Summary before the pwRDA was run: no model yet ("argument n missing" in RsquareAdj)
      req(vals$segrda_model$rda.pw)
      div(
        div(

          renderPrint(data.frame(vegan::RsquareAdj(vals$segrda_model$rda.pw,scrollY = NULL)))
        ),
        renderPrint(segrda_summary())
      )

    })
    DP_smw<-reactive({
      try({

        req(input$dp_BPs)

        req(vals$smw_dp)
        # savereac()
        smw<- vals$smw_dp

        dp_BPs<-if(input$dp_BPs==""){NULL} else{input$dp_BPs}
        dp_w<-if(input$dp_w=="average"){NULL} else{as.numeric(input$dp_w)}
        res<-suppressWarnings(
          suppressMessages(
            segRDA::extract(smw,w=dp_w,
                            index=input$dp_index,
                            sig=input$dp_sig,
                            z=input$dp_z,
                            BPs=dp_BPs,
                            seq.sig=input$dp_seq.sig)
          )
        )
        vals$dp_smw<-res
        vals$dp_smw

      },silent=TRUE)
    })
    getDP<-reactive({
      req(length(input$dp_BPs)>0)
      req(length(input$dp_w)>0)
      smw<- vals$smw_dp
      dp_BPs<-if(input$dp_BPs==""){NULL} else{input$dp_BPs}
      dp_w<-if(input$dp_w=="average"){NULL} else{as.numeric(input$dp_w)}
      dp<-DP_smw()
      req(ncol(dp)>1)
      colnames(dp)[2]<-"SampleID"

      sim1o<-getord()
      yo<-data.frame(sim1o$yo)
      bps<-suppressWarnings(segRDA::bp(dp))

      to_split<-c(1,rep(1:(length(bps)+1),
                        diff(c(1,bps, nrow(yo)))))
      splits<-lapply(split(yo,to_split),function(x) rownames(x))
      data_empty<-data.frame(attr(vals$saved_data[[input$segrda_X]],"factors")[,1,drop=F])
      data_empty[,1]<-as.numeric(data_empty[,1])
      for(i in 1:length(splits)){
        data_empty[splits[[i]],1]<-i
      }


      vals$splitBP<- data_empty
      dp
    })
    observeEvent(list(input$segrda_X,
                      input$segrda_X,
                      input$axis_ord_segrda,
                      input$segrda_scale),{
                        shinyjs::addClass('segrda_ord_run_btn',"save_changes")
                      })




    observe({
      shinyjs::toggle('ord_out',condition=length(names(getord()))>0)
    })
    # response (segrda_X) and explanatory (segrda_Y) Datalists must be compatible
    segrda_xy<-reactive({
      req(input$segrda_X%in%names(vals$saved_data),input$segrda_Y%in%names(vals$saved_data))
      desc_xy_issues(vals$saved_data[[input$segrda_X]],vals$saved_data[[input$segrda_Y]],input$segrda_X,input$segrda_Y)
    })
    output$segrda_xy_check<-renderUI({
      desc_xy_issues_ui(segrda_xy())
    })
    segrda_xy_blocked<-function(step){
      if(!length(segrda_xy()$block)) return(FALSE)
      showNotification(paste(step,"was not run.",paste(segrda_xy()$block,collapse=" ")),type="error",duration=10)
      TRUE
    }
    getord<-eventReactive(input$segrda_ord_run,ignoreInit = T,{
      validate(need(!length(segrda_xy()$block),paste(segrda_xy()$block,collapse=" ")))
      shinyjs::removeClass('segrda_ord_run_btn',"save_changes")
      req(input$segrda_Y)
      req(input$segrda_X)
      req(input$axis_ord_segrda)
      x<-as.matrix(vals$saved_data[[input$segrda_X]])
      colnames(x)<-colnames(vals$saved_data[[input$segrda_X]])
      y<-na.omit(as.matrix(vals$saved_data[[input$segrda_Y]][rownames(x),,drop=F]))
      colnames(y)<-colnames(vals$saved_data[[input$segrda_Y]])
      x<-na.omit(x[rownames(y),,drop=F])
      # observations complete in both Datalists
      ids<-intersect(rownames(x),rownames(y))
      validate(need(length(ids)>2,"Too few observations without missing values in both Datalists."))
      x<-x[ids,,drop=F]
      y<-y[ids,,drop=F]
      if(isTRUE(input$segrda_ord)){
        sim1o<-try(segRDA::OrdData(x=y,y=x, axis=input$axis_ord_segrda,scale=input$segrda_scale),silent=TRUE)
        validate(need(!inherits(sim1o,"try-error"),paste("The ordination failed:",sim1o[1])))} else{
          sim1o<-list()
          sim1o$xo<-y
          sim1o$yo<-x
        }
      sim1o

    })
    save_bpfac<-reactive({
      vals$bagbp0<-vals$bagbp0+1
      dp<-getDP()
      newfac<-vals$splitBP
      factors<-attr(vals$saved_data[[input$segrda_X]],"factors")

      if(input$hand_save=="create") {
        attr(vals$saved_data[[input$segrda_X]],"factors")[rownames(vals$splitBP),input$newdatalist]<-as.factor(vals$splitBP[,1])
      } else{
        attr(vals$saved_data[[input$segrda_X]],"factors")[rownames(vals$splitBP),input$over_datalist]<-as.factor(vals$splitBP[,1])
      }

      vals$bag_smw<-NULL

    })
    segrda_summary<-reactive({
      req(input$disegrda_sp_summ)
      m<-vals$segrda_model$rda.pw
      axes<-max(1,input$segrda_axes%||%2)
      # scores are taken with vegan::scores (vegan >= 2.7 no longer returns them in summary(), and
      # the four score tables came out empty), as in the RDA tab
      sc<-function(display){
        n<-if(display%in%c("species","sites")) m$CCA$rank+m$CA$rank else m$CCA$rank
        vegan::scores(m,choices=seq_len(max(1,min(axes,n))),display=display)
      }
      res<-switch(input$disegrda_sp_summ,
                  "Summary stats"= vals$segrda_model$summ,
                  "Variable scores"=sc("species"),
                  "Observation scores"=sc("sites"),
                  "Linear constraints"=sc("lc"),
                  "Biplot"=sc("bp"),

                  "Importance (unconstrained)"=summary(m)$cont$importance,
                  "Importance (constrained)"=summary(m)$concont$importance

      )
      vals$segrda_summary<-if(identical(input$disegrda_sp_summ,"Summary stats")) res else res[,seq_len(min(axes,ncol(res))),drop=FALSE]
      vals$segrda_summary

    })
    save_pwRDA<-reactive({
      attr(vals$saved_data[[input$segrda_X]],"pwRDA")[[input$newdatalist]]<-vals$segrda_model
      attr(vals$saved_data[[input$segrda_X]],"pwRDA")[["pwRDA (unsaved)"]]<-NULL
      updatePickerInput(session,'pwRDA_models', selected=input$newdatalist)
      vals$bag_pw<-NULL
    })
    savereac<-reactive({
      tosave<-isolate(reactiveValuesToList(vals))
      tosave<-tosave[-which(names(vals)%in%c("saved_data","newcolhabs",'colors_img'))]
      tosave<-tosave[-which(unlist(lapply(tosave,function(x) object.size(x)))>1000)]
      tosave$saved_data<-vals$saved_data
      tosave$newcolhabs<-vals$newcolhabs
      tosave$colors_img<-vals$colors_img


      saveRDS(tosave,"savepoint.rds")
      saveRDS(reactiveValuesToList(input),"input.rds")
      beepr::beep()
    })
    data_overwritte<-reactiveValues(df=F)
    data_store<-reactiveValues(df=F)
    newname<-reactiveValues(df=0)
    get_newname<-reactive({
      req(!is.null(vals$hand_save))
      newname$df<-switch(
        vals$hand_save,
        "Create Datalist: Niche results"={name_niche()},
        "Create factor using breakpoints from the dissimilarity profile"= {paste0("BP_",nlevels(as.factor(vals$splitBP[,1])))},
        "Save pwRDA model in"={bag_pwrda()}
      )})
    bag_pwrda<-reactive({
      name_models<-names(attr(vals$saved_data[[input$segrda_X]],"pwRDA"))
      newname<-paste0(input$segrda_X,"~",input$segrda_Y,"[factor:",input$bp_column,"]")
      name_models<-make.unique(c(name_models,newname))
      name_models<-name_models[length(name_models)]
      name_models

    })
    output$data_create<-renderUI({
      req(newname$df!=0)
      data_store$df<-F
      req(input$hand_save=="create")
      res<-textInput(ns("newdatalist"), NULL, newname$df, width="350px")
      data_store$df<-T
      inline(res)
    })
    module_desctools<-function() {
      ns<-session$ns
      modalDialog(
        uiOutput(ns("databank_storage")),
        title=strong(icon("fas fa-save"),'Save'),
        footer=column(12,
                      fluidRow(modalButton(strong("cancel")),
                               inline(uiOutput(ns("save_confirm")))
                      )
        ),

        easyClose = T
      )

    }
    output$databank_storage<-renderUI({
      req(!is.null(vals$hand_save))
      newname$df<-0
      get_newname()
      div(
        column(12,
               div(strong("action:"),em("*",vals$hand_save,style="color: SeaGreen")),
               div(vals$hand_save2,style="color: gray"),
               div(vals$hand_save3)),
        column(12,style="margin-top: 20px",
               radioButtons(ns("hand_save"),NULL,
                            choiceNames= list(div(style="height: 40px",span("Create", style="margin-right: 15px"), inline(uiOutput(ns("data_create")))),
                                              div(style="height: 40px",span("Overwrite", style="margin-right: 15px"), inline(uiOutput(ns("data_over"))))),
                            choiceValues=list('create',"over"), width="800px")
        )


      )
    })
    output$save_confirm<-renderUI({
      req(isTRUE(data_store$df)|isTRUE(data_overwritte$df))
      actionButton(ns("data_confirm"),strong("confirm"))
    })

    output$data_over<-renderUI({
      data_overwritte$df<-F
      data<-get_segrdaX()
      choices<-c(names(vals$saved_data))
      if(vals$hand_save=="Create factor using breakpoints from the dissimilarity profile"){choices<-colnames(attr(data,"factors"))}
      req(input$hand_save=="over")
      res<-pickerInput_fromtop(ns("over_datalist"), NULL,choices, width="350px",options=shinyWidgets::pickerOptions(liveSearch=T))
      data_overwritte$df<-T
      inline(res)
    })

    observeEvent(pwmodels(),{

      choices<-names(attr(vals$saved_data[[input$segrda_X]],"pwRDA"))
      updatePickerInput(session ,'pwRDA_models',choices=choices )
    })

    observeEvent(input$bp_column,{
      vals$cur_bp_column<-input$bp_column
    })
    observeEvent(choices_bp_column(),{
      choices=choices_bp_column()
      selected=get_selected_from_choices(vals$cur_bp_column,choices)
      updatePickerInput(session ,'bp_column',choices=choices,selected= selected)
    })

    observe({
      if(is.null(vals$segrda_Y)){
        if(length(vals$saved_data)>1){
          vals$segrda_Y<-names(vals$saved_data)[2]
        } else{
          vals$segrda_Y<-names(vals$saved_data)[1]
        }
      }
      if(is.null(vals$segrda_X)){
        vals$segrda_X<-names(vals$saved_data)[1]
      }

    })
    observeEvent(saved_data_names(),{
      choices=names(vals$saved_data)
      selected_y=get_selected_from_choices(vals$segrda_Y,choices)
      selected_x=get_selected_from_choices(vals$segrda_X,choices)
      updatePickerInput(session,'segrda_Y',choices=choices,selected=selected_y)
      updatePickerInput(session,'segrda_X',choices=choices,selected=selected_x)
    })
    observeEvent(input$segrda_Y,{
      vals$segrda_Y<-input$segrda_Y
    })
    observeEvent(input$segrda_X,{
      vals$segrda_X<-input$segrda_X
    })
    observeEvent(ignoreInit = T,input$save_teste,{
      saveRDS(reactiveValuesToList(vals),"savepoint.rds")
      saveRDS(reactiveValuesToList(input),"input.rds")
      beepr::beep()

    })
    observeEvent(ignoreInit = T,input$segrda_Y,{
      vals$corplot<-NULL
    })
    observeEvent(input$summ_options,{
      vals$summ_options<-input$summ_options
    })
    observeEvent(ignoreInit = T,input$cextext,{
      vals$cextext<-input$cextext
    })
    observeEvent(input$go_smw,{
      shinyjs::removeCssClass(selector=".go_smw_btn",class="save_changes_nice")
    })
    observeEvent(list(input$segrda_X,
                      input$segrda_Y,
                      input$segrda_scale,
                      input$segrda_ord,
                      input$axis_ord_segrda,
                      input$custom_windows,
                      input$smw_dist,
                      input$smw_rand,
                      input$smw_nrand,
                      input$smw_seed),ignoreInit = T, {
                        shinyjs::addCssClass(selector=".go_smw_btn",class="save_changes_nice")
                      })
    observeEvent(ignoreInit = T,input$downp_windowpool,{
      req(windowpoolplot())
      vals$hand_plot<-"generic_replay"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(windowpoolplot())

      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Window size effect plot", name_c="winsize_plot",  datalist_name=attr(getdata_descX(),"datalist"))
    })
    observeEvent(vals$newcolhabs,{
      choices =vals$colors_img$val[getgrad_col()]
      choicesOpt = list(content =     vals$colors_img$img[getgrad_col()])
      updatePickerInput(session,'dp_palette', choices=choices,choicesOpt=choicesOpt)
    })
    observeEvent(ignoreInit = T,input$dp_view,
                 vals$dp_view<-input$dp_view)
    observeEvent(ignoreInit = T,input$segrda_X,{
      x<-attr(vals$saved_data[[input$segrda_X]],"factors")
    })
    observeEvent(ignoreInit = T,input$bp_column,
                 vals$bp_column<-input$bp_column)
    observeEvent(input$run_pwRDA,{
      if(segrda_xy_blocked("pwRDA")) return(NULL)
      validate(need(!anyNA(vals$saved_data[[input$segrda_X]]), "Missing values (Datalist Y) not allowed"))

      validate(need(!anyNA(vals$saved_data[[input$segrda_Y]]), "Missing values (Datalist X) not allowed"))

      shinyjs::removeCssClass(selector=".run_pwRDA_button",class="save_changes_nice")
    })
    observeEvent(ignoreInit = T,
                 list(
                   input$segrda_X,
                   input$segrda_Y,
                   input$bp_column,
                   input$pw_nrand
                 ),{
                   req(input$segrda_X)
                   req(input$segrda_Y)
                   req(input$bp_column)
                   req(input$pw_nrand)
                   req(input$pwRDA_models)
                   shinyjs::addCssClass(selector=".run_pwRDA_button",class="save_changes_nice")

                 }
    )
    observeEvent(ignoreInit = T,input$delete_pwRDA_models,{
      attr(vals$saved_data[[input$segrda_X]],"pwRDA")[[input$pwRDA_models]]<-NULL
    })
    observeEvent(ignoreInit = T,input$pwRDA_models,
                 vals$pwRDA_models<-input$pwRDA_models)
    observeEvent(ignoreInit = T,input$save_pwRDA,{
      vals$hand_save<-"Save pwRDA model in"
      vals$hand_save2<-div(span("Target:",em(input$segrda_X,style="color: SeaGreen")))
      vals$hand_save3<-NULL
      showModal(module_desctools())
    })
    observeEvent(ignoreInit = T,input$disegrda_sp_summ,
                 vals$disegrda_sp_summ<-input$disegrda_sp_summ)
    observeEvent(vals$smw_dp,{
      updateSelectInput(session,'dp_w',choices=c("average",gsub("w","",names(vals$smw_dp))))
    })
    observeEvent(ignoreInit = T,input$segrda_panels,{
      vals$segrda_panels<-input$segrda_panels
    })
    observeEvent(ignoreInit = T,input$dp_index_help,{
      showModal(
        modalDialog(
          column(12,
                 p(strong("dp:"),span("the dissimilarity profile: the dissimilarity (z-score) at each position, its significance and the suggested breakpoints.")),
                 p(strong("rdp:"),span("the dissimilarity profiles obtained from the randomised data.")),
                 p(strong("md:"),span("the mean dissimilarity of the randomised profiles at each position.")),
                 p(strong("sd:"),span("the standard deviation of the randomised dissimilarities at each position.")),
                 p(strong("oem:"),span("the overall expected mean dissimilarity (all positions).")),
                 p(strong("osd:"),span("the average standard deviation of the randomised dissimilarities.")),
                 p(strong("params:"),span("the arguments used in the analysis."))
          ),
          easyClose = T,
          size="m",
          title="SMW results to show"
        )
      )

    })
    observeEvent(ignoreInit = T,input$smw_rand_help,{
      showModal(
        modalDialog(
          column(12,
                 p("The significance of each dissimilarity is judged against profiles computed from randomised data:"),
                 p(strong("shift:"),span("restricted: the values of each variable are shifted along the series by a random amount, keeping their order (random shift).")),
                 p(strong("plot:"),span("unrestricted: whole observations are placed at random positions along the series (random plot)."))
          ),
          easyClose = T,
          size="m",
          title="Randomization type for the SMW significance test"
        )
      )

    })
    observeEvent(ignoreInit = T,input$dp_sig_help,{
      showModal(
        modalDialog(
          column(12,
                 p("A position is a significant discontinuity when its dissimilarity is larger than expected from the randomised profiles:"),
                 p(strong("z:"),span("its z-score exceeds the critical value z.")),
                 p(strong("sd:"),span("it exceeds the randomised mean plus one standard deviation.")),
                 p(strong("sd2:"),span("it exceeds the randomised mean plus two standard deviations.")),
                 p(strong("tail1:"),span("it exceeds the one-tailed 95% confidence limit of the randomised profiles."))

          ),
          easyClose = T,
          size="m",
          title="Significance of the dissimilarities"
        )
      )

    })
    observeEvent(ignoreInit = T,input$inc_bp,{    vals$bag_user_bp<-c(vals$bag_user_bp,input$pw_user)
    })
    observeEvent(ignoreInit = T,input$remove_breaks,{    vals$bag_user_bp<-NULL
    })
    observeEvent(ignoreInit = T,input$downcenter_segrda,{
      vals$hand_down<-"segRDA"
      module_ui_downcenter("downcenter")
      mod_downcenter<-callModule(module_server_downcenter, "downcenter",  vals=vals)

    })
    observeEvent(input$go_smw,{
      validate(need(length(vals$saved_data)>1, "This functionality requires at least two datalist as explanatory and response data."))
      validate(need(!anyNA(vals$saved_data[[input$segrda_X]]), "Missing values (Datalist Y) not allowed"))

      validate(need(!anyNA(vals$saved_data[[input$segrda_Y]]), "Missing values (Datalist X) not allowed"))
      vals$window_pool<-getpool()
      updateTabsetPanel(session,"smw_panels",selected='swm_2')
      vals$bag_smw<-T
      bag_smw$df<-T

      req(length(vals$window_pool)>0)
      sim1o<-getord()

      xo<-sim1o$xo ## ordered explanatory matrix.
      yo<-sim1o$yo ## ordered community matrix (untransformed)
      y=yo;ws=vals$window_pool; dist=input$smw_dist;rand=input$smw_rand;n.rand=input$smw_nrand
      if (!isTRUE(n.rand >= 2)) {
        showNotification("The number of randomizations must be 2 or more.",type="error")
        return()
      }
      if (any(ws%%2 == 1)) {
        showNotification("All window sizes must be even.",type="error")
        return()
      }
      rand<-match.arg(rand, c("shift", "plot"))
      argg<-c(as.list(environment()), list())
      argg$sim1o<-NULL
      smw<-list()
      session=getDefaultReactiveDomain()
      #session=MockShinySession$new()


      # reproducible randomizations (empty seed: random)
      if(isTRUE(is.finite(input$smw_seed))) set.seed(input$smw_seed)
      # one progress bar for all the window sizes and randomizations
      withProgress(message = "SMW analysis",session=session,
                   value = 0,
                   max = length(ws)*n.rand,
                   {
                     for (j in 1:length(ws)) {
                       w1<-ws[j]
                       DPtable<-smw.root2(yo, w1, dist)
                       OB<-DPtable[, 3]
                       rdp<-data.frame(rep(NA, length(OB)))
                       seq_yo<-1:nrow(yo)
                       {
                                      for (b in 1:n.rand) {
                                        if (rand == "shift") {

                                          comm.rand<-apply(yo, 2, function(sp) sp[sample(seq_yo)])
                                          rdp[b]<-smw.root2(data.frame(comm.rand),
                                                            w1, dist)[3]

                                        } else if (rand == "plot") {

                                          # each observation (row) shuffled over its own columns, as in segRDA::SMW
                                          # (it used the row indices: NAs when there were more rows than columns)
                                          comm.rand<-t(apply(yo, 1, function(sp) sp[sample(seq_along(sp))]))
                                          rdp[b]<-smw.root2(data.frame(comm.rand),
                                                            w1, dist)[3]
                                        }

                                        incProgress(1,message=paste0("SMW analysis (", j, "/", length(ws), "); w = ",w1),
                                                    detail=paste0("randomization ",b,"/",n.rand),session=session)
                                      }
                                    }

                       rownames(rdp)<-DPtable[,1]
                       Dmean<-apply(rdp, 1, mean)
                       SD<-apply(rdp, 1, sd)
                       oem<-sum(Dmean)/(nrow(yo) - w1)
                       osd<-sum(SD)/(nrow(yo) - w1)
                       Dz<-(OB - oem)/osd
                       DPtable$zscore<-Dz
                       smw[[j]]<-list(dp = data.frame(DPtable), rdp = matrix(rdp),
                                      md = Dmean, sd = SD, oem = oem, osd = osd, params = argg)
                       class(smw[[j]])<-c("smw")
                     }
                   })


      names(smw)<-paste("w", ws, sep = "")
      class(smw)<-c("smw")
      vals$smw_dp<-isolate(smw)


    })
    observeEvent(vals$smw_dp,{
      getDP()
    })


    observeEvent(vals$smw_dp,{
      shinyjs::addClass("save_dp_btn","save_changes")
    })


    observeEvent( input$save_dp,ignoreInit = T,{
      shinyjs::removeClass("save_dp_btn","save_changes")
      req(vals$smw_dp)
      req(input$segrda_X)

      attr(vals$saved_data[[input$segrda_X]],"dp")<-vals$smw_dp
    })



    observeEvent((input$segrda_X),{
      req(input$segrda_X)
      if(!is.null( attr(vals$saved_data[[input$segrda_X]],"dp"))) {
        vals$smw_dp<-attr(vals$saved_data[[input$segrda_X]],"dp")
      }
    })


    observeEvent(ignoreInit = T,input$downcenter_dp_smw,{
      vals$hand_down<-"DP smw"
      module_ui_downcenter("downcenter")
      mod_downcenter<-callModule(module_server_downcenter, "downcenter",  vals=vals)
    })
    observeEvent(ignoreInit = T,input$tools_saveBP,{
      vals$hand_save<-"Create factor using breakpoints from the dissimilarity profile"
      vals$hand_save2<-div(span("Target:",em(input$segrda_X,style="color: SeaGreen")))
      vals$hand_save3<-NULL
      showModal(module_desctools())
    })
    observeEvent( input$data_confirm,{
      req(!is.null(vals$hand_save))
      switch(
        vals$hand_save,
        "Create factor using breakpoints from the dissimilarity profile"= {save_bpfac()},
        "Save pwRDA model in"={
          save_pwRDA()
        })
      removeModal()

    })
    observeEvent(ignoreInit = T,input$downp_we,{
      vals$hand_plot<-"we"
      module_ui_figs("downfigs")
      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,  datalist_name=attr(getdata_descX(),"datalist"))
    })
    observeEvent(ignoreInit = T,input$downp_dp,{

      vals$hand_plot<-"dp"
      module_ui_figs("downfigs")
      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,  datalist_name=attr(getdata_descX(),"datalist"))
    })
    observeEvent(input$run_pwRDA,{
      if(length(segrda_xy()$block)) return(NULL)
      validate(need(length(vals$saved_data)>1, "This functionality requires at least two datalist as explanatory and response data."))
      if(!isTRUE(input$pw_nrand>=1)){
        showNotification("n.rand must be 1 or more.",type="warning")
        return(NULL)
      }
      vals$bag_pw<-T
      pw_in<-get_breaks_from_factor()
      breaks=pw_in$breaks
      sim1o<-list()
      sim1o$xo<-pw_in$yord
      sim1o$yo<-pw_in$xord

      model=suppressMessages(
        try(
          pwRDA2(sim1o$xo,sim1o$yo , BPs=breaks,n.rand = input$pw_nrand),silent=TRUE
        )
      )
      # a failed run is not stored as a model
      if(inherits(model,"try-error")){
        if(!inherits(attr(model,"condition"),"shiny.silent.error")){
          showNotification(paste("pwRDA failed:",conditionMessage(attr(model,"condition"))),type="error",duration=10)
        }
        return(NULL)
      }
      if(is.null(attr(vals$saved_data[[input$segrda_X]],"pwRDA"))){
        attr(vals$saved_data[[input$segrda_X]],"pwRDA")<-list()
      }
      attr(vals$saved_data[[input$segrda_X]],"pwRDA")[["pwRDA (unsaved)"]]<-NULL
      attr(vals$saved_data[[input$segrda_X]],"pwRDA")[["pwRDA (unsaved)"]]<-model
    })
    observeEvent(ignoreInit = T,input$boxplot_X,{vals$box_y<-input$box_y})
    observeEvent(ignoreInit = T,input$boxplot_X,{vals$boxplot_X<-input$boxplot_X})
    observeEvent( input$data_confirm,{
      req(!is.null(vals$hand_save))
      switch(
        vals$hand_save,
        "Create Datalist: Niche results"={saveniche()},
        "Create factor using breakpoints from the dissimilarity profile"= {save_bpfac()},
        "Save pwRDA model in"={save_pwRDA()}

      )
      removeModal()

    })
    observeEvent(ignoreInit = T,input$split_missing,{

      data=getdata_descX()
      req(any(is.na(data)))
      factors<-attr(data,"factors")
      coords<-attr(data,"coords")
      colmiss<-getcol_missing(data)[,1]
      comi<-which(colnames(data)%in%as.character(colmiss))
      romi<-which(rownames(data)%in%as.character(getrow_missing(data)[,1]))

      ylist<-list()
      for(i in 1:length(comi)){
        romipic<-which(is.na(data[,comi[i]]))
        X=data[-romipic,-comi, drop=F]
        attr(X,"factors")<-factors[rownames(X),,drop=F]
        attr(X,"coords")<-coords[rownames(X),,drop=F]

        Y=data[-romipic,comi[i], drop=F]
        fac<-factors[rownames(Y),,drop=F]
        n_sample<-round(nrow(Y)*20/100)
        part<-sample(1:nrow(Y),n_sample)
        name0<-paste0("Partition_",colnames(Y))
        name1<-make.unique(c(colnames(factors),name0), sep="_")
        name_part<-name1[ncol(factors)+1]
        fac[name_part]<-NA
        fac[rownames(Y)[as.vector(part)] ,name_part]<-"test"
        fac[rownames(Y)[-as.vector(part)] ,name_part]<-"training"
        fac[name_part]<-factor(fac[,name_part])
        attr(Y,"factors")<-fac
        attr(Y,"coords")<-coords[rownames(Y),,drop=F]
        ylist[[i]]<-Y

        newdata=data[romipic,-comi, drop=F]
        attr(newdata,"factors")<-factors[rownames(newdata),,drop=F]
        attr(newdata,"coords")<-coords[rownames(newdata),,drop=F]


        name0<-paste0(input$segrda_Y,"_COMP_X_to_", colnames(Y))
        name1<-make.unique(c(names(vals$saved_data),name0), sep="_")
        namemissing<-name1[length(vals$saved_data)+1]
        vals$saved_data[[namemissing]]<-X

        #name0<-paste0(input$segrda_Y,"_COMP_Y_", colnames(Y))
        # name1<-make.unique(c(names(vals$saved_data),name0), sep="_")
        #namemissing<-name1[length(vals$saved_data)+1]
        #vals$saved_data[[namemissing]]<-Y

        name0<-paste0(input$segrda_Y,"_MISS_newX_to_",colnames(Y))
        name1<-make.unique(c(names(vals$saved_data),name0), sep="_")
        namemissing<-name1[length(vals$saved_data)+1]
        vals$saved_data[[namemissing]]<-newdata
      }
      datY<-mergedatacol(ylist)
      name0<-paste0(input$segrda_Y,"_COMP_Y_")
      name1<-make.unique(c(names(vals$saved_data),name0), sep="_")
      namemissing<-name1[length(vals$saved_data)+1]
      vals$saved_data[[namemissing]]<-datY
    })
    observeEvent(ignoreInit = T,input$downp_matrixplot,{
      req(matrixplot())
      vals$hand_plot<-"generic_replay"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(matrixplot())
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Matrix plot", name_c="matrixplot",  datalist_name=attr(getdata_descX(),"datalist"))
    })
    observeEvent(input$rev_segrda,{
      updatePickerInput(session,"segrda_Y",selected=input$segrda_X)
      updatePickerInput(session,"segrda_X",selected=input$segrda_Y)
    })
    observeEvent(vals$saved_data,{
      saved_data_names(names(vals$saved_data))
    })

    observeEvent(ignoreInit = T,input$segrda_downp,{

      vals$hand_plot<-"segrda"
      module_ui_figs("downfigs")
      datalist_name=attr(getdata_descX(),"datalist")
      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,datalist_name=datalist_name)
    })

    observeEvent(ignoreInit = T,input$missing_id1,{
      vals$missing_id1<-input$missing_id1
    })
    observeEvent(ignoreInit = T,input$missing_id2,{
      vals$missing_id2<-input$missing_id2
    })
    observeEvent(ignoreInit = T,input$missing_var1,{
      vals$missing_var1<-input$missing_var1
    })
    observeEvent(ignoreInit = T,input$missing_var2,{
      vals$missing_var2<-input$missing_var2
    })
    observeEvent(ignoreInit = T,input$missing_reorder,{
      vals$missing_reorder<-input$missing_reorder
    })

    observe({
      updateTextInput(session,'custom_windows',value=    paste0(get_windows(),collapse=", "))


    })
    observe({
      shinyjs::toggle('axis_ord_segrda',condition=isTRUE(input$segrda_ord))
    })

    observe({
      shinyjs::toggleClass('run_pwRDA_btn', class="save_changes",condition=!isTRUE(vals$pwmodel_ok))
    })
    observe({
      shinyjs::toggle("save_pwRDA",condition = isTRUE(vals$pwmodel_ok))
      shinyjs::toggleClass('save_pwRDA_btn', class="save_changes",condition=input$pwRDA_models=="pwRDA (unsaved)")

    })
    observe({
      res<-F
      if(lenght_ok(input$segrda_X)){
        models<-attr(vals$saved_data[[input$segrda_X]],"pwRDA")
        if(lenght_ok(models)){
          if(lenght_ok(input$pwRDA_models)){
            model<-models[[input$pwRDA_models]]
            if(lenght_ok(model)) {
              res=T
            }
          }
        }
      }
      vals$pwmodel_ok<-res

      res
    })
    observe({
      req(input$pwRDA_models)
      names(attr(vals$saved_data[[input$segrda_X]],"pwRDA"))
      m<-attr(vals$saved_data[[input$segrda_X]],"pwRDA")[[input$pwRDA_models]]
      # a failed run stored by older versions (try-error) is not a model
      vals$segrda_model<-if(is.list(m)) m else NULL
    })

  })
}

# Auxiliar functions
datalist_overview<-function(data,available_models){


  dfl<-list(
    'Numeric-Attribute'=data,
    'Factor-Attribute'=attr(data,"factors"),
    'Coords-Attribute'=attr(data,"coords"),
    'Temporal-Attribute'=attr(data,"time")
  )
  dfl<-dfl[sapply(dfl,length)>0]

  # temporal columns with their class and range
  time_details<-function(time){
    lapply(colnames(time),function(col){
      x<-time[[col]]
      x<-x[!is.na(x)]
      rng<-if(length(x)&&(inherits(x,c("Date","POSIXt"))||is.numeric(x))) paste0(" [",format(min(x))," - ",format(max(x)),"]") else ""
      div(style="padding-left: 20px",paste0(col,": ",paste(class(time[[col]]),collapse="/"),rng))
    })
  }


  shapel<-list(
    'Base-Shape'=attr(data,"base_shape"),
    'Layer-Shape'=attr(data,"layer_shape"),
    'Extra-Shapes'=attr(data,"extra_shape")
  )



  # model types of the registry (funs_models.R); unsaved placeholders are not counted
  attrs<-imesc_models
  modelsl<-sapply(attrs,function(x){

    models<-imesc_models_of(data,x)

    m1<-NULL
    if(length(models)>0){
      m1<-lapply(names(models),function(nm){
        nclusters=NULL
        m<-imesc_model_get(data,x,nm,unwrap=TRUE)
        hc=attr(m,"hc.objec")
        if(x=="som"){
          class=if(length(m$data)>1){
            "supersom"
          } else{
            "som"
          }
          class=paste0(class(m),"-",class)

        } else if(identical(x,"hc")){
          class="hclust"
        } else if(identical(x,"dbscan")){
          class=paste0("density-based-",m$method)
        } else if(identical(x,"kmeans")){
          class="kmeans"
        } else if(identical(x,"pwRDA")){
          class="pwRDA"
        } else {
          class=paste(class(m)[1],class(m$finalModel))
        }
        data.frame(class=class)




      })


      result<-data.frame(table(sapply(m1,function(x) x$class)))

      result<-lapply(1:nrow(result),function(i){
        div(paste0(result[i,1]," (models:",result[i,2],")"))
      })
      result
    }
  })

  (modelsl<-modelsl[sapply(modelsl,length)>0])



  div(style="padding: 20px; background: white",
      div(
        strong("Sheets:",style="color:royalblue"),

        div(style=";font-size: 11px",
            do.call(div,lapply(seq_along(dfl),function(i){
              data<-dfl[[i]]
              tags$li(
                strong(names(dfl)[i]),
                div(style="padding-left: 20px",span(class(data),
                                                    if(inherits(data,"data.frame")){
                                                      span(paste0("(",nrow(data),"x",ncol(data),")"))
                                                    })),
                if(identical(names(dfl)[i],"Temporal-Attribute")) time_details(data)
              )
            }))
        )
      ),
      div(
        strong("Shapes:",style="color:royalblue"),
        div(
          style=";font-size: 11px",
          lapply(seq_along(shapel),function(i){
            data<-shapel[[i]]
            div(
              tags$li(strong(names(shapel)[i]))
            )
          })
        )
      ),

      div(
        strong("Models:",style="color:royalblue"),
        div(
          style="padding-left: 20px;font-size: 11px",
          if(!length(modelsl)>0){
            "No saved model"
          } else{
            modelsl
          }

        )
      )

  )

}
color_input<-function(id,label,selected=NULL,vals){
  pickerInput_fromtop_live(
    inputId = id,
    label = label,
    choices =     vals$colors_img$val,
    choicesOpt = list(content =vals$colors_img$img),
    selected=selected
  )

}
get_summary_datalist<-function(datalist, which=c("numeric","factors","coords")){


  numeric<-NULL
  factors<-NULL
  coords<-NULL
  if('coords'%in%which){
    coords<-attr(datalist,"coords")
    if(!is.null(coords))
      attr(coords,"name")<-"Coords"
  }
  if('factors'%in%which){
    factors<-attr(datalist,"factors")

    if(!is.null(factors))
      attr(factors,"name")<-"Factor"
  }
  if('numeric'%in%which){
    numeric<-datalist
    attr(numeric,"name")<-"Numeric"
  }

  res<-list(numeric,factors,coords)
  res<-res[sapply(res,length)>0]

  df<-data.frame(do.call(rbind,lapply(res,function(data){
    c(attr(data,"name"),  nrow(data),  ncol(data), sum(is.na(data)))
  })))
  colnames(df)<-c("Attributes","nrows","ncols","NAs")

  na_styles<-lapply(1:nrow(df),function(i){
    if(df$NAs[i]>0){
      tags$style(HTML(paste0(".table0 tr:nth-child(",i,") > td:nth-child(4){
                   color: red
                 }")))
    }
  })


  div(
    na_styles,
    tags$style(HTML('.table0 .table{
                  margin-bottom: 0px;
                  color: blue
  }
                  .table0 .shiny-table.spacing-s>thead>tr>th{
                  color: black;
                  padding-top: 2px;
    padding-bottom: 0px;
                  }
                 .table0 tr:nth-child(1) > td:nth-child(1){
                 font-style: italic;
                   color: black
                 }
                    .table0 tr:nth-child(2) > td:nth-child(1){
                  font-style: italic;
                    color: black
                    }
                    .table0 tr:nth-child(3) > td:nth-child(1){
                  font-style: italic;
                    color: black
                  }

                  .table0  .table.shiny-table>thead>tr>th{
                  padding-right: 12px;
    padding-left: 5px;
                  }


                  ')),

    div(class="half-drop-inline table0",style=" margin-bottom: 0px;margin-top: -10px",
        renderTable(df)
    )
  )



}
tiphelp5<-function(title,text,placement ="bottom"){
  span(class="tip-80",
       style="color: #3c8dbc;",
       title,tiphelp(text,placement =placement ))
}
tiphelp6<-function(text,placement ="bottom"){
  span(class="tip-80",
       style="color: #3c8dbc;",
       tiphelp(text,placement =placement ))
}


# Logic for tab 10 - Temporal Descriptives
desctools_tab10<-list()
desctools_tab10$ui<-function(id){
  ns<-NS(id)
  help_label<-function(id,label){
    span(
      label,
      tiphelp_icon(
        actionLink(ns(id),label=NULL,icon=icon("fas fa-question-circle"),style="margin-left: 5px; font-size: 13px;"),
        "Click for more details",
        "right"
      )
    )
  }
  div(
    # own class: "tool2_tab10" picked up the Pre-processing rule .tool2_tab10 {width: 92vw; min-width: 980px}
    class="desc_temporal_tab",
    tags$script(HTML(paste0(
      "$(document).off('changed.bs.select.temporalDescNumVars', \"select[id='",ns("num_vars"),"']\").on('changed.bs.select.temporalDescNumVars', \"select[id='",ns("num_vars"),"']\", function(){",
      "var picker=$(this); var val=picker.val() || [];",
      "if(val.length>1){setTimeout(function(){var wrapper=picker.closest('.bootstrap-select'); if(wrapper.hasClass('open')){wrapper.find('button.dropdown-toggle').trigger('click');}},60);}",
      "});"
    ))),

    div(
      column(
        4,class="mp0",
        box_caret(
          ns("td_setup"),
          # the general help of the tab (input$td_help) had no link
          title=help_label("td_help","Setup"),
          color="#c3cc74ff",
          div(
            pickerInput_fromtop_live(ns("data_x"),tiphelp5("Datalist","Select a Datalist with a Temporal-Attribute."),choices=NULL,options=pickerOptions(liveSearch=TRUE)),
            uiOutput(ns("time_var_ui")),
            uiOutput(ns("numeric_var_ui")),
            uiOutput(ns("group_var_ui")),

            pickerInput_fromtop(
              ns("analysis"),
              help_label("analysis_help","Analysis"),
              choices=c("Time series"="series","Period summary"="period","Autocorrelation"="acf","Periodogram"="spec","Cross-correlation"="ccf","Trend"="trend","Decomposition"="decomp","Change"="change"),
              selected="series"
            ),
            conditionalPanel(
              condition=sprintf("input['%s'] == 'series'", ns("analysis")),
              div(
                style="display:flex; gap: 10px; align-items: flex-end; flex-wrap: wrap",
                checkboxInput(ns("show_smooth"),tiphelp5("Smooth","Add a loess smoother to show the broad temporal pattern."),value=FALSE, width="100px"),
                conditionalPanel(
                  condition=sprintf("input['%s']", ns("show_smooth")),
                  colourpicker::colourInput(ns("smooth_color"),NULL,value="#D95F02",showColour="background",allowTransparent=TRUE,width="50px")
                )
              ),
              numericInput(ns("ma_window"),tiphelp5("Moving average","Trailing moving-average window. Use 1 to hide it."),value=1,min=1,step=1)
            ),
            conditionalPanel(
              condition=sprintf("input['%s'] == 'period'", ns("analysis")),
              pickerInput(ns("period_unit"),tiphelp5("Period","Summarize observations by calendar period when possible."),choices=c("Month"="month","Year"="year","Season"="season"),selected="month",width="180px")
            ),
            conditionalPanel(
              condition=sprintf("input['%s'] == 'trend'", ns("analysis")),
              pickerInput_fromtop(ns("trend_season"),tiphelp5("Remove seasonal cycle","Fit the trend on anomalies (each value minus the mean of its phase, e.g. of its month). A seasonal cycle inflates the residual variance and their autocorrelation, and an incomplete first or last cycle can bias the slope. Only cycles covered at least twice are listed."),choices=c("None"="none"),selected="none"),
              div(id=ns("trend_unit_box"),
                  pickerInput_fromtop(ns("trend_unit"),tiphelp5("Slope per","Time unit of the reported slopes (dates only)."),choices=c("Day"="day","Month"="month","Year"="year"),selected="year"))
            ),
            conditionalPanel(
              condition=sprintf("input['%s'] == 'decomp'", ns("analysis")),
              pickerInput_fromtop(ns("decomp_cycle"),tiphelp5("Seasonal cycle","STL decomposition (Observed = Trend + Seasonal + Remainder) of the series of means per time step. It needs regularly spaced time steps without gaps, covering at least two cycles."),choices=NULL)
            ),
            conditionalPanel(
              condition=sprintf("input['%s'] == 'acf'", ns("analysis")),
              numericInput(ns("acf_lag"),tiphelp5("Max lag","Maximum lag used by the autocorrelation function."),value=12,min=1,step=1)
            ),
            conditionalPanel(
              condition=sprintf("input['%s'] == 'spec'", ns("analysis")),
              numericInput(ns("spec_span"),tiphelp5("Smoothing span","Number of neighbouring frequencies averaged by a modified Daniell kernel. 0: raw periodogram. Use an odd integer (3, 5, 7): even values are raised to the next odd one. Larger spans reduce the noise but blur nearby peaks: in short series (few cycles), spans above 3 can flatten a peak over the neighbouring periods."),value=0,min=0,step=1),
              checkboxInput(ns("spec_log"),tiphelp5("Log scale","Spectrum on a log10 axis, so that weak cycles remain visible next to a dominant one."),value=TRUE)
            ),
            conditionalPanel(
              condition=sprintf("input['%s'] == 'ccf'", ns("analysis")),
              uiOutput(ns("ccf_ref_ui")),
              numericInput(ns("ccf_lag"),tiphelp5("Max lag","Largest lag (in time steps), tested in both directions."),value=12,min=1,step=1)
            )

          )
        ),

        box_caret(
          ns("td_plot_options"),
          title="Plot options",
          color="#c3cc74ff",
          div(style="max-height: 320px; overflow-y: auto; overflow-x: hidden",
              pickerInput(
                ns("theme"),
                "Theme:",
                choices=c("theme_bw","theme_light","theme_minimal","theme_classic","theme_grey"),
                selected="theme_bw",
                width="170px"
              ),
              div(style="display:flex; gap: 8px; flex-wrap: wrap",
                  numericInput(ns("base_size"),"Base size:",value=12,min=6,step=1,width="120px"),

                  numericInput(ns("point_size"),"Point:",value=2,min=0,step=.2,width="105px"),
                  numericInput(ns("line_width"),"Line:",value=.7,min=0,step=.1,width="105px")
              ),
              div(style="display:flex; gap: 8px; flex-wrap: wrap",
                  colourpicker::colourInput(ns("line_color"),"Line/points:",value="#05668D",showColour="background",allowTransparent=TRUE,width="130px"),
                  conditionalPanel(
                    condition=sprintf("input['%s'] == 'period'", ns("analysis")),
                    colourpicker::colourInput(ns("fill_color"),"Box fill:",value="#81b37a",showColour="background",allowTransparent=TRUE,width="120px")
                  )
              ),
              checkboxInput(ns("facet_vars"),tiphelp5("Facet variables","When more than one numeric variable is selected, draw each variable in its own panel."),value=TRUE),
              checkboxInput(ns("free_y"),tiphelp5("Free Y scales","Allow each variable panel to use its own Y axis. Useful when variables use different units."),value=TRUE),
              div(style="display:flex; gap: 8px; flex-wrap: wrap",
                  numericInput(ns("facet_ncol"),"Columns:",value=1,min=1,step=1,width="120px"),
                  numericInput(ns("x_angle"),tiphelp5("X angle","Rotation angle for X-axis labels, in degrees. Use 0 for horizontal labels, 45 for diagonal labels, or 90 for vertical labels."),value=0,min=0,max=90,step=5,width="125px"),
                  numericInput(ns("plot_height"),"Height:",value=480,min=250,step=20,width="120px")
              )
          )
        )
      ),
      column(
        8,class="mp0",
        box_caret(
          ns("td_plot_box"),
          title="Plot",
          button_title=actionLink(ns("downp_temporal_desc"),span("Download plot",icon("fas fa-download"))),
          div(uiOutput(ns("td_note")),uiOutput(ns("temporal_plot_ui")))
        ),
        box_caret(
          ns("td_table_box"),
          title="Table",
          button_title=actionLink(ns("downcenter_temporal_desc"),span("Download table",icon("fas fa-table"))),
          div(style="max-height: 260px; overflow-y: auto",tableOutput(ns("temporal_table")))
        )
      )
    )
  )
}

desctools_tab10$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    box_caret_server("td_setup")
    box_caret_server("td_analysis")
    box_caret_server("td_plot_options")
    box_caret_server("td_plot_box")
    box_caret_server("td_table_box")

    modal_help<-function(title,...){
      showModal(modalDialog(title=title,easyClose=TRUE,footer=modalButton("Close"),size="m",div(style="line-height: 1.45; font-size: 13px;",...)))
    }
    observeEvent(input$td_help,{
      modal_help(
        "Temporal Descriptives",
        div(style="border-left: 5px solid #81b37a; background: #f5faf3; padding: 12px 14px; margin-bottom: 12px;",
            h4("What this tab does",style="margin-top: 0; color: #2f6f3e;"),
            p("This tab helps describe how one or more numeric variables change through time. It is descriptive: it summarizes, visualizes, and highlights temporal patterns without fitting predictive models."),
            p("Select a temporal column, one or more numeric variables, and optionally a grouping factor. When several variables are selected, iMESc can draw each variable in a separate facet panel.")
        ),
        div(style="padding: 10px 12px; background: #f7f7f7; border-left: 5px solid #05668D;",
            h4("Good first checks",style="margin-top: 0; color: #05668D;"),
            p(strong("Time series"), " shows the observed trajectory."),
            p(strong("Period summary"), " compares distributions by month, year, or season."),
            p(strong("Autocorrelation"), " checks whether values remain similar across time lags."),
            p(strong("Periodogram"), " finds the dominant cycles of a regular series (e.g. the annual cycle)."),
            p(strong("Trend"), " estimates the overall increase or decrease (linear fit and Mann-Kendall / Sen), optionally without the seasonal cycle."),
            p(strong("Decomposition"), " separates a regular series into trend, seasonal cycle and remainder."),
            p(strong("Change"), " shows step-to-step differences.")
        )
      )
    })
    observeEvent(input$analysis_help,{
      modal_help(
        "Temporal analyses",
        p(strong("Time series:"), " a direct plot of values through time. Use it to see peaks, dips, cycles, gaps, and broad changes."),
        p(strong("Period summary:"), " groups observations by calendar periods such as month, year, or season. It is useful for seasonal comparisons."),
        p(strong("Autocorrelation:"), " measures whether observations separated by a lag are similar. High positive autocorrelation means nearby time steps tend to have similar values."),
        p(strong("Periodogram:"), " decomposes the variance of the series of means per time step into cycles of different periods (stats::spec.pgram). A peak shows a cycle that accounts for much of the variance: a peak at period 12 in monthly data is the annual cycle, at period 6 a semi-annual one. The X axis gives the period in time steps (1/frequency); the table also gives the frequency, in cycles per time step. The raw periodogram is noisy (each value has only two degrees of freedom), so isolated spikes are common: a Smoothing span (modified Daniell kernel, odd integer such as 3 or 5) averages neighbouring frequencies, reducing this variance at the cost of resolution. A trend inflates the lowest frequencies (long periods), so each series is linearly detrended (and tapered at the ends) before the computation. It needs regular time steps without gaps, and enough cycles: a period should repeat at least 2-3 times in the series before it is trusted, so peaks at periods longer than a third of the series are better read as trend or low-frequency variability."),
        p(strong("Cross-correlation:"), " the correlation between each selected variable and a Reference variable shifted by a lag (stats::ccf), using the means per time step. A peak at a positive lag k means the reference leads: the variable at time t + k follows the reference at time t (e.g. chlorophyll responding to river discharge k months later); a peak at a negative lag means the variable leads. The dashed lines are approximate 95% limits for independent series (\u00b11.96/\u221an). Autocorrelated series, especially with a shared seasonal cycle, produce broad peaks beyond these limits even without a causal link: compare with the Autocorrelation of each series, and treat the lag of the peak as a hypothesis, not as proof. Time steps must be regular."),
        p(strong("Trend:"), " fits a straight line through time (OLS) and the non-parametric Mann-Kendall test with the Sen slope (median of all pairwise slopes, robust to outliers). Consecutive time steps are rarely independent: the table gives the lag-1 autocorrelation of the residuals and a p-value computed with the effective number of independent time steps (P_value_adj). With a seasonal cycle, choose Remove seasonal cycle to fit the trend on anomalies."),
        p(strong("Decomposition:"), " STL (Seasonal-Trend decomposition by Loess) of the series of means per time step into Trend + Seasonal + Remainder. The strengths (0-1) compare the variance of the remainder with that of trend + remainder and seasonal + remainder. It needs regular time steps without gaps, covering at least two cycles."),
        p(strong("Change:"), " calculates the difference from one ordered time step to the next. It helps identify abrupt increases or decreases.")
      )
    })

    data_x<-reactive({
      req(input$data_x)
      req(input$data_x%in%names(vals$saved_data))
      vals$saved_data[[input$data_x]]
    })
    time_data<-reactive({
      time<-attr(data_x(),"time")
      validate(need(!is.null(time)&&ncol(time)>0,"The selected Datalist has no Temporal-Attribute."))
      time
    })
    numeric_vars<-reactive({
      vars<-colnames(data_x())[vapply(data_x(),is.numeric,logical(1))]
      validate(need(length(vars)>0,"The selected Datalist has no numeric variables."))
      vars
    })
    factor_vars<-reactive({
      fac<-attr(data_x(),"factors")
      if(is.null(fac)||!ncol(fac)) return(character(0))
      colnames(fac)
    })
    observeEvent(vals$saved_data,{
      choices<-names(vals$saved_data)
      selected<-get_selected_from_choices(vals$cur_data,choices)
      updatePickerInput(session,"data_x",choices=choices,selected=selected)
    })
    output$time_var_ui<-renderUI({
      choices<-colnames(time_data())
      pickerInput_fromtop_live(session$ns("time_var"),tiphelp5("Temporal variable","Temporal-Attribute column used to order observations."),choices=choices,selected=get_selected_from_choices(input$time_var,choices),options=pickerOptions(liveSearch=TRUE))
    })
    output$numeric_var_ui<-renderUI({
      choices<-numeric_vars()
      selected<-isolate(input$num_vars)
      if(is.null(selected)||!any(selected%in%choices)) selected<-choices[1]
      selected<-selected[selected%in%choices]
      pickerInput_fromtop_live(
        session$ns("num_vars"),
        tiphelp5("Numeric variables","Numeric-Attribute variables to describe through time. Select more than one to compare variables with facets."),
        choices=choices,
        selected=selected,
        multiple=TRUE,
        options=pickerOptions(
          actionsBox=TRUE,
          liveSearch=TRUE,
          selectedTextFormat="count > 2",
          countSelectedText="{0} variables selected",
          size=8
        )
      )
    })
    output$group_var_ui<-renderUI({
      choices<-c("None",factor_vars())
      pickerInput_fromtop_live(session$ns("group_var"),tiphelp5("Group","Optional Factor-Attribute column used to split summaries and plots."),choices=choices,selected=get_selected_from_choices(input$group_var%||%"None",choices),options=pickerOptions(liveSearch=TRUE))
    })

    parse_temporal<-function(x){
      if(inherits(x,c("POSIXct","POSIXlt"))) return(list(value=as.POSIXct(x),numeric=as.numeric(as.POSIXct(x)),is_date=TRUE))
      if(inherits(x,"Date")) return(list(value=x,numeric=as.numeric(x),is_date=TRUE))
      if(is.numeric(x)) return(list(value=x,numeric=as.numeric(x),is_date=FALSE))
      x_chr<-as.character(x)
      x_date<-suppressWarnings(as.Date(x_chr))
      if(sum(!is.na(x_date))>0) return(list(value=x_date,numeric=as.numeric(x_date),is_date=TRUE))
      ym<-grepl("^\\d{4}[-_/]\\d{1,2}$",x_chr)
      if(any(ym,na.rm=TRUE)){
        x_date<-suppressWarnings(as.Date(paste0(gsub("[_/]","-",x_chr),"-01")))
        if(sum(!is.na(x_date))>0) return(list(value=x_date,numeric=as.numeric(x_date),is_date=TRUE))
      }
      lev<-unique(x_chr[!is.na(x_chr)])
      list(value=factor(x_chr,levels=lev),numeric=as.numeric(factor(x_chr,levels=lev)),is_date=FALSE)
    }

    temporal_df<-reactive({
      req(input$time_var,input$num_vars)
      dat<-data_x()
      tdat<-time_data()
      ids<-rownames(dat)
      validate(need(all(ids%in%rownames(tdat)),"Temporal-Attribute must contain all Numeric-Attribute observation IDs."))
      vars<-input$num_vars
      vars<-vars[vars%in%colnames(dat)]
      validate(need(length(vars)>0,"Select at least one numeric variable."))
      parsed<-parse_temporal(tdat[ids,input$time_var,drop=TRUE])
      base<-data.frame(id=ids,time=parsed$value,time_num=parsed$numeric,stringsAsFactors=FALSE)
      base$is_date<-parsed$is_date
      if(!is.null(input$group_var)&&!identical(input$group_var,"None")){
        fac<-attr(dat,"factors")
        validate(need(!is.null(fac)&&input$group_var%in%colnames(fac)&&all(ids%in%rownames(fac)),"Selected group must exist in the Factor-Attribute."))
        base$group<-as.character(fac[ids,input$group_var,drop=TRUE])
      } else {
        base$group<-"All"
      }
      long<-do.call(rbind,lapply(vars,function(v){
        data.frame(base,variable=v,value=dat[ids,v,drop=TRUE],stringsAsFactors=FALSE)
      }))
      long<-long[complete.cases(long[,c("time_num","value","group","variable")]),,drop=FALSE]
      validate(need(nrow(long)>1,"At least two complete temporal observations are required."))
      long$variable<-factor(long$variable,levels=vars)
      long
    })

    period_value<-function(df,unit){
      if(isTRUE(df$is_date[1])){
        tt<-as.POSIXlt(df$time)
        if(unit=="year") return(as.character(tt$year+1900))
        if(unit=="season"){
          mm<-tt$mon+1
          ss<-ifelse(mm%in%c(12,1,2),"DJF",ifelse(mm%in%c(3,4,5),"MAM",ifelse(mm%in%c(6,7,8),"JJA","SON")))
          return(factor(ss,levels=c("DJF","MAM","JJA","SON")))
        }
        return(sprintf("%02d",tt$mon+1))
      }
      cut(df$time_num,breaks=min(max(2,length(unique(df$time_num))),12),include.lowest=TRUE)
    }
    summary_by<-function(df,by){
      f<-stats::as.formula(paste("value ~",paste(by,collapse="+")))
      res<-stats::aggregate(f,df,function(x)c(n=sum(!is.na(x)),mean=mean(x,na.rm=TRUE),median=stats::median(x,na.rm=TRUE),sd=if(length(na.omit(x))>1) stats::sd(x,na.rm=TRUE) else NA_real_,min=min(x,na.rm=TRUE),max=max(x,na.rm=TRUE)))
      out<-do.call(data.frame,res)
      names(out)<-gsub("^value\\.","",names(out))
      out
    }
    series_summary<-reactive(summary_by(temporal_df(),c("variable","group","time")))
    period_summary<-reactive({
      df<-temporal_df()
      df$period<-period_value(df,input$period_unit%||%"month")
      summary_by(df,c("variable","group","period"))
    })
    aggregate_series<-function(df){
      out<-stats::aggregate(value~variable+group+time+time_num,df,mean,na.rm=TRUE)
      out[order(out$variable,out$group,out$time_num),,drop=FALSE]
    }
    # seasonal cycles covered at least twice by the time steps (dates only)
    td_cycles<-reactive({
      df<-temporal_df()
      if(!isTRUE(df$is_date[1])) return(character(0))
      desc_season_cycles(unique(df$time))
    })
    observeEvent(td_cycles(),{
      ch<-td_cycles()
      updatePickerInput(session,"trend_season",choices=c("None"="none",ch),selected=get_selected_from_choices(isolate(input$trend_season)%||%"none",c("none",ch)))
      updatePickerInput(session,"decomp_cycle",choices=ch,selected=get_selected_from_choices(isolate(input$decomp_cycle),ch))
    },ignoreNULL=FALSE)
    observe({
      df<-tryCatch(temporal_df(),error=function(e) NULL)
      shinyjs::toggle("trend_unit_box",condition=isTRUE(df$is_date[1]))
    })
    trend_cycle<-reactive({
      cy<-input$trend_season%||%"none"
      if(isTRUE(cy%in%td_cycles())) cy else "none"
    })
    # numeric time used by the trend: days for dates, the variable itself otherwise
    trend_days<-function(x){
      if(inherits(x$time,"POSIXt")) x$time_num/86400 else x$time_num
    }
    trend_per<-reactive({
      df<-temporal_df()
      if(!isTRUE(df$is_date[1])) return(c(unit=1))
      switch(input$trend_unit%||%"year",day=c(day=1),month=c(month=30.4375),c(year=365.25))
    })
    trend_series<-reactive({
      df<-aggregate_series(temporal_df())
      cy<-trend_cycle()
      if(!identical(cy,"none")){
        ph<-desc_season_phase(df$time,cy)$phase
        key<-paste(df$variable,df$group)
        df$value<-unsplit(lapply(split(data.frame(v=df$value,p=ph),key),function(s) desc_deseason(s$v,s$p)),key)
      }
      df
    })
    trend_results<-reactive({
      df<-trend_series()
      per<-trend_per()
      keys<-split(df,list(df$variable,df$group),drop=TRUE)
      res<-lapply(keys,function(x){
        st<-desc_trend_stats(x$value,trend_days(x),per)
        ln<-attr(st,"lines")
        tab<-data.frame(Variable=as.character(x$variable[1]),Group=as.character(x$group[1]),st,check.names=FALSE)
        lines<-NULL
        if(!is.null(ln)){
          tr<-range(trend_days(x))
          tt<-x$time[match(tr,trend_days(x))]
          lines<-data.frame(variable=x$variable[1],group=x$group[1],time=rep(tt,2),
                            value=c(ln$intercept+ln$slope*tr,ln$sen_intercept+ln$sen*tr),
                            method=rep(c("Linear (OLS)","Sen"),each=2))
        }
        list(tab=tab,lines=lines)
      })
      tab<-do.call(rbind,lapply(res,`[[`,"tab"))
      rownames(tab)<-NULL
      names(tab)[names(tab)=="Slope"]<-paste0("Slope_per_",names(per))
      names(tab)[names(tab)=="Sen_slope"]<-paste0("Sen_slope_per_",names(per))
      list(tab=tab,lines=do.call(rbind,lapply(res,`[[`,"lines")))
    })
    trend_table<-reactive(trend_results()$tab)
    decomp_results<-reactive({
      cy<-input$decomp_cycle
      validate(need(length(td_cycles())>0,"Decomposition needs a date variable covering at least two seasonal cycles (e.g. two years for a monthly cycle)."))
      validate(need(isTRUE(cy%in%td_cycles()),"Choose a seasonal cycle."))
      df<-aggregate_series(temporal_df())
      keys<-split(df,list(df$variable,df$group),drop=TRUE)
      res<-lapply(keys,function(x){
        r<-desc_stl(x$time,x$value,cy)
        lab<-paste0(x$variable[1],if(!identical(as.character(x$group[1]),"All")) paste0(" (",x$group[1],")") else "")
        if(is.character(r)) return(list(note=paste0(lab,": ",r)))
        r$df$variable<-x$variable[1]
        r$df$group<-x$group[1]
        list(df=r$df,stats=data.frame(Variable=as.character(x$variable[1]),Group=as.character(x$group[1]),r$stats))
      })
      notes<-unlist(lapply(res,`[[`,"note"))
      ok<-Filter(function(r) is.null(r$note),res)
      validate(need(length(ok)>0,paste0("Decomposition not possible. ",paste(notes,collapse=" "))))
      tab<-do.call(rbind,lapply(ok,`[[`,"stats"))
      rownames(tab)<-NULL
      list(df=do.call(rbind,lapply(ok,`[[`,"df")),tab=tab,notes=notes)
    })
    output$td_note<-renderUI({
      analysis<-input$analysis%||%"series"
      notes<-character(0)
      if(analysis=="trend"){
        tab<-tryCatch(trend_table(),error=function(e) NULL)
        if(!is.null(tab)&&any(tab$Resid_lag1_r>0.3,na.rm=TRUE)) notes<-c(notes,"Residuals are autocorrelated in time: P_value assumes independent time steps and is optimistic; use P_value_adj (effective n) or MK_p with caution.")
        if(!identical(trend_cycle(),"none")) notes<-c(notes,"Trend fitted on anomalies (seasonal cycle removed).")
        else if(length(td_cycles())) notes<-c(notes,"The data cover a seasonal cycle; if it is marked, consider Remove seasonal cycle.")
        df<-tryCatch(temporal_df(),error=function(e) NULL)
        if(!is.null(df)&&any(duplicated(df[,c("variable","group","time_num")]))) notes<-c(notes,"Repeated time steps are averaged: the trend uses one mean per time step.")
      }
      if(analysis=="decomp"){
        r<-tryCatch(decomp_results(),error=function(e) NULL)
        if(!is.null(r)&&length(r$notes)) notes<-c(notes,paste0("Not decomposed: ",paste(r$notes,collapse=" ")))
      }
      if(analysis=="spec"){
        r<-tryCatch(spec_results(),error=function(e) NULL)
        if(!is.null(r)){
          pk<-spec_peaks(r$tab)
          lab<-paste0(pk$Variable,if(length(unique(r$tab$Group))>1) paste0(", ",pk$Group) else "")
          notes<-c(notes,paste0("Strongest peak: ",paste0("period ",formatC(pk$Period,format="f",digits=1)," time steps (",lab,")",collapse="; "),"."),
                   paste0(if(spec_span()>0) paste0("Smoothed (span ",spec_span(),")") else "Raw periodogram","; series linearly detrended; dashed line: strongest peak."))
          if(any(pk$Period>pk$n/3)) notes<-c(notes,"A peak longer than a third of the series repeats less than 3 times: read it as trend or low-frequency variability, not as a cycle.")
          if(length(r$notes)) notes<-c(notes,paste0("Not computed: ",paste(r$notes,collapse=" ")))
        }
      }
      if(analysis=="ccf"){
        cc<-tryCatch(ccf_table(),error=function(e) NULL)
        if(!is.null(cc)){
          pk<-do.call(rbind,lapply(split(cc,list(cc$Variable,cc$Group),drop=TRUE),function(x) x[which.max(abs(x$CCF)),,drop=FALSE]))
          notes<-c(notes,paste0("Strongest: ",paste0(pk$Variable,if(length(unique(cc$Group))>1) paste0(" (",pk$Group,")") else "",
                                                     " at lag ",pk$Lag," (r = ",round(pk$CCF,2),")",collapse="; "),
                                ". Positive lag: the reference leads. Dashed lines: approximate 95% limits for independent series; autocorrelated or seasonal series exceed them easily, so a peak is a hypothesis, not a proof."))
        }
      }
      if(!length(notes)) return(NULL)
      div(style="font-size: 11px; color: #8a6d3b; padding: 2px 5px",icon("circle-info")," ",paste(notes,collapse=" "))
    })
    acf_table<-reactive({
      df<-aggregate_series(temporal_df())
      keys<-split(df,list(df$variable,df$group),drop=TRUE)
      res<-lapply(names(keys),function(k){
        x<-keys[[k]]
        y<-x$value
        if(length(y)<3) return(data.frame(Variable=as.character(x$variable[1]),Group=as.character(x$group[1]),Lag=integer(0),ACF=numeric(0)))
        ac<-stats::acf(y,lag.max=min(input$acf_lag%||%12,length(y)-1),plot=FALSE,na.action=stats::na.pass)
        data.frame(Variable=as.character(x$variable[1]),Group=as.character(x$group[1]),Lag=as.integer(ac$lag[,1,1]),ACF=as.numeric(ac$acf[,1,1]))
      })
      do.call(rbind,res)
    })
    # periodogram of the series of means per time step (each variable and group): needs regular
    # time steps without gaps (no filling); span 0 = raw periodogram, otherwise an odd integer
    spec_span<-reactive({
      k<-suppressWarnings(as.integer(round(input$spec_span%||%0)))
      if(length(k)!=1||is.na(k)||k<2) return(0L)
      if(k%%2==0) k<-k+1L
      k
    })
    spec_results<-reactive({
      df<-aggregate_series(temporal_df())
      k<-spec_span()
      keys<-split(df,list(df$variable,df$group),drop=TRUE)
      res<-lapply(keys,function(x){
        lab<-paste0(x$variable[1],if(!identical(as.character(x$group[1]),"All")) paste0(" (",x$group[1],")") else "")
        y<-x$value
        n<-length(y)
        if(n<8) return(list(note=paste0(lab,": fewer than 8 time steps.")))
        dif<-diff(x$time_num)
        step<-stats::median(dif)
        if(!isTRUE(step>0)||any(dif>1.5*step)||any(dif<0.5*step)) return(list(note=paste0(lab,": irregular time steps or gaps (missing time steps).")))
        if(k>0&&k>=n/2) return(list(note=paste0(lab,": Smoothing span too large for ",n," time steps.")))
        sp<-tryCatch(stats::spec.pgram(y,spans=if(k>0) c(k) else NULL,detrend=TRUE,fast=FALSE,plot=FALSE),error=function(e) conditionMessage(e))
        if(is.character(sp)) return(list(note=paste0(lab,": ",sp)))
        list(tab=data.frame(Variable=as.character(x$variable[1]),Group=as.character(x$group[1]),Frequency=as.numeric(sp$freq),Period=1/as.numeric(sp$freq),Spectrum=as.numeric(sp$spec),n=n))
      })
      notes<-unlist(lapply(res,`[[`,"note"))
      ok<-Filter(function(r) is.null(r$note),res)
      validate(need(length(ok)>0,paste0("Periodogram not possible. ",paste(notes,collapse=" ")," Each series (mean per time step) needs regular time steps without gaps (missing steps are not filled), at least 8 of them, and a Smoothing span smaller than half its length.")))
      tab<-do.call(rbind,lapply(ok,`[[`,"tab"))
      rownames(tab)<-NULL
      list(tab=tab,notes=notes)
    })
    # strongest peak of each variable/group, in the order of the table
    spec_peaks<-function(tab){
      key<-factor(paste(tab$Variable,tab$Group,sep="\r"),levels=unique(paste(tab$Variable,tab$Group,sep="\r")))
      pk<-do.call(rbind,lapply(split(tab,key),function(x) x[which.max(x$Spectrum),,drop=FALSE]))
      rownames(pk)<-NULL
      pk
    }
    output$ccf_ref_ui<-renderUI({
      choices<-numeric_vars()
      sel<-get_selected_from_choices(isolate(input$ccf_ref),choices)
      if(is.null(sel)||!length(sel)) sel<-choices[1]
      pickerInput_fromtop_live(session$ns("ccf_ref"),tiphelp5("Reference","Variable of the same Datalist correlated with each selected variable at each lag (e.g. a driver such as river discharge)."),choices=choices,selected=sel,options=pickerOptions(liveSearch=TRUE))
    })
    # cross-correlation of each selected variable with the reference (means per time step and group);
    # value at lag k = cor(variable[t+k], reference[t]): positive k = the reference leads
    ccf_table<-reactive({
      df<-temporal_df()
      ref<-input$ccf_ref
      validate(need(length(ref)==1&&ref%in%colnames(data_x()),"Choose a Reference variable."))
      base<-unique(df[,c("id","time","time_num","group")])
      base$value<-data_x()[base$id,ref,drop=TRUE]
      base<-base[!is.na(base$value),,drop=FALSE]
      refagg<-stats::aggregate(value~group+time_num,base,mean)
      names(refagg)[names(refagg)=="value"]<-"ref"
      agg<-aggregate_series(df)
      agg<-agg[as.character(agg$variable)!=ref,,drop=FALSE]
      validate(need(nrow(agg)>0,"Select at least one numeric variable different from the Reference."))
      keys<-split(agg,list(agg$variable,agg$group),drop=TRUE)
      res<-lapply(keys,function(x){
        m<-merge(x,refagg,by=c("group","time_num"))
        m<-m[order(m$time_num),,drop=FALSE]
        n<-sum(stats::complete.cases(m$value,m$ref))
        if(n<4) return(NULL)
        cc<-stats::ccf(m$value,m$ref,lag.max=min(input$ccf_lag%||%12,n-2),plot=FALSE,na.action=stats::na.pass)
        data.frame(Variable=as.character(x$variable[1]),Reference=ref,Group=as.character(x$group[1]),Lag=as.integer(cc$lag[,1,1]),CCF=as.numeric(cc$acf[,1,1]),n=n,Limit_95=1.96/sqrt(n))
      })
      res<-do.call(rbind,res)
      validate(need(!is.null(res)&&nrow(res)>0,"Not enough common time steps (at least 4) between the variables and the Reference."))
      rownames(res)<-NULL
      res
    })
    change_table<-reactive({
      df<-aggregate_series(temporal_df())
      keys<-split(df,list(df$variable,df$group),drop=TRUE)
      res<-lapply(names(keys),function(k){
        x<-keys[[k]]
        x$Previous_value<-c(NA,head(x$value,-1))
        x$Change<-x$value-x$Previous_value
        x$Percent_change<-100*x$Change/x$Previous_value
        data.frame(Variable=as.character(x$variable),Group=as.character(x$group),Time=x$time,Value=x$value,Previous_value=x$Previous_value,Change=x$Change,Percent_change=x$Percent_change,check.names=FALSE)
      })
      do.call(rbind,res)
    })
    table_result<-reactive({
      analysis<-input$analysis%||%"series"
      if(analysis=="period") return(period_summary())
      if(analysis=="trend") return(trend_table())
      if(analysis=="decomp") return(decomp_results()$tab)
      if(analysis=="acf") return(acf_table())
      if(analysis=="spec") return(spec_results()$tab)
      if(analysis=="ccf") return(ccf_table())
      if(analysis=="change") return(change_table())
      series_summary()
    })
    moving_average<-function(x,k){
      k<-as.integer(k)
      if(is.na(k)||k<=1) return(rep(NA_real_,length(x)))
      as.numeric(stats::filter(x,rep(1/k,k),sides=1))
    }
    plot_theme<-reactive({
      switch(input$theme%||%"theme_bw",
             theme_light=theme_light(base_size=input$base_size%||%12),
             theme_minimal=theme_minimal(base_size=input$base_size%||%12),
             theme_classic=theme_classic(base_size=input$base_size%||%12),
             theme_grey=theme_grey(base_size=input$base_size%||%12),
             theme_bw(base_size=input$base_size%||%12))
    })
    add_facets<-function(p,vars){
      if(isTRUE(input$facet_vars)&&length(vars)>1){
        p<-p+facet_wrap(~variable,scales=if(isTRUE(input$free_y)) "free_y" else "fixed",ncol=input$facet_ncol%||%1)
      }
      p
    }
    finish_plot<-function(p,vars){
      p<-add_facets(p,vars)+plot_theme()
      x_angle<-input$x_angle%||%0
      if(!is.na(x_angle)&&x_angle>0){
        p<-p+theme(axis.text.x=element_text(angle=x_angle,hjust=1))
      }
      p
    }
    temporal_plot<-reactive({
      df<-temporal_df()
      analysis<-input$analysis%||%"series"
      vars<-levels(df$variable)
      color_lab<-if(!is.null(input$group_var)&&!identical(input$group_var,"None")) input$group_var else "Group"
      if(length(unique(df$group))==1){
        color_scale<-scale_color_manual(values=input$line_color%||%"#05668D",guide="none")
        fill_scale<-scale_fill_manual(values=input$fill_color%||%"#81b37a",guide="none")
      } else {
        color_scale<-NULL
        fill_scale<-NULL
      }

      if(analysis=="period"){
        df$period<-period_value(df,input$period_unit%||%"month")
        p<-ggplot(df,aes(x=period,y=value,fill=group))+
          geom_boxplot(alpha=.82,outlier.alpha=.55)+
          labs(x="Period",y="Value",title="Period summary",fill=color_lab)+fill_scale
        p<-finish_plot(p,vars)
        vals$temporal_desc_plot<-p
        return(p)
      }

      agg<-aggregate_series(df)
      if(analysis=="trend"){
        ts_df<-trend_series()
        ln<-trend_results()$lines
        p<-ggplot(ts_df,aes(x=time,y=value,color=group,group=interaction(variable,group)))+
          geom_point(alpha=.78,size=input$point_size%||%2)+
          geom_line(alpha=.5,linewidth=input$line_width%||%.7)
        if(!is.null(ln)) p<-p+geom_line(data=ln,aes(x=time,y=value,color=group,linetype=method,group=interaction(variable,group,method)),linewidth=max(.6,1.4*(input$line_width%||%.7)))+
          scale_linetype_manual(values=c("Linear (OLS)"="solid","Sen"="dashed"),name="Trend")
        p<-p+labs(x=input$time_var,y=if(identical(trend_cycle(),"none")) "Value" else "Anomaly",title="Trend through time",color=color_lab)+color_scale
        p<-finish_plot(p,vars)
        vals$temporal_desc_plot<-p
        return(p)
      }
      if(analysis=="decomp"){
        r<-decomp_results()
        p<-ggplot(r$df,aes(x=time,y=value,color=group,group=interaction(variable,group)))+
          geom_line(linewidth=input$line_width%||%.7)+
          facet_grid(component~variable,scales="free_y")+
          labs(x=input$time_var,y=NULL,title="Seasonal decomposition (STL)",color=color_lab)+color_scale+plot_theme()
        x_angle<-input$x_angle%||%0
        if(!is.na(x_angle)&&x_angle>0) p<-p+theme(axis.text.x=element_text(angle=x_angle,hjust=1))
        vals$temporal_desc_plot<-p
        return(p)
      }
      if(analysis=="acf"){
        ac<-acf_table()
        ac$variable<-factor(ac$Variable,levels=vars)
        p<-ggplot(ac,aes(x=Lag,y=ACF,color=Group,group=interaction(Variable,Group)))+
          geom_hline(yintercept=0,color="gray45")+
          geom_segment(aes(xend=Lag,y=0,yend=ACF),linewidth=input$line_width%||%.7)+
          geom_point(size=input$point_size%||%2)+
          labs(x="Lag",y="Autocorrelation",title="Autocorrelation",color=color_lab)+color_scale
        p<-finish_plot(p,vars)
        vals$temporal_desc_plot<-p
        return(p)
      }
      if(analysis=="spec"){
        tab<-spec_results()$tab
        tab$variable<-factor(tab$Variable,levels=vars)
        pk<-spec_peaks(tab)
        br<-c(2,3,4,6,12,24,48,120,240,480,1200,2400,4800)
        br<-br[br>=min(tab$Period)&br<=max(tab$Period)]
        k<-spec_span()
        p<-ggplot(tab,aes(x=Period,y=Spectrum,color=Group,group=interaction(Variable,Group)))+
          geom_vline(data=pk,aes(xintercept=Period,color=Group),linetype=2,show.legend=FALSE)+
          geom_line(linewidth=input$line_width%||%.7)+
          geom_point(size=input$point_size%||%2)+
          scale_x_log10(breaks=br)+
          labs(x="Period (time steps, log scale)",y=if(isTRUE(input$spec_log)) "Spectrum (log scale)" else "Spectrum",
               title=paste0("Periodogram",if(k>0) paste0(" (smoothed, span ",k,")") else ""),color=color_lab)+color_scale
        if(isTRUE(input$spec_log)) p<-p+scale_y_log10(labels=function(b) formatC(b,format="g"))
        p<-finish_plot(p,levels(droplevels(tab$variable)))
        vals$temporal_desc_plot<-p
        return(p)
      }
      if(analysis=="ccf"){
        cc<-ccf_table()
        cc$variable<-factor(cc$Variable,levels=vars)
        p<-ggplot(cc,aes(x=Lag,y=CCF,color=Group,group=interaction(Variable,Group)))+
          geom_hline(yintercept=0,color="gray45")+
          geom_line(aes(y=Limit_95),linetype=2,color="gray45")+
          geom_line(aes(y=-Limit_95),linetype=2,color="gray45")+
          geom_vline(xintercept=0,color="gray80")+
          geom_segment(aes(xend=Lag,y=0,yend=CCF),linewidth=input$line_width%||%.7)+
          geom_point(size=input$point_size%||%2)+
          labs(x=paste0("Lag (time steps; positive: ",cc$Reference[1]," leads)"),y="Cross-correlation",title=paste("Cross-correlation with",cc$Reference[1]),color=color_lab)+color_scale
        p<-finish_plot(p,levels(droplevels(cc$variable)))
        vals$temporal_desc_plot<-p
        return(p)
      }
      if(analysis=="change"){
        ch<-change_table()
        ch$variable<-factor(ch$Variable,levels=vars)
        p<-ggplot(ch,aes(x=Time,y=Change,color=Group,group=interaction(Variable,Group)))+
          geom_hline(yintercept=0,color="gray45")+
          geom_line(alpha=.75,linewidth=input$line_width%||%.7)+
          geom_point(size=input$point_size%||%2,alpha=.8)+
          labs(x=input$time_var,y="Change from previous time",title="Change through time",color=color_lab)+color_scale
        p<-finish_plot(p,vars)
        vals$temporal_desc_plot<-p
        return(p)
      }

      agg$Moving_average<-ave(agg$value,agg$variable,agg$group,FUN=function(x) moving_average(x,input$ma_window%||%1))
      p<-ggplot(agg,aes(x=time,y=value,color=group,group=interaction(variable,group)))+
        geom_line(alpha=.68,linewidth=input$line_width%||%.7)+
        geom_point(size=input$point_size%||%2,alpha=.82)+
        labs(x=input$time_var,y="Value",title="Time series",color=color_lab)+color_scale
      if(isTRUE(input$show_smooth)){
        p<-p+geom_smooth(se=FALSE,linewidth=max(.4,input$line_width%||%.7),color=input$smooth_color%||%"#D95F02")
      }
      if(any(!is.na(agg$Moving_average))){
        p<-p+geom_line(aes(y=Moving_average),linetype=2,linewidth=max(.4,input$line_width%||%.7))
      }
      p<-finish_plot(p,vars)
      vals$temporal_desc_plot<-p
      p
    })
    output$temporal_plot_ui<-renderUI({
      vars<-input$num_vars
      facet_ncol<-max(1,input$facet_ncol%||%2)
      plot_height<-input$plot_height%||%480
      if(identical(input$analysis,"decomp")) plot_height<-max(plot_height,640)
      if(isTRUE(input$facet_vars)&&length(vars)>1){
        plot_height<-max(plot_height,260*ceiling(length(vars)/facet_ncol))
      }
      plotOutput(session$ns("temporal_plot"),height=paste0(plot_height,"px"))
    })
    output$temporal_plot<-renderPlot({
      temporal_plot()
    },height=function(){
      vars<-input$num_vars
      facet_ncol<-max(1,input$facet_ncol%||%2)
      plot_height<-input$plot_height%||%480
      if(identical(input$analysis,"decomp")) plot_height<-max(plot_height,640)
      if(isTRUE(input$facet_vars)&&length(vars)>1){
        plot_height<-max(plot_height,260*ceiling(length(vars)/facet_ncol))
      }
      plot_height
    })
    output$temporal_table<-renderTable({
      # renderTable prints Date/POSIXct columns as numbers (days since 1970): show them as text
      tab<-table_result()
      for(i in seq_along(tab)) if(inherits(tab[[i]],c("Date","POSIXt"))) tab[[i]]<-as.character(tab[[i]])
      if(identical(input$analysis,"spec")){
        tab$Frequency<-formatC(tab$Frequency,format="f",digits=4)
        tab$Spectrum<-formatC(tab$Spectrum,format="g",digits=4)
      }
      tab
    },striped=TRUE,bordered=TRUE,spacing="xs")
    observeEvent(input$downp_temporal_desc,ignoreInit=TRUE,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      callModule(module_server_figs,"downfigs",vals=vals,generic=temporal_plot(),message="Temporal descriptive plot",name_c=paste0("temporal_descriptives_",input$analysis%||%"series"),datalist_name=attr(data_x(),"datalist"))
    })
    observeEvent(input$downcenter_temporal_desc,ignoreInit=TRUE,{
      # "generic": without it the download center used the previous hand_down and wrote an empty file
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      callModule(module_server_downcenter,"downcenter",vals=vals,message="Download temporal descriptive table",data=table_result(),name=paste0("temporal_descriptives_",input$analysis%||%"series"))
    })
  })
}

# Logic for tab 12 - Histogram
desctools_tab12<-list()
desctools_tab12$ui<-function(id){
  ns<-NS(id)
  div(
    div(class="model_setup",
        box_caret(ns("hist_setup"),inline=F,
                  color="#374061ff",
                  title="Setup",
                  div(style="display: flex;gap: 10px;height: 50px",class="setup_box",
                      div(class="picker-flex",
                          pickerInput_fromtop(ns("data"),"Datalist:",choices=NULL,options=shinyWidgets::pickerOptions(liveSearch=TRUE))),
                      div(class="picker-flex",
                          pickerInput_fromtop(ns("vars"),tiphelp5("Variables:","Single histogram: every numeric variable is pre-selected. Panels or overlaid variables: up to 15 are pre-selected; use Select All to include every variable."),choices=NULL,multiple=TRUE,
                                              options=shinyWidgets::pickerOptions(actionsBox=TRUE,liveSearch=TRUE,selectedTextFormat="count > 3",countSelectedText="{0} variables selected"))),
                      div(class="picker-flex",
                          pickerInput_fromtop(ns("group"),tiphelp5("Group by:","Optional Factor-Attribute: one histogram per level, overlaid, stacked, side by side or in panels."),choices=c("None"="none"))),
                      div(class="picker-flex",
                          pickerInput_fromtop(ns("transf"),tiphelp5("Transform:","Applied to the values before the histogram. log10 ignores values <= 0."),choices=c("None"="none","log10"="log10","Square root"="sqrt"),selected="none"))
                  ))
    ),
    column(4,class="mp0",style="height: calc(100vh - 300px);overflow: auto",
           box_caret(ns("hist_bins"),title="Bins",color="#c3cc74ff",
                     div(
                       pickerInput_fromtop(ns("method"),tiphelp5("Bins:","Sturges: log2(n)+1 bins, good for near-normal data. Freedman-Diaconis: bin width from the IQR, robust to outliers and skewness. Scott: bin width from the SD. Each variable gets its own breaks."),
                                           choices=c("Sturges"="sturges","Freedman-Diaconis"="fd","Scott"="scott","Number of bins"="n","Bin width"="width"),selected="sturges"),
                       div(id=ns("n_box"),numericInput(ns("nbins"),"Number of bins:",value=20,min=1,step=1)),
                       div(id=ns("width_box"),numericInput(ns("width"),tiphelp5("Bin width:","Same width for every selected variable (in the units of the transformed values)."),value=1,min=0,step=0.1))
                     )),
           box_caret(ns("hist_display"),title="Display",color="#c3cc74ff",
                     div(
                       pickerInput_fromtop(ns("layout"),tiphelp5("Variables:","Single histogram: the values of all selected variables pooled into one distribution, to see the data as a whole. One panel per variable: each variable with its own axis and bins. Overlaid: one color per variable on the same axis."),
                                           choices=c("Single histogram (pooled)"="pooled","One panel per variable"="facets","Overlaid (one color per variable)"="overlay"),selected="pooled"),
                       pickerInput_fromtop(ns("ytype"),"Y axis:",choices=c("Count"="count","Density"="density","Percent"="percent"),selected="count"),
                       div(id=ns("position_box"),
                           pickerInput_fromtop(ns("position"),"Groups:",choices=c("Overlaid"="overlay","Stacked"="stack","Side by side"="dodge","Panels"="facet"),selected="overlay")),
                       checkboxInput(ns("density"),tiphelp5("Density curve","Kernel density estimate, scaled to the Y axis."),value=FALSE),
                       checkboxInput(ns("normal"),tiphelp5("Normal curve","Normal distribution with the mean and SD of the data (dashed), to compare with the histogram."),value=FALSE),
                       div(style="display: flex; gap: 10px",
                           checkboxInput(ns("mean_line"),"Mean",value=FALSE),
                           checkboxInput(ns("median_line"),"Median (dotted)",value=FALSE)),
                       checkboxInput(ns("rug"),"Rug (observations)",value=FALSE)
                     )),
           box_caret(ns("hist_style"),title="Plot options",color="#c3cc74ff",hide_content=TRUE,
                     div(
                       div(style="display: flex; gap: 8px; flex-wrap: wrap",
                           colourpicker::colourInput(ns("fill"),"Fill:",value="#77AADD",showColour="background",allowTransparent=TRUE,width="110px"),
                           colourpicker::colourInput(ns("border"),"Border:",value="black",showColour="background",allowTransparent=TRUE,width="110px"),
                           colourpicker::colourInput(ns("line_color"),"Lines:",value="#B2182B",showColour="background",width="110px")),
                       pickerInput_fromtop_live(ns("palette"),"Palette (groups):",choices=NULL),
                       numericInput(ns("alpha"),"Alpha:",value=0.8,min=0,max=1,step=0.1),
                       pickerInput_fromtop(ns("theme"),"Theme:",choices=c("theme_bw","theme_light","theme_minimal","theme_classic","theme_grey"),selected="theme_bw"),
                       numericInput(ns("base_size"),"Base size:",value=12,min=6,step=1),
                       textInput(ns("title"),"Title:",value=""),
                       textInput(ns("xlab"),"X label:",value="Value"),
                       textInput(ns("ylab"),"Y label:",value=""),
                       checkboxInput(ns("free_y"),"Free Y scales",value=TRUE),
                       div(style="display: flex; gap: 8px; flex-wrap: wrap",
                           numericInput(ns("ncol"),tiphelp5("Columns:","Number of panel columns; empty = automatic."),value=NA,min=1,step=1,width="100px"),
                           numericInput(ns("x_angle"),"X angle:",value=0,min=0,max=90,step=15,width="90px"),
                           numericInput(ns("height"),tiphelp5("Height:","Minimum height; it grows with the number of panels."),value=450,min=200,step=20,width="100px")),
                       pickerInput_fromtop(ns("legend"),"Legend:",choices=c("right","bottom","top","left","none"),selected="right")
                     ))
    ),
    column(8,class="mp0",
           box_caret(ns("hist_plot"),title="Histogram",
                     button_title=actionLink(ns("down_plot"),span("Download plot",icon("fas fa-download"))),
                     div(uiOutput(ns("note")),uiOutput(ns("plot_ui")))),
           box_caret(ns("hist_table"),title="Summary",
                     button_title=actionLink(ns("down_table"),span("Download table",icon("fas fa-table"))),
                     div(style="overflow-x: auto; max-height: 300px; overflow-y: auto",tableOutput(ns("summary"))))
    )
  )
}

desctools_tab12$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    ns<-session$ns
    for(b in c("hist_setup","hist_bins","hist_display","hist_plot","hist_table")) box_caret_server(b)
    box_caret_server("hist_style",hide_content=TRUE)
    first_or<-function(sel,choices) if(length(sel)==1&&sel%in%choices) sel else unname(choices[1])

    observeEvent(vals$saved_data,{
      ok<-vapply(vals$saved_data,function(d) any(vapply(d,is.numeric,logical(1))),logical(1))
      ch<-names(vals$saved_data)[ok]
      updatePickerInput(session,"data",choices=ch,selected=first_or(isolate(input$data)%||%vals$cur_data,ch))
    })
    data<-reactive({
      req(input$data%in%names(vals$saved_data))
      vals$saved_data[[input$data]]
    })
    num_vars<-reactive({
      d<-data()
      colnames(d)[vapply(d,is.numeric,logical(1))]
    })
    # default selection: every variable for the single (pooled) histogram, the first 15
    # for panels / overlaid variables; a selection changed by the user is kept
    auto_vars<-reactiveVal(NULL)
    default_vars<-function(ch){
      if(identical(isolate(input$layout)%||%"pooled","pooled")) ch else ch[seq_len(min(15,length(ch)))]
    }
    observeEvent(num_vars(),{
      ch<-num_vars()
      old<-isolate(input$vars)
      user_sel<-length(old)&&all(old%in%ch)&&!setequal(old,isolate(auto_vars())%||%character(0))
      sel<-if(user_sel) old else default_vars(ch)
      auto_vars(sel)
      updatePickerInput(session,"vars",choices=ch,selected=sel)
    })
    observeEvent(input$layout,ignoreInit=TRUE,{
      if(!setequal(input$vars%||%character(0),auto_vars()%||%character(0))) return()
      sel<-default_vars(num_vars())
      auto_vars(sel)
      updatePickerInput(session,"vars",selected=sel)
    })
    observeEvent(data(),{
      fac<-attr(data(),"factors")
      ch<-c("None"="none",if(!is.null(fac)) colnames(fac))
      updatePickerInput(session,"group",choices=ch,selected=first_or(isolate(input$group),ch))
    })
    observeEvent(vals$newcolhabs,{
      updatePickerInput(session,"palette",choices=vals$colors_img$val,choicesOpt=list(content=vals$colors_img$img),
                        selected=first_or(isolate(input$palette)%||%"turbo",vals$colors_img$val))
    })
    observe({
      shinyjs::toggle("n_box",condition=identical(input$method,"n"))
      shinyjs::toggle("width_box",condition=identical(input$method,"width"))
      shinyjs::toggle("position_box",condition=!identical(input$group%||%"none","none"))
    })

    long<-reactive({
      d<-data()
      vars<-input$vars[input$vars%in%num_vars()]
      validate(need(length(vars)>0,"Select at least one numeric variable."))
      g<-if(identical(input$group%||%"none","none")) factor(rep("All",nrow(d))) else{
        fac<-attr(d,"factors")
        req(input$group%in%colnames(fac))
        g0<-fac[rownames(d),input$group]
        if(is.factor(g0)) g0 else factor(g0)
      }
      out<-do.call(rbind,lapply(vars,function(v) data.frame(variable=v,value=d[[v]],group=g,stringsAsFactors=FALSE)))
      out$variable<-factor(out$variable,levels=vars)
      n0<-sum(!is.na(out$value))
      out$value<-switch(input$transf%||%"none",
                        log10=suppressWarnings(ifelse(out$value>0,log10(out$value),NA)),
                        sqrt=suppressWarnings(ifelse(out$value>=0,sqrt(out$value),NA)),
                        out$value)
      out<-out[is.finite(out$value)&!is.na(out$group),,drop=FALSE]
      validate(need(nrow(out)>0,"No finite values to plot."))
      out$group<-droplevels(out$group)
      # all the levels, so each class keeps its colour (gg_desc_hist)
      attr(out,"group_levels")<-levels(g)
      layout<-input$layout%||%"pooled"
      if(identical(layout,"pooled")&&length(vars)>1){
        out$variable<-factor(if(length(vars)==length(num_vars())) "All variables" else paste0(length(vars)," variables pooled"))
      }
      # overlaid: the variables become the colored groups (a grouping factor keeps the panels)
      if(identical(layout,"overlay")&&identical(input$group%||%"none","none")&&length(vars)>1){
        out$group<-out$variable
        out$variable<-factor("Variables")
        attr(out,"var_groups")<-TRUE
      }
      attr(out,"n_dropped")<-n0-nrow(out)
      out
    })
    hist_plot<-reactive({
      l<-long()
      pal<-if(isTRUE(input$palette%in%names(vals$newcolhabs))) vals$newcolhabs[[input$palette]] else NULL
      ncol<-input$ncol
      if(is.null(ncol)||is.na(ncol)) ncol<-NULL
      gg_desc_hist(l,method=input$method%||%"sturges",n=input$nbins%||%20,width=input$width,
                   ytype=input$ytype%||%"count",position=input$position%||%"overlay",
                   density=isTRUE(input$density),normal=isTRUE(input$normal),
                   mean_line=isTRUE(input$mean_line),median_line=isTRUE(input$median_line),rug=isTRUE(input$rug),
                   fill=input$fill%||%"#77AADD",border=input$border%||%"black",alpha=input$alpha%||%0.8,
                   colors=pal,line_color=input$line_color%||%"#B2182B",
                   theme=input$theme%||%"theme_bw",base_size=input$base_size%||%12,title=input$title,
                   xlab=if(identical(input$transf%||%"none","none")) input$xlab else paste0(input$xlab," (",input$transf,")"),
                   ylab=if(nzchar(input$ylab%||%"")) input$ylab else NULL,
                   ncol=ncol,free_y=isTRUE(input$free_y),legend.position=input$legend%||%"right",
                   x_angle=input$x_angle%||%0,group_name=if(isTRUE(attr(l,"var_groups"))) "Variable" else if(identical(input$group,"none")) "Group" else input$group)
    })
    plot_height<-reactive({
      l<-tryCatch(long(),error=function(e) NULL)
      h<-input$height%||%450
      if(is.null(l)) return(h)
      nv<-length(levels(l$variable))
      ng<-length(levels(l$group))
      rows<-if(identical(input$position,"facet")&&ng>1) ng else{
        nc<-input$ncol
        if(is.null(nc)||is.na(nc)) nc<-ceiling(sqrt(nv))
        ceiling(nv/nc)
      }
      max(h,220*rows)
    })
    output$plot_ui<-renderUI({
      plotOutput(ns("plot"),height=paste0(plot_height(),"px"))
    })
    output$plot<-renderPlot({
      # evaluated before print() (an S4 generic in the app) so req()/validate() stay silent
      p<-hist_plot()
      suppressWarnings(suppressMessages(print(p)))
    })
    output$note<-renderUI({
      l<-long()
      notes<-character(0)
      if(isTRUE(attr(l,"n_dropped")>0)) notes<-c(notes,paste0(attr(l,"n_dropped")," value(s) removed (missing",if(!identical(input$transf,"none")) ", or invalid for the transformation" else "",")."))
      nv<-length(input$vars)
      if(identical(input$layout%||%"pooled","pooled")&&nv>1) notes<-c(notes,paste0("The values of the ",nv," selected variables are pooled into a single distribution; variables with different units or scales dominate different parts of the axis (choose One panel per variable to see them separately)."))
      if(identical(input$layout,"overlay")&&!identical(input$group%||%"none","none")) notes<-c(notes,"With Group by, the variables are shown in panels; choose Group by = None to overlay them.")
      if(identical(input$method,"width")&&length(levels(l$variable))>1) notes<-c(notes,"The same bin width is used for every variable; choose a rule or a number of bins when the variables have different scales.")
      if(!length(notes)) return(NULL)
      div(style="font-size: 11px; color: #8a6d3b; padding: 0px 5px 4px 5px",icon("circle-info")," ",paste(notes,collapse=" "))
    })
    hist_summary<-reactive({
      p<-hist_plot()
      desc_hist_summary(long(),attr(p,"breaks"))
    })
    output$summary<-renderTable({
      hist_summary()
    },digits=4,striped=TRUE,bordered=TRUE,spacing="xs",na="")

    observeEvent(input$down_plot,ignoreInit=TRUE,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      callModule(module_server_figs,"downfigs",vals=vals,generic=hist_plot(),message="Histogram",name_c="histogram",datalist_name=input$data)
    })
    observeEvent(input$down_table,ignoreInit=TRUE,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      callModule(module_server_downcenter,"downcenter",vals=vals,message="Download histogram summary",data=hist_summary(),name=paste0("histogram_summary_",input$data))
    })
  })
}

# Logic for tab 11 - Scatter plot
# X and Y can come from different Datalists (matched by observation ID); X can be a
# Numeric-Attribute variable or a Temporal-Attribute column. Points can be colored by a
# factor or a numeric variable, summarised (mean +/- SE/SD at each X) and fitted with trends.
desctools_tab11<-list()
desctools_tab11$ui<-function(id){
  ns<-NS(id)
  div(
    div(class="model_setup",
        box_caret(ns("sc_setup"),inline=F,
                  color="#374061ff",
                  title="Setup",
                  div(
                    div(style="display: flex;gap: 10px;height: 50px",class="setup_box",
                        div(class="picker-flex picker-before-x",
                            pickerInput_fromtop(ns("x_dl"),"Datalist:",choices=NULL,options=shinyWidgets::pickerOptions(liveSearch=TRUE))),
                        div(class="picker-flex",
                            pickerInput_fromtop(ns("x_attr"),"Attribute:",choices=NULL)),
                        div(class="picker-flex",
                            pickerInput_fromtop(ns("x_var"),"Variable:",choices=NULL,options=shinyWidgets::pickerOptions(liveSearch=TRUE))),
                        div(style="padding-top: 22px",
                            tiphelp_icon(actionLink(ns("swap"),icon("arrow-right-arrow-left")),"Swap X and Y","right"))
                    ),
                    div(style="display: flex;gap: 10px;height: 50px",class="setup_box",
                        div(class="picker-flex picker-before-y",
                            pickerInput_fromtop(ns("y_dl"),tiphelp5("Datalist:","Only Datalists sharing observations (IDs) with the X Datalist are listed; observations are matched by their IDs."),choices=NULL,options=shinyWidgets::pickerOptions(liveSearch=TRUE))),
                        div(class="picker-flex",
                            pickerInput_fromtop(ns("y_attr"),"Attribute:",choices=NULL)),
                        div(class="picker-flex",
                            pickerInput_fromtop(ns("y_var"),"Variable:",choices=NULL,options=shinyWidgets::pickerOptions(liveSearch=TRUE)))
                    ),
                    uiOutput(ns("xy_check"))
                  ))
    ),
    column(4,class="mp0",style="height: calc(100vh - 300px);overflow: auto",
           box_caret(ns("sc_model"),title="Regression",color="#c3cc74ff",
                     div(
                       pickerInput_fromtop(ns("model"),tiphelp5("Model",desc_scatter_model_help),choices=desc_scatter_model_choices,selected="none"),
                       div(id=ns("model_opts"),
                           div(id=ns("extra_box"),
                               virtualPicker_unique(ns("extra"),tiphelp5("Additional predictors","Multiple regression: other numeric variables of the X Datalist added to the model (linear and polynomial models)."),choices=NULL,multiple=TRUE)),
                           div(style="display: flex; gap: 8px",
                               pickerInput_fromtop(ns("band"),"Band:",choices=c("Confidence"="confidence","Prediction"="prediction","None"="none"),selected="confidence",width="130px"),
                               numericInput(ns("level"),"Level:",value=0.95,min=0.5,max=0.999,step=0.01,width="90px")),
                           colourpicker::colourInput(ns("fit_color"),"Line (no groups):",value="#B2182B",showColour="background"),
                           checkboxInput(ns("show_eq"),"Show equation and R2 on the plot",value=FALSE)
                       )
                     )),
           div(id=ns("sc_time_wrap"),
               box_caret(ns("sc_time"),title="Time",color="#c3cc74ff",
                         div(
                           uiOutput(ns("time_info")),
                           div(id=ns("tc_var_box"),
                               pickerInput_fromtop(ns("tc_var"),tiphelp5("Time column","Temporal-Attribute column used by the checks of this box."),choices=NULL)),
                           pickerInput_fromtop(ns("season"),tiphelp5("Remove seasonal cycle","Replaces X, Y (and the additional predictors) by their anomalies: each value minus the mean of its phase of the cycle (e.g. of its month). Use it when a shared seasonal cycle could drive the relationship. Only cycles covered at least twice by the data are listed. A temporal X is not changed."),
                                               choices=c("None"="none"),selected="none"),
                           em(style="font-size: 11px; color: #555555","When there is time, the Model and Correlation tables also check the autocorrelation of the residuals and give p-values with the effective number of independent time steps.")
                         ))),
           box_caret(ns("sc_color"),
                     title=span(style="display: inline-block",class="checktitle",
                                checkboxInput(ns("use_color"),label=strong("Color points"),value=FALSE,width="150px")),
                     color="#c3cc74ff",
                     div(id=ns("color_out"),
                         pickerInput_fromtop_live(ns("palette"),"Palette:",choices=NULL),
                         points_color_source$ui(ns("sc_col")),
                         div(id=ns("facet_box"),checkboxInput(ns("facet"),"One panel per group",value=FALSE)),
                         em(style="font-size: 11px; color: #555555","With a Factor-Attribute, the regression and the statistics are computed for each group.")
                     )),
           box_caret(ns("sc_style"),title="Plot options",color="#c3cc74ff",hide_content=TRUE,
                     div(
                       div(style="display: flex; gap: 8px; flex-wrap: wrap",
                           numericInput(ns("point_size"),"Point:",value=2,min=0,step=0.2,width="90px"),
                           numericInput(ns("alpha"),"Alpha:",value=0.7,min=0,max=1,step=0.1,width="90px"),
                           numericInput(ns("base_size"),"Base size:",value=12,min=6,step=1,width="100px")),
                       colourpicker::colourInput(ns("line_color"),"Points (no groups):",value="#05668D",showColour="background"),
                       pickerInput_fromtop(ns("theme"),"Theme:",choices=c("theme_bw","theme_light","theme_minimal","theme_classic","theme_grey"),selected="theme_bw"),
                       textInput(ns("title"),"Title:",value=""),
                       textInput(ns("xlab"),"X label:",value=""),
                       textInput(ns("ylab"),"Y label:",value=""),
                       pickerInput_fromtop(ns("legend"),"Legend:",choices=c("right","bottom","top","left","none"),selected="right"),
                       div(style="display: flex; gap: 8px; flex-wrap: wrap",
                           numericInput(ns("x_angle"),"X angle:",value=0,min=0,max=90,step=15,width="90px"),
                           numericInput(ns("height"),"Height:",value=480,min=200,step=20,width="90px"))
                     ))
    ),
    column(8,class="mp0",
           box_caret(ns("sc_plot"),title="Plot",
                     button_title=actionLink(ns("down_plot"),span("Download plot",icon("fas fa-download"))),
                     button_title2=radioGroupButtons(ns("view"),NULL,c("Y vs X"="scatter","Observed vs fitted"="obs_fit","Residuals"="resid","Q-Q"="qq")),
                     div(uiOutput(ns("note")),uiOutput(ns("plot_ui")))),
           box_caret(ns("sc_fit"),title="Model",
                     button_title=span(actionLink(ns("down_metrics"),span("Download fit",icon("fas fa-table"))),
                                       actionLink(ns("down_coefs"),span("Download coefficients",icon("fas fa-table")),style="margin-left: 10px")),
                     div(style="overflow-x: auto",
                         uiOutput(ns("fit_notes")),
                         tableOutput(ns("fit_metrics")),
                         tableOutput(ns("fit_coefs")))),
           box_caret(ns("sc_table"),title="Correlation",
                     button_title=actionLink(ns("down_table"),span("Download table",icon("fas fa-table"))),
                     div(style="overflow-x: auto",tableOutput(ns("stats")),uiOutput(ns("stats_note"))))
    )
  )
}

desctools_tab11$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    ns<-session$ns
    for(b in c("sc_setup","sc_model","sc_time","sc_color","sc_plot","sc_fit","sc_table")) box_caret_server(b)
    box_caret_server("sc_style",hide_content=TRUE)

    first_or<-function(sel,choices) if(length(sel)==1&&sel%in%choices) sel else unname(choices[1])
    # Datalists usable on X: at least one attribute with variables
    x_dl_choices<-reactive({
      req(length(vals$saved_data)>0)
      ok<-vapply(vals$saved_data,function(d) length(desc_scatter_attrs(d,"x"))>0,logical(1))
      names(vals$saved_data)[ok]
    })
    # Datalists usable on Y: share >= 2 observation IDs with X
    y_dl_info<-function(xd){
      n<-desc_scatter_partners(vals$saved_data,rownames(xd))
      ok<-n>=2&vapply(vals$saved_data,function(d) length(desc_scatter_attrs(d,"y"))>0,logical(1))
      list(choices=names(vals$saved_data)[ok],sub=paste0(n[ok],"/",nrow(xd)," IDs"))
    }
    var_choices<-function(d,attr_name){
      tab<-desc_scatter_table(d,attr_name)
      if(is.null(tab)) character(0) else colnames(tab)
    }
    # full update of one axis (also used by Swap, so that every picker is set at once)
    set_axis<-function(axis,dl,attr_name=NULL,var=NULL){
      if(identical(axis,"x")){
        ch<-x_dl_choices()
      } else{
        req(input$x_dl%in%names(vals$saved_data))
        info<-y_dl_info(vals$saved_data[[input$x_dl]])
        ch<-info$choices
      }
      dl<-first_or(dl,ch)
      if(identical(axis,"x")){
        updatePickerInput(session,"x_dl",choices=ch,selected=dl)
      } else{
        updatePickerInput(session,"y_dl",choices=ch,selected=dl,choicesOpt=list(subtext=info$sub))
      }
      if(is.null(dl)||is.na(dl)) return(invisible())
      d<-vals$saved_data[[dl]]
      attrs<-desc_scatter_attrs(d,axis)
      attr_name<-first_or(attr_name,attrs)
      updatePickerInput(session,paste0(axis,"_attr"),choices=attrs,selected=attr_name)
      vars<-var_choices(d,attr_name)
      if(identical(axis,"y")&&is.null(var)&&identical(dl,isolate(input$x_dl))&&identical(attr_name,isolate(input$x_attr)))
        var<-setdiff(vars,isolate(input$x_var))[1]
      updatePickerInput(session,paste0(axis,"_var"),choices=vars,selected=first_or(var,vars))
    }

    observeEvent(x_dl_choices(),{
      ch<-x_dl_choices()
      updatePickerInput(session,"x_dl",choices=ch,selected=first_or(isolate(input$x_dl)%||%vals$cur_data,ch))
    })
    x_data<-reactive({
      req(input$x_dl%in%names(vals$saved_data))
      vals$saved_data[[input$x_dl]]
    })
    y_data<-reactive({
      req(input$y_dl%in%names(vals$saved_data))
      vals$saved_data[[input$y_dl]]
    })
    observeEvent(x_data(),{
      attrs<-desc_scatter_attrs(x_data(),"x")
      updatePickerInput(session,"x_attr",choices=attrs,selected=first_or(isolate(input$x_attr),attrs))
    })
    observeEvent(list(x_data(),vals$saved_data),{
      info<-y_dl_info(x_data())
      updatePickerInput(session,"y_dl",choices=info$choices,choicesOpt=list(subtext=info$sub),
                        selected=first_or(isolate(input$y_dl)%||%isolate(input$x_dl),info$choices))
    })
    observeEvent(y_data(),{
      attrs<-desc_scatter_attrs(y_data(),"y")
      updatePickerInput(session,"y_attr",choices=attrs,selected=first_or(isolate(input$y_attr),attrs))
    })
    x_table<-reactive({
      req(input$x_attr%in%desc_scatter_attrs(x_data(),"x"))
      desc_scatter_table(x_data(),input$x_attr)
    })
    y_table<-reactive({
      req(input$y_attr%in%desc_scatter_attrs(y_data(),"y"))
      desc_scatter_table(y_data(),input$y_attr)
    })
    observeEvent(x_table(),{
      ch<-colnames(x_table())
      updatePickerInput(session,"x_var",choices=ch,selected=first_or(isolate(input$x_var),ch))
    })
    observeEvent(y_table(),{
      ch<-colnames(y_table())
      sel<-isolate(input$y_var)
      if(!length(sel)||!sel%in%ch){
        sel<-if(identical(input$y_dl,isolate(input$x_dl))&&identical(input$y_attr,isolate(input$x_attr))) setdiff(ch,isolate(input$x_var))[1] else ch[1]
      }
      updatePickerInput(session,"y_var",choices=ch,selected=first_or(sel,ch))
    })
    observeEvent(input$swap,ignoreInit=TRUE,{
      if(identical(input$x_attr,"time")){
        showNotification("A Temporal-Attribute can only be used on the X axis.",type="warning")
        return()
      }
      new_x<-list(dl=input$y_dl,attr=input$y_attr,var=input$y_var)
      new_y<-list(dl=input$x_dl,attr=input$x_attr,var=input$x_var)
      set_axis("x",new_x$dl,new_x$attr,new_x$var)
      # the Y choices depend on the new X Datalist
      xd<-vals$saved_data[[new_x$dl]]
      info<-y_dl_info(xd)
      updatePickerInput(session,"y_dl",choices=info$choices,choicesOpt=list(subtext=info$sub),selected=first_or(new_y$dl,info$choices))
      attrs<-desc_scatter_attrs(vals$saved_data[[new_y$dl]],"y")
      updatePickerInput(session,"y_attr",choices=attrs,selected=first_or(new_y$attr,attrs))
      vars<-var_choices(vals$saved_data[[new_y$dl]],first_or(new_y$attr,attrs))
      updatePickerInput(session,"y_var",choices=vars,selected=first_or(new_y$var,vars))
    })

    observeEvent(vals$newcolhabs,{
      updatePickerInput(session,"palette",choices=vals$colors_img$val,choicesOpt=list(content=vals$colors_img$img),
                        selected=first_or(isolate(input$palette)%||%"turbo",vals$colors_img$val))
    })

    x_vec<-reactive({
      req(input$x_var%in%colnames(x_table()))
      desc_scatter_vector(x_table(),input$x_var,input$x_attr)
    })
    y_vec<-reactive({
      req(input$y_var%in%colnames(y_table()))
      desc_scatter_vector(y_table(),input$y_var,input$y_attr)
    })

    # time of the observations: the temporal X, or a column of the Temporal-Attribute
    # of the X Datalist (or of the Y Datalist)
    time_attr_table<-reactive({
      tt<-attr(x_data(),"time")
      if(is.null(tt)||!ncol(tt)) tt<-attr(y_data(),"time")
      if(is.null(tt)||!ncol(tt)) return(NULL)
      as.data.frame(tt)
    })
    observeEvent(time_attr_table(),{
      ch<-colnames(time_attr_table())
      updatePickerInput(session,"tc_var",choices=ch,selected=first_or(isolate(input$tc_var),ch))
    })
    time_vec<-reactive({
      if(identical(input$x_attr,"time")) return(tryCatch(x_vec(),error=function(e) NULL))
      tt<-time_attr_table()
      if(is.null(tt)||!isTRUE(input$tc_var%in%colnames(tt))) return(NULL)
      v<-tryCatch(desc_scatter_vector(tt,input$tc_var,"time"),error=function(e) NULL)
      if(!inherits(v,c("Date","POSIXt"))) return(NULL)
      v
    })
    time_struct<-reactive({
      tv<-time_vec()
      if(is.null(tv)) return(NULL)
      ids<-tryCatch(xy_ids(),error=function(e) NULL)
      desc_time_structure(tv[names(tv)%in%ids])
    })
    observeEvent(time_struct(),{
      ch<-c("None"="none",time_struct()$cycles)
      updatePickerInput(session,"season",choices=ch,selected=first_or(isolate(input$season),ch))
    })
    season_cycle<-reactive({
      cy<-input$season%||%"none"
      if(identical(cy,"none")||!isTRUE(cy%in%time_struct()$cycles)) "none" else cy
    })
    output$time_info<-renderUI({
      st<-time_struct()
      txt<-desc_time_structure_text(st)
      if(is.null(txt)) return(div(style="font-size: 11px; color: #8a6d3b",em("The selected time column could not be read as dates.")))
      if(!isTRUE(st$regular)) txt<-c(txt,"With irregular spacing, the lag-1 autocorrelation of residuals is approximate.")
      div(style="font-size: 11px; color: #555555; padding-bottom: 4px",lapply(txt,function(t) div(icon("clock")," ",t)))
    })
    same_var<-reactive({
      identical(input$x_dl,input$y_dl)&&identical(input$x_attr,input$y_attr)&&identical(input$x_var,input$y_var)
    })

    # additional predictors (multiple regression): numeric variables of the X Datalist
    observeEvent(list(x_data(),input$x_var,input$x_attr,input$y_var,input$y_dl),{
      ch<-colnames(desc_scatter_table(x_data(),"numeric"))
      drop<-if(identical(input$x_attr,"numeric")) input$x_var else NULL
      if(identical(input$y_dl,input$x_dl)&&identical(input$y_attr,"numeric")) drop<-c(drop,input$y_var)
      ch<-setdiff(ch,drop)
      shinyWidgets::updateVirtualSelect("extra",choices=ch,selected=base::intersect(isolate(input$extra),ch),session=session)
    })
    extra_df<-reactive({
      if(!isTRUE(input$model%in%desc_scatter_multi)||!length(input$extra)) return(NULL)
      tab<-desc_scatter_table(x_data(),"numeric")
      v<-base::intersect(input$extra,colnames(tab))
      if(!length(v)) return(NULL)
      tab[,v,drop=FALSE]
    })

    # coloring: Datalists must contain every observation shared by X and Y
    xy_ids<-reactive({
      xd<-x_data()
      yd<-y_data()
      base::intersect(rownames(xd),rownames(yd))
    })
    color_base<-reactive({
      ids<-xy_ids()
      validate(need(length(ids)>0,"X and Y have no observation IDs in common."))
      d<-data.frame(row.names=ids)
      attr(d,"datalist")<-input$x_dl
      d
    })
    color_df<-points_color_source$server("sc_col",vals,color_base)
    color_is_factor<-reactive(isTRUE(input$use_color)&&identical(input[["sc_col-attr"]],"factor"))

    observe({
      shinyjs::toggle("color_out",condition=isTRUE(input$use_color))
      shinyjs::toggle("facet_box",condition=color_is_factor())
      shinyjs::toggle("model_opts",condition=!identical(input$model,"none"))
      shinyjs::toggle("extra_box",condition=isTRUE(input$model%in%desc_scatter_multi))
      shinyjs::toggle("sc_time_wrap",condition=!is.null(tryCatch(time_vec(),error=function(e) NULL)))
      shinyjs::toggle("tc_var_box",condition=!identical(input$x_attr,"time"))
    })

    # setup check: what is matched, and what does not make sense
    output$xy_check<-renderUI({
      xd<-x_data()
      yd<-y_data()
      ids<-xy_ids()
      block<-character(0)
      info<-paste0("X: ",nrow(xd)," obs. | Y: ",nrow(yd)," obs. | ",length(ids)," matched by ID")
      if(isTRUE(same_var())) block<-c(block,"X and Y are the same variable. Choose another variable for one of the axes.")
      xv<-tryCatch(x_vec(),error=function(e) NULL)
      yv<-tryCatch(y_vec(),error=function(e) NULL)
      if(!is.null(xv)&&!is.null(yv)&&length(ids)){
        xs<-xv[ids]
        ys<-yv[ids]
        ok<-!is.na(xs)&!is.na(ys)
        if(sum(!ok)>0) info<-paste0(info," | ",sum(!ok)," with missing values")
        if(length(unique(xs[ok]))<2) block<-c(block,paste0("'",input$x_var,"' is constant in the matched observations."))
        if(length(unique(ys[ok]))<2) block<-c(block,paste0("'",input$y_var,"' is constant in the matched observations."))
        if(!identical(input$x_dl,input$y_dl)&&!isTRUE(same_var())&&sum(ok)>1&&!inherits(xv,c("Date","POSIXt"))&&isTRUE(all(xs[ok]==ys[ok])))
          block<-c(block,"X and Y have identical values (the same variable in both Datalists).")
      }
      div(
        div(style="padding: 2px 10px; font-size: 11px; color: #555555;",icon("circle-info")," ",info),
        if(length(block)) div(class="alert_warning",style="padding: 6px 10px; margin: 4px 0px; font-size: 12px;",
                              strong(icon("triangle-exclamation")," Check the setup:"),
                              tags$ul(style="margin: 2px 0px 0px 0px; padding-left: 18px;",lapply(block,tags$li)))
      )
    })

    sc_data<-reactive({
      # evaluated here (not lazily inside S4 generics of the app) so that req() stays silent
      xv<-x_vec()
      yv<-y_vec()
      validate(need(!isTRUE(same_var()),"X and Y are the same variable."))
      col<-if(isTRUE(input$use_color)) color_df() else NULL
      desc_scatter_data(xv,yv,col,extra_df(),time=time_vec(),cycle=season_cycle())
    })
    sc_fit<-reactive({
      df<-sc_data()
      if(identical(input$model%||%"none","none")) return(NULL)
      desc_scatter_fit(df,input$model,band=input$band%||%"confidence",level=input$level%||%0.95)
    })
    color_pal<-reactive({
      if(isTRUE(input$use_color)&&isTRUE(input$palette%in%names(vals$newcolhabs))) vals$newcolhabs[[input$palette]] else NULL
    })
    anom<-function(v) if(identical(season_cycle(),"none")) v else paste0(v," (anomaly)")
    xlab<-reactive(if(nzchar(input$xlab%||%"")) input$xlab else if(identical(input$x_attr,"time")) input$x_var else anom(input$x_var))
    ylab<-reactive(if(nzchar(input$ylab%||%"")) input$ylab else anom(input$y_var))

    sc_plot<-reactive({
      df<-sc_data()
      fr<-sc_fit()
      view<-input$view%||%"scatter"
      if(!identical(view,"scatter")){
        validate(need(!is.null(fr),"Choose a model in Regression to see the diagnostics."))
        return(gg_desc_scatter_diag(fr,view,colors=color_pal(),point_size=input$point_size%||%2,alpha=input$alpha%||%0.7,
                                    line_color=input$line_color%||%"#05668D",theme=input$theme%||%"theme_bw",
                                    base_size=input$base_size%||%12,title=input$title,legend.position=input$legend%||%"right",
                                    color_title=attr(df,"color_name"),color_levels=if(is.factor(df$color)) levels(df$color)))
      }
      gg_desc_scatter(
        df,fitres=fr,
        facet=isTRUE(input$facet)&&color_is_factor(),
        show_eq=isTRUE(input$show_eq),
        colors=color_pal(),color_breaks=if(isTRUE(input$use_color)) attr(color_df(),"breaks") else NULL,
        point_size=input$point_size%||%2,alpha=input$alpha%||%0.7,
        line_color=input$line_color%||%"#05668D",fit_color=input$fit_color%||%"#B2182B",
        theme=input$theme%||%"theme_bw",base_size=input$base_size%||%12,
        title=input$title,xlab=xlab(),ylab=ylab(),
        legend.position=input$legend%||%"right",
        x_angle=input$x_angle%||%0
      )
    })
    output$plot_ui<-renderUI({
      plotOutput(ns("plot"),height=paste0(input$height%||%480,"px"))
    })
    output$plot<-renderPlot({
      # evaluated before print() (an S4 generic in the app) so req()/validate() stay silent
      p<-sc_plot()
      suppressWarnings(suppressMessages(print(p)))
    })
    output$note<-renderUI({
      df<-sc_data()
      notes<-character(0)
      if(!identical(season_cycle(),"none")) notes<-c(notes,paste0("Anomalies: seasonal cycle (",names(time_struct()$cycles)[time_struct()$cycles==season_cycle()],") removed",if(identical(input$x_attr,"time")) " from Y." else " from X and Y."))
      if(length(unique(df$x))<0.8*nrow(df)) notes<-c(notes,paste0("X has repeated values (",length(unique(df$x))," distinct values for ",nrow(df)," observations), e.g. several observations per time step or site; observations sharing an X value may not be independent."))
      if(isTRUE(attr(df,"n_left_out")>0)) notes<-c(notes,paste0(attr(df,"n_left_out")," observation(s) without a match in both Datalists (or with missing values) were left out; ",nrow(df)," plotted."))
      if(!length(notes)) return(NULL)
      div(style="font-size: 11px; color: #8a6d3b; padding: 0px 5px 4px 5px",icon("circle-info")," ",paste(notes,collapse=" "))
    })

    output$fit_notes<-renderUI({
      fr<-sc_fit()
      if(is.null(fr)) return(div(style="font-size: 11px; color: #555555; padding: 5px",em("Choose a model in Regression to fit it to the data. The line drawn on the plot is the fitted model.")))
      notes<-fr$notes
      if(!length(notes)) return(NULL)
      div(style="font-size: 11px; color: #8a6d3b; padding: 2px 5px",icon("circle-info")," ",paste(notes,collapse=" "))
    })
    output$fit_metrics<-renderTable({
      fr<-sc_fit()
      req(!is.null(fr$metrics))
      fr$metrics
    },digits=4,striped=TRUE,bordered=TRUE,spacing="xs",na="")
    output$fit_coefs<-renderTable({
      fr<-sc_fit()
      req(!is.null(fr$coefs))
      fr$coefs
    },digits=4,striped=TRUE,bordered=TRUE,spacing="xs",na="")

    sc_stats<-reactive(desc_scatter_stats(sc_data()))
    output$stats<-renderTable({
      sc_stats()
    },digits=4,striped=TRUE,bordered=TRUE,spacing="xs",na="")
    output$stats_note<-renderUI({
      notes<-"Correlation tests of X and Y (by color group, when colored by a factor)."
      div(style="font-size: 11px; color: #555555",em(paste(notes,collapse=" ")))
    })

    out_name<-reactive(paste0(input$y_var,"_vs_",input$x_var))
    observeEvent(input$down_plot,ignoreInit=TRUE,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      callModule(module_server_figs,"downfigs",vals=vals,generic=sc_plot(),message="Scatter plot",
                 name_c=paste0("scatter_",out_name()),datalist_name=input$y_dl)
    })
    observeEvent(input$down_table,ignoreInit=TRUE,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      callModule(module_server_downcenter,"downcenter",vals=vals,message="Download correlation table",
                 data=sc_stats(),name=paste0("scatter_correlation_",out_name()))
    })
    observeEvent(input$down_metrics,ignoreInit=TRUE,{
      req(!is.null(sc_fit()$metrics))
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      callModule(module_server_downcenter,"downcenter",vals=vals,message="Download model fit",
                 data=sc_fit()$metrics,name=paste0("scatter_fit_",input$model,"_",out_name()))
    })
    observeEvent(input$down_coefs,ignoreInit=TRUE,{
      req(!is.null(sc_fit()$coefs))
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      callModule(module_server_downcenter,"downcenter",vals=vals,message="Download model coefficients",
                 data=sc_fit()$coefs,name=paste0("scatter_coefficients_",input$model,"_",out_name()))
    })
  })
}
