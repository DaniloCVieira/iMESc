#' The diversity_tool module provides a  framework for analyzing biodiversity data within the iMESc application.
#'
#' ## Key Features:
#' 1. Comprehensive Biodiversity Analysis:
#'    - Diversity Indices: Calculate various biodiversity metrics, including:
#'      - Species richness (S)
#'      - Shannon, Simpson, and Fisher diversity indices
#'      - Evenness metrics and dominance indices
#'      - Margalef and Chao1 estimators
#'    - Niche Analysis: Perform niche modeling using principal component analysis and redundancy analysis.
#'    - Simper Analysis: Assess species contributions to dissimilarities.
#'    - Indicator Species Analysis: Identify species that characterize specific ecological conditions or groups.
#'
#' 2. Interactive and Flexible Data Processing:
#'    - Dynamic selection of input datasets.
#'    - Intuitive UI for toggling analysis options, such as indices to calculate or visualization settings.
#'    - Integration of helper tooltips to explain indices and analysis steps.
#'
#' 3. Advanced Visualization and Outputs:
#'    - Generate publication-ready plots and tables for diversity indices, niche models, and Simper results.
#'    - Dynamic plots for indicator species and niche modeling with adjustable visualization parameters.
#'    - Create and save custom datalists directly from analysis results.
#'
#' 4. User-Focused Design:
#'    - Interactive tabs for different analysis workflows (Diversity Indices, Niche Analysis, Simper, Indicator Species).
#'    - Conditional UI elements adapt to user inputs for a streamlined experience.
#'    - Downloadable results in multiple formats.
#'
#' 5. Extensibility and Customization:
#'    - Easily integrates with existing datasets in the iMESc application.
#'
#' ## Usage:
#' - Diversity Indices: Select a dataset and indices to calculate biodiversity metrics interactively.
#' - Niche Analysis: Model species distributions using PCA or niche redundancy analysis.
#' - Simper Analysis: Explore species-specific contributions to group differences.
#' - Indicator Species: Identify species uniquely associated with specific conditions or groups.
#'
#' ## Notes:
#' - Some indices (e.g., Chao1, Fisher's alpha) require integer abundance data.

# Help of Biodiversity Tools > Niche Analysis
niche_help_content<-function(){
  div(style="font-size: 13px; line-height: 1.45",
      p("The Niche Analysis measures the ecological niche of each species in a multivariate environmental space with the ",
        strong("Outlying Mean Index (OMI)"),", or niche separation analysis (Doledec et al. 2000), computed with the ade4 package (Dray & Dufour 2007)."),
      h4("How it works"),
      tags$ol(
        tags$li("A PCA of the environmental variables defines the environmental space; each observation (site/sample) is a point in it."),
        tags$li("The niche centre of a species is the mean position of the observations, weighted by the abundance of the species."),
        tags$li("The OMI axes are the directions that best separate the niche centres from the mean environmental conditions of the study (the marginality of the species).")
      ),
      h4("Data"),
      tags$ul(
        tags$li(strong("Species: "),"abundance (or presence/absence) of each species (columns) in each observation (rows). Zero or positive values."),
        tags$li(strong("Environment: "),"environmental variables measured in the same observations (matched by ID)."),
        tags$li(strong("Standardize: "),"standardizes the environmental variables before the PCA (normed PCA). Keep it checked when the variables have different units or ranges, otherwise those with the largest values dominate the axes.")
      ),
      h4("Results"),
      tags$ul(
        tags$li(strong("Niche params: "),"for each species, ",em("inertia")," (total variability of its niche), ",em("OMI")," (marginality: distance between its niche centre and the mean conditions; large values = species of uncommon conditions), ",
                em("Tol")," (tolerance: niche breadth along the OMI axes; small values = specialists) and ",em("Rtol")," (residual tolerance: niche variability not explained by the OMI axes), with their percentages of the inertia."),
        tags$li(strong("Species, variable and site coordinates: "),"positions of the niche centres, of the environmental variables and of the observations on the OMI axes."),
        tags$li(strong("Axis upon niche axis: "),"the PCA axes projected on the OMI axes."),
        tags$li(strong("EBNB "),"(Vieira & Fonseca 2019): along one OMI axis (",em("Axis"),"), using the scores of the observations:",
                tags$ul(
                  tags$li(strong("NP"),", niche position: the mean score weighted by the abundance of the species;"),
                  tags$li(strong("NB"),", niche breadth: twice the abundance-weighted standard deviation around NP;"),
                  tags$li(strong("EB"),", environmental boundary: the range of the scores of the observations where the species occurs.")
                ),
                "Comparing NB with EB shows how concentrated the abundance of a species is within the range of conditions where it occurs. The plot shows NP (point), NB (solid bar) and EB (dashed bar) of the species chosen in 'Species shown'.")
      ),
      h4("References"),
      tags$ul(
        tags$li("Doledec S., Chessel D., Gimaret-Carpentier C. (2000). Niche separation in community analysis: a new method. Ecology 81(10): 2914-2927."),
        tags$li("Dray S., Dufour A.-B. (2007). The ade4 package: implementing the duality diagram for ecologists. Journal of Statistical Software 22(4): 1-20."),
        tags$li("Vieira D.C., Fonseca G. (2019). A simulation-based framework to explore the importance of non-selection and selection processes in structuring ecological communities. Oecologia 190(3): 535-545 (EB and NB).")
      )
  )
}
diversity_tool<-list()
diversity_tool$ui<-function(id){
  module_progress("Loading module: Diversity Tools")
  ns<-NS(id)
  div(

    h4("Biodiversity Tools",title_help(ns("bio_help"),"What each tab does: click for details"), class="imesc_title"),

    tabsetPanel(
      #selected="tab_isp",
      tabPanel(
        "1. Diversity indices",
        box_caret(ns("box_setup1"),inline=F,show_tittle=F,
                  color="#374061ff",
                  title="Setup",
                  div(
                    div(style="display: flex;height: 50px",class="setup_box picker-flex",
                        div(
                          style="display: flex;",
                          div(class="setup_box picker-flex picker-before-x",pickerInput_fromtop(ns("data_div"),"", choices=NULL,  options=shinyWidgets::pickerOptions(liveSearch =T)))
                        ),


                        uiOutput(ns('try_chao_fisher'))

                    ))),

        column(
          4,class="mp0",
          box_caret(ns('box1'),
                    title="Diversity indices",
                    color="#c3cc74ff",
                    div(
                      checkboxGroupInput(
                        ns("divInds"),
                        NULL,
                        choiceValues =list(
                          "N","S","Margalef","Simpson","InvSimpson","Shannon","Hlog2","Hlog10","J'","Dom_rel","Skewness",'Chao1','Fisher','BP'
                        ),
                        selected=c(
                          "N","S","Margalef","Simpson","InvSimpson","Shannon","Hlog2","Hlog10","J'","Dom_rel","Skewness",'Chao1','Fisher','BP'
                        ),
                        inline = F,

                        choiceNames =list(
                          span("N", actionLink(ns('Nhelp'),icon("fas fa-question-circle")), uiOutput(ns("Nhelp_text"))),
                          span("S",actionLink(ns('Shelp'),icon("fas fa-question-circle")), uiOutput(ns("Shelp_text"))),
                          span("Margalef",actionLink(ns('mhelp'),icon("fas fa-question-circle")), uiOutput(ns("mhelp_text"))),
                          span("Simpson",actionLink(ns('Dhelp'),icon("fas fa-question-circle")), uiOutput(ns("Dhelp_text"))),
                          span("InvSimpson",actionLink(ns('InvDhelp'),icon("fas fa-question-circle")), uiOutput(ns("InvDhelp_text"))),
                          span("Shannon",actionLink(ns('Hhelp'),icon("fas fa-question-circle")), uiOutput(ns("Hhelp_text"))),
                          span("Hlog2",actionLink(ns('Hloghelp'),icon("fas fa-question-circle")), uiOutput(ns("Hloghelp_text"))),
                          span("Hlog10",actionLink(ns('Hlog10help'),icon("fas fa-question-circle")), uiOutput(ns("Hlog10help_text"))),
                          span("J",actionLink(ns('Jhelp'),icon("fas fa-question-circle")), uiOutput(ns("Jhelp_text"))),

                          span("Dom_rel",actionLink(ns('Domhelp'),icon("fas fa-question-circle")), uiOutput(ns("Domhelp_text"))),
                          span("Skewness",actionLink(ns('Skhelp'),icon("fas fa-question-circle")),uiOutput(ns("Skhelp_text"))),
                          span("Chao1",actionLink(ns('Chao1help'),icon("fas fa-question-circle")),uiOutput(ns("Chao1help_text"))),
                          span("Fisher",actionLink(ns('Fisherhelp'),icon("fas fa-question-circle")),uiOutput(ns("Fisherhelp_text"))),
                          span("BP",actionLink(ns('BPhelp'),icon("fas fa-question-circle")),uiOutput(ns("BPhelp_text")))
                        )


                      )
                    )
          )

        ),
        column(
          8,class="mp0",
          box_caret(ns('box2'),
                    title="Table",
                    button_title = actionLink(ns("download_table"),"Download",icon("download")),
                    div(style="width: 100%",


                        div(align="right",
                            span(actionLink(ns("tools_savediv"), "Create Datalist"),tiphelp("Create Datalist with Diversity results"))
                        ),
                        uiOutput(ns('div_results'))


                    )
          )

        )

      ),
      tabPanel('2. Niche Analysis',value="tab_omi",

               box_caret(
                 ns("box3_omi"),inline=F,
                 color="#374061ff",
                 title=span("Model Setup",actionLink(ns("niche_help"),icon("fas fa-question-circle"))),
                 div(

                   div(style="display: flex;gap:15px",class="setup_box picker-flex",

                       div(style="display: flex;",
                           div(tiphelp_icon(inline(tags$div("Species",class="trailab")),"Species data: the abundance (or presence/absence) of each species (columns) in each observation (rows). Values must be zero or positive.")),
                           pickerInput(ns("omi_X"),NULL, choices=NULL)),
                       div(style="text-align: center",
                           div(strong("~")),
                           div(actionLink(ns("rev_omi"),icon("arrow-right-arrow-left"),style=""))
                       ),
                       div(style="display: flex;",
                           div(tiphelp_icon(inline(tags$div("Environment",class="trailab")),"Environmental data: the variables measured in the same observations (matched by ID). A PCA of these variables defines the environmental space where the niches are measured.")),
                           pickerInput(ns("omi_Y"),NULL, choices=NULL)),
                       checkboxInput(ns("omi_scale"),tiphelp5("Standardize","Standardize the environmental variables before the PCA (normed PCA, each variable with mean 0 and variance 1). Keep it checked when the variables have different units or ranges; otherwise the variables with the largest values dominate the environmental axes."),value=TRUE),
                       actionButton(ns('run_niche'),"RUN")

                   )

                 )

               ),

               column(
                 4,class="mp0",
                 box_caret(
                   ns("box_niche_opt"),
                   title="Options",
                   color="#c3cc74ff",
                   div(div(class="radio_search radio_yellow",
                           radioGroupButtons(ns("show_niche"), "Show", choices = c("Plot","Table"))),

                       pickerInput(ns("omi_result"),tiphelp5("Result","Niche params: the niche parameters of each species (inertia, OMI, Tol, Rtol and their percentages). Species coordinates: the position of each species (its niche centre) on the OMI axes. Variable coordinates: the environmental variables on the OMI axes. Site coordinates: the observations on the OMI axes. Axis upon niche axis: the PCA axes projected on the OMI axes. EBNB: the environmental boundary (EB), niche breadth (NB) and niche position (NP) of each species along one OMI axis."),choices=c('Niche params',"species coordinates","variable coordinates","Site coordinates","Axis upon niche axis","EBNB"),selected="EBNB"),
                       # output id differs from the picker inside it (both were ebnb_pc)
                       uiOutput(ns("ebnb_pc_out")),
                       pickerInput_fromtop_live(ns("palette"),
                                                label = "Palette:",
                                                choices=NULL)
                   )
                 ),
                 div(id=ns("ebnb_obsel"),
                     box_caret(
                       ns("box6"),
                       title=tiphelp5("Species shown","Species shown in the EB/NB plot (the first 20 are selected). Select or deselect rows to change the plot."),
                       color="#c3cc74ff",
                       DT::dataTableOutput(ns('observation_selection'))

                     )
                 )

               ),
               column(8,class="mp0",
                      box_caret(
                        ns("box_niche_res"),
                        title="Results",
                        button_title = span(actionLink(ns('downp_perf'),"Download",icon('download')),actionLink(ns('omi_down'),'Download',icon('download'))),
                        div(align="right", tiphelp_icon(actionLink(ns('omi_save_datalist'),span("Create Datalist",icon("fas fa-file-signature"))),"Create a datalist with the results"),
                            uiOutput(ns('omi_plot1')),
                            uiOutput(ns('omi_tables'))

                        )
                      ))

      ),
      tabPanel('3. Simper Analysis',value="tab_simper",

               box_caret(
                 ns("box3_simper"),inline=F,
                 color="#374061ff",
                 title=span("Model Setup",actionLink(ns("simper_help"),icon("fas fa-question-circle"))),
                 div(
                   div(style="display: flex;gap:15px",class="setup_box picker-flex",
                       div(style="display: flex;",
                           div(tiphelp_icon(inline(tags$div("X",class="trailab")),"Species data: abundance (or presence/absence) of each species (columns) in each observation (rows).")),
                           pickerInput(ns("simper_X"),NULL, choices=NULL)),


                       div(style="display: flex;",
                           div(tiphelp_icon(inline(tags$div("Y",class="trailab")),"Datalist and Factor-Attribute column with the groups to compare (observations matched by ID).")),
                           pickerInput(ns("simper_Y"),NULL, choices=NULL),
                           pickerInput(ns("simper_group"),NULL, choices=NULL)),


                       actionButton(ns('run_simper'),"RUN"),
                       div(align="right",
                           div(pickerInput_fromtop(ns("simper_results"),"Results",choices=NULL)),
                       ),
                       div(
                         id=ns('save_simper_btn'),
                         class="save_changes",
                         actionButton(ns("save_simper"),icon("fas fa-save"))

                       )
                   )
                 )

               ),
               column(
                 4,class="mp0",
                 box_caret(
                   ns("box_simper_opt"),
                   title="Options",
                   color="#c3cc74ff",
                   div(
                     numericInput(ns('simper_permutations'),"Permutations",99),
                     pickerInput_fromtop(ns("simper_contrast"),"Show Contrast","All"),

                     numericInput(ns('simper_top'),"Top",10),
                     uiOutput(ns('simper_indicadoras')),
                     actionLink(ns("download_indicadoras"),"Download",icon("download"))

                   )
                 )


               ),
               column(8,class="mp0",
                      box_caret(
                        ns("box_simper_res"),
                        title="Results",
                        button_title = actionLink(ns('download_simper'),"Download",icon('download')),
                        div(align="right", tiphelp_icon(actionLink(ns('simper_create_dl'),span("Create Datalist",icon("fas fa-file-signature"))),"Create a datalist with the results"),

                            uiOutput(ns('simper_tables'))

                        )
                      ))

      ),
      tabPanel('4. Indicator species analysis',value="tab_isp",
               div(
                 id=ns("isp_install"),
                 div(emgray("This Tool requires",code('indicspecies'),emgray("package"))),
                 actionButton(ns("isp_install_run"),"Install")
               ),
               div(id=ns("isp_on"),
                   box_caret(
                     ns("box3_isp"),inline=F,
                     color="#374061ff",
                     title=span("Model Setup",actionLink(ns("isp_help"),icon("fas fa-question-circle"))),
                     div(
                       div(style="display: flex;gap:15px",class="setup_box picker-flex",
                           div(style="display: flex;",
                               div(tiphelp_icon(inline(tags$div("X",class="trailab")),"Species data: abundance (or presence/absence) of each species (columns) in each observation (rows).")),
                               pickerInput(ns("isp_X"),NULL, choices=NULL)),


                           div(style="display: flex;",
                               div(tiphelp_icon(inline(tags$div("Y",class="trailab")),"Datalist and Factor-Attribute column with the groups (e.g. habitats or clusters); observations matched by ID.")),
                               pickerInput(ns("isp_Y"),NULL, choices=NULL),
                               pickerInput(ns("isp_group"),NULL, choices=NULL))




                       )
                     )

                   ),
                   column(
                     4,class="mp0",
                     box_caret(
                       ns("box_isp1"),
                       title="Options",
                       color="#c3cc74ff",
                       div(
                         pickerInput(
                           ns("isp_method"),span('Method',tipright("<p>This functionality uses<code>multipatt</code> function from <code>indicspecies</code> package</p>")),
                           c("Multipart"="multipatt"
                             #"Indicators"='indicators'
                           )

                         ),
                         pickerInput(
                           ns("isp_func"),
                           span("Indicator Value",tiphelp_icon(actionLink(ns('isp_func_help'),icon("fas fa-question-circle")),"Click for details","right")),
                           choices = c("IndVal", "IndVal.g", "r", "r.g"),
                           selected="IndVal.g",
                           choicesOpt = list(

                             subtext = list(
                               "IndVal index",
                               "IndVal index, group-equalized (corrects for unequal group sizes)",
                               "Point-biserial correlation coefficient",
                               "Point-biserial correlation, group-equalized (corrects for unequal group sizes)"
                             )
                           )
                         ),
                         checkboxInput(ns("duleg"),tiphelp5('duleg',"If checked, site group combinations are not considered, only the original site groups, like in Dufrêne & Legendre (1997).")),

                         numericInput(ns('min.order'),span("min.order",tipright("The minimum order of site group combinations.Cannot be larger than max.order")),value=1),

                         numericInput(ns('max.order'),span("max.order",tipright("The maximum order of site group combinations to be considered")),value=2),
                         numericInput(ns("seed"), strong("seed",tiphelp_icon(icon("fas fa-question-circle"),"Seed of the permutations: the same seed gives the same p-values (default 123). Empty: a new random seed at each run.")), value =123, min=0, step=1),
                         numericInput(ns('isp_nperm'),span("nperm",tipright("Number of permutations")),value=199),
                         numericInput(ns('isp_pvalue'),span("Sig.level"),value=0.05)



                       )



                     ),
                     box_caret(
                       ns("box_isp2"),
                       title="Plot Options",
                       color="#c3cc74ff",
                       div(style="max-height: 250px; overflow-y: auto",
                           pickerInput_fromtop_live(ns("isp_palette"),
                                                    label = "Palette:",
                                                    choices=NULL),

                           pickerInput_fromtop(ns("isp_theme"),"Theme:",c('theme_bw','theme_grey','theme_linedraw','theme_light','theme_minimal','theme_classic')),
                           numericInput(ns("isp_base_size"),"Base size",value=12),
                           numericInput(ns("isp_min_size"),"min_size",value=1),
                           numericInput(ns("isp_max_size"),"max_size",value=12),
                           numericInput(ns('isp_xlab_rotate'),span("x text angle:", tiphelp6("Angle of the X-axis text labels. Empty: automatic (45 degrees when the group labels would overlap).")), NA,step=5),
                           numericInput(ns("hjust"),"hjust",value=0.5),
                           numericInput(ns("vjust"),"vjust",value=0.5),

                           textInput(ns('isp_title'),"title",""),
                           textInput(ns('isp_xlab'),"xlab",""),
                           textInput(ns('isp_ylab'),"ylab",""),
                           numericInput(ns("isp_axis.size"),"Axis label size",value=11),
                           numericInput(ns("isp_axis.text.size"),"Axis text size",value=11),








                       )



                     )


                   ),

                   column(
                     8,class="mp0",
                     box_caret(
                       ns("box_isp_res"),
                       title="Results:",
                       button_title2= radioGroupButtons(ns("isp_results"),NULL,c("Plot","Summary","Results")
                       ),

                       button_title = span(
                         actionLink(ns('download_plot_isp'),"Download",icon('download')),
                         actionLink(ns('isp_download_results'),"Download",icon("download"))
                       ),
                       div(
                         div(style="display: flex; gap: 20px",
                             div(actionButton(ns('run_isp'),"RUN >>")),
                             numericInput(ns('isp_top'),span("Top per group:",tipright("Number of species with highest indicator value to show")),value=10),

                         ),
                         tabsetPanel(
                           id=ns("isp_tabs"),
                           type="hidden",
                           tabPanel(
                             "Plot",
                             div(
                               div(
                                 checkboxInput(ns("isp_drop"),"drop levels",F),
                                 div(actionLink(ns('isp_order'),"Order labels")),
                                 div(style="position: absolute; top: 30px; right: 5px",align="right",
                                     div(tiphelp_icon(actionLink(ns('isp_create_dl'),span("Create Datalist"),icon("fas fa-file-signature")),"Create a datalist with the top species"))
                                 )
                               ),
                               uiOutput(ns('isp_plot'))
                             )

                           ),
                           tabPanel("Summary",
                                    uiOutput(ns('isp_tables'))
                           ),
                           tabPanel("Results",
                                    div(style="display: flex",
                                        pickerInput_fromtop(ns("isp_get_result"),"Show",c("Comb"="comb","Association strength"="str","Sign"="sign")),
                                        span(id=ns("tip_isp_str"),
                                             tiphelp("The association strength for all combinations studied")
                                        ),
                                        span(id=ns("tip_isp_A"),
                                             tiphelp("\\'A\\' Component of indicator values.")
                                        ),
                                        span(id=ns("tip_isp_B"),
                                             tiphelp("\\'B\\' Component of indicator values.")
                                        ),
                                        span(id=ns("tip_isp_sign"),
                                             tiphelp("Data table with results of the best matching pattern, the association value and the degree of statistical significance of the association (i.e. p-values from permutation test). Note that p-values are not corrected for multiple testing")
                                        )
                                    ),
                                    div(style="overflow-y: auto",
                                        uiOutput(ns('isp_full_results'))
                                    )
                           )
                         ),



                       )
                     )
                   )

               ))
    ))

}
#' @export
diversity_tool$server<-function (id,vals ){
  moduleServer(id,function(input,output,session){
    ## isp

    library("vegan")

    observe({
      shinyjs::toggle('tip_isp_str',condition=input$isp_get_result=="str")
      shinyjs::toggle('tip_isp_A',condition=input$isp_get_result=="A")
      shinyjs::toggle('tip_isp_B',condition=input$isp_get_result=="B")
      shinyjs::toggle('tip_isp_sign',condition=input$isp_get_result=="sign")




    })
    observeEvent(input$isp_func,{

      if(input$isp_func%in%c("IndVal.g","IndVal")){
        choices<-c("Association strength"="str","A"='A',"B"="B","Sign"="sign")
      } else{
        choices<-c("Association strength"="str","Sign"="sign")
      }
      updatePickerInput(session,'isp_get_result',choices=choices, selected="sign")
    })

    observeEvent(input$isp_results,{
      updateTabsetPanel(session,'isp_tabs',selected=input$isp_results)
    })
    output$isp_full_results<-renderUI({
      result<-get_indicator_r.g()[[input$isp_get_result]]

      render_list(result)

    })



    observeEvent(input$simper_help,{
      showModal(modalDialog(
        title="SIMPER (similarity percentages)",
        easyClose=TRUE,
        footer=modalButton("Close"),
        div(style="font-size: 13px; line-height: 1.45",
            p("SIMPER (Clarke 1993; vegan::simper) answers: ",strong("which species make two groups of observations different?"),
              " For each pair of groups (a contrast), it splits the average Bray-Curtis dissimilarity between the groups into the contribution of each species."),
            p("Use it after finding that groups differ (e.g. with PERMANOVA or a cluster analysis) to see which species drive the difference."),
            h4("Reading the results"),
            tags$ul(
              tags$li(strong("average: "),"the contribution of the species to the dissimilarity between the two groups; ",strong("sd")," its standard deviation and ",strong("ratio")," = average/sd (a high ratio means the species contributes consistently across pairs of observations)."),
              tags$li(strong("ava, avb: "),"the mean abundance of the species in each group, i.e. which group it characterises."),
              tags$li(strong("cumsum: "),"the cumulative contribution: the few species that reach e.g. 70% explain most of the difference."),
              tags$li(strong("p: "),"the permutation p-value of the contribution (needs Permutations > 0).")
            ),
            p(strong("Discriminating species"),"(table under the options): species with p <= 0.1 in at least one contrast, assigned to the group where they are more abundant and ranked by their average contribution. ",
              strong("Top")," is the total number listed, shared among the groups; the Results table shows these species."),
            p(em("Caution: abundant species tend to have large contributions simply because they vary a lot; check ratio and p before interpreting a species as discriminating."),style="color: #5f6b75")
        )
      ))
    })

    observeEvent(input$bio_help,{
      showModal(modalDialog(
        title="Biodiversity Tools: what each tab does",
        easyClose=TRUE,size="l",
        footer=modalButton("Close"),
        div(style="font-size: 13px; line-height: 1.45",
            p("Classic analyses of community data: a Datalist with the observations (sites, samples) in rows and the species (or other taxa) in columns, as abundances or presence/absence. Groups and environmental variables can come from other Datalists, matched by observation ID."),
            help_tabs_table(list(
              c("1. Diversity indices","Abundance (N), richness (S), Margalef, Simpson, Shannon, Pielou's evenness (J'), dominance, Chao1, Fisher's alpha and other indices for each observation.","compare the diversity of sites, zones or periods (e.g. in a boxplot or a map)."),
              c("2. Niche Analysis","Outlying Mean Index (OMI): the position (marginality) and breadth (tolerance) of the niche of each species along the environmental gradients.","see which species are specialists or generalists and where they occur along the environment."),
              c("3. Simper Analysis","The contribution of each species to the Bray-Curtis dissimilarity between two groups of observations.","find the species that make groups different, e.g. after a PERMANOVA or a cluster analysis."),
              c("4. Indicator species analysis","The species associated with each group (or combination of groups), with their indicator value and a permutation test.","find the species typical of each habitat, zone or cluster.")
            )),
            p(style="margin-top: 10px; color: #5f6b75",em("The ? icon in the setup of tabs 2, 3 and 4 explains that analysis in detail. The Biodiversity Tools section of the help describes every option."))
        )
      ))
    })

    observeEvent(input$isp_help,{
      showModal(modalDialog(
        title="Indicator species analysis",
        easyClose=TRUE,
        footer=modalButton("Close"),
        div(style="font-size: 13px; line-height: 1.45",
            p("Indicator species analysis (indicspecies::multipatt) answers: ",strong("which species characterise each group of observations?"),
              " A species is a good indicator of a group when it occurs mainly in that group (specificity) and in most of its observations (fidelity). Each species is assigned to the group, or combination of groups, with which it is most strongly associated, and a permutation test says whether this association is stronger than expected by chance."),
            p("Use it to describe habitats, zones, seasons or clusters (e.g. from hierarchical clustering or a SOM) by their typical species. It complements SIMPER: SIMPER shows which species make two groups ",em("different"),"; indicator species shows which species are ",em("typical")," of each group."),
            h4("Settings"),
            tags$ul(
              tags$li(strong("X: "),"the species data (abundance or presence/absence); ",strong("Y: "),"the factor with the groups, matched to X by observation ID."),
              tags$li(strong("Indicator Value: "),"the association index; IndVal.g (default) suits groups of different sizes. The ? icon next to it describes each index."),
              tags$li(strong("min.order, max.order: "),"the combinations of groups tested: with max.order = 2, a species can also be an indicator of two groups together (e.g. two neighbouring habitats). ",strong("duleg")," tests the single groups only."),
              tags$li(strong("nperm, seed: "),"number of permutations of the test and its seed (the same seed gives the same p-values).")
            ),
            h4("Reading the results"),
            tags$ul(
              tags$li(strong("Plot: "),"the indicator species of each group or combination of groups; the bubble size is the indicator value. ",strong("Top per group")," limits the species shown."),
              tags$li(strong("Summary: "),"the species with p <= Sig.level in each group or combination, with the indicator value (",strong("stat"),") and the p-value, ordered by the indicator value. A name such as A+B means the species is associated with groups A and B together."),
              tags$li(strong("Results: "),"the full output of multipatt for all species.")
            ),
            p(em("Cautions: one test is run per species and the p-values are not corrected for multiple tests, so with many species a few will be significant by chance; prefer species with a high indicator value. Rare species can hardly be significant. If the groups were obtained by clustering the same species data, the test is circular and the p-values are too optimistic: use them only to rank the species."),style="color: #5f6b75")
        )
      ))
    })

    observeEvent(input$niche_help,{
      showModal(modalDialog(
        title="Niche Analysis",
        easyClose=TRUE,
        size="l",
        niche_help_content(),
        footer=modalButton("Close")
      ))
    })


    observeEvent(list(input$isp_X,input$isp_func),{
      updateTextInput(session,"isp_title",value=paste0(input$isp_X," (",input$isp_func,")"))
    })


    observeEvent(vals$newcolhabs,{
      updatePickerInput(session,'isp_palette', choices = vals$colors_img$val,choicesOpt = list(content = vals$colors_img$img),selected="turbo")
    })
    observe({

      shinyjs::toggle('isp_top',condition = input$isp_results=="Plot"&length(vals$indicators_on)>0 )
      shinyjs::toggle('isp_create_dl',condition = input$isp_results=="Plot"&length(vals$indicators_on)>0 )


      observe({
        cond<-length(cur_result())>0
        shinyjs::toggle('isp_order',condition = cond)
      })




      observeEvent(input$isp_reorder,{
        result<-cur_result()
        labels_y<-levels(result$var)
        labels_x<-levels(result$group)
        result$group<-factor(result$group,levels=input$isp_order_x)
        result$var<-factor(result$var,levels=input$isp_order_y)
        cur_result(result)
      })
      observeEvent(input$isp_order,{
        result<-cur_result()
        labels_y<-levels(result$var)
        labels_x<-levels(result$group)
        showModal(
          modalDialog(
            title="Reorder Indicator species labels",
            footer=div(actionButton(ns("isp_reorder"),"Update plot"),modalButton("Dismiss")),
            easyClose = T,
            tags$style(HTML("

            .rank-small-horizontal .rank-list{
boder: 1px solid red;
display: flex;
margin: 0px;padding: 2px;

            }

.rank-small .rank-list-item, .rank-small-horizontal .rank-list-item{
margin: 0px;padding: 0px;

font-size: 11px;
box-sizing: content-box;
max-width: fit-content;
height: fit-content;
background: white;
border: 1px solid royalblue;
cursor: move;
}


        ")),
            div(

              sortable::rank_list(
                text = "Y labels (Variables)",
                labels = labels_y,
                input_id = ns("isp_order_y"),
                options = sortable::sortable_options(multiDrag = TRUE),
                class="rank-small"
              ),
              div(style="display: flex; gap: 5px;align-items: center",
                  div("X labels (Groups)"),
                  sortable::rank_list(
                    text = NULL,
                    labels = labels_x,
                    input_id = ns("isp_order_x"),
                    options = sortable::sortable_options(multiDrag = TRUE),
                    class="rank-small-horizontal"
                  )
              )

            )
          )
        )
      })



      shinyjs::toggle('download_plot_isp',condition = input$isp_results=="Plot" )
      shinyjs::toggle('isp_download_results',condition = input$isp_results!="Plot" )


    })



    observeEvent(input$isp_create_dl,{

      data_o<-vals$saved_data[[input$isp_Y]]
      data<-vals$saved_data[[input$isp_X]]
      if(!isTRUE(input$isp_top>=1)){
        showNotification("'Top per group' must be 1 or more.",type="warning")
        return()
      }
      # evaluated first: a req() inside the argument of unique() (an S4 generic here) is a real error
      top<-get_isp_top()
      vars<-unique(names(top))
      vars<-vars[vars%in%colnames(data)]
      if(!length(vars)){
        showNotification("No indicator species with the chosen p-value: no Datalist to create.",type="warning")
        return()
      }
      data<-data[,vars,drop=FALSE]
      data<-data_migrate(data_o,data)
      bag<-paste0(input$isp_group,"_",input$isp_top,"indicators")
      attr(data,"bag")<-bag
      vals$newdatalist<-data
      module_save_changes$ui(ns("isp-create"), vals)
    })
    module_save_changes$server("isp-create", vals)

    output$isp_tables<-renderUI({
      div(
        class="half-drop-inline",style="max-width: 100%;overflow-x: auto",
        fixed_dt(
          {
            # display only: stat rounded (the download keeps the full values)
            summ<-get_summary_multipatt()
            req(summ)
            summ$stat<-round(summ$stat,3)
            summ
          },rownames=FALSE
        )
      )
    })
    observe({

      shinyjs::toggle('isp_install',condition=!is_installed("indicspecies"))
      shinyjs::toggle('isp_on',condition=is_installed("indicspecies"))
    })

    observeEvent(input$isp_install_run,ignoreInit = T,{
      install.packages('indicspecies')
      shinyjs::hide('isp_install')
      shinyjs::show('isp_on')
    })


    observeEvent(vals$saved_data,{
      choices=names(vals$saved_data)
      selected<-get_selected_from_choices(vals$cur_isp_X,choices)
      updatePickerInput(session,'isp_X',choices=choices,selected=selected)

    })
    observeEvent(input$isp_Y,{
      req(input$isp_X)
      req(input$isp_Y)
      data<-vals$saved_data[[input$isp_Y]]
      factors<-attr(data,"factors")
      choices=colnames(factors)
      selected<-get_selected_from_choices(vals$cur_isp_group,choices)
      updatePickerInput(session,'isp_group',choices=choices,selected=selected)
    })

    observeEvent(input$isp_X,{
      req(input$isp_X)
      req(input$isp_X%in%names(vals$saved_data))
      ids<-rownames(vals$saved_data[[input$isp_X]])
      pic<-sapply(vals$saved_data,function(x){
        all(rownames(x)%in%ids)
      })
      choices<-names(vals$saved_data)[pic]

      selected<-get_selected_from_choices(vals$cur_isp_Y,choices)
      updatePickerInput(session,'isp_Y',choices=choices,selected=selected)

    })

    observeEvent(input$isp_Y,{
      vals$cur_isp_Y<-input$isp_Y
    })
    observeEvent(input$isp_X,{
      vals$cur_isp_X<-input$isp_X
    })

    observeEvent(input$isp_group,{
      vals$cur_isp_group<-input$isp_group
    })



    observeEvent(input$isp_method,ignoreInit = T,{
      choices=c("IndVal", "IndVal.g", "r", "r.g")
      subtext = list(
        "IndVal index",
        "IndVal index, group-equalized (corrects for unequal group sizes)",
        "Point-biserial correlation coefficient",
        "Point-biserial correlation, group-equalized (corrects for unequal group sizes)"
      )

      if(input$isp_method=="indicators"){
        choices=choices[1:2]
        subtext=subtext[1:2]
      }
      updatePickerInput(session,'isp_func',choices=choices,choicesOpt =list(
        subtext=subtext
      ))

    })

    observeEvent(input$isp_func_help, {
      showModal(
        modalDialog(
          title = "Indicator species: association functions",
          easyClose = TRUE,
          footer = modalButton("Close"),
          div(style="font-size: 13px; line-height: 1.45",
            tags$p("Indicator species analysis (indicspecies::multipatt) looks for species whose presence or abundance is concentrated in one group of observations (or in a combination of groups, e.g. two habitats). Each species gets the group with which it is most strongly associated, and a permutation test says whether that association is stronger than chance."),
            tags$h4("Functions"),
            tags$ul(
              tags$li(tags$b("IndVal: "),
                      "the indicator value of Dufrêne and Legendre (1997), the product of ",tags$b("A")," (specificity: the species occurs mainly in this group) and ",tags$b("B")," (fidelity: it occurs in most observations of this group). A good indicator is both exclusive and frequent. Use it for an ecological 'indicator' in the strict sense."),
              tags$li(tags$b("IndVal.g: "),
                      "the same index with groups weighted equally, so groups with more observations do not dominate. Recommended when the groups have different numbers of observations (the default of multipatt)."),
              tags$li(tags$b("r: "),
                      "the correlation between the species and the group (point-biserial). It also rewards a species for being rare or absent outside the group; it can be negative (avoidance)."),
              tags$li(tags$b("r.g: "),
                      "the correlation with groups weighted equally, for unequal group sizes.")
            ),
            tags$p("min.order and max.order set the combinations of groups that are tested; duleg tests only the single groups.")
          )
        )
      )
    })




    observeEvent(input$min.order,{
      if(isTRUE(input$min.order>input$max.order)){
        updateNumericInput(session,'min.order',value=input$max.order)
      }
    })
    get_indicator_r.g<-eventReactive(input$run_isp,{
      indicator_r.g<-try({

        comm<-vals$saved_data[[input$isp_X]]
        data<-vals$saved_data[[input$isp_Y]]
        factors<-attr(data,"factors")
        req(input$isp_group%in%colnames(factors))
        # community rows matched by ID to the observations of Y (Y may hold fewer rows or another order)
        ids<-rownames(comm)[rownames(comm)%in%rownames(data)]
        req(length(ids)>1)
        comm<-comm[ids,,drop=FALSE]
        # groups without observations would make every statistic NA
        y=droplevels(as.factor(factors[ids,input$isp_group]))




        withProgress(min=NA,max=NA,message="Running...",{
          args<-list(
            data=comm,hc=y,npic=5,func=input$isp_func,nperm=input$isp_nperm,duleg=input$duleg,
            # min.order and max.order of the Options box (they were not passed: always 1 and 2)
            min.order=if(isTRUE(input$min.order>=1)) input$min.order else 1,
            max.order=if(isTRUE(input$max.order>=1)) input$max.order else 2,
            seed=input$seed
          )

          indicator_r.g<-do.call(indicator_multipart,args)
        })

        attr(indicator_r.g,'y')<-y
        vals$indicators_on<-T
        indicator_r.g

      },silent=TRUE)
      # req() inside try() gives an empty error (it printed a bare "Error :"); real errors are shown
      if(inherits(indicator_r.g,"try-error")){
        msg<-conditionMessage(attr(indicator_r.g,"condition"))
        if(length(msg)&&nzchar(msg)) showNotification(paste("Indicator species analysis:",msg),type="error")
      }
      req(!inherits(indicator_r.g,"try-error"))

      indicator_r.g

    })
    cur_result<-reactiveVal()
    get_summary_multipatt<-reactiveVal()
    observeEvent(get_indicator_r.g(),{
      indicator_r.g<-get_indicator_r.g()
      y<-attr(indicator_r.g,"y")

      indicator_table<-summary_multipatt(indicator_r.g, input$isp_pvalue)

      inlist<-split(indicator_table,indicator_table$group)

      indicator_table<-do.call(rbind,lapply(inlist,function(x){
        x[order(x$stat,decreasing = F),]
      }))

      indicator_table$var<-factor(indicator_table$var, levels=unique(indicator_table$var))
      top_result<-filter_multipart_result(indicator_r.g=indicator_r.g,npic=input$isp_top,input$isp_pvalue)
      df<-indicator_table

      picvar<-which(df$var%in%names(top_result))
      req(picvar)
      df<-df[picvar,]
      df$var<-factor(df$var, levels=unique(df$var))
      if(isFALSE(input$isp_drop)){
        df$group<-factor(df$group, levels=colnames(indicator_r.g$comb))

      } else{
        #result <- create_combinations(levs)
        levs<- colnames(indicator_r.g$comb)[colnames(indicator_r.g$comb)%in%df$group]
        df$group<-factor(df$group, levels=levs)
      }

      cur_result(df)
      # Summary table: groups in their order, the strongest indicators (highest stat, then lowest p) first
      summ<-indicator_table[order(as.integer(indicator_table$group),-indicator_table$stat,indicator_table$p.value),,drop=FALSE]
      summ$var<-as.character(summ$var)
      rownames(summ)<-NULL
      get_summary_multipatt(summ)
      indicator_table
    })

    create_combinations <- function(vector) {
      # Gera todas as combinações de 2 elementos do vetor
      comb <- combn(vector, 2)

      # Formata as combinações na forma "a+b"
      combinations <- apply(comb, 2, function(x) paste(x, collapse = "+"))

      return(combinations)
    }

    get_isp_top<-reactive({
      indicator_r.g<-get_indicator_r.g()
      top_result<-filter_multipart_result(indicator_r.g=indicator_r.g,npic=input$isp_top,input$isp_pvalue)
      top_result
    })


    get_indicators_plot<-reactive({
      indicator_table<-cur_result()
      top_result<-get_isp_top()

      req(indicator_table)


      args<-list(
        indicator_table=indicator_table,top_result=top_result,pal=input$isp_palette,
        theme=input$isp_theme,
        base_size=input$isp_base_size,
        min_size=input$isp_min_size,
        max_size=input$isp_max_size,
        xlab=input$isp_xlab,
        ylab=input$isp_ylab,
        title=input$isp_title,
        axis.text.size=input$isp_axis.text.size,
        axis.size=input$isp_axis.size,
        alpha=0.75,
        newcolhabs=vals$newcolhabs,
        xlab_rotate=input$isp_xlab_rotate,
        vjust=input$vjust,
        hjust=input$hjust,
        drop=input$isp_drop
      )

      p<-try({
        do.call(gg_indicators,args)
      },silent=TRUE)
      req(!inherits(p,"try-error"))

      p
    })



    observeEvent(ignoreInit = T,input$download_plot_isp,{
      req(get_indicators_plot())
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(get_indicators_plot())
      datalist_name=attr(vals$saved_data[[input$isp_Y]],"datalist")

      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Indicators plot", name_c="indicators_plot",datalist_name=datalist_name)
    })

    observeEvent(ignoreInit = T,input$isp_download_results,{

      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste0("Indicators-",input$isp_X,"-",input$isp_group)
      # the Summary tab exports the summary table (the tab is called "Summary", not "Table")
      if(input$isp_tabs=="Summary"){
        data<-get_summary_multipatt()
      } else{
        req(input$isp_get_result%in%names(get_indicator_r.g()))
        data<-get_indicator_r.g()[[input$isp_get_result]]
        r<-data.frame(data)
        colnames(r)<-colnames(data)
        data<-r
      }


      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Indicators results",data=data, name=name)
    })

    output$isp_plot<-renderUI({

      p<-try({
        get_indicators_plot()
      },silent=TRUE)
      req(!inherits(p,"try-error"))
      # the height grows with the number of species (rows), so their labels do not overlap
      size<-if(isTRUE(input$isp_axis.text.size>0)) input$isp_axis.text.size else 11
      d<-p$data
      n_rows<-length(unique(d$var))
      angle<-isp_x_angle(levels(as.factor(d$group)),d$var,size,input$isp_xlab_rotate)
      x_extra<-if(angle$angle!=0) max(nchar(levels(as.factor(d$group))))*size*0.5 else 0
      renderPlot(p,height=max(400,n_rows*15*size/12+170+x_extra))

    })

    ###


    observeEvent(ignoreInit = T,input$save_simper,{
      vals$hand_save<-"Save SIMPER model"
      vals$hand_save2<-NULL
      vals$hand_save3<-NULL
      showModal(
        module_div()
      )
    })


    bag_simpername<-reactive({
      names<-names(get_simper_allresults())
      bag<-c(names,"Simper_results")
      newnames<-make.unique(c(names,bag))
      newnames[length(newnames)]
    })


    savesimper<-reactive({

      temp<-attr(vals$saved_data[[input$simper_X]],"simper")[["new simper"]]
      if(input$hand_save=="create") {
        attr(vals$saved_data[[input$simper_X]],"simper")[[input$newdatalist]]<-temp

      } else{
        attr(vals$saved_data[[input$simper_X]],"simper")[[input$over_datalist]]<-temp

      }
      attr(vals$saved_data[[input$simper_X]],"simper")[["new simper"]]<-NULL
    })
    observe({
      req(input$simper_X)
      req(input$simper_X%in%names(vals$saved_data))

      sim_results<-attr(vals$saved_data[[input$simper_X]],"simper")
      #  shinyjs::toggle('simper_results',)
      shinyjs::toggle('save_simper',condition="new simper"%in%input$simper_results)
    })
    output$simper_tables<-renderUI({
      div(class="half-drop-inline",style="max-width: 100%;overflow-x: auto",
          fixed_dt({
            # display only: rounded (the download keeps the full values)
            df<-simper_result_selected()
            num<-vapply(df,is.numeric,logical(1))
            df[num]<-lapply(df[num],round,4)
            rownames(df)<-NULL
            df
          },scrollY="300px")
      )
    })




    observeEvent(input$simper_Y,{
      vals$cur_simper_Y<-input$simper_Y
    })
    observeEvent(input$simper_X,{
      vals$cur_simper_X<-input$simper_X
    })

    observeEvent(input$simper_group,{
      vals$cur_simper_group<-input$simper_group
    })

    observeEvent(input$simper_X,{
      req(input$simper_X)
      req(input$simper_X%in%names(vals$saved_data))
      ids<-rownames(vals$saved_data[[input$simper_X]])
      pic<-sapply(vals$saved_data,function(x){
        all(rownames(x)%in%ids)
      })
      choices<-names(vals$saved_data)[pic]

      selected<-get_selected_from_choices(vals$cur_simper_Y,choices)
      updatePickerInput(session,'simper_Y',choices=choices,selected=selected)

    })


    observeEvent(vals$saved_data,{
      choices=names(vals$saved_data)
      selected<-get_selected_from_choices(vals$cur_simper_X,choices)
      updatePickerInput(session,'simper_X',choices=choices,selected=selected)

    })
    observeEvent(input$simper_Y,{
      req(input$simper_Y)
      data<-vals$saved_data[[input$simper_Y]]
      factors<-attr(data,"factors")
      choices=colnames(factors)
      selected<-get_selected_from_choices(vals$cur_simper_group,choices)
      updatePickerInput(session,'simper_group',choices=choices)
    })

    get_simper_allresults<-reactive({
      req(input$simper_X)
      attr(vals$saved_data[[input$simper_X]],"simper")
    })



    observeEvent(get_simper_allresults(),{
      choices=names(get_simper_allresults())
      selected=choices[length(choices)]
      updatePickerInput(session,"simper_results",choices=choices,selected=selected)
    })

    observeEvent(input$run_simper,ignoreInit = T,{
      if(is.null(attr(vals$saved_data[[input$simper_X]],"simper"))){
        attr(vals$saved_data[[input$simper_X]],"simper")<-list()
      }
      comm<-vals$saved_data[[input$simper_X]]
      data<-vals$saved_data[[input$simper_Y]]
      factors<-attr(data,"factors")
      req(input$simper_group%in%colnames(factors))
      req(isTRUE(input$simper_permutations>=0))
      # groups taken by observation ID (the Y Datalist may hold the rows in another order or more rows)
      ids<-rownames(comm)[rownames(comm)%in%rownames(factors)]
      ids<-ids[!is.na(factors[ids,input$simper_group])]
      if(length(ids)<2){
        showNotification("No observations of the community Datalist have a group in the selected factor.",type="error")
        return()
      }
      comm<-comm[ids,,drop=FALSE]
      y=factors[ids,input$simper_group]
      withProgress(min=NA,max=NA,message="Running...",{
        som<-try(vegan::simper(comm,y,permutations=input$simper_permutations),silent=TRUE)
      })
      if(inherits(som,"try-error")){
        showNotification(paste("SIMPER failed:",conditionMessage(attr(som,"condition"))),type="error")
        return()
      }
      attr(som,"group")<-factors[ids,input$simper_group,drop=FALSE]
      attr(vals$saved_data[[input$simper_X]],"simper")[["new simper"]]<-som
      som
    })

    get_simper_result<-reactive({
      req(input$simper_results)
      get_simper_allresults()[[input$simper_results]]
    })

    simper_summary<-reactive({
      req(get_simper_result())
      summary(get_simper_result())
    })
    observeEvent(simper_summary(),{
      updatePickerInput(session,'simper_contrast',choices=c("All",names(simper_summary())))
    })



    simper_result_selected<-reactive({
      req(input$simper_contrast)
      results<-simper_summary()
      # each contrast has its own order of the variables: the names come from that contrast (they were
      # taken from the first one, so the rows of the other contrasts had the wrong variable names)
      results<-do.call(rbind, lapply(names(results),function(i){
        df<-cbind(group=i,var=rownames(results[[i]]),results[[i]])
        rownames(df)<-NULL
        df
      }))
      # Show Contrast: one contrast (the column is 'group'), or All
      if(input$simper_contrast%in%results$group){
        results<-subset(results,group==input$simper_contrast)
      }
      # the top variables (p <= 0.1); without p-values (Permutations = 0) or without any variable with
      # p <= 0.1 the table was empty: then all the variables are shown
      inds<-df_simper_indicadoras()$var
      if(length(inds)){
        results<-subset(results,var%in%inds)
      }
      results
    })
    simper_indicadoras<-function(data,ss,npic=20,hc){
      # groups without observations are dropped by aggregate()
      # vegan::simper names each contrast paste(level1, level2, sep = "_"): rebuild the pairs
      # (splitting the name on "_" breaks level names that contain "_")
      ulev<-as.character(unique(hc))
      comp<-if(length(ulev)>1) t(utils::combn(ulev,2)) else matrix(character(0),0,2)
      comp_names<-paste(comp[,1],comp[,2],sep="_")
      hc<-droplevels(as.factor(hc))
      df<-do.call(rbind,lapply(seq_along(ss),function(i){
        x<-ss[[i]]
        contrast=names(ss)[i]
        k<-match(contrast,comp_names)
        ccs<-if(!is.na(k)) comp[k,] else do.call(c,strsplit(contrast,"_"))
        # no p-values when the SIMPER was run without permutations
        p<-if(is.null(x$p)) rep(NA_real_,nrow(x)) else x$p
        df<-data.frame(contrast=names(ss)[i],var=rownames(x),average=x$average,c1=ccs[1],c2=ccs[2],p=p)
        rownames(df)<-NULL
        df
      }))
      df<-na.omit(df[which(df$p<=0.1),,drop=FALSE])
      # no variable with p <= 0.1 in any contrast (or no top size): no indicator
      none<-stats::setNames(character(0),character(0))
      if(!nrow(df)||!isTRUE(npic>=1)) return(none)
      dfz<-data.frame(lapply(split(data,hc),function(x)
        colMeans(x)))
      colnames(dfz)<-levels(hc)
      ag<-aggregate(data,data.frame(hc),mean)
      x<-unlist(df$var[1])
      contrast_list<-var<-df$var[1]
      contrast_list<- lapply(df$var,function(var){
        dfi<-df[df$var==var,]
        dfi$vote<-NA
        dfi$abund<-NA
        result<-list()
        for(i in 1:nrow(dfi)){
          xx<-dfi[i,]
          var=dfi$var[i]
          ph<-c(dfi$c1[i],dfi$c2[i])
          ag2<-ag[,var]
          names(ag2)<-levels(hc)
          pha<-ag2[ph]
          pic<-names(which.max(pha))
          dfi$vote[i]<-pic
          dfi$abund[i]<-pha[pic]

        }
        dfi[which(!duplicated(dfi$vote)),]
      })

      npic0<-ncol(data)
      ppic<-max(1,floor(npic/
                    nlevels(hc)))
      contrastdf<-do.call(rbind,contrast_list)
      contrastrelist<-split(contrastdf,contrastdf$vote)
      inds<-lapply(seq_along(contrastrelist),function(i){
        x<-contrastrelist[[i]]
        # i = level name of the group (not its index)
        data.frame(var=unique(x$var[order(x$average,decreasing=T)]),i=names(contrastrelist)[i])
      })
      ruv<-list()
      uv<-do.call(rbind,lapply(inds,function(x) utils::head(x,ppic)))
      for(var in unique(uv$var)){
        ruv[[var]]<-paste0(paste(uv[uv$var==var,'i'],collapse = ", "))
      }

      unlist(ruv)
    }

    observeEvent(ignoreInit = T,input$download_indicadoras,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste0("Simper_top",input$simper_top,"_",input$simper_X)
      data<-df_simper_indicadoras()
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Simper Indicadoras",data=data, name=name)
    })

    df_simper_indicadoras<-reactive({
      ss<-simper_summary()
      data<-vals$saved_data[[input$simper_X]]
      hc=attr(get_simper_result(),"group")
      # community rows matched to the groups by ID (results saved by older versions: by position)
      if(all(rownames(hc)%in%rownames(data))) data<-data[rownames(hc),,drop=FALSE]
      indicadoras<-simper_indicadoras(data,ss,input$simper_top,hc[,1])
      data.frame(var=names(indicadoras),group=as.character(indicadoras))
    })

    output$simper_indicadoras<-renderUI({
      indicadoras<-df_simper_indicadoras()

      div(class="half-drop-inline",style="max-width: 100%;overflow-x: auto",
          fixed_dt( indicadoras,scrollY="300px")
      )

    })
    observeEvent(input$simper_create_dl,{

      ss<-simper_summary()
      data_o<-vals$saved_data[[input$simper_Y]]
      data<-vals$saved_data[[input$simper_X]]
      factors<-attr(data_o,"factors")
      req(input$simper_group%in%colnames(factors))
      hc=attr(get_simper_result(),"group")
      # community rows matched to the groups by ID (results saved by older versions: by position)
      if(all(rownames(hc)%in%rownames(data))) data<-data[rownames(hc),,drop=FALSE]
      if(!isTRUE(input$simper_top>=1)){
        showNotification("Top must be 1 or more.",type="warning")
        return()
      }
      indicadoras<-simper_indicadoras(data,ss,input$simper_top,hc[,1])

      vars<-names(indicadoras)
      if(!length(vars)){
        showNotification("No variable with p <= 0.1 in the SIMPER contrasts (run it with permutations): no Datalist to create.",type="warning",duration=8)
        return()
      }

      data<-data[,vars,drop=FALSE]
      data<-data_migrate(data_o,data)
      attr(data,"factors")<-data.frame(attr(data,"factors"),hc)
      bag<-paste0(input$simper_group,"_Simper",input$simper_top,"vars")
      attr(data,"bag")<-bag
      vals$newdatalist<-data
      module_save_changes$ui(ns("simper-create"), vals)
    })
    module_save_changes$server("simper-create", vals)
    observeEvent(ignoreInit = T,input$download_simper,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste0("Simper_",input$simper_X)
      # the table shown (one contrast or All)
      data<-simper_result_selected()
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Simper results",data=data, name=name)
    })
    observeEvent(input$rev_omi,{
      updatePickerInput(session,"omi_Y",selected=input$omi_X)
      updatePickerInput(session,"omi_X",selected=input$omi_Y)
    })


    observe({
      condition=input$show_niche=="Plot"&length(input$observation_selection_rows_selected)>0
      shinyjs::toggle("palette",condition = condition)
    })
    observeEvent(vals$newcolhabs,{
      updatePickerInput(session,'palette', choices = vals$colors_img$val,choicesOpt = list(content = vals$colors_img$img),)
    })
    getdata_div<-reactive({
      req(input$data_div)
      data=vals$saved_data[[input$data_div]]

      data
    })







    output$try_chao_fisher<-renderUI({
      tryfisher<-vals$tryfisher
      trychao<-vals$trychao
      req(length(c(tryfisher,trychao))>0)
      war<-paste(paste(c(tryfisher,trychao),collapse=" and "),"indices require integer values and were not calculated due to non-integer data")
      div(style="padding: 5px; font-size:11px",
          class = "alert_warning",
          icon("triangle-exclamation",style="color: Dark yellow3"),
          war
      )

    })

    ns<-session$ns
    output$div_results<-renderUI({
      div(class="half-drop-inline",style="max-width: 100%;overflow-x: auto",
          fixed_dt( divI(),scrollY="300px")
      )
    })

    box_caret_server("box1")
    box_caret_server("box2")
    # Niche, SIMPER and ISP boxes (each with its own id: they shared box4/box5/box_isp1)
    for(b in c("box_niche_opt","box_niche_res","box6","box_simper_opt","box_simper_res","box_isp1","box_isp2","box_isp_res"))
      box_caret_server(b)
    observeEvent(ignoreInit = T,input$download_table,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste0("Diversity_",input$data_div)
      data<-divI()
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Diversity results",data=data, name=name)
    })
    observeEvent(vals$saved_data,{
      # keep the current Datalist (saving the diversity results reset it to vals$cur_data)
      sel<-if(length(input$data_div)==1&&input$data_div%in%names(vals$saved_data)) input$data_div else vals$cur_data
      updatePickerInput(session,"data_div",choices = names(vals$saved_data), selected=sel)
    })

    # help of each index (toggled by its "?"): what it measures, its range and how to read it
    div_index_help<-function(title,...){
      column(12,style="background: white; font-size: 12.5px; line-height: 1.4",strong(title),...)
    }
    output$Nhelp_text<-renderUI({
      req(input$Nhelp%%2)
      div_index_help("Number of individuals (N)",
                     p("The sum of the abundances of all species in the observation."))
    })
    output$Shelp_text<-renderUI({
      req(input$Shelp%%2)
      div_index_help("Species richness (S)",
                     p("The number of species present (abundance > 0) in the observation. It ignores abundances and grows with the sampling effort: compare S only between observations of similar size."))
    })
    output$mhelp_text<-renderUI({
      req(input$mhelp%%2)
      div_index_help("Margalef richness",
                     p("Species richness corrected for the number of individuals: more species for the same N gives a higher value. It still depends on the sample size.",withMathJax(helpText("$$ d = \\frac{S-1}{\\ln N}$$"))))
    })
    output$Dhelp_text<-renderUI({
      req(input$Dhelp%%2)
      div_index_help("Simpson diversity (Gini-Simpson)",
                     p("The probability that two individuals drawn at random belong to different species (vegan::diversity, index = 'simpson'). From 0 (one species) to almost 1. It is driven by the most abundant species and little affected by rare ones.",
                       withMathJax(helpText("$$ D = 1-\\sum p_i^2$$"))),
                     p("\\( p_i \\): proportion of the individuals that belong to species i."))
    })
    output$InvDhelp_text <- renderUI({
      req(input$InvDhelp %% 2)
      div_index_help("Inverse Simpson",
                     p("The effective number of species: the number of equally abundant species that would give the same Simpson value. From 1 to S; easier to compare than the Simpson index itself.",
                       withMathJax(helpText("$$ InvSimpson = \\frac{1}{\\sum p_i^2} $$"))))
    })
    output$Hhelp_text<-renderUI({
      req(input$Hhelp%%2)
      div_index_help("Shannon diversity (H')",
                     p("Combines richness and evenness: it increases with the number of species and with how evenly the individuals are spread among them. 0 = one species; the maximum, ln S, is reached when all species are equally abundant. More sensitive to rare species than Simpson. Natural logarithm.",
                       withMathJax(helpText("$$ H' = -\\sum_{i=1}^S p_i \\ln p_i$$"))))
    })

    output$Hloghelp_text<-renderUI({
      req(input$Hloghelp%%2)
      div_index_help("Shannon diversity (log base 2)",
                     p("The same Shannon index computed with base-2 logarithms (bits): H' divided by ln 2. Use the base of the studies you compare with.",
                       withMathJax(helpText("$$ H_{log_2}=-\\sum_{i = 1}^{S} p_i \\log_2 p_i $$"))))
    })
    output$Hlog10help_text<-renderUI({
      req(input$Hlog10help%%2)
      div_index_help("Shannon diversity (log base 10)",
                     p("The same Shannon index computed with base-10 logarithms: H' divided by ln 10. Use the base of the studies you compare with.",
                       withMathJax(helpText("$$ H_{log_{10}}=-\\sum_{i = 1}^{S} p_i \\log_{10} p_i $$"))))
    })
    output$Jhelp_text<-renderUI({
      req(input$Jhelp%%2)
      div_index_help("Pielou's evenness (J')",
                     p("Shannon diversity relative to its maximum for the observed richness: from 0 (one species dominates) to 1 (all species equally abundant). Not defined when S = 1.",
                       withMathJax(helpText("$$ J' = \\frac{H'}{\\ln S}$$"))))
    })

    output$Jloghelp<-renderUI({
      req(input$Jloghelp%%2)
      div_index_help("Pielou's evenness (log base 2)",
                     p("The evenness with base-2 logarithms; the value is the same as J'.",
                       withMathJax(helpText("$$ J' = \\frac{H_{log_2}}{\\log_2 S}$$"))))
    })

    output$Domhelp_text<-renderUI({
      req(input$Domhelp%%2)
      div_index_help("Relative dominance",
                     p("The proportion of the individuals that belong to the most abundant species. From 1/S (all species equally abundant) to 1 (one species). It gives the same value as the Berger-Parker index (BP).",
                       withMathJax(helpText("$$ Dom_{rel} = \\frac{N_{max}}{N} $$"))))
    })
    output$Skhelp_text<-renderUI({
      req(input$Skhelp%%2)
      div_index_help("Skewness",
                     p("The asymmetry of the abundances of the species in the observation. Positive (right skew): a few very abundant species and many rare or absent ones; negative: most species abundant and a few rare. Computed with e1071::skewness (type 3) on the raw abundances of all the variables (species) of the observation, zeros included:",
                       withMathJax(helpText("$$ Skewness = \\frac{\\frac{1}{S}\\sum {(n_i-\\bar{n})^3}}{s^3} $$"))),
                     p("where \\( n_i \\) is the abundance of species i, \\( \\bar{n} \\) and \\( s \\) are the mean and the standard deviation of the abundances, and \\( S \\) is the number of variables."))
    })
    output$Chao1help_text <- renderUI({
      req(input$Chao1help %% 2)
      div_index_help("Chao1",
                     p("An estimate of the total number of species, including those not yet observed, based on the rare species: many species seen only once (singletons) suggest that many others were missed. It needs integer counts. Bias-corrected form of vegan::estimateR:",
                       withMathJax(helpText("$$ \\text{Chao1} = S_{obs} + \\frac{F_1(F_1-1)}{2(F_2+1)} $$"))),
                     p("where \\( S_{obs} \\) is the number of observed species, \\( F_1 \\) the number of species with one individual and \\( F_2 \\) the number of species with two."))
    })

    # Help for Berger-Parker Index
    output$BPhelp_text <- renderUI({
      req(input$BPhelp %% 2)
      div_index_help("Berger-Parker index",
                     p("Dominance: the proportion of the individuals that belong to the most abundant species. Higher = stronger dominance (same value as Dom_rel).",
                       withMathJax(helpText("$$ BP = \\frac{N_{max}}{N} $$"))),
                     p("where \\( N_{max} \\) is the number of individuals of the most abundant species and \\( N \\) the total number of individuals."))
    })

    # Help for Fisher's Alpha
    output$Fisherhelp_text <- renderUI({
      req(input$Fisherhelp %% 2)
      div_index_help("Fisher's alpha",
                     p("The parameter \\( \\alpha \\) of the log-series model of species abundances, estimated from S and N (vegan::fisher.alpha). Higher = more diverse; it depends less on the sample size than S. It needs integer counts.",
                       withMathJax(helpText("$$ S = \\alpha \\ln\\left(1+\\frac{N}{\\alpha}\\right) $$"))))
    })
    observeEvent(ignoreInit = T,input$tools_savediv,{
      vals$hand_save<-"Save diversity results"
      vals$hand_save2<-NULL
      vals$hand_save3<-NULL
      showModal(
        module_div()
      )
    })

    divI<-reactive({

      req(input$divInds)
      abund=getdata_div()


      validate(need(!any(colSums(sapply(abund,function (x) x<0))>0),"Data must be non-negative"))

      choices=input$divInds
      # clear the integer warning: it stayed after Chao1/Fisher were unchecked or the data changed
      vals$trychao<-NULL
      vals$tryfisher<-NULL
      res=list()
      if("N"%in%choices){res$N<-rowSums(abund)}
      if("S"%in%choices){res$S<-vegan::specnumber(abund)}
      if("Margalef"%in%choices){res$Margalef=(vegan::specnumber(abund)-1)/log(rowSums(abund))}
      if("Simpson"%in%choices){res$Simpson<-vegan::diversity(abund, index="simpson")}
      if("InvSimpson"%in%choices){res$InvSimpson<-vegan::diversity(abund, index="invsimpson")}
      if("Shannon"%in%choices){res$Shannon<-vegan::diversity(abund)}
      if("Hlog2"%in%choices){res$Hlog2<-vegan::diversity(abund, base=2)}
      if("Hlog10"%in%choices){res$Hlog10<-vegan::diversity(abund, base=10)}
      if("J'"%in%choices){
        H<-vegan::diversity(abund)
        S<-vegan::specnumber(abund)
        res$J<-H/log(S)}

      if("Dom_rel"%in%choices){res$Dom_rel<-apply(vegan::decostand(abund, "total"),1,sort,T)[1,]}
      if("Skewness"%in%choices){res$Skewness=apply(abund,1,e1071::skewness)}
      if ("Chao1" %in% choices) {
        trychao<-try( res$Chao1 <- vegan::estimateR(abund)["S.chao1",] ,silent=TRUE)
        vals$trychao<-NULL
        if(inherits(trychao,"try-error")){
          vals$trychao<-"Chao1"
        }
      }
      if ("Fisher" %in% choices) {
        tryfisher<-try( res$Fisher <- vegan::fisher.alpha(abund) ,silent=TRUE)
        vals$tryfisher<-NULL
        if(inherits(tryfisher,"try-error")){
          vals$tryfisher<-"Fisher"
        }
      }
      if ("BP" %in% choices) {
        res$BP <- apply(abund, 1, function(x) max(x) / sum(x))
      }
      res<-data.frame(do.call(cbind,res))

      #rowSums(apply(data,2,function(x)x==1))

      res
    })





    # keep the selected X and Y while they exist: saving a Datalist reset them, which cleared the results
    observeEvent(vals$saved_data,{
      choices=names(vals$saved_data)
      keep<-function(cur,default){
        if(length(cur)==1&&cur%in%choices) cur else default
      }
      updatePickerInput(session,'omi_Y',choices=choices,selected=keep(input$omi_Y,choices[2]))
      updatePickerInput(session,'omi_X',choices=choices,selected=keep(input$omi_X,choices[1]))
    })


    observeEvent(ignoreInit = T,input$omi_X,{
      vals$omi_X<-input$omi_X
    })
    observeEvent(ignoreInit = T,input$omi_Y,{
      vals$omi_Y<-input$omi_Y
    })
    saveniche<-reactive({
      temp<-vals$niche_result
      factors<-data.frame(id=as.factor(rownames(temp)))
      rownames(factors)<-rownames(temp)

      datao<-vals$saved_data[[input$omi_Y]]
      temp<-data_migrate(datao,temp,"newdatalist")
      attr(temp,"factors")<-factors
      if(input$hand_save=="create") {
        vals$saved_data[[input$newdatalist]]<-temp
      } else{
        vals$saved_data[[input$over_datalist]]<-temp
      }

    })

    name_niche<-reactive({
      bag<-1
      name0<-paste0("Niche results")
      name1<-paste(name0,bag)
      if(name1%in%names(vals$saved_data)){
        repeat{
          bag<-bag+1
          name1<-paste(name0,bag)
          if(!name1%in%names(vals$saved_data)) break
        }}
      paste(name0,bag)
    })


    observeEvent(ignoreInit = T,input$niche_tabs,{
      vals$niche_tabs<-input$niche_tabs
    })


    observe({
      shinyjs::toggle("ebnb_obsel",condition=input$show_niche=="Plot")
    })



    observeEvent(ignoreInit = T,input$show_obs_selection,{
      shinyjs::toggle("observation_selection")
    })

    output$observation_selection = DT::renderDataTable(
      {
        em<-getebnb()
        table=data.frame(id=rownames(em))
        DT::datatable(table, options=list(
          dom="t",
          colnames="",
          lengthMenu = list(c(-1), c("All")),
          scrollX = TRUE,
          scrollY = "200px",
          autoWidth=F

        ), class ='compact cell-border',rownames=F,

        selection = list(mode = 'multiple', selected = c(1:20)))
      })






    output$omi_plot1<-renderUI({
      req(input$show_niche)
      req(input$show_niche=="Plot")
      req(length(input$observation_selection_rows_selected)>0)

      df0<-getebnb()[input$observation_selection_rows_selected,]


      df<-data.frame(id=rownames(df0),df0)
      p<-ggplot(df,aes(x=NP, y=reorder(id,NP, decreasing=T)))+
        geom_errorbar(aes(xmin  = NP-( EB/2), xmax  = NP+( EB/2),color="EB"),linetype="dashed")+
        geom_errorbar(aes(xmin  = NP-( NB/2), xmax  = NP+( NB/2),color="NB"))+ geom_point(aes(color="NP"))
      p<-p+xlab(paste0("OMI axis ",input$ebnb_pc))+ylab("Species")+scale_color_manual(values=vals$newcolhabs[[input$palette]](3),name="")
      vals$plot_niche<-p
      renderPlot(p)


    })




    observeEvent(ignoreInit = T,input$omi_result,{
      if(input$omi_result=="EBNB"){shinyjs::show('ebnb_pc_out')}else{
        shinyjs::hide('ebnb_pc_out')
      }
    })

    output$ebnb_pc_out<-renderUI({
      req(!is.null(vals$omi_result))
      req(input$omi_result=="EBNB")
      span(tiphelp5("Axis","OMI axis (from the PCA of the environmental variables) along which EB, NB and NP are measured. Axis 1 is the environmental gradient that best separates the species niches."),inline( pickerInput(ns("ebnb_pc"),NULL,choices=c(1:ncol(vals$omi_result$ls)), width="50px")))

    })
    # the results belong to the X/Y pair of the run: cleared when X or Y changes
    observeEvent(ignoreInit = T,input$omi_X,{
      vals$niche_result<-NULL
      vals$omi_result<-NULL
    })
    observeEvent(ignoreInit = T,input$omi_Y,{
      vals$niche_result<-NULL
      vals$omi_result<-NULL
    })
    observeEvent(ignoreInit = T,input$omi_scale,{
      vals$niche_result<-NULL
      vals$omi_result<-NULL
    })
    # X (species) and Y (environment) matched by observation ID
    niche_xy<-function(){
      y<-vals$saved_data[[input$omi_X]]
      x<-vals$saved_data[[input$omi_Y]]
      ids<-rownames(y)[rownames(y)%in%rownames(x)]
      list(y=y[ids,,drop=FALSE],x=x[ids,,drop=FALSE],n=length(ids))
    }
    observeEvent(ignoreInit = T,input$run_niche,{
      vals$omi_result<-NULL
      xy<-niche_xy()
      if(xy$n<3){
        showNotification("X and Y need observations in common (same IDs).",type="error")
        return()
      }
      res<-try(silent=TRUE,{
        # centred PCA, standardized (normed) by default: the same environmental space is used by
        # the OMI results and by EB/NB/NP
        dudi1<-ade4::dudi.pca(xy$x, center = TRUE, scale = isTRUE(input$omi_scale), scannf  = FALSE)
        nic1<-ade4::niche(dudi1, data.frame(xy$y), scannf = FALSE)
        vals$niche_params<-ade4::niche.param(nic1)
        vals$omi_result<-nic1
      })
      if(inherits(res,"try-error")){
        showNotification(paste("Niche analysis failed:",conditionMessage(attr(res,"condition"))),type="error",duration=8)
      }
    })

    observe({
      req(input$omi_result)
      req(!is.null(vals$omi_result))
      vals$niche_result<-switch(input$omi_result,
                                'Niche params'={vals$niche_params},
                                "species coordinates"=vals$omi_result$li,
                                "variable coordinates"=vals$omi_result$co,
                                "Site coordinates"={vals$omi_result$ls},
                                "Axis upon niche axis"={vals$omi_result$as},
                                "EBNB"={getebnb()})
    })
    getebnb<-reactive({
      req(input$ebnb_pc)
      xy<-niche_xy()
      req(xy$n>2)
      req(!is.null(vals$omi_result))
      # the OMI of the RUN: EB, NB and NP are measured on the same axes as the other results
      res<-try(EBNB(xy$y,xy$x,as.numeric(input$ebnb_pc),omi=vals$omi_result),silent=TRUE)
      req(!inherits(res,"try-error"))
      res
    })



    output$omi_tables<-renderUI({
      req(input$show_niche)
      req(input$show_niche=="Table")
      req(input$omi_result)
      DT::renderDataTable({
        req(vals$niche_result)
        # display only: rounded (the download and the Datalist keep the full values)
        df<-data.frame(vals$niche_result,check.names=FALSE)
        num<-vapply(df,is.numeric,logical(1))
        df[num]<-lapply(df[num],round,3)
        df
      },options = list(pageLength = 20, info = FALSE,lengthMenu = list(c(20, -1), c( "20","All")), autoWidth=T, scrollX=TRUE), rownames = TRUE,class ='cell-border compact stripe')
    })


    observeEvent(ignoreInit = T,input$show_niche,{
      vals$show_niche<-input$show_niche
    })

    observeEvent(ignoreInit = T,input$omi_result,{
      vals$cur_omi_result<-input$omi_result
    })

    observeEvent(input$omi_result,{
      choices<-if(input$omi_result=="EBNB"){
        c("Plot","Table")
      } else{
        "Table"
      }
      updateRadioGroupButtons(session,'show_niche',choices=choices)
    })





    observe({
      shinyjs::toggle("omi_down",condition=input$show_niche!="Plot")

      shinyjs::toggle("downp_perf",condition=input$show_niche=="Plot")
    })

    observeEvent(ignoreInit = T,input$downp_perf,{
      vals$hand_plot<-"EBNB"
      module_ui_figs("downfigs")
      datalist_name=attr(vals$saved_data[[input$omi_X]],"datalist")
      mod_downcenter<-callModule(module_server_figs, "downfigs",  vals=vals,datalist_name=datalist_name)
    })

    observeEvent(ignoreInit = T,input$omi_save_datalist,{
      vals$hand_save<-"Create Datalist: Niche results"
      vals$hand_save2<-NULL
      vals$hand_save3<-NULL
      showModal(module_div())
    })

    observeEvent(ignoreInit = T,input$omi_down,{
      vals$hand_down<-"Niche results"
      module_ui_downcenter("downcenter")
      mod_downcenter<-callModule(module_server_downcenter, "downcenter",  vals=vals)
    })




    bag_divname<-reactive({
      bag<-1
      name0<-paste("Div_results")
      name1<-paste(name0,bag)
      if(name1%in%names(vals$saved_data))
      {
        repeat{
          bag<-bag+1
          name1<-paste(name0,bag)
          if(!name1%in%names(vals$saved_data)) break
        }
      }
      paste("Div_results",bag)

    })

    data_overwritte<-reactiveValues(df=F)
    data_store<-reactiveValues(df=F)
    newname<-reactiveValues(df=0)
    get_newname<-reactive({
      req(!is.null(vals$hand_save))
      newname$df<-switch(
        vals$hand_save,
        ##RF
        "Save diversity results"= {bag_divname()},
        "Create Datalist: Niche results"={name_niche()},
        "Save SIMPER model"={bag_simpername()}

      )})



    savediv<-reactive({
      divInds<-divI()
      data<-getdata_div()
      temp<-data_migrate(data,divInds,input$newdatalist)
      if(input$hand_save=="create"){
        vals$saved_data[[input$newdatalist]]<-temp
        # vals$cur_data<-input$newdatalist
      } else{
        vals$saved_data[[input$over_datalist]]<-temp
        # vals$cur_data<-input$over_datalist
      }
    })
    output$data_over<-renderUI({
      data_overwritte$df<-F
      choices<-c(names(vals$saved_data))
      if("Save SIMPER model"%in%vals$hand_save){
        choices<-names(get_simper_allresults())
      }
      req(input$hand_save=="over")
      res<-pickerInput(ns("over_datalist"), NULL,choices, width="350px")
      data_overwritte$df<-T
      inline(res)
    })
    output$data_create<-renderUI({
      req(newname$df!=0)
      data_store$df<-F
      req(input$hand_save=="create")
      res<-textInput(ns("newdatalist"), NULL, newname$df, width="350px")
      data_store$df<-T
      inline(res)
    })
    observeEvent( input$data_confirm,{
      req(!is.null(vals$hand_save))
      switch(
        vals$hand_save,
        "Save diversity results"= { savediv()},
        "Create Datalist: Niche results"={saveniche()},
        "Save SIMPER model"={savesimper()}


      )
      removeModal()

    })
    module_div<-function() {
      ns<-session$ns
      modalDialog(
        uiOutput(ns("databank_storage")),
        title=strong(icon("fas fa-save"),'Save'),
        footer=column(12,
                      uiOutput(ns('saverf_teste')),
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



## Auxiliar functions
# angle of the x labels (groups) of the indicator plot. With an empty angle (NA) it is automatic: 45 degrees
# (hjust 1) when the labels would not fit the width of each group, estimated for a plot about 700 px wide
isp_x_angle<-function(groups,vars,size=11,angle=NA,width=700){
  if(length(angle)==1&&!is.na(angle)) return(list(angle=angle,auto=FALSE))
  groups<-as.character(groups)
  left<-max(c(0,nchar(as.character(vars))))*size*0.55+40
  per_group<-(width-left-90)/max(1,length(groups))
  need<-max(c(0,nchar(groups)))*size*0.6
  list(angle=if(need>per_group*0.95) 45 else 0,auto=TRUE)
}
gg_indicators<-function(indicator_table,top_result,pal="turbo",theme="theme_bw",base_size=12,min_size=1,max_size=12,xlab="",ylab="",title="",axis.text.size=12,axis.size=12,alpha=0.75,newcolhabs=list(turbo=viridis::turbo),xlab_rotate=0, vjust=.5,
                        hjust=0.5,drop=T){
  df<-indicator_table

  df<-df[df$var%in%names(top_result),]


  n<-5
  if(length(unique(df$stat))<5){
    n<-length(unique(df$stat))
  }


  #saveRDS(df,paste0(title,'_indicator_table.rds'))

  breaks<-scales::cbreaks(range(df$stat),
                          breaks=scales::breaks_extended(n),
                          labels=scales::number_format())

  breaks<-breaks$breaks

  p<-ggplot(df, aes(x = group, y = var)) +
    geom_point(aes(size = stat, fill = group), alpha = alpha, shape = 21) +   scale_fill_manual(values=newcolhabs[[pal]](nlevels(df$group)), guide = "none")+xlab(xlab)+ylab(ylab)+ggtitle(title)+scale_size_continuous(
      range=c(min_size,max_size),
      breaks=as.numeric(breaks)

    )
  p<-p+scale_x_discrete(breaks=levels(df$group),drop=F)

  p<-add_ggtheme(p,theme,base_size )
  ang<-isp_x_angle(levels(as.factor(df$group)),df$var,axis.text.size,xlab_rotate)
  # automatic 45 degrees: labels end at their tick (unless hjust/vjust were changed from 0.5)
  if(ang$auto&&ang$angle!=0&&isTRUE(hjust==0.5)&&isTRUE(vjust==0.5)){hjust<-1;vjust<-1}
  p<-p+  theme(
    axis.text = element_text(size=axis.text.size),
    axis.title = element_text(size=axis.size),
    axis.text.x = element_text(angle = ang$angle,vjust = vjust, hjust = hjust))


  return(p)
}
indicator_multipart<-function(data,hc,npic=5,func="IndVal.g",nperm=199,duleg=T,min.order=1,max.order=2,seed=NA){

  if(!is.na(seed)){
    set.seed(seed)
  }
  indicator_r.g = indicspecies::multipatt(data, hc, func=func, duleg=duleg,control=permute::how(nperm=nperm),min.order=min.order,max.order=max.order)

  attr(indicator_r.g,"y")<-hc

  indicator_r.g
}
imesc_summary_multipatt<-function (object, alpha = 0.05, minstat = NULL, At = NULL, Bt = NULL,indvalcomp = FALSE, ...){
  x <- object
  ncomb = ncol(x$str)
  ncolsign = ncol(x$sign)
  nsps = nrow(x$sign)
  c("\n Multilevel pattern analysis")
  c("\n ---------------------------\n")
  c("\n Association function:", x$func)
  if (!is.null(minstat))
    c("\n Minimum statistic value (minstat):", minstat)
  if (x$func == "IndVal" || x$func == "IndVal.g") {
    if (!is.null(At))
      c("\n Minimum positive predictive value (At):",
        At)
    if (!is.null(Bt))
      c("\n Minimum sensitivity (Bt):", Bt)
  }
  c("\n\n Total number of species:", nsps)
  sel = !is.na(x$sign$p.value) & x$sign$p.value <= alpha
  if (!is.null(minstat))
    sel = sel & (x$sign$stat >= minstat)
  if (!is.null(Bt) && !is.null(x$B)) {
    for (i in 1:nrow(x$sign)) sel[i] = sel[i] && (x$B[i,
                                                      x$sign$index[i]] >= Bt)
  }
  if (!is.null(At) && !is.null(x$A)) {
    for (i in 1:nrow(x$sign)) sel[i] = sel[i] && (x$A[i,
                                                      x$sign$index[i]] >= At)
  }
  a = x$sign[sel, ]
  c("\n Selected number of species:", nrow(a), "\n")
  cols = (ncolsign - 1):ncolsign
  if (indvalcomp && !is.null(x$B) && !is.null(x$A)) {
    As = numeric(nrow(x$sign))
    Bs = numeric(nrow(x$sign))
    for (i in 1:nrow(x$sign)) {
      As[i] = x$A[i, x$sign$index[i]]
      Bs[i] = x$B[i, x$sign$index[i]]
    }
    y = cbind(x$sign, As, Bs)
    cols = c(ncol(y) - 1, ncol(y), cols)
    names(y) = c(names(x$sign), "A", "B")
  }  else y = x$sign
  for (k in 1:(ncolsign - 4)) {
    c(" Number of species associated to", k, if (k == 1)
      "group:"
      else "groups:", sum(rowSums(a[, 1:(ncolsign - 3)]) ==
                            k), "\n")
  }
  c("\n List of species associated to each combination: \n")
  com_result<-list()
  for (i in 1:ncomb) {
    sel = x$sign$index == i & !is.na(x$sign$p.value) & x$sign$p.value <=
      alpha
    if (!is.null(minstat))
      sel = sel & (x$sign$stat >= minstat)
    if (!is.null(Bt) && !is.null(x$B)) {
      for (j in 1:nrow(x$sign)) sel[j] = sel[j] && (x$B[j,
                                                        x$sign$index[j]] >= Bt)
    }
    if (!is.null(At) && !is.null(x$A)) {
      for (j in 1:nrow(x$sign)) sel[j] = sel[j] && (x$A[j,
                                                        x$sign$index[j]] >= At)
    }
    m = y[sel, ]
    if (nrow(m) > 0) {
      c("\n Group", colnames(x$comb)[i], " #sps. ", nrow(m),
        "\n")
      m = m[order(m$stat, decreasing = TRUE), cols]
      com_result[[colnames(x$comb)[i]]]<-m
      #  printCoefmat(m, signif.stars = TRUE, signif.legend = FALSE,                   digits = 4, P.values = TRUE, has.Pvalue = TRUE)
    }
  }
  Signif <- symnum(x$sign$p.value, corr = FALSE, na = FALSE,
                   cutpoints = c(0, 0.001, 0.01, 0.05, 0.1, 1), symbols = c("***",
                                                                            "**", "*", ".", " "))
  c("---\nSignif. codes: ", attr(Signif, "legend"), "\n")
  # names(com_result)<-colnames(x$comb)
  return(com_result)
}
summary_multipatt<-function(indicator_r.g, p){
  hcs<-attr(indicator_r.g,"y")
  y0<-hcs
  # sss<-summary(indicator_r.g)
  sss<-imesc_summary_multipatt(indicator_r.g,alpha=p)
  sssdf<-do.call(rbind,sss)
  hcs<-do.call(c, lapply(names(sss),function(x) rep(x,nrow(sss[[x]]))))
  indresult<-data.frame(group=hcs,var=do.call(c,lapply(sss,function(x) rownames(x))),sssdf)
  indresult_group<-indresult$group
  #indresult_group[1:2]<-c("1m","2300m")
  uni_lev_result<-unique(indresult_group)
  if(any(levels(y0)%in%uni_lev_result)){
    newlevels<-levels(y0)[levels(y0)%in%uni_lev_result]
    newlevels2<-uni_lev_result[!uni_lev_result%in%levels(y0)]
    factor_vector<-factor(indresult_group,levels=c(newlevels,newlevels2))
  } else{
    factor_vector<-factor(indresult_group)
  }
  indresult$group<-factor_vector

  indresult
}
filter_multipart_result<-function(indicator_r.g,npic, p){
  validate(need(isTRUE(npic>=1),"'Top per group' must be 1 or more."))
  sss<-imesc_summary_multipatt(indicator_r.g, p)

  top_result<-do.call(c,lapply(  seq_along(sss),function(i){

    x<-sss[[i]]
    vec<-rownames(na.omit(utils::head(x,npic)))
    vec1<-rep(i,length(vec))
    names(vec1)<-vec
    vec1
  }))
  top_result
}



