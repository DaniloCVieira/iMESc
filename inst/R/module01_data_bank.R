
#' The databank_module provides a comprehensive user interface and server logic for managing and interacting with
#' datasets in the iMESc application. It includes:
#'
#' ## Key Features:
#' 1. Dataset Inspection and Management:
#'    - View and edit data attributes such as numeric, factor, and coordinate attributes.
#'    - Add, delete, and manage spatial shapes (base, layer, and extra shapes).
#'    - Inspect Self-Organizing Maps (SOMs) and supervised model summaries.
#'
#' 2. Data Visualization and Interaction:
#'    - Tabbed navigation for different dataset attributes:
#'      numeric, factors, coordinates, shapes, SOMs, supervised models, and comments.
#'    - Interactive tables for data editing with support for large datasets.
#'    - Metrics visualization for supervised models, including resampling, final model, and test partition metrics.
#'
#' 3. User Actions:
#'    - Rename columns, add or remove attributes, and manage comments for datasets.
#'    - Upload and associate new data components, including coordinates and shape files.
#'
#' 4. Dynamic Data Handling:
#'    - Supports large datasets with dynamic column splitting for efficient rendering.
#'    - Enables conditional display of features based on dataset attributes (e.g., SOMs, supervised models).
#'
#' 5. Export and Download:
#'    - Download datasets, summary tables, and comments.
#'    - Export visualizations, including spatial plots and SOM summaries.
#'
#' 6. Integration with iMESc:
#'    - Seamlessly integrates with other modules to support preprocessing, visualization, and model evaluation workflows.

#' @export
databank_module <- list()

#' @export
databank_module$ui <- function(id) {
  module_progress("Loading module: Data Bank")
  ns <- NS(id)

  choices <- paste0("tab", 1:8)
  choices_names <- list(
    div(id = ns("tab1"), tipify_ui(icon("fas fa-archive", style = "color: #333;"), "Numeric-Attribute")),
    div(id = ns("tab2"), icon("fas fa-boxes")),
    div(id = ns("tab3"), icon("fas fa-map-marker-alt")),
    div(id = ns("tab5"), icon("far fa-map")),
    div(id = ns("tab4"), icon("far fa-calendar-alt")),
    div(id = ns("tab6"), icon("fas fa-braille")),
    div(id = ns("tab7"), img(src = sup_icon2, height = "17", width = "20")),
    div(id = ns("tab8"), icon("fas fa-comment"))
  )

  div(
    div(
      h4(
        "Data Bank",
        class = "imesc_title",
        title_help(ns("databank_help"), "View, edit and download the attributes of a Datalist: click for details")
      ),
      box_caret(
        ns("bank_tools"),
        title = "Datalist Attributes",
        color = "#374061ff",
        inline = FALSE,
        div(
          class = "bank_attr",
          div(
            style = "display: flex",
            pickerInput_fromtop_live(ns("data_bank"), NULL, choices = NULL),
            radioGroupButtons(
              ns("view_datalist"),
              NULL,
              choiceNames = choices_names,
              choiceValues = choices,
              status = "view_datalist"
            )
          )
        )
      ),
      tags$style(HTML("")),
      div(
        div(
          box_caret(
            ns("box_bank"),
            button_title2 = div(
              radioGroupButtons(ns("sl_radiotype"), NULL, c("Classification", "Regression")),
              uiOutput(ns("summary_attr"))
            ),
            title = inline(uiOutput(ns("selected_attr"))),
            button_title = div(
              actionLink(ns("download_table"), "Download", icon("download")),
              actionLink(ns("download_plot"), "Download", icon("download")),
              downloadLink(ns("comments_downs"), label = "Download", icon("download"))
            ),
            div(
              class = "half-drop-inline",
              div(
                style = "margin-top: -10px;padding-left: 20px;padding-top: 5px",
                tabsetPanel(
                  id = ns("tab_bank"),
                  type = "hidden",
                  header = uiOutput(ns("summary")),
                  tabPanel(
                    "tab1",
                    div(
                      style = " background: white;",
                      div(
                        style = "font-size: 11px; display: none",
                        id = ns("split_columns"),
                        render_warning(
                          title = NULL,
                          point_icon = FALSE,
                          icon = NULL,
                          fluidRow(
                            column(
                              12,
                              column(
                                4,
                                class = "mp0",
                                div("The selected 'Datalist' has many columns, which may slow rendering. Columns were splitted based on the 'Max Nº of Columns'.")
                              ),
                              column(
                                8,
                                class = "mp0",
                                class = "half-drop picker25",
                                div(
                                  style = "display: flex; flex-wrap:wrap; margin-left: 15px",
                                  numericInput(ns("col_interval"), "Max Nº of Columns:", 200),
                                  uiOutput(ns("split_data_out"))
                                )
                              )
                            )
                          )
                        )
                      ),
                      DT::dataTableOutput(ns("DT_data"))
                    )
                  ),
                  tabPanel(
                    "tab2",
                    div(style = "background: white;", DT::dataTableOutput(ns("DT_factors")))
                  ),
                  tabPanel(
                    "tab3",
                    div(style = " background: white;", uiOutput(ns("viewcoords")))
                  ),
                  tabPanel(
                    "tab4",
                    div(style = "background: white;", uiOutput(ns("viewtime")))
                  ),
                  tabPanel("tab5", uiOutput(ns("viewshapes"))),
                  tabPanel("tab6", uiOutput(ns("viewsom"))),
                  tabPanel(
                    "tab7",
                    div(
                      div(
                        style = "display: flex",
                        pickerInput_fromtop(
                          ns("sl_metrics"),
                          "Include:",
                          c(
                            "modelInfo" = "modelInfo",
                            "Resampling" = "resampling|tunning",
                            "finalModel" = "finalModel",
                            "Test" = "partition"
                          ),
                          multiple = TRUE,
                          selected = c("modelInfo", "resampling|tunning", "finalModel", "partition"),
                          width = "350px"
                        ),
                        numericInput(ns("round_sl"), "Round:", 3)
                      ),
                      uiOutput(ns("summary_sl"))
                    )
                  ),
                  tabPanel("tab8", uiOutput(ns("comments")))
                )
              )
            )
          )
        )
      )
    )
  )
}

#' @export
databank_module$server <- function(id, vals) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    available_models <- SL_models$models

    observeEvent(input$databank_help, {
      addResourcePath("imesc_www", "inst/www")
      showModal(modalDialog(
        title = "Data Bank: browse the attributes of a Datalist",
        easyClose = TRUE, size = "l",
        footer = modalButton("Close"),
        div(
          style = "font-size: 13px; line-height: 1.45",
          p("The Data Bank is where you look inside a Datalist. A Datalist is a data table (the Numeric-Attribute) plus everything attached to the same observations: factors, coordinates, dates, shapes, trained models and notes."),
          tags$img(src = "imesc_www/databank-help.png", style = "max-width: 100%; height: auto; margin: 4px 0 10px 0"),
          tags$ul(
            tags$li(strong("Choose the Datalist"), " in the picker of the Datalist Attributes box, then click the buttons next to it to switch between attributes. Hover a button to see its name."),
            tags$li(strong("Temporal, SOM and Supervised Models"), " buttons appear only when the Datalist has that attribute."),
            tags$li(strong("Rows, columns and NAs"), " of the table on screen are shown in the header of the view."),
            tags$li(strong("Editing:"), " double-click a cell of the Numeric or Factor table to change it. The change is written to the Datalist itself, so keep a copy (or a savepoint) if you need the original values."),
            tags$li(strong("Download"), " the table on screen (or the shapes plot) with the link at the top right of the view.")
          ),
          p(style = "color: #5f6b75", "To create, merge, rename or delete Datalists, use the tools of the Pre-processing module.")
        )
      ))
    })

    tab_titles <- c(
      tab1 = "Numeric-Attribute",
      tab2 = "Factor-Attribute",
      tab3 = "Coords-Attribute",
      tab4 = "Temporal-Attribute",
      tab5 = "Shapes-Attribute",
      tab6 = "SOM-Attribute",
      tab7 = "Supervised Models",
      tab8 = "Comments"
    )

    dt_opts_fixed <- list(
      pageLength = 15,
      info = FALSE,
      lengthMenu = list(c(15, -1), c("15", "All")),
      autoWidth = FALSE,
      scrollX = TRUE,
      scrollY = "280px",
      fixedColumns = list(leftColumns = 1, rightColumns = 0)
    )

    dt_opts_simple <- list(
      pageLength = 15,
      info = FALSE,
      lengthMenu = list(c(15, -1), c("15", "All")),
      autoWidth = TRUE,
      dom = "lt",
      scrollX = TRUE,
      scrollY = "280px"
    )

    getdata_bank <- reactive({
      req(length(vals$saved_data) > 0)
      req(input$data_bank)
      vals$saved_data[[input$data_bank]]
    })

    get_title_attr <- reactive({
      tab_titles[[input$view_datalist]]
    })

    summary_som <- reactive({
      mlist <- attr(getdata_bank(), "som")
      res <- lapply(names(mlist), function(i) supersom_summaries3(mlist[[i]], i))
      res2 <- data.frame(res)
      colnames(res2) <- NULL
      res2
    })

    table_sl_metrics <- reactive({
      sl_metrics_table(getdata_bank(), input$sl_radiotype)
    })

    get_download_data <- reactive({
      switch(
        input$view_datalist,
        tab1 = getdata_bank(),
        tab2 = attr(getdata_bank(), "factors"),
        tab3 = attr(getdata_bank(), "coords"),
        tab4 = attr(getdata_bank(), "time"),
        tab5 = NULL,
        tab6 = summary_som(),
        tab7 = {
          table <- table_sl_metrics()
          table$tunning <- gsub("<br>", "-", table$tunning)
          table
        },
        tab8 = NULL
      )
    })

    get_name_download <- reactive({
      if (identical(input$view_datalist, "tab7")) {
        suffix <- if (identical(input$sl_radiotype, "Classification")) "classification-summary" else "regression-summary"
        return(paste0(input$data_bank, "-", suffix))
      }

      paste0(input$data_bank, "-", get_title_attr())
    })

    update_imesc_models <- reactive({
      req(input$data_bank)
      data_x <- input$data_bank

      saved_models <- lapply(as.character(available_models), function(model) {
        attr(vals$saved_data[[data_x]], model)
      })

      models_in <- available_models[sapply(saved_models, length) > 0]
      if (length(models_in) == 0) return(NULL)

      saved_models <- saved_models[sapply(saved_models, length) > 0]
      names(saved_models) <- models_in

      for (i in seq_along(saved_models)) {
        for (j in names(saved_models[[i]])) {
          if (inherits(saved_models[[i]][[j]], "train")) {
            saved_models[[i]][[j]] <- list(m = saved_models[[i]][[j]])
          }
        }
      }

      for (i in seq_along(saved_models)) {
        attr(vals$saved_data[[data_x]], names(saved_models)[i]) <- saved_models[[i]]
      }

      NULL
    })

    get_metrics <- reactive({
      update_imesc_models()
      get_datalist_model_metrics(vals$saved_data, input$data_bank)
    })

    layers_choices <- reactive({
      eshape <- attr(getdata_bank(), "extra_shape")
      c("Base Shape" = "base_shape", "Layer Shape" = "layer_shape", names(eshape))
    })

    plot_shape <- reactive({
      if (input$pick_elayers %in% c("base_shape", "layer_shape")) {
        shape <- attr(getdata_bank(), input$pick_elayers)
      } else {
        shape <- attr(getdata_bank(), "extra_shape")[[input$pick_elayers]]
      }

      req(shape)
      ggplot(st_as_sf(shape)) +
        geom_sf() +
        theme(
          panel.background = element_rect(fill = "white"),
          panel.border = element_rect(fill = NA, color = "black", size = 0.5, linetype = "solid")
        )
    })

    get_data_split <- reactive({
      req(input$col_interval)
      fixed_dt_con$server2("numeric", getdata_bank(), input$col_interval)
    })

    combsom_down <- reactive({
      res <- do.call("cbind", lapply(attr(getdata_bank(), "som"), train.summary_fun))
      colnames(res) <- names(attr(getdata_bank(), "som"))
      data.frame(res)
    })

    getdown <- reactive({
      switch(
        vals$hand_down,
        data = getdata_bank(),
        factors = attr(getdata_bank(), "factors"),
        coords = attr(getdata_bank(), "coords"),
        time = attr(getdata_bank(), "time"),
        som = combsom_down()
      )
    })


    render_metrics <- function(table, round) {
      ncol_base <- max(attr(table, "ncol_train"))
      container <- container_global_caret(table)
      numeric_cols <- which(unlist(lapply(table, is.numeric)))
      table[, numeric_cols] <- round(table[, numeric_cols], round)

      tables <- DT::formatStyle(
        DT::formatStyle(
          DT::datatable(
            as.matrix(table),
            escape = FALSE,
            rownames = TRUE,
            container = container,
            options = list(lengthMenu = list(c(-1), c("All")), info = FALSE, autoWidth = FALSE, dom = "t")
          ),
          c(1),
          `border-left` = "solid 1px"
        ),
        c(ncol_base, ncol(table)),
        `border-right` = "solid 1px"
      )

      div(class = "half-drop-inline", DT::renderDataTable(tables))
    }

    output$summary_attr <- renderUI({
      req(get_download_data())
      # not ns("summary_attr"): that is the id of the output itself
      div(
        id = ns("summary_attr_box"),
        style = "display: flex;gap: 1px; align-items: flex-end",
        div(class = "icon_summary", span("rows:"), uiOutput(ns("nrows"))),
        div(class = "icon_summary", span("columns:"), uiOutput(ns("ncols"))),
        div(class = "icon_summary", span("NAs:"), uiOutput(ns("nas")))
      )
    })

    output$summary <- renderUI({
      # basic_summary(get_download_data())
    })

    output$nrows <- renderUI(div(class = "text_summary", nrow(get_download_data())))
    output$ncols <- renderUI(div(class = "text_summary", ncol(get_download_data())))
    output$nas <- renderUI(div(class = "text_summary", sum(is.na(get_download_data()))))
    output$selected_attr <- renderUI(get_title_attr())

    output$comments_downs <- downloadHandler(
      filename = function() paste(input$data_bank, "_comment_", Sys.Date(), ".txt", sep = ""),
      content = function(file) {
        res <- attr(getdata_bank(), "notes")
        res <- gsub("<br/>", "\n", res)
        writeLines(res, file, sep = "\n")
        beepr::beep(10)
      }
    )

    output$summary_sl <- renderUI({
      table <- table_sl_metrics()
      pic <- which(grepl(paste0(input$sl_metrics, collapse = "|"), colnames(table)))
      pic2 <- which(grepl("model_tag|model_name", colnames(table)))
      table <- table[, unique(sort(c(pic, pic2)))]

      div(
        tags$style(HTML(
          "
          .sl-table table.dataTable>thead>tr>th { padding: 5px }
          .sl-table table > thead > tr {}
          .sl-table table > thead > tr:nth-child(1) > th:nth-child(1) {
            z-index: 999;
            left: 0px
          }
          "
        )),
        div(
          class = "half-drop-inline sl-table",
          div(sl_metrics_format(table, input$round_sl), style = "overflow: auto;")
        )
      )
    })

    output$bank_input1 <- renderUI(div())

    output$viewshapes <- renderUI({
      div(
        span(
          inline(pickerInput(ns("pick_elayers"), "Shapes:", layers_choices(), width = "250px")),
          actionButton(ns("delete_elayer_shape"), icon("fas fa-trash-alt"))
        ),
        uiOutput(ns("viewbase")),
        uiOutput(ns("viewlayer")),
        uiOutput(ns("elayers")),
        plotOutput(ns("shape_plot"))
      )
    })

    output$shape_plot <- renderPlot(plot_shape())

    output$ddcogs3 <- renderUI({
      div(class = "ddlinks", actionLink(ns("ddcogs3"), "Edit changes"))
    })

    output$viewsom <- renderUI({
      validate(need(length(attr(getdata_bank(), "som")) > 0, "No SOM model found"))
      div(uiOutput(ns("supersom_summary")))
    })

    output$supersom_summary <- renderUI({
      mlist <- attr(getdata_bank(), "som")
      res_som <- lapply(names(mlist), function(i) supersom_summaries2(mlist[[i]], i))
      do.call(splitLayout, res_som)
    })

    output$comments <- renderUI({
      div(
        h4(
          strong("Comments"),
          inline(uiOutput(ns("comments_edit"))),
          inline(uiOutput(ns("comments_remove"))),
          inline(uiOutput(ns("comments_down")))
        ),
        div(uiOutput(ns("comment_data")))
      )
    })

    output$comments_remove <- renderUI({
      div(popify(shinyBS::bsButton(ns("comments_remove"), icon("fas fa-trash"), style = "button_active"), NULL, "Delete comment"))
    })

    output$comments_edit <- renderUI(actionButton(ns("comments_edit"), icon("fas fa-edit")))

    output$viewcoords <- renderUI({
      if (is.null(attr(getdata_bank(), "coords"))) {
        div(
          div(div(strong("No coords found in Datalist:", style = "color: red"), em(input$data_bank))),
          uiOutput(ns("add_coords_intru")),
          div(
            style = "margin-top: 20px",
            splitLayout(
              cellWidths = c("30%", "20%"),
              column(12, fileInput(inputId = ns("add_coords_file"), label = NULL)),
              column(12, uiOutput(ns("add_coords_button")))
            )
          )
        )
      } else {
        div(inline(DT::dataTableOutput(ns("DTcoords"))))
      }
    })

    output$viewbase <- renderUI({
      req(input$pick_elayers)
      req(input$pick_elayers == "base_shape")

      column(
        12,
        if (is.null(attr(getdata_bank(), "base_shape"))) {
          fluidRow(
            column(12, p(strong("No base_shape found in Datalist:", style = "color: red"), em(input$data_bank))),
            uiOutput(ns("add_base_intru")),
            column(
              12,
              style = "margin-top: 20px",
              splitLayout(
                cellWidths = c("30%", "20%"),
                column(12, fileInput(inputId = ns("add_base_file"), label = NULL, multiple = TRUE, accept = imesc_shape_accept)),
                column(12, uiOutput(ns("add_base_button")))
              )
            )
          )
        }
      )
    })

    output$viewlayer <- renderUI({
      req(input$pick_elayers)
      req(input$pick_elayers == "layer_shape")

      div(
        if (is.null(attr(getdata_bank(), "layer_shape"))) {
          fluidRow(
            column(12, p(strong("No layer_shape found in Datalist:", style = "color: red"), em(input$data_bank))),
            uiOutput(ns("add_layer_intru")),
            column(
              12,
              style = "margin-top: 20px",
              splitLayout(
                cellWidths = c("30%", "20%"),
                column(12, fileInput(inputId = ns("add_layer_file"), label = NULL, multiple = TRUE, accept = imesc_shape_accept)),
                column(12, uiOutput(ns("add_layer_button")))
              )
            )
          )
        }
      )
    })

    output$comment_data <- renderUI(HTML(attr(getdata_bank(), "notes")))

    output$ddcogs1_pick <- renderUI({
      pickerInput(ns("ddcogs1_pick"), div("Select a variable"), choices = colnames(getdata_bank()), selected = vals$ddcogs1_pick, width = "200px")
    })

    output$dfcogs1_pick <- renderUI({
      pickerInput(ns("dfcogs1_pick"), div("Select a factor"), choices = colnames(attr(getdata_bank(), "factors")), selected = vals$dfcogs1_pick, width = "200px")
    })

    output$ddcogs3_pick <- renderUI(span(strong("Datalist:"), em(input$data_bank, style = "color: SeaGreen")))

    output$ddcogs3_edit <- renderUI({
      pickerInput(ns("ddcogs3_edit"), div("Edit Changes:"), colnames(attr(getdata_bank(), "transf")), width = "200px", selected = vals$ddcogs3_edit)
    })

    output$ddcogs1_targ <- renderUI(input$ddcogs1_pick)
    output$dfcogs1_targ <- renderUI(input$dfcogs1_pick)

    output$add_coords_button <- renderUI({
      req(length(input$add_coords_file$datapath) > 0)
      actionButton(
        ns("add_coords"),
        icon = icon("fas fa-arrow-right"),
        strong(tipify_ui(icon("fas fa-warehouse"), "Click to save to the Datalist"), "Add", style = "button_active")
      )
    })

    output$add_coords_intru <- renderUI({
      div(
        div(style = "margin-top: 20px", strong("1. Use the button below to upload one.")),
        if (length(input$add_coords_file$datapath) > 0) {
          div(
            div(
              style = "margin-top: 20px",
              strong("2. Click ", strong("Add", style = "color: SeaGreen"), " to insert it to the Datalist:", em(input$data_bank, style = "color: SeaGreen"))
            ),
            div(uiOutput(ns("error_coords")))
          )
        }
      )
    })

    shape_upload_hint <- div(
      style = "margin-top: 5px; color: gray",
      em("a .rds file, or the files of a shapefile selected together (.shp, .shx, .dbf and .prj; it is converted to longitude/latitude).")
    )

    output$add_base_button <- renderUI({
      req(length(input$add_base_file$datapath) > 0)
      actionButton(
        ns("add_base"),
        icon = icon("fas fa-arrow-right"),
        strong(tipify_ui(icon("fas fa-warehouse"), "Click to save to the Datalist"), "Add", style = "button_active")
      )
    })

    output$add_base_intru <- renderUI({
      column(
        12,
        column(12, style = "margin-top: 20px", strong("1. Use the button below to upload one:"), shape_upload_hint),
        if (length(input$add_base_file$datapath) > 0) {
          column(
            12,
            style = "margin-top: 20px",
            strong("2. Click ", strong("Add", style = "color: SeaGreen"), " to insert it to the Datalist:", em(input$data_bank, style = "color: SeaGreen"))
          )
        }
      )
    })

    output$add_layer_button <- renderUI({
      req(length(input$add_layer_file$datapath) > 0)
      actionButton(
        ns("add_layer"),
        icon = icon("fas fa-arrow-right"),
        strong(tipify_ui(icon("fas fa-warehouse"), "Click to save to the Datalist"), "Add", style = "button_active")
      )
    })

    output$add_layer_intru <- renderUI({
      column(
        12,
        column(12, style = "margin-top: 20px", strong("1. Use the button below to upload one:"), shape_upload_hint),
        if (length(input$add_layer_file$datapath) > 0) {
          column(
            12,
            style = "margin-top: 20px",
            strong("2. Click ", strong("Add", style = "color: SeaGreen"), " to insert it to the Datalist:", em(input$data_bank, style = "color: SeaGreen"))
          )
        }
      )
    })

    output$split_data_out <- renderUI({
      data <- getdata_bank()
      req(input$col_interval)
      # keeps the group on screen when the table is re-rendered after a cell edit
      div(class = "picker25", fixed_dt_con$ui(ns("numeric"), data, input$col_interval, label = "Show Group:",
                                              selected = isolate(input[["numeric-data_container"]])))
    })

    output$DT_data <- DT::renderDataTable(
      {
        data <- getdata_bank()
        req(data)
        req(is.data.frame(data))
        if (ncol(data) > input$col_interval) data <- get_data_split()
        data
      },
      extensions = c("FixedColumns", "FixedHeader"),
      # numbers shown with 7 significant digits, as R prints them (display only: the data, the
      # sorting and the cell editor keep the full values)
      options = c(dt_opts_fixed, list(columnDefs = list(list(
        targets = "_all",
        render = DT::JS("function(data, type) {return type === 'display' && typeof data === 'number' ? String(Number(data.toPrecision(7))) : data;}")
      )))),
      rownames = TRUE,
      class = "cell-border compact stripe",
      editable = list(target = "cell", disable = list(columns = 0))
    )

    output$DT_factors <- DT::renderDataTable(
      {
        req(getdata_bank())
        data <- attr(getdata_bank(), "factors")
        validate(need(ncol(data) < 1000, "Preview not available for data with more than 1000 columns"))
        data
      },
      extensions = c("FixedColumns", "FixedHeader"),
      options = dt_opts_fixed,
      rownames = TRUE,
      class = "cell-border compact stripe",
      editable = list(target = "cell", disable = list(columns = 0))
    )

    output$DTcoords <- DT::renderDataTable(
      data.frame(attr(getdata_bank(), "coords")),
      options = dt_opts_simple,
      rownames = TRUE,
      class = "cell-border compact stripe"
    )

    output$viewtime <- renderUI({
      if (is.null(attr(getdata_bank(), "time"))) {
        div(
          div(
            strong("No Temporal-Attribute found in Datalist:", style = "color: red"),
            em(input$data_bank)
          )
        )
      } else {
        div(inline(DT::dataTableOutput(ns("DT_time"))))
      }
    })

    output$DT_time <- DT::renderDataTable(
      {
        data <- attr(getdata_bank(), "time")
        validate(need(!is.null(data), "No Temporal-Attribute found in this Datalist."))
        data.frame(data)
      },
      options = dt_opts_simple,
      rownames = TRUE,
      class = "cell-border compact stripe",
      # read only: the Temporal-Attribute is edited in Pre-processing > Options > Edit Temporal-Attribute
      editable = FALSE
    )

    removechange <- reactive({
      modalDialog(
        size = "m",
        easyClose = TRUE,
        footer = NULL,
        div(
          inline(uiOutput(ns("ddcogs3_pick"))),
          span(
            inline(uiOutput(ns("ddcogs3_edit"))),
            shinyBS::bsButton(ns("ddcogs1_rename_remove"), icon(verify_fa = FALSE, name = NULL, class = "fas fa-trash-alt")),
            modalButton("Dismiss")
          ),
          div(renderPrint(attr(getdata_bank(), "transf")))
        )
      )
    })


    modal_comment <- reactive({
      modalDialog(
        title = "Create a comment",
        easyClose = TRUE,
        footer = div(modalButton("Cancel"), actionButton(ns("confirm_note"), "3. Confirm")),
        div(uiOutput(ns("note_target")), uiOutput(ns("note_create")))
      )
    })

    output$note_target <- renderUI({
      tags$div(
        style = "max-width: 250px",
        pickerInput(ns("note_targ"), "1. Select the target Datalist:", names(vals$saved_data), selected = vals$cur_data)
      )
    })

    output$note_create <- renderUI({
      req(input$note_targ)
      textAreaInput(
        ns("note_new"),
        "2. Comments:",
        value = gsub("<br/>", "\n", attr(vals$saved_data[[input$note_targ]], "notes")),
        width = "500px",
        height = "150px",
        cols = NULL,
        rows = NULL,
        placeholder = NULL,
        resize = "both"
      )
    })

    observe({
      shinyjs::toggle("sl_radiotype", condition = input$view_datalist == "tab7")
    })

    observe({
      shinyjs::toggle("summary_attr", condition = input$view_datalist %in% c("tab1", "tab2", "tab3", "tab4"))
    })

    observe({
      shinyjs::toggle("download_table", condition = input$view_datalist %in% c("tab1", "tab2", "tab3", "tab4", "tab6", "tab7"))
      shinyjs::toggle("download_plot", condition = input$view_datalist %in% c("tab5"))
      shinyjs::toggle("comments_downs", condition = input$view_datalist %in% c("tab8"))
    })

    observeEvent(input$view_datalist, {
      vals$cur_view_datalist <- input$view_datalist
      updateTabsetPanel(session, "tab_bank", selected = input$view_datalist)
    })

    observeEvent(vals$saved_data, {
      choices <- names(vals$saved_data)
      selected <- get_selected_from_choices(vals$cur_data, choices)
      updatePickerInput(session, "data_bank", choices = choices, selected = selected)
    })

    observeEvent(ignoreInit = TRUE, input$download_table, {
      vals$hand_down <- "generic"
      module_ui_downcenter("downcenter")
      data <- get_download_data()
      name <- get_name_download()
      callModule(module_server_downcenter, "downcenter", vals = vals, data = data, name = name)
    })

    observeEvent(ignoreInit = TRUE, input$download_plot, {
      vals$hand_plot <- "generic_gg"
      generic <- imesc_plot_or_null(plot_shape())
      message <- name_c <- "Shape"
      module_ui_figs("downfigs")
      datalist_name <- attr(getdata_bank(), "datalist")
      callModule(module_server_figs, "downfigs", vals = vals, message = message, name_c = name_c, generic = generic, datalist_name = datalist_name)
    })

    observeEvent(input$data_bank, {
      choices <- paste0("tab", 1:8)
      choices_names <- list(
        div(id = ns("tab1"), icon("fas fa-archive"), cogs_title = "Numeric-Attribute"),
        div(id = ns("tab2"), icon("fas fa-boxes"), cogs_title = "Factor-Attribute"),
        div(id = ns("tab3"), icon("fas fa-map-marker-alt"), cogs_title = "Coords-Attribute"),
        div(id = ns("tab4"), icon("far fa-calendar-alt"), cogs_title = "Temporal-Attribute"),
        div(id = ns("tab5"), icon("far fa-map"), cogs_title = "Shapes-Attribute"),
        div(id = ns("tab6"), icon("fas fa-braille"), cogs_title = "SOM-Attribute"),
        div(id = ns("tab7"), img(src = sup_icon2, height = "17", width = "20"), cogs_title = "Supervised Models"),
        div(id = ns("tab8"), icon("fas fa-comment"), cogs_title = "Comments")
      )

      somyes <- length(attr(getdata_bank(), "som")) > 0
      supyes <- any(sapply(get_metrics(), length) > 0)
      timeyes <- !is.null(attr(getdata_bank(), "time")) && ncol(attr(getdata_bank(), "time")) > 0

      for (tab in c(if (isFALSE(somyes)) "tab6", if (isFALSE(supyes)) "tab7", if (isFALSE(timeyes)) "tab4")) {
        rem <- which(choices == tab)
        choices <- choices[-rem]
        choices_names[rem] <- NULL
      }

      selected <- get_selected_from_choices(vals$cur_view_datalist, choices)
      vals$cur_view_datalist <- selected
      vals$curview_databank <- selected
      updateRadioGroupButtons(session, "view_datalist", choiceValues = choices, choiceNames = choices_names, selected = selected)
      updateTabsetPanel(session, "tab_bank", selected = selected)

      shinyBS::addPopover(session, "tab1", NULL, "Numeric-Attribute")
      shinyBS::addPopover(session, "tab2", NULL, "Factor-Attribute")
      shinyBS::addPopover(session, "tab3", NULL, "Coords-Attribute")
      shinyBS::addPopover(session, "tab4", NULL, "Temporal-Attribute")
      shinyBS::addPopover(session, "tab5", NULL, "Shapes-Attribute")
      shinyBS::addPopover(session, "tab6", NULL, "SOM-Attribute")
      shinyBS::addPopover(session, "tab7", NULL, "Supervised Models")
      shinyBS::addPopover(session, "tab8", NULL, "Comments")
    })

    observeEvent(ignoreInit = TRUE, input$data_bank, {
      vals$cur_data <- input$data_bank
    })

    observeEvent(ignoreInit = TRUE, input$view_datalist, {
      vals$curview_databank <- input$view_datalist
    })

    # the group picker is needed whenever the table is split (more columns than 'Max Nº of Columns')
    observeEvent(list(getdata_bank(), input$col_interval), {
      data <- getdata_bank()
      shinyjs::toggle("split_columns", condition = ncol(data) > 200 || isTRUE(ncol(data) > input$col_interval))
    })

    observeEvent(ignoreInit = TRUE, input$DT_data_cell_edit, {
      row <- input$DT_data_cell_edit$row
      clmn <- input$DT_data_cell_edit$col
      # column 0 holds the observation IDs (row names)
      if (!isTRUE(clmn > 0)) {
        showNotification("Observation IDs cannot be edited in the table.", type = "warning")
        return()
      }
      value <- if (input$DT_data_cell_edit$value == "") NA else as.numeric(input$DT_data_cell_edit$value)

      if (isTRUE(ncol(vals$saved_data[[input$data_bank]]) > input$col_interval)) {
        vals$saved_data[[input$data_bank]][colnames(get_data_split())][row, clmn] <- value
      } else {
        vals$saved_data[[input$data_bank]][row, clmn] <- value
      }
    })

    observeEvent(ignoreInit = TRUE, input$DT_factors_cell_edit, {
      factors <- attr(getdata_bank(), "factors")
      row <- input$DT_factors_cell_edit$row
      clmn <- input$DT_factors_cell_edit$col
      value <- input$DT_factors_cell_edit$value
      # column 0 holds the observation IDs (row names)
      if (!isTRUE(clmn > 0)) {
        showNotification("Observation IDs cannot be edited in the table.", type = "warning")
        return()
      }

      if (!value %in% levels(factors[, clmn])) {
        levels(factors[, clmn]) <- c(levels(factors[, clmn]), value)
        factors[row, clmn] <- value
        attr(vals$saved_data[[input$data_bank]], "factors") <- factors
      } else {
        attr(vals$saved_data[[input$data_bank]], "factors")[row, clmn] <- value
      }
    })

    observeEvent(ignoreInit = TRUE, input$delete_coords, {
      showModal(
        modalDialog(
          title = "Are you sure?",
          column(
            12,
            style = "margin-top: 20px; margin-bottom: 20px",
            h5(strong("Remove coords from", style = "color: red"), span("Datalist:"), em(input$data_bank, style = "color: gray")),
            shinyBS::bsButton(ns("delete_coords_yes"), icon = icon(verify_fa = FALSE, name = NULL, class = "far fa-trash-alt"), "Confirm", style = "button_active", block = TRUE)
          ),
          easyClose = TRUE,
          size = "s"
        )
      )
    })

    observeEvent(ignoreInit = TRUE, input$delete_coords_yes, {
      attr(vals$saved_data[[input$data_bank]], "coords") <- NULL
      removeModal()
      updateRadioGroupButtons(session, "view_datalist", selected = "tab3")
    })

    observeEvent(ignoreInit = TRUE, input$trash_som, {
      showModal(
        modalDialog(
          easyClose = TRUE,
          title = strong("Remove Som-Attribute"),
          div(
            div(
              div(
                style = "overflow-y: scroll;height: 200px;overflow-x: scroll; padding-top: 10px",
                checkboxGroupInput(ns("remove_som"), NULL, choices = names(attr(getdata_bank(), "som")))
              )
            ),
            shinyBS::bsButton(ns("delete_som"), icon = icon(verify_fa = FALSE, name = NULL, class = "far fa-trash-alt"), "Delete", style = "button_active", block = TRUE, value = FALSE)
          )
        )
      )
    })

    observeEvent(ignoreInit = TRUE, input$delete_som, {
      showModal(
        modalDialog(
          title = "Are you sure?",
          column(
            12,
            style = "margin-top: 20px; margin-bottom: 20px",
            h5(strong("Remove som", style = "color: red"), em(paste0(input$remove_som, collapse = "; "), style = "color: gray")),
            shinyBS::bsButton(ns("delete_som_yes"), icon = icon(verify_fa = FALSE, name = NULL, class = "far fa-trash-alt"), "Confirm", style = "button_active", block = TRUE)
          ),
          easyClose = TRUE,
          size = "s"
        )
      )
    })

    observeEvent(ignoreInit = TRUE, input$delete_som_yes, {
      attr(vals$saved_data[[input$data_bank]], "som")[input$remove_som] <- NULL
      removeModal()
    })

    # one .rds/.rda (as before) or the files of one shapefile selected together (converted to
    # longitude/latitude); NULL with a message when they cannot be read
    read_shape_file <- function(files, what) {
      if (is.null(files) || !NROW(files)) {
        showNotification("Choose a shape file (.rds) or the files of a shapefile first.", type = "warning")
        return(NULL)
      }
      tryCatch(imesc_read_shape_upload(files, what), error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 8)
        NULL
      })
    }

    observeEvent(ignoreInit = TRUE, input$add_base, {
      t <- read_shape_file(input$add_base_file, "Base-Shape")
      req(t)

      attr(vals$saved_data[[input$data_bank]], "base_shape") <- t
      updateRadioGroupButtons(session, "view_datalist", selected = "tab5")
    })

    observeEvent(ignoreInit = TRUE, input$add_layer, {
      t <- read_shape_file(input$add_layer_file, "Layer-Shape")
      req(t)

      attr(vals$saved_data[[input$data_bank]], "layer_shape") <- t
      updateRadioGroupButtons(session, "view_datalist", selected = "tab5")
      t
    })

    observeEvent(ignoreInit = TRUE, input$add_coords_file, {
      output$error_coords <- renderUI(NULL)
    })

    observeEvent(ignoreInit = TRUE, input$add_coords, {
      req(input$add_coords_file$datapath)
      coords <- try(data.frame(data.table::fread(input$add_coords_file$datapath)), silent = TRUE)
      coords_error <- function(msg) {
        output$error_coords <- renderUI(div(strong(msg, style = "color: red")))
      }
      if (inherits(coords, "try-error") || !isTRUE(ncol(coords) >= 1) || !isTRUE(nrow(coords) > 0)) {
        coords_error("The file could not be read as a table (.csv).")
        return()
      }
      if (anyDuplicated(coords[, 1]) || anyNA(coords[, 1])) {
        coords_error("The observation IDs (first column) must be unique and filled in.")
        return()
      }
      rownames(coords) <- coords[, 1]
      coords[, 1] <- NULL
      if (ncol(coords) != 2) {
        coords_error("Invalid Entries. The first column must contain the name of the observations. The second and third columns must contain the longitude and latitude respectively")
        return()
      }

      if (ncol(coords) != 2) {
        output$error_coords <- renderUI({
          div(strong(
            "Invalid Entries. The first column must contain the name of the observations. The second and third columns must contain the longitude and latitude respectively",
            style = "color: red"
          ))
        })
      }

      if (any(rownames(coords) %in% rownames(getdata_bank())) == FALSE) {
        output$error_coords <- renderUI({
          div(strong(
            "None of the IDs of the banked coordinates are compatible with the ids of the selected datalist. Please bank coordinates with valid IDs",
            style = "color: red"
          ))
        })
      }

      req(any(rownames(coords) %in% rownames(getdata_bank())))

      attr(vals$saved_data[[input$data_bank]], "coords") <- na.omit(coords[rownames(getdata_bank()), ])
      updateRadioGroupButtons(session, "view_datalist", selected = "tab3")
    })

    observeEvent(ignoreInit = TRUE, input$delete_elayer_shape, {
      req(input$pick_elayers)
      showModal(
        modalDialog(
          title = "Are you sure?",
          column(
            12,
            style = "margin-top: 20px; margin-bottom: 20px",
            h5(strong("Remove the shape", style = "color: red"), em(input$pick_elayers, style = "color: gray"), span("from Datalist:"), em(input$data_bank, style = "color: gray")),
            shinyBS::bsButton(ns("delete_elayer_shape_yes"), icon = icon(verify_fa = FALSE, name = NULL, class = "far fa-trash-alt"), "Confirm", style = "button_active", block = TRUE)
          ),
          easyClose = TRUE,
          size = "s"
        )
      )
    })

    observeEvent(ignoreInit = TRUE, input$delete_elayer_shape_yes, {
      req(input$pick_elayers)

      if (identical(input$pick_elayers, "base_shape")) {
        attr(vals$saved_data[[input$data_bank]], "base_shape") <- NULL
      } else if (identical(input$pick_elayers, "layer_shape")) {
        attr(vals$saved_data[[input$data_bank]], "layer_shape") <- NULL
      } else {
        attr(vals$saved_data[[input$data_bank]], "extra_shape")[[input$pick_elayers]] <- NULL
      }

      removeModal()
      updateRadioGroupButtons(session, "view_datalist", selected = "tab5")
    })

    observeEvent(ignoreInit = TRUE, input$ddcogs1_pick, {
      vals$ddcogs1_pick <- input$ddcogs1_pick
    })

    observeEvent(ignoreInit = TRUE, input$dfcogs1_pick, {
      vals$dfcogs1_pick <- input$dfcogs1_pick
    })

    observeEvent(ignoreInit = TRUE, input$ddcogs3_edit, {
      vals$ddcogs3_edit <- input$ddcogs3_edit
    })

    observeEvent(ignoreInit = TRUE, input$ddcogs3, {
      showModal(removechange())
    })

    observeEvent(ignoreInit = TRUE, input$ddcogs1_rename_remove, {
      attr(vals$saved_data[[input$data_bank]], "transf") <- data.frame(attr(vals$saved_data[[input$data_bank]], "transf"))
      attr(vals$saved_data[[input$data_bank]], "transf")[input$ddcogs3_edit] <- NULL
    })

    observeEvent(ignoreInit = TRUE, input$ddcogs1, {
      showModal(
        modalDialog(
          size = "m",
          easyClose = TRUE,
          footer = NULL,
          div(
            inline(uiOutput(ns("ddcogs1_pick"))),
            span(
              inline(textInput(ns("ddcogs1_rename"), div("Rename Variable:", em(inline(uiOutput(ns("ddcogs1_targ"))), style = "color: SeaGreen")), placeholder = "New name", width = "200px")),
              shinyBS::bsButton(ns("ddcogs1_rename_go"), "Rename"),
              modalButton("Dismiss")
            )
          )
        )
      )
    })

    observeEvent(ignoreInit = TRUE, input$dfcogs1, {
      showModal(
        modalDialog(
          size = "m",
          easyClose = TRUE,
          footer = NULL,
          div(
            inline(uiOutput(ns("dfcogs1_pick"))),
            span(
              inline(textInput(ns("dfcogs1_rename"), div("Rename Factors:", em(inline(uiOutput(ns("dfcogs1_targ"))), style = "color: SeaGreen")), placeholder = "New name", width = "200px")),
              shinyBS::bsButton(ns("dfcogs1_rename_go"), "Rename"),
              modalButton("Dismiss")
            )
          )
        )
      )
    })

    observeEvent(ignoreInit = TRUE, input$ddcogs1_rename_go, {
      updateTextInput(session, "view_datalist", value = "data")
      req(input$ddcogs1_rename != "")
      pic <- which(colnames(getdata_bank()) == input$ddcogs1_pick)
      colnames(vals$saved_data[[input$data_bank]])[pic] <- input$ddcogs1_rename
    })

    observeEvent(ignoreInit = TRUE, input$dfcogs1_rename_go, {
      req(input$dfcogs1_rename != "")
      pic <- which(colnames(attr(getdata_bank(), "factors")) == input$dfcogs1_pick)
      colnames(attr(vals$saved_data[[input$data_bank]], "factors"))[pic] <- input$dfcogs1_rename
    })

    observeEvent(ignoreInit = TRUE, input$comments_remove, {
      showModal(
        modalDialog(
          title = "Are you sure?",
          column(
            12,
            style = "margin-top: 20px; margin-bottom: 20px",
            h5(strong("Delete the comment of", style = "color: red"), span("Datalist:"), em(input$data_bank, style = "color: gray")),
            shinyBS::bsButton(ns("comments_remove_yes"), icon = icon(verify_fa = FALSE, name = NULL, class = "far fa-trash-alt"), "Confirm", style = "button_active", block = TRUE)
          ),
          easyClose = TRUE,
          size = "s"
        )
      )
    })

    observeEvent(ignoreInit = TRUE, input$comments_remove_yes, {
      attr(vals$saved_data[[input$data_bank]], "notes") <- NULL
      removeModal()
    })

    observeEvent(ignoreInit = TRUE, input$comments_edit, {
      showModal(modal_comment())
    })

    observeEvent(ignoreInit = TRUE, input$confirm_note, {
      vals$note <- gsub("\n", "<br/>", input$note_new)
      attr(vals$saved_data[[input$note_targ]], "notes") <- vals$note
      vals$note <- NULL
      showModal(removeModal())
    })

    observe({
      req(vals$update_state)
      update_state <- vals$update_state
      ids <- names(update_state)
      update_on <- grepl(id, ids)
      names(update_on) <- ids
      to_loop <- names(which(update_on))

      withProgress(min = 1, max = length(to_loop), message = "Restoring", {
        for (i in to_loop) {
          idi <- gsub(paste0(id, "-"), "", i)
          incProgress(1)
          restored <- restoreInputs2(session, idi, update_state[[i]])

          if (isTRUE(restored)) vals$update_state[[i]] <- NULL
        }
      })
    })
  })
}


# Auxiliar functions
get_test_metrics<-function(m){
  if(inherits(attr( m,"test"),"data.frame")){
    test_data<-as.matrix(attr(m,"test"))
    colnames(test_data)<-colnames(getdata_model(m))
    pred<-suppressWarnings(predict(m,test_data))
    if(inherits(attr(m,"sup_test"),"data.frame")){
      obs<-attr(m,"sup_test")[,1]
    } else{
      obs<-attr(m,"sup_test")
    }
    if(length(obs)!=length(pred)){
      df<-"None"
    } else{
      df<-cbind(data.frame(nobs=length(pred),rbind( caret::postResample(pred,obs))
      ))
    }
    colnames(df)<-paste0("partition_",colnames(df))

    return(df)
  }
  "None"

}
sl_metrics_table<-function(data,type="Classification"){
  res<-lapply(available_models,function(tag){

    models<-attr(data,tag,exact=TRUE)

    res0<-lapply(models,function(x){

      m<-x$m
      training_model_type=m$modelType
      if(training_model_type==type){
        m$modelInfo$predict
        available_models
        #attr(m,"test")<-NULL
        metrics<-metrics_default<-m$results[rownames(m$bestTune),]
        metrics_default[colnames(m$bestTune)]<-NULL
        colnames(metrics_default)<-paste0("resampling_",colnames(metrics_default))
        metrics_tunning<-metrics[colnames(m$bestTune)]
        #colnames(metrics_tunning)<-paste0("tunning_",colnames(metrics_tunning))

        if(inherits(m$finalModel,"randomForest")){
          pred<-rf_oob_pred(m$finalModel,getdata_model(m))
        } else{
          pred<-predict(m)

        }

        final_metrics<-data.frame(rbind(caret::postResample(pred,getdata_model(m,"test"))))

        colnames(final_metrics)<-paste0("finalModel_",colnames(final_metrics))
        partion_metrics<-    get_test_metrics(m)
        tunning<-do.call(paste0,lapply(1:ncol(metrics_tunning),function(i){
          name<-colnames(metrics_tunning)[i]
          a<-paste0(name,'=',metrics_tunning[,i])
          b<-NULL
          if(i<ncol(metrics_tunning)){
            b<-"<br>"
          }
          paste0(a,b)
        }))

        data.frame(
          training_model_tag=tag,
          training_model_name=attr(m,'model_name'),
          modelInfo_model_type=training_model_type,
          modelInfo_datalist_y=gety_datalist_model(m),
          modelInfo_y=attr(m,"supervisor"),
          modelInfo_nobs=nrow(m$trainingData),
          metrics_default,
          tunning=tunning,
          final_metrics,
          partion_metrics
        )


      } else{
        NULL
      }

    })
    res0<-res0[sapply(res0,length)>0]
    data.table::rbindlist(res0, fill=T)
  })
  res<-res[sapply(res,length)>0]



  result<-data.table::rbindlist(res, fill=T)



  table<-data.frame(result)
  colnames(table)<-colnames(result)
  table
}
sl_metrics_format<-function(table,round){
  end_training<-NULL
  end_resampling<-NULL
  end_partition<-NULL
  end_final<-NULL
  end_modelInfo<-NULL

  et<-which(grepl("training",colnames(table)))
  er<-which(grepl("tunning",colnames(table)))
  ep<-which(grepl("partition",colnames(table)))
  ef<-which(grepl("finalModel",colnames(table)))
  ei<-which(grepl("modelInfo",colnames(table)))


  if(length(et)>0)
    end_training<-max(et)

  if(length(er)>0)
    end_resampling<-max(er)

  if(length(ep)>0)
    end_partition<-max(ep)

  if(length(ef)>0)
    end_final<-max(ef)

  if(length(ei)>0)
    end_modelInfo<-max(ei)


  border_positions<-c(end_training,end_modelInfo,end_resampling,end_final,end_partition)
  numeric_cols <- sapply(table, is.numeric)
  req(length(numeric_cols)>0)
  container=sl_metrics_container(table)
  dt <- DT::formatStyle(
    DT::formatStyle(
      DT::formatRound(
        DT::datatable(
          as.matrix(table),
          extensions = c("FixedColumns", "FixedHeader"),
          escape = FALSE,
          container = container,
          options = list(
            info = FALSE,
            dom = "t",
            rownames = FALSE,
            autoWidth = TRUE,
            deferRender = TRUE,
            scroller = TRUE,
            fixedColumns = list(
              leftColumns = 2,
              rightColumns = 0
            ),
            fixedHeader = 2
          )
        ),
        columns = which(numeric_cols),
        digits = round
      ),
      c(1),
      `border-left` = "solid 1px"
    ),
    border_positions,
    `border-right` = "solid 1px"
  )



}
get_sl_metric_cols<-function(cols,left=F){withTags(
  lapply(seq_along(cols),function(i){
    if(i==length(cols)){
      th(cols[i],style="border-right: 1px solid")
    } else{
      if(i==1&isTRUE(left)){
        th(cols[i],style="border-left: 1px solid")
      } else{
        th(cols[i])
      }

    }
  })
)}
sl_metrics_container<-function(table){
  table<-data.frame(table)
  #table=data.frame(table)
  #rownames(table)<-NULL
  #colnames(table)<-NULL
  end_modelInfo<-length(which(grepl("modelInfo",colnames(table))))
  end_training<-length(which(grepl("training",colnames(table))))
  end_resampling<-length(which(grepl("resampling|tunning",colnames(table))))
  end_partition<-length(which(grepl("partition",colnames(table))))
  end_final<-length(which(grepl("finalModel",colnames(table))))




  cols_modelInfo<-colnames(table)[grepl("modelInfo_",colnames(table))]
  cols_training<-colnames(table)[grepl("training_",colnames(table))]
  cols_resampling<-colnames(table)[grepl("tunning|resampling_",colnames(table))]
  cols_finalModel<-colnames(table)[grepl("finalModel_",colnames(table))]
  cols_partition<-colnames(table)[grepl("partition_",colnames(table))]


  cols_modelInfo<-gsub('modelInfo_',"",cols_modelInfo)
  cols_training<-gsub('training_',"",cols_training)
  cols_resampling<-gsub('resampling_',"",cols_resampling)
  cols_finalModel<-gsub('finalModel_',"",cols_finalModel)
  cols_partition<-gsub('partition_',"",cols_partition)

  res<-withTags(table(
    class = 'display',
    thead(
      tr(
        if(end_training>0){
          #th(colspan = end_training, 'Models',style = "border-top: solid 1px;border-left: solid 1px;border-right: solid 1px;")
          HTML(paste0(
            "<th style='border-top: solid 1px;border-left: solid 1px;border-right: solid 1px;position: sticky;' class='sorting dtfc-fixed-left' tabindex='0' rowspan='1' colspan='",end_training,"'><span style='color: royalblue'>Models</span></th>"
          ))

        },
        if(end_modelInfo>0){
          #th(colspan = end_modelInfo, 'modelInfo',style = "border-top: solid 1px;border-left: solid 1px;border-right: solid 1px;")
          HTML(paste0(
            "<th style='border-top: solid 1px;border-left: solid 1px;border-right: solid 1px;' class='sorting dtfc-fixed-left' tabindex='0' rowspan='1' colspan='",end_modelInfo,"'><span style='color: royalblue'>modelInfo</span></th>"
          ))

        },

        if(end_resampling>0){
          th(colspan = end_resampling, span('Resampling metrics',style='color: royalblue'),style = "border-top: solid 1px;border-right: solid 1px;")
        },
        if(end_final>0){
          th(colspan = end_final, span('finalModel metrics',style='color: royalblue'),style = "border-top: solid 1px;;border-right: solid 1px;")
        },
        if(end_partition>0){
          th(colspan =end_partition, span('Test metrics',style='color: royalblue'),style = "border-top: solid 1px;border-right: solid 1px;")}
      ),
      tr(

        if(length(cols_training)>0)
          get_sl_metric_cols(cols_training, left=T),
        if(length(cols_modelInfo)>0)
          get_sl_metric_cols(cols_modelInfo, left=T),
        if(length(cols_resampling)>0)
          get_sl_metric_cols(cols_resampling),
        if(length(cols_finalModel)>0)
          get_sl_metric_cols(cols_finalModel),
        if(length(cols_partition)>0)
          get_sl_metric_cols(cols_partition)

      )


    )))
  res

}
fixed_dt_con<-list()
fixed_dt_con$ui<-function(id,data,max_length=100, label="Show columns:",selected=NULL){
  if(is.null(data)){
    return(NULL)
  }
  vecs<-split_vector_max_elements(1:ncol(data),max_length)
  choices_containers<-sapply(vecs,function(x) paste(range(x),collapse="-"))
  choices_names<-names(choices_containers)
  names(choices_names)<-choices_containers
  if(!isTRUE(selected %in% choices_names)) selected<-NULL
  ns<-NS(id)
  div(
    pickerInput_fromtop(ns("data_container"),label , choices_names,selected=selected)

  )
}
fixed_dt_con$server<-function(id,data,max_length=100){
  moduleServer(id,function(input,output,session){

    if(is.null(data)){
      return(NULL)
    }
    vecs<-split_vector_max_elements(1:ncol(data),max_length)
    data_containers<-lapply(vecs,function(x) data[,x])
    output$data_render<-renderUI({
      div(
        class="half-drop-inline",
        style="max-width: 100%; overflow-x: auto",
        fixed_dt(data_containers[[input$data_container]],scrollY = "300px",scrollX=T)
      )
    })
  })
}
fixed_dt_con$server2<-function(id,data,max_length=100){
  moduleServer(id,function(input,output,session){

    if(is.null(data)){
      return(NULL)
    }
    vecs<-split_vector_max_elements(1:ncol(data),max_length)
    data_containers<-lapply(vecs,function(x) data[,x])

    if(!is.null(input$data_container))
      return(data_containers[[input$data_container]])
  })
}

