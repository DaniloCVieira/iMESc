


##################

# This module provides an interactive interface for training and managing
# supervised machine learning models in a Shiny application. It includes
# both UI and server logic to facilitate:
#
# 1. Dataset and Variable Selection:
#    - Allows users to select training and response datasets (X and Y).
#    - Supports the selection of variables for both independent (X) and
#      dependent (Y) datasets.
#
# 2. Supervised Learning Algorithms:
#    - Integrates with the `caret` package to provide a wide range of
#      machine learning algorithms.
#    - Supports both classification and regression tasks.
#
# 3. Model Training:
#    - Options for training single or multiple models with different target
#      variables or configurations.
#    - Allows partitioning of datasets into training and testing sets.
#    - Supports customization of training parameters and multiple algorithms.
#
# 4. Model Management:
#    - Save, replace, or delete trained models from the selected dataset.
#    - Manage models directly through the interactive UI.
#
# 5. Visualization and Feedback:
#    - Displays information about the training process, including data
#      dimensions and partitioning details.
#    - Provides warnings for potential issues (e.g., missing data).
#
# 6. Dynamic UI and Integration:
#    - Uses dynamic UI components for flexible inputs and outputs.
#    - Integrates with the `caret` and `caretEnsemble` packages for robust
#      model training and evaluation.
#' @export
sl_model_setup<-list()

#' @export
sl_model_setup$ui<-function(id){
  ns<-NS(id)
  div(
    div(class="inline_pickers",id=ns("model_type_panel"),
        radioButtons(ns('model_type'),"Model type:",choices=c("Classification","Regression"),inline =T)),
    div(
      div(
        style="display: flex;gap: 10px;align-items: flex-start",class="setup_box",
        #div(tags$div("X",class="trailab")),
        div(class="picker-flex picker-before-x",
            uiOutput(ns('data_x')),

        ),
        div(style="display: flex;gap: 10px;",
            div(class="picker-flex",
                caret_model$ui(ns('model'))),
            div(style="display: flex;",id=ns("model_model_name"),
                div(class="picker-flex",
                    uiOutput(ns('model_name'))),
                div(class="save_changes",
                    style="padding-top: 20px",
                    tiphelp_icon(actionButton(ns("save_model"),icon("fas fa-save",style="color: #374061ff")),"Save the model in the current Datalist X", "right")),
                div(style="padding-top: 20px; margin-left: 10px",
                    tiphelp_icon(actionButton(ns("trash_model"),icon("trash")),"Click to remove the model","right"))
            )

        )

      ),
      div(style="margin-left: 20px;margin-top: -2px",align="left",shinyWidgets::dropMenu(actionLink(ns("filter_x"),"+ select columns",style="font-size: 11px;font-style: italic "),uiOutput(ns("filter_var"))))
    ),
    div(
      style="display: flex; gap: 10px; align-items: flex-start",class="setup_box",
      id=ns("model_y_panel"),
      div(
        div(class="picker-flex picker-before-y",
            uiOutput(ns('data_y')),

        ),
        div(style="margin-left: 20px;margin-top: -2px",align="left",actionLink(ns("gotrain_loop"),"+ Train multiple models",style="font-size: 11px;font-style: italic "))
      ),

      tags$label("::",style="padding-top: 30px;"),
      div(class="picker-flex",
          uiOutput(ns("var_y"))

      ),
      div(class="picker-flex",
          uiOutput(ns("partition"))

      ),
      div(class="picker-flex",
          uiOutput(ns("partition_ref_out"))
      )

    ),
    div(id=ns("setup_check_panel"),
        uiOutput(ns("setup_check"))
    ),
    div(style="position: absolute; top: 0px;right: 0px; padding: 20px",
        uiOutput(ns('print_train')),
        uiOutput(ns('print_results'))
    )

  )

}

#' @export
sl_model_setup$server<-function(id,vals=NULL){
  moduleServer(id,function(input,output,session){

    ns<-session$ns


    train_loop_started<-reactiveVal(FALSE)
    train_loop_modal<-NULL
    start_train_loop_setup<-function(){
      if(isTRUE(train_loop_started())){
        return(NULL)
      }

      output$loop_part<-renderUI({
        req(input$data_y)
        y<-vals$saved_data[[input$data_y]]
        factors<-attr(y,"factors")
        part_ref<-NULL
        if(input$partition!="None"){
          part_ref<-paste0("[",input$partition_ref,"]")
        }

        label_partition<-paste0(input$partition,part_ref)
        value_partition<-"training"
        names(value_partition)<-label_partition
        yon<-input$yloop
        req(length(yon)>0)
        div(
          div(
            div(class="half-drop-inline",style="margin-top: 30px",
                pickerInput_fromtop(
                  ns("yloop_partition"),
                  span("Partition:",tiphelp("Use a global partition defined in the Model Setup panel, or specify them individually.")),
                  choices=c(value_partition,"Variable-specific"="Custom"),
                  selected=vals$cur_yloop_partition
                ),
            ),
            div(
              class="picker_table",
              uiOutput(ns("yloop_part_labels")),
              uiOutput(ns("loop_part_pickers"))
            )

          )
        )
      })

      output$yloop_part_labels<-renderUI({
        req(input$yloop_partition=="Custom")
        div(style="margin-top: -22px",
            column(6,class="mp0",tags$label("Partition")),
            column(6,class="mp0",tags$label("Test reference"))
        )
      })
      observeEvent(input$yloop_partition,{
        vals$cur_yloop_partition<-input$yloop_partition
      })

      output$loop_part_pickers<-renderUI({
        req(input$data_y)
        req(input$yloop_partition=="Custom")
        y<-vals$saved_data[[input$data_y]]
        factors<-attr(y,"factors")
        req(input$model_type)
        if(input$model_type== 'Classification'){y<-factors}
        part_cols<-colnames(factors)[grepl("Partition_",colnames(factors))]
        yon<-input$yloop
        req(length(yon)>0)

        res<-lapply(1:ncol(y), function(i){
          var<-colnames(y)[i]
          part_col<-paste0("Partition_",var)
          selected="None"
          if(input$yloop_partition=="Custom"){
            if(part_col%in%colnames(factors)){
              selected=part_col
            }
          }

          if(var%in%yon){
            column(12,class='mp0',
                   column(6,class='mp0',pickerInput_fromtop(ns(paste0("part_loop_",i)),NULL,choices=c("None",colnames(factors)), selected=selected, options=shinyWidgets::pickerOptions(liveSearch =T,windowPadding="top"))),
                   column(6,class='mp0',uiOutput(ns(paste0("part_loop_test_out",i))))
            )} else{
              column(12,class='mp0',emgray("Not training"),class="picker_fake")
            }
        })
        do.call(div,list(res))
      })
      observe({

        req(input$data_y)
        req(input$yloop_partition=="Custom")
        y<-vals$saved_data[[input$data_y]]
        factors<-attr(y,"factors")
        req(input$model_type)
        if(input$model_type== 'Classification'){y<-factors}
        yon<-input$yloop
        req(length(yon)>0)
        try({
          lapply(1:ncol(y), function(i){
            var<-colnames(y)[i]
            col<-input[[paste0("part_loop_",i)]]

            if(length(col)>0)
              if(col%in%colnames(factors)){
                fac<-factors[,col]
                output[[paste0("part_loop_test_out",i)]]<-renderUI({
                  pickerInput_fromtop(ns(paste0("part_loop_test",i)),NULL,choices=levels(droplevels(as.factor(fac))), options=shinyWidgets::pickerOptions(liveSearch =T,windowPadding="top"))})

              } else{
                output[[paste0("part_loop_test_out",i)]]<-renderUI({ NULL})
              }
          })
        }, silent=T)

      })

      output$loop_vars<-renderUI({
        y<-vals$saved_data[[input$data_y]]
        factors<-attr(y,"factors")
        req(input$model_type)
        if(input$model_type== 'Classification'){y<-factors}

        choices<-colnames(y)
        div(class="picker_open",
            shinyWidgets::virtualSelectInput(
              inputId = ns("yloop"),
              label = "Y:",
              optionHeight='24px',
              choices = choices,
              optionsCount = length(choices),
              search = F,
              keepAlwaysOpen = TRUE,
              multiple =T,
              hideClearButton=T,
              alwaysShowSelectedOptionsCount=T,
              optionselectedText="Variables selected",
              optionSelectedText="Variables selected"
            )
        )

      })

      partition_df<-reactive({
        y<-vals$saved_data[[input$data_y]]
        req(input$model_type)
        factors<-attr(y,"factors")
        train_ids<-rownames(factors)
        test_ids<-rownames(factors)
        if(input$model_type== 'Classification'){y<-factors}
        yon<-input$yloop
        req(length(yon)>0)
        res<-lapply(1:ncol(y), function(i){
          if(input$yloop_partition=="None"){
            partition<-"None"
            partition_ref<-"None"

          } else if(input$yloop_partition=="Custom"){
            partition<-input[[paste0("part_loop_",i)]]
            partition_ref<-input[[paste0("part_loop_test",i)]]
            if(!is.null(partition)){
              if(partition!="None"){
                test<-factors[,partition]==partition_ref
                train_ids<-rownames(factors)[!test]
                test_ids<-rownames(factors)[test]
              }
            }


          } else{
            partition<-input$partition
            partition_ref<-input$partition_ref
            if(partition!="None"){
              test<-factors[,partition]==partition_ref
              train_ids<-rownames(factors)[!test]
              test_ids<-rownames(factors)[test]
            }
          }
          list(partition=partition,partition_ref=partition_ref,train_ids=train_ids,test_ids=test_ids)

        })
        names(res)<-colnames(y)
        vals$partition_df<-res[input$yloop]
        vals$y_loop<-y[input$yloop]
        NULL
      })

      output$teste<-renderUI({
        partition_df()
      })
      output$yloop_page2_out<-renderUI({
        div(
          div(
            div(class = "alert_warning",style="",
                div(strong(icon("triangle-exclamation",style="color: Dark yellow3"),"Warning:"),"Training multiple models can be time-consuming"),
                div(style="padding: 10px; background: white; color: black;border: 5px solid #ffffcc",

                    div(
                      tags$div(icon("caret-right"),"Total number of models:",strong(length(input$yloop), style="color: red")),
                      tags$div(icon("caret-right"),strong("New model names:"),
                               div(
                                 style="max-height: 100px; overflow-y: auto; padding-left: 20px; background: #F0F0F0",
                                 uiOutput(ns("model_loop_names"))
                               )

                      ),


                      tags$div(icon("caret-right"),"Any model already saved with this name(s) will be replaced. ", em("We suggest using this tool with a Datalist that does not have any saved RF models."))
                    )

                ))

          ),
          div(align="center",
              div(strong("Click to proceed:")),
              actionButton(ns("train_loop"),em(
                "Train the",strong(length(input$yloop),style=
                                     'color: red'),"models"
              )))

        )
      })

      observeEvent(input$yloop_cancel,{
        removeModal()
      })

      yloop_pages<-reactiveVal(1)
      train_loop_modal<<-function(){
        yloop_pages(1)
        showModal(
          modalDialog(
            title=div("Train multiple models"),
            easyClose=T,
            column(12,class="mp0 picker_loop",style="height: 340px; overflow-y: auto;",

                   div(id=ns("yloop_page1"),
                       column(6,class="mp0",style="",
                              uiOutput(ns('loop_vars'))),
                       column(6,class="mp0",style="max-width: 300px",

                              uiOutput(ns('loop_part')))
                   ),
                   div(id=ns("yloop_page2"),style="display: none",
                       uiOutput(ns("teste")),
                       uiOutput(ns("yloop_page2_out"))
                   )),
            footer=div(actionButton(ns('yloop_cancel'),"Cancel"),
                       hidden(actionButton(ns('yloop_prev'),"<< Previous")),
                       actionButton(ns('yloop_next'),"Next >>"))

          )
        )
      }
      observeEvent(input$yloop_next,{
        req(yloop_pages()<2)
        yloop_pages(yloop_pages()+1)
      })
      observeEvent(input$yloop_prev,{
        req(yloop_pages()==2)
        yloop_pages(yloop_pages()-1)
      })

      observe({
        shinyjs::toggle('yloop_next', condition=length(input$yloop)>0&yloop_pages()==1)
        shinyjs::toggle('yloop_prev', condition=yloop_pages()==2)
        shinyjs::toggle('yloop_cancel', condition=yloop_pages()==1)
        shinyjs::toggle('yloop_page1', condition=yloop_pages()==1)
        shinyjs::toggle('yloop_page2', condition=yloop_pages()==2)
      })


      yloop_partition<-reactive({
        y<-vals$saved_data[[input$data_y]]
        factors<-attr(y,"factors")

      })

      output$model_loop_names<-renderUI({
        lapply(paste0(input$yloop,'~',input$data_x),function(x) tags$li(em(x)))

      })

      observeEvent(input$train_loop,ignoreInit = T,{
        vals$train_loop<-TRUE
      })

      train_loop_started(TRUE)
      NULL
    }
    observeEvent(input$gotrain_loop,{
      start_train_loop_setup()
      req(!is.null(train_loop_modal))
      train_loop_modal()
    },ignoreInit = TRUE)



    observeEvent(input$model_name,ignoreInit = T,{
      vals$update_tab_results<-vals$cur_model_results
    })

    observeEvent(input$data_x,ignoreInit = T,{
      vals$update_tab_results<-vals$cur_model_results
    })




    model_type<-reactiveVal()

    caret_model$server('model',vals)
    get_model<-reactive({
      req(vals$cmodel)
      req(input$model_name)
      # exact: attr() matches partial names, so "rf" would return the "rfGA" models
      attr(data_x(),vals$cmodel,exact=TRUE)[[input$model_name]][[1]]
    })
    datalist_y<-reactive({
      req(input$data_y%in%names(vals$saved_data))
      data<-vals$saved_data[[input$data_y]]
      data
    })
    output$print_train<-renderUI({
      req(vals$cur_caret_tab)
      req(vals$cur_caret_tab=="tab1")
      req(x_train())
      req(y_train())

      div(

        div(style="display: flex; font-size: 11px; margin-top: 20px",
            div(style="margin-left: 10px; margin-top: 15px",
                div(strong('x:')),
                div(strong('y:'))),
            div(style="margin-left: 10px",
                div(strong("Training:")),
                div(emgreen(paste0(dim(x_train()),collapse=" x "))),
                div(emgreen(paste0(dim(y_train()),collapse=" x ")))),
            if(dim(x_test())[1]>0)
              div(style="margin-left: 10px",
                  div(strong("Test:")),
                  div(emgreen(paste0(dim(x_test()),collapse=" x "))),
                  div(emgreen(paste0(dim(y_test()),collapse=" x "))))

        )
      )
    })

    output$validate_train<-renderUI({
      x<-x_train()
      y<-y_train()[,1]
      validate(need(!anyNA(x),"NAs not allowed in X"))
      validate(need(!anyNA(y),"NAs not allowed in Y"))
    })
    get_partition<-reactive({
      data<-y_factors()
      req(input$partition)
      if(input$partition=="None"){
        return(list(train=rownames(data),test=NULL))
      } else{
        req(input$partition%in%colnames(data))
        part<-data[,input$partition]

        validate(need(!anyNA(part),"Na not allowed"))
        req(any(part%in%input$partition_ref))
        test_ids<-which(part%in%input$partition_ref)
        test=rownames(data)[test_ids]
        train=rownames(data)[-test_ids]
        return(list(train=train,test=test))
      }

    })
    # Datalist X to which the current column selection belongs
    filter_owner<-reactiveVal(NULL)
    observeEvent(input$filter,{
      filter_owner(isolate(input$data_x))
    })
    output$filter_var<-renderUI({
      cols<-colnames(data_x())
      # the Datalist X also changes when a model is saved in it: the columns chosen by the
      # user are kept; another Datalist X starts with all its columns
      selected<-cols
      prev<-isolate(input$filter)
      if(length(prev)>0&&identical(isolate(filter_owner()),input$data_x)){
        kept<-intersect(prev,cols)
        if(length(kept)>0) selected<-kept
      }
      div(class="picker_open",
          shinyWidgets::virtualSelectInput(
            inputId = session$ns("filter"),
            label = "Select the columns",
            optionHeight='24px',
            choices = cols,
            selected=selected,
            search = TRUE,
            keepAlwaysOpen = TRUE,
            multiple =T,
            hideClearButton=T,
            alwaysShowSelectedOptionsCount=T,
            searchPlaceholderText="Select all",
            optionselectedText="IDs selected",
            optionSelectedText="IDs selected"
          )
      )


    })
    data_x<-reactive({
      req(input$data_x)
      req(input$data_x%in%names(vals$saved_data))
      data<-vals$saved_data[[input$data_x]]
      data
    })

    observe({
      res<-try({
        data<-data_x()
        filter<-colnames(data)
        if(length(input$filter)>0){
          filter<-input$filter
        }
        req(filter%in%colnames(data))
        data[,filter,drop=F]
      }, silent=T)
      req(!inherits(res,"try-error"))

      vals$cur_datax<-res
    })

    x_train<-reactive({


      data<-data_x()
      filter<-colnames(data)
      if(length(input$filter)>0){
        filter<-input$filter
      }
      data<-data[get_partition()$train,,drop=F]
      # columns chosen for another Datalist: only those that exist here (req() passes a partly TRUE vector)
      filter<-intersect(filter,colnames(data))
      req(length(filter)>0)
      data<-data[,filter,drop=F]
      data
    })
    x_test<-reactive({

      data<-data_x()
      filter<-colnames(data)
      if(length(input$filter)>0){
        filter<-input$filter
      }
      data<-data[get_partition()$test,,drop=F]
      # columns chosen for another Datalist: only those that exist here (req() passes a partly TRUE vector)
      filter<-intersect(filter,colnames(data))
      req(length(filter)>0)
      data<-data[,filter,drop=F]
      data
    })
    y_train<-reactive({
      req(input$var_y)
      data<-get_data_y()
      req(input$var_y%in%colnames(data))
      # classes without observations in the training data are dropped (caret refuses empty classes)
      droplevels(data[get_partition()$train,input$var_y,drop=F])
    })
    y_test<-reactive({
      req(input$var_y)
      data<-get_data_y()
      req(input$var_y%in%colnames(data))
      data[get_partition()$test,input$var_y,drop=F]
    })
    y_factors<-reactive({
      data<-datalist_y()
      attr(data,"factors")
    })
    get_data_y<-reactive({
      req(input$model_type)
      if(input$model_type=="Classification"){
        y_factors()
      } else{
        datalist_y()
      }
    })
    available_models<-reactive({

      req(input$data_x!="")

      req(vals$cmodel)
      attr(vals$saved_data[[input$data_x]],vals$cmodel,exact=TRUE)
    })





    observeEvent(input$model_name,{
      vals$cur_model_name<-input$model_name
    })
    observeEvent(input$filter,{
      vals$cur_filter_model<-input$filter
    })
    # save / delete windows shared by the modules (model_store, funs_models.R); the type is
    # the caret method of the model (vals$cmodel)
    store<-model_store$server("model_store",vals,type=function() vals$cmodel,datalist=function() input$data_x,
                              entry=function(name){
                                # the unsaved entry keeps the results computed for it (e.g. permutation importance)
                                m<-if(identical(vals$cmodel,"rfGA")) get_model() else vals$cur_caret_model
                                req(!is.null(m))
                                attr(m,"model_name")<-name
                                e<-imesc_model_get(vals$saved_data[[input$data_x]],vals$cmodel,"new model")
                                if(!is.list(e)||is.null(e$m)) e<-list()
                                e$m<-m
                                e
                              },
                              default_name=function() paste(vals$cmodel,'-',paste0(vals$trainSL_args$var_y,'~',vals$trainSL_args$data_x)),
                              on_saved=function(name){ vals$cur_model_name<-name; vals$newmodel<-NULL },
                              on_deleted=function(del){ vals$update_tab_caret<-"tab1" })
    observeEvent(input$trash_model,ignoreInit = T,{
      req(vals$cmodel)
      store$open_delete(input$model_name)
    })



    observeEvent(input$save_model,ignoreInit = T,{
      req(vals$cmodel)
      store$open_save()
    })
    observeEvent(input$data_x,{
      req(input$data_x%in%names(vals$saved_data))
      vals$cur_data_sl<-input$data_x
    })

    observeEvent(input$model_type,{
      vals$cur_model_type<-input$model_type
    })
    observeEvent(input$var_y,ignoreInit = T,{
      vals$cur_response<-input$var_y
    })
    observeEvent(input$partition,ignoreInit = T,{
      vals$cur_test_partition<-input$partition
    })
    observeEvent(input$partition_ref,ignoreInit = T,{
      vals$cur_testdata<-input$partition_ref
    })
    observe({
      shinyjs::toggle("save_model",condition=input$model_name=="new model")
    })
    observe({
      condition<-length(names(available_models())>0)
      shinyjs::toggle("model_model_name", condition=condition)
    })
    observe({
      choices<-names(available_models())
      if(is.null(choices)){
        vals$update_tab_caret<-"tab1"
      }
    })
    observe({
      shinyjs::toggle("partition_ref",condition=input$partition!="None")
    })
    observeEvent(model_type(),ignoreInit = T,{
      updateRadioButtons(session,'model_type',choices=model_type(),inline =T, selected=vals$cur_model_type)
    })



    observeEvent(get_model(),{
      m<-get_model()
      # only caret models go to the result modules: an rfGA model (gafs) has its own panel and
      # breaks their observers (e.g. Partial Dependence), which ends the session
      req(inherits(m,"train"))
      # a model saved before its Datalist was renamed (older savepoints): the Datalist that keeps
      # the model is its X Datalist
      if(!is.null(m)&&!isTRUE(attr(m,"Datalist")%in%names(vals$saved_data))&&isTRUE(input$data_x%in%names(vals$saved_data))){
        attr(m,"Datalist")<-input$data_x
      }
      vals$cur_caret_model<-m
    })



    output$model_name<-renderUI({

      choices<-names(available_models())

      selected<-get_selected_from_choices(vals$cur_model_name,choices)
      pickerInput_fromtop_live(ns("model_name"),span("Custom Name",tipright("Select the name of the saved model corresponding to the chosen dataset and method, if available. Only models from the selected Training Datalist and Method will be displayed.")),choices =choices,selected=selected)
    })




    observeEvent(x_train(),{
      vals$cur_xtrain<-x_train()

    })
    observeEvent(y_train(),{
      vals$cur_var_y<-y_train()
    })

    observeEvent(vals$cur_caret_tab,{
      shinyjs::toggle("model_type_panel",condition=vals$cur_caret_tab=="tab1")
      shinyjs::toggle("model_y_panel",condition=vals$cur_caret_tab=="tab1")
      shinyjs::toggle("setup_check_panel",condition=vals$cur_caret_tab=="tab1")
    })

    # Incompatible X/Y (IDs), response inside X and NAs are reported as soon as
    # they are selected; training is blocked with the same messages.
    setup_issues<-reactive({
      req(input$var_y)
      x<-data_x()
      filter<-colnames(x)
      if(length(input$filter)>0){
        filter<-intersect(input$filter,colnames(x))
      }
      x<-x[,filter,drop=FALSE]
      part<-get_partition()
      y<-get_data_y()
      req(input$var_y%in%colnames(y))
      sl_setup_issues(
        x_data=x,
        train_ids=part$train,
        test_ids=part$test,
        y=y[part$train,input$var_y],
        var_y=input$var_y,
        x_name=input$data_x,
        y_name=input$data_y
      )
    })
    observe({
      vals$sl_setup_issues<-tryCatch(setup_issues(),error=function(e) character(0))
    })
    output$setup_check<-renderUI({
      sl_setup_issues_ui(vals$sl_setup_issues)
    })
    observeEvent(data_x(),{
      choices<-colnames(data_x())
      #selected<-get_all_selected_from_choices(vals$cur_filter_model,choices)
      selected=choices

      shinyWidgets::updateVirtualSelect(
        "filter",
        choices=choices,
        selected=selected
      )
    })



    observeEvent(vals$cmodel,{
      req(vals$cmodel)
      type=sort(caret::getModelInfo(vals$cmodel,regex = F)[[1]]$type)
      model_type(type)
    })





    output$data_y<-renderUI({
      pickerInput_fromtop_live(ns("data_y"),span("Datalist",tipright("Select the Datalist containing the response variable (Y)")),choices =names(vals$saved_data),selected=vals$cur_data_sl_y)
    })



    observe({


      shinyjs::toggle(selector=".choices_tip_show",
                      condition=isTRUE(input$show_nmodels))
    })





    get_dfmodels<-function(){
      req(length(vals$saved_data)>0)
      dfmodels<-sapply(names(vals$saved_data),function(data_x){
        dx<-vals$saved_data[[data_x]]
        as.character(lapply(c(models,"rfGA"),function(attr) {
          n<-length(names(attr(dx,attr,exact=TRUE)))
          if(n>0)
            paste0(attr," (",n," trained models)")
        }))

      })
      dfmodels<-data.frame(dfmodels)
      colnames(dfmodels)<-names(vals$saved_data)
      col=9
      tips<-lapply(1:ncol(dfmodels),function(col) {
        i<-colnames(dfmodels)[col]
        x<-dfmodels[,i]
        n<-x[x!="NULL"]

        div(
          class="choices_tip",
          div(i),
          div(class="choices_tip_show",
              if(length(n)>0)
                div(lapply(n,div),class="picker_tip") else{div("0 trained models",class="picker_tip tip_show")}
          )

        )
      })
      names(tips)<-names(vals$saved_data)
      tips
    }

    output$data_x<-renderUI({


      dflist<-get_dfmodels()
      tips<-lapply(dflist, function(x) HTML(paste0(x)))

      choices<-names(vals$saved_data)
      div(

        div(class="data_x",
            uiOutput(ns("data_x_active")),
            pickerInput_fromtop_live(ns("data_x"),
                                     span("~ Training Datalist",tiphelp("Choose the Datalist containing your independent variables (X).")),
                                     selected=vals$cur_data_sl,
                                     choices=choices,
                                     choicesOpt  =list(
                                       content=tips
                                     ),
                                     options=shinyWidgets::pickerOptions(
                                       header=uiOutput(ns("sho_saved_models"))
                                     )



            )
        )
      )
    })

    output$sho_saved_models<-renderUI({
      checkboxInput(ns("show_nmodels"),actionLink(ns('show_nmodels_label'),span("Show trained models",tipright("Displays the number of saved models in each Datalist"))),value=F)
    })

    observeEvent(input$show_nmodels_label,{
      value=ifelse(isFALSE(input$show_nmodels),T,F)
      updateCheckboxInput(session,'show_nmodels',value=value)
    })

    observeEvent(input$show_nmodels,{
      vals$show_nmodels<-input$show_nmodels
    })

    observe({
      if(is.null(vals$cur_show_nmodels)){
        vals$cur_show_nmodels<-F
      }
    })




    output$var_y<-renderUI({
      data<-get_data_y()
      choices<-colnames(data)

      selected<-get_selected_from_choices(vals$cur_response,choices)

      pickerInput_fromtop_live(ns("var_y"),
                               span("Variable",tipright("Choose the response Variable (Y)")),
                               choices = choices,selected=selected)
    })

    output$partition<-renderUI({
      data<-y_factors()
      vals$cur_data_sl_y<-input$data_y
      choices<-c("None",colnames(data))
      selected<-get_selected_from_choices(vals$cur_test_partition,choices)


      pickerInput_fromtop_live(ns("partition"),span("Partition",tipright("Select a factor to use as a reference for partitioning the data into training and testing sets")), choices=choices,selected=selected)
    })

    output$partition_ref_out<-renderUI({
      req(input$partition!="None")
      data<-y_factors()
      # after a change of Datalist the partition input can still hold a factor of the previous one
      req(input$partition%in%colnames(data))
      choices<-levels(droplevels(as.factor(data[,input$partition])))
      selected<-get_selected_from_choices(vals$cur_testdata,choices)
      pickerInput_fromtop_live(ns("partition_ref"),span("Test reference:",tipright("Choose the level of the selected factor to serve as a reference for the test data. Data corresponding to this level will be excluded from the training set and can be used later for model evaluation or prediction generation")), choices=choices, selected=selected)
    })


    result<-reactive({
      req(input$var_y)
      list(
        x_train=x_train(),
        y_train=y_train(),
        x_test=x_test(),
        y_test=y_test(),
        data_x=input$data_x,
        data_y=input$data_y,
        var_y=input$var_y,
        partition=input$partition,
        partition_ref=input$partition_ref
      )
    })

    observeEvent(result(),{
      vals$trainSL_args<-result()
    })


    return(NULL)

  })
}

#' @export
caret_model<-list()
#' @export
caret_model$ui<-function(id){
  module_progress("Loading module: Supervised Algorithms")
  ns<-NS(id)

  div(

    uiOutput(ns("model"))
  )

}
#' @export
caret_model$server<-function(id,vals){
  moduleServer(id,function(input,output,session){

    ns<-session$ns
    output$model<-renderUI({

      div(
        pickerInput_fromtop(ns("model"),span("Model",tipright("Select the machine learning algorithm for model training. If there are saved models corresponding to the selected Training Datalist, they will be displayed in the Custom Name dropdown")),
                            options=shinyWidgets::pickerOptions(liveSearch =T,windowPadding="top"),
                            choices =grupos_modelos(),
                            selected=vals$cmodel,
                            choicesOpt =list(content =get_model_subtext())

        )
      )
    })

    grupos_modelos <- function() {
      grupos <- list()
      model_list<-c(models,"rfGA")
      # Agrupamento dos modelos
      grupos <- list(
        "Tree-based" = c("rf","gbm", "cforest", "rpart", "evtree"),
        "Miscellaneous Methods" = c("nb", "knn","xyf", "glm", "lda", "gam"),
        "Kernel" = c("gaussprRadial", "svmLinear", "svmRadial", "svmRadialCost"),

        "Neural network" = c("dnn", "avNNet", "nnet", "pcaNNet", "monmlp", "mlpML"),
        "Feature selection"=c("rfGA")
      )

      # Mapeamento dos modelos para os grupos
      grupos_modelos <- list()
      for (grupo in names(grupos)) {
        modelos_grupo <- grupos[[grupo]]
        modelos_no_grupo <- model_list[model_list %in% modelos_grupo]
        grupos_modelos[[grupo]] <- modelos_no_grupo
      }

      return(grupos_modelos)
    }

    get_model_subtext<-reactive({


      models_names<-c(names(models),'rfGA - Feature Selection using randomForest Genetic Algorithm')

      names(models_names)<-c(models,'rfGA')
      models_names<-models_names[ as.character(unlist(grupos_modelos()))]
      names(models_names)<-NULL
      mn<-strsplit(models_names," - ")


      req(vals$trainSL_args$data_x)


      data_x<-vals$trainSL_args$data_x

      lapply(mn,function(x){
        attr<-x[1]
        n=length(attr(vals$saved_data[[data_x]],attr,exact=TRUE))
        saved_models<-NULL
        if(n>0){
          saved_models<-HTML(paste0(span(span(class="model_ico",icon("hand-point-left")),n, " trained models",class="model_subtext")))}
        HTML(paste(span(x[1],span(class="model_tag",x[2]),saved_models )))

      })
    })

    observe({
      vals$cmodel<-input$model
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
    return(NULL)


  })
}


module_save_changes<-list()
module_save_changes$ui<-function(id,vals=NULL){
  ns<-NS(id)
  showModal(
    modalDialog(
      title="Save Changes",

      footer=div(actionButton(ns("data_confirm"),strong("confirm")),
                 modalButton("Cancel")),
      div(style="padding: 20px",

          div(class="half-drop",
              style="display: flex",
              div(style="width: 20%",
                  radioButtons(ns("create_replace"),NULL,c("Create","Replace"))
              ),
              div(style="padding-top: 10px",
                  textInput(ns("newdatalit"),NULL,if(is.null(attr(vals$newdatalist,"bag"))) "" else tail(make.unique(c(names(vals$saved_data),attr(vals$newdatalist,"bag"))),1)),
                  # Replace proposes the Datalist the result comes from (not the first Datalist)
                  hidden(selectInput(ns("overdatalist"),NULL,names(vals$saved_data),
                                     selected=get_selected_from_choices(attr(vals$newdatalist,"datalist_root"),names(vals$saved_data))))
              )
          ),
          div(style="padding-left: 30px",
              uiOutput(ns('newdata')),

          ),
          div(style="padding-left: 30px",
              uiOutput(ns('message')),

          )
      )
    )
  )
}
module_save_changes$server<-function(id,vals,update_tab1=NULL,tab1=NULL,update_tab2=NULL,tab2=NULL,message=NULL){
  moduleServer(id,function(input,output,session){
    ns<-session$ns

    output$message<-renderUI({
      message
    })

    newdata<-reactive({
      req(vals$newdatalist)
      data<-vals$newdatalist
      attr(data,"datalist")<-datalist()
      # hints for the save window of the tool that created the result (suggested name, action,
      # source Datalist): saved with the Datalist, they would be read again by the next tool and
      # give e.g. the name 'fza_featuresderived_features' or 'Datalist name: fza'
      attr(data,"bag")<-NULL
      attr(data,"action")<-NULL
      attr(data,"new_datalist")<-NULL
      data
    })

    name0<-reactive({
      req(vals$newdatalist)
      bag<-attr(vals$newdatalist,"bag")
      newnames<-make.unique(c(names(vals$saved_data),bag))
      newnames[length(newnames)]


    })



    observeEvent(input$create_replace,{
      shinyjs::toggle("newdatalit",condition=input$create_replace=="Create")
      shinyjs::toggle("overdatalist",condition=input$create_replace=="Replace")
    })
    datalist<-reactive({
      req(input$create_replace)
      if(input$create_replace=="Create"){
        req(input$newdatalit)
        input$newdatalit
      } else {
        req(input$overdatalist)
        req(input$overdatalist%in%names(vals$saved_data))
        input$overdatalist
      }
    })


    output$newdata<-renderUI({
      req(newdata())
      basic_summary2(newdata())
    })


    observeEvent(input$data_confirm,ignoreInit = T,{

      if(input$create_replace=="Create"&&datalist()%in%names(vals$saved_data)){
        showNotification(paste0("A Datalist named '",datalist(),"' already exists. Type another name or choose Replace."),type="error",duration=6)
        return()
      }
      vals$saved_data[[datalist()]]<-newdata()
      if(!is.null(update_tab1)){
        vals[[update_tab1]]<-tab1
      }
      if(!is.null(update_tab2)){
        vals[[update_tab2]]<-tab2
      }
      removeModal()
    })
  })


}



reshape_args<-function(x,y,sl_formals,sl_ctl_formals,model){
  req(model)
  args<-c(sl_formals[[model]],sl_ctl_formals[[model]])
  args<-args[unique(names(args))]
  # caret's mlpML fit drops 'size' (the layer sizes come from the tuning parameters)
  if(model=="mlpML"){
    args$size<-NULL
  }
  args$x<-x
  args$y<-y
  argslist<-lapply(args,function(x) try(eval(x,envir=args),silent = T))
  argslist[c("x","y")]<-NULL
  classes<-sapply(argslist,class)
  argslist<-argslist[classes%in%c("numeric","integer","character","factor","logical","NULL")]
  len<-sapply(argslist,length)
  classes<-sapply(argslist,class)
  classes[classes=="integer"]<-"numeric"
  list(
    classes=classes,
    argslist=argslist,
    len=len
  )
}


sl_model_params<-list()
sl_model_params$ui <- function(id, vals) {
  print("loading model parameters")
  x <- vals$cur_xtrain
  y <- vals$cur_var_y[, 1]
  model <- vals$cmodel

  req(model)
  req(x)
  req(y)

  ns <- shiny::NS(id)

  re <- reshape_args(x, y, sl_formals, sl_ctl_formals, model)

  classes <- re$classes
  argslist <- re$argslist
  len <- re$len

  req(len)
  req(classes)

  # nnet-based models (nnet, pcaNNet, avNNet): a regression needs a linear output unit; with the
  # default logistic output (linout=FALSE) the predictions are bounded to 0-1
  if ("linout" %in% names(argslist) && is.numeric(y)) {
    argslist$linout <- TRUE
  }

  saved_args <- shiny::isolate(vals$box_caret3_args)

  # reuse the saved values only for the same model: parameters with the same name in another model
  # (e.g. rpart maxdepth=30 in evtree) can make the fit infeasible
  if (
    !is.null(saved_args) &&
    length(saved_args) > 0 &&
    identical(attr(saved_args, "model"), model) &&
    all(names(saved_args) %in% names(argslist))
  ) {
    for (i in names(saved_args)) {
      argslist[[i]] <- saved_args[[i]]
    }
  }
  # linout follows the type of Y (a saved regression value TRUE broke classification)
  if ("linout" %in% names(argslist)) {
    argslist$linout <- is.numeric(y)
  }

  tagList(
    # tells the server which model these inputs belong to (removed inputs keep their last value in input)
    tags$script(HTML(sprintf("Shiny.setInputValue('%s','%s');", ns("ui_model"), model))),
    lapply(seq_along(argslist), function(i) {

      input_id <- names(argslist)[i]
      input_class <- classes[[i]]
      input_len <- len[[i]]
      input_value <- argslist[[i]]

      tip_txt <- sl_tips[[model]][input_id, 1]

      lab <- span(
        input_id,
        tipright(HTML(paste0(tip_txt)))
      )

      if (input_len == 0) {

        if (input_class == "NULL") {
          input_value <- NA
        }

        return(
          numericInput(
            ns(input_id),
            lab,
            value = input_value
          )
        )
      }

      if (input_len == 1) {

        if (input_class == "logical") {
          return(
            checkboxInput(
              ns(input_id),
              lab,
              value = as.logical(input_value)
            )
          )
        }

        if (input_class == "numeric") {
          return(
            numericInput(
              ns(input_id),
              lab,
              value = as.numeric(input_value)
            )
          )
        }
      }

      if (input_len > 1) {

        if (input_class == "character") {
          return(
            selectInput(
              ns(input_id),
              lab,
              choices = input_value,
              selected = input_value[[1]]
            )
          )
        }

        if (input_class == "numeric") {
          return(
            textInput(
              ns(input_id),
              lab,
              value = paste(input_value, collapse = ", ")
            )
          )
        }
      }

      NULL
    })
  )
}
sl_model_params$server<-function(id,vals){
  moduleServer(id,function(input,output,session){


    # the inputs of a model are only read after its UI is on the page: an input removed with the previous
    # model keeps its last value, and parameters with the same name (maxdepth, ntree...) leaked across models
    model_ui_ready<-reactive({
      isTRUE(identical(input$ui_model,vals$cmodel))
    })
    model_arg_names<-function(model){
      names(c(sl_formals[[model]],sl_ctl_formals[[model]]))
    }
    observeEvent(vals$cur_model_params,{
      req(model_ui_ready())
      saved<-vals$cur_model_params
      req(identical(attr(saved,"model"),vals$cmodel))
      for(i in names(saved)){
        updateTextInput(session,i,value= saved[[i]])
      }

    })
    observe({
      req(model_ui_ready())
      model<-vals$cmodel
      cur<-isolate(vals$cur_model_params)
      if(!identical(attr(cur,"model"),model)){
        cur<-structure(list(),model=model)
      }
      for(i in intersect(names(input),model_arg_names(model))){
        cur[[i]]<-input[[i]]
      }
      vals$cur_model_params<-cur

    })

    args0<-reactive({
      req(vals$trainSL_args)
      vals$trainSL_args
    })
    x<-reactive({args0()$x_train})
    y<-reactive({args0()$y_train[,1]})
    result0<-function(){
      req(vals$cmodel)
      req(model_ui_ready())
      model<-vals$cmodel
      x<-x()
      y<-y()


      args<-names(c(sl_formals[[model]],sl_ctl_formals[[model]]))
      re<-reshape_args(x,y,sl_formals,sl_ctl_formals,model)
      classes=re$classes
      argslist=re$argslist
      len=re$len
      relist<-list()
      input_names<-args
      x<-input_names[[1]]
      for(x in input_names ){
        if(length(input[[x]])>0){
          res<-input[[x]]
          if(is.na(res)){res<-NULL}
          relist[[x]]<-res}
      }

      relist
    }


    result<-reactive({
      req(result0())
      relist2<- relist<-result0()
      new<-lapply(seq_along(relist2),function(i){
        if(is.character( relist2[[i]])){
          if(grepl(', ', relist2[[i]])){
            as.numeric(strsplit(  relist2[[i]],", ")[[1]])
          } else{
            relist2[[i]]
          }
        }  else{
          relist2[[i]]
        }
      })
      names(new)<-names(relist2)
      new
    })


    observeEvent(input$linout,ignoreInit = T,{
      choices<-c('linout', 'entropy', 'softmax','censored' )
      if(isTRUE(input$linout)){

        lapply(choices[!choices%in%"linout"],function(x){
          updateCheckboxInput(session,x,value=F)
        })

      }
    })
    observeEvent(input$entropy,ignoreInit = T,{

      choices<-c('linout', 'entropy', 'softmax','censored' )
      if(isTRUE(input$entropy)){
        lapply(choices[!choices%in%"entropy"],function(x){
          updateCheckboxInput(session,x,value=F)
        })

      }
    })
    observeEvent(input$softmax,ignoreInit = T,{

      choices<-c('linout', 'entropy', 'softmax','censored' )
      if(isTRUE(input$softmax)){
        lapply(choices[!choices%in%"softmax"],function(x){
          updateCheckboxInput(session,x,value=F)
        })

      }
    })
    observeEvent(input$censored,ignoreInit = T,{
      choices<-c('linout', 'entropy', 'softmax','censored' )
      if(isTRUE(input$censored)){
        lapply(choices[!choices%in%"censored"],function(x){
          updateCheckboxInput(session,x,value=F)
        })

      }
    })




    observeEvent(result(),{
      res<-result()
      attr(res,"model")<-vals$cmodel
      vals$box_caret3_args<-res


    })
    return(NULL)

  })
}


model="mlpML"
msp_dnn<-list()
msp_dnn$ui<-function(id,vals){
  ns<-NS(id)
  div(
    column(4,style='overflow: auto; max-height: 400px',
           box_caret(
             ns("box_a"),
             title="Plot Options",
             color="#c3cc74ff",
             div(
               numericInput(ns("neu_radius"), "Neuron size", value =0.05,step=0.01),
               colourpicker::colourInput(ns('neuron_fill'),"Neuron fill",value="Grey"),
               pickerInput_fromtop_live(inputId = ns("weight_palette"),
                                        label ="Weight Palette",
                                        choices =  vals$colors_img$val,
                                        options=shinyWidgets::pickerOptions(windowPadding="top"),
                                        choicesOpt = list(
                                          content =  vals$colors_img$img)),
               div(style="display: flex",
                   numericInput(ns("xlim1"), "Xlims", value =-0.5,step=0.1),
                   numericInput(ns("xlim2"), "to", value =1.5,step=0.1)
               ),
               numericInput(ns("text_size"), "Text size", value =4,step=0.1),
               numericInput(ns("linewidth"), "Line width", value =1,step=0.1),
               numericInput(ns("size.layers.text"), "Layers title size",5, step=0.1),
               numericInput(ns("width"), "Plot width",500),
               numericInput(ns("height"), "Plot height",300)

             )
           )

    ),
    column(6,
           box_caret(ns("box_b"),
                     title="Network Plot",
                     button_title = actionLink(ns("download_plot"),
                                               "Download",icon("download")),
                     div(
                       div(id=ns('run_btn'),class="save_changes",

                           style="",actionButton(ns('run'),"RUN >>",style="height: 20px;font-size: 11px;padding: 2px")),
                       uiOutput(ns('msp_dnn')))

           ))
  )

}
msp_dnn$server<-function(id,model,vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe
    box_caret_server("box_a")
    box_caret_server("box_b")

    data_x<-attr(model,"Datalist")


    args<-reactive({
      list(
        modelo=model$finalModel,
        neuron_fill=input$neuron_fill,
        neuron_border="Grey",
        neu_radius=input$neu_radius,
        weight_palette=vals$newcolhabs[[input$weight_palette]],
        xlim=c(input$xlim1,input$xlim2),
        text_size=input$text_size,
        linewidth=input$linewidth,
        size.layers.text=input$size.layers.text
      )
    })

    observeEvent(args(),{
      shinyjs::addClass("run_btn","save_changes")
    })

    dnn_plot<-eventReactive(input$run,ignoreInit = T,{

      shinyjs::removeClass("run_btn","save_changes")

      args<-args()


      do.call(plot_ggnet,args)
    })

    observeEvent(ignoreInit = T,input$download_plot,{
      req(dnn_plot())
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(dnn_plot())
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Network plot",datalist_name=datalist_name,name_c="dnn_plot")
    })



    output$msp_dnn<-renderUI({
      renderPlot(dnn_plot(),height = input$height,width=input$width)
    })

  })}
msp_dnn$server_avNNet<-function(id,model,vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe
    box_caret_server("box_a")
    box_caret_server("box_b")

    req(model)




    data_x<-attr(model,"Datalist")

    m<-model$finalModel
    attr(m,"supervisor")<-attr(model,"supervisor")
    args<-reactive({
      m<-m
      dfs<-dfs_avNNet(m=m)
      dfneu<-dfs$dfneu
      df_segments<-dfs$df_segments

      list(
        m=m,
        df_segments=df_segments,
        dfneu=dfneu,
        neuron_fill=input$neuron_fill,
        neuron_border="Grey",
        neu_radius=input$neu_radius,
        weight_palette=vals$newcolhabs[[input$weight_palette]],
        xlim=c(input$xlim1,input$xlim2),
        text_size=input$text_size,
        linewidth=input$linewidth,
        size.layers.text=input$size.layers.text
      )
    })

    observeEvent(args(),{
      shinyjs::addClass("run_btn","save_changes")
    })

    avNNet_plot<-reactiveVal()
    observeEvent(input$run,ignoreInit = T,{

      shinyjs::removeClass("run_btn","save_changes")
      args<-args()

      p<-do.call(ggplot_avNNet,args)
      avNNet_plot(p)
      p
    })

    observeEvent(ignoreInit = T,input$download_plot,{
      req(avNNet_plot())
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(avNNet_plot())
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Network plot",datalist_name=datalist_name,name_c="avNNet_plot")
    })



    output$msp_dnn<-renderUI({
      renderPlot(avNNet_plot(),height = input$height,width=input$width)
    })

  })}
msp_dnn$server_nnet<-function(id,model,vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe
    box_caret_server("box_a")
    box_caret_server("box_b")
    req(model)
    data_x<-attr(model,"Datalist")

    args<-reactive({


      if(inherits(model$finalModel,"pcaNNet")){
        mod1<-model$finalModel$model
        var_names=paste0("PC",1:model$finalModel$pc$numComp)
      } else{
        mod1<-model$finalModel
        var_names=model$finalModel$xNames
      }

      if(model$method=="mlpML"){
        dfs<-dfs_mlpML(model)

      } else if(model$method=="monmlp"){

        dfs<-dfs_monMLP(m=model$finalModel)

      } else{
        dfs<-dfs_avNNet(mod1=mod1,var_names=var_names)
      }


      dfneu<-dfs$dfneu
      df_segments<-dfs$df_segments



      if(model$modelType=="Regression"){
        if(!is.null(mod1$residuals)){
          colnames(mod1$residuals)<-attr(model,"supervisor")} else{
            mod1$residuals<-matrix(NA,nrow=1,dimnames = list(1,attr(model,"supervisor")))
          }
      }


      args<-list(
        mod1=mod1,
        df_segments=df_segments,
        dfneu=dfneu,
        neuron_fill=input$neuron_fill,
        neuron_border="Grey",
        neu_radius=input$neu_radius,
        weight_palette=vals$newcolhabs[[input$weight_palette]],
        xlim=c(input$xlim1,input$xlim2),
        text_size=input$text_size,
        linewidth=input$linewidth,
        size.layers.text=input$size.layers.text,
        legname="Weight"
      )

      args
    })

    observeEvent(args(),{
      shinyjs::addClass("run_btn","save_changes")
    })

    avNNet_plot<-reactiveVal()
    observeEvent(input$run,ignoreInit = T,{

      shinyjs::removeClass("run_btn","save_changes")
      args<-args()

      p<-do.call(ggplot_avNNet,args)
      avNNet_plot(p)
      p
    })

    observeEvent(ignoreInit = T,input$download_plot,{
      req(avNNet_plot())
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(avNNet_plot())
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Network plot",datalist_name=datalist_name,name_c="avNNet_plot")
    })



    output$msp_dnn<-renderUI({
      renderPlot(avNNet_plot(),height = input$height,width=input$width)
    })

  })}
msp_monmlp<-list()
msp_monmlp$ui<-function(id,vals){
  model<-vals$cur_caret_model
  choices<-colnames(getdata_model(model))
  ns<-NS(id)
  div(
    column(4,style='overflow: auto; max-height: 400px',
           box_caret(
             ns("box_a"),
             title="Plot Options",
             color="#c3cc74ff",
             div(
               pickerInput_fromtop(ns("column"), "Variable",choices=choices,multiple = T,selected=choices[1:4], options=shinyWidgets::pickerOptions(windowPadding="top",liveSearch=T)),
               pickerInput_fromtop_live(inputId = ns("palette"),
                                        label ="Palette",
                                        choices =  vals$colors_img$val,
                                        choicesOpt = list(
                                          content =  vals$colors_img$img),
                                        options=shinyWidgets::pickerOptions(windowPadding="top")),
               div(style="display: flex",
                   numericInput(ns("ncol"), "ncol", value =2,step=0.1),
                   numericInput(ns("nrow"), "nrow", value =NA,step=0.1)
               ),
               numericInput(ns("base_size"), "Base size", value =11,step=0.1),
               numericInput(ns("seg_length"), "Seg length",0.05),
               numericInput(ns("line_width"), "Line width",0.5),


               numericInput(ns("width"), "Plot width",500),
               numericInput(ns("height"), "Plot height",500)

             )
           )

    ),
    column(6,
           box_caret(ns("box_b"),
                     title="GAM style plot",
                     button_title = actionLink(ns("download_plot"),
                                               "Download",icon("download")),
                     div(
                       div(id=ns('run_btn'),class="save_changes",

                           style="",actionButton(ns('run'),"RUN >>",style="height: 20px;font-size: 11px;padding: 2px")),
                       uiOutput(ns('msp_monmlp')))

           ))
  )

}
msp_monmlp$server<-function(id,model,vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe
    box_caret_server("box_a")
    box_caret_server("box_b")

    model<-vals$cur_caret_model
    geteffec<-function(x,y,w,columns,seg.len){
      allresults<-lapply(columns,function(column){

        res<-gam.style(x, weights = w, column =column,plot=F,return.results=T,seg.len=seg.len)
        effects<-res$effects
        colnames(effects)<-colnames(y)
        partials<-res$partials

        x.var <- x[, column]
        if (is.null(colnames(x)))
          colnames(x) <- paste("x", seq(ncol(x)), sep = "")
        xlab <- colnames(x)[column]

        resplots<-lapply (seq(ncol(effects)),function(predictand){
          ylab <- paste("Effects: predictand", predictand)
          theta <- atan(partials[, predictand])
          ymin <- min(effects[, predictand])
          ymax <- max(effects[, predictand])
          xmin <- min(x.var)
          xmax <- max(x.var)
          aspect <- (ymax - ymin)/(xmax - xmin)
          xdev <- seg.len * (xmax - xmin) * cos(theta)
          ydev <- seg.len * (xmax - xmin) * sin(theta)
          scale <- sqrt(xdev^2 + (ydev/aspect)^2)
          xdev <- xdev * (seg.len * (xmax - xmin))/scale
          ydev <- ydev * (seg.len * (xmax - xmin))/scale

          do.call(rbind,lapply (seq_along(x.var),function(case){
            xi <- x.var[case]
            yi <- effects[case, predictand]
            xd <- xdev[case]
            yd <- ydev[case]
            data.frame(x0=xi, y0=yi, x1=xi + xd, y1=yi + yd, col=column,case=case,effects=predictand)
          }))

        })


        result<-data.frame(do.call(rbind,resplots))
        result$var<-column
        result

      })

      result<-do.call(rbind,allresults)
      result
    }

    monImp<-function(object,seg.len=0.05,column=NULL) {
      x <- attr(object$model,"x")
      y <- attr(object$model,"y")
      w <- object$model
      if(is.null(column)){
        column<-colnames(x)
      }

      result<-geteffec(x,y,w,column,seg.len)
      x<-result[1,]
      i=1
      yr<-lapply(1:nrow(result),function(i) {

        data.frame(
          xmean=mean(c(result$x0[i],result$x1[i])),
          yrange=abs(diff(c(result$y1[i],result$y0[i]))),
          var=result$var[i],
          effects=result$effects[i]
        )

      })

      yr2<-do.call(rbind,yr)
      list(yr2,result)
    }

    observeEvent(ignoreInit = T,input$download_plot,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(plot_effect())
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Gam Style plot",datalist_name=datalist_name,name_c="gam.style")
    })

    observeEvent(list(input$column,
                      input$palette,
                      input$ncol,
                      input$nrow,
                      input$base_size,
                      input$seg_length,
                      input$line_width),{
                        shinyjs::addClass("run_btn","save_changes")
                      })

    plot_effect<-eventReactive(input$run,ignoreInit = T,{
      shinyjs::removeClass("run_btn","save_changes")
      if(model$modelType=="Regression"){
        v=100
      } else{
        v=length(model$levels)
      }
      col_values=vals$newcolhabs[[input$palette]](v)
      res<-monImp(model$finalModel,input$seg_length,column=input$column)
      result<-res[[2]]
      nrow=input$nrow
      if(is.na(nrow)){
        nrow<-NULL
      }


      p<-ggplot(result)
      p<-p+geom_segment(aes(x=x0, y=y0, xend=x1, yend=y1,color=as.factor(effects)),data=result,linewidth=input$line_width)+scale_color_manual(name=attr(model,"supervisor"),values=col_values)
      p<-p+facet_wrap(vars(var),scales="free",nrow=nrow,ncol=input$ncol)
      p<-p+ylab("Effects.predictand")+xlab("")+theme_bw(base_size = input$base_size)
      p
    })

    observeEvent(input$gamstyle_help,{
      showModal(
        modalDialog(
          easyClose = T,
          div(
            h4('GAM-style effects plots (MLP and MONMLP)'),
            p("The plot shows how each input variable changes the output of the network, one panel per variable."),
            tags$ul(
              tags$li("Each short segment is one observation. Horizontal position: the value of the input."),
              tags$li("Vertical position: its effect, i.e. the change in the output when this input goes from its mean to the observed value, with the other inputs kept fixed."),
              tags$li("Slope of the segment: the partial derivative of the output with respect to the input at that point.")
            ),
            p(strong("How to read it")),
            tags$ul(
              tags$li("A large vertical range of effects: an influential variable."),
              tags$li("Segments along a single line or curve: the effect does not depend on the other inputs (linear or nonlinear effect, no interaction)."),
              tags$li("Vertical scatter of segments at the same input value: interactions, i.e. the effect of the variable depends on the values of other variables.")
            ),
            p(strong("References")),
            p('Cannon, A.J. and I.G. McKendry, 2002. A graphical sensitivity analysis for interpreting statistical climate models: Application to Indian monsoon rainfall prediction by artificial neural networks and multiple linear regression models. International Journal of Climatology, 22:1687-1708.'),
            p('Plate, T., J. Bert, J. Grace, and P. Band, 2000. Visualizing the function computed by a feedforward neural network. Neural Computation, 12(6): 1337-1354.')
          )
        )
      )
    })

    output$msp_monmlp<-renderUI({
      p<-plot_effect()
      req(p)

      div(
        h5(strong('GAM-style effects plots'),actionLink(session$ns('gamstyle_help'),icon("fas fa-question-circle"))),
        renderPlot(p,width=input$width,height = input$height))

    })



  })}
msp_rpart<-list()
msp_rpart$ui<-function(id,vals){
  model<-vals$cur_caret_model
  choices<-colnames(getdata_model(model))
  ns<-NS(id)
  div(
    column(4,style='overflow: auto; max-height: 400px',
           box_caret(
             ns("box_a"),
             title="Plot Options",
             color="#c3cc74ff",
             div(
               div(
                 div(
                   div(actionLink(ns("on_args_general"),
                                  strong("+ General"))),
                   div(class="map_side",
                       id=ns('args_general'),
                       textInput(ns('title'),"Title","Tree"),
                       numericInput(ns("width"),
                                    div("Plot width",
                                        tipright("in pixels or empty for auto width"))
                                    ,NA),
                       numericInput(ns("height"), div("Plot height",
                                                      tipright("in pixels or empty for auto height")),NA))
                 ),

                 div(
                   div(actionLink(ns("on_args_terminal"),
                                  strong("+ Terminal Plot"))),
                   div(class="map_side",id=ns('args_terminal'),
                       selectInput(ns('type'),"Type",choices=c('simple',"pies","barplot")),

                       pickerInput_fromtop_live(
                         inputId = ns("palette"),
                         label ="Palette",
                         choices =  vals$colors_img$val,
                         choicesOpt = list(
                           content =  vals$colors_img$img),
                         options=shinyWidgets::pickerOptions(windowPadding="top")
                       )
                   )
                 ),



                 div(id=ns('bar_args'),
                     div(actionLink(ns("on_args_barplot"),
                                    strong("+ Bar plot"))),
                     div(class="map_side",
                         id=ns('args_barplot'),
                         checkboxInput(ns('bar_show_x'),"Show Axis X",F),
                         checkboxInput(ns('bar_show_y'),"Show Axis Y",T),
                         textInput(ns('bar_xlab'),"xlab",NULL),
                         textInput(ns('bar_ylab'),"ylab",NULL),
                         numericInput(ns("bar_base_size"), "Base size", value =8,step=0.1),
                         selectInput(ns('bar_theme'),"Theme",choices=c('theme_classic',"theme_bw","theme_grey","theme_void","theme_minimal"))
                     )),
                 div(
                   div(actionLink(ns("on_args_nodes"),
                                  strong("+ Nodes"))),
                   div(class="map_side",
                       id=ns('args_nodes'),
                       colourpicker::colourInput(ns("node_fill"),"Fill","gray"),
                       colourpicker::colourInput(ns("node_color"),"Text Color","white"),
                       numericInput(ns("node_text.size"), "Text size", value =3,step=0.1))
                 ),
                 div(
                   div(actionLink(ns("on_args_line"),
                                  strong("+ Lines"))),
                   div(class="map_side",
                       id=ns('args_line'),
                       selectInput(ns("linetype"),"Line type",choices=list("dashed"=2,solid=1)),
                       colourpicker::colourInput(ns("linecolor"),"Line color","Grey")
                   )
                 ),
                 div(
                   div(actionLink(ns("on_args_values"),
                                  strong("+ Values"))),
                   div(class="map_side",
                       id=ns('args_values'),
                       numericInput(ns("values.size"), "Text size", value =3,step=0.1),
                       numericInput(ns("round"), "Round", value =3,step=1))
                 )

               )



             )
           )

    ),
    column(8,
           box_caret(ns("box_b"),
                     title="Tree Plot",
                     button_title = actionLink(ns("download_plot"),
                                               "Download",icon("download")),
                     div(
                       div(id=ns('run_btn'),class="save_changes",

                           style="",actionButton(ns('run'),"RUN >>",style="height: 20px;font-size: 11px;padding: 2px")),
                       uiOutput(ns('msp_rpart')))

           ))
  )

}
msp_rpart$server<-function(id,model,vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe
    box_caret_server("box_a")
    box_caret_server("box_b")

    observe({
      shinyjs::toggle('bar_args',condition=input$type=="barplot")
    })

    observeEvent(input$on_args_terminal, shinyjs::toggle('args_terminal'))
    observeEvent(input$on_args_nodes, shinyjs::toggle('args_nodes'))
    observeEvent(input$on_args_line, shinyjs::toggle('args_line'))
    observeEvent(input$on_args_values, shinyjs::toggle('args_values'))
    observeEvent(input$on_args_barplot, shinyjs::toggle('args_barplot'))
    observeEvent(input$on_args_general, shinyjs::toggle('args_general'))

    once<-reactiveVal(NULL)
    observe({
      req(is.null(once()))
      shinyjs::toggle('args_nodes')
      shinyjs::toggle('args_line')
      shinyjs::toggle('args_barplot')
      shinyjs::toggle('args_values')
      once(T)
    })

    model<-vals$cur_caret_model

    ggparty_fun<-function(model,ct,
                          type="barplot",
                          round=3,
                          title="Decision Tree",

                          palette=viridis::turbo,
                          base_size=12,
                          values.size = 3,
                          node_text.size=3,
                          node_fill="gray",
                          node_color="white",
                          linetype=2,
                          linecolor="Grey",
                          bar_xlab="",
                          bar_ylab="",
                          bar_base_size=5,
                          bar_theme='theme_classic',
                          bar_show_x=F,
                          bar_show_y=T

    ){
      if(model$modelType=="Classification"){
        ncol<-nlevels(ct$data[,".outcome"])
        colors<-palette(ncol)
      } else{
        ncol<-length(aggregate(
          predict(ct),
          list(predict(ct, type = "node")), FUN = function(x) round(mean(x),round)
        )$x)
        colors<-palette(ncol)
      }






      ct_node <- as.list(ct$node)
      for(i in 1:length(ct_node)){
        breaks<-ct_node[[i]]$split$breaks
        if(!is.null(breaks))
          ct_node[[i]]$split$breaks<-round(breaks,round)

      }
      ct$node <- partykit::as.partynode(ct_node)
      legname<-attr(model,"supervisor")
      p<-ggparty::ggparty(ct) +
        ggparty::geom_edge(linetype=linetype,color=linecolor) +
        ggparty::geom_edge_label(size = values.size) +
        ggparty::geom_node_splitvar(size = node_text.size,fill=node_fill, color=node_color)
      type=match.arg(type,c("barplot","simple","pies"))
      if(type=="barplot"){

        theme_args<-list()
        linetype_x  =ifelse(bar_show_x,1,0)
        linetype_y  =ifelse(bar_show_y,1,0)
        text_x  =ifelse(bar_show_x,1,0)
        text_y  =ifelse(bar_show_y,1,0)


        if(model$modelType=="Classification"){
          p2<-p+ggparty::geom_node_plot(gglist =  list(
            geom_bar(aes(x = "",
                         fill = .outcome),

                     position = position_fill()),
            scale_y_continuous(limits =c(0,1), n.breaks=5,labels=c(0,25,50,75,100)),
            xlab(bar_xlab),
            ylab(bar_ylab),
            scale_fill_manual(values=colors, name=legname),
            do.call(bar_theme,list(base_size=bar_base_size)),
            theme(

              axis.line.x=if(!bar_show_x){element_blank()}else{NULL},
              axis.line.y=if(!bar_show_y){element_blank()}else{NULL},
              axis.text.x=if(!bar_show_x){element_blank()}else{NULL},
              axis.text.y=if(!bar_show_y){element_blank()}else{NULL},
              axis.ticks.x=if(!bar_show_x){element_blank()}else{NULL},
              axis.ticks.y=if(!bar_show_y){element_blank()}else{NULL}

            )
          ))
        } else{
          colors<-palette(1)
          p2<-p+ggparty::geom_node_plot(gglist =  list(
            geom_boxplot(aes(x = "",
                             y = .outcome),
                         fill=colors
            ),

            xlab(bar_xlab),
            ylab(bar_ylab),
            do.call(bar_theme,list(base_size=bar_base_size)),
            theme(
              axis.line.x=if(!bar_show_x){element_blank()}else{NULL},
              axis.line.y=if(!bar_show_y){element_blank()}else{NULL},
              axis.text.x=if(!bar_show_x){element_blank()}else{NULL},
              axis.text.y=if(!bar_show_y){element_blank()}else{NULL},
              axis.ticks.x=if(!bar_show_x){element_blank()}else{NULL},
              axis.ticks.y=if(!bar_show_y){element_blank()}else{NULL}

            )
          ))

        }
      } else if(type=='simple') {
        if(model$modelType=="Classification"){
          pred <- aggregate(
            predict(ct),
            list(predict(ct, type = "node")), FUN = function(x) which.max(table(x))
          )
          prelab<-levels(predict(ct))[pred[,2]]
        } else{
          pred <- aggregate(
            predict(ct),
            list(predict(ct, type = "node")), FUN = function(x) round(mean(x),round)
          )
          prelab<-pred$x
        }



        terminal_color="white"
        na_id<-which(p$data$kids==0)

        p$data$splitvar[na_id]<-prelab
        p2<-p+ggparty::geom_node_info(
          ids=na_id,
          color=terminal_color,
          mapping=aes(label=splitvar, fill=splitvar),

        )+scale_fill_manual(values=colors) +
          guides(
            fill = guide_legend(
              title =attr(model,"supervisor"),
              override.aes = aes(label = "")
            )
          )
      } else if(type=="pies"){
        p2<-p+ ggparty::geom_node_plot(gglist = list(
          geom_bar(aes(x = "", fill = .outcome),
                   position = position_fill()),
          scale_fill_manual(values=colors, name=legname),
          coord_polar("y"),
          theme_void()
        ),
        size = "nodesize")
      }


      p2+ggtitle(title)

    }


    observeEvent(list(type=input$type,
                      round=input$round,
                      title=input$title,
                      node_fill=input$node_fill,
                      node_color=input$node_color,
                      node_text.size=input$node_text.size,
                      linetype=as.numeric(input$linetype),
                      linecolor=input$linecolor,
                      values.size = input$values.size,
                      palette=input$palette,
                      bar_xlab<-input$bar_xlab,
                      bar_ylab<-input$bar_ylab,
                      bar_base_size=input$bar_base_size,
                      bar_theme=input$bar_theme,
                      bar_show_x=input$bar_show_x,
                      bar_show_y=input$bar_show_y

    ),{
      shinyjs::addClass("run_btn","save_changes")

    })



    output$msp_rpart<-renderUI({
      width=input$width
      height=input$height
      if(is.na(width)){
        width="auto"
      }
      if(is.na(height)){
        height="auto"
      }
      renderPlot({
        plotree()
      },width=width,height=height)
    })

    plotree<-eventReactive(input$run,ignoreInit = T,{
      shinyjs::removeClass("run_btn","save_changes")

      mparty<-model$finalModel
      if(!inherits(mparty,"party")){
        mparty<-partykit::as.party(mparty)
      }
      args<-list(model=model,
                 ct=mparty,
                 type=input$type,
                 round=input$round,
                 title=input$title,
                 node_fill=input$node_fill,
                 node_color=input$node_color,
                 node_text.size=input$node_text.size,
                 linetype=as.numeric(input$linetype),
                 linecolor=input$linecolor,
                 values.size = input$values.size,
                 palette=vals$newcolhabs[[input$palette]],
                 bar_xlab=input$bar_xlab,
                 bar_ylab=input$bar_ylab,
                 bar_base_size=input$bar_base_size,
                 bar_theme=input$bar_theme,
                 bar_show_x=input$bar_show_x,
                 bar_show_y=input$bar_show_y

      )

      do.call(ggparty_fun,args)

    })

    observeEvent(ignoreInit = T,input$download_plot,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(plotree())
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Decision Tree",datalist_name=datalist_name,name_c="dt_plot")
    })

  })}


msp_xyf<-list()
msp_xyf$ui<-function(id,vals){
  ns<-NS(id)
  div(
    column(4,style='overflow: auto; max-height: 400px',
           box_caret(
             ns("box_a"),
             title="Background Options",
             div(
               checkboxInput(ns("plotY"),"Map Y", T),
               div(class="radio_search radio-btn-green",
                   radioGroupButtons(ns("xyf_somback_value"), "Background", choices=c("None"="None","U-Matrix"="uMatrix","Property"="property"))),

               div(id=ns("xyf_var_pproperty"),style="display: none; padding-left: 20px",
                   selectInput(ns("xyf_property_layer"),label = "Layer:",choices = NULL),
                   div(style="display: flex; width: 80%",
                       actionButton(ns("xyf_prev_property"),"<<",
                                    style="height: 23px; margin-top: 21px;padding: 1px; padding-left: 3px;padding-right: 3px"),
                       div(tags$div("Variable",style="margin-bottom: -5px"),style="max-width: 80%;",
                           selectInput(ns("xyf_variable_pproperty"),
                                       label = NULL,
                                       choices = NULL
                           )
                       ),
                       actionButton(ns("xyf_next_property"),">>",
                                    style="height: 23px; margin-top: 21px;padding: 1px; padding-left: 3px;padding-right: 3px")

                   )
               ),
               pickerInput_fromtop_live(inputId = ns("xyf_bg_palette"),
                                        label ="Palette",
                                        choices =  vals$colors_img$val,
                                        choicesOpt = list(
                                          content =  vals$colors_img$img),
                                        options=shinyWidgets::pickerOptions(windowPadding="top")),
               numericInput(ns("xyf_pcodes_bgalpha"),'Lightness',value = 0,min = 0,max = 1,step = .1),
               pickerInput_fromtop(ns("xyf_pclus_border"),
                                   label ='Border:',
                                   choices = NULL,
                                   options=shinyWidgets::pickerOptions(windowPadding="top")),
               checkboxInput(ns("xyf_theme"),
                             label = "show neuron coordinates",
                             value=F
               ),
               textInput(ns("xyf_title"), "Title:", ""),
               numericInput(ns("xyf_base_size"),'Base size',value = 12),
             )
           ),
           box_caret(
             ns("box_b"),
             title="Point Options",
             div(
               checkboxInput(ns("xyf_pclus_addpoints"),"Points",
                             value=T),
               div(id=ns("xyf_pclus_points_inputs"),style="padding-left: 20px",
                   pickerInput_fromtop_live(inputId = ns("xyf_pclus_points_palette"),
                                            label ="Palette:",
                                            choices = vals$colors_img$val,
                                            choicesOpt = list(content = vals$colors_img$img),
                                            options=shinyWidgets::pickerOptions(windowPadding="top"),
                                            selected="black"),
                   selectInput(ns("xyf_pclus_points_factor"),"Factor:",
                               choices =NULL),
                   pickerInput_fromtop(inputId = ns("xyf_pclus_symbol"),
                                       label = "Shape:",
                                       choices = df_symbol$val,
                                       choicesOpt = list(content = df_symbol$img),
                                       options=shinyWidgets::pickerOptions(windowPadding="top")),
                   numericInput(ns("xyf_pclus_points_size"),"Size:",value =1,min = 0.1,max = 3,step = .1),
               )
             )
           ),
           box_caret(
             ns("box_c"),
             title="Text Options",
             div(
               div(
                 checkboxInput(ns("xyf_pclus_addtext"),"Labels",F),
                 div(id=ns('xyf_pclus_text_inputs'),style="display: none;padding-left: 20px",
                     pickerInput_fromtop_live(inputId = ns("xyf_pclus_text_palette"),
                                              label ="Color",
                                              choices = NULL,
                                              options=shinyWidgets::pickerOptions(windowPadding="top")),
                     pickerInput_fromtop(ns("xyf_pclus_text_factor"),"Factor:",
                                         choices = NULL,
                                         options=shinyWidgets::pickerOptions(windowPadding="top",liveSearch = T)),
                     numericInput(ns("xyf_pclus_text_size"),'Size:',value = 1,min = 0.1,max = 3,step = .1)
                 )
               )
             )
           ),
           box_caret(
             ns("box_d"),
             title="Variable Factor Options",
             div(
               div(


                 checkboxInput(ns("xyf_varfacmap_action"), span("Variable factor map",actionLink(ns("xyf_varfacmap"), tiphelp_icon(icon("fas fa-question-circle"),'Click for more details',placement ="right"))),value =T),
                 div(style="padding-left: 20px",
                     id=ns('xyf_varfac_out'),
                     pickerInput_fromtop(ns("xyf_vfm_type"),"Show correlation:",
                                         choices =list("Highest"='var', "Chull"="cor"),
                                         options=shinyWidgets::pickerOptions(windowPadding="top")
                     ),


                     numericInput(ns("xyf_npic"), span('Number',tipright("Number of variables to display")), value =10),

                     numericInput(ns("xyf_pclus.cex.var"), "Var size", value =1),
                     pickerInput_fromtop(inputId = ns("xyf_p.clus.col.text"),
                                         label ="Var text color",
                                         choices = NULL,
                                         options=shinyWidgets::pickerOptions(windowPadding="top")),
                     pickerInput_fromtop(inputId = ns("xyf_var_bg"),
                                         label ="Var background",
                                         choices = NULL,
                                         options=shinyWidgets::pickerOptions(windowPadding="top")),
                     numericInput(ns("xyf_var_bg_transp"), 'Var transparency', value = 0, min = 2),
                     actionLink(ns("down_vfm"),"Download Results")
                 )
               )
             )
           ),

    ),
    column(6,
           box_caret(ns("box_e"),
                     title="Kohonen Plot",
                     button_title = actionLink(ns("download_plot"),
                                               "Download",icon("download")),
                     div(
                       div(id=ns('run_btn'),class="save_changes",

                           style="",actionButton(ns('run'),"RUN >>",style="height: 20px;font-size: 11px;padding: 2px")),
                       uiOutput(ns('msp_xyf')))

           ))
  )

}
msp_xyf$server<-function(id,model,vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe

    ns<-session$ns
    box_caret_server("box_a")
    box_caret_server("box_b")
    box_caret_server("box_c")
    box_caret_server("box_d")
    box_caret_server("box_e")
    data_x<-attr(model,"Datalist")
    model<-model$finalModel
    names(model$unit.classif)<-rownames(model$data[[1]])

    getsolid_col<-reactive({

      res<-lapply(vals$newcolhabs, function(x) x(10))
      res1<-unlist(lapply(res, function(x) x[1]==x[2]))
      solid<-names(res1[res1==T])
      pic<-which(vals$colors_img$val%in%solid)
      pic

    })

    observeEvent(vals$newcolhabs,{
      choices<-getsolid_col()
      updatePickerInput(session,'xyf_pclus_text_palette',
                        choices =  vals$colors_img$val[getsolid_col()],
                        selected="black",
                        choicesOpt = list(
                          content =  vals$colors_img$img[getsolid_col()] ))
      updatePickerInput(session,'xyf_var_bg',
                        choices =  vals$colors_img$val[getsolid_col()],
                        selected="white",
                        choicesOpt = list(
                          content =  vals$colors_img$img[getsolid_col()] ))
      updatePickerInput(session,'xyf_p.clus.col.text',
                        choices =  vals$colors_img$val[getsolid_col()],
                        selected="black",
                        choicesOpt = list(
                          content =  vals$colors_img$img[getsolid_col()] ))
    })



    getgrad_col<-reactive({
      res<-lapply(vals$newcolhabs, function(x) x(2))
      res1<-unlist(lapply(res, function(x) x[1]==x[2]))
      grad<-names(res1[res1==F])
      pic<-which(vals$colors_img$val%in%grad)
      pic
    })
    observeEvent(xyf_get_choices_pal(),{
      choices<-xyf_get_choices_pal()

      updatePickerInput(session,'xyf_bg_palette',
                        choices =  vals$colors_img$val[choices],
                        choicesOpt = list(
                          content =  vals$colors_img$img[choices] )
      )
    })
    observeEvent(input$xyf_somback_value,{
      shinyjs::toggle("xyf_var_pproperty",condition=input$xyf_somback_value=="property")
    })

    observeEvent(model,{
      updateSelectInput(session,'xyf_property_layer',choices= names(model$data))
    })

    xyf_getdata_layer<-reactive({
      choices0 = names(model$data)
      if(length(choices0)>0){
        req(input$xyf_property_layer)
        model$data[[input$xyf_property_layer]]
      } else{
        model$data[[1]]
      }

    })
    observeEvent(xyf_getdata_layer(),{
      updateSelectInput(session,'xyf_variable_pproperty',choices=colnames(xyf_getdata_layer()))
    })
    observe({
      data = xyf_getdata_layer()
      condition=which(colnames(data)==input$xyf_variable_pproperty)!=1
      shinyjs::toggle('xyf_prev_property',condition=condition)
    })
    observe({
      data = xyf_getdata_layer()
      condition=which(colnames(data)!=input$xyf_variable_pproperty)==ncol(data)
      shinyjs::toggle('xyf_next_property',condition=condition)
    })
    observe({
      shinyjs::toggle("xyf_pclus_points_inputs",condition=isTRUE(input$xyf_pclus_addpoints))
    })
    observeEvent(input$xyf_pclus_addtext,{
      req(data_x)
      choices<-c(colnames(attr(vals$saved_data[[data_x]],"factors")))
      updatePickerInput(session,'xyf_pclus_text_factor',choices=choices)

    })

    observeEvent(input$xyf_pclus_addpoints,{
      req(data_x)
      choices<-c(colnames(attr(vals$saved_data[[data_x]],"factors")))
      updateSelectInput(session,'xyf_pclus_points_factor',choices=choices)
    })
    observe({
      shinyjs::toggle('xyf_pclus_text_inputs',condition=isTRUE(input$xyf_pclus_addtext))
    })
    observe({
      shinyjs::toggle('xyf_varfac_out',condition=isTRUE(input$xyf_varfacmap_action))
    })


    output$textvarfacmap<-renderUI({

      # same text as the SOM module (imesc_text_vfm, module05_supersom.R)
      imesc_text_vfm(cluster=FALSE)

    })

    observeEvent(ignoreInit = T,input$xyf_varfacmap, {
      showModal(modalDialog(
        uiOutput(ns("textvarfacmap")),
        title = h4(strong("Variable factor map")),
        footer = modalButton("close"),
        size = "m",
        easyClose = TRUE
      ))
    })


    observeEvent(vals$newcolhabs,{
      choices<-getsolid_col()
      updatePickerInput(session,'xyf_pclus_border',

                        choices =  vals$colors_img$val[choices],
                        selected="white",
                        choicesOpt = list(
                          content =  vals$colors_img$img[choices] )
      )
    })
    xyf_get_network<-reactive({
      req(input$xyf_somback_value)
      backtype=NULL
      property=NULL
      if(input$xyf_somback_value=="property"){
        req(input$xyf_variable_pproperty)
        backtype="property"
        property=input$xyf_variable_pproperty
      } else if(input$xyf_somback_value=="uMatrix"){
        backtype="uMatrix"
      }
      m<-model
      hexs<-get_neurons(m,background_type=backtype,property=property, hc=NULL)
      hexs
    })
    xyf_get_copoints<-reactive({
      copoints<-getcopoints(model)
      copoints
    })
    xyf_copoints_scaled<-reactive({
      points_tomap=rescale_copoints(hexs=xyf_get_network(),copoints=xyf_get_copoints())
      data<-vals$saved_data[[data_x]]
      factors<-attr(data,"factors")
      if(length(input$xyf_pclus_text_factor)>0){
        req(input$xyf_pclus_text_factor%in%colnames(factors))
        text_factor= factors[rownames(data),input$xyf_pclus_text_factor, drop=F]
        points_tomap$label<-text_factor[rownames(points_tomap),]
      }
      if(length(input$xyf_pclus_points_factor)>0){
        req(input$xyf_pclus_points_factor%in%colnames(factors))
        points_factor= factors[rownames(data),input$xyf_pclus_points_factor, drop=F]
        points_tomap$point<-points_factor[rownames(points_tomap),]
        attr(points_tomap,"namepoints")<-input$xyf_pclus_points_factor
      }

      points_tomap
    })
    xyf_get_choices_pal<-reactive({


      req(length(input$xyf_somback_value)>0)

      if(input$xyf_somback_value=="None"){
        vals$somplot_bg<-"white"
        choices=getsolid_col()
      } else {

        vals$somplot_bg<-"viridis"
        choices=getgrad_col()

      }

      choices
    })
    xyf_bp_som<-reactive({
      req(model)
      iind=xyf_indicate_hc()
      req(iind)
      m<-model

      args<-list(m=m,indicate=iind$indicate,npic=iind$npic,hc=NULL)


      bp<-getbp_som2(m=m,indicate=iind$indicate,npic=iind$npic,hc=NULL)

      bp
    })

    xyf_indicate_hc<-reactive({
      npic<-NULL
      indicate<-NULL
      if(isTRUE(input$xyf_varfacmap_action)){

        npic<- input$xyf_npic
        indicate<- input$xyf_vfm_type
      }
      iind=list(indicate=indicate,npic=npic)
      iind
    })
    xyf_argsplot<-reactive({
      req(input$xyf_pcodes_bgalpha)
      if(isTRUE(input$xyf_pclus_addpoints)){
        req(input$xyf_pclus_points_factor)
        points_factor= NULL }
      if(isTRUE(input$xyf_pclus_addtext)){
        req(input$xyf_pclus_text_factor)
        text_factor= NULL }
      indicate=xyf_indicate_hc()
      m<-model
      args<-list(m=m,
                 hexs=xyf_get_network(),
                 points_tomap=xyf_copoints_scaled(),
                 bp=xyf_bp_som(),
                 points=input$xyf_pclus_addpoints,
                 points_size=input$xyf_pclus_points_size,
                 points_palette=input$xyf_pclus_points_palette,
                 pch=as.numeric(input$xyf_pclus_symbol),
                 text=input$xyf_pclus_addtext,
                 text_size=input$xyf_pclus_text_size,
                 text_palette=input$xyf_pclus_text_palette,
                 bg_palette=input$xyf_bg_palette,
                 newcolhabs=vals$newcolhabs,
                 bgalpha=input$xyf_pcodes_bgalpha,
                 border=input$xyf_pclus_border,
                 indicate=indicate$indicate,
                 cex.var=as.numeric(input$xyf_pclus.cex.var),
                 col.text=input$xyf_p.clus.col.text,
                 col.bg.var=input$xyf_var_bg,
                 col.bg.var.alpha=1-input$xyf_var_bg_transp,
                 show_error=NULL,
                 base_size=input$xyf_base_size,
                 show_neucoords=input$xyf_theme,
                 newdata=input$xyf_newdata,
                 title=input$xyf_title,
                 hc=NULL
      )
      args

    })

    observeEvent(ignoreInit = T,input$down_vfm,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-"VFM resutls"
      data<-xyf_bp_som()
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Download Variable Factor Map Results",data=data, name=name)
    })


    observeEvent(list(
      input$plotY,
      input$xyf_somback_value,
      input$xyf_property_layer,
      input$xyf_variable_pproperty,
      input$xyf_next_property,
      input$xyf_bg_palette,
      input$xyf_pcodes_bgalpha,
      input$xyf_pclus_border,
      input$xyf_theme,
      input$xyf_title,
      input$xyf_base_size,
      input$xyf_pclus_addpoints,
      input$xyf_pclus_points_palette,
      input$xyf_pclus_points_factor,
      input$xyf_pclus_symbol,
      input$xyf_pclus_points_size,
      input$xyf_pclus_addtext,
      input$xyf_pclus_text_palette,
      input$xyf_pclus_text_factor,
      input$xyf_pclus_text_size,
      input$xyf_varfacmap_action,
      input$xyf_vfm_type,
      input$xyf_npic,
      input$xyf_pclus.cex.var,
      input$xyf_p.clus.col.text,
      input$xyf_var_bg,
      input$xyf_var_bg_transp
    ),{
      shinyjs::addClass("run_btn","save_changes")
    })

    xyfplot<-reactiveVal()
    xyf_plot<-eventReactive(input$run,ignoreInit = T,{
      shinyjs::removeClass("run_btn","save_changes")
      m<-model
      args<-xyf_argsplot()

      args$plotY<-input$plotY
      req(length(args)>0)
      bp<-args$bp
      bp$id=NULL
      vals$biplot_som<-bp
      req(length(args$hexs)>0)

      p<-do.call(bmu_plot,args)
      xyfplot(p)
      p
    })
    output$msp_xyf<-renderUI({renderPlot(xyf_plot())})
    observeEvent(ignoreInit = T,input$download_plot,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(xyfplot())
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Kohonen plot",datalist_name=datalist_name,name_c="kohonen_plot")
    })

  })
}
msp_rf<-list()
msp_rf$ui<-function(id,vals){
  ns<-NS(id)
  column(12,class="mp0",
         column(4,class="mp0",
                box_caret(ns("box_a"),
                          title="Analysis options",
                          color="#c3cc74ff",

                          div(
                            div(id=ns('run_btn'),class="save_changes",
                                align="right",
                                style="",actionButton(ns('run'),"RUN >>",style="height: 20px;font-size: 11px;padding: 2px")),
                            pickerInput_fromtop(ns("fm_tree"),"+ Tree",NULL,
                                                options=shinyWidgets::pickerOptions(windowPadding="top",liveSearch = T)),

                            numericInput(ns('fm_round'),'+ Round',2),
                            pickerInput_fromtop(
                              ns("edge_type"), "+ Edge type",
                              choices=list("Link"="link",'Fluid'="fluid"),
                              options=shinyWidgets::pickerOptions(windowPadding="top")
                            ),
                            pickerInput_fromtop(ns("tree_type"), "+ Tree type", choices=list("Dendrogram"="dendrogram","Tree"='tree'))

                          )
                ),


                box_caret(ns('box_b'),
                          title="Plot options",
                          color="#c3cc74ff",
                          div(
                            pickerInput_fromtop_live(inputId = ns("fm_palette"),
                                                     label = 'Palette',
                                                     choices =     vals$colors_img$val,
                                                     choicesOpt = list(content =vals$colors_img$img),
                                                     selected=vals$cm_palette,
                                                     options=shinyWidgets::pickerOptions(windowPadding="top")),
                            radioButtons(ns("fm_norm"),span("CM norm",tiphelp("Confusion Matrix Normalization")),c("Percental"="overall","None"="none"), inline=T),
                            numericInput(ns("cm_cell_width"),span("Cell width",tiphelp("cell width")), value=1),

                            numericInput(ns("msp_plot_base_size"),"Base size",12),
                            numericInput(ns("text_size"),"Text size",8),
                            numericInput(ns("msp_plot_width"), "Plot width",600),
                            numericInput(ns("msp_plot_height"), "Plot height",350),

                            numericInput(ns("digits_split"), "Digits split",2, step=1),
                            numericInput(ns("digits_pred"), "Digits pred",1, step=1),


                          )
                )
         ),
         column(8,class="mp0",
                box_caret(
                  ns('box_c'),
                  title="Plot",
                  button_title = actionLink(ns("download_plot"),
                                            "Download",icon("download")),
                  div(
                    style="overflow:auto;max-height: 300px",
                    uiOutput(ns("treeplot"))
                  )
                ),
                box_caret(
                  ns('box_d'),
                  title="Tree performance",
                  button_title = actionLink(ns("download_plot_cm"),
                                            "Download",icon("download")),
                  div(
                    style="overflow:auto;max-height: 300px",
                    uiOutput(ns("treecm"))
                  )
                )



         )
  )
}
msp_rf$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe
    predall_rf<-reactiveVal()


    model<-reactive({
      vals$cur_caret_model
    })

    observeEvent(model(), {
      predall_rf(NULL)

      updatePickerInput(
        session,
        "fm_tree",
        choices = NULL,
        selected = character(0)
      )
    }, ignoreInit = TRUE)

    box_caret_server('box_a')
    box_caret_server('box_b')
    box_caret_server('box_c')
    box_caret_server('box_d')


    observeEvent(ignoreInit = T,input$download_plot_cm,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(getcm())
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Confusion Matrix - Tree",datalist_name=datalist_name,name_c="cm_tree")
    })
    observeEvent(ignoreInit = T,input$download_plot,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(gettree())
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Tree from RandomForest",datalist_name=datalist_name,name_c="tree")
    })


    getcm0<-reactive({
      req(model()$modelType=="Classification")

      req(!is.null(predall_rf()))
      m<-model()
      predall=predall_rf()
      req(predall)
      req(input$fm_tree)
      obc<-getdata_model(m,"test")
      pred<-predall[,input$fm_tree]

      # confusion matrices: rows = Observed, columns = Predicted
      cm<-table(Observed=obc,Predicted=pred)
      if(input$fm_norm=="overall"){
        cm<-cm/sum(cm)*100
      }
      cm
    })


    observeEvent(getcm0(),{
      if(model()$modelType=="Classification"){
        cm<-getcm0()

        cm=round(getConfusion(cm,norm=input$fm_norm),input$fm_round)
        value=max(sapply(cm, nchar))+2
        updateNumericInput(session,'cm_cell_width',value=value)
      }

    })


    getcm<-reactive({
      cm<-getcm0()
      predall=predall_rf()
      tree_num=as.numeric(gsub("tree","",colnames(predall[input$fm_tree])))
      plotCM(cm, palette=input$fm_palette,vals$newcolhabs, font_color="black", title=paste0("Tree",tree_num), round_cm=3, norm=input$fm_norm, cell_width = input$cm_cell_width)
    })
    output$treecm<-renderUI({
      if(model()$modelType=="Classification"){
        div(
          renderPlot(getcm()),
          renderPrint(caret_cm_obs(getcm0(), norm=input$fm_norm))
        )
      } else{
        m<-model()
        predall=predall_rf()
        req(predall)
        req(input$fm_tree)
        obc<-getdata_model(m,"test")
        pred<-predall[,input$fm_tree]

        renderPrint(caret::postResample(pred,obc))
      }




    })



    observeEvent(input$run,{

      predall_rf(NULL)

      m<-model()
      req(class(m$finalModel)=="randomForest")
      shinyjs::removeClass("run_btn","save_changes")

      newdata<-getdata_model(m)
      obc<-getdata_model(m,"test")
      treepred=predict(m$finalModel,newdata= newdata,predict.all=T)$individual
      colnames(treepred)<-paste0("tree",1:ncol(treepred))
      rownames(treepred)<-rownames(newdata)
      acc_trees<-apply(treepred,2,function(x) caret::postResample(x,obc))
      metric<-ifelse(m$modelType=="Classification","Accuracy","Rsquared")
      neword<-order(acc_trees[metric,], decreasing = T)
      tree_predictions<-data.frame(treepred[,neword])
      if(m$modelType=="Classification"){
        tree_predictions<-data.frame(lapply(tree_predictions,function(x) factor(x,levels=levels(m))))
      }



      rownames(tree_predictions)<-rownames(newdata)
      predall_rf(tree_predictions)
    })



    observeEvent(predall_rf(),{
      updatePickerInput(session,'fm_tree',choices=colnames(predall_rf()),options=shinyWidgets::pickerOptions(liveSearch=T))
    })
    observeEvent(list(
      input$fm_tree,
      input$fm_round,
      input$msp_plot_base_size,
      input$newcolhabs,
      input$fm_palette,
      input$fm_round,
      input$tree_type,
      input$edge_type
    ),{
      shinyjs::addClass("run_btn","save_changes")
    })

    observe({
      m<-model()
      shinyjs::toggle('fm_palette',condition=m$modelType=="Classification")
      shinyjs::toggle('cforest_norm',condition=m$modelType=="Classification")
      shinyjs::toggle('cm_cell_width',condition=m$modelType=="Classification")
      shinyjs::toggle('msp_plot_base_size',condition=m$modelType=="Classification")
      shinyjs::toggle('fm_round',condition=m$modelType=="Classification")
      shinyjs::toggle('edge_type',condition=m$modelType=="Classification")
      shinyjs::toggle('tree_type',condition=m$modelType=="Classification")
      shinyjs::toggle('cforest_norm',condition=m$modelType=="Classification")


      shinyjs::toggle('digits_split',condition=m$modelType=="Regression")
      shinyjs::toggle('digits_pred',condition=m$modelType=="Regression")








    })

    gettree<-reactive({

      m<-model()

      predall=predall_rf()
      tree_num=as.numeric(gsub("tree","",colnames(predall[input$fm_tree])))

      req(input$fm_tree)

      newdata<-getdata_model(m)
      obc<-getdata_model(m,"test")
      pred<-predall[,input$fm_tree]
      acc<-caret::postResample(pred,obc)

      if(m$modelType=='Classification')      {

        tree_func(final_model = m$finalModel,
                  acc=round(acc,input$fm_round),
                  base_size=input$text_size,
                  tree_num=tree_num,
                  newcolhabs=vals$newcolhabs,
                  palette=input$fm_palette,
                  round=input$fm_round,
                  tree_type=input$tree_type,
                  edge_type=input$edge_type
        )+theme_bw(base_size = input$msp_plot_base_size)
      } else{

        plot_rf_tree(m$finalModel,
                     tree_num,
                     digits_split = input$digits_split,
                     digits_pred = input$digits_pred,
                     base_size=input$text_size)
      }
    })
    output$treeplot<-renderUI({

      m<-model()
      req(input$msp_plot_width)
      req(input$msp_plot_height)

      req(class(m$finalModel)=="randomForest")

      div(
        div(

          renderPlot({
            gettree()
          }, width=input$msp_plot_width,height=input$msp_plot_height)
        )

      )

    })
    return(NULL)
  })
}
msp_cforest<-list()
msp_cforest$ui<-function(id,vals){
  model<-vals$cur_caret_model
  choices<-colnames(getdata_model(model))
  ns<-NS(id)
  choices_newdata=c("Training","Partition","Datalist")


  div(
    #  shinydashboard::dashboardPage(dashboardHeader(),sidebar,body),

    column(4,style='overflow: auto; max-height: 400px',


           box_caret(
             ns("box_a"),
             title="Plot Options",
             color="#c3cc74ff",
             div(
               div(class="radio_search radio-btn-green",
                   radioGroupButtons(ns("newdata"),"New data",choices_newdata),
                   selectInput(ns("newdata_dl"),"Datalist",NULL),
               ),
               div(
                 actionLink(ns("rank_tree"),">> Rank trees"),tipright("Click to order the trees based on their performance. The <code>Tree</code> suspended menu will be updated from highest to lowest performing.")
               ),
               div(style="display: flex",
                   pickerInput_fromtop(ns("tree"),"Tree",choices=1:length(model$finalModel@ensemble),options=shinyWidgets::pickerOptions(liveSearch =T,windowPadding="top")),
                   div(id=ns('run_btn'),class="save_changes",style="",actionButton(ns('run'),"RUN >>",style="height: 20px;font-size: 11px;padding: 2px"),tipright("Click to get results from the selected tree."))
               ),


               textInput(ns('title'),"Title","Tree"),
               numericInput(ns("width"),
                            div("Plot width",
                                tipright("in pixels or empty for auto width"))
                            ,NA),
               numericInput(ns("height"), div("Plot height",
                                              tipright("in pixels or empty for auto height")),NA),

               selectInput(ns("type"),"Type",choices=c("extended","simple")),

               numericInput(ns("base_size"),"Base size",10),
               numericInput(ns("digits"),"Digits:",3),
               pickerInput_fromtop_live(
                 inputId = ns("palette"),
                 label ="Palette",
                 choices =  vals$colors_img$val,
                 choicesOpt = list(
                   content =  vals$colors_img$img),
                 options=shinyWidgets::pickerOptions(windowPadding="top")
               ),
               radioButtons(ns("cforest_norm"),span("CM norm",tiphelp("Confusion Matrix Normalization")),c("Percental"="overall","None"="none"), inline=T),
               numericInput(ns("cm_cell_width"),span("Cell width",tiphelp("cell width")), value=1),
               numericInput(ns('cforest_round'),'+ Round',2),

             )
           )

    ),
    column(8,style="overflow: auto; max-height: 100vh",
           box_caret(ns("box_b"),
                     title="Tree Plot",
                     button_title = actionLink(ns("download_plot"),
                                               "Download",icon("download")),
                     div(
                       uiOutput(ns('msp_cforest')),
                     )

           ),
           box_caret(ns("box_c"),
                     title="Confusion Matrix - Single Tree",
                     button_title = actionLink(ns("download_cm"),
                                               "Download",icon("download")),
                     uiOutput(ns('cm_cforest'))

           )
    )
  )

}
msp_cforest$server<-function(id,model,vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe

    box_caret_server("box_a")
    box_caret_server("box_b")
    box_caret_server("box_c")
    model<-vals$cur_caret_model


    # new data and its observed Y for the trees: the Y is looked for in the Factor- and then in the
    # Numeric-Attribute of a Datalist (regression); "Partition" needs a model trained with one
    get_newdata_obs<-reactive({
      req(input$newdata)
      sup<-attr(model,"supervisor")
      if(input$newdata=='Datalist'){
        req(input$newdata_dl%in%names(vals$saved_data))
        newdata=vals$saved_data[[input$newdata_dl]]
        fac<-attr(newdata,"factors")
        obs<-if(!is.null(fac)&&isTRUE(sup%in%colnames(fac))&&all(rownames(newdata)%in%rownames(fac))) fac[rownames(newdata),sup]
        else if(isTRUE(sup%in%colnames(newdata))) newdata[,sup]
        else NULL
        validate(need(!is.null(obs),paste0("The Datalist '",input$newdata_dl,"' has no column '",sup,"' (the observed Y) in its Factor- or Numeric-Attribute.")))

      } else if(input$newdata=="Partition"){
        newdata<-attr(model,"test")
        validate(need(is.data.frame(newdata)&&!is.null(attr(model,"sup_test")),"This model was trained without a test partition: choose Training or Datalist."))
        obs<-attr(model,"sup_test")[,1]

      } else {
        newdata=train
        obs<-getdata_model(model,"test")
      }
      validate(need(all(colnames(train)%in%colnames(newdata)),"The new data must have the predictors used in the training."))
      return(list(obs=obs,newdata=newdata))

    })
    # the same in an observer: the reason is shown as a notification
    newdata_obs_or_null<-function(){
      tryCatch(get_newdata_obs(),error=function(e){
        if(nzchar(conditionMessage(e))) showNotification(conditionMessage(e),type="warning",duration=8)
        NULL
      })
    }

    observeEvent(input$rank_tree,{
      ntrees<-length(model$finalModel@ensemble)
      nd<-newdata_obs_or_null()
      req(nd)
      obs=nd$obs
      newdata=nd$newdata

      withProgress(min=1,max=ntrees,message="Running",{
        res<-imesc_run_or_null(sapply(1:ntrees,function(i){
          ct<-get_cTree(model$finalModel,i)
          pred<-predict_cforest_tree(ct@tree,newdata, model)
          metric<-caret::postResample(pred,obs)[model$metric]
          incProgress(1)

          metric
        }),"Ranking the trees")
        req(res)
        # best first: errors (RMSE, MAE) are better when smaller
        decreasing<-!isTRUE(model$metric%in%c("RMSE","MAE"))

        updatePickerInput(session,"tree",
                          choices=c(1:ntrees)[order(res,decreasing=decreasing)],options=shinyWidgets::pickerOptions(liveSearch=T))




      })
    })


    train<-getdata_model(model)
    choices<-names(which(sapply(vals$saved_data,function(x){
      all(colnames(x)%in%colnames(train))
    })))
    updateSelectInput(session,'newdata_dl',choices=choices)




    observe({
      shinyjs::toggle("newdata_dl",condition=input$newdata=="Datalist")
    })
    get_cTree <- function(cf, k=1) {
      dt <- cf@data@get("input")
      tr <- party:::prettytree(cf@ensemble[[k]], names(dt))
      tr_updated <- update_tree(tr, dt)
      new("BinaryTree", tree=tr_updated, data=cf@data, responses=cf@responses,
          cond_distr_response=cf@cond_distr_response, predict_response=cf@predict_response)
    }
    update_tree <- function(x, dt) {
      x <- update_weights(x, dt)
      if(!x$terminal) {
        x$left <- update_tree(x$left, dt)
        x$right <- update_tree(x$right, dt)
      }
      x
    }
    update_weights <- function(x, dt) {
      splt <- x$psplit
      spltClass <- attr(splt,"class")
      spltVarName <- splt$variableName
      spltVar <- dt[,spltVarName]
      spltVarLev <- levels(spltVar)
      if (!is.null(spltClass)) {
        if (spltClass=="nominalSplit") {
          attr(x$psplit$splitpoint,"levels") <- spltVarLev
          filt <- spltVar %in% spltVarLev[as.logical(x$psplit$splitpoint)]
        } else {
          filt <- (spltVar <= splt$splitpoint)
        }
        x$left$weights <- as.numeric(filt)
        x$right$weights <- as.numeric(!filt)
      }
      x
    }
    cforet_tree<-function(model,tree=1,base_size=10,
                          type="extended",
                          digits=3,
                          palette=viridis::turbo,
                          inner_fill="white",
                          title="Tree"){

      object<-model$finalModel
      ncol<-ifelse(model$modelType=="Classification",length(model$levels),1)
      colors<-   palette(ncol)

      res<-get_cTree(object,tree)


      grid::grid.newpage()
      grid::pushViewport(grid::viewport(gp=grid::gpar(
        fontsize=base_size,
        ann=F,
        col.axis="black"
      )))
      party:::plot.BinaryTree(
        res,type=type,
        #main=title,
        terminal_panel = NULL,
        tp_args = list(fill=colors,id=F),
        inner_panel = party::node_inner,
        ip_args = list(digits=digits,fill=inner_fill),
        edge_panel = party::edge_simple,
        # ep_args = list(fill="red"),
        newpage =F,
        pop=F
      )
    }


    get_cm00<-eventReactive(input$run,ignoreInit = T,{
      # confusion matrices are for classification only (the tree plot of a regression is still drawn)
      req(identical(model$modelType,"Classification"))
      nd<-get_newdata_obs()
      newdata<-nd$newdata
      obs<-nd$obs

      ct<-get_cTree(model$finalModel,as.numeric(input$tree))

      pred<-predict_cforest_tree(tree=ct@tree,newdata, model)
      po<-sl_align_classes(obs,pred)
      cm<-table(Observed=po$obs,Predicted=po$pred)
      cm
    })

    get_cm0<-reactive({
      cm<-get_cm00()
      if(input$cforest_norm=="overall"){
        cm<-cm/sum(cm)*100
      }
      cm
    })


    observeEvent(get_cm0(),{
      cm<-get_cm0()
      cm=round(getConfusion(cm,norm=input$cforest_norm),input$cforest_round)
      value=max(sapply(cm, nchar))+2
      updateNumericInput(session,'cm_cell_width',value=value)
    })


    get_cm<-reactive({
      cm<-get_cm0()
      res<-plotCM(cm,input$palette,vals$newcolhabs,title=paste("Tree",input$tree), norm=input$cforest_norm,round_cm=input$cforest_round, cell_width =input$cm_cell_width )
      res
    })

    observeEvent(ignoreInit = T,input$download_cm,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(get_cm())
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="CM-Single Treee",datalist_name=datalist_name,name_c=paste0("cm_tree",input$tree))
    })

    output$cm_cforest<-renderUI({
      validate(need(model$modelType=="Classification","Confusion matrices are only valid for classification models."))
      div(
        renderPlot({
          get_cm()
        }),
        renderPrint(caret_cm_obs(get_cm0(), norm=input$cforest_norm))
      )
    })


    observeEvent(list(
      input$tree,
      input$title,
      input$type,
      input$base_size,
      input$digits,
      input$palette),{
        shinyjs::addClass("run_btn","save_changes")

      })



    output$msp_cforest<-renderUI({
      req( plotree())
      width=input$width
      height=input$height
      if(is.na(width)){
        width="auto"
      }
      if(is.na(height)){
        height="auto"
      }
      renderPlot({
        plotree()
      },width=width,height=height)
    })

    plotree<-eventReactive(input$run,ignoreInit = T,{
      shinyjs::removeClass("run_btn","save_changes")


      args<-list(model=model,
                 tree=as.numeric(input$tree),base_size=input$base_size,
                 type=input$type,
                 digits=input$digits,
                 palette=vals$newcolhabs[[input$palette]],
                 inner_fill="white",
                 title=input$title)

      # drawn on an off-screen device with the display list on: outside renderPlot the current device
      # is a file device, whose display list is off, and recordPlot() returned an empty (blank) plot
      grDevices::pdf(NULL)
      grDevices::dev.control("enable")
      res<-tryCatch({
        do.call(cforet_tree,args)
        recordPlot()
      },finally=grDevices::dev.off())
      res
    })

    observeEvent(ignoreInit = T,input$download_plot,{
      vals$hand_plot<-"generic_replay"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(plotree())
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Decision Tree",datalist_name=datalist_name,name_c="dt_plot")
    })

  })}


sl_custom_grid<-list()
sl_custom_grid$ui<-function(id){
  print("loading custom grid")
  ns<-NS(id)

  uiOutput(ns("grid_parameters"))



}
sl_custom_grid$server<-function(id,vals){
  moduleServer(id,function(input,output,session){

    ns<-session$ns



    output$grid_parameters<-renderUI({
      x<-vals$cur_xtrain
      y<-vals$cur_var_y
      model<-vals$cmodel
      req(x)
      req(y)
      req(model)
      req(!model%in%"rfGA")
      res<-run_gridcaret(x,y,model)
      param<-res$param
      classes<-res$classes
      lapply(1:ncol(param),function(i){
        switch (classes[[i]],
                'numeric' = {


                  value<-paste0(unique(paste0(param[,i])),collapse=", ")


                  textInput(ns(colnames(param)[i]),
                            span(colnames(param)[i],tipright(model_parameters[[model]]$label[i])),
                            value)
                },
                'factor' = {

                  choices<-paste0(unique(paste0(param[,i])),collapse=", ")
                  if(model=="xyf"){
                    choices=c("hexagonal","rectangular")
                  }
                  selectInput(ns(colnames(param)[i]),
                              span(colnames(param)[i],tipright(model_parameters[[model]]$label[i])),
                              choices=choices,multiple = T,selected=choices)
                },
                'logical' = {
                  choices<-c('TRUE','FALSE')
                  selectInput(ns(colnames(param)[i]),
                              span(colnames(param)[i],tipright(model_parameters[[model]]$label[i])),
                              choices=choices,multiple = T,selected=choices)

                }


        )

      })

    })


    result<-reactive({
      try({


        x<-vals$cur_xtrain
        y<-vals$cur_var_y
        model<-vals$cmodel
        req(x)
        req(y)
        req(model)
        req(!model%in%"rfGA")
        res0<-res<-run_gridcaret(x,y,model)
        classes<-res$classes
        param<-res$param
        req(classes)
        reslist<-list()
        for(x in colnames(res0[[2]])){
          req(input[[x]])

          if(classes[[x]]%in%c("numeric","integer")){
            vec<-gsub(" ","",strsplit(input[[x]],",")[[1]])
            vec<-as.numeric(vec)
          } else{
            vec<-input[[x]]
          }
          reslist[[x]]<-vec
        }
        reslist

      },silent = T)
    })
    observeEvent(result(),{
      req(result())

      vals$box_caret2_args<-result()

    })



    return(NULL)


  })
}
# ---- Help of the validation (resampling) options -------------------------------------------
# figures in inst/www (sources: iMESc_help/source/figures_src/fig_validation*.py)
sl_help_fig<-function(file,caption){
  div(style="text-align: center; margin: 6px 0 14px 0;",
      tags$img(src=paste0("imesc_www/",file),style="max-width: 100%; height: auto;"),
      p(em(caption),style="font-size: 12px; color: #5f6b75; margin-top: 4px;"))
}
sl_help_item<-function(term,...){
  tags$li(strong(term,.noWS="after"),": ",...)
}
# Method (?) of the Validation panel
sl_help_resampling<-function(){
  div(class="help_page",style="white-space: normal",
      p("Resampling fits the model several times, each time on part of the training data, and measures the error on the part left out (test).",
        "The mean of these errors estimates the performance on new data and is used to choose the hyperparameters (Tuning)."),
      sl_help_fig("validation-resampling-schemes.png","Train and test observations in each split of the random methods (12 observations)."),
      h4("Random methods"),
      tags$ul(
        sl_help_item("Repeated Cross-Validation","the observations are split into k folds (CV folds); each fold is tested once. Repeat draws new folds."),
        sl_help_item("Boot","each split trains with n draws with replacement and tests the observations not drawn (out-of-bag). Number = number of splits."),
        sl_help_item("Leave one out","each observation is tested alone. Slow with many observations."),
        sl_help_item("Leave-group out","independent random splits; Percentage = share of the observations used for training."),
        sl_help_item("Adaptive CV","as Repeated CV, but after min resamples the tuning combinations clearly worse than the best (alpha) are dropped. Faster tuning.")
      ),
      h4("Block methods, for dependent data"),
      p("Random splits assume independent observations. With spatial or temporal autocorrelation, each test observation has near-identical neighbours in the training data, and the error is underestimated.",
        "Block methods test whole blocks of space and/or time instead:"),
      tags$ul(
        sl_help_item("Spatial block CV","blocks of space (needs the Coords-Attribute of the X Datalist)."),
        sl_help_item("Temporal block CV","blocks of time; the prequential scheme trains only on the past (forecasting)."),
        sl_help_item("Spatiotemporal block CV","blocks of time crossed with regions of space.")
      ),
      p("Each block method opens its own window to create the scheme; its ",strong("How it works")," tab explains the options.")
  )
}
sl_help_spatial<-function(){
  div(class="help_page",style="white-space: normal; padding: 10px",
      p("Observations close in space are similar (spatial autocorrelation). When a test point has training points within that distance, the model is tested on information it has already seen.",
        "Spatial block CV groups the observations into square or hexagonal blocks and assigns whole blocks to folds."),
      sl_help_fig("validation-spatial-schemes.png","Random CV versus spatial blocks. Points far inside a test block have no training neighbours within the autocorrelation range."),
      h4("Options"),
      tags$ul(
        sl_help_item("Size","side of the blocks, in metres. It should exceed the autocorrelation range; larger blocks give fewer blocks per fold and less balanced folds. The Size Evaluation Tool estimates the range of the response and proposes the largest size that still builds valid folds."),
        sl_help_item("Selection","how blocks go to folds: random, systematic, or checkerboard (always 2 folds, square blocks only)."),
        sl_help_item("Repeats","new assignments of the blocks to the folds."),
        sl_help_item("Groups","regression only: the response is split into quantile groups so that each fold covers its range."),
        sl_help_item("Iteration","random selection: attempts to find folds with balanced numbers of observations.")
      ),
      p("Save folds to Factor-Attribute (in the Result) stores the folds in the X Datalist; the tab ",strong("Folds from Factor-Attribute")," lets other models use exactly the same folds.")
  )
}
sl_help_temporal<-function(){
  div(class="help_page",style="white-space: normal; padding: 10px",
      p("Consecutive observations are similar (temporal autocorrelation). Random CV places test rows between training rows, so the model is tested on almost what it was trained on.",
        "Temporal block CV splits the time axis into ordered blocks (T1, T2, ...) and tests whole blocks."),
      sl_help_fig("validation-temporal-schemes.png","Splits of each scheme over 8 temporal blocks. The formula gives the number of splits."),
      h4("Schemes"),
      tags$ul(
        sl_help_item("Leave-one-time-block-out","each block is tested once and the model is trained with all the others, including later blocks. It measures how well the model explains other periods, not how well it forecasts."),
        sl_help_item("Prequential","each split trains only on the past and tests the blocks that follow, as in a real forecast.")
      ),
      h4("Prequential options"),
      p("The ",em("origin")," is the last training block of a split. Each split trains up to the origin t and tests the blocks t+g+1 ... t+g+h."),
      tags$ul(
        sl_help_item("Initial train blocks","training blocks of the first split."),
        sl_help_item("Horizon blocks (h)","test blocks of each split. Several values (e.g. 1, 3, 7) give the folds of the largest one; after training, Performance > By Horizon shows the metrics of each horizon on the same origins."),
        sl_help_item("Gap blocks (g)","blocks left out between training and test (0 = none). Use it when forecasts are made some time ahead, or to remove leakage (below)."),
        sl_help_item("Step blocks","how far the origin moves between splits."),
        sl_help_item("Temporal window","Expanding keeps all past blocks; Rolling keeps only the last Rolling train blocks (empty = Initial train blocks).")
      ),
      p("Number of splits = floor((blocks - initial train - gap - horizon) / step) + 1. With a rolling window, origins with fewer past blocks than the window are skipped."),
      h4("Temporal block definition"),
      tags$ul(
        sl_help_item("Fixed time units","each block is a calendar unit (e.g. 1 month, 7 days). Default for dates."),
        sl_help_item("Observed time levels","the ordered distinct dates are split into blocks with the same number of dates; with irregular sampling, blocks cover periods of different length."),
        sl_help_item("Blocks from Factor-Attribute","blocks saved by another scheme (Save blocks to Factor-Attribute). With the same scheme options, other models get the same splits.")
      ),
      h4("Leakage check"),
      p("Variables created with Temporal Features (lags, windows, leads) can carry values of the test period into training. The check lists these cases.",
        "The most common one: the response is a lead, y(t) = x(t+h) (direct forecast). The targets of the last h - 1 training rows lie inside the test period.",
        "Gap blocks remove these rows: use gap x (time steps per block) of at least h - 1."),
      sl_help_fig("validation-lead-gap-leakage.png","Lead of 3 time steps, 1 block = 1 time step. Without a gap, rows 6 and 7 are trained with values of the test period; a gap of 2 blocks removes them."),
      h4("Horizon evaluation"),
      p("Lags or windows of the response among the predictors are leakage-free only up to a horizon (shown in the window): beyond it, the test rows use response values observed after the origin."),
      tags$ul(
        sl_help_item("Observed predictors","each test row uses its own observed predictors. Correct for a lead response and for predictors not derived from the response; horizons beyond the leakage-free limit are flagged."),
        sl_help_item("Recursive (iterated)","from each origin the response is forecast one time step at a time, and its lags and windows are recomputed from the forecasts. Hyperparameters are tuned on one-step splits. Other predictors either keep the value observed at the origin or, for variables known in advance (calendar terms, scenarios), their observed values.")
      )
  )
}
sl_help_spatiotemporal<-function(){
  div(class="help_page",style="white-space: normal; padding: 10px",
      p("Spatiotemporal block CV crosses temporal blocks with contiguous spatial folds (regions): each split tests one temporal block in one region.",
        "Use it when observations are dependent both in space and in time."),
      sl_help_fig("validation-spatiotemporal-schemes.png","3 temporal blocks x 2 spatial folds. Left: all combinations. Right: prequential, training only on the past."),
      h4("Schemes"),
      tags$ul(
        sl_help_item("Spatiotemporal block CV","trains with all the other observations: the same region at other times and other regions at the same time."),
        sl_help_item("Prequential spatiotemporal block CV","trains with all regions up to the origin and tests the next block(s) in one region; the rest is not used. The model never sees the future.")
      ),
      h4("Options"),
      tags$ul(
        sl_help_item("Spatial folds","regions built from a grid of cells (Cell size in metres, Grid shape, Contiguity: rook = shared edges, queen = edges or corners), or read from the Factor-Attribute. The Cell Size Evaluation tab proposes a cell size."),
        sl_help_item("Temporal blocks","as in Temporal block CV (fixed time units, observed time levels, or Factor-Attribute)."),
        sl_help_item("Initial train, horizon, gap, step, window","as in the prequential Temporal block CV: each split trains up to the origin t and tests t+g+1 ... t+g+h.")
      ),
      p("The Leakage check works as in Temporal block CV: with a lead response of h time steps, use Gap blocks covering h - 1 time steps.")
  )
}
# readable name of a temporal / spatiotemporal scheme (validation_type)
cv_scheme_label<-function(type){
  labs<-c(time_block_cv="Leave-one-time-block-out CV",
          time_block_prequential="Prequential temporal CV",
          spatiotemporal_contiguous_block_cv="Spatiotemporal block CV",
          spatiotemporal_contiguous_block_prequential="Prequential spatiotemporal block CV")
  type<-as.character(type)
  if(length(type)==1&&type%in%names(labs)) unname(labs[type]) else type
}

sl_validation<-list()
temporal_validation<-list()
temporal_validation$ui<-function(id,time_source="numeric",cur=list()){
  ns<-NS(id)
  tabsetPanel(
    tabPanel(
      "Create Temporal Folds",
      div(
        column(5,class="mp0",
               box_caret(
                 ns("cvt_parameters"),
                 color="#c3cc74ff",
                 title="Parameters",
                 div(
                   pickerInput_fromtop(
                     ns("time_source"),
                     span("Time source:",tipright("Use Numeric-Attribute when the temporal column is also a predictor. Use Temporal-Attribute when the temporal column should only define the validation folds.")),
                     choices = c(
                       "Numeric-Attribute" = "numeric",
                       "Temporal-Attribute" = "time"
                     ),
                     selected = cv_cur(cur,"time_source",time_source)
                   ),
                   uiOutput(ns("time_var_out")),
                   uiOutput(ns("time_block_mode_out")),
                   pickerInput_fromtop(
                     ns("validation_type"),
                     span("Scheme:",tipright("Leave-one-time-block-out CV trains with all other temporal blocks. Prequential temporal CV uses past blocks for training and future blocks for testing, with expanding or rolling windows.")),
                     choices = c(
                       "Leave-one-time-block-out CV" = "time_block_cv",
                       "Prequential temporal CV" = "time_block_prequential"
                     ),
                     selected = cv_cur(cur,"validation_type","time_block_prequential")
                   ),
                   uiOutput(ns("temporal_scheme_note")),
                   uiOutput(ns("temporal_block_controls")),
                   div(
                     id = ns("prequential_args"),
                     numericInput(ns("initial_train_blocks"), span("Initial train blocks",tipright("Number of temporal blocks in the training window of the first split.")), value = cv_cur(cur,"initial_train_blocks",1), min = 1, step = 1),
                     textInput(ns("horizon_blocks"), span("Horizon blocks",tipright("Number of test blocks after the origin (and the gap). Several values, e.g. 1, 3, 7: the folds use the largest; Performance > By Horizon reports each one. See How it works.")), value = cv_cur(cur,"horizon_blocks","1")),
                     numericInput(ns("gap_blocks"), span("Gap blocks",tipright("Blocks left out between the training window and the test window: each split trains up to t and tests t+g+1...t+g+h. 0 = no gap. With a lead response, use it to remove leakage (see How it works).")), value = cv_cur(cur,"gap_blocks",0), min = 0, step = 1),
                     uiOutput(ns("horizon_eval_out")),
                     numericInput(ns("step_blocks"), span("Step blocks",tipright("Number of temporal blocks by which the validation origin moves after each split. Larger values generate fewer splits.")), value = cv_cur(cur,"step_blocks",1), min = 1, step = 1),
                     pickerInput_fromtop(
                       ns("temporal_window"),
                       span("Temporal window",tipright("Expanding keeps all past blocks and grows the training set through time. Rolling keeps a fixed-size training window that moves forward.")),
                       choices = c("Expanding" = "expanding", "Rolling" = "rolling"),
                       selected = cv_cur(cur,"temporal_window","expanding")
                     ),
                     numericInput(ns("rolling_train_blocks"), span("Rolling train blocks",tipright("Training window length for rolling prequential validation. If left empty, the app uses Initial train blocks as the rolling window length.")), value = cv_cur(cur,"rolling_train_blocks",NA), min = 1, step = 1),
                     uiOutput(ns("prequential_split_preview"))
                   ),
                   uiOutput(ns("leakage_check")),
                   div(
                     id=ns("run_temporal_cv_btn"),
                     class="save_changes",
                     style="display: flex; justify-content: flex-end; margin: -2px 0 8px 0;",
                     actionButton(
                       ns("run_temporal_cv"),
                       label = "Create temporal CV scheme",
                       icon = icon("play"),
                       class = "btn-primary",
                       title = "Create temporal CV scheme",
                       style = "white-space: normal; line-height: 1.1; padding: 6px 10px;"
                     )
                   ),
                   div(
                     style="padding: 8px 0 10px 0;",
                     pickerInput_fromtop(
                       ns("temporal_scheme_plot_type"),
                       span("Preview:",tipright("Static keeps the original preview. Interactive uses Plotly with zoom, pan, and tooltips.")),
                       choices=c("Static"="static","Interactive"="plotly"),
                       selected=cv_cur(cur,"temporal_scheme_plot_type","static")
                     ),
                     uiOutput(ns("temporal_scheme_plot_ui"))
                   )
                 )
               )
        ),
        column(7,class="mp0",
               box_caret(
                 ns("cvt_result_box"),
                 title="Result",
                 button_title=actionLink(ns("down_cvt_scheme_tab"),"Download",icon("download")),
                 div(uiOutput(ns("cvt_result")))
               )
        )
      )
    ),
    tabPanel("How it works",icon=icon("circle-question"),sl_help_temporal())
  )
}
temporal_validation$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    ns<-session$ns

    observe({
      shinyjs::toggle("prequential_args",condition=identical(input$validation_type,"time_block_prequential"))
      shinyjs::toggle("rolling_train_blocks",condition=identical(input$temporal_window,"rolling"))
    })

    has_temporal_attribute<-reactive({
      args<-vals$trainSL_args
      req(args$x_train)
      data_x<-vals$saved_data[[args$data_x]]
      time_attr<-attr(data_x,"time")
      !is.null(time_attr) && (is.data.frame(time_attr) || is.matrix(time_attr)) && ncol(time_attr)>0
    })

    using_fixed_time_blocks<-reactive({
      identical(input$time_source,"time") &&
        isTRUE(has_temporal_attribute()) &&
        identical(input$time_block_mode,"fixed")
    })
    # temporal blocks saved in the Factor-Attribute of X (e.g. by another model)
    factor_cols<-reactive({
      args<-vals$trainSL_args
      req(args$data_x)
      colnames(attr(vals$saved_data[[args$data_x]],"factors"))
    })
    # columns just saved (selected by default in the Block column picker)
    saved_cols<-reactiveVal(NULL)
    observeEvent(input$time_block_col,{
      if(!isTRUE(input$time_block_col%in%saved_cols())) saved_cols(NULL)
    },ignoreInit=TRUE)
    using_factor_blocks<-reactive({
      identical(input$time_block_mode,"factor")&&length(tryCatch(factor_cols(),error=function(e) NULL))>0
    })
    factor_block_ids<-reactive({
      args<-vals$trainSL_args
      req(args$x_train,input$time_block_col)
      res<-tryCatch(stcv_blocks_from_factor(attr(vals$saved_data[[args$data_x]],"factors"),input$time_block_col,
                                            rownames(args$x_train),"temporal blocks"),error=function(e) e)
      validate(need(!inherits(res,"error"),if(inherits(res,"error")) conditionMessage(res) else ""))
      res
    })
    scalar_int_or<-function(x,default){
      x<-suppressWarnings(as.integer(x))
      if(length(x)==0 || !is.finite(x[1]) || is.na(x[1])){
        return(as.integer(default))
      }
      as.integer(x[1])
    }

    # "1, 3, 7" -> c(1,3,7); the scheme is built with the largest horizon
    horizons<-reactive({
      h<-parse_horizon_blocks(input$horizon_blocks)
      validate(need(length(h)>0,"Horizon blocks must contain one or more positive integers separated by commas (e.g. 1, 3, 7)."))
      h
    })
    max_horizon<-reactive(max(horizons()))
    gap_blocks<-reactive({
      g<-suppressWarnings(as.integer(input$gap_blocks))
      if(!length(g)||is.na(g[1])||g[1]<0) 0L else g[1]
    })

    get_temporal_vector<-function(){
      args<-vals$trainSL_args
      req(args$x_train)
      req(input$time_var)
      req(input$time_source)
      data_x<-vals$saved_data[[args$data_x]]
      if(identical(input$time_source,"time")){
        time_attr<-attr(data_x,"time")
        validate(need(!is.null(time_attr),"No Temporal-Attribute found in the selected Datalist."))
        validate(need(input$time_var%in%colnames(time_attr),"Selected temporal column was not found in the Temporal-Attribute."))
        validate(need(all(rownames(args$x_train)%in%rownames(time_attr)),"Temporal-Attribute does not contain all training IDs."))
        time_attr[rownames(args$x_train),input$time_var,drop=TRUE]
      } else{
        validate(need(input$time_var%in%colnames(args$x_train),"Selected temporal column was not found in the training predictors."))
        args$x_train[,input$time_var]
      }
    }

    parse_temporal_date<-function(x){
      if(inherits(x,"Date")){
        return(as.Date(x))
      }
      if(inherits(x,"POSIXt")){
        return(as.Date(x))
      }
      x_chr<-trimws(as.character(x))
      d<-suppressWarnings(as.Date(x_chr))
      idx<-is.na(d) & grepl("^[0-9]{4}-[0-9]{1,2}$",x_chr)
      if(any(idx)){
        d[idx]<-suppressWarnings(as.Date(paste0(x_chr[idx],"-01")))
      }
      idx<-is.na(d) & grepl("^[0-9]{4}$",x_chr)
      if(any(idx)){
        d[idx]<-suppressWarnings(as.Date(paste0(x_chr[idx],"-01-01")))
      }
      validate(need(all(!is.na(d)),"Fixed time units require a Date/POSIX temporal attribute or text like YYYY-MM-DD, YYYY-MM, or YYYY."))
      d
    }

    make_fixed_time_blocks<-function(x,unit,width){
      d<-stcv_as_date(x)
      validate(need(!is.null(d)&&all(!is.na(d)),"Fixed time units require a date or date-time temporal column."))
      stcv_fixed_blocks(d,if(is.null(unit)) "month" else unit,width)
    }

    effective_k_time<-reactive({
      if(isTRUE(using_factor_blocks())){
        return(as.integer(max(2L,length(attr(factor_block_ids(),"levels")))))
      }
      if(isTRUE(using_fixed_time_blocks())){
        blocks<-make_fixed_time_blocks(get_temporal_vector(),input$time_block_unit,input$time_block_width)
        n_blocks<-length(unique(blocks[!is.na(blocks)]))
        if(length(n_blocks)==0 || !is.finite(n_blocks) || is.na(n_blocks) || n_blocks<1){
          return(2L)
        }
        return(as.integer(max(2L,n_blocks)))
      }
      max(2L,scalar_int_or(input$k_time,2L))
    })

    # dates of the temporal column (NULL when it is not a date, e.g. a numeric index)
    temporal_dates<-reactive({
      tryCatch(stcv_as_date(get_temporal_vector()),error=function(e) NULL)
    })
    output$time_block_mode_out<-renderUI({
      vals$cv_window_open  # drawn again when a validation window is opened (with the current inputs)
      req(input$time_source)
      time_ok<-identical(input$time_source,"time") && isTRUE(has_temporal_attribute())
      fac_ok<-length(tryCatch(factor_cols(),error=function(e) NULL))>0
      if(!time_ok && !fac_ok){
        return(NULL)
      }
      choices<-c(if(time_ok) c("Fixed time units"="fixed"),"Observed time levels"="observed",
                 if(fac_ok) c("Blocks from Factor-Attribute"="factor"))
      default<-if(time_ok && !is.null(temporal_dates())) "fixed" else "observed"
      sel<-get_selected_from_choices(isolate(input$time_block_mode),choices)
      pickerInput_fromtop(
        ns("time_block_mode"),
        span("Temporal block definition:",tipright("Fixed time units: one calendar unit per block (default for dates). Observed time levels: the same number of distinct dates per block. Blocks from Factor-Attribute: the blocks saved by another scheme. See How it works.")),
        choices=choices,
        selected=if(length(sel)) sel else default
      )
    })

    output$temporal_block_controls<-renderUI({
      vals$cv_window_open  # drawn again when a validation window is opened (with the current inputs)
      if(isTRUE(using_factor_blocks())){
        cols<-factor_cols()
        sel<-stcv_pick_col(cols,isolate(saved_cols()),isolate(input$time_block_col),"_block$")
        return(tagList(
          pickerInput_fromtop(ns("time_block_col"),span("Block column",tipright("Factor-Attribute column with the temporal block of each observation (e.g. tcv_block, saved from the Result of another temporal scheme). The blocks follow the order of their names (T1, T2... T10).")),
                              choices=cols,selected=sel,options=shinyWidgets::pickerOptions(liveSearch=TRUE)),
          uiOutput(ns("time_blocks_table"))
        ))
      }
      if(isTRUE(using_fixed_time_blocks())){
        block_width<-isolate(input$time_block_width)
        if(is.null(block_width) || is.na(block_width) || block_width<1){
          block_width<-1
        }
        block_unit<-get_selected_from_choices(
          isolate(input$time_block_unit),
          c("day","week","month","quarter","year")
        )
        if(!length(block_unit)){
          d<-isolate(temporal_dates())
          block_unit<-if(is.null(d)) "month" else stcv_guess_unit(d)
        }
        tagList(
          numericInput(ns("time_block_width"),span("Block width",tipright("Number of time units per temporal block. Use 1 month to test the next month, 7 days to test the next seven-day block, etc.")),value=block_width,min=1,step=1),
          pickerInput_fromtop(ns("time_block_unit"),span("Block unit",tipright("Calendar unit used to group the Temporal-Attribute into ordered validation blocks.")),choices=c("Day"="day","Week"="week","Month"="month","Quarter"="quarter","Year"="year"),selected=block_unit),
          uiOutput(ns("estimated_temporal_blocks")),
          uiOutput(ns("time_blocks_table"))
        )
      } else{
        tagList(
          numericInput(
            ns("k_time"),
            span("Temporal resolution (blocks)",tipright("Number of temporal blocks used to discretize the time axis. In leave-one-time-block-out CV, each block becomes one test fold. In prequential CV, these blocks are combined with initial train, horizon, and step settings to generate the final splits.")),
            value = if(is.null(isolate(input$k_time))) 5 else isolate(input$k_time), min = 2, step = 1
          ),
          numericInput(ns("time_block_size"), span("Temporal block size",tipright("Optional number of observed time levels per temporal block. When supplied, this overrides the requested temporal resolution.")), value = if(is.null(isolate(input$time_block_size))) NA else isolate(input$time_block_size), min = 1, step = 1),
          uiOutput(ns("time_blocks_table"))
        )
      }
    })

    # temporal block of each training observation, as the scheme will define it
    temporal_block_ids<-reactive({
      tempo<-get_temporal_vector()
      if(isTRUE(using_factor_blocks())){
        return(as.integer(factor_block_ids()))
      }
      if(isTRUE(using_fixed_time_blocks())){
        return(make_fixed_time_blocks(tempo,input$time_block_unit,input$time_block_width))
      }
      tnorm<-if(exists(".stcv_normalize_time_vector",mode="function",inherits=TRUE)) .stcv_normalize_time_vector(tempo) else tempo
      bs<-suppressWarnings(as.numeric(input$time_block_size))
      bs<-if(length(bs)&&is.finite(bs[1])) bs[1] else NULL
      tb<-tryCatch(make_time_blocks(data.frame(Tempo=tnorm),"Tempo",k_time=effective_k_time(),block_size=bs),error=function(e) NULL)
      req(tb)
      as.integer(tb$block_ids)
    })
    output$time_blocks_table<-renderUI({
      stcv_block_table_ui(stcv_block_table(get_temporal_vector(),temporal_block_ids()),fixed=isTRUE(using_fixed_time_blocks()))
    })
    # time steps per block, irregular sampling and repeated time steps of the training rows
    time_ctx<-reactive({
      tryCatch(stcv_time_context(get_temporal_vector(),temporal_block_ids()),error=function(e) list(steps_per_block=1,irregular=FALSE,repeated_steps=FALSE))
    })
    # metadata of the response when it was created with Temporal Features (e.g. a lead)
    response_meta<-reactive({
      args<-vals$trainSL_args
      req(args$data_y)
      attr(vals$saved_data[[args$data_y]],"temporal_feature_meta")
    })
    # largest horizon (blocks) free of leakage with the observed predictors
    valid_horizon<-reactive({
      args<-vals$trainSL_args
      req(args$x_train,args$y_train)
      sl_valid_horizon(attr(vals$saved_data[[args$data_x]],"temporal_feature_meta"),colnames(args$x_train),colnames(args$y_train),
                       gap=gap_blocks(),steps_per_block=time_ctx()$steps_per_block)
    })
    # recursive evaluation: available when predictors derived from the response can be recomputed
    recursive_setup<-reactive({
      args<-vals$trainSL_args
      req(args$x_train,args$y_train)
      data_x<-vals$saved_data[[args$data_x]]
      data_y<-vals$saved_data[[args$data_y]]
      y_all<-if(!is.null(data_y)&&args$var_y%in%colnames(data_y)) data_y[match(rownames(data_x),rownames(data_y)),args$var_y] else rep(NA_real_,nrow(data_x))
      tryCatch(sl_recursive_setup(data_x,colnames(args$x_train),colnames(args$y_train),y_all),error=function(e) list(ok=FALSE,reason=conditionMessage(e)))
    })
    output$horizon_eval_out<-renderUI({
      vals$cv_window_open  # drawn again when a validation window is opened (with the current inputs)
      req(identical(input$validation_type,"time_block_prequential"))
      rs<-recursive_setup()
      hv<-tryCatch(valid_horizon(),error=function(e) Inf)
      hmax<-tryCatch(max_horizon(),error=function(e) 1)
      leaky<-is.finite(hv)&&hmax>hv
      prev<-isolate(input$horizon_eval)
      sel<-if(!isTRUE(rs$ok)) "observed" else if(length(prev)&&prev%in%c("observed","recursive")) prev else if(leaky) "recursive" else "observed"
      args<-isolate(vals$trainSL_args)
      others<-setdiff(colnames(args$x_train),if(isTRUE(rs$ok)) rs$features else character(0))
      cal<-others[grepl("_(month|doy)_(sin|cos)$|_week$|_year$|_cycle[0-9p]+_(sin|cos)$",others)|others%in%isolate(input$time_var)]
      meta<-attr(vals$saved_data[[args$data_x]],"temporal_feature_meta")
      if(!is.null(meta)&&"type"%in%names(meta)) cal<-union(cal,intersect(others,meta$feature[meta$type=="calendar"]))
      known_prev<-isolate(input$known_vars)
      div(style="padding: 4px 6px; margin-bottom: 8px; border: 1px solid #e3e3e3; background: #fbfbfb",
          radioButtons(ns("horizon_eval"),span("Horizon evaluation:",tipright("Observed predictors: test rows use their observed predictors. Recursive: from each origin the response is forecast step by step and its lags/windows are recomputed from the forecasts. See How it works.")),
                       choices=c("Observed predictors"="observed","Recursive (iterated)"="recursive"),selected=sel,inline=TRUE),
          if(!isTRUE(rs$ok)){
            rmeta0<-tryCatch(response_meta(),error=function(e) NULL)
            is_lead<-!is.null(rmeta0)&&any(rmeta0$feature%in%colnames(args$y_train)&rmeta0$uses_future)
            div(style="font-size: 11px; color: #555555",em(if(is_lead) "Recursive not needed: the response is a lead (direct forecast); keep Observed predictors and set Gap blocks to cover the lead (see the Leakage check)." else paste("Recursive not available:",rs$reason)))
          },
          if(is.finite(hv)) div(style=paste0("font-size: 11px; color: ",if(leaky) "#b71c1c" else "#2f6f3e"),
                                em(if(hv<1) "Observed predictors: no horizon is free of leakage (the lags/windows of the response are shorter than a temporal block + gap)." else paste0("Observed predictors: horizons up to ",hv," block(s) are free of leakage",if(leaky) paste0("; larger ones (up to ",hmax,") will be flagged.") else "."))),
          div(id=ns("recursive_opts"),
              radioButtons(ns("exo_mode"),span("Other predictors after the origin:",tipright("Predictors not derived from the response. Keep last observed value: they keep the value observed at the origin. Treat as known: their observed values are used (only for variables known in advance, e.g. calendar terms or scenarios).")),
                           choices=c("Keep last observed value"="last","Treat as known"="known"),selected=isolate(input$exo_mode)%||%"last",inline=TRUE),
              div(id=ns("known_box"),
                  pickerInput_fromtop(ns("known_vars"),span("Known in the future:",tipright("Predictors whose future values are known at the origin (calendar terms, the time itself, planned scenarios). They keep their observed values; the others keep the last value observed at the origin.")),
                                      choices=others,selected=if(length(known_prev)) intersect(known_prev,others) else cal,multiple=TRUE,
                                      options=shinyWidgets::pickerOptions(actionsBox=TRUE,liveSearch=TRUE,noneSelectedText="None")))))
    })
    observe({
      shinyjs::toggle("recursive_opts",condition=identical(input$horizon_eval,"recursive"))
      shinyjs::toggle("known_box",condition=identical(input$exo_mode,"last"))
    })
    use_recursive<-reactive({
      identical(input$validation_type,"time_block_prequential")&&identical(input$horizon_eval,"recursive")&&isTRUE(recursive_setup()$ok)
    })
    # derived temporal predictors (Temporal Features) x this scheme
    leakage<-reactive({
      args<-vals$trainSL_args
      req(args$x_train,args$y_train)
      meta<-attr(vals$saved_data[[args$data_x]],"temporal_feature_meta")
      rmeta<-tryCatch(response_meta(),error=function(e) NULL)
      req(!is.null(meta)||!is.null(rmeta))
      preq<-identical(input$validation_type,"time_block_prequential")
      ctx<-time_ctx()
      stcv_leakage_check(meta,colnames(args$x_train),colnames(args$y_train),prequential=preq,
                         horizon=if(preq) tryCatch(max_horizon(),error=function(e) 1) else 1,
                         gap=if(preq) gap_blocks() else 0,
                         steps_per_block=ctx$steps_per_block,irregular=ctx$irregular,repeated_steps=ctx$repeated_steps,
                         response_meta=rmeta,recursive=isTRUE(tryCatch(use_recursive(),error=function(e) FALSE)))
    })
    output$leakage_check<-renderUI({
      stcv_leakage_ui(leakage())
    })

    output$estimated_temporal_blocks<-renderUI({
      req(isTRUE(using_fixed_time_blocks()))
      div(style="padding: 6px; background: #f0f7ffff; font-size: 11px",
          div(strong("Estimated temporal blocks: "),effective_k_time()),
          em("For next-month prediction, use Block width = 1, Block unit = Month, Horizon blocks = 1, Step blocks = 1."))
    })

    output$temporal_scheme_note<-renderUI({
      req(input$validation_type)
      if(identical(input$validation_type,"time_block_cv")){
        div(style="padding: 6px; background: #fff8dbff; font-size: 11px",
            em("This scheme does not use expanding or rolling windows; each temporal block is tested once and all other blocks are used for training.")
        )
      } else{
        div(style="padding: 6px; background: #dbf4ffff; font-size: 11px",
            em("Use this scheme for forward validation. The temporal resolution defines the blocks; initial train, horizon, and step define how many splits are generated.")
        )
      }
    })

    output$prequential_split_preview<-renderUI({
      req(input$validation_type=="time_block_prequential")
      req(effective_k_time(),input$initial_train_blocks,input$horizon_blocks,input$step_blocks)
      k_time<-scalar_int_or(effective_k_time(),2L)
      initial_train_blocks<-scalar_int_or(input$initial_train_blocks,1L)
      horizon_blocks<-max_horizon()
      step_blocks<-scalar_int_or(input$step_blocks,1L)
      if(any(is.na(c(k_time,initial_train_blocks,horizon_blocks,step_blocks))) ||
         any(c(k_time,initial_train_blocks,horizon_blocks,step_blocks)<1)){
        return(NULL)
      }
      n_splits<-floor((k_time - initial_train_blocks - gap_blocks() - horizon_blocks) / step_blocks) + 1L
      n_skipped<-0L
      if(n_splits>=1 && identical(input$temporal_window,"rolling")){
        # origins with fewer past blocks than the rolling window are skipped (as in make_time_block_prequential)
        rolling_train_blocks<-scalar_int_or(input$rolling_train_blocks,NA_integer_)
        if(is.null(rolling_train_blocks) || is.na(rolling_train_blocks) || rolling_train_blocks<1) rolling_train_blocks<-initial_train_blocks
        origins<-seq(from=initial_train_blocks,to=k_time-horizon_blocks-gap_blocks(),by=step_blocks)
        n_skipped<-sum(origins<rolling_train_blocks)
        n_splits<-n_splits-n_skipped
      }
      if(n_splits<1){
        div(style="padding: 6px; background: #ffdede; font-size: 11px",
            em("These settings do not generate any prequential split. Increase temporal resolution or reduce initial train/horizon.")
        )
      } else{
        div(style="padding: 6px; background: #f0f7ffff; font-size: 11px",
            div(strong("Estimated generated splits: "),n_splits),
            div(em("Formula: floor((temporal blocks - initial train - gap - horizon) / step) + 1.")),
            if(n_skipped>0) div(em(paste0(n_skipped," origin(s) with fewer past blocks than the rolling train blocks are skipped."))),
            if(length(horizons())>1) div(em(paste0("Horizons ",paste(horizons(),collapse=", ")," share these splits (largest horizon = ",horizon_blocks,").")))
        )
      }
    })

    build_temporal_scheme_rows<-reactive({
      req(input$validation_type)
      k_time<-max(2L,scalar_int_or(effective_k_time(),2L))

      if(identical(input$validation_type,"time_block_cv")){
        rows<-lapply(seq_len(k_time),function(i){
          row<-rep("train",k_time)
          row[i]<-"test"
          row
        })
        return(list(
          title="Leave-one-time-block-out CV",
          subtitle=paste0("Temporal blocks = ",k_time,". Each origin tests one block and trains with all other blocks."),
          rows=rows,
          n_blocks=k_time
        ))
      }

      initial_train_blocks<-max(1L,scalar_int_or(input$initial_train_blocks,1L))
      horizon_blocks<-max_horizon()
      gap<-gap_blocks()
      step_blocks<-max(1L,scalar_int_or(input$step_blocks,1L))
      if(initial_train_blocks+gap+horizon_blocks>k_time){
        return(list(
          title="Prequential temporal CV",
          subtitle="Current settings do not generate any split.",
          rows=list(rep("unused",k_time)),
          n_blocks=k_time
        ))
      }

      train_end_seq<-seq(from=initial_train_blocks,to=k_time-horizon_blocks-gap,by=step_blocks)
      rolling_train_blocks<-scalar_int_or(input$rolling_train_blocks,NA_integer_)
      if(identical(input$temporal_window,"rolling") && (is.null(rolling_train_blocks) || is.na(rolling_train_blocks) || rolling_train_blocks<1)){
        rolling_train_blocks<-initial_train_blocks
      }
      rows<-lapply(train_end_seq,function(train_end){
        row<-rep("unused",k_time)
        if(identical(input$temporal_window,"rolling")){
          train_start<-train_end-rolling_train_blocks+1L
          if(train_start<1L) return(NULL)
          train_blocks<-train_start:train_end
        } else{
          train_blocks<-seq_len(train_end)
        }
        test_blocks<-(train_end+gap+1L):(train_end+gap+horizon_blocks)
        row[train_blocks]<-"train"
        row[test_blocks]<-"test"
        row
      })
      rows<-Filter(Negate(is.null),rows)
      if(!length(rows)){
        return(list(
          title="Prequential temporal CV: rolling",
          subtitle="Current settings do not generate any split: the rolling train blocks exceed the available past blocks.",
          rows=list(rep("unused",k_time)),
          n_blocks=k_time
        ))
      }
      list(
        title=if(identical(input$temporal_window,"rolling")) "Prequential temporal CV: rolling" else "Prequential temporal CV: expanding",
        subtitle=paste0(
          "Temporal blocks = ",k_time,
          ", initial train = ",initial_train_blocks,
          ", horizon = ",paste(horizons(),collapse=", "),
          if(gap>0) paste0(", gap = ",gap) else "",
          ", step = ",step_blocks,
          if(identical(input$temporal_window,"rolling")) paste0(", rolling train = ",rolling_train_blocks) else ""
        ),
        rows=rows,
        n_blocks=k_time
      )
    })

    temporal_scheme_plot_height<-reactive({
      scheme<-build_temporal_scheme_rows()
      n_rows<-length(scheme$rows)
      max(300L,min(1600L,220L+(28L*n_rows)))
    })

    output$temporal_scheme_plot_ui<-renderUI({
      plot_type<-input$temporal_scheme_plot_type
      if(is.null(plot_type)){
        plot_type<-"static"
      }
      if(identical(plot_type,"plotly")){
        plotly::plotlyOutput(ns("temporal_scheme_plotly"),height="430px")
      } else{
        plotOutput(ns("temporal_scheme_plot"),height=paste0(temporal_scheme_plot_height(),"px"))
      }
    })

    output$temporal_scheme_plot<-renderPlot({
      scheme<-build_temporal_scheme_rows()
      rows<-scheme$rows
      n_blocks<-scheme$n_blocks
      n_rows<-length(rows)
      max_visible_rows<-n_rows
      rows_to_plot<-rows
      max_visible_blocks<-min(n_blocks,60L)
      rows_to_plot<-lapply(rows_to_plot,function(row) row[seq_len(max_visible_blocks)])

      par(mar=c(1,1,3,1),family="sans")
      plot.new()
      plot.window(xlim=c(0,1),ylim=c(0,1))
      text(0.06,0.96,scheme$title,adj=c(0,0.5),cex=1.15,font=2)
      text(0.06,0.91,scheme$subtitle,adj=c(0,0.5),cex=0.75,col="#333333")

      x0<-0.08
      x1<-0.94
      block_gap<-0.0015
      row_h<-min(0.055,0.62/max_visible_rows)
      row_gap<-min(0.025,0.24/max_visible_rows)
      start_y<-0.80
      block_w<-(x1-x0)/max_visible_blocks
      cols<-c(train="#0B88A8",test="#FF8A2A",unused="white")

      for(r in seq_along(rows_to_plot)){
        y_top<-start_y-(r-1)*(row_h+row_gap)
        y_bottom<-y_top-row_h
        text(0.04,(y_top+y_bottom)/2,paste0("O",r),cex=0.65,col="#555555")
        for(b in seq_len(max_visible_blocks)){
          state<-rows_to_plot[[r]][b]
          rect(
            x0+(b-1)*block_w+block_gap,y_bottom,
            x0+b*block_w-block_gap,y_top,
            col=cols[[state]],border="black",lwd=0.8
          )
        }
      }
      note_y<-0.13
      if(n_blocks>max_visible_blocks){
        text(0.5,note_y,paste0("Showing first ",max_visible_blocks," of ",n_blocks," temporal blocks"),cex=0.7,col="#555555")
      }
      label_y<-start_y+0.035
      label_every<-max(1L,ceiling(max_visible_blocks/12))
      for(b in seq_len(max_visible_blocks)){
        if(b%%label_every==0 || b==1L || b==max_visible_blocks){
          text(x0+(b-0.5)*block_w,label_y,paste0("T",b),cex=0.55,col="#555555")
        }
      }

      ly<-0.055
      rect(0.27,ly,0.32,ly+0.045,col=cols[["train"]],border="black")
      text(0.335,ly+0.022,"Train",adj=c(0,0.5),cex=0.8)
      rect(0.46,ly,0.51,ly+0.045,col=cols[["test"]],border="black")
      text(0.525,ly+0.022,"Test",adj=c(0,0.5),cex=0.8)
      rect(0.63,ly,0.68,ly+0.045,col=cols[["unused"]],border="black")
      text(0.695,ly+0.022,"Not used",adj=c(0,0.5),cex=0.8)
    },height=function(){temporal_scheme_plot_height()})

    output$temporal_scheme_plotly<-plotly::renderPlotly({
      scheme<-build_temporal_scheme_rows()
      rows<-scheme$rows
      n_blocks<-scheme$n_blocks
      n_rows<-length(rows)
      state_levels<-c(unused=0,train=1,test=2)
      z<-do.call(rbind,lapply(rows,function(row){
        unname(state_levels[row])
      }))
      y_labels<-paste0("O",seq_len(n_rows))
      x_vals<-seq_len(n_blocks)
      hover_text<-matrix("",nrow=n_rows,ncol=n_blocks)
      for(r in seq_len(n_rows)){
        hover_text[r,]<-paste0(
          "Origin: ",y_labels[r],
          "<br>Temporal block: T",x_vals,
          "<br>Status: ",rows[[r]]
        )
      }
      p<-plotly::plot_ly(
        x=x_vals,
        y=y_labels,
        z=z,
        text=hover_text,
        type="heatmap",
        zmin=0,
        zmax=2,
        hoverinfo="text",
        xgap=2,
        ygap=7,
        colorscale=list(
          list(0,"#f7f7f7"),
          list(0.333,"#f7f7f7"),
          list(0.334,"#0B88A8"),
          list(0.666,"#0B88A8"),
          list(0.667,"#FF8A2A"),
          list(1,"#FF8A2A")
        ),
        showscale=FALSE
      )
      p<-plotly::layout(
        p,
        title=list(text=paste0(scheme$title,"<br><sup>",scheme$subtitle,"</sup>"),x=0),
        xaxis=list(title="Temporal block",tickmode="auto",nticks=12,fixedrange=FALSE,showgrid=FALSE,zeroline=FALSE),
        yaxis=list(title="Origin",autorange="reversed",fixedrange=FALSE,showgrid=FALSE,zeroline=FALSE),
        dragmode="pan",
        plot_bgcolor="#ffffff",
        paper_bgcolor="#ffffff",
        margin=list(l=55,r=15,t=75,b=45)
      )
      plotly::config(p,scrollZoom=TRUE,displaylogo=FALSE)
    })

    output$time_var_out<-renderUI({
      vals$cv_window_open  # drawn again when a validation window is opened (with the current inputs)
      args<-vals$trainSL_args
      req(args$x_train)
      data_x<-vals$saved_data[[args$data_x]]
      time_source<-input$time_source
      if(is.null(time_source)){
        time_source<-"numeric"
      }
      choices<-if(identical(time_source,"time")){
        time_attr<-attr(data_x,"time")
        if(is.null(time_attr)){
          character(0)
        } else{
          colnames(time_attr)
        }
      } else{
        colnames(args$x_train)
      }
      if(length(choices)==0){
        return(
          div(style="padding: 8px; background: #fff8dbff; font-size: 12px",
              em("No temporal column is available in the selected source.")
          )
        )
      }
      # Temporal-Attribute: a full date by default (a part of the date such as Day is not chronological)
      selected<-if(identical(time_source,"time")&&!isTRUE(vals$cur_cvt_time_var%in%choices)){
        default_time_col(attr(data_x,"time"))
      } else{
        get_selected_from_choices(vals$cur_cvt_time_var, choices)
      }
      div(
        pickerInput_fromtop(
          ns("time_var"),
          span("Time variable:",tipright("Column that defines temporal order or temporal groups.")),
          choices = choices,
          selected = selected,
          options=shinyWidgets::pickerOptions(liveSearch = TRUE, windowPadding="top")
        ),
        uiOutput(ns("time_var_check"))
      )
    })

    output$time_var_check<-renderUI({
      req(identical(input$time_source,"time"))
      req(input$time_var)
      args<-vals$trainSL_args
      req(args$data_x)
      msg<-time_col_warning(attr(vals$saved_data[[args$data_x]],"time"),input$time_var,
                            consequence="the temporal blocks would put together unrelated dates and 'past' and 'future' would not follow the calendar (with a date, blocks of a month or a year come from the block unit and width)")
      if(is.null(msg)) return(NULL)
      div(style="padding: 6px 8px; margin-bottom: 8px; background: #fde2e1; border-left: 4px solid #b42318; font-size: 12px; color: #7a271a",
          icon("triangle-exclamation"),strong(" Time variable: "),msg)
    })

    observeEvent(input$time_var,{
      vals$cur_cvt_time_var<-input$time_var
    })
    observeEvent(input$time_source,{
      vals$cur_cvt_time_source<-input$time_source
      vals$cur_cvt_time_var<-NULL
    })

    build_temporal_df<-reactive({
      args<-vals$trainSL_args
      req(args$x_train)
      req(args$y_train)
      req(input$time_var)
      req(input$time_source)
      data_x<-vals$saved_data[[args$data_x]]
      coords<-attr(data_x,"coords")
      row_ids<-rownames(args$x_train)
      has_coords<-!is.null(coords) &&
        (is.data.frame(coords) || is.matrix(coords)) &&
        ncol(coords)>=2 &&
        !is.null(rownames(coords)) &&
        all(row_ids%in%rownames(coords))
      if(has_coords){
        coords<-coords[row_ids,,drop=FALSE]
        coords_source<-"real"
      } else{
        coords<-data.frame(
          Lon = seq_along(row_ids),
          Lat = rep(0,length(row_ids))
        )
        coords_source<-"auxiliary"
      }
      tempo<-get_temporal_vector()
      if(isTRUE(using_factor_blocks())){
        tempo<-as.integer(factor_block_ids())
      } else if(isTRUE(using_fixed_time_blocks())){
        tempo<-make_fixed_time_blocks(tempo,input$time_block_unit,input$time_block_width)
      } else if (exists(".stcv_normalize_time_vector", mode = "function", inherits = TRUE)) {
        tempo <- .stcv_normalize_time_vector(tempo)
      } else if (is.factor(tempo)) {
        tempo <- as.integer(tempo)
      }
      df<-data.frame(
        Lon = coords[,1],
        Lat = coords[,2],
        Tempo = tempo,
        .response = args$y_train[,1],
        .coords_source = coords_source
      )
      df
    })

    clean_temporal_splits_df<-function(stcv){
      tab<-stcv$splits_df
      if(is.null(tab)){
        return(data.frame())
      }
      spatial_cols<-grep("spatial|fold_sp|spat",names(tab),value=TRUE,ignore.case=TRUE)
      keep_cols<-setdiff(names(tab),spatial_cols)
      tab[,keep_cols,drop=FALSE]
    }

    empty_temporal_result<-function(message="No temporal CV scheme has been created yet. Adjust the parameters and click Create temporal CV scheme."){
      div(style="padding: 10px; font-size: 12px; color: #555555;",
          em(message))
    }

    reset_temporal_scheme<-function(mark_dirty=TRUE){
      vals$cvt<-NULL
      vals$cvt_temporal_splits<-NULL
      output$cvt_result<-renderUI({
        empty_temporal_result()
      })
      if(mark_dirty){
        shinyjs::addClass("run_temporal_cv_btn","save_changes")
      }
    }

    output$cvt_result<-renderUI({
      empty_temporal_result()
    })
    # scheme cleared elsewhere (training setup changed): ask for a new one
    observeEvent(vals$cvt,ignoreNULL=FALSE,ignoreInit=TRUE,{
      if(is.null(vals$cvt)){
        shinyjs::addClass("run_temporal_cv_btn","save_changes")
      }
    })

    observeEvent(list(
      input$time_source,
      input$time_var,
      input$validation_type,
      input$k_time,
      input$time_block_size,
      input$time_block_mode,
      input$time_block_width,
      input$time_block_unit,
      input$time_block_col,
      input$initial_train_blocks,
      input$horizon_blocks,
      input$gap_blocks,
      input$step_blocks,
      input$temporal_window,
      input$rolling_train_blocks,
      input$horizon_eval,
      input$exo_mode,
      input$known_vars
    ),{
      reset_temporal_scheme(mark_dirty=TRUE)
    },ignoreInit = TRUE)

    observeEvent(input$down_cvt_scheme_tab,ignoreInit = TRUE,{
      req(vals$cvt_temporal_splits)
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-"temporal_cv_scheme"
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Download Temporal CV Scheme",data=vals$cvt_temporal_splits, name=name)
    })

    observeEvent(input$run_temporal_cv,{
      req(input$validation_type)
      vals$cvt_temporal_splits<-NULL
      time_block_size<-suppressWarnings(as.numeric(input$time_block_size))
      block_size<-if(isTRUE(using_fixed_time_blocks()) || isTRUE(using_factor_blocks()) || length(time_block_size)==0 || !is.finite(time_block_size[1]) || is.na(time_block_size[1])) NULL else time_block_size[1]
      rolling_blocks<-scalar_int_or(input$rolling_train_blocks,NA_integer_)
      if(is.na(rolling_blocks)) rolling_blocks<-NULL
      res<-tryCatch({
        temporal_df<-build_temporal_df()
        cv_args<-list(
          df = temporal_df,
          spattime_names = c("Lon","Lat","Tempo"),
          response = ".response",
          validation_type = input$validation_type,
          k_time = effective_k_time(),
          time_block_size = block_size,
          verbose = FALSE
        )
        if(identical(input$validation_type,"time_block_prequential")){
          cv_args$initial_train_blocks<-input$initial_train_blocks
          cv_args$horizon_blocks<-max_horizon()
          cv_args$gap_blocks<-gap_blocks()
          cv_args$step_blocks<-input$step_blocks
          cv_args$temporal_window<-input$temporal_window
          cv_args$rolling_train_blocks<-rolling_blocks
        }
        cv_obj<-do.call(make_st_validation,cv_args)
        if(!".coords_source"%in%names(cv_obj$data)){
          cv_obj$data$.coords_source<-temporal_df$.coords_source[cv_obj$data$.rowid_original]
        }
        caret_folds<-stcv_to_caret(cv_obj)
        attr(caret_folds,"params")<-list(
          validation_type = input$validation_type,
          time_source = input$time_source,
          time_var = input$time_var,
          k_time = effective_k_time(),
          time_block_size = block_size,
          time_block_mode = if(isTRUE(using_factor_blocks())) "factor" else if(isTRUE(using_fixed_time_blocks())) "fixed" else "observed",
          time_block_col = if(isTRUE(using_factor_blocks())) input$time_block_col else NULL,
          time_block_width = if(isTRUE(using_fixed_time_blocks())) input$time_block_width else NA,
          time_block_unit = if(isTRUE(using_fixed_time_blocks())) input$time_block_unit else NA,
          initial_train_blocks = if(identical(input$validation_type,"time_block_prequential")) input$initial_train_blocks else NA,
          horizon_blocks = if(identical(input$validation_type,"time_block_prequential")) max_horizon() else NA,
          horizons = if(identical(input$validation_type,"time_block_prequential")) horizons() else NULL,
          horizon_map = if(identical(input$validation_type,"time_block_prequential")) make_horizon_map(caret_folds) else NULL,
          gap_blocks = if(identical(input$validation_type,"time_block_prequential")) gap_blocks() else 0L,
          step_blocks = if(identical(input$validation_type,"time_block_prequential")) input$step_blocks else NA,
          temporal_window = if(identical(input$validation_type,"time_block_prequential")) input$temporal_window else NA,
          rolling_train_blocks = if(identical(input$validation_type,"time_block_prequential")) rolling_blocks else NA,
          horizon_eval = if(isTRUE(use_recursive())) "recursive" else "observed",
          exo_mode = if(isTRUE(use_recursive())) (input$exo_mode%||%"last") else NA,
          known_vars = if(isTRUE(use_recursive())&&identical(input$exo_mode%||%"last","last")) input$known_vars else NULL,
          leak = if(identical(input$validation_type,"time_block_prequential")) list(h_valid=tryCatch(valid_horizon(),error=function(e) Inf),steps_per_block=time_ctx()$steps_per_block) else NULL,
          stcv = cv_obj
        )
        attr(caret_folds,"setup")<-sl_setup_signature(vals$trainSL_args)
        vals$cvt<-caret_folds
        cv_obj
      }, error=function(e)e)
      if(inherits(res,"error")){
        vals$cvt<-NULL
        vals$cvt_temporal_splits<-NULL
        shinyjs::addClass("run_temporal_cv_btn","save_changes")
        output$cvt_result<-renderUI({
          div(class="alert alert-danger",role="alert",
              icon("triangle-exclamation"),
              strong("Temporal CV could not be created: "),
              conditionMessage(res))
        })
        shiny::showNotification(
          paste0("Temporal CV could not be created: ", conditionMessage(res)),
          type = "error"
        )
        return(NULL)
      }
      shinyjs::removeClass("run_temporal_cv_btn","save_changes")
      lk<-tryCatch(leakage(),error=function(e) NULL)
      if(length(lk$critical)) shiny::showNotification("Temporal CV created, but the leakage check found data leakage: see the Leakage check above the Create button.",type="warning",duration=10)
      output$cvt_result<-renderUI({
        if(is.null(vals$cvt)){
          return(empty_temporal_result())
        }
        params<-attr(vals$cvt,"params")
        if(is.null(params) || is.null(params$stcv)){
          return(empty_temporal_result())
        }
        stcv<-params$stcv
        tab<-clean_temporal_splits_df(stcv)
        vals$cvt_temporal_splits<-tab
        has_real_coords<-".coords_source"%in%names(stcv$data) &&
          any(as.character(stcv$data$.coords_source)=="real",na.rm=TRUE)
        plot_checker<-if(has_real_coords){
          div(
            style="border-top: 1px solid #dddddd; margin-top: 10px; padding-top: 8px;",
            strong("Check temporal fold"),
            div(
              style="display: flex; gap: 8px; align-items: flex-end; flex-wrap: wrap;",
              div(style="min-width: 150px; flex: 1;",
                  pickerInput_fromtop(
                    ns("cvt_plot_split_id"),
                    span("Fold:",tipright("Select the temporal split that will be shown in the validation plot.")),
                    choices = setNames(tab$split_id,paste0(tab$split_label," | ",tab$time_test_block)),
                    selected = tab$split_id[1]
                  )
              ),
              div(style="min-width: 120px;",
                  pickerInput_fromtop(
                    ns("cvt_plot_type"),
                    span("Plot type:",tipright("Simplified draws a compact validation scheme. Real uses the original spatial coordinates.")),
                    choices = c("Simplified" = "simplified", "Real data" = "real"),
                    selected = "simplified"
                  )
              ),
              actionButton(ns("run_cvt_fold_plot"),"Create plot",icon=icon("chart-line"),class="btn-primary")
            ),
            plotly::plotlyOutput(ns("cvt_fold_plot"),height="360px")
          )
        } else{
          div(style="border-top: 1px solid #dddddd; margin-top: 10px; padding-top: 8px; font-size: 12px; color: #555555;",
              em("No spatial coordinates were found for this Datalist. Use the temporal scheme preview in Parameters to inspect the folds."))
        }
        div(
          cv_scheme_kept_note(),
          div(style="background: #dbf4ffff; padding: 10px; font-size: 12px",
              div(strong("Temporal CV scheme:")),
              div(strong("Scheme:"),params$validation_type),
              div(strong("Time source:"),params$time_source),
              div(strong("Time variable:"),params$time_var),
              div(strong("Temporal blocks:"),stcv$meta$n_time_blocks),
              if(!is.null(params$time_block_mode)) div(strong("Block definition:"),stcv_block_definition(params)),
              if(length(params$horizons)) div(strong("Horizon blocks:"),paste(params$horizons,collapse=", ")),
              if(isTRUE(params$gap_blocks>0)) div(strong("Gap blocks:"),params$gap_blocks),
              div(strong("Generated splits:"),length(vals$cvt$index))
          ),
          # the blocks of this scheme can be reused by other models (Blocks from Factor-Attribute)
          if(!identical(params$time_block_mode,"factor"))
            div(style="display: flex; gap: 6px; align-items: flex-end; flex-wrap: wrap; padding-top: 8px",
                textInput(ns("cvt_block_prefix"),span("Column prefix",tipright("Prefix of the Factor-Attribute column (prefix_block) that stores the temporal block of each training observation. Other models (other algorithms, or another Y) can reuse these blocks with 'Temporal block definition: Blocks from Factor-Attribute'; with the same scheme options they get the same splits.")),value="tcv",width="140px"),
                div(style="margin-bottom: 15px",actionButton(ns("cvt_save_blocks"),span(icon("fas fa-save"),"Save blocks to Factor-Attribute"),style="font-size: 12px"))),
          div(class="half-drop-inline",style="padding-top: 8px; overflow-x: auto",
              fixed_dt(tab,pageLength = 10,dom="ltp",round=NULL,scrollY = "160px",scrollX = "300px",
                       extensions = c("FixedHeader"))),
          plot_checker
        )
      })
    })

    observeEvent(input$cvt_save_blocks,{
      req(vals$cvt)
      saved_cols(stcv_save_blocks_observer(vals,attr(vals$cvt,"params")$stcv,input$cvt_block_prefix,"tcv",spatial=FALSE))
    })

    observeEvent(input$run_cvt_fold_plot,{
      req(vals$cvt)
      req(input$cvt_plot_split_id)
      req(input$cvt_plot_type)
      params<-attr(vals$cvt,"params")
      stcv<-params$stcv
      split_id<-as.integer(input$cvt_plot_split_id)
      plot_type<-input$cvt_plot_type
      output$cvt_fold_plot<-plotly::renderPlotly({
        plot_folds(
          stcv,
          split_id = split_id,
          type = plot_type,
          title = paste0("Temporal fold ",input$cvt_plot_split_id),
          verbose = FALSE
        )
      })
    })

    return(NULL)
  })
}
# The checkerboard selection always gives two folds (blocks in two alternating colours, see
# cv_spatial2): while it is selected the folds input is fixed at 2 and disabled, with a note
cv_folds_input<-function(ns,id,value,selection){
  checker<-isTRUE(selection=="checkerboard")
  inp<-numericInput(ns(id),"N\u00ba Folds",value=if(checker) 2 else value)
  div(
    if(checker) shinyjs::disabled(inp) else inp,
    div(id=ns(paste0(id,"_checker")),style=paste0("margin: -10px 0 10px 0; font-size: 12px; color: #555;",if(!checker) " display: none;"),
        em("The checkerboard always gives 2 folds (blocks in two alternating colours). Use the systematic or random selection for more folds."))
  )
}
# lines describing a spatial CV scheme (blocks created in iMESc, or folds read from the Factor-Attribute)
cvsp_info_lines<-function(k,size,hexagon,selection,repeats,source=NULL){
  tagList(
    div(strong("N\u00ba Folds:"),k),
    if(length(source)){
      div(strong("Folds from:"),paste0("Factor-Attribute (",paste(source,collapse=", "),")"))
    } else {
      tagList(
        div(strong("Block size:"),size,"meters"),
        div(strong("Hexagon:"),hexagon),
        div(strong("Selection:"),selection)
      )
    },
    div(strong("Repeats:"),repeats)
  )
}
# note in the Result of the validation windows: the scheme is kept when the window is closed
cv_scheme_kept_note<-function(){
  div(style="background: #e3f4e4; border-left: 4px solid #2f6f3e; padding: 6px 8px; margin-bottom: 8px; font-size: 12px; color: #1e4d2b",
      icon("circle-check"),strong(" Scheme ready: "),
      "it will be used for training. Closing this window keeps it; it is discarded only when its parameters or the training data change.")
}
# When a validation window is closed, the browser keeps the last HTML of its outputs and puts it
# back when the window opens again: the pickers drawn by renderUI came back with the value they had
# when they were drawn (not the current one) and sent it, discarding the scheme. The cached HTML of
# these outputs is dropped when the window closes, so the server draws them again with the
# current inputs (they depend on vals$cv_window_open)
cv_window_script<-function(){
  tags$script(HTML("$(document).off('hide.bs.modal.imescCv').on('hide.bs.modal.imescCv',function(e){var ids=['time_block_mode_out','temporal_block_controls','horizon_eval_out','time_var_out','spatial_source_out','st_block_col_out','spatial_cv_tab1','spatial_cv_tab2'];$(e.target).find('.shiny-html-output').each(function(){var id=this.id;if(ids.some(function(s){return id.slice(-s.length-1)==='-'+s;})&&window.Shiny&&Shiny.shinyapp&&Shiny.shinyapp.$values){delete Shiny.shinyapp.$values[id];}});});"))
}
# value of an input of a validation window when it is opened again (the last one used), else the default
cv_cur<-function(cur,name,default){
  v<-cur[[name]]
  if(is.null(v)) default else v
}
# how the temporal blocks of a temporal or spatiotemporal scheme were defined
stcv_block_definition<-function(params){
  switch(as.character(params$time_block_mode)[1],
         fixed=paste(params$time_block_width,params$time_block_unit),
         factor=paste0("Factor-Attribute (",paste(params$time_block_col,collapse=", "),")"),
         "observed time levels")
}
# saves the temporal blocks (and the spatial folds) of a scheme in the Factor-Attribute of X
stcv_save_blocks_observer<-function(vals,stcv,prefix,default_prefix,spatial=FALSE){
  args<-vals$trainSL_args
  dx<-args$data_x
  req(isTRUE(dx%in%names(vals$saved_data)),!is.null(stcv))
  data<-vals$saved_data[[dx]]
  fac<-attr(data,"factors")
  prefix<-gsub("[^A-Za-z0-9_.]","_",trimws(as.character(prefix)))
  if(!length(prefix)||!nzchar(prefix)) prefix<-default_prefix
  res<-tryCatch({
    cols<-stcv_blocks_to_factors(stcv,rownames(args$x_train),prefix,existing=colnames(fac),spatial=spatial)
    list(cols=cols,factors=cvsp_add_fold_columns(fac,cols,rownames(data)))
  },error=function(e) e)
  if(inherits(res,"error")){
    showNotification(paste("The blocks could not be saved:",conditionMessage(res)),type="error",duration=8)
    return(NULL)
  }
  attr(vals$saved_data[[dx]],"factors")<-res$factors
  showNotification(paste0("Saved in the Factor-Attribute of '",dx,"': ",paste(colnames(res$cols),collapse=", "),
                          ". Other models can use them with 'Blocks from Factor-Attribute'",
                          if(spatial) " and 'Spatial folds from Factor-Attribute'" else "",
                          " and the same scheme parameters."),type="message",duration=10)
  colnames(res$cols)
}
# column selected in a picker of Factor-Attribute columns: the one just saved, else the current
# one, else the first matching 'pattern'
stcv_pick_col<-function(cols,saved,current,pattern){
  if(length(saved)&&any(saved%in%cols)) return(saved[saved%in%cols][1])
  if(length(current)&&current[1]%in%cols) return(current[1])
  c(grep(pattern,cols,value=TRUE),cols)[1]
}
cvsp_scheme_info<-function(scheme){
  cvsp_info_lines(scheme[[1]]$k,scheme[[1]]$size,attr(scheme,"hexagon"),attr(scheme,"selection"),length(scheme),attr(scheme,"source"))
}
cv_folds_checker_observer<-function(input,session,sel_id,k_id){
  k_before<-reactiveVal(NULL)
  observeEvent(input[[sel_id]],{
    checker<-isTRUE(input[[sel_id]]=="checkerboard")
    if(checker){
      if(isTRUE(input[[k_id]]!=2)) k_before(input[[k_id]])
      updateNumericInput(session,k_id,value=2)
      shinyjs::disable(k_id)
    } else {
      shinyjs::enable(k_id)
      if(!is.null(k_before())){
        updateNumericInput(session,k_id,value=k_before())
        k_before(NULL)
      }
    }
    shinyjs::toggle(paste0(k_id,"_checker"),condition=checker)
  })
}
spatial_size_evaluation<-list()
spatial_size_evaluation$ui<-function(id,cvsp_params){
  ns<-NS(id)
  div(
    column(5,class="mp0",
           box_caret(ns("cvsp_sizeeval_out"),
                     title="Parameters",
                     div(
                       cv_folds_input(ns,"cvsp_k2",cvsp_params$k2,cvsp_params$selection2),
                       numericInput(ns("cvsp_repeats2"), "Repeats",value=cvsp_params$repeats2 ),
                       numericInput(ns("cvsp_n_sizes"),span("Number of sizes:",tipright("Number of candidate block sizes to test between the minimum and maximum values. For example, 5 will test five different block sizes.")),value=cvsp_params$n_sizes,min=2,step=1),
                       numericInput(ns("cvsp_size_min"),span("Minimum size:",tipright("Minimum block size to be tested, in metres. Leave empty to let the tool define this value automatically based on the estimated spatial autocorrelation range and study area extent.")),value=cvsp_params$size_min),
                       numericInput(ns("cvsp_size_max"),span("Maximum size:",tipright("Maximum block size to be tested, in metres. Leave empty to let the tool define the largest feasible value based on the number of folds and the approximate number of available spatial blocks.")),value=cvsp_params$size_max),
                       numericInput(ns("cvsp_range_mult_min"),span("Range multiplier min:",tipright("Lower multiplier applied to the estimated spatial autocorrelation range to define the minimum candidate block size. For example, 0.25 tests block sizes starting at 25% of the estimated range.")),value=cvsp_params$range_mult_min,min=0,step=0.05),
                       numericInput(ns("cvsp_range_mult_max"),span("Range multiplier max:",tipright("Upper multiplier applied to the estimated spatial autocorrelation range to define the maximum candidate block size. For example, 1.25 allows testing block sizes up to 125% of the estimated range, when feasible.")),value=cvsp_params$range_mult_max,min=0,step=0.05),
                       numericInput(ns("cvsp_min_blocks_per_fold"),span("Minimum blocks per fold:",tipright("Minimum approximate number of spatial blocks expected per fold. Higher values make the folds more stable, but may force the tool to use smaller block sizes.")),value=cvsp_params$min_blocks_per_fold,min=1,step=1),
                       pickerInput_fromtop(ns("cvsp_selection2"),span("Selection",tipright("Type of assignment of blocks into folds. Can be random, systematic, or checkerboard. The checkerboard always gives 2 folds and does not work with hexagonal spatial blocks.")),c("random","systematic","checkerboard"),selected=cvsp_params$selection2),
                       checkboxInput(ns("cvsp_hexagon2"),span("Hexagonal spatial blocks"),value=cvsp_params$hexagon2),
                       numericInput(ns("cvsp_group2"),span("Groups:",tiphelp("For regression, this defines the number of quantile-based groups used during resampling. The sample is split into groups based on percentiles, and sampling is performed within these groups. This helps preserve the distribution of the response variable across folds.")),value=cvsp_params$group2,min=2,step=1),
                       numericInput(ns("cvsp_iteration2"),span("Iterations:",tipright("Number of random allocation attempts used to find a suitable fold distribution. Larger values may improve fold balance, but increase computation time.")),value=cvsp_params$iteration2,min=1,step=1),
                       numericInput(ns("cvsp_seed2"),span("Seed:",tipright("Random seed used to make the size evaluation reproducible (default 123). Leave it empty for a random seed: the allocation of the blocks to the folds, and so the Best Block Size, may then change between runs.")),value=cvsp_params$seed2,step=1),
                       div(align="right",actionButton(ns("run_size_eval"),"Run size evaluation",class="btn-primary"))
                     )
           )),
    column(7,class="mp0",
           box_caret(ns("cvsp_sizeeval_plot"),
                     title="Result",
                     button_title=actionLink(ns("down_cvsp_sizeeval"),"Download plot",icon("download")),
                     div(
                       style="flex: 1 1 0; min-width: 0; overflow: hidden;",
                       DT::DTOutput(ns("cvsp_sizeeval_summary"),width="100%"),
                       uiOutput(ns("cvsp_sizeeval_out"))
                     )
           ))
  )
}
spatial_size_evaluation$server<-function(id,vals,cvsp_params,result_cvsp_sizeeval,
                                         best_cvspatial,cvsp_scheme,get_sfdata,y_is_numeric,
                                         apply_label="Use this scheme",
                                         apply_mode="scheme",
                                         on_apply=NULL){
  moduleServer(id,function(input,output,session){
    observe({
      if(!is.null(input$cvsp_k2)) cvsp_params$k2<-input$cvsp_k2
      if(!is.null(input$cvsp_repeats2)) cvsp_params$repeats2<-input$cvsp_repeats2
      if(!is.null(input$cvsp_n_sizes)) cvsp_params$n_sizes<-input$cvsp_n_sizes
      if(!is.null(input$cvsp_size_min)) cvsp_params$size_min<-input$cvsp_size_min
      if(!is.null(input$cvsp_size_max)) cvsp_params$size_max<-input$cvsp_size_max
      if(!is.null(input$cvsp_range_mult_min)) cvsp_params$range_mult_min<-input$cvsp_range_mult_min
      if(!is.null(input$cvsp_range_mult_max)) cvsp_params$range_mult_max<-input$cvsp_range_mult_max
      if(!is.null(input$cvsp_min_blocks_per_fold)) cvsp_params$min_blocks_per_fold<-input$cvsp_min_blocks_per_fold
      if(!is.null(input$cvsp_selection2)) cvsp_params$selection2<-input$cvsp_selection2
      if(!is.null(input$cvsp_hexagon2)) cvsp_params$hexagon2<-input$cvsp_hexagon2
      if(!is.null(input$cvsp_group2)) cvsp_params$group2<-input$cvsp_group2
      if(!is.null(input$cvsp_iteration2)) cvsp_params$iteration2<-input$cvsp_iteration2
      if(!is.null(input$cvsp_seed2)) cvsp_params$seed2<-input$cvsp_seed2
    })
    cv_folds_checker_observer(input,session,"cvsp_selection2","cvsp_k2")

    observe({
      shinyjs::toggle("cvsp_group2",condition=isTRUE(y_is_numeric()))
      shinyjs::toggle("cvsp_iteration2",condition=input$cvsp_selection2=="random")
    })

    observeEvent(input$cvsp_selection2,{
      if(input$cvsp_selection2%in%c("checkerboard","predefined")){
        updateCheckboxInput(session,"cvsp_hexagon2",value=FALSE)
      }
    })

    observeEvent(input$down_cvsp_sizeeval,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic<-vals$cvsp_plot02
      callModule(module_server_figs,"downfigs",vals=vals,generic=generic,message="Size evaluation plot",name_c="size_evaluation")
    })

    output$cvsp_sizeeval_summary<-DT::renderDT({
      req(!is.null(result_cvsp_sizeeval()$summary))
      summ<-result_cvsp_sizeeval()$summary
      # the warning and error texts wrap inside a wider column instead of being clipped
      # (targets: the row names are column 0)
      wrap_cols<-which(colnames(summ)%in%c("warning","error"))
      wrap_defs<-lapply(wrap_cols,function(i) list(
        targets=i,width="320px",
        render=DT::JS("function(data,type){if(type==='display'&&data!==null&&data!==''){return '<div style=\"white-space: normal; min-width: 320px; line-height: 1.2;\">'+data+'</div>';}return data;}")
      ))
      DT::datatable(
        summ,
        extensions=c("FixedColumns"),
        rownames=TRUE,
        class="nowrap compact",
        width="100%",
        options=list(
          dom="t",paging=FALSE,info=FALSE,ordering=TRUE,autoWidth=FALSE,
          scrollX=TRUE,scrollY="160px",scrollCollapse=TRUE,
          fixedColumns=list(leftColumns=2,rightColumns=0),
          columnDefs=c(list(list(width="70px",targets=0),list(width="90px",targets=1),list(width="90px",targets=2)),wrap_defs)
        ),
        callback=DT::JS(
          "setTimeout(function(){",
          "  table.columns.adjust().draw(false);",
          "  if (table.fixedColumns && typeof table.fixedColumns().relayout === 'function') {",
          "    table.fixedColumns().relayout();",
          "  }",
          "}, 300);"
        )
      )
    })

    output$cvsp_sizeeval_out<-renderUI({
      req(result_cvsp_sizeeval())
      wars<-attr(result_cvsp_sizeeval(),"warnings")
      errs<-attr(result_cvsp_sizeeval(),"errors")
      div(
        style="padding-top: 10px",
        if(length(result_cvsp_sizeeval())>0) div(strong("Best Block Size: "),result_cvsp_sizeeval()$best_result$size,em("meters")),
        if(length(result_cvsp_sizeeval())>0){
          seed_used<-result_cvsp_sizeeval()$seed
          div(style="font-size: 12px; color: #555",
              if(length(seed_used)&&!is.na(seed_used)){
                paste0("Seed: ",seed_used," (the same inputs give the same result).")
              } else{
                "Seed: none (random). The Best Block Size may change between runs; enter a seed to make it reproducible."
              })
        },
        if(!is.null(wars)) div(class="alert_warning",style="padding: 2px",lapply(wars,div)),
        if(!is.null(errs)) div(class="alert alert-danger",role="alert",icon("triangle-exclamation"),lapply(errs,div)),
        if(length(result_cvsp_sizeeval())>0){
          div(
            h4(strong("Spatial Block Scheme Summary:")),
            div(style="display: flex; gap: 40px",
                div(style="background: #dbf4ffff; padding: 10px; font-size: 12px",
                    div(strong("N\u00ba Folds:"),result_cvsp_sizeeval()$best_cv$k),
                    div(strong("Suggested size:"),result_cvsp_sizeeval()$best_result$size,"meters"),
                    div(strong("Hexagon:"),result_cvsp_sizeeval()$best_result$hexagon),
                    div(strong("Selection:"),result_cvsp_sizeeval()$best_result$selection),
                    div(pickerInput(session$ns("cvsp_showrepeat2"),"Show Repeat:",names(result_cvsp_sizeeval()$best_cv_list)))
                )

            ),
            div(align="center",style="padding-top: 20px",actionButton(session$ns("use_this_cvsp"),apply_label),class="save_changes"),
            uiOutput(session$ns("cvsp_evalplot"))
          )
        }
      )
    })

    observeEvent(result_cvsp_sizeeval(),{
      req(!is.null(result_cvsp_sizeeval()$best_result$size))
      best_cvspatial(result_cvsp_sizeeval()$best_cv_list)
    })

    observeEvent(input$use_this_cvsp,{
      req(result_cvsp_sizeeval())
      if(identical(apply_mode,"cellsize")){
        req(!is.null(result_cvsp_sizeeval()$best_result$size))
        if(is.function(on_apply)){
          on_apply(result_cvsp_sizeeval()$best_result$size,result_cvsp_sizeeval())
        }
      } else{
        best<-best_cvspatial()
        req(length(best)>0)
        attr(best,"hexagon")<-result_cvsp_sizeeval()$best_result$hexagon
        attr(best,"selection")<-result_cvsp_sizeeval()$best_result$selection
        cvsp_scheme(best)
        removeModal()
      }
    })

    observeEvent(input$run_size_eval,{
      # empty boxes (NA) would make seq()/if() fail inside the size evaluation
      if(!isTRUE(input$cvsp_k2>=2)||!isTRUE(input$cvsp_n_sizes>=1)||!isTRUE(input$cvsp_repeats2>=1)||(isTRUE(is.na(input$cvsp_group2)))){
        showNotification("Fill in the number of folds (2 or more), the number of sizes, the repeats and the groups.",type="error")
        return()
      }
      sf_dat<-tryCatch(get_sfdata(),error=function(e){
        if(nzchar(conditionMessage(e))) showNotification(conditionMessage(e),type="error",duration=8)
        NULL
      })
      req(sf_dat)
      cvsp_size_min<-if(is.na(input$cvsp_size_min)) NULL else input$cvsp_size_min
      cvsp_size_max<-if(is.na(input$cvsp_size_max)) NULL else input$cvsp_size_max
      seed<-input$cvsp_seed2
      if(is.na(seed)) seed<-NULL
      if(is.numeric(sf_dat$y)){
        y<-sf_dat$y
        if(anyNA(y)){
          showNotification("The response (Y) has missing values: remove them before creating the spatial CV scheme.",type="error")
          return()
        }
        # the spatial autocorrelation (range of the block sizes) is estimated on Y itself, not on
        # its quantile groups
        sf_dat$y_numeric<-y
        sf_dat$y<-cut(y,unique(quantile(y,probs=seq(0,1,length.out=input$cvsp_group2))),include.lowest=TRUE)
      }
      regression<-isTRUE(y_is_numeric())
      res_size<-tryCatch(size_evaluation(
        regression=regression,
        autocor_column=if(!is.null(sf_dat$y_numeric)) "y_numeric" else NULL,
        sf_dat=sf_dat,
        column="y",
        k=input$cvsp_k2,
        n_sizes=input$cvsp_n_sizes,
        size_min=cvsp_size_min,
        size_max=cvsp_size_max,
        range_multiplier=c(input$cvsp_range_mult_min,input$cvsp_range_mult_max),
        min_blocks_per_fold=input$cvsp_min_blocks_per_fold,
        selection=input$cvsp_selection2,
        iteration=input$cvsp_iteration2,
        hexagon=input$cvsp_hexagon2,
        seed=seed,
        repeats=input$cvsp_repeats2
      ),error=function(e){
        if(inherits(e,"shiny.silent.error")) stop(e)
        showNotification(paste("Size evaluation failed:",conditionMessage(e)),type="error",duration=10)
        NULL
      })
      req(res_size)
      result_cvsp_sizeeval(res_size)
    })

    output$cvsp_evalplot<-renderUI({
      div(
        renderPlot({
          vals$cvsp_plot02<-cv_plot2(best_cvspatial(),x=get_sfdata(),repeats=input$cvsp_showrepeat2)
          vals$cvsp_plot02
        }),
        DT::renderDT({
          DT::datatable(
            best_cvspatial()[[input$cvsp_showrepeat2]]$records,
            extensions=c("FixedColumns"),
            rownames=TRUE,
            class="nowrap compact",
            width="100%",
            options=list(dom="t",paging=FALSE,info=FALSE,ordering=TRUE,autoWidth=FALSE,scrollX=TRUE,scrollY="120px",scrollCollapse=TRUE,fixedColumns=list(leftColumns=1,rightColumns=0))
          )
        })
      )
    })
  })
}
spatiotemporal_validation<-list()
spatiotemporal_validation$ui<-function(id,cvst_params,time_source="numeric",cur=list()){
  ns<-NS(id)
  tabsetPanel(
    id=ns("cvst_tabs"),
    tabPanel(
      "Create Spatiotemporal Folds",
      value="create",
      div(
        column(5,class="mp0",
               box_caret(ns("cvst_parameters"),color="#c3cc74ff",title="Parameters",
                         div(
                           pickerInput_fromtop(ns("time_source"),span("Time source:",tipright("Use Numeric-Attribute when the temporal column is also a predictor. Use Temporal-Attribute when the temporal column should only define validation folds.")),choices=c("Numeric-Attribute"="numeric","Temporal-Attribute"="time"),selected=cv_cur(cur,"time_source",time_source)),
                           uiOutput(ns("time_var_out")),
                           pickerInput_fromtop(ns("validation_type"),span("Scheme:",tipright("Spatiotemporal block CV tests combinations of temporal blocks and contiguous spatial folds. Prequential spatiotemporal block CV uses past time blocks for training and future blocks for testing.")),choices=c("Spatiotemporal block CV"="spatiotemporal_contiguous_block_cv","Prequential spatiotemporal block CV"="spatiotemporal_contiguous_block_prequential"),selected=cv_cur(cur,"validation_type","spatiotemporal_contiguous_block_cv")),
                           uiOutput(ns("spatial_source_out")),
                           numericInput(ns("k_spat"),span("Spatial folds",tipright("Number of contiguous spatial folds.")),value=cvst_params$k_spat,min=2,step=1),
                           uiOutput(ns("time_block_mode_out")),
                           uiOutput(ns("st_block_col_out")),
                           div(id=ns("k_time_box"),
                               numericInput(ns("k_time"),span("Temporal blocks",tipright("Number of temporal blocks used to discretize the time axis: the ordered distinct dates are split into blocks with the same number of dates.")),value=cvst_params$k_time,min=2,step=1)),
                           div(id=ns("fixed_time_box"),style="display: none",
                               numericInput(ns("time_block_width"),span("Block width",tipright("Number of calendar units per temporal block (e.g. 1 month, 7 days).")),value=cv_cur(cur,"time_block_width",1),min=1,step=1),
                               pickerInput_fromtop(ns("time_block_unit"),span("Block unit",tipright("Calendar unit used to group the dates into ordered temporal blocks.")),choices=c("Day"="day","Week"="week","Month"="month","Quarter"="quarter","Year"="year"),selected=cv_cur(cur,"time_block_unit","month"))),
                           uiOutput(ns("time_blocks_table")),
                           numericInput(ns("cellsize"),span("Cell size",tipright("Spatial cell size, in metres, used to build contiguous spatial blocks. Use the Cell Size Evaluation tab to estimate a candidate value.")),value=cvst_params$cellsize,min=1,step=1),
                           pickerInput_fromtop(ns("grid_shape"),span("Grid shape",tipright("Shape of the spatial grid used before grouping cells into contiguous folds.")),choices=c("square","hexagon"),selected=cvst_params$grid_shape),
                           pickerInput_fromtop(ns("contiguity"),span("Contiguity",tipright("Neighbour rule used to create contiguous regions. Rook shares edges; queen shares edges or corners.")),choices=c("rook","queen"),selected=cvst_params$contiguity),
                           numericInput(ns("seed"),span("Seed:",tipright("Random seed used to make the spatial fold creation reproducible.")),value=cvst_params$seed,step=1),
                           div(id=ns("prequential_args"),
                               numericInput(ns("initial_train_blocks"),span("Initial train blocks",tipright("Number of temporal blocks in the training window of the first split.")),value=cvst_params$initial_train_blocks,min=1,step=1),
                               textInput(ns("horizon_blocks"),span("Horizon blocks",tipright("Number of test blocks after the origin (and the gap). Several values, e.g. 1, 3, 7: the folds use the largest; Performance > By Horizon reports each one. See How it works.")),value=as.character(cvst_params$horizon_blocks)),
                               numericInput(ns("gap_blocks"),span("Gap blocks",tipright("Blocks left out between the training window and the test window: each split trains up to t and tests t+g+1...t+g+h. 0 = no gap. With a lead response, use it to remove leakage (see How it works).")),value=cvst_params$gap_blocks,min=0,step=1),
                               numericInput(ns("step_blocks"),span("Step blocks",tipright("Number of temporal blocks by which the validation origin moves.")),value=cvst_params$step_blocks,min=1,step=1),
                               pickerInput_fromtop(ns("temporal_window"),span("Temporal window",tipright("Expanding keeps all past blocks; rolling keeps a moving fixed-size training window.")),choices=c("Expanding"="expanding","Rolling"="rolling"),selected=cvst_params$temporal_window),
                               numericInput(ns("rolling_train_blocks"),span("Rolling train blocks",tipright("Training window length for rolling prequential validation. If empty, Initial train blocks is used.")),value=cvst_params$rolling_train_blocks,min=1,step=1)

                           ),
                           uiOutput(ns("leakage_check")),
                           div(id=ns("run_cvst_btn"),class="save_changes",align="right",
                               actionButton(ns("run_cvst"),"Create spatiotemporal CV scheme",icon=icon("play"),class="btn-primary")),
                           div(
                             style="padding: 8px 0 10px 0;",
                             div(
                               style="padding: 6px; margin-bottom: 6px; background: #fff8dbff; font-size: 11px;",
                               uiOutput(ns("spatiotemporal_scheme_preview_note"))
                             ),
                             uiOutput(ns("spatiotemporal_scheme_preview"))
                           )

                         ))
        ),
        column(7,class="mp0",
               box_caret(ns("cvst_result_box"),title="Result",
                         button_title=actionLink(ns("down_cvst_scheme_tab"),"Download",icon("download")),
                         div(uiOutput(ns("cvst_result")))))
      )
    ),
    tabPanel("Cell Size Evaluation",value="cell_size",spatial_size_evaluation$ui(ns("cvst_size_eval"),cvst_params)),
    tabPanel("How it works",value="help",icon=icon("circle-question"),sl_help_spatiotemporal())
  )
}
spatiotemporal_validation$server<-function(id,vals,cvst_params,result_cvst_sizeeval,best_cvst_spatial,cvst_size_scheme,get_sfdata){
  moduleServer(id,function(input,output,session){
    ns<-session$ns
    spatial_size_evaluation$server(
      "cvst_size_eval",
      vals=vals,
      cvsp_params=cvst_params,
      result_cvsp_sizeeval=result_cvst_sizeeval,
      best_cvspatial=best_cvst_spatial,
      cvsp_scheme=cvst_size_scheme,
      get_sfdata=get_sfdata,
      y_is_numeric=reactive({
        !is.null(vals$trainSL_args$y_train) &&
          is.numeric(vals$trainSL_args$y_train[,1])
      }),
      apply_label="Use the suggested cell size",
      apply_mode="cellsize",
      on_apply=function(size,result){
        cvst_params$cellsize<-size
        updateNumericInput(session,"cellsize",value=size)
        updateTabsetPanel(session,"cvst_tabs",selected="create")
      }
    )

    observe({
      shinyjs::toggle("prequential_args",condition=identical(input$validation_type,"spatiotemporal_contiguous_block_prequential"))
      shinyjs::toggle("rolling_train_blocks",condition=identical(input$temporal_window,"rolling"))
    })

    observeEvent(input$validation_type,{
      if(identical(input$validation_type,"spatiotemporal_contiguous_block_prequential")){
        updateNumericInput(session,"k_spat",value=2)
        updateNumericInput(session,"k_time",value=5)
      } else if(identical(input$validation_type,"spatiotemporal_contiguous_block_cv")){
        updateNumericInput(session,"k_spat",value=2)
        updateNumericInput(session,"k_time",value=2)
      }
    },ignoreInit=TRUE)

    output$spatiotemporal_scheme_preview<-renderUI({
      req(input$validation_type)
      preview_file<-if(identical(input$validation_type,"spatiotemporal_contiguous_block_prequential")){
        if(identical(input$temporal_window,"rolling")) "prev_spt_preq_roll.png" else "prev_spt_preq_expand.png"
      } else{
        "prev_spt.png"
      }
      tags$div(
        style="text-align: center;",
        tags$img(
          src=paste0("imesc_www/",preview_file),
          style="max-width: 100%; height: auto;"
        )
      )
    })

    output$spatiotemporal_scheme_preview_note<-renderUI({
      req(input$validation_type)
      note<-if(identical(input$validation_type,"spatiotemporal_contiguous_block_prequential")){
        window_label<-if(identical(input$temporal_window,"rolling")) "rolling" else "expanding"
        paste0(
          "The figure below is a static schematic preview of the prequential spatiotemporal CV with a ",
          window_label,
          " temporal window. It changes only with the selected scheme/window;"
        )
      } else{
        "The figure below is a static schematic preview of the spatiotemporal block CV scheme. It changes only with the selected scheme."
      }
      em(note)
    })

    observe({
      if(!is.null(input$k_spat)) cvst_params$k_spat<-input$k_spat
      if(!is.null(input$k_time)) cvst_params$k_time<-input$k_time
      if(!is.null(input$cellsize)) cvst_params$cellsize<-input$cellsize
      if(!is.null(input$grid_shape)) cvst_params$grid_shape<-input$grid_shape
      if(!is.null(input$contiguity)) cvst_params$contiguity<-input$contiguity
      if(!is.null(input$seed)) cvst_params$seed<-input$seed
      if(!is.null(input$initial_train_blocks)) cvst_params$initial_train_blocks<-input$initial_train_blocks
      if(!is.null(input$horizon_blocks)) cvst_params$horizon_blocks<-input$horizon_blocks
      if(!is.null(input$gap_blocks)) cvst_params$gap_blocks<-input$gap_blocks
      if(!is.null(input$step_blocks)) cvst_params$step_blocks<-input$step_blocks
      if(!is.null(input$temporal_window)) cvst_params$temporal_window<-input$temporal_window
      if(!is.null(input$rolling_train_blocks)) cvst_params$rolling_train_blocks<-input$rolling_train_blocks

    })

    observeEvent(result_cvst_sizeeval(),{
      req(!is.null(result_cvst_sizeeval()$best_result$size))
      cvst_params$cellsize<-result_cvst_sizeeval()$best_result$size
      updateNumericInput(session,"cellsize",value=result_cvst_sizeeval()$best_result$size)
    })

    output$time_var_out<-renderUI({
      vals$cv_window_open  # drawn again when a validation window is opened (with the current inputs)
      args<-vals$trainSL_args
      req(args$x_train)
      data_x<-vals$saved_data[[args$data_x]]
      choices<-if(identical(input$time_source,"time")){
        time_attr<-attr(data_x,"time")
        if(is.null(time_attr)) character(0) else colnames(time_attr)
      } else{
        colnames(args$x_train)
      }
      if(length(choices)==0){
        return(div(style="padding: 8px; background: #fff8dbff; font-size: 12px",em("No temporal column is available in the selected source.")))
      }
      # Temporal-Attribute: a full date by default (a part of the date such as Day is not chronological)
      selected<-if(identical(input$time_source,"time")&&!isTRUE(vals$cur_cvst_time_var%in%choices)){
        default_time_col(attr(data_x,"time"))
      } else{
        get_selected_from_choices(vals$cur_cvst_time_var,choices)
      }
      div(
        pickerInput_fromtop(ns("time_var"),span("Time variable:",tipright("Column that defines temporal order or temporal groups.")),choices=choices,selected=selected,options=shinyWidgets::pickerOptions(liveSearch=TRUE,windowPadding="top")),
        uiOutput(ns("time_var_check"))
      )
    })

    output$time_var_check<-renderUI({
      req(identical(input$time_source,"time"))
      req(input$time_var)
      args<-vals$trainSL_args
      req(args$data_x)
      msg<-time_col_warning(attr(vals$saved_data[[args$data_x]],"time"),input$time_var,
                            consequence="the temporal blocks would put together unrelated dates and 'past' and 'future' would not follow the calendar (with a date, blocks of a month or a year come from the block unit and width)")
      if(is.null(msg)) return(NULL)
      div(style="padding: 6px 8px; margin-bottom: 8px; background: #fde2e1; border-left: 4px solid #b42318; font-size: 12px; color: #7a271a",
          icon("triangle-exclamation"),strong(" Time variable: "),msg)
    })
    observeEvent(input$time_var,{vals$cur_cvst_time_var<-input$time_var})
    observeEvent(input$time_source,{vals$cur_cvst_time_var<-NULL})

    # raw temporal column of the training observations
    st_time_vector<-reactive({
      args<-vals$trainSL_args
      req(args$x_train,input$time_var,input$time_source)
      data_x<-vals$saved_data[[args$data_x]]
      row_ids<-rownames(args$x_train)
      if(identical(input$time_source,"time")){
        time_attr<-attr(data_x,"time")
        req(!is.null(time_attr),input$time_var%in%colnames(time_attr),all(row_ids%in%rownames(time_attr)))
        time_attr[row_ids,input$time_var,drop=TRUE]
      } else{
        req(input$time_var%in%colnames(args$x_train))
        args$x_train[,input$time_var]
      }
    })
    st_dates<-reactive(tryCatch(stcv_as_date(st_time_vector()),error=function(e) NULL))
    # ---- blocks and spatial folds saved in the Factor-Attribute of X (e.g. by another model)
    st_factor_cols<-reactive({
      args<-vals$trainSL_args
      req(args$data_x)
      colnames(attr(vals$saved_data[[args$data_x]],"factors"))
    })
    st_has_factors<-reactive(length(tryCatch(st_factor_cols(),error=function(e) NULL))>0)
    # columns just saved (selected by default in the column pickers); a column picked by the user wins
    saved_cols<-reactiveVal(NULL)
    saved_space<-reactiveVal(NULL)
    observeEvent(input$time_block_col,{
      if(!isTRUE(input$time_block_col%in%saved_cols())) saved_cols(NULL)
    },ignoreInit=TRUE)
    observeEvent(input$space_col,{
      if(!isTRUE(input$space_col%in%saved_space())) saved_space(NULL)
    },ignoreInit=TRUE)
    output$spatial_source_out<-renderUI({
      vals$cv_window_open  # drawn again when a validation window is opened (with the current inputs)
      req(isTRUE(st_has_factors()))
      cols<-st_factor_cols()
      sel_src<-get_selected_from_choices(isolate(input$spatial_source),c("create","factor"))
      sel_col<-stcv_pick_col(cols,isolate(saved_space()),isolate(input$space_col),"_space$|^spcv_")
      tagList(
        pickerInput_fromtop(ns("spatial_source"),span("Spatial folds from:",tipright("Contiguous blocks: the spatial folds are created here (cell size, grid, contiguity, seed). Factor-Attribute: the spatial folds saved by another scheme (Save blocks to Factor-Attribute, in the Result; or the folds of a Spatial block CV), so that other models use exactly the same folds.")),
                            choices=c("Contiguous blocks (created here)"="create","Factor-Attribute"="factor"),selected=if(length(sel_src)) sel_src else "create"),
        div(id=ns("space_col_box"),
            pickerInput_fromtop(ns("space_col"),span("Spatial fold column",tipright("Factor-Attribute column with the spatial fold of each observation (e.g. stcv_space).")),
                                choices=cols,selected=sel_col,options=shinyWidgets::pickerOptions(liveSearch=TRUE)))
      )
    })
    st_factor_space<-reactive({
      isTRUE(st_has_factors())&&identical(input$spatial_source,"factor")
    })
    observe({
      fs<-isTRUE(tryCatch(st_factor_space(),error=function(e) FALSE))
      for(id in c("k_spat","cellsize","grid_shape","contiguity","seed")) shinyjs::toggle(id,condition=!fs)
      shinyjs::toggle("space_col_box",condition=fs)
    })
    st_space_ids<-reactive({
      args<-vals$trainSL_args
      req(args$x_train,input$space_col)
      res<-tryCatch(stcv_blocks_from_factor(attr(vals$saved_data[[args$data_x]],"factors"),input$space_col,
                                            rownames(args$x_train),"spatial folds",max_levels=50),error=function(e) e)
      validate(need(!inherits(res,"error"),if(inherits(res,"error")) conditionMessage(res) else ""))
      res
    })
    output$st_block_col_out<-renderUI({
      vals$cv_window_open  # drawn again when a validation window is opened (with the current inputs)
      req(isTRUE(st_factor_blocks()))
      cols<-st_factor_cols()
      sel<-stcv_pick_col(cols,isolate(saved_cols()),isolate(input$time_block_col),"_block$")
      pickerInput_fromtop(ns("time_block_col"),span("Block column",tipright("Factor-Attribute column with the temporal block of each observation (e.g. stcv_block). The blocks follow the order of their names (T1, T2... T10).")),
                          choices=cols,selected=sel,options=shinyWidgets::pickerOptions(liveSearch=TRUE))
    })
    st_factor_blocks<-reactive({
      isTRUE(st_has_factors())&&identical(input$time_block_mode,"factor")
    })
    st_factor_block_ids<-reactive({
      args<-vals$trainSL_args
      req(args$x_train,input$time_block_col)
      res<-tryCatch(stcv_blocks_from_factor(attr(vals$saved_data[[args$data_x]],"factors"),input$time_block_col,
                                            rownames(args$x_train),"temporal blocks"),error=function(e) e)
      validate(need(!inherits(res,"error"),if(inherits(res,"error")) conditionMessage(res) else ""))
      res
    })

    output$time_block_mode_out<-renderUI({
      vals$cv_window_open  # drawn again when a validation window is opened (with the current inputs)
      time_ok<-identical(input$time_source,"time")&&!is.null(st_dates())
      fac_ok<-isTRUE(st_has_factors())
      req(time_ok||fac_ok)
      choices<-c(if(time_ok) c("Fixed time units"="fixed"),"Observed time levels"="observed",
                 if(fac_ok) c("Blocks from Factor-Attribute"="factor"))
      sel<-get_selected_from_choices(isolate(input$time_block_mode),choices)
      pickerInput_fromtop(ns("time_block_mode"),
                          span("Temporal block definition:",tipright("Fixed time units: one calendar unit per block (default for dates). Observed time levels: the same number of distinct dates per block. Blocks from Factor-Attribute: the blocks saved by another scheme. See How it works.")),
                          choices=choices,
                          selected=if(length(sel)) sel else if(time_ok) "fixed" else "observed")
    })
    st_fixed<-reactive({
      identical(input$time_source,"time")&&!is.null(st_dates())&&identical(input$time_block_mode,"fixed")
    })
    observe({
      fixed<-isTRUE(tryCatch(st_fixed(),error=function(e) FALSE))
      fb<-isTRUE(tryCatch(st_factor_blocks(),error=function(e) FALSE))
      shinyjs::toggle("k_time_box",condition=!fixed&&!fb)
      shinyjs::toggle("fixed_time_box",condition=fixed)
    })
    # suggested unit from the sampling step, when the temporal column changes
    observeEvent(st_dates(),{
      updatePickerInput(session,"time_block_unit",selected=stcv_guess_unit(st_dates()))
    })
    st_fixed_blocks<-reactive({
      stcv_fixed_blocks(st_dates(),input$time_block_unit%||%"month",input$time_block_width)
    })
    st_k_time<-reactive({
      if(isTRUE(st_factor_blocks())) return(max(2L,length(attr(st_factor_block_ids(),"levels"))))
      if(isTRUE(st_fixed())) max(2L,length(unique(st_fixed_blocks()))) else input$k_time
    })
    st_block_ids<-reactive({
      if(isTRUE(st_factor_blocks())) return(as.integer(st_factor_block_ids()))
      if(isTRUE(st_fixed())) return(st_fixed_blocks())
      tempo<-st_time_vector()
      tnorm<-if(exists(".stcv_normalize_time_vector",mode="function",inherits=TRUE)) .stcv_normalize_time_vector(tempo) else tempo
      req(is.numeric(input$k_time),input$k_time>=2)
      tb<-tryCatch(make_time_blocks(data.frame(Tempo=tnorm),"Tempo",k_time=input$k_time),error=function(e) NULL)
      req(tb)
      as.integer(tb$block_ids)
    })
    output$time_blocks_table<-renderUI({
      stcv_block_table_ui(stcv_block_table(st_time_vector(),st_block_ids()),fixed=isTRUE(st_fixed()))
    })
    # derived temporal predictors (Temporal Features) x this scheme
    st_leakage<-reactive({
      args<-vals$trainSL_args
      req(args$x_train,args$y_train)
      meta<-attr(vals$saved_data[[args$data_x]],"temporal_feature_meta")
      rmeta<-if(!is.null(args$data_y)) attr(vals$saved_data[[args$data_y]],"temporal_feature_meta") else NULL
      req(!is.null(meta)||!is.null(rmeta))
      preq<-identical(input$validation_type,"spatiotemporal_contiguous_block_prequential")
      ctx<-st_time_ctx()
      stcv_leakage_check(meta,colnames(args$x_train),colnames(args$y_train),prequential=preq,
                         horizon=if(preq) tryCatch(max(st_horizons()),error=function(e) 1) else 1,
                         gap=if(preq) st_gap_blocks() else 0,
                         steps_per_block=ctx$steps_per_block,irregular=ctx$irregular,repeated_steps=ctx$repeated_steps,
                         response_meta=rmeta)
    })
    st_time_ctx<-reactive({
      tryCatch(stcv_time_context(st_time_vector(),st_block_ids()),error=function(e) list(steps_per_block=1,irregular=FALSE,repeated_steps=FALSE))
    })
    output$leakage_check<-renderUI({
      stcv_leakage_ui(st_leakage())
    })

    empty_cvst_result<-function(message="No spatiotemporal CV scheme has been created yet. Adjust the parameters and click Create spatiotemporal CV scheme."){
      div(style="padding: 10px; font-size: 12px; color: #555555;",em(message))
    }
    output$cvst_result<-renderUI({empty_cvst_result()})
    reset_cvst<-function(){
      vals$cvst<-NULL
      vals$cvst_splits<-NULL
      output$cvst_result<-renderUI({empty_cvst_result()})
      shinyjs::addClass("run_cvst_btn","save_changes")
    }
    st_horizons<-reactive({
      h<-parse_horizon_blocks(input$horizon_blocks)
      validate(need(length(h)>0,"Horizon blocks must contain one or more positive integers separated by commas (e.g. 1, 3, 7)."))
      h
    })
    st_gap_blocks<-reactive({
      g<-suppressWarnings(as.integer(input$gap_blocks))
      if(!length(g)||is.na(g[1])||g[1]<0) 0L else g[1]
    })
    observeEvent(list(input$time_source,input$time_var,input$validation_type,input$k_spat,input$k_time,input$cellsize,input$grid_shape,input$contiguity,input$seed,input$initial_train_blocks,input$horizon_blocks,input$gap_blocks,input$step_blocks,input$temporal_window,input$rolling_train_blocks,input$time_block_mode,input$time_block_unit,input$time_block_width,
                      input$time_block_col,input$spatial_source,input$space_col),{
      reset_cvst()
    },ignoreInit=TRUE)
    # scheme cleared elsewhere (training setup changed): ask for a new one
    observeEvent(vals$cvst,ignoreNULL=FALSE,ignoreInit=TRUE,{
      if(is.null(vals$cvst)){
        reset_cvst()
      }
    })

    build_cvst_df<-reactive({
      args<-vals$trainSL_args
      req(args$x_train,args$y_train,input$time_var,input$time_source)
      data_x<-vals$saved_data[[args$data_x]]
      coords<-attr(data_x,"coords")
      validate(need(!is.null(coords),"Spatiotemporal CV requires coords-attribute in the X Datalist."))
      row_ids<-rownames(args$x_train)
      validate(need(!is.null(rownames(coords)) && all(row_ids%in%rownames(coords)),"coords-attribute does not contain all training IDs."))
      coords<-coords[row_ids,,drop=FALSE]
      validate(need(ncol(coords)>=2,"coords-attribute must contain at least two coordinate columns."))
      tempo<-if(identical(input$time_source,"time")){
        time_attr<-attr(data_x,"time")
        validate(need(!is.null(time_attr),"No Temporal-Attribute found in the selected Datalist."))
        validate(need(input$time_var%in%colnames(time_attr),"Selected temporal column was not found in the Temporal-Attribute."))
        validate(need(all(row_ids%in%rownames(time_attr)),"Temporal-Attribute does not contain all training IDs."))
        time_attr[row_ids,input$time_var,drop=TRUE]
      } else{
        validate(need(input$time_var%in%colnames(args$x_train),"Selected temporal column was not found in the training predictors."))
        args$x_train[,input$time_var]
      }
      if(isTRUE(st_factor_blocks())){
        tempo<-as.integer(st_factor_block_ids())
      } else if(isTRUE(st_fixed())){
        tempo<-st_fixed_blocks()
      } else if(exists(".stcv_normalize_time_vector",mode="function",inherits=TRUE)){
        tempo<-.stcv_normalize_time_vector(tempo)
      } else if(is.factor(tempo)){
        tempo<-as.integer(tempo)
      }
      data.frame(Lon=coords[,1],Lat=coords[,2],Tempo=tempo,.response=args$y_train[,1])
    })

    clean_cvst_splits<-function(stcv){
      tab<-stcv$splits_df
      if(is.null(tab)) data.frame() else tab
    }

    observeEvent(input$down_cvst_scheme_tab,ignoreInit=TRUE,{
      req(vals$cvst_splits)
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      callModule(module_server_downcenter,"downcenter",vals=vals,message="Download Spatiotemporal CV Scheme",data=vals$cvst_splits,name="spatiotemporal_cv_scheme")
    })

    observeEvent(input$run_cvst,{
      vals$cvst_splits<-NULL
      res<-tryCatch({
        space_fac<-isTRUE(st_factor_space())
        if(!space_fac) validate(need(!is.na(input$cellsize) && input$cellsize>0,"Cell size must be provided. Use the Cell Size Evaluation tab or enter it manually."))
        cv_args<-list(
          df=build_cvst_df(),
          spattime_names=c("Lon","Lat","Tempo"),
          response=".response",
          validation_type=input$validation_type,
          spatial_selection="contiguous",
          k_spat=input$k_spat,
          k_time=st_k_time(),
          cellsize=input$cellsize,
          grid_shape=input$grid_shape,
          contiguity=input$contiguity,
          seed=if(is.na(input$seed)) NULL else input$seed,
          verbose=FALSE
        )
        # spatial folds saved in the Factor-Attribute (no cell size, grid or seed)
        if(space_fac) cv_args$fold_sp<-as.integer(st_space_ids())
        if(identical(input$validation_type,"spatiotemporal_contiguous_block_prequential")){
          cv_args$initial_train_blocks<-input$initial_train_blocks
          cv_args$horizon_blocks<-max(st_horizons())
          cv_args$gap_blocks<-st_gap_blocks()
          cv_args$step_blocks<-input$step_blocks
          cv_args$temporal_window<-input$temporal_window
          cv_args$rolling_train_blocks<-if(is.na(input$rolling_train_blocks)) NULL else input$rolling_train_blocks

        }
        cv_obj<-do.call(make_st_validation,cv_args)
        caret_folds<-stcv_to_caret(cv_obj)
        is_preq<-identical(input$validation_type,"spatiotemporal_contiguous_block_prequential")
        attr(caret_folds,"params")<-list(
          validation_type=input$validation_type,
          time_source=input$time_source,
          time_var=input$time_var,
          k_spat=if(space_fac) nlevels(cv_obj$data$fold_sp) else input$k_spat,
          spatial_source=if(space_fac) input$space_col else NULL,
          k_time=st_k_time(),
          time_block_mode=if(isTRUE(st_factor_blocks())) "factor" else if(isTRUE(st_fixed())) "fixed" else "observed",
          time_block_col=if(isTRUE(st_factor_blocks())) input$time_block_col else NULL,
          time_block_width=if(isTRUE(st_fixed())) input$time_block_width else NA,
          time_block_unit=if(isTRUE(st_fixed())) input$time_block_unit else NA,
          cellsize=input$cellsize,
          grid_shape=input$grid_shape,
          contiguity=input$contiguity,
          seed=input$seed,
          horizon_blocks=if(is_preq) max(st_horizons()) else NA,
          horizons=if(is_preq) st_horizons() else NULL,
          horizon_map=if(is_preq) make_horizon_map(caret_folds) else NULL,
          gap_blocks=if(is_preq) st_gap_blocks() else 0L,
          horizon_eval="observed",
          leak=if(is_preq) list(h_valid=tryCatch(sl_valid_horizon(attr(vals$saved_data[[vals$trainSL_args$data_x]],"temporal_feature_meta"),colnames(vals$trainSL_args$x_train),colnames(vals$trainSL_args$y_train),
                                                                gap=st_gap_blocks(),steps_per_block=st_time_ctx()$steps_per_block),error=function(e) Inf),
                                steps_per_block=st_time_ctx()$steps_per_block) else NULL,
          stcv=cv_obj
        )
        attr(caret_folds,"setup")<-sl_setup_signature(vals$trainSL_args)
        vals$cvst<-caret_folds
        cv_obj
      },error=function(e)e)
      if(inherits(res,"error")){
        vals$cvst<-NULL
        shinyjs::addClass("run_cvst_btn","save_changes")
        output$cvst_result<-renderUI({
          div(class="alert alert-danger",role="alert",icon("triangle-exclamation"),strong("Spatiotemporal CV could not be created: "),conditionMessage(res))
        })
        shiny::showNotification(paste0("Spatiotemporal CV could not be created: ",conditionMessage(res)),type="error")
        return(NULL)
      }
      shinyjs::removeClass("run_cvst_btn","save_changes")
      lk<-tryCatch(st_leakage(),error=function(e) NULL)
      if(length(lk$critical)) shiny::showNotification("Spatiotemporal CV created, but the leakage check found data leakage: see the Leakage check above the Create button.",type="warning",duration=10)
      output$cvst_result<-renderUI({
        req(vals$cvst)
        params<-attr(vals$cvst,"params")
        stcv<-params$stcv
        tab<-clean_cvst_splits(stcv)
        vals$cvst_splits<-tab
        div(
          cv_scheme_kept_note(),
          div(style="background: #dbf4ffff; padding: 10px; font-size: 12px",
              div(strong("Spatiotemporal CV scheme:")),
              div(strong("Scheme: "),params$validation_type),
              div(strong("Spatial folds: "),params$k_spat,if(length(params$spatial_source)) paste0(" (Factor-Attribute: ",params$spatial_source,")")),
              div(strong("Temporal blocks: "),params$k_time),
              if(!is.null(params$time_block_mode)) div(strong("Block definition: "),stcv_block_definition(params)),
              if(!length(params$spatial_source)) div(strong("Cell size: "),params$cellsize," meters"),
              if(length(params$horizons)) div(strong("Horizon blocks: "),paste(params$horizons,collapse=", ")),
              if(isTRUE(params$gap_blocks>0)) div(strong("Gap blocks: "),params$gap_blocks),
              div(strong("Generated splits: "),length(vals$cvst$index))
          ),
          # the blocks and spatial folds can be reused by other models
          if(!identical(params$time_block_mode,"factor")||!length(params$spatial_source))
            div(style="display: flex; gap: 6px; align-items: flex-end; flex-wrap: wrap; padding-top: 8px",
                textInput(ns("cvst_block_prefix"),span("Column prefix",tipright("Prefix of the Factor-Attribute columns (prefix_block, prefix_space) that store the temporal block and the spatial fold of each training observation. Other models can reuse them ('Blocks from Factor-Attribute' and 'Spatial folds from: Factor-Attribute'); with the same scheme options they get the same splits.")),value="stcv",width="140px"),
                div(style="margin-bottom: 15px",actionButton(ns("cvst_save_blocks"),span(icon("fas fa-save"),"Save blocks to Factor-Attribute"),style="font-size: 12px"))),
          div(class="half-drop-inline",style="padding-top: 8px; overflow-x: auto",
              fixed_dt(tab,pageLength=10,dom="ltp",round=NULL,scrollY="160px",scrollX="300px",extensions=c("FixedHeader"))),
          div(style="border-top: 1px solid #dddddd; margin-top: 10px; padding-top: 8px;",
              strong("Check fold"),
              div(style="display: flex; gap: 8px; align-items: flex-end; flex-wrap: wrap;",
                  div(style="min-width: 150px; flex: 1;",
                      pickerInput_fromtop(ns("cvst_plot_split_id"),span("Fold:",tipright("Select the spatiotemporal split shown in the plot.")),choices=setNames(tab$split_id,paste0(tab$split_label," | ",tab$spatial_test_fold," | ",tab$time_test_block)),selected=tab$split_id[1])),
                  div(style="min-width: 120px;",
                      pickerInput_fromtop(ns("cvst_plot_type"),span("Plot type:",tipright("Simplified draws a compact validation scheme. Real data uses original coordinates and time.")),choices=c("Simplified"="simplified","Real data"="real"),selected="simplified")),
                  actionButton(ns("run_cvst_fold_plot"),"Create plot",icon=icon("chart-line"),class="btn-primary")
              ),
              plotly::plotlyOutput(ns("cvst_fold_plot"),height="420px")
          )
        )
      })
    })

    observeEvent(input$cvst_save_blocks,{
      req(vals$cvst)
      new<-stcv_save_blocks_observer(vals,attr(vals$cvst,"params")$stcv,input$cvst_block_prefix,"stcv",spatial=TRUE)
      saved_cols(new[1])
      saved_space(new[2])
    })

    observeEvent(input$run_cvst_fold_plot,{
      req(vals$cvst,input$cvst_plot_split_id,input$cvst_plot_type)
      stcv<-attr(vals$cvst,"params")$stcv
      split_id<-as.integer(input$cvst_plot_split_id)
      output$cvst_fold_plot<-plotly::renderPlotly({
        plot_folds(stcv,split_id=split_id,type=input$cvst_plot_type,title=paste0("Spatiotemporal fold ",input$cvst_plot_split_id),verbose=FALSE)
      })
    })
  })
}
sl_validation$ui<-function(id){
  print("loanding sl validation")

  ns<-NS(id)
  div(
    id=ns("resamp_parameters"),
    tags$style(HTML("
.tooltip{
z-index: 9999999;
position: absolute;
min-width: 200px
}

                    ")),

    div(

      pickerInput_fromtop(ns("method"),span(strong("Method:"),tiphelp_icon(actionLink(ns("method_help"),icon("fas fa-question-circle")),"Click for details","right")), choices=list("Repeated Cross-Validation"="repeatedcv",'Boot'="boot","Leave one out"="LOOCV","Leave-group out"="LGOCV","Adaptive CV"="adaptive_cv","Spatial block CV"="spat_cv","Temporal block CV"="time_cv","Spatiotemporal block CV"="st_cv"),
                          options=shinyWidgets::pickerOptions(windowPadding="top")),
      div(id=ns('args_adapt'),class="map_side",
          numericInput(ns("adap_min"),"min",5),
          numericInput(ns("adap_alpha"),"alpha",0.05),
          selectInput(ns("adap_method"),"method",c('gls',"BT")),
          checkboxInput(ns("adap_complete"),"complete",T)

      ),
      div(
        uiOutput(ns('cvsp_scheme_summary')),
        div(align="center",
            actionButton(ns("spatialBlocks_module"),"Create New Spatial CV scheme", style="height: 25px;margin: 2px; margin-left: 0px;padding: 2px;   padding-right: 5px;align-items: center; padding-left:5px; ")
        )

      ),
      div(
        uiOutput(ns('cvt_scheme_summary')),
        div(align="center",
            actionButton(ns("temporalValidation_module"),"Create New Temporal CV scheme", style="height: 25px;margin: 2px; margin-left: 0px;padding: 2px;   padding-right: 5px;align-items: center; padding-left:5px; ")
        )

      ),
      div(
        uiOutput(ns('cvst_scheme_summary')),
        div(align="center",
            actionButton(ns("spatiotemporalValidation_module"),"Create New Spatiotemporal CV scheme", style="height: 25px;margin: 2px; margin-left: 0px;padding: 2px;   padding-right: 5px;align-items: center; padding-left:5px; ")
        )

      ),
      pickerInput_fromtop(ns("selfinal"),
                          span("Select Final",
                               tiphelp_icon(actionLink(ns("selfinal_help"),
                                                       icon("fas fa-question-circle")),"Click for details","right")),
                          choices=c("best","oneSE","tolerance"),
                          options=shinyWidgets::pickerOptions(windowPadding="top")),



      numericInput(ns("cv"), uiOutput(ns('label_cv')), value = 5),
      numericInput(ns("repeats"),span("Repeat",tipright("the number of complete sets of folds to compute")), value = 1),
      numericInput(ns("pleaves"), span( "Percentage:",tipright('the training percentage')), value = 75),
      numericInput(ns("seed"), span("Seed",tipright(textseed())), value = NA),



    )

  )
}
sl_validation$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    ns<-session$ns

    observe({
      shinyjs::toggle("args_adapt",condition=input$method=="adaptive_cv")
    })



    observeEvent(input$selfinal_help,{
      showModal(modalDialog(
        div(h4("Select Final"),
            p("After tuning, the final model is refitted on all the training data with one combination of hyperparameters. This option chooses it from the resampled performance:"),
            tags$ul(
              sl_help_item("best","the best value of the metric (largest Accuracy, Kappa or R-squared; smallest RMSE or MAE)."),
              sl_help_item("oneSE","the simplest combination whose performance is within one standard error (across resamples) of the best (Breiman et al., 1984). It favours simpler models, e.g. smaller trees, and reduces overfitting."),
              sl_help_item("tolerance","the simplest combination within 1.5% of the best value.")
            ),
            p(em("'Simplest' follows the ordering of the tuning parameters defined for each model in caret."),style="font-size: 12px; color: #5f6b75")
        ),
        easyClose = T
      ))
    })
    observeEvent(input$method_help,{
      addResourcePath("imesc_www","inst/www")
      showModal(modalDialog(
        title="Resampling methods",
        size="l",
        easyClose=TRUE,
        sl_help_resampling()
      ))
    })
    observe({
      shinyjs::toggle("cv",condition=input$method%in%c('cv','repeatedcv','boot','adaptive_cv','LGOCV'))
      shinyjs::toggle('repeats', condition=input$method%in%c('repeatedcv','adaptive_cv'))
      shinyjs::toggle("pleaves",condition=input$method=='LGOCV')

      req(vals$trainSL_args$data_x)
      cond_sp<-!is.null(attr(vals$saved_data[[vals$trainSL_args$data_x]],"coords"))&input$method=='spat_cv'

      shinyjs::toggle("spatialBlocks_module",condition=cond_sp)


      shinyjs::toggle("temporalValidation_module",condition=input$method=='time_cv')
      shinyjs::toggle("spatiotemporalValidation_module",condition=input$method=='st_cv')
      shinyjs::toggle("cvsp_iteration",condition=input$method=='spat_cv' &input$cvsp_selection=="random")
    })




    observeEvent(input$cvsp_size,{
      vals$cur_cvsp_size<-input$cvsp_size
    })


    observeEvent(result_cvsp_sizeeval(),{
      req(!is.null(result_cvsp_sizeeval()$best_result$size))
      # an existing scheme is kept: changing the Size here would silently discard it
      if(!is.null(cvsp_scheme())){
        showNotification(paste0("Suggested size: ",result_cvsp_sizeeval()$best_result$size," m. The current spatial CV scheme was kept; click 'Use this' or set the Size and Create to replace it."),type="message",duration=10)
        return()
      }
      vals$cur_cvsp_size<-result_cvsp_sizeeval()$best_result$size
      updateNumericInput(session,"cvsp_size",value=vals$cur_cvsp_size)
    })

    cvsp_params <- reactiveValues(
      k = 5,
      repeats = 1,
      hexagon = TRUE,
      selection = "random",
      size = NA,
      group = 5,
      iteration = 100,
      seed = NA,

      k2 = 5,
      repeats2 = 1,
      n_sizes = 5,
      size_min = NA,
      size_max = NA,
      range_mult_min = 0.25,
      range_mult_max = 1.25,
      min_blocks_per_fold = 2,
      selection2 = "random",
      hexagon2 = TRUE,
      group2 = 5,
      iteration2 = 100,
      # default seed: the size evaluation gives the same Best Block Size at each run
      seed2 = 123
    )
    cvst_params <- reactiveValues(
      k_spat = 2,
      k_time = 2,
      cellsize = NA,
      grid_shape = "square",
      contiguity = "rook",
      seed = NA,
      initial_train_blocks = 1,
      horizon_blocks = 1,
      gap_blocks = 0,
      step_blocks = 1,
      temporal_window = "expanding",
      rolling_train_blocks = NA,
      spatial_mode = "forecast_known_space",
      k2 = 5,
      repeats2 = 1,
      n_sizes = 5,
      size_min = NA,
      size_max = NA,
      range_mult_min = 0.25,
      range_mult_max = 1.25,
      min_blocks_per_fold = 2,
      selection2 = "random",
      hexagon2 = TRUE,
      group2 = 5,
      iteration2 = 100,
      seed2 = 123
    )


    observe({
      if (!is.null(input$cvsp_k)) cvsp_params$k <- input$cvsp_k
      if (!is.null(input$cvsp_repeats)) cvsp_params$repeats <- input$cvsp_repeats
      if (!is.null(input$cvsp_hexagon)) cvsp_params$hexagon <- input$cvsp_hexagon
      if (!is.null(input$cvsp_selection)) cvsp_params$selection <- input$cvsp_selection
      if (!is.null(input$cvsp_group)) cvsp_params$group <- input$cvsp_group
      if (!is.null(input$cvsp_iteration)) cvsp_params$iteration <- input$cvsp_iteration
      if (!is.null(input$cvsp_seed)) cvsp_params$seed <- input$cvsp_seed
    })

    observe({
      if (!is.null(input$cvsp_k2)) cvsp_params$k2 <- input$cvsp_k2
      if (!is.null(input$cvsp_repeats2)) cvsp_params$repeats2 <- input$cvsp_repeats2
      if (!is.null(input$cvsp_n_sizes)) cvsp_params$n_sizes <- input$cvsp_n_sizes
      if (!is.null(input$cvsp_size_min)) cvsp_params$size_min <- input$cvsp_size_min
      if (!is.null(input$cvsp_size_max)) cvsp_params$size_max <- input$cvsp_size_max
      if (!is.null(input$cvsp_range_mult_min)) cvsp_params$range_mult_min <- input$cvsp_range_mult_min
      if (!is.null(input$cvsp_range_mult_max)) cvsp_params$range_mult_max <- input$cvsp_range_mult_max
      if (!is.null(input$cvsp_min_blocks_per_fold)) cvsp_params$min_blocks_per_fold <- input$cvsp_min_blocks_per_fold
      if (!is.null(input$cvsp_selection2)) cvsp_params$selection2 <- input$cvsp_selection2
      if (!is.null(input$cvsp_hexagon2)) cvsp_params$hexagon2 <- input$cvsp_hexagon2
      if (!is.null(input$cvsp_group2)) cvsp_params$group2 <- input$cvsp_group2
      if (!is.null(input$cvsp_iteration2)) cvsp_params$iteration2 <- input$cvsp_iteration2
      if (!is.null(input$cvsp_seed2)) cvsp_params$seed2 <- input$cvsp_seed2
    })


    # the tabs of the spatial window are drawn when the window opens (vals$cv_window_open) or the
    # selection changes (the checkerboard fixes 2 folds), with the current values. They depended on
    # all the parameters, which change at each value typed: the tab was drawn again in the middle
    # of the typing, the input lost the focus and the value typed could be lost
    output$spatial_cv_tab1<-renderUI({
      vals$cv_window_open
      cvsp_params$selection
      isolate(div(

        column( 5,class="mp0",
                box_caret(
                  ns('cvsp_parameters'),
                  color="#c3cc74ff",
                  title="Parameters",
                  div(
                    cv_folds_input(ns,"cvsp_k",cvsp_params$k,cvsp_params$selection),
                    numericInput(ns("cvsp_repeats"), "Repeats",value=cvsp_params$repeats),
                    checkboxInput(ns("cvsp_hexagon"),span("Hexagonal spatial blocks"),value=cvsp_params$hexagon),
                    pickerInput_fromtop(ns("cvsp_selection"),span("Selection",tipright('Type of assignment of blocks into folds. Can be random, systematic, or checkerboard. The checkerboard always gives 2 folds and does not work with hexagonal spatial blocks.')),c("random",'systematic','checkerboard'), selected = cvsp_params$selection),
                    div(style="",
                        numericInput(ns("cvsp_size"), span( "Size:",tipright('Block size used to create spatial folds and separate training from testing data. The value must be provided in metres. Larger blocks increase spatial separation between folds, but may reduce the number of available blocks and lead to unbalanced folds. Use the size evaluation tool to explore different values.')), value = vals$cur_cvsp_size),
                        uiOutput(ns("cvsp_size_warning"))
                    ),

                    numericInput(
                      ns("cvsp_group"),
                      span(
                        "Groups:",
                        tiphelp(
                          "For regression, this defines the number of quantile-based groups used during resampling. The sample is split into groups based on percentiles, and sampling is performed within these groups. This helps preserve the distribution of the response variable across folds."
                        )
                      ),
                      value = cvsp_params$group,
                      min = 2,
                      step = 1
                    ),
                    numericInput(ns("cvsp_iteration"), span( "Iteration:",tipright('The number of attempts to create folds with balanced records')), value = cvsp_params$iteration),
                    numericInput(
                      ns("cvsp_seed"),
                      span(
                        "Seed:",
                        tipright(
                          "Random seed used to make the assignment of the blocks to the folds reproducible."
                        )
                      ),
                      value = cvsp_params$seed,
                      step = 1
                    ),
                    div(align="center",
                        actionButton(
                          ns("run_cv_spatial"),
                          "Create spatial CV scheme",
                          class = "btn-primary"
                        )
                    )

                  )
                )
        ),
        column(7,class="mp0",
               box_caret(ns("cv_spatial_out"),
                         title="Result",
                         div(
                           uiOutput(ns("cv_spatial_result"))
                         )
               ))




      ))
    })
    output$spatial_cv_tab2<-renderUI({
      vals$cv_window_open
      cvsp_params$selection2
      isolate(spatial_size_evaluation$ui(ns("cvsp_size_eval"),cvsp_params))
    })
    output$spatial_cv<-renderUI({
      tabsetPanel(
        id=ns("spatial_cv_tabs"),
        #selected ="Size Evaluation Tool",
        tabPanel("Create Spatial Folds",value="create",uiOutput(ns('spatial_cv_tab1'))),
        tabPanel("Size Evaluation Tool",value="size",uiOutput(ns('spatial_cv_tab2'))),
        tabPanel("Folds from Factor-Attribute",value="factor",uiOutput(ns('spatial_cv_tab3'))),
        tabPanel("How it works",value="help",icon=icon("circle-question"),sl_help_spatial())
      )
    })
    # Folds saved in (or read from) the Factor-Attribute of the X Datalist: the same spatial CV
    # scheme can be used by other algorithms, another Y of the same observations or another session
    cvsp_saved_cols<-reactiveVal(NULL)
    output$spatial_cv_tab3<-renderUI({
      args<-vals$trainSL_args
      dx<-args$data_x
      validate(need(isTRUE(dx%in%names(vals$saved_data)),"Set up the training data first."))
      fac<-attr(vals$saved_data[[dx]],"factors")
      choices<-colnames(fac)
      validate(need(length(choices)>0,paste0("The X Datalist ('",dx,"') has no Factor-Attribute columns.")))
      selected<-isolate(cvsp_saved_cols())
      if(!length(selected)||!all(selected%in%choices)){
        selected<-utils::head(grep("^spcv_",choices,value=TRUE),1)
      }
      div(
        column(5,class="mp0",
               box_caret(ns("cvsp_factor_params"),
                         color="#c3cc74ff",
                         title="Folds",
                         div(
                           pickerInput(ns("cvsp_fac_cols"),span("Fold columns",tipright("Factor-Attribute columns of the X Datalist with the fold of each observation. Each column is one repeat. Columns saved with 'Save folds to Factor-Attribute' start with the chosen prefix (spcv_ by default).")),
                                       choices=choices,selected=selected,multiple=TRUE,
                                       options=shinyWidgets::pickerOptions(liveSearch=TRUE,actionsBox=TRUE)),
                           div(style="font-size: 12px; color: #555; margin-bottom: 10px",
                               em("Every training observation needs a fold. The folds fix which observations are used for training and testing; to compare algorithms, also use the same seed in the validation options, as it still affects the models themselves (e.g. the random forest bootstrap).")),
                           div(align="center",actionButton(ns("cvsp_use_factors"),"Use these folds",class="btn-primary"))
                         )
               )),
        column(7,class="mp0",
               box_caret(ns("cvsp_factor_info"),
                         title="Fold sizes",
                         div(uiOutput(ns("cvsp_factor_table")))
               ))
      )
    })
    output$cvsp_factor_table<-renderUI({
      cols<-input$cvsp_fac_cols
      req(length(cols)>0)
      args<-vals$trainSL_args
      fac<-attr(vals$saved_data[[args$data_x]],"factors")
      req(all(cols%in%colnames(fac)))
      ids<-rownames(args$x_train)
      tabs<-lapply(cols,function(col){
        v<-fac[match(ids,rownames(fac)),col]
        tb<-table(as.character(v),useNA="ifany")
        names(tb)[is.na(names(tb))]<-"no fold"
        tb
      })
      div(style="font-size: 12px",
          p(em(paste0("Training observations per fold (",length(ids)," observations):"))),
          lapply(seq_along(cols),function(i) div(strong(cols[i]),": ",paste0(names(tabs[[i]])," = ",tabs[[i]],collapse="; ")))
      )
    })
    observeEvent(input$cvsp_save_folds,{
      scheme<-cvsp_scheme()
      req(!is.null(scheme))
      args<-vals$trainSL_args
      dx<-args$data_x
      req(isTRUE(dx%in%names(vals$saved_data)))
      data<-vals$saved_data[[dx]]
      fac<-attr(data,"factors")
      prefix<-gsub("[^A-Za-z0-9_.]","_",trimws(as.character(input$cvsp_fold_prefix)))
      if(!length(prefix)||!nzchar(prefix)) prefix<-"spcv"
      res<-tryCatch({
        folds<-cvsp_folds_to_factors(scheme,rownames(args$x_train),prefix,existing=colnames(fac))
        list(folds=folds,factors=cvsp_add_fold_columns(fac,folds,rownames(data)))
      },error=function(e) e)
      if(inherits(res,"error")){
        showNotification(paste("The folds could not be saved:",conditionMessage(res)),type="error",duration=8)
        return(NULL)
      }
      cvsp_saved_cols(colnames(res$folds))
      attr(vals$saved_data[[dx]],"factors")<-res$factors
      showNotification(paste0("Folds saved in the Factor-Attribute of '",dx,"': ",paste(colnames(res$folds),collapse=", "),
                              ". Other models can use them in the 'Folds from Factor-Attribute' tab."),type="message",duration=8)
    })
    observeEvent(input$cvsp_use_factors,{
      args<-vals$trainSL_args
      dx<-args$data_x
      req(isTRUE(dx%in%names(vals$saved_data)))
      cols<-input$cvsp_fac_cols
      if(!length(cols)){
        showNotification("Select at least one column with the folds.",type="warning")
        return(NULL)
      }
      if(is.null(tryCatch(get_sfdata(),error=function(e) NULL))){
        showNotification("Spatial CV needs the coordinates (Coords-Attribute of the X Datalist) of every observation of X.",type="error",duration=8)
        return(NULL)
      }
      group<-if(isTRUE(cvsp_params$group>=2)) cvsp_params$group else 5
      res<-tryCatch(
        cvsp_scheme_from_factors(attr(vals$saved_data[[dx]],"factors"),cols,rownames(args$x_train),
                                 y=if(!is.null(args$y_train)) args$y_train[,1] else NULL,groups=group),
        error=function(e) e)
      if(inherits(res,"error")){
        showNotification(paste("The folds could not be used:",conditionMessage(res)),type="error",duration=10)
        return(NULL)
      }
      if(!is.null(args$y_train)&&is.numeric(args$y_train[,1])){
        res<-cv_records_by_fold(res)
      }
      empty<-names(res)[vapply(res,function(cv){
        te<-cv$records[grep("^test_",colnames(cv$records))]
        length(te)>0&&any(as.matrix(te)<1)
      },logical(1))]
      attr(res,"hexagon")<-NA
      attr(res,"selection")<-"Factor-Attribute"
      cvsp_scheme_cache(list(key=NULL,result=NULL))
      cvsp_plot_cache(new.env(parent=emptyenv()))
      cvsp_scheme(res)
      cvsp_saved_cols(cols)
      updateTabsetPanel(session,"spatial_cv_tabs",selected="create")
      showNotification(paste0("Spatial CV scheme set from the Factor-Attribute: ",paste(cols,collapse=", "),"."),type="message",duration=6)
      if(!is.null(args$y_train)&&!is.numeric(args$y_train[,1])&&length(empty)){
        showNotification(paste0("Some test folds have no observations of a class (",paste(empty,collapse=", "),"). See the record table."),type="warning",duration=10)
      }
    })



    observe({
      shinyjs::toggle('cvsp_group',condition=is.numeric(vals$trainSL_args$y_train[,1]))
    })

    observeEvent(input$down_cvsp_sizeeval,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic<-vals$cvsp_plot02
      callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Spatial CV Plot",datalist_name=NULL,name_c="Spatial-CV-plot",file=NULL)
    })

    observeEvent(input$down_cvsp_scheme,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic<-vals$cvsp_plot01
      callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Spatial CV Plot",datalist_name=NULL,name_c="Spatial-CV-plot",file=NULL)
    })
    observeEvent(input$down_cvsp_scheme_tab,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic<-vals$cvsp_plot01_tab
      callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Spatial CV Plot",datalist_name=NULL,name_c="Spatial-CV-plot-table",file=NULL)
    })


    observeEvent(input$down_cvsp_scheme00,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic<-vals$cvsp_plot00
      callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Spatial CV Plot",datalist_name=NULL,name_c="Spatial-CV-plot",file=NULL)
    })
    observeEvent(input$down_cvsp_scheme_tab00,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic<-vals$cvsp_plot00_tab
      callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Spatial CV Plot",datalist_name=NULL,name_c="Spatial-CV-plot-table",file=NULL)
    })
    cvsp_run_key<-function(){
      paste(
        input$cvsp_k,
        input$cvsp_size,
        input$cvsp_selection,
        input$cvsp_iteration,
        input$cvsp_repeats,
        input$cvsp_seed,
        input$cvsp_hexagon,
        input$cvsp_group,
        sep="|"
      )
    }
    observeEvent(input$run_cv_spatial,{
      req(!is.na(input$cvsp_size))

      key<-cvsp_run_key()
      cached<-cvsp_scheme_cache()
      if(!is.null(cached$result) && identical(cached$key,key)){
        cvsp_scheme(cached$result)
        output$cvsp_size_warning<-renderUI({NULL})
        return(NULL)
      }

      sf_dat<-sfdata_or_null()
      req(sf_dat)
      if(is.numeric(sf_dat$y)){
        if(!isTRUE(input$cvsp_group>=2)){
          showNotification("Groups must be 2 or more.",type="warning")
          return(NULL)
        }
        y<-sf_dat$y
        if(anyNA(y)){
          showNotification("The response (Y) has missing values: remove them before creating the spatial CV scheme.",type="error")
          return(NULL)
        }
        sf_dat$y <- cut(y, unique(quantile(y, probs = seq(0, 1, length.out = input$cvsp_group))),
                        include.lowest = TRUE)
      }



      regression<-is.numeric(sfdata_or_null()$y)
      res<-tryCatch(
        withCallingHandlers(
          cv_spatial3(
            x = sf_dat,
            k = input$cvsp_k,
            column = "y",
            size = input$cvsp_size,
            selection = input$cvsp_selection,
            iteration = input$cvsp_iteration,
            hexagon=input$cvsp_hexagon,
            repeats=input$cvsp_repeats,
            seed=input$cvsp_seed
          ),
          # regression: the groups of Y are not classes, their absence in a fold is not reported
          warning=function(w){
            if(regression&&is_class_count_warning(conditionMessage(w))) invokeRestart("muffleWarning")
          }
        ),
        error=function(e) e
      )
      if(regression&&!inherits(res,"error")){
        res<-cv_records_by_fold(res)
      }
      if(inherits(res,"error")){
        cvsp_scheme(NULL)
        vals$cvsp<-NULL
        cvsp_scheme_cache(list(key=NULL,result=NULL))
        cvsp_plot_cache(new.env(parent=emptyenv()))
        output$cvsp_size_warning<-renderUI({
          div(
            class='alert_warning',
            div(
              style="font-size: 12px; ",
              em(paste0(
                "Spatial CV could not be created: ",
                conditionMessage(res),
                " Try reducing the number of folds (k) or using a smaller block size."
              ))
            )
          )
        })
        shiny::showNotification(
          paste0("Spatial CV could not be created: ", conditionMessage(res)),
          type = "error"
        )
        return(NULL)
      }
      output$cvsp_size_warning<-renderUI({NULL})
      attr(res,"hexagon")<-input$cvsp_hexagon
      attr(res,"selection")<-input$cvsp_selection
      cvsp_scheme_cache(list(key=key,result=res))
      cvsp_plot_cache(new.env(parent=emptyenv()))
      cvsp_scheme(res)

    })
    # a scheme created with Create is discarded when its parameters change (the cache keeps it:
    # going back to the same parameters and clicking Create restores it without recomputing)
    observeEvent(cvsp_run_key(),ignoreInit = T,{
      cached<-cvsp_scheme_cache()
      req(!is.null(cvsp_scheme()))
      req(!is.null(cached$key))
      req(identical(cvsp_scheme(),cached$result))
      if(!identical(cvsp_run_key(),cached$key)){
        cvsp_scheme(NULL)
        vals$cvsp<-NULL
      }
    })

    output$cv_spatial_result<-renderUI({

      req(!is.null(cvsp_scheme()))
      div(
        cv_scheme_kept_note(),
        div(style="background: #dbf4ffff; padding: 10px; font-size: 12px",
            cvsp_scheme_info(cvsp_scheme()),
            div(pickerInput(ns("cvsp_showrepeat"),"Show Repeat:",names(cvsp_scheme())))
        ),
        if(is.null(attr(cvsp_scheme(),"source"))){
          div(style="display: flex; align-items: flex-end; gap: 8px; margin-top: 8px; font-size: 12px",
              textInput(ns("cvsp_fold_prefix"),span("Column prefix",tipright("The folds are saved in the Factor-Attribute of the X Datalist, one column per repeat (prefix_Rep1, prefix_Rep2...). Other models (other algorithms, or another Y of the same observations) can then use exactly the same folds in the 'Folds from Factor-Attribute' tab.")),value="spcv",width="140px"),
              div(style="margin-bottom: 15px",actionButton(ns("cvsp_save_folds"),span(icon("fas fa-save"),"Save folds to Factor-Attribute"),style="font-size: 12px"))
          )
        },
        uiOutput(ns('cv_spatial_out1'))
      )

    })
    observeEvent(input$run_cv_spatial,{
      if(is.na(input$cvsp_size)){
        output$cvsp_size_warning<-renderUI({
          div(
            class='alert_warning',
            div(
              style="font-size: 12px; ",
              em("No spatial block size was provided. Please enter a block size manually or use the 'Size Evaluation Tool' tab to explore candidate values.")
            )

          )
        })
      } else{
        output$cvsp_size_warning<-renderUI({NULL})
      }
    })
    observeEvent(input$cvsp_size,{
      if(!is.na(input$cvsp_size)){
        if(input$cvsp_size>0)
          output$cvsp_size_warning<-renderUI({NULL})
      }
    })
    observeEvent(input$cvsp_hexagon,{
      updateCheckboxInput(session,"cvsp_hexagon2",value=input$cvsp_hexagon)
    })
    observeEvent(input$cvsp_selection,{
      updatePickerInput(session,"cvsp_selection2",selected=input$cvsp_selection)
    })
    observeEvent(input$cvsp_k,{
      updateNumericInput(session,"cvsp_k2",value=input$cvsp_k)
    })

    observeEvent(input$cvsp_iteration,{
      updatePickerInput(session,"cvsp_iteration2",selected=input$cvsp_iteration)
    })
    observeEvent(input$spatialBlocks_module, {
      addResourcePath("imesc_www","inst/www")  # figures of the How it works tab
      start_spatial_validation()
      # the current scheme is kept: opening the window to look at it must not discard it (it is
      # cleared when its parameters or the training data change)
      vals$cv_window_open<-(if(is.null(vals$cv_window_open)) 0 else vals$cv_window_open)+1
      showModal(modal_cvsp())
    })

    # Temporal-Attribute is the default time source when the X Datalist has one
    default_time_source<-function(){
      data_x<-vals$trainSL_args$data_x
      if(is.null(data_x)||!data_x%in%names(vals$saved_data)) return("numeric")
      time_attr<-attr(vals$saved_data[[data_x]],"time")
      if(!is.null(time_attr)&&ncol(as.data.frame(time_attr))>0) "time" else "numeric"
    }
    # inputs of a validation window (module id) as they were when it was closed: the window
    # opens again with them, so the scheme created with them is not discarded
    cv_window_inputs<-function(id){
      nms<-c("time_source","validation_type","initial_train_blocks","horizon_blocks","gap_blocks","step_blocks",
             "temporal_window","rolling_train_blocks","temporal_scheme_plot_type","time_block_width","time_block_unit")
      out<-lapply(nms,function(n) isolate(input[[paste0(id,"-",n)]]))
      names(out)<-nms
      out[!vapply(out,is.null,logical(1))]
    }
    # the buttons that open the windows say whether a scheme already exists
    observe({
      updateActionButton(session,"spatialBlocks_module",label=if(is.null(vals$cvsp)) "Create New Spatial CV scheme" else "View / edit Spatial CV scheme")
      updateActionButton(session,"temporalValidation_module",label=if(is.null(vals$cvt)) "Create New Temporal CV scheme" else "View / edit Temporal CV scheme")
      updateActionButton(session,"spatiotemporalValidation_module",label=if(is.null(vals$cvst)) "Create New Spatiotemporal CV scheme" else "View / edit Spatiotemporal CV scheme")
    })
    observeEvent(input$temporalValidation_module,{
      addResourcePath("imesc_www","inst/www")  # figures of the How it works tab
      start_temporal_validation()
      vals$cv_window_open<-(if(is.null(vals$cv_window_open)) 0 else vals$cv_window_open)+1
      showModal(
        modalDialog(
          title = "Temporal Cross-Validation",
          easyClose = TRUE,
          size = "l",
          cv_window_script(),
          temporal_validation$ui(ns("temporal_validation"),time_source=default_time_source(),cur=cv_window_inputs("temporal_validation")),
          footer = tagList(
            modalButton("Close")
          )
        )
      )
    })
    observeEvent(input$spatiotemporalValidation_module,{
      addResourcePath("imesc_www","inst/www")  # figures of the How it works tab
      start_spatiotemporal_validation()
      vals$cv_window_open<-(if(is.null(vals$cv_window_open)) 0 else vals$cv_window_open)+1
      showModal(
        modalDialog(
          title = "Spatiotemporal Cross-Validation",
          easyClose = TRUE,
          size = "l",

          cv_window_script(),
          spatiotemporal_validation$ui(ns("spatiotemporal_validation"),cvst_params,time_source=default_time_source(),cur=cv_window_inputs("spatiotemporal_validation")),
          footer = tagList(
            modalButton("Close")
          )
        )
      )
    })

    modal_cvsp<-function(){
      modalDialog(
        title = "Spatial Cross-Validation",
        easyClose = TRUE,
        size = "l",

        cv_window_script(),
        uiOutput(ns("spatial_cv")),

        footer = tagList(
          modalButton("Close")
        )
      )
    }

    output$cvsp_sizeeval_summary <- DT::renderDT({

      req(!is.null(result_cvsp_sizeeval()$summary))
      DT::datatable(
        result_cvsp_sizeeval()$summary,
        extensions = c("FixedColumns"),
        rownames = TRUE,
        class = "nowrap compact",
        width = "100%",
        options = list(
          dom = "t",
          paging = FALSE,
          info = FALSE,
          ordering = TRUE,
          autoWidth = FALSE,
          scrollX = TRUE,
          scrollY = "120px",
          scrollCollapse = TRUE,
          fixedColumns = list(
            leftColumns = 2,
            rightColumns = 0
          ),
          columnDefs = list(
            list(width = "70px", targets = 0),
            list(width = "90px", targets = 1),
            list(width = "90px", targets = 2)
          )
        ),
        callback = DT::JS(
          "setTimeout(function(){",
          "  table.columns.adjust().draw(false);",
          "  if (table.fixedColumns && typeof table.fixedColumns().relayout === 'function') {",
          "    table.fixedColumns().relayout();",
          "  }",
          "}, 300);"
        )
      )

    })
    output$cvsp_sizeeval_out<-renderUI({

      wars<-attr(result_cvsp_sizeeval(),"warnings")
      errs<-attr(result_cvsp_sizeeval(),"errors")


      div(
        style="padding-top: 10px",
        if(length(result_cvsp_sizeeval())>0)
          div(strong("Best Block Size: "),result_cvsp_sizeeval()$best_result$size, em("meters")),
        if(!is.null(wars)){
          div(class = "alert_warning",style="padding: 2px",
              lapply(attr(result_cvsp_sizeeval(),"warnings"),div))
        },
        if(!is.null(errs)){
          div(
            class="alert alert-danger",role="alert",
            icon("triangle-exclamation"),lapply(errs,div)
          )
        },
        if(length(result_cvsp_sizeeval())>0){
          div(


            h4(strong("Spatial Block Scheme Summary:")),
            div(style="display: flex; gap: 40px",
                div(style="background: #dbf4ffff; padding: 10px; font-size: 12px",
                    div(strong("N\u00ba Folds:"),result_cvsp_sizeeval()$best_cv$k),
                    div(strong("Suggested size:"),result_cvsp_sizeeval()$best_result$size, "meters"),
                    div(strong("Hexagon:"),result_cvsp_sizeeval()$best_result$hexagon),
                    div(strong("Selection:"),result_cvsp_sizeeval()$best_result$selection),
                    div(pickerInput(ns("cvsp_showrepeat2"),"Show Repeat:",names(result_cvsp_sizeeval()$best_cv_list)))
                ),
                div(align="center",style="padding-top: 20px",
                    actionButton(ns("use_this_cvsp"),"Use this scheme"), class="save_changes")
            ),
            uiOutput(ns("cvsp_evalplot")),



          )
        })

    })
    best_cvspatial<-reactiveVal()
    best_cvst_spatial<-reactiveVal()
    cvst_size_scheme<-reactiveVal()

    observeEvent(result_cvsp_sizeeval(),{
      req(!is.null(result_cvsp_sizeeval()$best_result$size))
      best_cvspatial(result_cvsp_sizeeval()$best_cv_list)
    })



    observeEvent(input$use_this_cvsp,{
      best<-best_cvspatial()
      req(length(best)>0)
      attr(best,"hexagon")<-result_cvsp_sizeeval()$best_result$hexagon
      attr(best,"selection")<-result_cvsp_sizeeval()$best_result$selection
      cvsp_scheme(best)
      removeModal()
    })
    result_cvsp_sizeeval<-reactiveVal()
    result_cvst_sizeeval<-reactiveVal()
    get_sfdata<-reactive({
      args<-vals$trainSL_args
      x<-args$x_train
      y<-args$y_train[,1]
      req(NROW(x)>0)
      req(isTRUE(args$data_x%in%names(vals$saved_data)))

      data_x=vals$saved_data[[args$data_x]]
      coords<-attr(data_x,"coords")
      # every observation of X needs its coordinates (IDs of X missing in the Coords-Attribute
      # would become NA)
      validate(need(NROW(coords)>0&&all(rownames(x)%in%rownames(coords)),
                    "Spatial CV needs the coordinates (Coords-Attribute of the X Datalist) of every observation of X."))
      coords<-coords[rownames(x),,drop=FALSE]
      validate(need(!anyNA(coords),"Spatial CV: some observations of X have missing coordinates (NA)."))

      grid_coord<-data.frame(coords,y)
      sf_dat <- sf::st_as_sf(grid_coord, coords = colnames(coords), crs = 4326)
      sf_dat <- sf::st_transform(sf_dat, 3857)
      sf_dat
    })
    # the same in an observer: the reason is shown as a notification
    sfdata_or_null<-function(){
      tryCatch(get_sfdata(),error=function(e){
        if(nzchar(conditionMessage(e))) showNotification(conditionMessage(e),type="error",duration=8)
        NULL
      })
    }
    observeEvent(input$run_size_eval,{
      sf_dat<-sfdata_or_null()
      req(sf_dat)
      if(is.na(input$cvsp_size_min)){
        cvsp_size_min<-NULL
      } else{
        cvsp_size_min<-input$cvsp_size_min
      }

      if(is.na(input$cvsp_size_max)){
        cvsp_size_max<-NULL
      } else{
        cvsp_size_max<-input$cvsp_size_max
      }
      seed = input$cvsp_seed2
      if(is.na(seed)){
        seed<-NULL
      }
      if(is.numeric(sf_dat$y)){
        y<-sf_dat$y
        sf_dat$y <- cut(y, unique(quantile(y, probs = seq(0, 1, length.out = input$cvsp_group2))),
                        include.lowest = TRUE)
      }



      res_size <- size_evaluation(
        sf_dat = sf_dat,
        column = "y",
        k = input$cvsp_k2,
        n_sizes = input$cvsp_n_sizes,
        size_min = cvsp_size_min,
        size_max = cvsp_size_max,
        range_multiplier = c(input$cvsp_range_mult_min,
                             input$cvsp_range_mult_max),
        min_blocks_per_fold = input$cvsp_min_blocks_per_fold,
        selection = input$cvsp_selection2,
        iteration = input$cvsp_iteration2,
        hexagon =input$cvsp_hexagon2,
        seed = seed,
        repeats = input$cvsp_repeats2
      )


      result_cvsp_sizeeval(res_size)

    })

    vals$cur_cvsp_selection<-NULL
    observeEvent(input$cvsp_selection,{
      vals$cur_cvsp_selection<-input$cvsp_selection
    })
    cv_folds_checker_observer(input,session,"cvsp_selection","cvsp_k")
    observeEvent(input$cvsp_selection,{
      if(input$cvsp_selection%in%c('checkerboard','predefined' ))
        updateCheckboxInput(session,"cvsp_hexagon",value=F)
    })
    observeEvent(input$cvsp_selection2,{
      if(input$cvsp_selection2%in%c('checkerboard','predefined' )){
        updateCheckboxInput(session,"cvsp_hexagon2",value=F)
      }
    })

    cvsp_scheme<-reactiveVal()
    cvsp_scheme_cache<-reactiveVal(list(key=NULL,result=NULL))
    cvsp_plot_cache<-reactiveVal(new.env(parent=emptyenv()))
    cvsp_scheme_key<-function(scheme){
      if(is.null(scheme) || length(scheme)==0){
        return("none")
      }
      paste(
        scheme[[1]]$k,
        scheme[[1]]$size,
        attr(scheme,"hexagon"),
        attr(scheme,"selection"),
        length(scheme),
        paste(names(scheme),collapse=","),
        sep="|"
      )
    }
    cached_cvsp_plot<-function(name, repeat_id, plot_fun){
      req(repeat_id)
      scheme<-cvsp_scheme()
      req(!is.null(scheme))
      key<-paste(name,cvsp_scheme_key(scheme),repeat_id,sep="|")
      cache<-cvsp_plot_cache()
      if(exists(key,envir=cache,inherits=FALSE)){
        return(get(key,envir=cache,inherits=FALSE))
      }
      plot<-plot_fun()
      assign(key,plot,envir=cache)
      plot
    }
    temporal_validation_started<-reactiveVal(FALSE)
    spatial_size_started<-reactiveVal(FALSE)
    spatiotemporal_validation_started<-reactiveVal(FALSE)

    start_temporal_validation<-function(){
      if(!isTRUE(temporal_validation_started())){
        temporal_validation$server("temporal_validation",vals)
        temporal_validation_started(TRUE)
      }
    }
    start_spatial_validation<-function(){
      if(!isTRUE(spatial_size_started())){
        spatial_size_evaluation$server(
          "cvsp_size_eval",
          vals = vals,
          cvsp_params = cvsp_params,
          result_cvsp_sizeeval = result_cvsp_sizeeval,
          best_cvspatial = best_cvspatial,
          cvsp_scheme = cvsp_scheme,
          get_sfdata = get_sfdata,
          y_is_numeric = reactive({
            !is.null(vals$trainSL_args$y_train) &&
              is.numeric(vals$trainSL_args$y_train[,1])
          })
        )
        spatial_size_started(TRUE)
      }
    }
    start_spatiotemporal_validation<-function(){
      if(!isTRUE(spatiotemporal_validation_started())){
        spatiotemporal_validation$server(
          "spatiotemporal_validation",
          vals = vals,
          cvst_params = cvst_params,
          result_cvst_sizeeval = result_cvst_sizeeval,
          best_cvst_spatial = best_cvst_spatial,
          cvst_size_scheme = cvst_size_scheme,
          get_sfdata = get_sfdata
        )
        spatiotemporal_validation_started(TRUE)
      }
    }
    observeEvent(input$method,{
      if(identical(input$method,"time_cv")){
        start_temporal_validation()
      }
      if(identical(input$method,"spat_cv")){
        start_spatial_validation()
      }
      if(identical(input$method,"st_cv")){
        start_spatiotemporal_validation()
      }
    },ignoreInit = FALSE)

    output$cvsp_scheme_summary <- renderUI({
      req(input$method=="spat_cv")
      if(is.null(attr(vals$saved_data[[vals$trainSL_args$data_x]],"coords"))){
        return(
          div(style="padding: 10px; background: #fdecea; font-size: 12px;",
              "Error: Spatial Scheme not available. Coords-Attribute not found in the Training Datalist"
          )

        )
      }

      if (is.null(cvsp_scheme())) {
        div(style="padding: 10px; background: #fff8dbff; font-size: 12px;",
            em("No spatial cross-validation scheme has been created yet. Click 'Create New Spatial CV scheme' below.")
        )
      } else{
        div(style="background-color:#dbf4ffff; padding: 10px; font-size: 12px; display: flex; gap: 5px",
            div(
              div(strong("Spatial CV scheme:")),
              cvsp_scheme_info(cvsp_scheme())
            ),
            div(actionButton(ns("cv_details"),"See Details", style="padding: 2px; font-size: 12px"))


        )

      }
    })
    output$cvt_scheme_summary <- renderUI({
      req(input$method=="time_cv")
      if (is.null(vals$cvt)) {
        div(style="padding: 10px; background: #fff8dbff; font-size: 12px;",
            em("No temporal cross-validation scheme has been created yet. Click 'Create New Temporal CV scheme' below.")
        )
      } else{
        params<-attr(vals$cvt,"params")
        stcv<-params$stcv
        div(style="background-color:#dbf4ffff; padding: 10px; font-size: 12px",
            div(strong("Temporal CV scheme:")),
            div(strong("Scheme: "), cv_scheme_label(params$validation_type)),
            div(strong("Time source: "), params$time_source),
            div(strong("Time variable: "), params$time_var),
            div(strong("Temporal blocks: "), stcv$meta$n_time_blocks),
            if(identical(params$time_block_mode,"factor")) div(strong("Blocks from: "), stcv_block_definition(params)),
            div(strong("Generated splits: "), length(vals$cvt$index))
        )

      }
    })



    output$cvst_scheme_summary <- renderUI({
      req(input$method=="st_cv")

      if (is.null(vals$cvst)) {
        div(style="padding: 10px; background: #fff8dbff; font-size: 12px;",
            em("No spatiotemporal cross-validation scheme has been created yet. Click 'Create New Spatiotemporal CV scheme' below.")
        )
      } else{
        params<-attr(vals$cvst,"params")
        stcv<-params$stcv
        div(style="background-color:#dbf4ffff; padding: 10px; font-size: 12px",
            div(strong("Spatiotemporal CV scheme:")),
            div(strong("Scheme: "), cv_scheme_label(params$validation_type)),
            div(strong("Spatial folds: "), params$k_spat, if(length(params$spatial_source)) paste0(" (Factor-Attribute: ",params$spatial_source,")")),
            div(strong("Temporal blocks: "), stcv$meta$n_time_blocks),
            if(identical(params$time_block_mode,"factor")) div(strong("Blocks from: "), stcv_block_definition(params)),
            if(!length(params$spatial_source)) div(strong("Cell size: "), params$cellsize, " meters"),
            div(strong("Generated splits: "), length(vals$cvst$index))
        )

      }
    })
    output$cvsp_scheme_details<-renderUI({
      div(style="min-width: 800px",
          div(

            column(4,class="mp0",
                   box_caret(ns("cvsp_details01a"),
                             title="Parameters",
                             div(
                               style="background: #dbf4ffff; padding: 10px; font-size: 12px",
                               cvsp_scheme_info(cvsp_scheme()),
                               div(pickerInput(ns("cvsp_detail_showrepeat"),"Show Repeats",names(cvsp_scheme())))

                             )),
            ),

            column(8,class="mp0",
                   uiOutput(ns("cvsp_scheme_details_plot"))
            )
          )

      )
    })
    observeEvent(input$cv_details,{
      showModal(
        modalDialog(
          size ="xl",
          easyClose = T,
          title="Selected Spatial CV scheme",
          uiOutput(
            ns('cvsp_scheme_details')
          )
        )
      )
    })
    # Validation schemes store row positions of the training data. They are cleared
    # when the training setup changes (X Datalist, training IDs, Y or partition);
    # column filters and tuning settings keep them.
    last_setup<-reactiveVal(NULL)
    observeEvent(vals$trainSL_args,{
      sig<-sl_setup_signature(vals$trainSL_args)
      changed<-!is.null(last_setup())&&!identical(last_setup(),sig)
      last_setup(sig)
      stale<-function(scheme) !is.null(scheme)&&!identical(attr(scheme,"setup"),sig)
      cleared<-character(0)
      if(stale(vals$cvsp)||(changed&&!is.null(cvsp_scheme()))){
        cleared<-c(cleared,"spatial")
      }
      if(changed||stale(vals$cvsp)){
        cvsp_scheme(NULL)
        cvsp_scheme_cache(list(key=NULL,result=NULL))
        cvsp_plot_cache(new.env(parent=emptyenv()))
        vals$cvsp<-NULL
        result_cvsp_sizeeval(NULL)
        result_cvst_sizeeval(NULL)
        vals$cur_cvsp_size<-NA
        updateNumericInput(session,"cvsp_size",value=NA)
      }
      if(stale(vals$cvt)){
        vals$cvt<-NULL
        vals$cvt_temporal_splits<-NULL
        cleared<-c(cleared,"temporal")
      }
      if(stale(vals$cvst)){
        vals$cvst<-NULL
        vals$cvst_splits<-NULL
        cleared<-c(cleared,"spatiotemporal")
      }
      if(length(cleared)){
        showNotification(
          paste0("The ",paste(cleared,collapse=", ")," CV scheme was cleared because the training data changed (X Datalist, observations, Y or partition). Create it again for the current setup."),
          type="warning",duration=10
        )
      }
    })
    output$label_cv<-renderUI({
      req(input$method)
      if(input$method=='boot'){
        label=span("Number",tipright("the number of resampling iterations"))
        value=99
      } else if(input$method=='LGOCV'){
        label=span("Number of splits",tipright("number of random training/test splits; each split trains with the Percentage of the observations"))
        value=5
      } else{
        label=span("CV folds",tipright("number of folds"))
        value=5
      }
      label

    })


    output$cvsp_scheme_details_plot<-renderUI({
      by_class<-isTRUE(tryCatch(fold_records_by_class(cvsp_scheme()[[1]]$records),error=function(e) TRUE))
      div(
        box_caret(ns("cvsp_details01"),
                  title="Folds",
                  button_title=actionLink(ns('down_cvsp_scheme'),'Download plot',icon('download')),
                  div(
                    renderPlot({
                      vals$cvsp_plot01<-cached_cvsp_plot(
                        "detail_folds",
                        input$cvsp_detail_showrepeat,
                        function() cv_plot2(cvsp_scheme(),x=get_sfdata(), repeats=input$cvsp_detail_showrepeat)
                      )
                      vals$cvsp_plot01
                    })
                  )
        ),
        box_caret(ns("cvsp_details01tab"),
                  title=if(by_class) "Class Distribution" else "Records per fold",
                  button_title=actionLink(ns('down_cvsp_scheme_tab'),'Download plot',icon('download')),
                  div(
                    renderPlot({
                      vals$cvsp_plot01_tab<-cached_cvsp_plot(
                        "detail_heatmap",
                        input$cvsp_detail_showrepeat,
                        function() plot_fold_records(cvsp_scheme()[[input$cvsp_detail_showrepeat]]$records)
                      )
                      vals$cvsp_plot01_tab
                    })
                  )
        )
      )
    })
    output$cv_spatial_out1<-renderUI({
      div(

        box_caret(ns("cvsp_details00"),
                  title="Folds",
                  button_title=actionLink(ns('down_cvsp_scheme00'),'Download plot',icon('download')),
                  div(
                    renderPlot({
                      vals$cvsp_plot00<-cached_cvsp_plot(
                        "modal_folds",
                        input$cvsp_showrepeat,
                        function() cv_plot2(cvsp_scheme(),x=get_sfdata(),repeats=input$cvsp_showrepeat)
                      )
                      vals$cvsp_plot00
                    })
                  )
        ),
        box_caret(ns("cvsp_details00tab"),
                  title="Record table",
                  button_title=actionLink(ns('down_cvsp_scheme_tab00'),'Download plot',icon('download')),
                  div(
                    renderPlot({
                      vals$cvsp_plot00_tab<-cached_cvsp_plot(
                        "modal_heatmap",
                        input$cvsp_showrepeat,
                        function() plot_fold_records(cvsp_scheme()[[input$cvsp_showrepeat]]$records)
                      )
                      vals$cvsp_plot00_tab
                    })
                  )
        )

      )
    })
    output$cvsp_evalplot<-renderUI({


      div(
        renderPlot({
          vals$cvsp_plot02<-cv_plot2(
            best_cvspatial(),
            x=get_sfdata(),
            repeats=input$cvsp_showrepeat2
          )

          vals$cvsp_plot02
        }),
        DT::renderDT({

          DT::datatable(
            best_cvspatial()[[input$cvsp_showrepeat2]]$records,
            extensions = c("FixedColumns"),
            rownames = TRUE,
            class = "nowrap compact",
            width = "100%",
            options = list(
              dom = "t",
              paging = FALSE,
              info = FALSE,
              ordering = TRUE,
              autoWidth = FALSE,
              scrollX = TRUE,
              scrollY = "120px",
              scrollCollapse = TRUE,
              fixedColumns = list(
                leftColumns = 1,
                rightColumns = 0
              )

            )
          )

        })
      )
    })

    result<-reactive({
      list(
        seed=input$seed,
        method=input$method,
        cv=input$cv,
        repeats=input$repeats,
        pleaves=input$pleaves,
        selfinal=input$selfinal,
        adap_min=input$adap_min,
        adap_alpha=input$adap_alpha,
        adap_method=input$adap_method,
        adap_complete=input$adap_complete
      )
    })
    observeEvent(cvsp_scheme(),{
      req(!is.null(cvsp_scheme()))
      cvsp<-cvsp_scheme()
      caret_folds <- repeated_blockcv_to_caret_from_list(cvsp)
      attr(caret_folds,"params")<-list(k=cvsp_scheme()[[1]]$k,
                                       size=cvsp_scheme()[[1]]$size,
                                       hexagon=attr(cvsp_scheme(),"hexagon"),
                                       selection=attr(cvsp_scheme(),"selection"),
                                       repeats=length(cvsp_scheme()),
                                       spcv=cvsp_scheme(),
                                       source=attr(cvsp_scheme(),"source"),
                                       sf_dat=get_sfdata())
      attr(caret_folds,"setup")<-sl_setup_signature(vals$trainSL_args)
      vals$cvsp<-caret_folds
    })


    observeEvent(result(),{
      vals$box_caret4_args<-result()
    })

    return(NULL)

  })
}
get_cm_impact<-function(predtable,var){
  req(is.data.frame(predtable))
  req(nrow(predtable)>1)

  rands_lis<-split(predtable,predtable$var)
  res<-rands_lis[[var]]
  dft<-table(Observed=res$obs,Predicted=res$pred)
  dft
}
rf_oob_pred<-function(forest, X) {
  if(is.null(forest$inbag)){
    return(predict(forest, X))
  }
  if(forest$problemType=="Classification"){
    preds = predict(forest, X, predict.all=TRUE)
    oob = forest$inbag==0
    predind<-  preds$individual
    predind[which(!oob)]<-NA
    res<-apply(predind,1,function(x){
      names(which.max(table(x[!is.na(x)])))
    })
    res<-factor(res,levels=forest$obsLevels)
    return(res)
  } else{
    preds = predict(forest, X, predict.all=TRUE)
    oob = forest$inbag==0
    oob[which(!oob)] = NA
    preds.oob = rowMeans(oob*preds$individual, na.rm=T)
    preds.oob
  }

}
permutation_importance3<-function(model, n_permutations = 99, num_cores = 1,session=MockShinySession$new(),seed=NA,replace=F) {
  if (num_cores < 1) {
    stop("num_cores must be a positive integer.")
  }
  if(is.na(seed)){seed=NULL}

  data <- model$trainingData
  predictors <- colnames(data)[colnames(data) != ".outcome"]
  obs <- data[,".outcome"]
  train <- data[predictors]
  var_metrics <- vector("list", length(predictors))
  max <- length(predictors)*n_permutations
  start <- 1
  set.seed(seed) # Setting seed for reproducibility
  seeds<-runif(length(predictors)*n_permutations,min=min(.Random.seed),max=max(.Random.seed))
  seeds<-split(seeds,rep(seq_along(predictors),each=length(n_permutations)))


  if(inherits(model$finalModel,"randomForest")){
    pred_train <- rf_oob_pred(model$finalModel, train)
  } else{
    pred_train <- predict(model, train)
  }

  withProgress(min=1,max=max,message="Running... ",session =session ,{
    var_metrics<-list()
    for (i in seq_along(predictors)) {

      var <- predictors[i]
      metrics <- vector("list", n_permutations)

      rj<-list()
      for(j in seq_len(n_permutations)){
        incProgress(1,paste0("Randomizing...",var),session =session )
        newdata <- train
        set.seed(seeds[[i]][j])
        newdata[, var] <- sample(train[, var],replace=replace)
        if(inherits(model$finalModel,"randomForest")){
          pred <- rf_oob_pred(model$finalModel, newdata)
        } else{
          pred <- predict(model, newdata)
        }
        df<-data.frame(var = var, pred = pred, obs = obs, rep = j,pred_train=pred_train)
        rj[[j]]<-df
      }

      var_metrics[[i]] <- do.call(rbind,rj)
    }
  })


  predtable<-do.call(rbind, var_metrics)
  predtable
}
permimp_metric<-function(predtable, m,metric="Accuracy", class=F, newdata=NULL,obc=NULL,session=MockShinySession$new()){
  actual<-NULL
  metric<-ifelse(m$modelType=='Regression','Rsquared','Accuracy')

  if(!'pred_train'%in%colnames(predtable)){
    train<-getdata_model(m)
    if(inherits(m$finalModel,"randomForest")){
      pred_train <- rf_oob_pred(m$finalModel, train)
    } else{
      pred_train <- predict(m, train)
    }
    predtable$pred_train<-rep(rep(pred_train,max(predtable$rep)),ncol(train))
  }


  if(isFALSE(class)){
    to_split<-predtable[c("var",'rep')]
  } else{
    to_split<-predtable[c("var",'obs','rep')]
  }
  rands_lis<-split(predtable,to_split)
  withProgress(
    min=1,
    max=length(rands_lis),
    session=session,
    message="Calculating metrics...",{
      remetric<-list()
      for(i in seq_along(rands_lis)){

        incProgress(1,   session=session)
        #print(paste0(i,"/",length(rands_lis)))
        xx<-rands_lis[[i]]
        pred_metric=as.vector(c(caret::postResample(xx$pred,xx$obs)[metric]))
        var=xx$var
        rep=xx$rep
        obs=xx$obs
        pred_train=xx$pred_train
        actual_metric<-as.vector(c(caret::postResample(pred_train,obs)[metric]))
        remetric[[i]]<-data.frame(var,pred_metric,actual_metric,rep,obs,pred_train)


      }

    })

  metrics<-data.frame(do.call(rbind,remetric))



  metrics
}
sig_feature<-function(permimp,m){
  metric<-ifelse(m$modelType=='Regression','Rsquared','Accuracy')
  obs<- getdata_model(m,"test")
  testdata<-attr(m,"test")

  if(!'pred_train'%in%colnames(permimp)){
    train<-getdata_model(m)
    if(inherits(m$finalModel,"randomForest")){
      pred_train <- rf_oob_pred(m$finalModel, train)
    } else{
      pred_train <- predict(m, train)
    }
    permimp$pred_train<-rep(rep(pred_train,max(permimp$rep)),ncol(train))
  }
  colnames(permimp)[2]<-metric

  lis<-perfs<-split(permimp,permimp$var)

  res<-list()
  for(i in seq_along(lis)){
    x<-lis[[i]]
    permuted_values<-x[,metric]
    actual_value<-unique(x$actual_metric)
    p_value<-pnorm(actual_value,mean=mean(permuted_values), sd=sd(permuted_values), lower.tail = F)
    p_result<-p_value
    p_result
    xmean<-mean(permuted_values)
    res[[i]]<-data.frame(var=x$var[1],
                         actual_value=actual_value,
                         mean=xmean,
                         sd=sd(permuted_values),
                         dff=actual_value-xmean,
                         p_value=p_result)


  }

  #res<-sapply(lis,function(x){})
  perm_summary<-data.frame(do.call(rbind,res))

  colnames(perm_summary)<-c(
    "var",
    'obs_metric',
    paste0("mean_perm_",metric),
    paste0("sd_perm",metric),
    paste0("obs_metric - ",paste0("mean_perm",metric)),
    "p_value")

  perm_summary

}
perm_add_sig<-function(perm_summary,sig,sig_value){
  perm_summary$sig<-""

  sigs<-which(perm_summary$p_value<sig_value)
  if(length(sigs)>0){
    perm_summary$sig[sigs]<-"*"
  }
  perm_summary
}
permutation_importance<-list()
permutation_importance$ui<-function(id){
  ns<-NS(id)


  div(
    strong("Permutation importance", tiphelp_icon(actionLink(ns("feaimp_help"),icon("fas fa-question-circle")),"Click for more details", "right")),
    div(style="display: flex",class="inline_pickers well3 color_box",
        div(style="width: 20px;height: 20px;background:#c3cc74ff;display:inline-block;margin-top: -5px;margin-left: -5px"),
        numericInput(ns("feat_rep"),span("+ Iterations:",tipright("Number of iterations for randomizing each variable")), value=99, step=1,width='200px'
        ),
        numericInput(ns("feat_seed"),span("+ Seed:",tipright("seed for genereating reproducible results")), value=1, step=1,width='180px'),

        div(id=ns('run_btn'),actionButton(ns("run_feat_shuf"),"RUN"),class="save_changes")

    ),

    tabsetPanel(
      id=ns("pi_result"),
      tabPanel(
        "4.1. Feature Importance",value="tab1",
        column(
          4,class="mp0",
          box_caret(
            ns("18"),
            title="Options",
            color="#c3cc74ff",
            div(
              numericInput(ns("feat_npic"),span("+ nvars:",tipright("Number of variables to display")), value=20,  step=1),
              div(
                id=ns("feat_wrap_inputs"),

                uiOutput(ns('feat_class')),
                numericInput(ns("feat_wrap_nrow"),"nrows",
                             value=2, step=1),


              ),


              numericInput(ns("sig_feature"),span("+ Sig",tipright("Significance level")), value=0.05,  step=0.05),
              pickerInput_fromtop_live(inputId = ns("pal_feature"),
                                       label = "+ Palette",
                                       choices =    NULL,
                                       options=shinyWidgets::pickerOptions(windowPadding="top")),
              textInput(ns("feat_title"),"+ Title",NULL),

              numericInput(ns("cex.title.panel"),"+ Title size",
                           value=12, step=1),
              numericInput(ns("feaimp_cex.axes"),"+ Axes size",
                           value=13, step=1),
              numericInput(ns("feaimp_cex.lab"),"+ Label size",
                           value=14, step=1)



            )


          )

        ),
        column(7,class="mp0",
               box_caret(ns("19"),
                         title="Plot",
                         button_title=
                           actionLink(ns('caret_varImp_plot'),'Download',icon("download")),
                         div(
                           uiOutput(ns("feature_importance_plot")),
                           uiOutput(ns("feature_importance_plot_wrap"))
                         )
               )
        )


      ),
      tabPanel(
        "4.2. Confusion Matrix Post-Shuffling",value="tab2",

        div(
          column(4,class="mp0",
                 box_caret(ns('20'),title="Options",
                           color="#c3cc74ff",
                           div(class="inline_pickers",style="color: #05668D",
                               selectizeInput(inputId = ns("var_feature_cm"),label = "+ Variable:",choices =NULL),

                               pickerInput_fromtop_live(inputId = ns("pal_feature_cm"),label = "+ Palette:",choices =NULL,
                                                        options=shinyWidgets::pickerOptions(windowPadding="top")),
                               radioButtons(ns("feature_norm"),span("CM norm",tiphelp("Confusion Matrix Normalization")),c("Percental"="overall","None"="none"), inline=T),
                               numericInput(ns("cm_cell_width"),span("Cell width",tiphelp("cell width")), value=1),
                               numericInput(ns('feature_round'),'+ Round',2),
                               textInput(ns("title_cm"),"Title", value=NULL)
                           ),

                 )
          ),

          column(8,class="mp0",
                 box_caret(ns('21'),title="Plot",click=F,
                           button_title = actionLink(ns('downp_feature_cm'),'Download',icon("download") ),
                           uiOutput(ns("feature_cm_plot"))))
        )

      ),
      tabPanel(
        "4.3. Results",value="tab4",

        column(4,class="mp0",
               box_caret(ns('22'),
                         title="Options",
                         color="#c3cc74ff",
                         numericInput(ns("round_feat"),"round",3)
               )
        ),
        column(7,class="mp0",

               box_caret(ns('23'),
                         title="Table",
                         button_title = actionLink(ns('caret_varImp'),
                                                   'Download',icon("download")),
                         uiOutput(ns('feature_results'))

               ))




      )

    )
  )
}
box21_help_content <- "Confusion Matrix after randomizing the selected variable"
permutation_importance$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe


    observeEvent(input$feat_wrap,{
      value="Feature Shuffling Impact"
      value=paste0(value,"- Group ",input$feat_wrap)
      updateTextInput(session,'feat_title',value=value)
    })




    ns<-session$ns
    m<-reactive({
      m<-vals$cur_caret_model
      req(inherits(m,"train"))
      m
    })
    data_x<-reactive({
      attr(m(),"Datalist")
    })
    model_name<-reactive({
      attr(m(),"model_name")
    })
    model_type<-reactive({})
    output$feat_class<-renderUI({
      choices<-m()$levels
      pickerInput_fromtop(ns('feat_wrap'),"Group:",choices=c("All",choices))
    })
    observe({
      shinyjs::toggle('feat_wrap_inputs',
                      condition=m()$modelType=="Classification")    })
    # the post-shuffling confusion matrix exists only for classification models
    observe({
      if(identical(m()$modelType,"Classification")) showTab("pi_result","tab2") else{
        if(identical(input$pi_result,"tab2")) updateTabsetPanel(session,"pi_result",selected="tab1")
        hideTab("pi_result","tab2")
      }
    })

    observed_train<-reactive({
      req(m()$modelType=="Classification")
      obs<-getdata_model(m(),"test")
      obs
    })

    observeEvent(observed_train(),{
      req(m()$modelType=="Classification")
      obs<-observed_train()
      updateNumericInput(session,'feat_wrap_nrow',value=nlevels(obs))
    })



    observeEvent(vals$newcolhabs,{
      updatePickerInput(session,'pal_feature',choices =vals$colors_img$val,choicesOpt = list(content =vals$colors_img$img))
      updatePickerInput(session,'pal_feature_cm',choices =vals$colors_img$val,choicesOpt = list(content =vals$colors_img$img))
    })


    observeEvent(m(),{
      updateSelectInput(session,'var_feature_cm',choices= colnames(getdata_model(m())))
    })
    box_caret_server("18")
    box_caret_server("19")
    box_caret_server("20")
    box_caret_server("21")
    box_caret_server("22")
    box_caret_server("23")


    observe({
      req(m())
      req(vals$cmodel)
      predtable<-attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$feature_rands
      shinyjs::toggleClass("run_btn",class="save_changes",condition=is.null(predtable))
    })



    observeEvent(input$run_feat_shuf,ignoreInit = T,{
      if(!isTRUE(input$feat_rep>=1)){
        showNotification("Repetitions must be 1 or more.",type="warning")
        return()
      }
      req(isTRUE(data_x()%in%names(vals$saved_data)))
      attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$feature_rands<-NULL
      attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$permimp_metrics<-NULL
      attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$permimp_metrics_class<-NULL
      newdata<-getdata_model(m())
      obc<-getdata_model(m(),"test")
      rep=input$feat_rep
      seed=input$feat_seed
      attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$perm_summary<-NULL
      predtable<-imesc_run_or_null(permutation_importance3(
        m(),rep,
        session=getDefaultReactiveDomain(),
        seed=seed
      ),"Permutation importance")
      req(predtable)
      attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$feature_rands<-predtable

    })
    #' @export

    observe({

      req(input$feat_wrap)
      req(input$feat_wrap=="All")
      req(input$pal_feature)
      req(data_x())
      req(model_name())
      req(length(m())>0)
      req(input$feat_npic)
      predtable<-df<-attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$feature_rands
      req(predtable)
      validate(need(length(df)>0,"Analyses pending"))
      req(is.null(attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$permimp_metrics))
      args<-list(
        predtable=predtable,
        m=m()

      )

      permimp<-permimp_metric(
        predtable,  m=m(),newdata= NULL,obc=NULL,
        session=getDefaultReactiveDomain(),
        class=F
      )

      attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$permimp_metrics<-permimp
    })


    observe({
      req(m()$modelType=="Classification")
      req(input$feat_wrap)
      req(input$feat_wrap!="All")
      req(input$pal_feature)
      req(data_x())
      req(model_name())
      req(length(m())>0)
      req(input$feat_npic)
      predtable<-df<-attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$feature_rands
      req(predtable)
      validate(need(length(df)>0,"Analyses pending"))
      req(is.null(attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$permimp_metrics_class))
      permimp<-permimp_metric(
        predtable,metric=metric,  m(),newdata,obc,
        session=getDefaultReactiveDomain(),
        class=T
      )

      attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$permimp_metrics_class<-permimp
    })

    get_sig_feature<-reactive({
      req(input$feat_wrap)
      if(input$feat_wrap=="All"){
        permimp<-attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$permimp_metrics
        req(permimp)
        perm_summary<-sig_feature(permimp,m())
        req(perm_summary)

      } else{

        pmc<-attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$permimp_metrics_class
        # the analysis has not been run yet
        req(is.data.frame(pmc))
        pmc_obs<-split(pmc,pmc$obs)
        perm_summary_obs<-lapply(pmc_obs,function(x){
          perm_summary_obs<-sig_feature(x,m())
          perm_summary_obs
        })
        perm_summary<-do.call(rbind,perm_summary_obs)
        req(perm_summary)

      }
      perm_summary

    })
    get_summary_permute_importance<-reactive({
      perm_summary<-get_sig_feature()
      perm_sigs<-perm_add_sig(perm_summary,sig_value=input$sig_feature) #input$sig_feature
      vals$caret_varImp<-perm_sigs
      perm_sigs
    })

    get_permimp_metrics<-reactive({
      if(input$feat_wrap=="All"){
        attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$permimp_metrics
      } else{
        attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$permimp_metrics_class
      }
    })
    feature_data<-reactive({
      permimp<-get_permimp_metrics()
      req(permimp)
      perm_summary<-get_summary_permute_importance()

      sig_names<-perm_summary$var[perm_summary$sig=="*"]
      df<-get_feature_data_plot(permimp,m(), npic=input$feat_npic)
      req(input$pal_feature)

      req(nrow(df)>1)
      df$sig<-"non_sig"
      df$sig[    df$var%in%sig_names    ]<-"sig"
      df$var[ which( df$var%in%sig_names)]<-paste0("*",df$var[  which( df$var%in%sig_names)])
      df
    })
    output$feature_importance_plot<-renderUI({

      req(input$feat_wrap=="All")


      df<-feature_data()

      req(length(df)>0)
      renderPlot({
        df<-df
        col<-vals$newcolhabs[[input$pal_feature]](2)
        p<-ggplot(df, aes(reorder(var,Metric), Metric)) +
          geom_boxplot(aes(fill=sig))+coord_flip()+labs(x="Variables", y='Performance decay')+scale_fill_manual(values=col)+theme(
            axis.text=element_text(size=input$feaimp_cex.axes),
            plot.title=element_text(size=input$cex.title.panel)


          )+ggtitle(input$feat_title)





        vals$caret_varImp_plot<-p
        vals$caret_varImp_plot

      })
    })


    output$feature_importance_plot_wrap<-renderUI({
      req(input$feat_wrap!="All")
      req(input$pal_feature)
      col<-vals$newcolhabs[[input$pal_feature]](2)
      # metrics of the observations of the selected class; significance tested within the class
      pmc<-get_permimp_metrics()
      req(is.data.frame(pmc))
      pmc<-pmc[pmc$obs==input$feat_wrap,,drop=F]
      req(nrow(pmc)>0)
      perm_summary<-perm_add_sig(sig_feature(pmc,m()),sig_value=input$sig_feature)
      sig_names<-perm_summary$var[perm_summary$sig=="*"]
      df<-get_feature_data_plot(pmc,m(),npic=input$feat_npic)
      req(nrow(df)>1)
      df$sig<-"non_sig"
      df$sig[df$var%in%sig_names]<-"sig"
      df$var[which(df$var%in%sig_names)]<-paste0("*",df$var[which(df$var%in%sig_names)])
      renderPlot({
        df<-df

        p<-ggplot(df, aes(reorder(var,Metric), Metric)) +
          geom_boxplot(aes(fill=sig))+coord_flip()+labs(x="Variables", y='Performance decay')+scale_fill_manual(values=col)+theme(
            axis.text=element_text(size=input$feaimp_cex.axes),
            plot.title=element_text(size=input$cex.title.panel)


          )+ggtitle(input$feat_title)



        vals$caret_varImp_plot<-p
        vals$caret_varImp_plot

      })
    })


    observeEvent(ignoreInit = T,input$feaimp_help,{
      showModal(
        modalDialog(
          title="Permutation Feature Importance",
          size ="l",
          easyClose = T,
          fluidPage(

            tags$div(
              tags$p("Permutation importance measures how much the model relies on each predictor. The values of one predictor are shuffled, which breaks its link with the response, and the loss of performance is recorded."),
              tags$h4("Steps"),
              tags$ol(
                tags$li(strong("Observed metric: "),"performance of the model on the training data: Accuracy (classification) or R-squared (regression). For random forests, out-of-bag predictions are used."),
                tags$li(strong("Permutation: "),"the values of one predictor are shuffled, the others are kept, and the metric is computed again. This is repeated Iterations times for each predictor, giving the metrics expected if the predictor had no predictive power (null hypothesis)."),
                tags$li(strong("p-value: "),"probability of a value as high as the observed metric under a normal distribution with the mean and standard deviation of the permuted metrics (one-sided). A small p-value means that shuffling the predictor lowers the performance more than expected by chance."),
                tags$li(strong("Significance: "),"predictors with p-value below Sig are marked as significant.")
              ),
              tags$p(em("The importance is computed on the training data: it shows what the model uses, not how well it predicts new data."),style="color: #5f6b75")
            )

          )
        )
      )
    })

    observeEvent(ignoreInit = T,input$caret_varImp_plot,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=vals$caret_varImp_plot
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Permutation Importance plot",datalist_name=datalist_name,name_c="perm_Imp_plot")
    })

    observeEvent(ignoreInit = T,input$downp_feature_cm,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      generic<-vals$feature_cm_plot
      callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Permutation Importance plot",datalist_name=datalist_name,name_c="CM-post-shuff",file=input$var_feature_cm)
    })


    observeEvent(ignoreInit = T,input$caret_varImp,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-"perm_imp_results"
      data<-get_summary_permute_importance()
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Download Permutation Importance Results",data=data, name=name)
    })




    observeEvent(ignoreInit = T,input$downp_feature_cm,{
      vals$hand_plot<-"Confusion Matrix Post-Shuffling"
      module_ui_figs("downfigs")
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals, file=input$var_feature_cm)
    })


    observeEvent(ignoreInit = T,input$var_feature_cm,{
      vals$var_feature_cm<-input$var_feature_cm
    })


    get_cm0<-reactive({
      req(length(m())>0)
      predtable<-attr(vals$saved_data[[data_x()]],vals$cmodel)[[model_name()]]$feature_rands
      req(predtable)
      validate(need(identical(m()$modelType,"Classification"),"Confusion matrices are only valid for classification models."))
      dft<-get_cm_impact(predtable, var=input$var_feature_cm)

      if(input$feature_norm=="overall"){
        dft<-dft/sum(dft)*100
      }
      req(nrow(dft)>0)
      dft
    })

    observeEvent(get_cm0(),{
      try({

        cm<-get_cm0()
        cm=round(getConfusion(cm,norm=input$feature_norm),input$feature_round)
        value=max(sapply(cm, nchar))+2
        updateNumericInput(session,'cm_cell_width',value=value)

      }, silent=T)
    })


    output$feature_cm_plot<-renderUI({

      dft<-get_cm0()

      div(
        renderPlot({
          vals$feature_cm_plot<-plotCM(dft, palette=input$pal_feature_cm,vals$newcolhabs, font_color="black", title=input$title_cm, round_cm=input$feature_round, norm=input$feature_norm, cell_width = input$cm_cell_width)
          vals$feature_cm_plot
        }),
        renderPrint(caret_cm_obs(dft, norm=input$feature_norm))
      )
    })

    output$feature_results<-renderUI({
      table<-get_summary_permute_importance()
      req(table)
      table[1:5]<-round( table[1:5],input$round_feat)
      div(class="half-drop-inline",
          inline(fixed_dt(
            table,pageLength = 20,dom="ltp",
            round=NULL,scrollY = "200px",
            extensions = c("FixedHeader"))))

    })


    output$side_feature_axes_plot<-renderUI({
      div(
        div("+ Axes size",inline(numericInput(ns("feaimp_cex.axes"),NULL, value=13, width="75px", step=1))),
        div("+ Label size",inline(numericInput(ns("feaimp_cex.lab"),NULL, value=14, width="75px", step=1))),
        div("+ Label size",inline(numericInput(ns("feaimp_cex.leg"),NULL, value=13, width="75px", step=1))),


      )
    })





    ##
  })
}
caret_pairs<-list()
caret_pairs$ui<-function(id){

  ns<-NS(id)

  div(
    column(4,class='mp0',
           box_caret(ns("msp_pairs_a"),
                     title="Analysis options",
                     color="#c3cc74ff",
                     div(
                       div(id=ns('gg_run_btn'),class="save_changes",align="right",actionButton(ns('gg_run'),"RUN >>",style="height: 20px;font-size: 11px;padding: 2px")),
                       pickerInput_fromtop(ns("ggpair.variables"),span("Variables:",class='text_alert'),NULL, multiple = T,options=shinyWidgets::pickerOptions(actionsBox  = TRUE,windowPadding="top",liveSearch = T)),


                       pickerInput_fromtop(ns("ggpair.method"),"Correlation method:",c("none","pearson", "kendall", "spearman"))

                     )
           ),
           box_caret(ns("msp_pairs_b"),
                     title="Plot options",
                     color="#c3cc74ff",
                     div(

                       textInput(ns("ggpair.title"),"Title:",""),
                       pickerInput_fromtop_live(inputId = ns("fm_palette"),
                                                label = 'Palette',
                                                choices =  NULL,
                                                options=shinyWidgets::pickerOptions(windowPadding="top")),
                       numericInput(ns("msp_plot_width"), "Plot width",800),
                       numericInput(ns("msp_plot_height"), "Plot height",600),
                       numericInput(ns("msp_plot_base_size"),"Base size",12),
                       numericInput(ns("ggpair.varnames.size"),"Variable name size:",1.4),
                       numericInput(ns("ggpair.plot.title.size"),"Title size:",1),
                       textInput(ns("ggpair.xlab"),"xlab:",""),
                       textInput(ns("ggpair.ylab"),"ylab:",""),
                       numericInput(ns("ggpair.axis.text.size"),"Axis text size:",1),
                       numericInput(ns("ggpair.axis.title.size"),"Axis label size:",1),
                       textInput(ns("ggpair.title_corr"),"Title_corr:",NULL),
                       numericInput(ns("ggpair.cor.size"),"Corr size:",1.4),
                       numericInput(ns("ggpair.legend.text.size"),"legend.text.size:",1),
                       numericInput(ns("ggpair.legend.title.size"),"legend.title.size:",1),
                       numericInput(ns("ggpair.points.size"),"Points size",1),
                       #numericInput(ns("ggpair.plot.subtitle.size"),"plot.subtitle.size",bs),
                       numericInput(ns("ggpair.alpha.curve"),"Curve transparency:",.8),

                       numericInput(ns("ggpair.round"),"Digits:",3)


                     ))

    ),
    column(8,class='mp0',
           box_caret(ns('msp_pairs_c'),
                     title="Plot",
                     button_title=actionLink(ns('down_ggpair'),'Download',icon('download')),
                     uiOutput(ns('msp_pairs')))
    )
  )




}
caret_pairs$server<-function(id,model,vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe

    m<-model
    req(m)
    choices<-colnames(getdata_model(model))
    updatePickerInput(session,"ggpair.variables",choices=choices,selected=choices[1:3],options=shinyWidgets::pickerOptions(liveSearch=T))
    data<-getdata_model(model)
    box_caret_server('msp_pairs_a')
    box_caret_server('msp_pairs_b')
    box_caret_server('msp_pairs_c')

    observeEvent(vals$newcolhabs,{
      updatePickerInput(session,'fm_palette',
                        choices =     vals$colors_img$val,
                        choicesOpt = list(content =vals$colors_img$img))
    })

    observeEvent(input$ggpair.method,{
      updateNumericInput(session,'ggpair.title_corr',value=paste(input$ggpair.method,"corr"))
    })

    get_ggpair<-reactiveVal()

    observeEvent(input$gg_run,ignoreInit = T,{
      validate(need(length(input$ggpair.variables)>1,"Requires at least two variables"))
      args<-get_ggpair_args()
      p<-imesc_plot_or_null(do.call(gg_pairplot,args))
      req(p)
      get_ggpair(p)

    })


    get_ggpair_args<-reactive({


      req(input$ggpair.variables)
      req(input$fm_palette)
      m<-model
      req(class(m)[1]=="train")
      data<-data[,input$ggpair.variables]
      y<-pred<-data.frame(pred=predict(m))
      ncolors<-length(m$levels)
      if(m$modelType=="Classification"){
        cols<-vals$newcolhabs[[input$fm_palette]](ncolors)
      } else{
        cols<-vals$newcolhabs[["turbo"]](length(unique(getdata_model(m,"test"))))
      }


      #my_cols<-cols[pred$pred]
      colnames(y)<-colnames(pred)<-attr(m,"supervisor")


      df=cbind(data,pred)
      size=input$msp_plot_base_size*.09

      req(input$ggpair.method)
      if(input$ggpair.method=="none"){
        upper="blank"
      } else{
        upper="cor"
      }
      args<-list(x=data,y=y,
                 cols=cols,
                 method=input$ggpair.method,
                 round=input$ggpair.round,
                 switch="x",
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
                 upper=upper,
                 title_corr=input$ggpair.title_corr

      )

      req(   !any(sapply(args,length)<1))
      # attach(args)
      args

    })

    observeEvent(input$down_ggpair,{

      vals$hand_plot<-"generic_ggmatrix"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(get_ggpair())
      name_c<-"ggpair"
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="GGpair",datalist_name=datalist_name,name_c=name_c)



    })



    output$msp_pairs<-renderUI({
      validate(need(length(input$ggpair.variables)>1,"Requires at least two variables"))
      res<-div(
        renderPlot(get_ggpair(),  width=input$msp_plot_width,height=input$msp_plot_height)
      )
      res
    })
    return(NULL)

  })
}
pd<-list()
pd$ui<-function(id){
  ns<-NS(id)
  div(
    column(4,class="mp0",

           box_caret(ns("41_a"),
                     title="Analysis Options",
                     color="#c3cc74ff",
                     tip=tipright("Plot partial dependence of two variables(i.e., marginal effects)"),
                     div(
                       div(class="radio_search radio-btn-green",
                           radioGroupButtons(ns("rf_useinter"), span(tipright("<li> <code> Custom Variables</code>: custom defining x and y ;</li> <li> <code> Interaction Frame </code>: only available for Random Forest after running Interactions (randomFlorestExplainer). Allow use a list ranked by most frequent interactions; </li>"),"Use:"), choices=c("Interaction Frame","Custom Variables"))),

                       pickerInput_fromtop_live(ns("rf_interaction"), "Interaction:", choices=NULL,options=shinyWidgets::pickerOptions(liveSearch=T)),
                       pickerInput_fromtop_live(ns("rf_grid_var1"), "Variable 1", choices=NULL,options=shinyWidgets::pickerOptions(liveSearch=T)),
                       pickerInput_fromtop_live(ns("rf_grid_var2"), "Variable 2", choices=NULL,options=shinyWidgets::pickerOptions(liveSearch=T)),

                       pickerInput_fromtop(ns("rf_biplotclass"), "+ Class", choices=NULL,multiple = T,
                                           options=shinyWidgets::pickerOptions(windowPadding="top")),


                       numericInput(ns('rfbi_grid'),span(tipright("Integer giving the number of equally spaced points to use for the continuous variables"),'Grid resolution'),8),
                     )),
           box_caret(ns("41_b"),
                     title="Plot Options",
                     color="#c3cc74ff",
                     div(

                       div(
                         pickerInput_fromtop_live(inputId = ns("pd_palette"),
                                                  label = "Palette:",
                                                  choices =NULL,
                                                  options=shinyWidgets::pickerOptions(windowPadding="top")),
                         textInput(ns("title_pd"),"Title:", value=NULL),
                         numericInput(ns('title_pd_size'),
                                      "Title size:",12),

                         textInput(ns("legend_pd"),"Legend:", value=NULL),
                         textInput(ns("xlab_pd"),"X label:", value=NULL),
                         textInput(ns("ylab_pd"),"Y label:", value=NULL),

                         numericInput(ns("pd_size_plot"),"Size:", value=12),
                         numericInput(ns('axis.size'),
                                      "Axis size:",1),
                         numericInput(ns('axis.text.size'),
                                      "Axis label size:",1))

                     )
           )
    ),
    column(8,class="mp0",
           box_caret(ns("42_a"),
                     title="Biplot",
                     button_title=actionLink(ns('down_plot_pd'),"Download",icon("download")),
                     div(
                       div(id=ns('run_pd_btn'),class="save_changes",

                           actionButton(ns('run_pd'),"RUN >>",style="height: 20px;font-size: 11px;padding: 2px")),
                       plotOutput(ns("pd_plot"))
                     )
           ),
           box_caret(ns("42_b"),
                     title="Table",
                     button_title=actionLink(ns('down_table_pd'),"Download",icon("download")),
                     div(
                       div(
                         style="position: absolute; top: 27px;right: 0px;padding: 5px;background:white;padding-top:0px",
                         tiphelp_icon(
                           actionLink(ns('create_pd'),span("Create Datalist"),icon("fas fa-file-signature")),
                           "Create a datalist with the pd results","right"
                         )
                       ),

                       uiOutput(ns("pd_table"))
                     )
           ))

  )

}
pd$server<-function(id,model,vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe

    ns<-session$ns
    m<-model

    observe({
      value<- if(identical(m$modelType,"Regression")){"Value"} else{"Prob"}
      updateTextInput(session,"legend_pd",value=value)
    })

    box_caret_server('41_a')
    box_caret_server('41_b')
    box_caret_server('42_a')
    box_caret_server('42_b')
    data_x<-attr(model,"Datalist")
    model_name<-attr(model,"model_name")
    interframe<-reactive({
      validate(need(inherits(model,"train"),"No trained  models found"))
      attr(attr(vals$saved_data[[data_x]],"rf",exact=TRUE)[[model_name]][[1]],"interframe")})


    observeEvent(vals$newcolhabs,{
      updatePickerInput(session,"pd_palette",  choices =vals$colors_img$val,
                        choicesOpt = list(content =vals$colors_img$img),
                        options=shinyWidgets::pickerOptions(windowPadding="top"))
    })



    updatePickerInput(session,'rf_grid_var1',choices=colnames(getdata_model(model)))
    updatePickerInput(session,'rf_grid_var2',choices=colnames(getdata_model(model)),selected=colnames(getdata_model(model))[2])
    updatePickerInput(session,'rf_biplotclass',choices=model$levels,selected=model$levels[1])




    observe({
      validate(need(inherits(model,"train"),"No trained  models found"))
      if(is.null(interframe())){
        updateRadioGroupButtons(session,'rf_useinter',choices="Custom Variables")
      } else{
        updateRadioGroupButtons(session,'rf_useinter',choices=c("Interaction Frame","Custom Variables"))
      }
    })


    observeEvent(input$create_pd,ignoreInit = T,{
      # nothing to save before RUN (or after an option changed)
      req(is.data.frame(get_pd()))
      pd0<-data<-get_pd()
      data_x<-attr(model,"Datalist")
      req(length(data_x)==1,data_x%in%names(vals$saved_data))
      data<-data_migrate(vals$saved_data[[data_x]],data)
      attr(data,"coords")<-NULL
      attr(data,"factors")<-data.frame(id=factor(rownames(pd0)))

      bag<-attr(m,'model_name')
      if(is.null(bag)){
        bag<-attr(m,"model_tag")
      }
      bag<-paste0(bag,"_pd_results")
      newnames<-make.unique(c(names(vals$saved_data),bag))
      bag<-newnames[length(newnames)]
      attr(data,"bag")<-bag
      vals$newdatalist<-data
      module_save_changes$ui(ns("explainer-create"), vals)
    })
    module_save_changes$server("explainer-create",vals,
                               "update_tab_caret",'tab2',
                               'update_tab_results',"t5")
    observe({
      req(input$rf_useinter)
      shinyjs::toggle('rf_interaction',condition=input$rf_useinter=='Interaction Frame')
      shinyjs::toggle('rf_biplotclass',condition=model$modelType=='Classification')


    })

    observe({
      shinyjs::toggle('rf_grid_var1',condition=input$rf_useinter!='Interaction Frame')
      shinyjs::toggle('rf_grid_var2',condition=input$rf_useinter!='Interaction Frame')
    })

    observeEvent(interframe(),{
      frame<-interframe()
      pic<-which(frame[,1]==frame[,2])
      choices<-frame$interaction[-pic]
      updatePickerInput(session,'rf_interaction',choices=choices)
    })
    observeEvent(picvars_pd(),{
      updateTextInput(session,'xlab_pd',value=picvars_pd()$var1)
      updateTextInput(session,'ylab_pd',value=picvars_pd()$var2)
    })

    picvars_pd<-reactive({
      req(input$rf_useinter)
      if(input$rf_useinter=='Interaction Frame'){
        req(input$rf_interaction)
        pic<-which(interframe()$interaction==input$rf_interaction)
        var1<-interframe()$variable[pic]
        var2<-as.character(interframe()$root_variable[pic])
      }else{
        var1<-input$rf_grid_var1
        var2<-input$rf_grid_var2
      }
      list(var1=var1,var2=var2)
    })

    fun_pd<-function(picvars_pd, model,rfbi_grid,rf_biplotclass=NULL){
      m<-model
      req(m)
      var1=picvars_pd$var1
      var2=picvars_pd$var2
      if(model$modelType=="Classification"){
        req(rf_biplotclass)
        pd<-pdp::partial(m, pred.var = c(var1,var2), type="classification",which.class=rf_biplotclass,
                         grid.resolution=rfbi_grid,

                         prob=T,
                         chull=T)

      } else {
        pd<-pdp::partial(m, pred.var = c(var1,var2), type="regression",grid.resolution=rfbi_grid,
                         chull=T)

      }
      pd
    }



    get_pd_df<-reactive({
      if(inherits(get_pd(),"list")){
        do.call(rbind,grups_pds(get_pd(),model))
      } else{
        get_pd()
      }
    })



    get_pd<-reactiveVal()
    observeEvent(input$run_pd,ignoreInit = T,{
      req(model)
      if(!isTRUE(input$rfbi_grid>=2)){
        showNotification("Grid resolution must be 2 or more.",type="warning")
        return()
      }

      if(model$modelType=="Classification"){
        if(length(input$rf_biplotclass)>1){
          res<-imesc_run_or_null(lapply(input$rf_biplotclass,function(x) fun_pd(picvars_pd(), model,input$rfbi_grid,x)),"Partial dependence")
          req(res)
          get_pd(res)
          return()
        }
      }
      res<-imesc_run_or_null(fun_pd(picvars_pd(), model,input$rfbi_grid,input$rf_biplotclass),"Partial dependence")
      req(res)
      get_pd(res)
      shinyjs::removeClass("run_pd_btn","save_changes")

    })

    observeEvent(list(
      input$rf_useinter,
      input$rf_interaction,
      input$ rf_grid_var1,
      input$rf_grid_var2,
      input$rf_biplotclass,
      input$rfbi_grid
    ),{
      shinyjs::addClass("run_pd_btn","save_changes")
      get_pd(NULL)
    })



    observeEvent(input$down_table_pd,ignoreInit = T,{

      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-"pd_results"
      data<-get_pd_df()
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Partial Dependence Results",data=data, name=name)

    })
    output$pd_table<-renderUI({
      div(class="half-drop-inline",style="overflow-x: auto",
          fixed_dt(
            get_pd_df(),pageLength = 20,dom="ltp",
            round=NULL,scrollY = "200px",scrollX = "300px",
            extensions = c("FixedHeader"))
      )
    })
    pd_plot<-function(model,pd,rf_biplotclass,pd_palette,legend_pd,pd_size_plot,ylab_pd,xlab_pd,axis.size,title_pd,axis.text.size,title_size=12){
      req(pd)
      m<-model
      req(m)
      if(model$modelType=="Classification"){
        if(length(rf_biplotclass)>1){

          p1<-plot_pd_groups(pd,model,NULL,newcolhabs = vals$newcolhabs, pd_palette =pd_palette )

        } else{
          p1<-plot_pd_single(pd, main = paste("Class:",rf_biplotclass),legend.title = legend_pd)
        }
      } else {
        p1<-plot_pd_single(pd, main = "",legend.title = "Partial\ndependence")}
      suppressWarnings({

        p1<-p1 + scale_fill_gradientn(colours =scale_color_2(pd_palette,vals$newcolhabs),name=legend_pd)


      })



      p1<-p1+theme_bw(base_size = pd_size_plot)
      p1<-p1+ ggtitle(title_pd)
      p1<-p1+labs(y = ylab_pd, x=xlab_pd)
      p1<-p1+
        theme(axis.text=element_text(size=axis.size*10),
              plot.title=element_text(size=title_size),


              axis.title=element_text(size=axis.text.size*10)
        )

      p1


    }

    observeEvent(model_name,{
      updateTextInput(session,'title_pd',value=if(length(model_name)) as.character(model_name) else "")
    })
    pd_args<-reactive({
      list(
        model=model,
        pd=get_pd(),
        rf_biplotclass=input$rf_biplotclass,
        pd_palette=input$pd_palette,
        legend_pd=input$legend_pd,
        pd_size_plot=input$pd_size_plot,
        title_pd=input$title_pd,
        title_size=input$title_pd_size,
        ylab_pd=input$ylab_pd,
        xlab_pd=input$xlab_pd,
        axis.size=input$axis.size,
        axis.text.size=input$axis.text.size

      )
    })

    pd_biplot<-reactive({
      args<-pd_args()

      do.call(pd_plot,args)
    })
    output$pd_plot<-renderPlot({
      validate(need(inherits(model,"train"),"No trained  models found"))
      pd_biplot()
    })
    observeEvent(input$down_plot_pd,ignoreInit = T,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      name_c="partial_dependence"
      generic=imesc_plot_or_null(pd_biplot())
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Partial Dependendence Plot",  name_c=name_c)
    })

  })
}
# LDA (caret method "lda"): the training observations projected on the linear discriminants (LD scores).
# Each axis is labelled with its share of the between-class separation (proportion of trace); with two
# classes there is a single axis, shown as one density per class.
lda_scores<-function(m){
  fm<-m$finalModel
  X<-getdata_model(m)
  if(!is.null(m$preProcess)) X<-stats::predict(m$preProcess,X)
  X<-as.data.frame(X)[,colnames(fm$means),drop=FALSE]
  sc<-stats::predict(fm,newdata=X)$x
  prop<-fm$svd^2/sum(fm$svd^2)
  lab<-paste0(colnames(sc)," (",sprintf("%.1f",100*prop),"%)")
  names(lab)<-colnames(sc)
  list(scores=sc,X=X,class=factor(m$trainingData$.outcome,levels=m$levels),labels=lab)
}
msp_lda<-list()
msp_lda$ui<-function(id,model){
  req(inherits(model$finalModel,"lda"))
  ns<-NS(id)
  lds<-colnames(model$finalModel$scaling)
  two_axes<-length(lds)>1
  div(
    column(4,class='mp0',
           box_caret(ns("msp_lda_a"),
                     title="Analysis options",
                     color="#c3cc74ff",
                     div(
                       if(two_axes) div(
                         pickerInput_fromtop(ns("lda_x"),span("X axis",tiphelp("Linear discriminant on the horizontal axis. LD1 separates the classes best, LD2 next, and so on; the percentage is the share of the between-class separation explained by the axis (proportion of trace).")),lds,selected=lds[1],
                                             options=shinyWidgets::pickerOptions(windowPadding="top")),
                         pickerInput_fromtop(ns("lda_y"),"Y axis",lds,selected=lds[2],
                                             options=shinyWidgets::pickerOptions(windowPadding="top")),
                         checkboxInput(ns("lda_ellipse"),span("95% ellipses",tiphelp("Normal-theory 95% ellipse of each class. LDA assumes the classes share one covariance matrix, so similar shapes and sizes support the assumption.")),TRUE),
                         checkboxInput(ns("lda_centroids"),span("Class centroids",tiphelp("Mean of each class on the two axes (diamonds).")),TRUE),
                         checkboxInput(ns("lda_arrows"),span("Predictor arrows",tiphelp("Correlation of each predictor with the two discriminant axes (structure correlations), scaled to the plot. Long arrows mark the predictors that drive the separation shown.")),FALSE),
                         numericInput(ns("lda_pt"),"Point size",2,min=0.5,step=0.5)
                       ) else
                         p(style="font-size: 12px; color: #555555;",icon("circle-info")," Two classes give a single discriminant axis (LD1): the plot shows the density of the LD1 scores of each class.")
                     )
           ),
           box_caret(ns('msp_lda_b'),
                     title="Plot options",
                     color="#c3cc74ff",
                     div(
                       pickerInput_fromtop_live(inputId = ns("palette"),
                                                label = 'Palette',
                                                choices =  NULL,
                                                options=shinyWidgets::pickerOptions(windowPadding="top")),
                       numericInput(ns("base_size"),"Base size",12),
                       textInput(ns("title"),"Title:",""),
                       textInput(ns("xlab"),"xlab:",""),
                       textInput(ns("ylab"),"ylab:","")
                     )
           )
    ),
    column(8,class='mp0',
           box_caret(
             ns('msp_lda_c'),
             title="Discriminant axes",
             button_title = actionLink(ns("download_plot"),"Download",icon("download")),
             div(uiOutput(ns("lda_note")),
                 plotOutput(ns("lda_plot"),height="500px"))
           )
    )
  )
}
msp_lda$server<-function(id,model,vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe
    box_caret_server('msp_lda_a')
    box_caret_server('msp_lda_b')
    box_caret_server('msp_lda_c')
    m<-model

    observeEvent(vals$newcolhabs,{
      updatePickerInput(session,"palette",
                        choices = vals$colors_img$val,
                        choicesOpt = list(content = vals$colors_img$img),
                        selected=vals$colors_img$val[1])
    })

    lda_data<-reactive({
      req(inherits(m$finalModel,"lda"))
      tryCatch(lda_scores(m),error=function(e) NULL)
    })

    output$lda_note<-renderUI({
      d<-lda_data()
      if(is.null(d)) return(div(class="alert alert-warning","The discriminant scores could not be computed for this model."))
      acc<-mean(stats::predict(m$finalModel,newdata=d$X)$class==d$class)
      p(style="font-size: 12px; color: #555555; margin: 4px 0;",
        paste0("Training observations (n = ",nrow(d$scores),") on the linear discriminants of the final model. ",
               "Share of the between-class separation: ",paste(d$labels,collapse=", "),
               ". Training accuracy of the final model: ",round(100*acc,1),"% (optimistic; see 2.2 for the resampled performance)."))
    })

    lda_plot<-reactive({
      d<-lda_data()
      req(d)
      req(input$palette)
      cols<-vals$newcolhabs[[input$palette]](nlevels(d$class))
      ps<-if(is.numeric(input$lda_pt)&&!is.na(input$lda_pt)) input$lda_pt else 2
      sc<-d$scores
      if(ncol(sc)==1){
        df<-data.frame(LD1=sc[,1],class=d$class)
        p<-ggplot(df,aes(x=LD1,fill=class,colour=class))+
          geom_density(alpha=0.45,colour="grey30")+
          geom_rug(sides="b",show.legend=FALSE)+
          scale_fill_manual(values=cols)+scale_colour_manual(values=cols)+
          labs(x=d$labels[1],y="Density",fill=NULL,colour=NULL)
      } else {
        ax<-input$lda_x; ay<-input$lda_y
        req(ax%in%colnames(sc),ay%in%colnames(sc))
        validate(need(ax!=ay,"Choose two different axes."))
        df<-data.frame(x=sc[,ax],y=sc[,ay],class=d$class)
        p<-ggplot(df,aes(x=x,y=y,colour=class))
        if(isTRUE(input$lda_ellipse)){
          # an ellipse needs at least 3 observations per class
          big<-names(which(table(df$class)>=3))
          p<-p+stat_ellipse(data=df[df$class%in%big,,drop=FALSE],level=0.95,type="norm",show.legend=FALSE)
        }
        p<-p+geom_point(size=ps,alpha=0.8)
        if(isTRUE(input$lda_centroids)){
          cen<-stats::aggregate(df[c("x","y")],list(class=df$class),mean)
          p<-p+geom_point(data=cen,aes(x=x,y=y,fill=class),shape=23,size=ps*2.2,colour="black",show.legend=FALSE)+
            scale_fill_manual(values=cols)
        }
        if(isTRUE(input$lda_arrows)){
          r<-suppressWarnings(stats::cor(as.matrix(d$X),sc[,c(ax,ay)]))
          r<-r[stats::complete.cases(r),,drop=FALSE]
          if(nrow(r)){
            k<-0.45*min(diff(range(df$x)),diff(range(df$y)))
            ar<-data.frame(var=rownames(r),xend=r[,1]*k,yend=r[,2]*k)
            p<-p+geom_segment(data=ar,aes(x=0,y=0,xend=xend,yend=yend),inherit.aes=FALSE,
                              arrow=grid::arrow(length=grid::unit(0.18,"cm")),colour="grey25")+
              geom_text(data=ar,aes(x=xend*1.12,y=yend*1.12,label=var),inherit.aes=FALSE,size=3.4,colour="grey15")
          }
        }
        p<-p+scale_colour_manual(values=cols)+labs(x=d$labels[ax],y=d$labels[ay],colour=NULL)
      }
      p<-p+theme_bw(base_size=input$base_size)+
        theme(panel.grid.minor=element_blank())
      if(nzchar(input$title)) p<-p+ggtitle(input$title)
      if(nzchar(input$xlab)) p<-p+xlab(input$xlab)
      if(nzchar(input$ylab)) p<-p+ylab(input$ylab)
      p
    })

    output$lda_plot<-renderPlot(lda_plot())

    observeEvent(input$download_plot,ignoreInit = T,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(lda_plot())
      name_c<-"Discriminant axes"
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="LDA-axes",datalist_name=datalist_name,name_c=name_c)
    })
    return(NULL)
  })
}
msp_nb<-list()
msp_nb$ui<-function(id,model){
  req(inherits(model$finalModel,"NaiveBayes"))
  ns<-NS(id)

  div(
    column(4,class='mp0',
           box_caret(ns("msp_nb_a"),
                     title="Analysis options",
                     color="#c3cc74ff",
                     div(
                       div(id=ns('run_btn'),class="save_changes",
                           align="right",
                           style="",actionButton(ns('run'),"RUN >>",style="height: 20px;font-size: 11px;padding: 2px")),
                       pickerInput_fromtop(ns("msp_nb_vars"),"+ Select the variable",colnames(getdata_model(model)),
                                           options=shinyWidgets::pickerOptions(windowPadding="top",liveSearch=T)),

                       checkboxInput(ns('nb_wrap'),"+ Wrap", T),
                       pickerInput_fromtop(ns("nb_type_plot"),"Type:",c("identity","stack","fill"),
                                           options=shinyWidgets::pickerOptions(windowPadding="top"))



                     )
           ),
           box_caret(ns('msp_nb_b'),
                     title="Plot options",
                     color="#c3cc74ff",
                     div(
                       pickerInput_fromtop_live(inputId = ns("palette"),
                                                label = 'Palette',
                                                choices =  NULL,
                                                options=shinyWidgets::pickerOptions(windowPadding="top")),
                       numericInput(ns("base_size"),"Base size",12),
                       numericInput(ns("width"), "Plot width",800),
                       numericInput(ns("height"), "Plot height",600),
                       textInput(ns("title"),"Title:",""),
                       textInput(ns("xlab"),"xlab:",""),
                       textInput(ns("ylab"),"ylab:",""),
                       numericInput(ns("axis.text"),"Axis size:",11),
                       numericInput(ns("axis.title.size"),"Axis title size:",11),

                     )

           )

    ),
    column(8,class='mp0',
           box_caret(
             ns('msp_nb_c'),
             title="Plot",
             button_title = actionLink(ns("download_plot"),
                                       "Download",icon("download")),
             uiOutput(ns("densities_plot"))

           )

    )
  )




}
msp_nb$server<-function(id,model,  vals){
  moduleServer(id,function(input,output,session){
    # started again when the model changes: the observers of the earlier start are destroyed
    .obs<-imesc_module_observers(session); observeEvent<-.obs$observeEvent; observe<-.obs$observe

    box_caret_server('msp_nb_a')
    box_caret_server('msp_nb_b')
    box_caret_server('msp_nb_c')
    m<-model

    observeEvent(vals$newcolhabs,{
      updatePickerInput(session,"palette",
                        choices = vals$colors_img$val,
                        choicesOpt = list(
                          content = vals$colors_img$img
                        ),

                        selected=vals$colors_img$val[1])
    })


    msp_nb<-eventReactive(input$run,ignoreInit = T,{
      shinyjs::removeClass("save_changes","run")
      req(input$palette)
      req(class(m$finalModel)=="NaiveBayes")

      nb<-m$finalModel
      req(length(input$msp_nb_vars)>0)
      cols<-vals$newcolhabs[[input$palette]](length(m$levels))
      var=  input$msp_nb_vars

      nb_densities<-  pnb(nb,vars=var)[[1]]
      # pnb returns x rescaled to 0-1 and the class index: back to the variable scale and class names
      rng<-range(nb$x[,var],na.rm=TRUE)
      nb_densities$x<-rng[1]+nb_densities$x*diff(rng)
      cls<-names(nb$apriori)
      if(length(cls)>=max(nb_densities$class)) nb_densities$class<-factor(cls[nb_densities$class],levels=cls)

      nb_densities$class<-factor(nb_densities$class)
      nb_densities$var<-factor(nb_densities$var)
      df<-nb_densities
      df$class<-factor(df$class)
      p<- ggplot(df, aes(x=x, y=y, fill=class)) +
        geom_area(position=input$nb_type_plot,alpha=0.6 , size=.5, colour="white")+scale_fill_manual(values=cols)
      if(isTRUE(input$nb_wrap)){
        p<- p  +facet_wrap(~class, scales = "free",ncol=1)+xlab(var)+ylab("Density")
      }
      p<-p+theme(
        panel.grid.major = element_blank(),
        panel.background=element_rect(fill=NA, color="white"),
        panel.border = element_rect(fill=NA,color="black", size=0.5, linetype="solid")

      )
      p+
        theme_bw(base_size=input$base_size)+
        ggtitle(input$title)+xlab(if(nzchar(input$xlab)) input$xlab else var)+ylab(if(nzchar(input$ylab)) input$ylab else "Density")+
        theme(
          axis.text=element_text(size=input$axis.text),
          axis.title=element_text(size=input$axis.title.size),
        )



    })

    output$densities_plot<-renderUI({
      renderPlot(msp_nb())
    })
    observeEvent(input$download_plot,ignoreInit = T,{

      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(msp_nb())
      name_c<-"Densities"
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="NB-Densities",datalist_name=datalist_name,name_c=name_c)


    })



    return(NULL)


  })
}
confusion_module<-list()
confusion_module$ui<-function(id){
  ns<-NS(id)
  div(

    column(4,class="mp0",
           box_caret(ns('24'),
                     title="Options",
                     color="#c3cc74ff",
                     div(
                       pickerInput(inputId = ns("caret_cm_type"),
                                   label = "+ Type: ",
                                   choices = c("Resampling","finalModel")),
                       pickerInput_fromtop_live(inputId = ns("caretpalette"),
                                                label = "+ Palette",NULL,
                                                options=shinyWidgets::pickerOptions(windowPadding="top")),
                       radioButtons(ns("cm_norm"),span("CM norm",tiphelp("Confusion Matrix Normalization")),c("Percental"="overall","None"="none"), inline=T),
                       numericInput(ns("cm_cell_width"),span("Cell width",tiphelp("cell width")), value=1),

                       numericInput(ns("cm_round"),"Round",2),

                       textInput(ns('cm_title'),"Title","Training"),

                       div(
                         #shinyBS::popify(actionLink(ns("downtable_cm_train"),span("+ Download",icon("fas fa-download"),icon("fas fa-table")),style  = "button_active"),NULL,"download CM table")
                       )))),
    column(8,class="mp0",
           box_caret(
             ns("24"),
             title="Plot",
             button_title = actionLink(ns("downplot_cm_train"),
                                       "Download",icon("download")),
             div(
               plotOutput(ns("confusion_caret")),
               verbatimTextOutput(ns("confusion_caret2"))
             )
           ))


  )
}
confusion_module$server<-function(id, vals){
  moduleServer(id,function(input,output,session){

    ns<-session$ns
    model<-reactive({vals$cur_caret_model})


    observeEvent(vals$newcolhabs,{
      updatePickerInput(session,"caretpalette",
                        choices = vals$colors_img$val,
                        choicesOpt = list(
                          content = vals$colors_img$img
                        ),

                        selected=vals$colors_img$val[1])
    })
    observeEvent(ignoreInit = T,input$downplot_cm_train,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=vals$caret_cm_train_plot
      name_c<-"cm"
      datalist_name<-attr(model(),"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Confusion Matrix",datalist_name=datalist_name,name_c=name_c)

    })
    observeEvent(ignoreInit = T,input$downtable_cm_train,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste(attr(model(),"model_tag"),"_","cm")
      data<-vals$caret_cm_train_table
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Download Confusion Matrix",data=data, name=name)
    })





    cm_source<-reactive({
      validate(need(model()$modelType=="Classification","Confusion matrices are only valid for classification models."))
      req(input$caret_cm_type)
      if(input$caret_cm_type=="Resampling"){
        validate(need(!isTRUE(model()$control$method%in%c("oob","LOOCV","none")),
                      "The resampled confusion matrix is not available for leave-one-out, out-of-bag or no resampling. Use 'finalModel'."))
        model()
      } else{
        # random forest: out-of-bag predictions; other models: predict() of the caret model
        # (predict() of a bare finalModel fails for knn, gbm, nnet, rpart...)
        pred<-if(inherits(model()$finalModel,"randomForest")) predict(model()$finalModel) else predict(model())
        cm<-table(Observed=model()$trainingData[,'.outcome'],Predicted=pred)
        cm
      }
    })

    get_cm0<-reactive({

      cm<-cm_source()
      if(input$caret_cm_type=="Resampling"){
        cm
      } else{
        if(input$cm_norm=="overall"){
          cm<-cm/sum(cm)*100
        }
        cm<-round(cm,input$cm_round)

      }
      cm

    })

    output$confusion_caret2<-renderPrint({
      validate(need(model()$modelType=="Classification","Confusion matrices are only valid for classification models."))
      cm<-get_cm0()
      res<-caret_cm_obs(cm, norm=input$cm_norm)
      vals$caret_cm_train_table<-as.data.frame.matrix(res$table)
      res
    })


    get_cm0_2<-reactive({

      req(input$caretpalette)
      validate(need(model()$modelType=="Classification","Confusion matrices are only valid for classification models."))
      cm<-cm_source()
      if(input$caret_cm_type=="Resampling"){
        cm
      } else  {
        if(input$cm_norm=="overall"){
          cm<-cm/sum(cm)*100
        }
      }
      cm

    })







    observeEvent(get_cm0_2(),{
      cm<-get_cm0_2()
      cm=round(getConfusion(cm,norm=input$cm_norm),input$cm_round)
      value=max(sapply(cm, nchar))
      updateNumericInput(session,'cm_cell_width',value=value)
    })

    output$confusion_caret <- renderPlot({
      req(input$caretpalette)
      validate(need(model()$modelType=="Classification","Confusion matrices are only valid for classification models."))
      m<-model()
      req(input$caret_cm_type)
      cm<-get_cm0_2()
      res<-plotCM(cm,input$caretpalette,vals$newcolhabs,title=input$cm_title, norm=input$cm_norm,round_cm=input$cm_round, cell_width=input$cm_cell_width)
      vals$caret_cm_train_plot<-res
      res
    })
  })
}
confusion_module$server_obspred<-function(id, vals,pred,obs){
  moduleServer(id,function(input,output,session){
    ns<-session$ns
    shinyjs::hide("caret_cm_type")

    observeEvent(vals$newcolhabs,{
      updatePickerInput(session,"caretpalette",
                        choices = vals$colors_img$val,
                        choicesOpt = list(
                          content = vals$colors_img$img
                        ),
                        selected=vals$colors_img$val[1])
    })
    observeEvent(ignoreInit = T,input$downplot_cm_train,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(cm_plot())
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Confusion Matrix",datalist_name=datalist_name,name_c="cm")

    })
    observeEvent(ignoreInit = T,input$downtable_cm_train,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-"cm"
      data<-cmprint()
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Download Confusion Matrix",data=data, name=name)
    })

    cmprint<-reactiveVal()
    output$confusion_caret2<-renderPrint({
      res<-caret_cm_obs(table(Observed=obs,Predicted=pred))
      cmprint(as.data.frame.matrix(res$table))
      res
    })

    cm_plot<-reactive({
      cm<-table(Observed=obs,Predicted=pred)
      res<-plotCM(cm,input$caretpalette,vals$newcolhabs)
      res
    })
    output$confusion_caret <- renderPlot({
      cm_plot()
    })
    return(NULL)
  })
}
model_results<-list()
model_results$ui<-function(id){
  ns<-NS(id)
  div(
    tabsetPanel(
      NULL,id=ns("tab2"),
      tabPanel("2.1. Summary",value="t1",

               uiOutput(ns("tab2_1"))
      ),
      tabPanel(
        "2.2. Performance",value="t2",
        div(
          class="performance_nav_box",
          navlistPanel(
            NULL,
            id=ns("performance_nav"),
            selected="metrics",
            widths=c(2,10),
            tabPanel(
              "Metrics",
              value="metrics",
              div(style="overflow-x: auto",
                  uiOutput(ns('performance_metrics'))
              ),
              div(
                class="performance_nav_toolbar half-drop-inline inline_pickers",
                numericInput(ns("round_performace"),"Round",2)
              )
            ),
            tabPanel(
              "By Observation",
              value="observation",
              div(
                class="performance_nav_actions",
                tiphelp_icon(actionLink(ns('caret_create_errors_train'),span("+ Create Datalist",icon("fas fa-file-signature"))),"Create a datalist with the model training errors", "bottom"),
                tiphelp_icon(actionLink(ns('caret_down_errors_train'),span("+ Download",icon("fas fa-download"),icon("fas fa-table")), style="button_active"),"+ Download Table", "bottom")
              ),
              uiOutput(ns('observation_metrics'))
            ),
            tabPanel(
              "By Fold",
              value="fold",
              uiOutput(ns('fold_metrics'))
            ),
            tabPanel(
              "By Horizon",
              value="horizon",
              div(
                column(4,class="mp0",
                       box_caret(ns("box_hz_opts"),
                                 title="Options",
                                 color="#c3cc74ff",
                                 div(
                                   pickerInput_fromtop(ns("hz_metric"),"Metric:",choices=NULL),
                                   radioButtons(ns("hz_window"),tiphelp5("Window:","Exact: the test block t+h only (how the error grows with the horizon). Cumulative: all test blocks from t+1 to t+h together."),
                                                choices=c("Exact (t+h)"="exact","Cumulative (t+1...t+h)"="cumulative"),selected="cumulative",inline=TRUE),
                                   checkboxInput(ns("hz_show_sd"),"Show +/- SD across folds",value=TRUE),
                                   checkboxInput(ns("hz_show_pooled"),tiphelp5("Show pooled","Metric computed with all test predictions of the window together (x marks)."),value=FALSE),
                                   colourpicker::colourInput(ns("hz_color"),"Color:",value="#05668D",showColour="background"),
                                   numericInput(ns("hz_base_size"),"Base size:",value=12,min=6,step=1),
                                   textInput(ns("hz_title"),"Title:",value="Performance by forecast horizon")
                                 ))
                ),
                column(8,class="mp0",
                       box_caret(ns("box_hz_plot"),
                                 title="Horizon curve",
                                 button_title=actionLink(ns("down_hz_plot"),"Download",icon("download")),
                                 div(uiOutput(ns("hz_note")),
                                     plotOutput(ns("hz_plot"),height="360px"))
                       ),
                       box_caret(ns("box_hz_table"),
                                 title="Table",
                                 button_title=actionLink(ns("down_hz_table"),"Download",icon("fas fa-table")),
                                 div(style="overflow-x: auto",uiOutput(ns("hz_table")))
                       )
                )
              )
            )
          )
        )
      ),
      tabPanel(
        "2.3. Confusion matrix",value="t3",
        confusion_module$ui(ns("cm_training"))

      ),
      tabPanel(
        "2.4. Importance",value="t4",
        tabsetPanel(
          NULL,
          id=ns('importance_tabs'),

          tabPanel(
            '2.4.1. Variable Importance',value="tab1",
            column(12,class='mp0',
                   column(4,class="mp0",
                          box_caret(ns("15"),
                                    title="Options",
                                    color="#c3cc74ff",

                                    div(
                                      div(id=ns('run_feature_btn'),class="save_changes",

                                          align="right",actionButton(ns('run_feature'),"RUN >>",style="height: 20px;font-size: 11px;padding: 2px")),
                                      div(class="radio_search",
                                          radioGroupButtons(ns("useModel"), span("Use Model:",tipright(paste0("Use a model based technique for measuring variable importance?. TRUE is only available for models with their own importance measure, e.g. ", code('rf','gbm','glm','gam','cforest', 'avNNet','nnet','rpart')))), choices = FALSE)
                                      ),
                                      numericInput(ns("nvars"),span("+ nvars:",tipright("Number of variables to display")), value=20,  step=1),
                                      colourpicker::colourInput(ns("feat_palette"),"Palette:","#191970"),

                                      numericInput(ns("feat_size"),'+ size', value=12,  step=1),
                                      numericInput(ns("feat_barhei"),'+ bar height', value=.95,  step=.1),
                                      checkboxInput(ns("stack"),"+ Multi-Importance",F),
                                      checkboxInput(ns("influence"),span("+ Influence Score",tipright("The influence score, reflecting both positive and negative impacts, is calculated by multiplying variable importance by the correlation coefficient between the data and class probabilities.")),F),
                                      uiOutput(ns("xvar_out")),
                                      textInput(ns("title"),"Title", value=NULL),
                                      numericInput(ns("title_size"),"Title size", value=12),

                                      textInput(ns("xlab"),"+ xlab", value=NULL),
                                      textInput(ns('ylab'),"+ ylab", "Variables"),
                                      numericInput(ns("width"), span("Plot width",tipright("in pixels or empty for auto width")),350),
                                      numericInput(ns("height"), span("Plot height",tipright("in pixels or empty for auto height")),NA)

                                    )
                          )),
                   column(
                     8,class='mp0',
                     box_caret(ns("16"),
                               title="Plot",
                               button_title=actionLink(ns('down_plot_feat'),
                                                       "Download",
                                                       icon('download')),
                               div(style="width: 100vh; overflow-x: auto",
                                   div(style="position: absolute; right: 0px; top: 30px",
                                       actionLink(ns("create_from_feature"),"Create Datalist",icon("fas fa-file-signature"))
                                   ),
                                   uiOutput(ns('importance_plot'))
                               )),
                     box_caret(ns('17'),
                               title="Table",
                               button_title=actionLink(ns('down_table_feat'),"Download",icon('download')),
                               uiOutput(ns('importance_table')))
                   )

            )




          ),
          tabPanel("2.4.2. Permutation Importance",value="tab2",
                   permutation_importance$ui(ns("caret")),
                   uiOutput(ns('out_permutation_importance'))
          )


        )


      ),
      tabPanel(
        "2.5. Partial Dependence",
        value='t7',
        pd$ui(ns("partial_dependence")),
        uiOutput(ns('pd_out'))
      ),
      tabPanel(
        "2.6. GGpairs",value="t6",
        caret_pairs$ui(ns("ggpairs")),
        uiOutput(ns('pair_out'))
      )

    )
  )
}
model_results$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    ns<-session$ns
    observe({
      vals$update_tab_results<-'t1'
    },autoDestroy = T)
    model<-reactive({
      model<-vals$cur_caret_model
      req(model)
      model
    })
    output$cv_details_btn<-renderUI({
      req(!is.null(attr(model(),"cvsp")))
      actionButton(ns("cv_details"),"See spatial CV Details", style="padding: 2px; font-size: 12px")
    })



    observeEvent(model()$modelType,{
      req(model()$modelType)
      if(model()$modelType=="Classification"){

      } else{
        updateCheckboxInput(session,"stack",value=F)

      }
    })
    observe({
      shinyjs::toggle("influence",condition=isTRUE(input$stack)&model()$modelType=="Classification")
      shinyjs::toggle("stack",condition=model()$modelType=="Classification")
    })

    confusion_module$server('cm_training', vals)


    observeEvent(vals$update_tab_results,{
      req(vals$update_tab_results)
      updateTabsetPanel(session,"tab2",selected=vals$update_tab_results)
      vals$update_tab_results<-NULL
    })









    observeEvent(list(input$stack,input$xvar),{
      if(isFALSE(input$stack)){
        updateNumericInput(session,"width",value=350)
      } else{
        req(input$xvar)
        updateNumericInput(session,"width",value=(300*length(input$xvar)))
      }


    })













    observe({
      req(model()$method)
      if(!is.null(model_varImp[[model()$method]])){
        updateRadioGroupButtons(session,"useModel",choices=c(TRUE,FALSE))
      } else{
        updateRadioGroupButtons(session,"useModel",choices=c(FALSE))
      }
    })



    observeEvent(input$tab2,ignoreInit = T,{
      vals$cur_model_results<-input$tab2
    })

    box_caret_server('7')
    box_caret_server('8')
    box_caret_server('9')
    box_caret_server('10')

    box_caret_server("15")
    box_caret_server("16")
    box_caret_server("17")
    box_caret_server("box_hz_opts")
    box_caret_server("box_hz_plot")
    box_caret_server("box_hz_table")

    # 2.3 Confusion matrix only for classification models (as in 3. Predict)
    observeEvent(model(),{
      if(identical(model()$modelType,"Classification")) showTab("tab2","t3") else{
        if(identical(input$tab2,"t3")) updateTabsetPanel(session,"tab2",selected="t1")
        hideTab("tab2","t3")
      }
    })
    # By Horizon only exists for models trained with forecast horizons (prequential CV)
    observeEvent(list(model(),input$tab2),{
      m<-model()
      has_hz<-!is.null(attr(m,"cvt")$horizon_map)||!is.null(attr(m,"cvst")$horizon_map)
      if(has_hz){
        showTab("performance_nav","horizon")
      } else{
        hideTab("performance_nav","horizon")
        if(identical(input$performance_nav,"horizon"))
          updateTabsetPanel(session,"performance_nav",selected="metrics")
      }
    })

    # Performance > By Horizon: metrics for the cumulative test windows t+1...t+h
    hz_data<-reactive({
      req(identical(input$tab2,"t2"))
      req(identical(input$performance_nav,"horizon"))
      validate(need(inherits(model(),"train"),"No trained  models found"))
      m<-model()
      validate(need(!is.null(attr(m,"cvt")$horizon_map)||!is.null(attr(m,"cvst")$horizon_map),"Horizon curves are available for models trained with Prequential temporal CV or Prequential spatiotemporal block CV. In the validation scheme, set Horizon blocks to one or more values (e.g. 1, 3, 7), create the scheme and train the model."))
      hz<-horizon_curve_data(m,window=input$hz_window%||%"cumulative")
      validate(need(!is.null(hz),"No test predictions could be matched to the forecast horizons."))
      hz
    })
    # recursive models: exact horizons by default
    observeEvent(model(),{
      m<-model()
      rec<-!is.null(attr(m,"recursive")$pred)
      updateRadioButtons(session,"hz_window",selected=if(rec) "exact" else "cumulative")
    })
    observeEvent(hz_data(),{
      choices<-hz_data()$metrics
      updatePickerInput(session,"hz_metric",choices=choices,selected=get_selected_from_choices(input$hz_metric,choices))
    })
    hz_plot<-reactive({
      hz<-hz_data()
      req(input$hz_metric%in%hz$metrics)
      gg_horizon_curve(
        hz,input$hz_metric,
        show_sd=isTRUE(input$hz_show_sd),
        show_pooled=isTRUE(input$hz_show_pooled),
        color=input$hz_color%||%"#05668D",
        base_size=input$hz_base_size%||%12,
        title=input$hz_title
      )
    })
    output$hz_plot<-renderPlot({
      hz_plot()
    })
    output$hz_note<-renderUI({
      hz<-hz_data()
      m<-model()
      y<-attr(m,"supervisor")
      xnames<-setdiff(colnames(m$trainingData),".outcome")
      lag_like<-character(0)
      if(length(y)==1&&!is.na(y)&&length(xnames)){
        from_target<-Reduce(`|`,lapply(c("_lag","_roll","_diff","_pct_change","_anom_","_led","_cum_"),function(s) grepl(paste0(y,s),xnames,fixed=TRUE)))
        lag_like<-xnames[from_target]
      }
      rec<-attr(m,"recursive")
      cvt<-attr(m,"cvt")
      win<-if(identical(hz$window,"exact")) paste0("the test block t+",if(hz$gap>0) paste0(hz$gap,"+h") else "h") else paste0("the test window t+",hz$gap+1,"...t+",if(hz$gap>0) paste0(hz$gap,"+h") else "h")
      div(style="font-size: 11px; color: #555555; padding: 0px 5px 5px 5px",
          em(paste0(
            "Each point summarises ",win," over ",max(hz$summary$Folds),
            if(is.null(attr(m,"cvt")$horizon_map)) " validation splits (origins x spatial folds)" else " origins",
            if(hz$gap>0) paste0(", with a gap of ",hz$gap," blocks after each origin") else "",
            ". All horizons use the same origins, so they are directly comparable."
          )),
          # the model against the naive baselines, at the first horizon
          if(!is.null(hz$baselines)&&"Skill_persistence_mean"%in%names(hz$summary)){
            s1<-hz$summary[1,]
            pct<-function(v) if(is.na(v)) "n/a" else paste0(abs(round(100*v)),"% ",if(v>=0) "lower" else "higher")
            sp<-s1$Skill_persistence_mean
            sc<-s1$Skill_climatology_mean
            beats<-isTRUE(sp>0)&&isTRUE(sc>0)
            div(style=paste0("margin-top: 4px; color: ",if(beats) "#2f6f3e" else "brown"),
                icon(if(beats) "circle-check" else "triangle-exclamation")," ",
                paste0("At ",s1$Window,", the RMSE of the model is ",pct(sp)," than persistence and ",pct(sc)," than climatology (mean across folds).",
                       if(!beats) " A model that does not beat a naive baseline adds no predictive value over it." else "",
                       if(!isTRUE(hz$baselines$month)) " Without dates, the climatology is the mean of each location." else ""))
          },
          if(identical(hz$mode,"recursive")){
            div(style="color: #2f6f3e; margin-top: 4px",icon("circle-check")," ",
                paste0("Recursive forecasts: from each origin, ",paste(head(rec$features,3),collapse=", "),if(length(rec$features)>3) ", ..." else "",
                       " were recomputed from the model's own forecasts (no response value after the origin is used). Other predictors: ",
                       if(identical(rec$exo_mode,"known")) "observed values (treated as known)." else paste0("last value observed at the origin",if(length(rec$known)) paste0(", except ",paste(head(rec$known,4),collapse=", "),if(length(rec$known)>4) ", ..." else ""," (known)") else "","."),
                       " One model per fold with the hyperparameters tuned on one-step predictions",if(isTRUE(rec$failed>0)) paste0("; ",rec$failed," fold(s) could not be refitted") else "",
                       if(isTRUE(rec$filled>0)) paste0("; ",rec$filled," value(s) at the start of a series kept as observed") else "","."))
          } else if(identical(cvt$horizon_eval,"recursive")&&!is.null(rec$note)){
            div(style="color: brown; margin-top: 4px",icon("triangle-exclamation")," ",paste0("The recursive evaluation could not be run (",rec$note,"); the curve shows the observed predictors."))
          },
          if(!identical(hz$mode,"recursive")&&!is.null(hz$h_valid)&&max(hz$horizons)>hz$h_valid){
            div(style="color: brown; margin-top: 4px",
                icon("triangle-exclamation"),
                paste0("Data leakage beyond ",if(hz$h_valid<1) "every horizon" else paste0("t+",hz$gap+hz$h_valid)," (red points): the predictors derived from the response use values observed after the origin, so those horizons are optimistic. Use Horizon evaluation = Recursive in the temporal validation scheme, or a Lead target (direct forecast) with Gap blocks covering the lead."))
          } else if(!identical(hz$mode,"recursive")&&is.null(hz$h_valid)&&length(lag_like)&&max(hz$horizons)>1){
            div(style="color: brown; margin-top: 4px",
                icon("triangle-exclamation"),
                paste0("Predictors derived from the target (",paste(head(lag_like,3),collapse=", "),if(length(lag_like)>3) ", ..." else "",") use observed values inside the test window, so horizons beyond t+1 are optimistic. Recreate the temporal scheme and use Horizon evaluation = Recursive, or a Lead target (direct forecast)."))
          }
      )
    })
    output$hz_table<-renderUI({
      tab<-hz_data()$summary
      num<-vapply(tab,is.numeric,logical(1))
      tab[num]<-lapply(tab[num],round,4)
      fixed_dt(tab,round=NULL,dom="t",scrollY="200px",rownames=FALSE)
    })
    observeEvent(input$down_hz_plot,ignoreInit=TRUE,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      callModule(module_server_figs,"downfigs",vals=vals,generic=hz_plot(),message="Horizon curve",name_c=paste0("horizon_curve_",input$hz_metric),datalist_name=attr(model(),"Datalist"))
    })
    observeEvent(input$down_hz_table,ignoreInit=TRUE,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      callModule(module_server_downcenter,"downcenter",vals=vals,message="Download horizon metrics",data=hz_data()$summary,name="horizon_metrics")
    })

    plot_train<-reactiveVal()

    observeEvent(input$down_plot_train,{

      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(plot_train())
      name_c<-"train"
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Training plot",datalist_name=datalist_name,name_c=name_c)

    })

    importance_plot<-reactiveVal()
    observeEvent(ignoreInit = T,input$down_plot_feat,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(importance_plot())
      name_c<-"varImp"
      datalist_name<-attr(vals$cur_caret_model,"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Variable Importance",datalist_name=datalist_name,name_c=name_c)
    })
    observeEvent(ignoreInit = T,input$down_table_feat,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste(attr(model(),"model_tag"),"_","varImp")
      data<-get_imp()
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Download Variable Importance",data=data, name=name)
    })

    rf_impotance2<-function(rf,npic,influence=T,scale=T,positive=T,relative=F,only_sign=T,classes=rf$levels){



      traindata<-getdata_model(rf)
      hc<-getdata_model(rf,"y")
      prob_matrix <-  predict(rf$finalModel,type="prob")
      #colnames(prob_matrix)<-rf$levels

      imp0<-caret::varImp(rf,scale=scale)$importance
      imp0<-imp0[,classes,drop=F]
      prob_matrix<-prob_matrix[,classes,drop=F]
      if(isTRUE(relative))
        imp0<-vegan::decostand(imp0,"total")
      influences<-do.call(rbind,lapply(colnames(traindata),function(var){

        inf=1
        if(isTRUE(influence)){
          inf<-sapply(classes,function(i){
            cor(traindata[,var], prob_matrix[,i], use = "complete.obs")
          } )
          if(isTRUE(only_sign))
            inf<-   sapply(inf,function(x) ifelse(x>0,1,-1))
        }


        imp0[var,]*inf

      }))
      rownames(influences)<-colnames(traindata)
      imp_inf<-data.frame(influences)
      res<-lapply(imp_inf,function(x){
        vec<-x
        if(isFALSE(positive)){
          vec<-sqrt(x^2)
        }

        ord<-order(vec,decreasing=T)[1:npic]
        data.frame(var=rownames(imp_inf)[ord],inf=x[ord])
      })
      names(res)<-classes
      indicators<-do.call(c,lapply(names(res),function(i){
        vec<-rep(i,each=npic)
        names(vec)<-res[[i]]$var
        vec
      }))
      re<-reshape::melt(res)[c(1,3,4)]
      colnames(re)[3]<-"group"
      attr(re,"indicators")<-indicators
      attr(re,"influences")<-influences
      re
    }



    cur_vars_feature<-reactiveVal()

    output$xvar_out<-renderUI({
      if(!isTRUE(input$stack)){
        choices<-colnames(get_imp0())
        multiple=F
        selected<-choices[1]
      } else{
        choices<-selected<-model()$levels
        multiple<-T
      }


      pickerInput_fromtop(ns("xvar"),"+ X", choices=choices,selected=selected,multiple =multiple,options=shinyWidgets::pickerOptions(windowPadding="top",liveSearch = T))
    })





    get_imp<-reactive({
      req(input$xvar)
      req(input$xvar%in%colnames(get_imp0()))
      get_imp0()[input$xvar]
    })
    output$model_print<-renderUI({
      validate(need(inherits(model(),"train"),"No trained  models found"))
      renderPrint(print_train_imesc(model()))
    })
    output$print_inside_m<-renderUI({
      validate(need(inherits(model(),"train"),"No trained  models found"))
      result<-model()[[input$inside_m]]
      render_list(result)

    })
    output$print_inside_final<-renderUI({
      validate(need(inherits(model(),"train"),"No trained  models found"))
      req(input$inside_final)
      if(input$inside_final=="Print"){
        result<-   model()$finalModel
      } else{
        result<-  model()$finalModel[[input$inside_final]]
      }

      render_list(result)

    })

    output$performance_metrics<-renderUI({
      req(identical(input$tab2,"t2"))
      req(identical(input$performance_nav,"metrics"))
      validate(need(inherits(model(),"train"),"No trained  models found"))
      req(input$round_performace)
      m<-model()

      resampling_table<-m$results[rownames(m$bestTune),,drop=FALSE]
      tune_names<-intersect(colnames(m$bestTune),colnames(resampling_table))
      resampling_metric_names<-setdiff(colnames(resampling_table),tune_names)

      if(inherits(m$finalModel,"randomForest")){
        pred<-rf_oob_pred(m$finalModel,getdata_model(m))
      } else{
        pred<-predict(m)
      }
      final_table<-data.frame(rbind(caret::postResample(pred,m$trainingData[,'.outcome'])))

      fmt_value<-function(x){
        if(is.numeric(x)){
          format(round(x,input$round_performace),nsmall=input$round_performace,trim=TRUE)
        } else{
          as.character(x)
        }
      }
      resampling_values<-lapply(resampling_table,fmt_value)
      final_values<-lapply(final_table,fmt_value)
      resampling_col_headers<-lapply(seq_along(colnames(resampling_table)),function(i){
        col_name<-colnames(resampling_table)[i]
        if(length(tune_names)>0 && length(resampling_metric_names)>0 && col_name==resampling_metric_names[1]){
          tags$th(class="metric_group_start",col_name)
        } else{
          tags$th(col_name)
        }
      })
      resampling_col_values<-lapply(seq_along(resampling_values),function(i){
        col_name<-names(resampling_values)[i]
        if(length(tune_names)>0 && length(resampling_metric_names)>0 && col_name==resampling_metric_names[1]){
          tags$td(class="metric_group_start",resampling_values[[i]])
        } else{
          tags$td(resampling_values[[i]])
        }
      })
      final_col_headers<-lapply(seq_along(colnames(final_table)),function(i){
        if(i==1){
          tags$th(class="metric_group_start",colnames(final_table)[i])
        } else{
          tags$th(colnames(final_table)[i])
        }
      })
      final_col_values<-lapply(seq_along(final_values),function(i){
        if(i==1){
          tags$td(class="metric_group_start",final_values[[i]])
        } else{
          tags$td(final_values[[i]])
        }
      })

      div(
        class="half-drop-inline",
        tags$table(
          class="table shiny-table table-condensed performance_metrics_table",
          tags$thead(
            tags$tr(
              if(length(tune_names)>0) tags$th(colspan=length(tune_names),""),
              tags$th(class=if(length(tune_names)>0) "metric_group_start",colspan=length(resampling_metric_names),"Resampling"),
              tags$th(class="metric_group_start",colspan=ncol(final_table),"Final model")
            ),
            tags$tr(
              resampling_col_headers,
              final_col_headers
            )
          ),
          tags$tbody(
            tags$tr(
              resampling_col_values,
              final_col_values
            )
          )
        )
      )
    })

    observation_metrics_cache<-reactiveVal(list(key=NULL,table=NULL))
    observation_metrics_key<-function(m){
      pred_signature<-"no-pred"
      if(!is.null(m$pred)){
        pred_signature<-paste(
          nrow(m$pred),
          paste(colnames(m$pred),collapse=","),
          if("pred"%in%colnames(m$pred))sum(nchar(as.character(m$pred$pred)),na.rm=TRUE) else NA,
          if("obs"%in%colnames(m$pred))sum(nchar(as.character(m$pred$obs)),na.rm=TRUE) else NA,
          if("Resample"%in%colnames(m$pred))sum(nchar(as.character(m$pred$Resample)),na.rm=TRUE) else NA,
          sep="|"
        )
      }
      paste(
        attr(m,"model_name"),
        attr(m,"model_tag"),
        m$modelType,
        paste(unlist(m$bestTune),collapse=","),
        pred_signature,
        sep="|"
      )
    }
    observation_metrics_payload<-reactive({
      req(identical(input$tab2,"t2"))
      req(identical(input$performance_nav,"observation"))
      validate(need(inherits(model(),"train"),"No trained  models found"))
      m<-model()
      observation_key<-observation_metrics_key(m)
      cached_observation<-observation_metrics_cache()
      if(!is.null(cached_observation$table) && identical(cached_observation$key,observation_key)){
        table<-cached_observation$table
      } else{
        table<-accu_rf_class(m)
        observation_metrics_cache(list(key=observation_key,table=table))
      }
      vals$caret_down_errors_train<-table
      table
    })
    output$observation_metrics<-renderUI({
      req(identical(input$tab2,"t2"))
      req(identical(input$performance_nav,"observation"))
      validate(need(inherits(model(),"train"),"No trained  models found"))
      div(class="half-drop-inline",
          uiOutput(ns("observation_metrics_table")))
    })
    output$observation_metrics_table<-renderUI({
      table<-observation_metrics_payload()
      note<-attr(table,"note")
      # regression: show mape = NA (undefined at observed = 0) instead of a blank cell
      if(!is.null(note) && "mape"%in%colnames(table)) table$mape<-ifelse(is.na(table$mape),"NA",as.character(table$mape))
      div(
        inline(fixed_dt(
          table,pageLength = 20,dom="ltp",extensions = c("FixedHeader"))),
        if(!is.null(note)) div(em(note),style="color: #666; font-size: 12px")
      )
    })

    fold_metrics_cache<-reactiveVal(list(key=NULL,payload=NULL))
    fold_payload_current<-reactiveVal(NULL)
    fold_round_table<-function(tab,digits){
      digits<-suppressWarnings(as.integer(digits))
      if(!is.finite(digits))digits<-2
      digits<-max(0,min(8,digits))
      tab_view<-tab
      round_cols<-vapply(tab_view,is.numeric,logical(1)) & !colnames(tab_view)%in%c("n")
      tab_view[round_cols]<-lapply(tab_view[round_cols],function(x){
        format(round(x,digits),nsmall=digits,trim=TRUE)
      })
      tab_view
    }
    output$fold_metrics<-renderUI({
      req(identical(input$tab2,"t2"))
      req(identical(input$performance_nav,"fold"))
      validate(need(inherits(model(),"train"),"No trained  models found"))
      m<-model()
      validate(need(!is.null(m$pred),"No fold-level predictions found"))
      validate(need(all(c("pred","obs","Resample")%in%colnames(m$pred)),"Fold predictions must include pred, obs and Resample columns"))

      fold_data_signature<-paste(
        nrow(m$pred),
        sum(nchar(as.character(m$pred$pred)),na.rm=TRUE),
        sum(nchar(as.character(m$pred$obs)),na.rm=TRUE),
        sum(nchar(as.character(m$pred$Resample)),na.rm=TRUE),
        paste(head(as.character(m$pred$pred),5),collapse=","),
        paste(tail(as.character(m$pred$pred),5),collapse=","),
        paste(head(as.character(m$pred$obs),5),collapse=","),
        paste(tail(as.character(m$pred$obs),5),collapse=","),
        sep="|"
      )
      fold_payload_key<-paste(
        attr(m,"model_name"),
        attr(m,"model_tag"),
        m$modelType,
        fold_data_signature,
        paste(colnames(m$pred),collapse=","),
        paste(unlist(m$bestTune),collapse=","),
        sep="|"
      )
      cached_fold_payload<-fold_metrics_cache()
      if(!is.null(cached_fold_payload$payload) && identical(cached_fold_payload$key,fold_payload_key)){
        payload<-cached_fold_payload$payload
        list2env(payload,environment())
      } else{
        resample_table<-m$pred
        fold_parts<-strsplit(as.character(resample_table$Resample),"\\.")
        folds<-do.call(rbind,lapply(fold_parts,function(z){
          if(length(z)==1)c(z[1],NA_character_) else z[1:2]
        }))
        folds<-data.frame(Fold=folds[,1],Rep=folds[,2],stringsAsFactors=FALSE)

        resample_table<-cbind(resample_table,folds)
        resample_table$Rep[is.na(resample_table$Rep)]<-"Rep1"

        tune_names<-intersect(colnames(m$bestTune),colnames(resample_table))
        if(length(tune_names)>0){
          keep<-rep(TRUE,nrow(resample_table))
          for(nm in tune_names){
            keep<-keep & resample_table[[nm]]==m$bestTune[[nm]]
          }
          resample_table<-resample_table[keep,,drop=FALSE]
        }
        validate(need(nrow(resample_table)>0,"No fold-level rows found for the selected tuning parameters"))

        fold_natural_levels<-function(x){
          x<-unique(as.character(x))
          last_num<-suppressWarnings(as.numeric(sub("^.*?(\\d+)$","\\1",x)))
          last_num[is.na(last_num)]<-Inf
          prefix<-sub("\\d+$","",x)
          x[order(prefix,last_num,x)]
        }
        fold_levels<-fold_natural_levels(resample_table$Fold)
        rep_levels<-fold_natural_levels(resample_table$Rep)
        resample_table$Fold<-factor(as.character(resample_table$Fold),levels=fold_levels)
        resample_table$Rep<-factor(as.character(resample_table$Rep),levels=rep_levels)

        infer_st_fold_ids<-function(resample){
          resample_chr<-as.character(resample)
          parts<-strsplit(resample_chr,"[._-]")
          fold_sp<-rep(NA_character_,length(parts))
          fold_time<-rep(NA_character_,length(parts))

          for(i in seq_along(parts)){
            p<-parts[[i]]
            sp_candidate<-p[grepl("^S[0-9]+$",p,ignore.case=TRUE)]
            time_candidate<-p[grepl("^T[0-9]+$",p,ignore.case=TRUE)]
            if(length(sp_candidate)>0)fold_sp[i]<-toupper(sp_candidate[1])
            if(length(time_candidate)>0)fold_time[i]<-toupper(time_candidate[1])
          }

          if(any(!is.na(fold_time)) && all(is.na(fold_sp))){
            fold_sp<-rep("S1",length(fold_time))
          }

          data.frame(fold_sp=fold_sp,fold_time=fold_time,stringsAsFactors=FALSE)
        }

        fold_pred_table<-data.frame(
          Observed=resample_table$obs,
          Predicted=resample_table$pred,
          Resample=as.character(resample_table$Resample),
          Fold=as.character(resample_table$Fold),
          Rep=as.character(resample_table$Rep),
          stringsAsFactors=FALSE
        )
        if("rowIndex"%in%colnames(resample_table)){
          fold_pred_table<-cbind(rowIndex=resample_table$rowIndex,fold_pred_table)
        }
        st_fold_ids<-infer_st_fold_ids(resample_table$Resample)
        if(any(!is.na(st_fold_ids$fold_sp))){
          fold_pred_table$fold_sp<-st_fold_ids$fold_sp
        }
        if(any(!is.na(st_fold_ids$fold_time))){
          fold_pred_table$fold_time<-st_fold_ids$fold_time
        }
        if(all(c("fold_sp","fold_time")%in%colnames(fold_pred_table))){
          fold_pred_table$fold_sp_time<-ifelse(
            !is.na(fold_pred_table$fold_sp) & !is.na(fold_pred_table$fold_time),
            paste(fold_pred_table$fold_sp,fold_pred_table$fold_time,sep="-"),
            NA_character_
          )
        }
        fold_pred_order<-intersect(
          c("rowIndex","Observed","Predicted","Resample","Fold","Rep","fold_sp","fold_time","fold_sp_time"),
          colnames(fold_pred_table)
        )
        fold_pred_table<-fold_pred_table[,c(fold_pred_order,setdiff(colnames(fold_pred_table),fold_pred_order)),drop=FALSE]

        base_theme<-ggplot2::theme_minimal(base_size=12)+
          ggplot2::theme(
            strip.text=element_text(face="bold"),
            plot.title=element_text(face="bold"),
            panel.grid.minor=element_blank()
          )
        fold_prediction_color<-input$fold_prediction_color
        if(length(fold_prediction_color)==0 || is.null(fold_prediction_color))fold_prediction_color<-"#2c7fb8"
        fold_prediction_base_size<-suppressWarnings(as.numeric(input$fold_prediction_base_size))
        if(length(fold_prediction_base_size)==0)fold_prediction_base_size<-12
        if(!is.finite(fold_prediction_base_size))fold_prediction_base_size<-12
        fold_prediction_base_size<-max(8,min(24,fold_prediction_base_size))
        prediction_theme<-theme_minimal(base_size=fold_prediction_base_size)+
          theme(
            strip.text=element_text(face="bold"),
            plot.title=element_text(face="bold"),
            panel.grid.minor=element_blank()
          )
        fold_plot2_color<-input$fold_plot2_color
        if(length(fold_plot2_color)==0 || is.null(fold_plot2_color))fold_plot2_color<-"#c3cc74ff"
        fold_plot2_text_color<-input$fold_plot2_text_color
        if(length(fold_plot2_text_color)==0 || is.null(fold_plot2_text_color))fold_plot2_text_color<-"black"
        fold_plot3_color<-input$fold_plot3_color
        if(length(fold_plot3_color)==0 || is.null(fold_plot3_color))fold_plot3_color<-"#7bcc7dff"
        fold_plot3_text_color<-input$fold_plot3_text_color
        if(length(fold_plot3_text_color)==0 || is.null(fold_plot3_text_color))fold_plot3_text_color<-"black"
        fold_response_color<-input$fold_response_color
        if(length(fold_response_color)==0 || is.null(fold_response_color))fold_response_color<-"#7bcc7dff"
        fold_spatial_correct_color<-input$fold_spatial_correct_color
        if(length(fold_spatial_correct_color)==0 || is.null(fold_spatial_correct_color))fold_spatial_correct_color<-"#1b9e77"
        fold_spatial_incorrect_color<-input$fold_spatial_incorrect_color
        if(length(fold_spatial_incorrect_color)==0 || is.null(fold_spatial_incorrect_color))fold_spatial_incorrect_color<-"#d95f02"
        fold_plot2_palette<-input$fold_plot2_palette
        if(length(fold_plot2_palette)==0 || is.null(fold_plot2_palette))fold_plot2_palette<-vals$colors_img$val[1]
        if(!fold_plot2_palette%in%names(vals$newcolhabs))fold_plot2_palette<-names(vals$newcolhabs)[1]
        heat_palette<-vals$colors_img$val[grep("heat",vals$colors_img$val,ignore.case=TRUE)]
        if(length(heat_palette)==0)heat_palette<-names(vals$newcolhabs)[grep("heat",names(vals$newcolhabs),ignore.case=TRUE)]
        if(length(heat_palette)==0)heat_palette<-vals$colors_img$val[1]
        fold_plot3_palette<-input$fold_plot3_palette
        if(length(fold_plot3_palette)==0 || is.null(fold_plot3_palette))fold_plot3_palette<-heat_palette[1]
        if(!fold_plot3_palette%in%names(vals$newcolhabs))fold_plot3_palette<-names(vals$newcolhabs)[1]
        fold_response_palette<-input$fold_response_palette
        if(length(fold_response_palette)==0 || is.null(fold_response_palette))fold_response_palette<-vals$colors_img$val[1]
        if(!fold_response_palette%in%names(vals$newcolhabs))fold_response_palette<-names(vals$newcolhabs)[1]
        fold_spatial_palette<-input$fold_spatial_palette
        if(length(fold_spatial_palette)==0 || is.null(fold_spatial_palette))fold_spatial_palette<-"magma"
        if(!fold_spatial_palette%in%names(vals$newcolhabs))fold_spatial_palette<-vals$colors_img$val[1]
        if(!fold_spatial_palette%in%names(vals$newcolhabs))fold_spatial_palette<-names(vals$newcolhabs)[1]
        fold_plot2_pal_fun<-vals$newcolhabs[[fold_plot2_palette]]
        fold_plot3_pal_fun<-vals$newcolhabs[[fold_plot3_palette]]
        fold_response_pal_fun<-vals$newcolhabs[[fold_response_palette]]
        fold_spatial_pal_fun<-vals$newcolhabs[[fold_spatial_palette]]
        fold_plot2_base_size<-suppressWarnings(as.numeric(input$fold_plot2_base_size))
        if(length(fold_plot2_base_size)==0)fold_plot2_base_size<-12
        if(!is.finite(fold_plot2_base_size))fold_plot2_base_size<-12
        fold_plot2_base_size<-max(8,min(24,fold_plot2_base_size))
        fold_plot3_base_size<-suppressWarnings(as.numeric(input$fold_plot3_base_size))
        if(length(fold_plot3_base_size)==0)fold_plot3_base_size<-12
        if(!is.finite(fold_plot3_base_size))fold_plot3_base_size<-12
        fold_plot3_base_size<-max(8,min(24,fold_plot3_base_size))
        fold_response_base_size<-suppressWarnings(as.numeric(input$fold_response_base_size))
        if(length(fold_response_base_size)==0)fold_response_base_size<-12
        if(!is.finite(fold_response_base_size))fold_response_base_size<-12
        fold_response_base_size<-max(8,min(24,fold_response_base_size))
        fold_spatial_base_size<-suppressWarnings(as.numeric(input$fold_spatial_base_size))
        if(length(fold_spatial_base_size)==0)fold_spatial_base_size<-12
        if(!is.finite(fold_spatial_base_size))fold_spatial_base_size<-12
        fold_spatial_base_size<-max(8,min(24,fold_spatial_base_size))
        fold_spatial_point_size<-suppressWarnings(as.numeric(input$fold_spatial_point_size))
        if(length(fold_spatial_point_size)==0)fold_spatial_point_size<-2
        if(!is.finite(fold_spatial_point_size))fold_spatial_point_size<-2
        fold_spatial_point_size<-max(.5,min(8,fold_spatial_point_size))
        fold_spatial_alpha<-suppressWarnings(as.numeric(input$fold_spatial_alpha))
        if(length(fold_spatial_alpha)==0)fold_spatial_alpha<-.85
        if(!is.finite(fold_spatial_alpha))fold_spatial_alpha<-.85
        fold_spatial_alpha<-max(.1,min(1,fold_spatial_alpha))
        fold_spatial_x_breaks<-suppressWarnings(as.integer(input$fold_spatial_x_breaks))
        if(length(fold_spatial_x_breaks)==0)fold_spatial_x_breaks<-3
        if(!is.finite(fold_spatial_x_breaks))fold_spatial_x_breaks<-3
        fold_spatial_x_breaks<-max(2,min(8,fold_spatial_x_breaks))
        fold_spatial_y_breaks<-suppressWarnings(as.integer(input$fold_spatial_y_breaks))
        if(length(fold_spatial_y_breaks)==0)fold_spatial_y_breaks<-4
        if(!is.finite(fold_spatial_y_breaks))fold_spatial_y_breaks<-4
        fold_spatial_y_breaks<-max(2,min(8,fold_spatial_y_breaks))
        fold_spatial_show_base<-input$fold_spatial_show_base
        if(length(fold_spatial_show_base)==0 || is.null(fold_spatial_show_base))fold_spatial_show_base<-TRUE
        plot2_theme<-theme_minimal(base_size=fold_plot2_base_size)+
          theme(
            strip.text=element_text(face="bold"),
            plot.title=element_text(face="bold"),
            panel.grid.minor=element_blank()
          )
        plot3_theme<-theme_minimal(base_size=fold_plot3_base_size)+
          theme(
            strip.text=element_text(face="bold"),
            plot.title=element_text(face="bold"),
            panel.grid.minor=element_blank()
          )
        response_theme<-theme_minimal(base_size=fold_response_base_size)+
          theme(
            strip.text=element_text(face="bold"),
            plot.title=element_text(face="bold"),
            panel.grid.minor=element_blank()
          )
        spatial_theme<-theme_minimal(base_size=fold_spatial_base_size)+
          theme(
            strip.text=element_text(face="bold"),
            plot.title=element_text(face="bold"),
            panel.grid.minor=element_blank(),
            axis.text.x=element_text(size=rel(.75)),
            axis.text.y=element_text(size=rel(.8))
          )
        fold_axis_labels<-function(x){
          labs<-try(adaptative_rounding(x),silent=TRUE)
          if(inherits(labs,"try-error"))labs<-signif(x,7)
          as.character(labs)
        }

        p1<-NULL
        p2<-NULL
        p3<-NULL
        p4<-NULL
        p5<-NULL
        p6<-NULL
        p7<-NULL
        build_fold_plots<-FALSE
        has_spatial_fold_plot<-FALSE
        metrics_by_fold_rep<-NULL

        if(m$modelType=="Regression"){
          resample_table$error<-resample_table$pred-resample_table$obs
          resample_table$abs_error<-abs(resample_table$error)

          metrics_by_fold<-do.call(rbind,lapply(split(resample_table,resample_table$Fold),function(x){
            met<-caret::postResample(x$pred,x$obs)
            c(
              n=nrow(x),
              met,
              Bias=mean(x$error,na.rm=TRUE),
              ErrorSD=stats::sd(x$error,na.rm=TRUE),
              P90AbsError=as.numeric(stats::quantile(x$abs_error,0.9,na.rm=TRUE))
            )
          }))
          metrics_by_fold<-data.frame(Fold=rownames(metrics_by_fold),metrics_by_fold,row.names=NULL)
          metrics_by_fold<-metrics_by_fold[order(match(as.character(metrics_by_fold$Fold),fold_levels)),,drop=FALSE]
          metrics_by_fold$Fold<-factor(as.character(metrics_by_fold$Fold),levels=fold_levels)
          vals$caret_down_fold_summary<-metrics_by_fold

          perf_fold<-metrics_by_fold
          r2_range<-range(perf_fold$Rsquared,na.rm=TRUE)
          err_range<-range(perf_fold$RMSE,na.rm=TRUE)
          if(!all(is.finite(r2_range)) || diff(r2_range)==0)r2_range<-c(0,1)
          if(!all(is.finite(err_range)) || diff(err_range)==0)err_range<-err_range+c(-0.5,0.5)
          err_to_r2<-function(x){
            (x-err_range[1])/diff(err_range)*diff(r2_range)+r2_range[1]
          }
          r2_to_err<-function(x){
            (x-r2_range[1])/diff(r2_range)*diff(err_range)+err_range[1]
          }
          perf_fold$RMSE_scaled<-err_to_r2(perf_fold$RMSE)
          if(build_fold_plots){
            p7<-ggplot(perf_fold,aes(x=Fold,group=1))+
              geom_line(aes(y=Rsquared,color="R2"),linewidth=.8)+
              geom_point(aes(y=Rsquared,color="R2"),size=2)+
              geom_line(aes(y=RMSE_scaled,color="RMSE"),linewidth=.8)+
              geom_point(aes(y=RMSE_scaled,color="RMSE"),size=2)+
              scale_y_continuous("R2",sec.axis=sec_axis(~r2_to_err(.),name="RMSE"))+
              scale_color_manual(values=c("R2"="#1b9e77","RMSE"="#d95f02"))+
              labs(title="Fold Performance",x="Fold",color=NULL)+
              base_theme+
              theme(legend.position="bottom")

            p1<-ggplot(resample_table,aes(x=obs,y=pred))+
              geom_point(alpha=.65,color=fold_prediction_color)+
              geom_abline(slope=1,intercept=0,linetype=2,color="gray35")+
              facet_wrap(~Fold)+
              labs(title="Observed vs Predicted by Fold",x="Observed",y="Predicted")+
              prediction_theme

            p2<-ggplot(resample_table,aes(x=Fold,y=abs_error))+
              geom_boxplot(fill=fold_plot2_color,color="gray30",outlier.alpha=.6)+
              labs(title="Absolute Error Distribution by Fold",x="Fold",y="Absolute error")+
              plot2_theme

            p3<-ggplot(resample_table,aes(x=Fold,y=error))+
              geom_hline(yintercept=0,linetype=2,color="gray35")+
              geom_boxplot(fill=fold_plot3_color,color="gray30",outlier.alpha=.6)+
              labs(title="Prediction Bias by Fold",x="Fold",y="Prediction error (predicted - observed)")+
              plot3_theme

            p5<-ggplot(resample_table,aes(x=Fold,y=obs))+
              geom_boxplot(fill=fold_response_color,color="gray30",outlier.alpha=.6)+
              labs(title="Observed Response Distribution by Fold",x="Fold",y="Observed response")+
              response_theme
          }

          metrics_by_fold_rep<-do.call(rbind,lapply(split(resample_table,list(resample_table$Fold,resample_table$Rep),drop=TRUE),function(x){
            met<-caret::postResample(x$pred,x$obs)
            data.frame(
              Fold=as.character(x$Fold[1]),
              Rep=as.character(x$Rep[1]),
              n=nrow(x),
              RMSE=unname(met["RMSE"]),
              Rsquared=unname(met["Rsquared"]),
              MAE=unname(met["MAE"]),
              stringsAsFactors=FALSE
            )
          }))
          metrics_by_fold_rep<-metrics_by_fold_rep[order(match(as.character(metrics_by_fold_rep$Fold),fold_levels),match(as.character(metrics_by_fold_rep$Rep),rep_levels)),,drop=FALSE]
          metrics_by_fold_rep$Fold<-factor(as.character(metrics_by_fold_rep$Fold),levels=fold_levels)
          metrics_by_fold_rep$Rep<-factor(as.character(metrics_by_fold_rep$Rep),levels=rep_levels)

          if(build_fold_plots){
            p6<-ggplot(metrics_by_fold_rep,aes(x=Rep,y=Fold,fill=RMSE))+
              geom_tile(color="white")+
              geom_text(aes(label=sprintf("%.2f",RMSE)),size=3)+
              scale_fill_gradient(low="white",high="#d95f02")+
              labs(title="RMSE Stability by Fold and Repetition",x="Repetition",y="Fold",fill="RMSE")+
              base_theme+
              theme(panel.grid=element_blank())
          }

        } else{
          classes<-sort(unique(c(as.character(resample_table$obs),as.character(resample_table$pred))))
          resample_table$obs<-factor(resample_table$obs,levels=classes)
          resample_table$pred<-factor(resample_table$pred,levels=classes)
          resample_table$correct<-resample_table$pred==resample_table$obs

          metrics_by_fold<-do.call(rbind,lapply(split(resample_table,resample_table$Fold),function(x){
            cm<-caret::confusionMatrix(x$pred,x$obs)
            by_class<-cm$byClass
            if(is.null(dim(by_class))){
              bal_acc<-unname(by_class["Balanced Accuracy"])
            } else{
              bal_acc<-by_class[,"Balanced Accuracy",drop=TRUE]
            }
            c(
              n=nrow(x),
              Accuracy=unname(cm$overall["Accuracy"]),
              Kappa=unname(cm$overall["Kappa"]),
              ErrorRate=mean(!x$correct,na.rm=TRUE),
              MeanBalancedAccuracy=mean(bal_acc,na.rm=TRUE)
            )
          }))
          metrics_by_fold<-data.frame(Fold=rownames(metrics_by_fold),metrics_by_fold,row.names=NULL)
          metrics_by_fold<-metrics_by_fold[order(match(as.character(metrics_by_fold$Fold),fold_levels)),,drop=FALSE]
          metrics_by_fold$Fold<-factor(as.character(metrics_by_fold$Fold),levels=fold_levels)
          vals$caret_down_fold_summary<-metrics_by_fold

          perf_long<-rbind(
            data.frame(Fold=metrics_by_fold$Fold,Metric="Accuracy",Value=metrics_by_fold$Accuracy),
            data.frame(Fold=metrics_by_fold$Fold,Metric="Kappa",Value=metrics_by_fold$Kappa)
          )
          perf_long$Fold<-factor(as.character(perf_long$Fold),levels=fold_levels)
          if(build_fold_plots){
            p7<-ggplot(perf_long,aes(x=Fold,y=Value,color=Metric,group=Metric))+
              geom_line(linewidth=.8)+
              geom_point(size=2)+
              coord_cartesian(ylim=c(0,1))+
              scale_color_manual(values=c("Accuracy"="#1b9e77","Kappa"="#386cb0"))+
              labs(title="Fold Performance",x="Fold",y="Metric value",color=NULL)+
              base_theme+
              theme(legend.position="bottom")

            p1<-ggplot(metrics_by_fold,aes(x=Fold,y=Accuracy))+
              geom_col(fill=fold_prediction_color,color="gray30")+
              coord_cartesian(ylim=c(0,1))+
              labs(title="Accuracy by Fold",x="Fold",y="Accuracy")+
              prediction_theme

            confusion_fold<-as.data.frame(table(
              Fold=resample_table$Fold,
              Observed=factor(resample_table$obs,levels=classes),
              Predicted=factor(resample_table$pred,levels=classes)
            ))
            confusion_fold$Observed<-factor(confusion_fold$Observed,levels=rev(classes))
            fold_acc<-aggregate(correct~Fold,data=resample_table,FUN=mean)
            fold_labels<-setNames(
              paste0(fold_acc$Fold," (Acc. ",sprintf("%.2f",fold_acc$correct),")"),
              fold_acc$Fold
            )

            p2<-ggplot(confusion_fold,aes(x=Predicted,y=Observed,fill=Freq))+
              geom_tile(color="white")+
              geom_text(aes(label=Freq),size=3,color=fold_plot2_text_color)+
              facet_wrap(~Fold,strip.position="top",labeller=as_labeller(fold_labels))+
              scale_x_discrete(position="top")+
              scale_fill_gradientn(colors=fold_plot2_pal_fun(100))+
              labs(title="Confusion Matrix by Fold",x="Predicted",y="Observed",fill="Count")+
              plot2_theme+
              theme(
                strip.placement="outside",
                strip.text=element_text(face="bold",size=9),
                axis.title.x.top=element_text(margin=ggplot2::margin(b=6)),
                axis.title.x.bottom=element_blank(),
                axis.line.x.top=element_line(color="gray35",linewidth=.4),
                axis.ticks.x.top=element_line(color="gray35",linewidth=.4),
                axis.line.y.left=element_line(color="gray35",linewidth=.4),
                axis.ticks.y.left=element_line(color="gray35",linewidth=.4),
                axis.ticks.length.x.top=grid::unit(5,"pt"),
                axis.ticks.length.y.left=grid::unit(5,"pt"),
                panel.grid=element_blank()
              )

            class_error_fold<-aggregate(
              incorrect~Fold+obs,
              data=transform(resample_table,incorrect=!correct),
              FUN=mean
            )
            class_error_fold$obs<-factor(class_error_fold$obs,levels=rev(classes))
            show_class_error_labels<-nrow(class_error_fold)<=80
            p3<-ggplot(class_error_fold,aes(x=Fold,y=obs,fill=incorrect))+
              geom_tile(color="white")+
              scale_fill_gradientn(colors=fold_plot3_pal_fun(100),limits=c(0,1),labels=scales::percent_format())+
              labs(title="Class Error Rate by Fold",x="Fold",y="Observed class",fill="Error rate")+
              plot3_theme+
              theme(panel.grid=element_blank())
            if(show_class_error_labels){
              p3<-p3+geom_text(aes(label=sprintf("%.2f",incorrect)),size=3,color=fold_plot3_text_color)
            }

            p5<-ggplot(resample_table,aes(x=Fold,fill=obs))+
              geom_bar(position="fill",color="white")+
              scale_fill_manual(values=fold_response_pal_fun(length(classes)))+
              scale_y_continuous(labels=scales::percent_format())+
              labs(title="Observed Class Composition by Fold",x="Fold",y="Class proportion",fill="Observed class")+
              response_theme
          }

          metrics_by_fold_rep<-do.call(rbind,lapply(split(resample_table,list(resample_table$Fold,resample_table$Rep),drop=TRUE),function(x){
            data.frame(
              Fold=as.character(x$Fold[1]),
              Rep=as.character(x$Rep[1]),
              n=nrow(x),
              Accuracy=mean(x$pred==x$obs,na.rm=TRUE),
              ErrorRate=mean(x$pred!=x$obs,na.rm=TRUE),
              stringsAsFactors=FALSE
            )
          }))
          metrics_by_fold_rep<-metrics_by_fold_rep[order(match(as.character(metrics_by_fold_rep$Fold),fold_levels),match(as.character(metrics_by_fold_rep$Rep),rep_levels)),,drop=FALSE]
          metrics_by_fold_rep$Fold<-factor(as.character(metrics_by_fold_rep$Fold),levels=fold_levels)
          metrics_by_fold_rep$Rep<-factor(as.character(metrics_by_fold_rep$Rep),levels=rep_levels)

          if(build_fold_plots){
            p6<-ggplot(metrics_by_fold_rep,aes(x=Rep,y=Fold,fill=Accuracy))+
              geom_tile(color="white")+
              geom_text(aes(label=sprintf("%.2f",Accuracy)),size=3)+
              scale_fill_gradient(low="#d95f02",high="#1b9e77",limits=c(0,1))+
              labs(title="Accuracy Stability by Fold and Repetition",x="Repetition",y="Fold",fill="Accuracy")+
              base_theme+
              theme(panel.grid=element_blank())
          }
        }

        xy<-attr(m,"inputs")
        coords<-NULL
        if(!is.null(xy)){
          coords<-attr(vals$saved_data[[xy$Xdatalist]],"coords")
        }
        if(!is.null(coords) && "rowIndex"%in%colnames(resample_table)){
          has_spatial_fold_plot<-TRUE
          if(build_fold_plots){
            sf_dat<-cbind(vals$saved_data[[xy$Xdatalist]],coords)
            sf_dat<-sf::st_as_sf(sf_dat,coords=colnames(coords))
            # rowIndex indexes the training rows (a partition or filtered IDs leave out rows of the Datalist)
            pred_sf<-sf_dat[match(rownames(m$trainingData)[resample_table$rowIndex],rownames(vals$saved_data[[xy$Xdatalist]])),]
            pred_sf$Fold<-resample_table$Fold
            pred_sf$obs<-resample_table$obs
            pred_sf$pred<-resample_table$pred

            if(m$modelType=="Regression"){
              pred_sf$error<-resample_table$error
              pred_sf$abs_error<-resample_table$abs_error
              p4<-ggplot(pred_sf)+
                geom_sf(aes(color=abs_error),size=2,alpha=.85)+
                facet_wrap(~Fold)+
                scale_color_viridis_c(option="magma")+
                labs(title="Spatial Distribution of Absolute Error by Fold",color="Abs. error")+
                base_theme
            } else{
              pred_sf$correct<-resample_table$correct
              p4<-ggplot(pred_sf)+
                geom_sf(aes(color=correct),size=2,alpha=.85)+
                facet_wrap(~Fold)+
                scale_color_manual(values=c(`FALSE`="#d95f02",`TRUE`="#1b9e77"))+
                labs(title="Spatial Distribution of Correct and Incorrect Predictions by Fold",color="Correct")+
                base_theme
            }
          }
        }

        payload<-list(
          m=m,
          p1=p1,p2=p2,p3=p3,p4=p4,p5=p5,p6=p6,p7=p7,
          resample_table=resample_table,
          fold_levels=fold_levels,
          rep_levels=rep_levels,
          has_spatial_fold_plot=has_spatial_fold_plot,
          metrics_by_fold=metrics_by_fold,
          metrics_by_fold_rep=metrics_by_fold_rep,
          fold_pred_table=fold_pred_table,
          fold_prediction_color=fold_prediction_color,
          fold_prediction_base_size=fold_prediction_base_size,
          fold_plot2_color=fold_plot2_color,
          fold_plot2_text_color=fold_plot2_text_color,
          fold_plot2_palette=fold_plot2_palette,
          fold_plot2_base_size=fold_plot2_base_size,
          fold_plot3_color=fold_plot3_color,
          fold_plot3_text_color=fold_plot3_text_color,
          fold_plot3_palette=fold_plot3_palette,
          fold_plot3_base_size=fold_plot3_base_size,
          fold_response_color=fold_response_color,
          fold_response_palette=fold_response_palette,
          fold_response_base_size=fold_response_base_size
        )
        fold_metrics_cache(list(key=fold_payload_key,payload=payload))
      }
      fold_payload_current(payload)
      vals$caret_fold_plot1<-payload$p1
      vals$caret_fold_plot2<-payload$p2
      vals$caret_fold_plot3<-payload$p3
      vals$caret_fold_plot4<-payload$p4
      vals$caret_fold_plot5<-payload$p5
      vals$caret_fold_plot6<-payload$p6
      vals$caret_fold_plot7<-payload$p7
      vals$caret_down_fold_summary<-payload$metrics_by_fold
      vals$caret_down_fold_stability<-payload$metrics_by_fold_rep
      vals$caret_down_fold_predictions<-payload$fold_pred_table
      fold_summary_round<-isolate(if(is.null(input$round_fold_summary))2 else input$round_fold_summary)
      fold_stability_round<-isolate(if(is.null(input$round_fold_stability))2 else input$round_fold_stability)
      fold_tab_values<-c("summary","fold_predictions","performance","prediction","diagnostics","response","stability",if(isTRUE(has_spatial_fold_plot))"spatial")
      fold_selected<-isolate(input$fold_tabs)
      if(length(fold_selected)==0 || is.null(fold_selected) || !fold_selected%in%fold_tab_values)fold_selected<-"summary"
      fold_diag_selected<-isolate(input$fold_diag_tabs)
      if(length(fold_diag_selected)==0 || is.null(fold_diag_selected) || !fold_diag_selected%in%c("plot2","plot3"))fold_diag_selected<-"plot2"
      fold_diag_plot2_title<-if(m$modelType=="Regression")"Absolute Error" else "Confusion Matrix"
      fold_diag_plot3_title<-if(m$modelType=="Regression")"Bias" else "Class Error"

      tabs<-list(
        tabPanel(
          "2.2.1 Summary",
          value="summary",
          div(
            class="performance_nav_actions",
            tiphelp_icon(actionLink(ns('caret_down_fold_summary'),span("+ Download",icon("fas fa-download"),icon("fas fa-table")),style="button_active"),"+ Download Table","bottom")
          ),
          div(
            class="fold_table_row",
            div(class="fold_round_control",numericInput(ns("round_fold_summary"),"Round",value=fold_summary_round,min=0,max=8,step=1)),
            div(class="half-drop-inline fold_table_wrap",uiOutput(ns("fold_summary_table")))
          )
        ),
        tabPanel(
          "2.2.2 Fold predictions",
          value="fold_predictions",
          div(
            class="performance_nav_actions",
            tiphelp_icon(actionLink(ns('caret_down_fold_predictions'),span("+ Download",icon("fas fa-download"),icon("fas fa-table")),style="button_active"),"+ Download Table","bottom")
          ),
          div(
            class="half-drop-inline fold_table_wrap",
            uiOutput(ns("fold_predictions_table"))
          )
        ),
        tabPanel(
          "2.2.3 Performance",
          value="performance",
          div(
            class="performance_nav_actions",
            tiphelp_icon(actionLink(ns('down_fold_plot7'),span("Download plot",icon("download")),style="button_active"),"Download plot","bottom")
          ),
          div(class="fold_plot_wrap",plotOutput(ns("fold_plot7"),height="420px"))
        ),
        tabPanel(
          "2.2.4 Prediction",
          value="prediction",
          div(
            class="performance_nav_actions",
            tiphelp_icon(actionLink(ns('down_fold_plot1'),span("Download plot",icon("download")),style="button_active"),"Download plot","bottom")
          ),
          div(
            class="fold_plot_row",
            div(
              class="fold_plot_controls",
              colourpicker::colourInput(ns("fold_prediction_color"),"Color",value=fold_prediction_color,showColour="background",allowTransparent=TRUE),
              numericInput(ns("fold_prediction_base_size"),"Base size",value=fold_prediction_base_size,min=8,max=24,step=1)
            ),
            div(class="fold_plot_wrap",plotOutput(ns("fold_plot1"),height="420px"))
          )
        ),
        tabPanel(if(m$modelType=="Regression")"2.2.5 Error" else "2.2.5 Classes",
                 value="diagnostics",
                 tabsetPanel(
                   NULL,
                   id=ns("fold_diag_tabs"),
                   selected=fold_diag_selected,
                   tabPanel(
                     fold_diag_plot2_title,
                     value="plot2",
                     div(
                       class="fold_plot_row",
                       div(
                         class="fold_plot_controls",
                         if(m$modelType=="Regression"){
                           colourpicker::colourInput(ns("fold_plot2_color"),"Color",value=fold_plot2_color,showColour="background",allowTransparent=TRUE)
                         } else{
                           tagList(
                             pickerInput_fromtop_live(
                               inputId=ns("fold_plot2_palette"),
                               label="Palette",
                               choices=vals$colors_img$val,
                               selected="Blues",
                               options=shinyWidgets::pickerOptions(windowPadding="top"),
                               choicesOpt=list(content=vals$colors_img$img)
                             ),
                             colourpicker::colourInput(ns("fold_plot2_text_color"),"Text",value="black",showColour="background",allowTransparent=TRUE)
                           )
                         },
                         numericInput(ns("fold_plot2_base_size"),"Base size",value=fold_plot2_base_size,min=8,max=24,step=1)
                       ),
                       div(
                         class="fold_plot_wrap",
                         div(
                           class="performance_nav_actions",
                           tiphelp_icon(actionLink(ns('down_fold_plot2'),span("Download plot",icon("download")),style="button_active"),"Download plot","bottom")
                         ),
                         plotOutput(ns("fold_plot2"),height="420px")
                       )
                     )
                   ),
                   tabPanel(
                     fold_diag_plot3_title,
                     value="plot3",
                     div(
                       class="fold_plot_row",
                       div(
                         class="fold_plot_controls",
                         if(m$modelType=="Regression"){
                           colourpicker::colourInput(ns("fold_plot3_color"),"Color",value=fold_plot3_color,showColour="background",allowTransparent=TRUE)
                         } else{
                           tagList(
                             pickerInput_fromtop_live(
                               inputId=ns("fold_plot3_palette"),
                               label="Palette",
                               choices=vals$colors_img$val,
                               selected=fold_plot3_palette,
                               options=shinyWidgets::pickerOptions(windowPadding="top"),
                               choicesOpt=list(content=vals$colors_img$img)
                             ),
                             colourpicker::colourInput(ns("fold_plot3_text_color"),"Text",value=fold_plot3_text_color,showColour="background",allowTransparent=TRUE)
                           )
                         },
                         numericInput(ns("fold_plot3_base_size"),"Base size",value=fold_plot3_base_size,min=8,max=24,step=1)
                       ),
                       div(
                         class="fold_plot_wrap",
                         div(
                           class="performance_nav_actions",
                           tiphelp_icon(actionLink(ns('down_fold_plot3'),span("Download plot",icon("download")),style="button_active"),"Download plot","bottom")
                         ),
                         plotOutput(ns("fold_plot3"),height="420px")
                       )
                     )
                   )
                 )),
        tabPanel(
          "2.2.6 Response",
          value="response",
          div(
            class="fold_plot_row",
            div(
              class="fold_plot_controls",
              if(m$modelType=="Regression"){
                colourpicker::colourInput(ns("fold_response_color"),"Color",value=fold_response_color,showColour="background",allowTransparent=TRUE)
              } else{
                pickerInput_fromtop_live(
                  inputId=ns("fold_response_palette"),
                  label="Palette",
                  choices=vals$colors_img$val,
                  selected=fold_response_palette,
                  options=shinyWidgets::pickerOptions(windowPadding="top"),
                  choicesOpt=list(content=vals$colors_img$img)
                )
              },
              numericInput(ns("fold_response_base_size"),"Base size",value=fold_response_base_size,min=8,max=24,step=1)
            ),
            div(
              class="fold_plot_wrap",
              div(
                class="performance_nav_actions",
                tiphelp_icon(actionLink(ns('down_fold_plot5'),span("Download plot",icon("download")),style="button_active"),"Download plot","bottom")
              ),
              plotOutput(ns("fold_plot5"),height="360px")
            )
          )
        ),
        tabPanel("2.2.7 Stability",
                 value="stability",
                 div(
                   class="performance_nav_actions",
                   tiphelp_icon(actionLink(ns('caret_down_fold_stability'),span("+ Download",icon("fas fa-download"),icon("fas fa-table")),style="button_active"),"+ Download Table","bottom")
                 ),
                 div(
                   class="fold_table_row",
                   div(class="fold_round_control",numericInput(ns("round_fold_stability"),"Round",value=fold_stability_round,min=0,max=8,step=1)),
                   div(class="half-drop-inline fold_table_wrap",uiOutput(ns("fold_stability_table")))
                 ),
                 div(
                   class="performance_nav_actions",
                   tiphelp_icon(actionLink(ns('down_fold_plot6'),span("Download plot",icon("download")),style="button_active"),"Download plot","bottom")
                 ),
                 plotOutput(ns("fold_plot6"),height="360px"))
      )
      if(isTRUE(has_spatial_fold_plot)){
        tabs<-c(tabs,list(tabPanel(
          "2.2.8 Spatial",
          value="spatial",
          div(
            class="performance_nav_actions",
            tiphelp_icon(actionLink(ns('down_fold_plot4'),span("Download plot",icon("download")),style="button_active"),"Download plot","bottom")
          ),
          plotOutput(ns("fold_plot4"),height="460px")
        )))
      }

      do.call(tabsetPanel,c(list(NULL,id=ns("fold_tabs"),selected=fold_selected),tabs))
    })

    fold_plot_payload<-reactive({
      payload<-fold_payload_current()
      req(!is.null(payload))
      payload
    })

    fold_build_plot<-function(payload,plot_id){
      m<-payload$m
      resample_table<-payload$resample_table
      metrics_by_fold<-payload$metrics_by_fold
      metrics_by_fold_rep<-payload$metrics_by_fold_rep
      fold_levels<-payload$fold_levels
      rep_levels<-payload$rep_levels

      base_theme<-ggplot2::theme_minimal(base_size=12)+
        ggplot2::theme(
          strip.text=element_text(face="bold"),
          plot.title=element_text(face="bold"),
          panel.grid.minor=element_blank()
        )
      numeric_input_value<-function(id,default,min_value,max_value){
        value<-suppressWarnings(as.numeric(input[[id]]))
        if(length(value)==0 || !is.finite(value))value<-default
        max(min_value,min(max_value,value))
      }
      color_input_value<-function(id,default){
        value<-input[[id]]
        if(length(value)==0 || is.null(value))default else value
      }
      palette_input_value<-function(id,default){
        value<-input[[id]]
        if(length(value)==0 || is.null(value))value<-default
        if(!value%in%names(vals$newcolhabs))value<-default
        if(!value%in%names(vals$newcolhabs))value<-names(vals$newcolhabs)[1]
        value
      }
      plot_theme<-function(base_size){
        theme_minimal(base_size=base_size)+
          theme(
            strip.text=element_text(face="bold"),
            plot.title=element_text(face="bold"),
            panel.grid.minor=element_blank()
          )
      }

      if(m$modelType=="Regression"){
        if(plot_id=="p7"){
          perf_fold<-metrics_by_fold
          r2_range<-range(perf_fold$Rsquared,na.rm=TRUE)
          err_range<-range(perf_fold$RMSE,na.rm=TRUE)
          if(!all(is.finite(r2_range)) || diff(r2_range)==0)r2_range<-c(0,1)
          if(!all(is.finite(err_range)) || diff(err_range)==0)err_range<-err_range+c(-0.5,0.5)
          err_to_r2<-function(x){
            (x-err_range[1])/diff(err_range)*diff(r2_range)+r2_range[1]
          }
          r2_to_err<-function(x){
            (x-r2_range[1])/diff(r2_range)*diff(err_range)+err_range[1]
          }
          perf_fold$RMSE_scaled<-err_to_r2(perf_fold$RMSE)
          return(ggplot(perf_fold,aes(x=Fold,group=1))+
                   geom_line(aes(y=Rsquared,color="R2"),linewidth=.8)+
                   geom_point(aes(y=Rsquared,color="R2"),size=2)+
                   geom_line(aes(y=RMSE_scaled,color="RMSE"),linewidth=.8)+
                   geom_point(aes(y=RMSE_scaled,color="RMSE"),size=2)+
                   scale_y_continuous("R2",sec.axis=sec_axis(~r2_to_err(.),name="RMSE"))+
                   scale_color_manual(values=c("R2"="#1b9e77","RMSE"="#d95f02"))+
                   labs(title="Fold Performance",x="Fold",color=NULL)+
                   base_theme+
                   theme(legend.position="bottom"))
        }
        if(plot_id=="p1"){
          fold_prediction_color<-color_input_value("fold_prediction_color","#2c7fb8")
          fold_prediction_base_size<-numeric_input_value("fold_prediction_base_size",12,8,24)
          return(ggplot(resample_table,aes(x=obs,y=pred))+
                   geom_point(alpha=.65,color=fold_prediction_color)+
                   geom_abline(slope=1,intercept=0,linetype=2,color="gray35")+
                   facet_wrap(~Fold)+
                   labs(title="Observed vs Predicted by Fold",x="Observed",y="Predicted")+
                   plot_theme(fold_prediction_base_size))
        }
        if(plot_id=="p2"){
          fold_plot2_color<-color_input_value("fold_plot2_color","#c3cc74ff")
          fold_plot2_base_size<-numeric_input_value("fold_plot2_base_size",12,8,24)
          return(ggplot(resample_table,aes(x=Fold,y=abs_error))+
                   geom_boxplot(fill=fold_plot2_color,color="gray30",outlier.alpha=.6)+
                   labs(title="Absolute Error Distribution by Fold",x="Fold",y="Absolute error")+
                   plot_theme(fold_plot2_base_size))
        }
        if(plot_id=="p3"){
          fold_plot3_color<-color_input_value("fold_plot3_color","#7bcc7dff")
          fold_plot3_base_size<-numeric_input_value("fold_plot3_base_size",12,8,24)
          return(ggplot(resample_table,aes(x=Fold,y=error))+
                   geom_hline(yintercept=0,linetype=2,color="gray35")+
                   geom_boxplot(fill=fold_plot3_color,color="gray30",outlier.alpha=.6)+
                   labs(title="Prediction Bias by Fold",x="Fold",y="Prediction error (predicted - observed)")+
                   plot_theme(fold_plot3_base_size))
        }
        if(plot_id=="p5"){
          fold_response_color<-color_input_value("fold_response_color","#7bcc7dff")
          fold_response_base_size<-numeric_input_value("fold_response_base_size",12,8,24)
          return(ggplot(resample_table,aes(x=Fold,y=obs))+
                   geom_boxplot(fill=fold_response_color,color="gray30",outlier.alpha=.6)+
                   labs(title="Observed Response Distribution by Fold",x="Fold",y="Observed response")+
                   plot_theme(fold_response_base_size))
        }
        if(plot_id=="p6"){
          return(ggplot(metrics_by_fold_rep,aes(x=Rep,y=Fold,fill=RMSE))+
                   geom_tile(color="white")+
                   geom_text(aes(label=sprintf("%.2f",RMSE)),size=3)+
                   scale_fill_gradient(low="white",high="#d95f02")+
                   labs(title="RMSE Stability by Fold and Repetition",x="Repetition",y="Fold",fill="RMSE")+
                   base_theme+
                   theme(panel.grid=element_blank()))
        }
      } else{
        classes<-sort(unique(c(as.character(resample_table$obs),as.character(resample_table$pred))))
        resample_table$obs<-factor(resample_table$obs,levels=classes)
        resample_table$pred<-factor(resample_table$pred,levels=classes)
        resample_table$correct<-resample_table$pred==resample_table$obs
        if(plot_id=="p7"){
          perf_long<-rbind(
            data.frame(Fold=metrics_by_fold$Fold,Metric="Accuracy",Value=metrics_by_fold$Accuracy),
            data.frame(Fold=metrics_by_fold$Fold,Metric="Kappa",Value=metrics_by_fold$Kappa)
          )
          perf_long$Fold<-factor(as.character(perf_long$Fold),levels=fold_levels)
          return(ggplot(perf_long,aes(x=Fold,y=Value,color=Metric,group=Metric))+
                   geom_line(linewidth=.8)+
                   geom_point(size=2)+
                   coord_cartesian(ylim=c(0,1))+
                   scale_color_manual(values=c("Accuracy"="#1b9e77","Kappa"="#386cb0"))+
                   labs(title="Fold Performance",x="Fold",y="Metric value",color=NULL)+
                   base_theme+
                   theme(legend.position="bottom"))
        }
        if(plot_id=="p1"){
          fold_prediction_color<-color_input_value("fold_prediction_color","#2c7fb8")
          fold_prediction_base_size<-numeric_input_value("fold_prediction_base_size",12,8,24)
          return(ggplot(metrics_by_fold,aes(x=Fold,y=Accuracy))+
                   geom_col(fill=fold_prediction_color,color="gray30")+
                   coord_cartesian(ylim=c(0,1))+
                   labs(title="Accuracy by Fold",x="Fold",y="Accuracy")+
                   plot_theme(fold_prediction_base_size))
        }
        if(plot_id=="p2"){
          fold_plot2_palette<-palette_input_value("fold_plot2_palette","Blues")
          fold_plot2_text_color<-color_input_value("fold_plot2_text_color","black")
          fold_plot2_base_size<-numeric_input_value("fold_plot2_base_size",12,8,24)
          confusion_fold<-as.data.frame(table(
            Fold=resample_table$Fold,
            Observed=factor(resample_table$obs,levels=classes),
            Predicted=factor(resample_table$pred,levels=classes)
          ))
          confusion_fold$Observed<-factor(confusion_fold$Observed,levels=rev(classes))
          fold_acc<-aggregate(correct~Fold,data=resample_table,FUN=mean)
          fold_labels<-setNames(
            paste0(fold_acc$Fold," (Acc. ",sprintf("%.2f",fold_acc$correct),")"),
            fold_acc$Fold
          )
          return(ggplot(confusion_fold,aes(x=Predicted,y=Observed,fill=Freq))+
                   geom_tile(color="white")+
                   geom_text(aes(label=Freq),size=3,color=fold_plot2_text_color)+
                   facet_wrap(~Fold,strip.position="top",labeller=as_labeller(fold_labels))+
                   scale_x_discrete(position="top")+
                   scale_fill_gradientn(colors=vals$newcolhabs[[fold_plot2_palette]](100))+
                   labs(title="Confusion Matrix by Fold",x="Predicted",y="Observed",fill="Count")+
                   plot_theme(fold_plot2_base_size)+
                   theme(
                     strip.placement="outside",
                     strip.text=element_text(face="bold",size=9),
                     axis.title.x.top=element_text(margin=ggplot2::margin(b=6)),
                     axis.title.x.bottom=element_blank(),
                     axis.line.x.top=element_line(color="gray35",linewidth=.4),
                     axis.ticks.x.top=element_line(color="gray35",linewidth=.4),
                     axis.line.y.left=element_line(color="gray35",linewidth=.4),
                     axis.ticks.y.left=element_line(color="gray35",linewidth=.4),
                     axis.ticks.length.x.top=grid::unit(5,"pt"),
                     axis.ticks.length.y.left=grid::unit(5,"pt"),
                     panel.grid=element_blank()
                   ))
        }
        if(plot_id=="p3"){
          heat_palette<-vals$colors_img$val[grep("heat",vals$colors_img$val,ignore.case=TRUE)]
          if(length(heat_palette)==0)heat_palette<-names(vals$newcolhabs)[grep("heat",names(vals$newcolhabs),ignore.case=TRUE)]
          if(length(heat_palette)==0)heat_palette<-vals$colors_img$val[1]
          fold_plot3_palette<-palette_input_value("fold_plot3_palette",heat_palette[1])
          fold_plot3_text_color<-color_input_value("fold_plot3_text_color","black")
          fold_plot3_base_size<-numeric_input_value("fold_plot3_base_size",12,8,24)
          class_error_fold<-aggregate(
            incorrect~Fold+obs,
            data=transform(resample_table,incorrect=!correct),
            FUN=mean
          )
          class_error_fold$obs<-factor(class_error_fold$obs,levels=rev(classes))
          p<-ggplot(class_error_fold,aes(x=Fold,y=obs,fill=incorrect))+
            geom_tile(color="white")+
            scale_fill_gradientn(colors=vals$newcolhabs[[fold_plot3_palette]](100),limits=c(0,1),labels=scales::percent_format())+
            labs(title="Class Error Rate by Fold",x="Fold",y="Observed class",fill="Error rate")+
            plot_theme(fold_plot3_base_size)+
            theme(panel.grid=element_blank())
          if(nrow(class_error_fold)<=80){
            p<-p+geom_text(aes(label=sprintf("%.2f",incorrect)),size=3,color=fold_plot3_text_color)
          }
          return(p)
        }
        if(plot_id=="p5"){
          fold_response_palette<-palette_input_value("fold_response_palette",vals$colors_img$val[1])
          fold_response_base_size<-numeric_input_value("fold_response_base_size",12,8,24)
          return(ggplot(resample_table,aes(x=Fold,fill=obs))+
                   geom_bar(position="fill",color="white")+
                   scale_fill_manual(values=vals$newcolhabs[[fold_response_palette]](length(classes)))+
                   scale_y_continuous(labels=scales::percent_format())+
                   labs(title="Observed Class Composition by Fold",x="Fold",y="Class proportion",fill="Observed class")+
                   plot_theme(fold_response_base_size))
        }
        if(plot_id=="p6"){
          return(ggplot(metrics_by_fold_rep,aes(x=Rep,y=Fold,fill=Accuracy))+
                   geom_tile(color="white")+
                   geom_text(aes(label=sprintf("%.2f",Accuracy)),size=3)+
                   scale_fill_gradient(low="#d95f02",high="#1b9e77",limits=c(0,1))+
                   labs(title="Accuracy Stability by Fold and Repetition",x="Repetition",y="Fold",fill="Accuracy")+
                   base_theme+
                   theme(panel.grid=element_blank()))
        }
      }

      if(plot_id=="p4" && isTRUE(payload$has_spatial_fold_plot)){
        xy<-attr(m,"inputs")
        coords<-NULL
        if(!is.null(xy)){
          coords<-attr(vals$saved_data[[xy$Xdatalist]],"coords")
        }
        req(!is.null(coords))
        sf_dat<-cbind(vals$saved_data[[xy$Xdatalist]],coords)
        sf_dat<-sf::st_as_sf(sf_dat,coords=colnames(coords))
        # rowIndex indexes the training rows (a partition or filtered IDs leave out rows of the Datalist)
        pred_sf<-sf_dat[match(rownames(m$trainingData)[resample_table$rowIndex],rownames(vals$saved_data[[xy$Xdatalist]])),]
        pred_sf$Fold<-resample_table$Fold
        pred_sf$obs<-resample_table$obs
        pred_sf$pred<-resample_table$pred
        if(m$modelType=="Regression"){
          pred_sf$error<-resample_table$error
          pred_sf$abs_error<-resample_table$abs_error
          return(ggplot(pred_sf)+
                   geom_sf(aes(color=abs_error),size=2,alpha=.85)+
                   facet_wrap(~Fold)+
                   scale_color_viridis_c(option="magma")+
                   labs(title="Spatial Distribution of Absolute Error by Fold",color="Abs. error")+
                   base_theme)
        }
        pred_sf$correct<-resample_table$correct
        return(ggplot(pred_sf)+
                 geom_sf(aes(color=correct),size=2,alpha=.85)+
                 facet_wrap(~Fold)+
                 scale_color_manual(values=c(`FALSE`="#d95f02",`TRUE`="#1b9e77"))+
                 labs(title="Spatial Distribution of Correct and Incorrect Predictions by Fold",color="Correct")+
                 base_theme)
      }

      validate(need(FALSE,"This plot is not available for the selected model."))
    }

    output$fold_summary_table<-renderUI({
      payload<-fold_plot_payload()
      req(payload$metrics_by_fold)
      fold_summary_round<-if(is.null(input$round_fold_summary))2 else input$round_fold_summary
      inline(fixed_dt(fold_round_table(payload$metrics_by_fold,fold_summary_round),pageLength=10,dom="t",extensions=c("FixedHeader")))
    })

    output$fold_stability_table<-renderUI({
      payload<-fold_plot_payload()
      req(payload$metrics_by_fold_rep)
      fold_stability_round<-if(is.null(input$round_fold_stability))2 else input$round_fold_stability
      inline(fixed_dt(fold_round_table(payload$metrics_by_fold_rep,fold_stability_round),pageLength=10,dom="t",extensions=c("FixedHeader")))
    })

    output$fold_predictions_table<-renderUI({
      payload<-fold_plot_payload()
      req(payload$fold_pred_table)
      inline(DT::datatable(
        payload$fold_pred_table,
        rownames=FALSE,
        class="nowrap compact",
        width="100%",
        options=list(dom="ltp",pageLength=20,scrollX=TRUE,autoWidth=FALSE)
      ))
    })

    output$fold_plot1<-renderPlot({p<-fold_build_plot(fold_plot_payload(),"p1");vals$caret_fold_plot1<-p;p})
    output$fold_plot2<-renderPlot({p<-fold_build_plot(fold_plot_payload(),"p2");vals$caret_fold_plot2<-p;p})
    output$fold_plot3<-renderPlot({p<-fold_build_plot(fold_plot_payload(),"p3");vals$caret_fold_plot3<-p;p})
    output$fold_plot4<-renderPlot({p<-fold_build_plot(fold_plot_payload(),"p4");vals$caret_fold_plot4<-p;p})
    output$fold_plot5<-renderPlot({p<-fold_build_plot(fold_plot_payload(),"p5");vals$caret_fold_plot5<-p;p})
    output$fold_plot6<-renderPlot({p<-fold_build_plot(fold_plot_payload(),"p6");vals$caret_fold_plot6<-p;p})
    output$fold_plot7<-renderPlot({p<-fold_build_plot(fold_plot_payload(),"p7");vals$caret_fold_plot7<-p;p})

    observeEvent(ignoreInit = T,input$caret_down_fold_summary,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste(attr(model(),"model_tag"),"_","fold_summary")
      mod_downcenter <- callModule(module_server_downcenter, "downcenter", vals=vals, message="Download Fold Summary", data=vals$caret_down_fold_summary, name=name)
    })

    observeEvent(ignoreInit = T,input$caret_down_fold_predictions,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste(attr(model(),"model_tag"),"_","fold_predictions")
      mod_downcenter <- callModule(module_server_downcenter, "downcenter", vals=vals, message="Download Fold Predictions", data=vals$caret_down_fold_predictions, name=name)
    })

    observeEvent(ignoreInit = T,input$caret_down_fold_stability,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste(attr(model(),"model_tag"),"_","fold_stability")
      mod_downcenter <- callModule(module_server_downcenter, "downcenter", vals=vals, message="Download Fold Stability", data=vals$caret_down_fold_stability, name=name)
    })

    down_fold_plot<-function(plot_id,plot_title,name_suffix){
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic<-vals[[plot_id]]
      name_c<-paste(attr(model(),"model_tag"),name_suffix,sep="_")
      datalist_name<-attr(model(),"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs",vals=vals,generic=generic,message=plot_title,datalist_name=datalist_name,name_c=name_c)
    }

    observeEvent(ignoreInit = T,input$down_fold_plot1,{
      down_fold_plot("caret_fold_plot1","Fold prediction plot","fold_prediction")
    })

    observeEvent(ignoreInit = T,input$down_fold_plot2,{
      down_fold_plot("caret_fold_plot2","Fold diagnostic plot","fold_diagnostic_1")
    })

    observeEvent(ignoreInit = T,input$down_fold_plot3,{
      down_fold_plot("caret_fold_plot3","Fold diagnostic plot","fold_diagnostic_2")
    })

    observeEvent(ignoreInit = T,input$down_fold_plot4,{
      down_fold_plot("caret_fold_plot4","Fold spatial plot","fold_spatial")
    })

    observeEvent(ignoreInit = T,input$down_fold_plot5,{
      down_fold_plot("caret_fold_plot5","Fold response plot","fold_response")
    })

    observeEvent(ignoreInit = T,input$down_fold_plot6,{
      down_fold_plot("caret_fold_plot6","Fold stability plot","fold_stability")
    })

    observeEvent(ignoreInit = T,input$down_fold_plot7,{
      down_fold_plot("caret_fold_plot7","Fold performance plot","fold_performance")
    })

    output$pd_out<-renderUI({
      pd$server('partial_dependence',model(),vals)
      NULL
    })
    output$out_permutation_importance<-renderUI({
      permutation_importance$server("caret",vals)
      NULL
    })
    output$explainer_out<-renderUI({
      rf_explainer$server('explain',vals)
      NULL
    })


    rfe_inserted<-FALSE
    observeEvent(vals$cmodel,{
      req(vals$cmodel)
      if(isTRUE(rfe_inserted)) removeTab('tab2',"rfe")
      rfe_inserted<<-FALSE
      if(vals$cmodel=='rf'){
        rfe_inserted<<-TRUE
        insertTab('tab2',
                  tabPanel("2.7. randomForestExplainer",
                           value="rfe",
                           div(style="margin-top: -10px",
                               rf_explainer$ui(ns("explain")),
                               uiOutput(ns("explainer_out")
                               ))
                  )
        )

      }


    })

    # model-specific tabs inserted for the current model: only these are removed (removing a tab that
    # does not exist logged a client error for each of the other model types)
    msp_inserted<-character(0)
    insert_msp<-function(tab){
      msp_inserted<<-c(msp_inserted,tab$attribs[["data-value"]])
      insertTab('tab2',tab)
    }
    observeEvent(vals$cur_caret_model,{
      for(v in msp_inserted) removeTab('tab2',v)
      msp_inserted<<-character(0)
      req(length(model()$finalModel)>0)

      if(inherits(model()$finalModel,"lda")){
        insert_msp(
                  tabPanel("2.7 Discriminant axes",value="msp_lda",
                           msp_lda$ui(ns("lda"),model()),
                           uiOutput(ns("lda_plot"))
                  ))
      } else if(inherits(model()$finalModel,"NaiveBayes")){
        insert_msp(
                  tabPanel("2.7 Densities",value="msp_nb",
                           msp_nb$ui(ns("nb"),model()),
                           uiOutput(ns("nb_density"))
                  ))
      } else if(inherits(model()$finalModel,"randomForest")){
        insert_msp(
                  tabPanel("2.8 Trees",value="msp_rf",
                           msp_rf$ui(ns("rf"),vals),
                           uiOutput(ns("rf_trees"))
                  ))
      } else if(inherits(model()$finalModel,"kohonen")) {
        insert_msp(
                  tabPanel("2.7 BMU plot",value="msp_xyf",
                           msp_xyf$ui(ns("xyf"),vals),
                           uiOutput(ns("xyf_plot"))
                  ))
      } else if(model()$modelInfo$label=="Stacked AutoEncoder Deep Neural Network") {
        insert_msp(
                  tabPanel("2.7 Network",value="msp_dnn",
                           msp_dnn$ui(ns("dnn"),vals),
                           uiOutput(ns("dnn_plot"))
                  ))
      } else if(inherits(model()$finalModel,"avNNet")) {
        insert_msp(
                  tabPanel("2.7 Network",value="msp_avNNet",
                           msp_dnn$ui(ns("avNNet"),vals),
                           uiOutput(ns("avNNet_plot"))
                  ))

      } else if(model()$method%in%c('nnet','pcaNNet','monmlp','mlpML')) {
        insert_msp(
                  tabPanel("2.7 Network",value="msp_nnet",
                           msp_dnn$ui(ns("nnet"),vals),
                           uiOutput(ns("nnet_plot"))
                  ))
      }
      if(model()$method%in%c('monmlp')){
        insert_msp(
                  tabPanel("2.8 monmlp",value="msp_monmlp",
                           msp_monmlp$ui(ns("monmlp"),vals),
                           uiOutput(ns("monmlp_plot"))
                  ))
      } else if(model()$method%in%c('rpart','evtree')) {
        insert_msp(
                  tabPanel("2.7 Tree Plot",value="msp_rpart",
                           msp_rpart$ui(ns("rpart"),vals),
                           uiOutput(ns("rpart_plot"))
                  ))
      } else if(model()$method%in%c("cforest")) {
        insert_msp(
                  tabPanel("2.7 Tree Plot",value="msp_cforest",
                           msp_cforest$ui(ns("cforest"),vals),
                           uiOutput(ns("cforest_plot"))
                  ))
      }



    })

    # each output re-renders with the new model before its tab is removed: start the model-specific
    # server only for its own model type (e.g. the network of a gbm model ended the session)
    output$cforest_plot<-renderUI({
      req(model()$method%in%"cforest")
      msp_cforest$server("cforest",model(),vals)
      NULL
    })
    output$rpart_plot<-renderUI({
      req(model()$method%in%c('rpart','evtree'))
      msp_rpart$server("rpart",model(),vals)
      NULL
    })

    output$monmlp_plot<-renderUI({
      req(model()$method%in%'monmlp')
      msp_monmlp$server("monmlp",model(),vals)
      NULL
    })

    output$dnn_plot<-renderUI({
      req(identical(model()$modelInfo$label,"Stacked AutoEncoder Deep Neural Network"))
      msp_dnn$server("dnn",model(),vals)
      NULL
    })

    output$avNNet_plot<-renderUI({
      req(inherits(model()$finalModel,"avNNet"))
      msp_dnn$server_avNNet("avNNet",model(),vals)
      NULL
    })

    output$nnet_plot<-renderUI({
      req(model()$method%in%c('nnet','pcaNNet','monmlp','mlpML'))
      msp_dnn$server_nnet("nnet",model(),vals)
      NULL
    })

    output$xyf_plot<-renderUI({
      req(inherits(model()$finalModel,"kohonen"))
      msp_xyf$server("xyf",model(),vals)
      NULL
    })

    output$rf_trees<-renderUI({
      req(inherits(model()$finalModel,"randomForest"))
      msp_rf$server("rf",vals)
      NULL
    })


    output$lda_plot<-renderUI({
      req(inherits(model()$finalModel,"lda"))
      msp_lda$server("lda",model(),vals)
      NULL
    })
    output$nb_density<-renderUI({
      req(inherits(model()$finalModel,"NaiveBayes"))
      msp_nb$server("nb",model(),vals)
      NULL
    })
    output$pair_out<-renderUI({
      caret_pairs$server('ggpairs',model(),vals)
      NULL
    })


    model_training_metrics<-function(m){
      req(length(m$modelType)>0)
      metric<-if(m$modelType=="Classification"){
        c( "Accuracy","Kappa")

      } else{
        c( "Rsquared","RMSE")
      }
      metric<-data.frame(
        metric=metric,
        value=unlist(m$results[rownames(m$bestTune),metric])
      )
    }
    output$prin_model_args<-renderUI({
      model<-vals$cur_caret_model
      req(model)
      param<-model$finalModel
      # acc<-model$results[rownames(model$bestTune),model$metric]
      metric<-model_training_metrics(model)

      div(
        div(style="font-size: 11px",

            strong_forest("Running time"),
            # models from older savepoints have no run_time attribute (round(NULL) failed)
            em(if(length(attr(model,"run_time"))==1) format(round(attr(model, "run_time"), 2)) else "not recorded")



        ),
        div(style="display: flex; gap: 3px; font-size: 11px",

            div(strong_forest(paste0("Resampling performance - "))),
            div(style="display: flex; gap: 6px",

                emgray(paste0(metric$metric[1],':')),
                strong(round(metric$value[1],4)),
                emgray(paste0(metric$metric[2],':')),
                strong(round(metric$value[2],4))

            )




        )
      )
    })
    output$tab2_1<-renderUI({
      column(12, class="mp0 inline_pickers",

             #uiOutput(ns('prin_model_wei')),

             uiOutput(ns('prin_model_args')),


             column(6,class="mp0",
                    box_caret(ns('7'),click=F,title="Model Print",
                              button_title = shinyBS::popify(
                                downloadLink(ns("down_caret_results"),label=span(icon("download"),"Download model")),NULL,
                                HTML(paste0(
                                  div(HTML(paste0("Download model as ",em('rds')," file to be read in R as", code('base::readRDS(file.rds)'))))
                                ))
                              ),
                              tip=tipright("Displays the default print of the trained model."),
                              div(id=ns('box7_content'),class="hei300",
                                  uiOutput(ns('model_print')),
                                  uiOutput(ns("cv_details_btn"))
                              )),
                    box_caret(ns('8'),click=F,
                              title="Model content",
                              tip=tipright("Displays specific objects within the trained model"),
                              div(
                                id=ns('box8_content'),


                                class="hei300",
                                selectInput(ns("inside_m"),"model$",c(names(model())),selected="results"),
                                uiOutput(ns('print_inside_m'))
                              )
                    )

             ),
             column(6,class="mp0",
                    box_caret(ns('10'),title="Training Plot",
                              button_title=actionLink(ns('down_plot_train'),'Download',icon('image')),
                              div(
                                id=ns('box10_content'),class="hei300",


                                uiOutput(ns('model_plot'))

                              )
                    ),
                    box_caret(ns('9'),click=F,
                              title="finalModel content",
                              tip=tipright("Displays specific objects within the finalModel"),
                              div(
                                id=ns('box9_content'),class="hei300",
                                selectInput(ns("inside_final"),">>",c("Print",names(model()$finalModel))),

                                uiOutput(ns('print_inside_final')))

                    )),





      )
    })





    output$cvsp_scheme_details<-renderUI({
      m<-model()
      cv_params<-attr(m,"cvsp")
      div(style="min-width: 800px",
          div(

            column(4,class="mp0",
                   box_caret(ns("cvsp_details01a"),
                             title="Parameters",
                             div(
                               style="background: #dbf4ffff; padding: 10px; font-size: 12px",
                               cvsp_info_lines(cv_params$k,cv_params$size,cv_params$hexagon,cv_params$selection,cv_params$repeats,cv_params$source),
                               div(pickerInput(ns("cvsp_detail_showrepeat"),"Show Repeats",names(attr(m,"cvsp")$spcv)))

                             )),
            ),

            column(8,class="mp0",
                   uiOutput(ns("cvsp_scheme_details_plot"))
            )
          )

      )
    })

    output$cvsp_scheme_details_plot<-renderUI({
      m<-model()
      cvsp_scheme<-attr(m,'cvsp')$spcv
      get_sfdata<-attr(m,'cvsp')$sf_dat
      by_class<-isTRUE(tryCatch(fold_records_by_class(cvsp_scheme[[1]]$records),error=function(e) TRUE))

      div(
        box_caret(ns("cvsp_details01"),
                  title="Folds",
                  button_title=actionLink(ns('down_cvsp_scheme'),'Download plot',icon('download')),
                  div(
                    renderPlot({
                      vals$cvsp_plot02<-cv_plot2(cvsp_scheme,x=get_sfdata, repeats=input$cvsp_detail_showrepeat)
                      vals$cvsp_plot02
                    })
                  )
        ),
        box_caret(ns("cvsp_details01tab"),
                  title=if(by_class) "Class Distribution" else "Records per fold",
                  button_title=actionLink(ns('down_cvsp_scheme_tab'),'Download plot',icon('download')),
                  div(
                    renderPlot({
                      vals$cvsp_plot02_tab<-plot_fold_records(cvsp_scheme[[input$cvsp_detail_showrepeat]]$records)
                      vals$cvsp_plot02_tab
                    })
                  )
        )
      )
    })
    observeEvent(input$down_cvsp_scheme,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic<-vals$cvsp_plot02
      callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Spatial CV Plot",datalist_name=NULL,name_c="Spatial-CV-plot",file=NULL)
    })
    observeEvent(input$down_cvsp_scheme_tab,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic<-vals$cvsp_plot02_tab
      callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Spatial CV Plot",datalist_name=NULL,name_c="Spatial-CV-plot-table",file=NULL)
    })
    observeEvent(input$cv_details,{
      showModal(
        modalDialog(
          size ="xl",
          easyClose = T,
          title="Spatial CV scheme",
          uiOutput(
            ns('cvsp_scheme_details')
          )
        )
      )
    })
    output$model_plot<-renderUI({
      req(model())
      m<-model()
      res<-m$results
      # y label with the resampling actually used (caret labels spatial, temporal and
      # spatiotemporal block CV as "Cross-Validation", since it receives them as method "cv")
      ylab_train<-tryCatch(paste(m$metric[1],resampling_label(m,numbers=FALSE)),error=function(e) NULL)
      # models without tuning parameters (e.g. glm), or tuned on a single value, have no
      # tuning curve: caret's plot stops with an error, which is not a problem of the model
      no_tuning<-identical(as.character(m$modelInfo$parameters$parameter),"parameter")
      p<-if(no_tuning) NULL else tryCatch(
        if(length(ylab_train)==1&&nzchar(ylab_train)) plot(model(),ylab=ylab_train) else plot(model()),
        error=function(e) NULL)
      plot_train(p)
      if(is.null(p)){
        return(div(style="padding: 10px; font-size: 12px; color: #555555",
                   icon("circle-info")," ",
                   em(if(no_tuning) "This model has no tuning parameters, so there is no tuning curve to plot. The resampling performance is in Model Print and in 2.2. Performance." else
                     "There is no tuning curve to plot: a single combination of tuning parameters was evaluated. The resampling performance is in Model Print and in 2.2. Performance.")))
      }
      div(
        renderPlot({
          p
        },height=280)
      )
    })

    output$importance_table<-renderUI({
      req(importance_plot())
      validate(need(inherits(model(),"train"),"No trained  models found"))
      table<-get_imp()
      div(class="half-drop-inline",
          inline(fixed_dt(
            table,pageLength = 20,dom="ltp",
            round=NULL,scrollY = "200px",
            extensions = c("FixedHeader"))))
    })

    observe({

      shinyjs::toggle('create_from_feature',
                      condition=!is.null(cur_vars_feature())
      )
    })
    observeEvent(input$create_from_feature,ignoreInit = T,{
      m<-model()
      data_x<-attr(m,"Datalist")
      data_o<-data<-vals$saved_data[[data_x]]
      data<-data[cur_vars_feature()]
      data<-data_migrate(data_o,data)

      bag<-attr(m,'model_name')
      if(is.null(bag)){
        bag<-attr(m,"model_tag")
      }
      bag<-paste0(bag,"_top_feature")
      newnames<-make.unique(c(names(vals$saved_data),bag))
      bag<-newnames[length(newnames)]
      attr(data,'bag')<-bag
      vals$newdatalist<-data
      module_save_changes$ui(session$ns("feature_create"),vals)
    })

    module_save_changes$server("feature_create",vals)



    observe({
      imp<-get_imp()
      max<-input$nvars
      req(max)
      if(max>nrow(imp)){
        max=nrow(imp)
      }
      plot_hei<-50+(max*20)
      updateNumericInput(session,"height",value=plot_hei)
    })


    observe({
      if(!isTRUE(input$stack)){
        try(
          updateTextInput(session,"xlab",value=colnames(get_imp())), silent=T)
      }else{
        try(
          updateTextInput(session,"xlab",value='Influence Score'), silent=T
        )
      }
    })

    args_feature<-reactive({
      args<-list(m=model(),
                 useModel=input$useModel,
                 nvars=input$nvars,
                 stack=input$stack,
                 feat_palette=input$feat_palette,
                 feat_barhei=input$feat_barhei,
                 title=input$title,
                 title_size=input$title_size,
                 xlab=input$xlab,
                 ylab=input$ylab,
                 feat_size=input$feat_size,
                 influence=input$influence,
                 xvar=input$xvar,
                 newcolhabs=vals$newcolhabs
      )
      args
    })

    observeEvent(args_feature(),{
      shinyjs::addClass("run_feature_btn","save_changes")
      importance_plot(NULL)
      cur_vars_feature(NULL)
    })




    get_importance_0<-function(m,useModel){

      model_tag<-attr(m,'model_tag')
      if(model_tag=="rf"){
        if(isTRUE(as.logical(useModel))){
          mimp<-randomForest::importance(m$finalModel)
          imp<-data.frame(mimp)
          colnames(imp)<-colnames(mimp)
          imp<-imp[rev(colnames(imp))]
          return(imp)
        }

      }

      imp<-caret::varImp(m,useModel=as.logical(useModel))
      req(m$modelType)
      if(m$modelType=="Classification"){
        mean_imp<-apply(imp$importance, 1, mean)
        imp<-data.frame(mean_importance=mean_imp,imp$importance)
      } else{
        imp<-data.frame(imp$importance)
      }
      imp
    }


    gg_feature<-function(m,useModel=T,nvars=5,stack=F,feat_palette="turbo",newcolhabs=list(turbo=viridis::turbo),feat_barhei=.95,title="",title_size=12,xlab="",ylab="",feat_size=12,influence=F,xvar=m$levels){
      validate(need(inherits(m,"train"),"No trained  models found"))
      imp<-get_importance_0(m,useModel)
      max<-nvars
      req(max)
      req(imp)
      if(max>nrow(imp)){
        max=nrow(imp)
      }
      if(isTRUE(stack)){


        m<-rf<- model()
        rfimp0<-rfimp<-rf_impotance2(rf,positive=!influence,scale=T,npic=nvars,only_sign=F, classes=xvar)
        top_vars<-unique(rfimp0$var)
        rfimp0<-na.omit(rfimp0)
        impdf<-rfimp<-rfimp0
        impdf<-do.call(rbind,lapply(split(impdf,impdf$group),function(x){
          x$var2<-paste0(x$group,"_",x$var)
          x
        }))

        impdf$class2<-factor(reorder(impdf$group,impdf$value),levels=rf$levels)
        impdf$var2<-reorder(impdf$var2,impdf$value)
        vars0<-as.character(impdf$var)
        vars2<-as.character(impdf$var2)
        names(vars0)<-vars2
        fill=feat_palette
        p<-ggplot(impdf,aes(x=value,y=var2))+geom_bar(stat="identity",show.legend = F,fill=fill)

        p<-p+facet_wrap(vars(class2),scales="free",ncol=length(m$levels)) +ylab("Variables")+xlab("Influence score")
        p<-p+ scale_y_discrete(labels=impdf$var,breaks=impdf$var2)

      } else{
        fill=feat_palette
        # column chosen in '+ X' (e.g. one class or MeanDecreaseAccuracy); the first one otherwise
        imp_col<-if(length(xvar)==1&&isTRUE(xvar%in%colnames(imp))) xvar else colnames(imp)[1]
        imp<-imp[order(imp[,imp_col], decreasing=T),imp_col,drop=F][1:max,1, drop=F]
        colnames(imp)<-"value"
        imp<-data.frame(var=rownames(imp),imp)
        top_vars<-unique(imp$var)

        p<-ggplot(imp,aes(x=value,y=reorder(var,value)))+geom_bar(stat="identity",fill=fill,width=feat_barhei)+ggtitle(title)


      }


      cex.label_panel<-title_size
      p<-p+xlab(xlab)+ylab(ylab)+theme(
        panel.grid.major = element_blank(),
        panel.background=element_rect(fill=NA, color="white"),
        panel.border = element_rect(fill=NA,color="black", linewidth=0.5, linetype="solid"),
        strip.text.x = element_text(size = title_size),
        axis.line=element_line(),
        axis.text=element_text(size=feat_size),
        axis.title=element_text(size=feat_size),
        plot.title=element_text(size=title_size),
        plot.subtitle=element_text(size=feat_size),
        legend.text=element_text(size=feat_size),
        legend.title=element_text(size=feat_size)

      )


      attr(p,'top_vars')<-top_vars
      p




    }



    get_gg_feature<-eventReactive(input$run_feature,{

      args<-args_feature()
      p<-do.call(gg_feature,args)
      importance_plot(p)
      cur_vars_feature(attr(p,'top_vars'))
      shinyjs::removeClass("run_feature_btn","save_changes")
      p
    })

    get_imp0<-reactive({

      req(model())

      imp<-try(caret::varImp(model(),useModel=as.logical(input$useModel)),silent=TRUE)
      # e.g. models of feature selection (rfGA: gafs) without a variable importance
      validate(need(!inherits(imp,"try-error"),paste("Variable importance is not available for this model:",
                                                      if(inherits(imp,"try-error")) conditionMessage(attr(imp,"condition")) else "")))
      m<-model()
      req(m$method)

      if(m$method=="rf" && inherits(m$finalModel,"randomForest")){
        if(isTRUE(as.logical(input$useModel))){
          mimp<-randomForest::importance(model()$finalModel)
          imp<-data.frame(mimp)
          colnames(imp)<-colnames(mimp)
          imp<-imp[rev(colnames(imp))]
          return(imp)
        }

      }
      req(model()$modelType)

      if(model()$modelType=="Classification"){
        mean_imp<-apply(imp$importance, 1, mean)
        imp<-data.frame(mean_importance=mean_imp,imp$importance)
      } else{

        imp<-data.frame(imp$importance)
      }



      imp
    })
    output$importance_plot<-renderUI({

      p<-get_gg_feature()


      width=input$width
      height=input$height
      if(is.na(width)){
        width="auto"
      }
      if(is.na(height)){
        height="auto"
      }

      renderPlot(p,height =height,width=width)

    })
    output$down_caret_results <-{

      downloadHandler(
        filename = function() {
          paste0(attr(model(),"model_tag"),"_", Sys.Date(),".rds")
        }, content = function(file) {
          saveRDS(model(),file)
        })

    }




    observeEvent(input$caret_create_errors_train,ignoreInit = T,{
      m<-model()
      data<-vals$caret_down_errors_train
      data_x<-attr(m,"Datalist")
      req(data_x)
      data<-data_migrate(vals$saved_data[[data_x]],data)

      bag<-attr(m,'model_name')
      if(is.null(bag)){
        bag<-attr(m,"model_tag")
      }
      bag<-paste0(bag,"_obs_errors")
      newnames<-make.unique(c(names(vals$saved_data),bag))
      bag<-newnames[length(newnames)]
      attr(data,"bag")<-bag
      vals$newdatalist<-data

      module_save_changes$ui(ns("caret_errors_train"),vals)


    })

    module_save_changes$server("caret_errors_train",vals,
                               "update_tab_caret",'tab2',
                               'update_tab_results',"t2")
    observeEvent(ignoreInit = T,input$caret_down_errors_train,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste(attr(model(),"model_tag"),"_","obs_perform")
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Download Observation Performance",data=vals$caret_down_errors_train, name=name)
    })




  })
}
model_predic<-list()
model_predic$ui<-function(id){
  ns<-NS(id)





  column(12,class="mp0",
         column(4,class="mp0",
                box_caret(ns("box_predsetup"),
                          color="#c3cc74ff",
                          show_tittle=F,
                          title="Setup",
                          div(
                            div(style="display: flex; align-items: flex-start",
                                div(class="radio_search radio_yellow",
                                    #tags$labe(),
                                    radioGroupButtons(
                                      ns("svmpred_which"), NULL,
                                      choices = c("Partition"='Partition',
                                                  "Training"='Training',
                                                  "New Data"="Datalist")
                                    )

                                ),
                                uiOutput(ns("pred_dims"))
                            ),

                            div(class="inline_pickers",style=" margin-left: 10px",
                                pickerInput_fromtop_live(ns('predSL_new'),"->",choices=NULL,selected=NULL),



                            ),
                            div(style="position: absolute; top: 0px; right: 0px",
                                id=ns("run_pred_btn"),
                                actionButton(ns("run_pred"),"RUN>>")
                            )
                          )

                ),
                div(id=ns("pred_options"),
                    box_caret(ns("27"),
                              title="Options",
                              color="#c3cc74ff",
                              div(
                                uiOutput(ns('sl_observed')),
                                uiOutput(ns('out_predSL_newY'),

                                ),
                                div(
                                  id=ns("cm_options"),
                                  uiOutput(ns('sl_pred_pal')),
                                  radioButtons(ns("cmpred_norm"),span("CM norm",tiphelp("Confusion Matrix Normalization")),c("Percental"="overall","None"="none"), inline=T),
                                  numericInput(ns("cm_cell_width"),span("Cell width",tiphelp("cell width")), value=1),

                                  numericInput(ns("cmpred_round"),"+ Round",3,step=1),
                                  div(id=ns('down_cm_btn'),
                                      div(actionLink(ns("dowcenter_cmsl_pred"),span("+ Download Table",icon("fas fa-table")))),
                                      div(
                                      )
                                  ),


                                ),
                                div(id=ns("metric_options"),
                                    numericInput(ns("round_metric"),"+ Round",3,step=1),),
                                div(id=ns("temporal_options"),
                                    uiOutput(ns("temporal_time_col_ui")),
                                    div(id=ns("ts_options"),
                                        radioButtons(ns("ts_mode"),"Series:",c("Mean of all locations"="mean","Selected locations"="locations"),inline=TRUE),
                                        uiOutput(ns("ts_locs_ui")),
                                        div(style="display: flex; gap: 8px; flex-wrap: wrap",
                                            colourpicker::colourInput(ns("ts_col_obs"),"Observed:",value="#1B1B1B",showColour="background",width="110px"),
                                            colourpicker::colourInput(ns("ts_col_pred"),"Predicted:",value="#D95F02",showColour="background",width="110px")
                                        ),
                                        div(style="display: flex; gap: 8px; flex-wrap: wrap",
                                            numericInput(ns("ts_linewidth"),"Line:",value=0.7,min=0,step=0.1,width="90px"),
                                            numericInput(ns("ts_point_size"),"Point:",value=1.8,min=0,step=0.2,width="90px")
                                        ),
                                        checkboxInput(ns("ts_show_points"),"Show points",value=TRUE),
                                        checkboxInput(ns("ts_show_ribbon"),tiphelp5("Show +/- SD","Band with the standard deviation across locations (Mean of all locations)."),value=TRUE),
                                        pickerInput_fromtop(ns("ts_theme"),"Theme:",choices=c("theme_bw","theme_light","theme_minimal","theme_classic","theme_grey"),selected="theme_bw"),
                                        div(style="display: flex; gap: 8px; flex-wrap: wrap",
                                            numericInput(ns("ts_base_size"),"Base size:",value=12,min=6,step=1,width="100px"),
                                            numericInput(ns("ts_facet_ncol"),"Columns:",value=2,min=1,step=1,width="100px"),
                                            numericInput(ns("ts_x_angle"),"X angle:",value=0,min=0,max=90,step=15,width="100px")
                                        ),
                                        textInput(ns("ts_title"),"Title:",value="Observed and predicted through time"),
                                        textInput(ns("ts_xlab"),"X label:",value="Time"),
                                        textInput(ns("ts_ylab"),"Y label:",value=""),
                                        pickerInput_fromtop(ns("ts_legend"),"Legend:",choices=c("bottom","right","top","left","none"),selected="bottom"),
                                        numericInput(ns("ts_height"),"Plot height:",value=420,min=200,step=20)
                                    ),
                                    div(id=ns("map_options"),
                                        uiOutput(ns("map_time_ui")),
                                        pickerInput_fromtop(ns("map_what"),"Show:",choices=c("Predicted"="pred","Observed"="obs","Error"="error"),selected="pred"),
                                        uiOutput(ns("map_error_ui")),
                                        uiOutput(ns("map_pal_ui")),
                                        checkboxInput(ns("map_reverse"),"Reverse palette",value=FALSE),
                                        div(style="display: flex; gap: 8px; flex-wrap: wrap",
                                            numericInput(ns("map_nbreaks"),"Classes:",value=5,min=2,step=1,width="95px"),
                                            numericInput(ns("map_max_radius"),"Point size:",value=3,min=0.5,step=0.5,width="95px")
                                        ),
                                        pickerInput_fromtop(ns("map_axis_style"),"Axes:",choices=c("B&W Blocks"="bw_blocks","Classic"="default"),selected="bw_blocks"),
                                        pickerInput_fromtop(ns("map_north"),"North:",choices=c("top-left"="tl","top-right"="tr","bottom-left"="bl","bottom-right"="br","none"="none"),selected="tl"),
                                        div(style="display: flex; gap: 8px; flex-wrap: wrap",
                                            pickerInput_fromtop(ns("map_scalebar"),"Scale bar:",choices=c("bottomright","bottomleft","topright","topleft","none"),selected="bottomright"),
                                            numericInput(ns("map_bins_km"),"Bin (km):",value=100,min=1,step=10,width="95px")
                                        ),
                                        checkboxInput(ns("map_base_shape"),"Base shape",value=TRUE),
                                        checkboxInput(ns("map_layer_shape"),"Layer shape",value=TRUE),
                                        textInput(ns("map_title"),"Title:",value=""),
                                        textInput(ns("map_leg_title"),"Legend title:",value=""),
                                        numericInput(ns("map_height"),"Plot height:",value=480,min=200,step=20)
                                    ),
                                    div(id=ns("hov_options"),
                                        pickerInput_fromtop(ns("hov_order"),tiphelp5("Order locations by","Rows are locations. Ordering by the y coordinate (latitude) shows how errors spread in space through time."),choices=c("y coordinate"="y","x coordinate"="x","Mean error"="error"),selected="y"),
                                        uiOutput(ns("hov_fill_ui")),
                                        div(style="display: flex; gap: 8px; flex-wrap: wrap",
                                            colourpicker::colourInput(ns("hov_low"),"Low:",value="#2166AC",showColour="background",width="95px"),
                                            colourpicker::colourInput(ns("hov_mid"),"Mid:",value="white",showColour="background",width="95px"),
                                            colourpicker::colourInput(ns("hov_high"),"High:",value="#B2182B",showColour="background",width="95px")
                                        ),
                                        checkboxInput(ns("hov_labels"),"Show location labels",value=FALSE),
                                        div(style="display: flex; gap: 8px; flex-wrap: wrap",
                                            numericInput(ns("hov_base_size"),"Base size:",value=12,min=6,step=1,width="100px"),
                                            numericInput(ns("hov_x_angle"),"X angle:",value=0,min=0,max=90,step=15,width="100px")
                                        ),
                                        textInput(ns("hov_title"),"Title:",value="Residuals by location and time"),
                                        numericInput(ns("hov_height"),"Plot height:",value=480,min=200,step=20)
                                    ),
                                    div(id=ns("err_options"),
                                        uiOutput(ns("err_metrics_ui")),
                                        checkboxInput(ns("err_points"),"Show points",value=TRUE),
                                        pickerInput_fromtop(ns("err_theme"),"Theme:",choices=c("theme_bw","theme_light","theme_minimal","theme_classic","theme_grey"),selected="theme_bw"),
                                        div(style="display: flex; gap: 8px; flex-wrap: wrap",
                                            numericInput(ns("err_base_size"),"Base size:",value=12,min=6,step=1,width="100px"),
                                            numericInput(ns("err_x_angle"),"X angle:",value=0,min=0,max=90,step=15,width="100px")
                                        ),
                                        textInput(ns("err_title"),"Title:",value="Error through time"),
                                        pickerInput_fromtop(ns("err_legend"),"Legend:",choices=c("bottom","right","top","left","none"),selected="bottom"),
                                        numericInput(ns("err_height"),"Plot height:",value=420,min=200,step=20)
                                    ),
                                    div(id=ns("ovp_options"),
                                        pickerInput_fromtop(ns("ovp_group"),tiphelp5("Color by","Seasons follow the selected hemisphere (south: Summer = Dec-Feb). Needs a Date temporal column."),choices=c("Season (south)"="season_south","Season (north)"="season_north","Month"="month","Year"="year","None"="none"),selected="season_south"),
                                        uiOutput(ns("ovp_pal_ui")),
                                        checkboxInput(ns("ovp_1to1"),"1:1 line",value=TRUE),
                                        checkboxInput(ns("ovp_fit"),"Linear fit by group",value=TRUE),
                                        checkboxInput(ns("ovp_facet"),"One panel per group",value=FALSE),
                                        div(style="display: flex; gap: 8px; flex-wrap: wrap",
                                            numericInput(ns("ovp_point_size"),"Point:",value=1.8,min=0,step=0.2,width="95px"),
                                            numericInput(ns("ovp_alpha"),"Alpha:",value=0.6,min=0,max=1,step=0.1,width="95px"),
                                            numericInput(ns("ovp_base_size"),"Base size:",value=12,min=6,step=1,width="95px")
                                        ),
                                        textInput(ns("ovp_title"),"Title:",value="Observed vs predicted"),
                                        numericInput(ns("ovp_height"),"Plot height:",value=480,min=200,step=20)
                                    ),
                                    div(id=ns("acf_options"),
                                        radioButtons(ns("acf_mode"),"Residuals:",c("Mean across locations"="mean","Each location (boxplot)"="locations"),selected="mean"),
                                        numericInput(ns("acf_max_lag"),"Max lag:",value=12,min=1,step=1),
                                        colourpicker::colourInput(ns("acf_color"),"Color:",value="#05668D",showColour="background"),
                                        numericInput(ns("acf_base_size"),"Base size:",value=12,min=6,step=1),
                                        textInput(ns("acf_title"),"Title:",value="Autocorrelation of the residuals"),
                                        numericInput(ns("acf_height"),"Plot height:",value=400,min=200,step=20)
                                    )
                                )
                              )

                    )
                )

         ),
         column(
           8,
           class='mp0',
           box_caret(
             ns("box_prediction_results"),
             title="Results",
             button_title=div(
               actionLink(ns("down_metrics"),"Download",icon('download')),
               actionLink(ns("down_svm_tab3_1"),"Download",icon('download')),
               actionLink(ns("downp_cmsl_pred"),"Download",icon('download')),
               actionLink(ns("down_temporal_plot"),span("Download plot",icon("fas fa-download"))),
               actionLink(ns("down_temporal_table"),span("Download table",icon("fas fa-table")))
             ),
             button_title2 =radioGroupButtons(
               ns("radio_pred"),
               choiceNames=c("3.1. Metrics",
                             "3.2 Predictions",
                             "3.3. Confusion Matrix"),
               choiceValues=c("tab_metric","tab_pred","tab_cm")
             ) ,
             div(
               tabsetPanel(
                 id=ns("predSL_tab"),
                 type="hidden",
                 tabPanel(
                   "3.1. Metrics",
                   value="tab_metric",
                   uiOutput(ns('predict_metrics'))
                 ),
                 tabPanel("3.2 Predictions",value='tab_pred',
                          uiOutput(ns('svmtab_pred'))
                 ),
                 tabPanel(
                   "3.3. Confusion Matrix",value="tab_cm",

                   uiOutput(ns("confusion_sl_pred")),
                   verbatimTextOutput(ns("confusion_svm2_pred"))

                 ),
                 tabPanel(
                   "Temporal",value="tab_temporal",
                   tabsetPanel(
                     id=ns("temporal_subtab"),
                     tabPanel("Time series",value="ts",
                              uiOutput(ns("temporal_ts_ui"))),
                     tabPanel("Map",value="map",
                              uiOutput(ns("temporal_map_ui"))),
                     tabPanel("Residuals (Hovmoller)",value="hov",
                              uiOutput(ns("temporal_hov_ui"))),
                     tabPanel("Error through time",value="err",
                              uiOutput(ns("temporal_err_ui"))),
                     tabPanel("Obs vs Pred",value="ovp",
                              uiOutput(ns("temporal_ovp_ui"))),
                     tabPanel("Residual ACF",value="acf",
                              uiOutput(ns("temporal_acf_ui")))
                   )
                 )

               ),


               div(
                 div(style="position: absolute; right: 5px;top: 30px",align="right",
                     div(
                       actionLink(ns('svm_create_predictions'),span("Create Datalist"),icon("fas fa-file-signature"))
                     ),
                     div(style="display: flex;gap:3px",
                         id=ns("pred_loop_btn"),
                         uiOutput(ns("tip_pred")),
                         actionLink(ns("pred_loop"),"Predict all",icon("fas fa-file-signature"))
                     )
                 )

               )
             )

           )
         )


  )
}
model_predic$server<-function(id,vals){
  moduleServer(id,function(input,output,session){

    ns<-session$ns
    model<-reactive(vals$cur_caret_model)

    observe({
      m<-model()
      model_tag<-attr(m,"model_tag")
      shinyjs::toggle('rf_oob',condition=model_tag%in%"rf")

    })

    observeEvent(model(),{
      m<-model()

      updateActionLink(session,"pred_loop",paste("Predict all",attr(m,"model_tag"),"models"))

    })
    output$tip_pred<-renderUI({
      m<-model()
      model_tag<-attr(m,"model_tag")
      tiphelp(paste0(
        "<p>Run predictions for all <code>",model_tag,"</code> models saved in the training Datalist and combine the results into a single Datalist.</p>"
      ))
    })

    observeEvent(input$radio_pred,{

      updateTabsetPanel(session,'predSL_tab',selected=input$radio_pred)
    })



    observe({


      shinyjs::toggle("predSL_new",condition=input$svmpred_which=="Datalist")
      shinyjs::toggle("down_metrics",condition=input$predSL_tab=="tab_metric")
      shinyjs::toggle("down_svm_tab3_1",condition=input$predSL_tab=="tab_pred")
      shinyjs::toggle("svm_create_predictions",condition=input$predSL_tab=="tab_pred")
      shinyjs::toggle("pred_loop_btn",condition=input$predSL_tab=="tab_pred")
      shinyjs::toggle("downp_cmsl_pred",condition=input$predSL_tab=="tab_cm")
      shinyjs::toggle("down_temporal_plot",condition=identical(input$predSL_tab,"tab_temporal"))
      shinyjs::toggle("down_temporal_table",condition=identical(input$predSL_tab,"tab_temporal"))

    })
    observeEvent(attr(model(),'test'),{
      choices=if(length(attr(model(),'test'))==1){c(
        "Training"='Training',
        "New Data"="Datalist"
      )
      } else{c("Partition"='Partition',
               "Training"='Training',
               "New Data"="Datalist")}
      updateRadioGroupButtons(session,"svmpred_which",choices=choices)

    })



    observe({
      shinyjs::toggle('cm_options',condition=input$predSL_tab=="tab_cm")
      shinyjs::toggle('metric_options',condition=input$predSL_tab=="tab_metric")
      shinyjs::toggle('pred_options',condition=input$predSL_tab!="tab_pred")
      shinyjs::toggle('temporal_options',condition=identical(input$predSL_tab,"tab_temporal"))
      shinyjs::toggle('ts_options',condition=identical(input$temporal_subtab,"ts"))
      shinyjs::toggle('map_options',condition=identical(input$temporal_subtab,"map"))
      shinyjs::toggle('hov_options',condition=identical(input$temporal_subtab,"hov"))
      shinyjs::toggle('err_options',condition=identical(input$temporal_subtab,"err"))
      shinyjs::toggle('ovp_options',condition=identical(input$temporal_subtab,"ovp"))
      shinyjs::toggle('acf_options',condition=identical(input$temporal_subtab,"acf"))




    })


    box_caret_server('25')
    box_caret_server('26')
    box_caret_server('27')
    box_caret_server('28')

    # number of observations used to train the model and to be predicted (same style as
    # the Training dimensions shown in the model setup)
    output$pred_dims<-renderUI({
      m<-model()
      req(inherits(m,"train"))
      n_pred<-tryCatch(nrow(get_new_data()),error=function(e) NA)
      div(style="display: flex; font-size: 11px; margin-top: 2px",
          div(style="margin-left: 10px",
              div(strong("Training:")),
              div(emgreen(paste0(nrow(m$trainingData)," obs")))),
          div(style="margin-left: 10px",
              div(strong("Predict:")),
              div(emgreen(if(length(n_pred)&&!is.na(n_pred)) paste0(n_pred," obs") else "-")))
      )
    })

    # Result tabs follow the active model: Confusion Matrix only for classification and
    # Temporal only when the training Datalist has a Temporal-Attribute. Numbers are
    # recomputed so they stay sequential (3.1, 3.2, ...).
    model_has_time<-reactive({
      m<-model()
      req(inherits(m,"train"))
      d<-vals$saved_data[[attr(m,"Datalist")]]
      time_attr<-attr(d,"time")
      !is.null(time_attr)&&ncol(as.data.frame(time_attr))>0
    })
    pred_tabs<-reactive({
      m<-model()
      req(inherits(m,"train"))
      tabs<-c("Metrics"="tab_metric","Predictions"="tab_pred")
      if(identical(m$modelType,"Classification")) tabs<-c(tabs,"Confusion Matrix"="tab_cm")
      if(isTRUE(model_has_time())) tabs<-c(tabs,"Temporal"="tab_temporal")
      tabs
    })
    observeEvent(pred_tabs(),{
      tabs<-pred_tabs()
      selected<-if(isTRUE(input$radio_pred%in%tabs)) input$radio_pred else unname(tabs[1])
      updateRadioGroupButtons(
        session,"radio_pred",
        choiceNames=paste0("3.",seq_along(tabs),". ",names(tabs)),
        choiceValues=unname(tabs),
        selected=selected
      )
      updateTabsetPanel(session,"predSL_tab",selected=selected)
    })

    # ---- Temporal tab ---------------------------------------------------------------
    temporal_source<-reactive({
      m<-model()
      name<-if(identical(input$svmpred_which,"Datalist")) input$predSL_new else attr(m,"Datalist")
      req(name%in%names(vals$saved_data))
      vals$saved_data[[name]]
    })
    # observed values named by ID (NULL when not available)
    temporal_obs<-reactive({
      m<-model()
      sup<-attr(m,"supervisor")
      which<-input$svmpred_which
      if(identical(which,"Partition")){
        st<-attr(m,"sup_test")
        if(!is.data.frame(st)) return(NULL)
        return(setNames(st[,1],rownames(st)))
      }
      if(identical(which,"Training")){
        td<-m$trainingData
        return(setNames(td$.outcome,rownames(td)))
      }
      if(identical(which,"Datalist")){
        ny<-input$predSL_newY
        if(is.null(ny)||!ny%in%names(vals$saved_data)) return(NULL)
        d<-vals$saved_data[[ny]]
        if(identical(m$modelType,"Classification")) d<-attr(d,"factors")
        if(is.null(d)||!sup%in%colnames(d)) return(NULL)
        return(setNames(d[,sup],rownames(d)))
      }
      NULL
    })
    output$temporal_time_col_ui<-renderUI({
      time_attr<-attr(temporal_source(),"time")
      validate(need(!is.null(time_attr),"No Temporal-Attribute in the Datalist of the predictions."))
      choices<-colnames(time_attr)
      pickerInput_fromtop(ns("temporal_time_col"),"Time column:",choices=choices,selected=get_selected_from_choices(isolate(input$temporal_time_col),choices))
    })
    temporal_df<-reactive({
      req(identical(input$predSL_tab,"tab_temporal"))
      pred<-predictionSL()
      validate(need(!is.null(pred),"Click RUN>> to compute the predictions."))
      req(input$temporal_time_col)
      sl_temporal_pred_data(pred,temporal_obs(),temporal_source(),input$temporal_time_col)
    })

    # time series
    output$ts_locs_ui<-renderUI({
      req(identical(input$ts_mode,"locations"))
      locs<-unique(temporal_df()$loc)
      selected<-intersect(isolate(input$ts_locs),locs)
      if(!length(selected)) selected<-head(locs,4)
      pickerInput_fromtop(ns("ts_locs"),tiphelp5("Locations","Locations are identified by their coordinates (x_y)."),choices=locs,selected=selected,multiple=TRUE,options=shinyWidgets::pickerOptions(liveSearch=TRUE,actionsBox=TRUE,selectedTextFormat="count > 2"))
    })
    temporal_ts_plot<-reactive({
      df<-temporal_df()
      gg_temporal_series(
        df,
        mode=input$ts_mode%||%"mean",
        locs=input$ts_locs,
        col_obs=input$ts_col_obs%||%"#1B1B1B",
        col_pred=input$ts_col_pred%||%"#D95F02",
        linewidth=input$ts_linewidth%||%0.7,
        point_size=input$ts_point_size%||%1.8,
        show_points=isTRUE(input$ts_show_points),
        show_ribbon=isTRUE(input$ts_show_ribbon),
        theme=input$ts_theme%||%"theme_bw",
        base_size=input$ts_base_size%||%12,
        title=input$ts_title,
        xlab=input$ts_xlab,
        ylab=input$ts_ylab,
        legend.position=input$ts_legend%||%"bottom",
        facet_ncol=max(1,input$ts_facet_ncol%||%2),
        x_angle=input$ts_x_angle%||%0
      )
    })
    output$temporal_ts_ui<-renderUI({
      plotOutput(ns("temporal_ts_plot"),height=paste0(input$ts_height%||%420,"px"))
    })
    output$temporal_ts_plot<-renderPlot({
      temporal_ts_plot()
    })

    # map
    output$map_time_ui<-renderUI({
      times<-sort(unique(temporal_df()$time))
      choices<-c("All times (aggregate)"="__all__",setNames(as.character(times),as.character(times)))
      pickerInput_fromtop(ns("map_time"),"Time:",choices=choices,selected=get_selected_from_choices(isolate(input$map_time),choices),options=shinyWidgets::pickerOptions(liveSearch=TRUE))
    })
    output$map_error_ui<-renderUI({
      req(identical(input$map_what,"error"))
      if(isTRUE(attr(temporal_df(),"is_class"))){
        return(div(em("Error = accuracy (share of correct predictions) at each location.",style="font-size: 11px")))
      }
      pickerInput_fromtop(ns("map_error"),"Error metric:",choices=c("RMSE"="rmse","MAE"="mae","Bias (mean predicted - observed)"="bias"),selected="rmse")
    })
    output$map_pal_ui<-renderUI({
      choices<-vals$colors_img$val
      pickerInput_fromtop(ns("map_pal"),"Palette:",choices=choices,choicesOpt=list(content=vals$colors_img$img),selected=get_selected_from_choices(isolate(input$map_pal)%||%"turbo",choices))
    })
    temporal_map_data<-reactive({
      req(input$map_time,input$map_what)
      sl_temporal_map_data(
        temporal_df(),temporal_source(),
        time_value=input$map_time,
        what=input$map_what,
        error_metric=input$map_error%||%"rmse"
      )
    })
    temporal_map_plot<-reactive({
      md<-temporal_map_data()
      req(input$map_pal%in%names(vals$newcolhabs))
      what_label<-switch(input$map_what,
                         pred="Predicted",obs="Observed",
                         error=if(isTRUE(attr(temporal_df(),"is_class"))) "Accuracy" else toupper(input$map_error%||%"rmse"))
      when<-if(identical(input$map_time,"__all__")) "all times" else input$map_time
      gg_temporal_map(
        md,newcolhabs=vals$newcolhabs,pal=input$map_pal,reverse_palette=isTRUE(input$map_reverse),
        nbreaks=input$map_nbreaks%||%5,max_radius=input$map_max_radius%||%3,
        main=if(nzchar(input$map_title%||%"")) input$map_title else paste0(what_label," - ",attr(model(),"supervisor")," (",when,")"),
        leg_title=if(nzchar(input$map_leg_title%||%"")) input$map_leg_title else what_label,
        axis_style=input$map_axis_style%||%"bw_blocks",
        base_shape=isTRUE(input$map_base_shape),layer_shape=isTRUE(input$map_layer_shape),
        bar_position=input$map_scalebar%||%"bottomright",bins_km=input$map_bins_km%||%100,
        n_location=input$map_north%||%"tl"
      )
    })
    output$temporal_map_ui<-renderUI({
      plotOutput(ns("temporal_map_plot"),height=paste0(input$map_height%||%480,"px"))
    })
    output$temporal_map_plot<-renderPlot({
      suppressMessages(print(temporal_map_plot()))
    })

    # diagnostics
    temporal_is_class<-reactive(isTRUE(attr(temporal_df(),"is_class")))
    output$hov_fill_ui<-renderUI({
      req(!temporal_is_class())
      pickerInput_fromtop(ns("hov_fill"),"Fill:",choices=c("Predicted - Observed"="diff","|Predicted - Observed|"="abs"),selected="diff")
    })
    temporal_hov_plot<-reactive({
      gg_temporal_hovmoller(
        temporal_df(),
        order_by=input$hov_order%||%"y",
        fill_type=input$hov_fill%||%"diff",
        low=input$hov_low%||%"#2166AC",mid=input$hov_mid%||%"white",high=input$hov_high%||%"#B2182B",
        base_size=input$hov_base_size%||%12,
        title=input$hov_title,
        show_loc_labels=isTRUE(input$hov_labels),
        x_angle=input$hov_x_angle%||%0
      )
    })
    output$err_metrics_ui<-renderUI({
      if(temporal_is_class()){
        return(checkboxGroupInput(ns("err_metrics"),"Metrics:",choices=c("Accuracy"="accuracy","Recall by class"="per_class"),selected=c("accuracy","per_class")))
      }
      checkboxGroupInput(ns("err_metrics"),"Metrics:",choices=c("RMSE"="rmse","MAE"="mae","Bias (pred - obs)"="bias"),selected=c("rmse","bias"))
    })
    temporal_err_plot<-reactive({
      gg_temporal_error(
        temporal_df(),
        metrics=input$err_metrics,
        show_points=isTRUE(input$err_points),
        theme=input$err_theme%||%"theme_bw",
        base_size=input$err_base_size%||%12,
        title=input$err_title,
        legend.position=input$err_legend%||%"bottom",
        x_angle=input$err_x_angle%||%0
      )
    })
    output$ovp_pal_ui<-renderUI({
      choices<-vals$colors_img$val
      pickerInput_fromtop(ns("ovp_pal"),"Palette:",choices=choices,choicesOpt=list(content=vals$colors_img$img),selected=get_selected_from_choices(isolate(input$ovp_pal)%||%"turbo",choices))
    })
    temporal_ovp_plot<-reactive({
      gg_temporal_obs_pred(
        temporal_df(),
        group_by=input$ovp_group%||%"season_south",
        colors=vals$newcolhabs[[input$ovp_pal%||%"turbo"]],
        show_1to1=isTRUE(input$ovp_1to1),
        show_fit=isTRUE(input$ovp_fit),
        point_size=input$ovp_point_size%||%1.8,
        alpha=input$ovp_alpha%||%0.6,
        base_size=input$ovp_base_size%||%12,
        title=input$ovp_title,
        facet=isTRUE(input$ovp_facet)
      )
    })
    temporal_acf_plot<-reactive({
      gg_temporal_resid_acf(
        temporal_df(),
        mode=input$acf_mode%||%"mean",
        max_lag=input$acf_max_lag%||%12,
        color=input$acf_color%||%"#05668D",
        base_size=input$acf_base_size%||%12,
        title=input$acf_title
      )
    })
    lapply(c("hov","err","ovp","acf"),function(k){
      output[[paste0("temporal_",k,"_ui")]]<-renderUI({
        plotOutput(ns(paste0("temporal_",k,"_plot")),height=paste0(input[[paste0(k,"_height")]]%||%440,"px"))
      })
      output[[paste0("temporal_",k,"_plot")]]<-renderPlot({
        p<-switch(k,hov=temporal_hov_plot(),err=temporal_err_plot(),ovp=temporal_ovp_plot(),acf=temporal_acf_plot())
        suppressMessages(print(p))
      })
    })

    # plot and table of the active temporal sub-tab
    temporal_current<-function(){
      switch(input$temporal_subtab%||%"ts",
             map=list(plot=temporal_map_plot(),table=cbind(attr(temporal_map_data(),"coords"),value=temporal_map_data()[,1]),
                      message="Temporal prediction map",name=paste0("pred_map_",input$map_what)),
             hov=list(plot=temporal_hov_plot(),table=attr(temporal_hov_plot(),"table"),message="Residuals by location and time",name="pred_residuals_hovmoller"),
             err=list(plot=temporal_err_plot(),table=attr(temporal_err_plot(),"table"),message="Error through time",name="pred_error_through_time"),
             ovp=list(plot=temporal_ovp_plot(),table=attr(temporal_ovp_plot(),"table"),message="Observed vs predicted",name="pred_obs_vs_pred"),
             acf=list(plot=temporal_acf_plot(),table=attr(temporal_acf_plot(),"table"),message="Autocorrelation of the residuals",name="pred_residual_acf"),
             list(plot=temporal_ts_plot(),table=temporal_df(),message="Observed and predicted through time",name="pred_time_series"))
    }
    observeEvent(input$down_temporal_plot,ignoreInit=TRUE,{
      # the plot is built here: an empty option box must not close the session
      cur<-imesc_plot_or_null(temporal_current())
      req(cur)
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      callModule(module_server_figs,"downfigs",vals=vals,generic=cur$plot,message=cur$message,name_c=cur$name,datalist_name=attr(model(),"Datalist"))
    })
    observeEvent(input$down_temporal_table,ignoreInit=TRUE,{
      cur<-imesc_run_or_null(temporal_current(),"The table")
      req(cur)
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      callModule(module_server_downcenter,"downcenter",vals=vals,message=paste("Download",tolower(cur$message)),data=cur$table,name=cur$name)
    })

    observeEvent(ignoreInit = T,input$down_metrics,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste(attr(model(),"model_tag"),"_","pred_metrics")
      data<-vals$sup_metrics
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Download Prediction metrics",data=data, name=name)
    })


    observeEvent(ignoreInit = T,input$dowcenter_cmsl_pred,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-paste(attr(model(),"model_tag"),"_","obs_perform")
      data<-vals$svm_cm_test
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Download Observation Performance",data=data, name=name)
    })
    observeEvent(ignoreInit = T,input$downp_cmsl_pred,{
      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=vals$svm_cm_pred
      name_c<-"cm_pred"
      datalist_name<-attr(model(),"model_name")
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Confusion Matrix - Predictions",datalist_name=datalist_name,name_c=name_c)

    })

    observe({
      shinyjs::toggle('down_cm_btn',condition=model()$modelType=="Classification")
    })
    get_cm_pred<-reactive({
      req(model()$modelType=="Classification")
      obs<-SL_predobs()$obs
      pred<-SL_predobs()$pred
      req(length(obs)==length(pred))

      # rows = Observed, columns = Predicted (caret_cm_obs passes it to caret in caret's orientation)
      conf<-table(Observed=obs,Predicted=pred)
      if(input$cmpred_norm=="overall"){
        conf<-conf/sum(conf)*100
      }

      req(nrow(conf)>0)
      conf
    })

    observeEvent(get_cm_pred(),{
      try({

        cm<-get_cm_pred()
        cm=round(getConfusion(cm,norm=input$cmpred_norm),input$cmpred_round)
        value=max(sapply(cm, nchar))+2
        updateNumericInput(session,'cm_cell_width',value=value)

      }, silent=T)
    })


    output$confusion_sl_pred<-renderUI({
      req(model())
      req(model()$modelType=="Classification")

      req(input$svmpalette_pred)
      conf<-get_cm_pred()
      div(

        renderPlot({
          res<-plotCM(conf, input$svmpalette_pred,  newcolhabs=vals$newcolhabs,round_cm=input$cmpred_round,title=input$svm_cmpred_title,norm=input$cmpred_norm, cell_width = input$cm_cell_width)
          vals$svm_cm_pred<-res
          res
        })
      )

    })

    output$confusion_svm2_pred<-renderPrint({
      req(model()$modelType=="Classification")
      res<-caret_cm_obs(get_cm_pred(), norm=input$cmpred_norm)
      vals$svm_cm_test<-  as.data.frame.matrix(res$table)
      res
    })

    SL_predobs<-reactive({
      req(predictionSL())
      req(length(input$svmpred_which)>0)

      m<-model()
      req(m)
      pred<-predictionSL()[,1]
      # x_t<-attr(m,"test")
      if(input$svmpred_which=="Partition"){
        obs<-attr(m,"sup_test")
      } else if(input$svmpred_which=="Datalist"){
        req(length(input$predSL_newY)>0)
        # observed values matched to the predicted observations by ID (the observed Datalist may have
        # its rows in another order)
        pred_ids<-rownames(predictionSL())
        if(m$modelType=="Classification"){
          sup<-attr(m,"supervisor")
          factors<-attr(vals$saved_data[[input$predSL_newY]],"factors")
          req(sup%in%colnames(factors))
          if(!is.null(pred_ids)&&all(pred_ids%in%rownames(factors))) factors<-factors[pred_ids,,drop=FALSE]
          obs<-factors[,sup]
        } else{
          ydata<-vals$saved_data[[input$predSL_newY]]
          if(!is.null(pred_ids)&&all(pred_ids%in%rownames(ydata))) ydata<-ydata[pred_ids,,drop=FALSE]
          obs<-ydata[,attr(m,"supervisor")]
        }
      } else if(input$svmpred_which=="Training"){
        obs<-getdata_model(m,"test")
      }

      obs<-unlist(obs)
      if(m$modelType=="Classification"){
        return(sl_align_classes(obs,pred))
      }
      return(
        list(
          obs=obs,
          pred=pred
        )
      )
    })
    errors_predictionSL<-reactive({
      obs<-SL_predobs()$obs
      pred<-SL_predobs()$pred

      req(length(obs)==length(pred))
      # obs and pred of different types happen transiently while the model/prediction pair is updated
      req((is.factor(obs)&&is.factor(pred))||(is.numeric(obs)&&is.numeric(pred)))

      m<-model()
      NULL

      table<-stats_ml(obs,pred,m)


      table
    })

    output$predict_metrics<-renderUI({
      if(input$svmpred_which=="Datalist"){
        req(input$predSL_newY!="None")
        validate(need(length(getobssvm())>0,paste(
          "Observed Data was not found for the Datalist",input$predSL_new
        )))



      }
      validate(need(inherits(model(),"train"),"No trained  models found"))

      vals$sup_metrics<-table<-errors_predictionSL()
      div(
        div(class="half-drop-inline",
            inline(renderTable(table,digits=input$round_metric, rownames = T))),
        if(!is.null(attr(table,"note"))) div(em(attr(table,"note")),style="color: #666; font-size: 12px")
      )

    })
    output$sl_pred_pal<-renderUI({
      req(model())
      req(model()$modelType=="Classification")
      lab2<-span("+",tiphelp_icon(icon("fas fa-question-circle"),"Confusion Matrix Palette"),"Palette", "right")

      div(
        textInput(ns("svm_cmpred_title"),"+ CM Title",gettile_cmpred()),
        pickerInput_fromtop_live(inputId = ns("svmpalette_pred"),
                                 label = lab2,
                                 choices =     vals$colors_img$val,
                                 choicesOpt = list(content =     vals$colors_img$img),
                                 options=shinyWidgets::pickerOptions(windowPadding="top"))


      )
    })

    gettile_cmpred<-reactive({
      req(input$svmpred_which)
      switch(input$svmpred_which,
             "Partition"="Test",
             "Datalist"=input$predSL_new,
             "Training"="Training")
    })




    getobssvm<-reactive({
      req(input$predSL_new)
      req(model())
      sup_test<-attr(model(),"supervisor")

      datalist<-vals$saved_data
      if(model()$modelType=="Classification"){
        datalist=lapply(datalist,function(x) attr(x,"factors"))}

      m<-model()
      res0<-
        sapply(datalist, function (x){
          any(colnames(x)==sup_test)&
            all(
              rownames(x)%in%rownames(vals$saved_data[[input$predSL_new]])

            )

        })
      names(which(res0))


    })


    output$sl_observed<-renderUI({

      sup_test<-attr(model(),"supervisor")
      from<-paste0(" ",input$svmpred_which)
      if(input$svmpred_which=="Datalist"){
        req(length(getobssvm())>0)
        from=span(emgreen("Datalist: "),tipright(
          paste0("<p>Data containing <code>",sup_test,"</code> column to be compared with predicted values</p>")
        ))
      }


      lab<-span(tags$label("Observed:"),emgreen(sup_test),tags$label(span("from",from)))
      lab

    })

    output$out_predSL_newY<-renderUI({
      req(input$svmpred_which)
      req(input$svmpred_which=="Datalist")
      req(getobssvm()%in%names(vals$saved_data))
      choices<-c(names(vals$saved_data[getobssvm()]))
      sup_test<-attr(model(),"supervisor")
      div(
        style="margin-left: 70px",
        pickerInput_fromtop_live(ns("predSL_newY"),NULL,choices),

      )



    })


    getnewdatasvm<-reactive({
      req(input$svmpred_which )
      req(input$svmpred_which =='Datalist')

      datalist<-vals$saved_data
      datalist_comp<-lapply(
        vals$saved_data, function (x) {
          colnames(x)<-gsub(" ",".", colnames(x))
          x
        }
      )
      datalist_comp<-vals$saved_data
      m<-model()
      Y<-which(colnames(m$trainingData)==".outcome")
      res0<-unlist(
        lapply(datalist_comp, function (x){
          res<-colnames(x)%in%colnames(m$trainingData[-Y])
          sum(res)==ncol(m$trainingData[-Y])
        })
      )
      names(datalist[res0==T])
    })




    observeEvent(getnewdatasvm(),{
      choices<-names(vals$saved_data[getnewdatasvm()])
      selected=vals$cur_data_sl
      selected=get_selected_from_choices(selected,choices)
      updatePickerInput(session,'predSL_new',choices=choices,selected=selected)
    })


    observeEvent(input$svmpred_which ,ignoreInit = T,{
      shinyjs::toggle('newdata_datalist',condition=input$svmpred_which=="Datalist")
    })



    get_new_data<-reactive({

      req(input$svmpred_which)
      m<-model()
      data_o<-vals$saved_data[[vals$cur_data_sl]]
      req(model())
      if(input$svmpred_which=="Partition"){
        newdata<-attr(m,"test")
        newdata<-data_migrate(data_o,newdata)
      } else if(input$svmpred_which=="Datalist"){

        req(input$predSL_new)
        data_o<-newdata<-vals$saved_data[[input$predSL_new]]


      } else if(input$svmpred_which=="Training"){
        newdata<-getdata_model(m)
        newdata<-data_migrate(data_o,newdata)

      }
      model_vars<-colnames(getdata_model(m))
      new_vars<-colnames(newdata)
      req(all(model_vars%in%new_vars))
      newdata<-newdata[,model_vars,drop=F]

      newdata<-data_migrate3.0(data_o,newdata)
      newdata

    })
    data_migrate3.0<-function(data,newdata){


      attr(newdata,"factors")<-attr(data,"factors")
      attr(newdata,"coords")<-attr(data,"coords")
      attr(newdata,"base_shape")<-attr(data,"base_shape")
      attr(newdata,"layer_shape")<-attr(data,"layer_shape")
      attr(newdata,"extra_shape")<-attr(data,"extra_shape")
      newdata
    }
    predictionSL<-reactiveVal()
    observeEvent(input$run_pred,ignoreInit = T,{

      validate(need(!anyNA(get_new_data()),"NAs not allowed in the prediction Datalist"))
      m<-model()

      sl_pred <- predict(m,newdata = get_new_data())


      res<-data.frame(Predictions= sl_pred)


      rownames(res)<-rownames(get_new_data())
      shinyjs::removeClass('run_pred_btn',"save_changes")
      predictionSL(res)
    })

    observeEvent(input$svmpred_which,{
      predictionSL(NULL)

    })


    args_pred<-reactive({
      list(
        input$svmpred_which,
        input$predSL_new,
        input$predSL_newY
      )
    })

    observeEvent(args_pred(),{
      shinyjs::addClass('run_pred_btn',"save_changes")
    })




    output$svmtab_pred<-renderUI({
      validate(need(inherits(model(),"train"),"No trained  models found"))

      table<-vals$svmtab_pred<-predictionSL()
      # scrollX inside an inline-block container makes DataTables widen the table on
      # every redraw; the predictions table has a single column, so no horizontal scroll
      div(class="half-drop-inline",
          inline(fixed_dt(
            table,pageLength = 20,dom="ltp",
            round=NULL,scrollY = "200px",scrollX = FALSE,
            extensions = c("FixedHeader"))))
    })






    output$pred_model_inputs<-renderUI({
      m<-model()

      datalist<-attr(m,"Datalist")
      model_tag<-attr(m,"model_tag")
      models<-attr(vals$saved_data[[datalist]],model_tag,exact=TRUE)
      choices<-names(models)
      selected=choices
      div(style="display: flex",
          div(class="picker_open",
              virtualPicker(
                id = ns("pred_model_loop"),
                label="Saved Models",
                "Models selected",
                choices=choices,

                selected=selected
              )

          )
      )
    })

    modal_pred_loop<-reactive({
      modalDialog(
        title="Combine prediction for several models",
        uiOutput(ns("pred_model_inputs")),
        div(align="right",
            actionButton(ns("run_loop_pred"),"RUN & Create >>")
        ),
        easyClose = T
      )
    })

    observeEvent(input$run_loop_pred,ignoreInit = T,{
      model_names=input$pred_model_loop
      removeModal()
      try({
        withProgress(min=0,max=length(model_names),message="Creating predictions....",{



          m<-model()
          data_x<-attr(m,"Datalist")



          data<-vals$saved_data[[data_x]]

          newdata= get_new_data()
          req(newdata)

          model_tag<-attr(m,"model_tag")
          models<-lapply(model_names,function(name){
            attr(data,model_tag,exact=TRUE)[[name]][[1]]
          })

          preds_list<-list()


          for(i in seq_along(model_names) ) {
            incProgress(0,message=paste0('Prediction ',i,"/",length(model_names),':',model_names[[i]]))

            m<-models[[i]]
            x<-m$trainingData
            preds<-predict(m,newdata=newdata)

            var=attr(m,"supervisor")
            if(m$modelType=="Classification"){
              preds<-factor(preds,levels=m$levels)
            }
            preds<-data.frame(preds)
            colnames(preds)<-var

            preds_list[[i]]<-preds
            incProgress(1)
          }

          predtable<-data.frame(preds_list)


          rownames(predtable)<-rownames(newdata)
          facs<-names(which(sapply(predtable, is.factor)))
          nums<-names(which(sapply(predtable, is.numeric)))
          if(!length(nums)>0){
            preds_num<-newdata
          } else{
            preds_num<-predtable[nums]
            rownames(predtable)

            preds_num<-data_migrate3.0(data=newdata,newdata=preds_num)
          }

          if(length(facs)>0){
            preds_fac<-predtable[facs]
            attr(preds_num,"factors")<-cbind(attr(preds_num,"factors"),preds_fac)
          }

          data<-preds_num


          bag<-paste0(data_x,"-Predictions")
          newnames<-make.unique(c(names(vals$saved_data),bag))
          bag<-newnames[length(newnames)]
          attr(data,'bag')<-bag
          vals$newdatalist<-data
          module_save_changes$ui(session$ns("caret_predictions_loop"),vals)


        })


      }, silent=T)
    })
    module_save_changes$server("caret_predictions_loop",vals,"update_tab_caret",'tab3')

    observeEvent(input$pred_loop,{
      showModal(
        modal_pred_loop()
      )
    })

    observeEvent(input$svm_create_predictions,ignoreInit = T,{


      req(predictionSL())
      req(input$svmpred_which)
      m<-model()
      data<-predictionSL()
      supervisor<-attr(m,"supervisor")
      model_tag<-attr(m,"model_tag")
      model_name<-attr(m,'model_name')
      if(input$svmpred_which=="Datalist"){
        data_x<- input$predSL_new
        tag<-data_x
      } else{
        data_x<-vals$cur_data_sl
        tag<-"test"
      }
      model_names<-names(attr(vals$saved_data[[vals$cur_data_sl]],model_tag,exact=TRUE))
      model_num<-which(model_names==model_name)
      bag<-paste0(model_name,"-",tag,"-predictions")

      data_o<-vals$saved_data[[data_x]]
      req(data_x)
      factors<-attr(data_o,"factors")
      factors<-factors[rownames(data),,drop=F]
      if(is.factor(data[,1])){
        factors[paste0("pred_",supervisor)]<-data[,1]
        data<-data_o[rownames(data),]
      }
      data<-data_migrate(data_o,data)
      attr(data,"factors")<-factors
      newnames<-make.unique(c(names(vals$saved_data),bag))
      bag<-newnames[length(newnames)]
      attr(data,'bag')<-bag
      vals$newdatalist<-data
      module_save_changes$ui(session$ns("caret_predictions"),vals)
    })

    module_save_changes$server("caret_predictions",vals,"update_tab_caret",'tab3')



    observeEvent(input$down_svm_tab3_1,{
      vals$hand_down<-"generic"
      module_ui_downcenter("downcenter")
      name<-"prediction_results"
      data<-vals$svmtab_pred
      mod_downcenter <- callModule(module_server_downcenter, "downcenter",  vals=vals, message="Download Predictions",data=data, name=name)

    })



  })
}


sl_tuning<-list()
sl_tuning$ui<-function(id){
  print("loading tuning")
  ns<-NS(id)
  choices<-c("grid","random","custom-grid")
  div(
    div(class="radio_search",
        radioGroupButtons(ns("search"), span("Search:",tipright("grid: a regular grid of candidate values for each tuning parameter. random: random combinations of values. custom-grid: the values you type.")), choices = choices)
    ),
    div(
      numericInput(ns("tuneLength"), span("tuneLength:",tipright("grid: number of candidate values for each tuning parameter. random: number of random combinations.")), value = 5)
    )

  )


}
sl_tuning$server<-function(id,vals){
  moduleServer(id,function(input,output,session){

    ns<-session$ns


    observeEvent(input$search,{
      vals$cur_caret_search<-   input$search
    })

    observe({
      shinyjs::toggle("tuneLength",condition=input$search!="custom-grid")

    })

    observeEvent(vals$cmodel,{
      req(vals$cmodel)
      choices<-c("grid","random","custom-grid")
      if(identical(as.character(model_parameters[[vals$cmodel]]$parameter),"parameter")){
        choices=choices[1:2]
      }
      selected<-get_selected_from_choices(vals$cur_caret_search,choices)
      updateRadioGroupButtons(session,"search",choices=choices,selected=selected)

    })


    result<-reactive({
      list(search=input$search,
           tuneLength=input$tuneLength)
    })

    observeEvent(result(),{
      vals$box_caret1_args<-result()
    })
    return(NULL)

  })
}
sl_module<-list()
box_title<-function(...){


  div(...,class="box_title")
}
fs<-list()
fs$ui <- function(id,help_id=NULL) {
  lab_resamling<-span(
    class="tip_html150",
    strong("Method:"),
    tipright(
      HTML(paste0(
        tags$p(class="title",
               "Resampling Methods:"),
        tags$li(HTML(paste(
          tags$strong(
            class="topic",
            "repeatedcv:"
          ),
          'Repeated K-fold cross validation'
        ))),
        tags$li(HTML(paste(
          tags$strong(
            class="topic",
            "boot:"
          ),
          'Bootstrap for cross validation'
        ))),
        tags$li(HTML(paste(
          tags$strong(
            class="topic",
            "LOOCV:"
          ),
          'Leave one out cross validation'
        ))),
        tags$li(HTML(paste(
          tags$strong(
            class="topic",
            "LGOCV:"
          ),
          'Leave group out cross validation'
        ))),
        tags$li(HTML(paste(
          tags$strong(
            class="topic",
            "adaptive_cv:"
          ),
          'Adaptive cross-validation'
        ))),
        tags$li(HTML(paste(
          tags$strong(
            class="topic",
            "Spatial block CV:"
          ),
          'Spatial block K-fold cross-validation'
        )))

      )
      ))
  )
  ns<-NS(id)
  div(class='mp0',style="overflow: auto; height: 100vh",

      column(4,
             class="mp0",
             box_caret(
               ns('box_control1'),
               color="#c3cc74ff",
               title="Model Parameters",
               # help_id: the model help of the parent module (About the algorithm / R documentation)
               button_title=if(!is.null(help_id)) tiphelp_icon(actionLink(help_id,icon('fas fa-question-circle')),"About rfGA and its R documentation","right"),
               div(


                 div(id=ns('run_btn'),class="save_changes",align="right",
                     style="",actionButton(ns('run'),"RUN >>",style="height: 20px;font-size: 11px;padding: 2px")),
                 numericInput(ns("ntree"), span("ntree",tipright("Number of Trees")), value = 50),
                 numericInput(ns("iters"),span("iters",tipright("number of search iterations")),1),
                 div(

                   numericInput(ns("popSize"),span("popSize",tipright("number of subsets evaluated at each iteration")),50),
                   numericInput(ns("pcrossover"),span("pcrossover",tipright("the crossover probability")),0.8),
                   numericInput(ns("pmutation"),span("pmutation",tipright("the mutation probability")),0.1),
                   numericInput(ns("elite"),span("elite",tipright("the number of best subsets to survive at each generation")),0),

                 ),
               )
             ),

             box_caret(
               ns("box_control"),
               color="#e6af83ff",
               title="Resampling",
               div(

                 selectInput(ns("method"), "Method",c("cv","repeatedcv","boot")),
                 numericInput(ns("cv"), uiOutput(ns("cv_label")), value = 5),
                 numericInput(ns("repeats"),span("Repeat",tipright("the number of complete sets of folds to compute")), value = 1),

                 numericInput(ns("seed"), span("Seed",tipright(textseed())), value = NA)
               )

             )),
      column(8,class="mp0",
             uiOutput(ns("training_failed")),

             box_caret(ns("box_a"),
                       title="Results",
                       button_title=tiphelp_icon(
                         actionLink(ns('create_dl'),span("Create Datalist"),icon("fas fa-file-signature")),
                         "Create a datalist with the variables selected by rfGA"
                       ),

                       uiOutput(ns("result"))),
             div(class='mp0',column(6,class="mp0",
                                    box_caret(ns("a"),
                                              button_title = actionLink(ns("download_plot1"),"Download",icon("download")),
                                              title="Performance plot",
                                              uiOutput(ns('plot1')))),
                 column(6,class="mp0",
                        box_caret(ns("b"),
                                  button_title = actionLink(ns("download_plot2"),"Download",icon("download")),
                                  title="Fit plot",
                                  uiOutput(ns('plot2')))))
      )



  )

}
fs$server<-function(id,vals){
  moduleServer(id,function(input,output,session){

    box_caret_server("box_control1")
    box_caret_server("box_control")
    box_caret_server("box_a")
    box_caret_server("a")
    box_caret_server("b")


    output$cv_label<-renderUI({
      req(input$method)
      if(input$method=="boot"){
        span("Number",tipright("number of resampling iterations"))
      } else{
        span("CV folds",tipright("number of folds"))
      }

    })
    observe({
      req(input$method)
      shinyjs::toggle("repeats", condition = identical(input$method, "repeatedcv"))
    })

    args_GA <- reactive({

      req(vals$cur_xtrain)
      req(vals$cur_var_y)
      req(input$method)
      req(input$cv)
      req(input$iters)
      req(input$popSize)
      req(input$pcrossover)
      req(input$pmutation)
      req(input$ntree)

      x <- vals$cur_xtrain
      y <- vals$cur_var_y[, 1]

      gafs_control_args <- list(
        functions = caret::rfGA,
        method = input$method,
        number = input$cv,
        verbose = TRUE,
        genParallel = TRUE
      )

      if (identical(input$method, "repeatedcv")) {
        req(input$repeats)
        gafs_control_args$repeats <- input$repeats
      }

      list(
        x = x,
        y = y,
        iters = input$iters,
        gafsControl = do.call(caret::gafsControl, gafs_control_args),
        popSize = input$popSize,
        pcrossover = input$pcrossover,
        pmutation = input$pmutation,
        elite = if (isTRUE(input$elite >= 0)) input$elite else 0,
        verbose = TRUE,
        ntree = input$ntree
      )
    })
    observeEvent(args_GA(), {
      req(vals$cmodel %in% "rfGA")
      vals$args_GA <- args_GA()
    }, ignoreInit = TRUE)

    observeEvent(input$run,ignoreInit = T,{

      if (isTRUE(is.finite(input$seed))) {
        set.seed(input$seed)
      }
      rf_ga <-vals$model_error<-try(withProgress(do.call(caret::gafs.default,vals$args_GA),min=NA,max=NA,message="Running"), silent=T)
      req(!inherits(rf_ga,"try-error"))

      req(vals$cur_data_sl)
      if(is.null(attr(vals$saved_data[[vals$cur_data_sl]],"rfGA"))){
        attr(vals$saved_data[[vals$cur_data_sl]],"rfGA")<-list()
      }
      attr(vals$saved_data[[vals$cur_data_sl]],"rfGA")[["new model"]]<-list(m=rf_ga)
      vals$cur_model_name<-"new model"
      rf_ga


    })

    output$training_failed<-renderUI({
      req(inherits(vals$model_error,"try-error"))
      div(
        class="alert alert-danger",role="alert",
        style="overflow: auto; max-height: 150px",
        icon("triangle-exclamation"),strong('Training failed'),"error message:",
        renderPrint({cat(
          as.character(vals$model_error)
        )})
      )
    })

    observeEvent(list(vals$trainSL_args,
                      vals$cmodel,
                      input$ntree,
                      input$iters,
                      input$popSize,
                      input$pcrossover,
                      input$pmutation,
                      input$elite,
                      input$method,
                      input$cv,
                      input$repeats,
                      input$seed
    ),ignoreInit = T,{
      req(vals$cmodel)
      vals$model_error<-NULL
    })

    output$results_print<-renderUI({
      req(input$results)
      if(input$results=="Print"){
        return(renderPrint(run_ga()))
      }
      renderPrint(run_ga()[[input$results]])
    })
    output$plot1<-renderUI({
      req(run_ga())
      renderPlot(plot(run_ga()) + theme_bw(),height=300)
    })
    plot2<-reactiveVal()
    output$plot2<-renderUI({
      req(run_ga())

      renderPlot({
        # final randomForest fit: OOB error by number of trees (plot.randomForest uses the call as title)
        plot(run_ga()$fit,main="Final random forest: error vs. number of trees")
        plot2(recordPlot())
        plot2()
      },height=300)
    })
    output$result<-renderUI({
      div(
        selectInput(session$ns("results"),"Results",choices=
                      c("Print",names(run_ga()))),
        uiOutput(session$ns("results_print"))

      )

    })
    observeEvent(ignoreInit = T,input$download_plot1,{

      vals$hand_plot<-"generic_gg"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(plot(run_ga()) + theme_bw())
      datalist_name<-vals$cur_model_name
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="Fit plot - rfGA",datalist_name=datalist_name,name_c="fitplot_rfGA")
    })
    observeEvent(ignoreInit = T,input$download_plot2,{

      vals$hand_plot<-"generic_replay"
      module_ui_figs("downfigs")
      generic=imesc_plot_or_null(plot2())

      datalist_name<-vals$cur_model_name
      mod_downcenter<-callModule(module_server_figs,"downfigs", vals=vals,generic=generic,message="perfplot-rfGA",datalist_name=datalist_name,name_c="rfGA_plot1")
    })
    observeEvent(input$create_dl,ignoreInit = T,{
      opt<-run_ga()$optVariables

      newdata=vals$saved_data[[vals$cur_data_sl]][opt]
      data_x<-vals$saved_data[[vals$cur_data_sl]]
      data<-data_migrate(data_x,newdata)
      bag<-paste0(vals$cur_data_sl,"_GAsel")
      newnames<-make.unique(c(names(vals$saved_data),bag))
      bag<-newnames[length(newnames)]
      attr(data,"bag")<-bag
      vals$newdatalist<-data

      module_save_changes$ui(session$ns("ga-create"),vals)

    })
    module_save_changes$server("ga-create",vals)
    run_ga<-reactive({
      req(vals$cur_data_sl%in%names(vals$saved_data))
      res<-attr(vals$saved_data[[vals$cur_data_sl]],"rfGA")[[vals$cur_model_name]][[1]]
      req(res)
      res
    })



  })
}
sl_module$ui<-function(id){
  addResourcePath("imesc_www","inst/www")

  ns<-NS(id)
  div(
    h4("Supervised Algorithms",
       title_help(ns("sl_overview_help"),"Click for more details"),
       class="imesc_title"),




    div(class="model_setup",
        box_caret(ns('0'),inline=F,
                  title="Model setup",
                  div(
                    sl_model_setup$ui(ns("sl_model_setup"))

                  ),
        )),
    uiOutput(ns("sl_model_setup_out"))
  )

}
sl_module$server<-function(id,vals){
  moduleServer(id,function(input,output,session){
    ns<-session$ns


    migrate_rf_attrs<-function(datalist_name){
      req(datalist_name%in%names(vals$saved_data))
      rf_models<-attr(vals$saved_data[[datalist_name]],"rf",exact=TRUE)
      model_names<-names(rf_models)
      if(length(model_names)==0){
        return(NULL)
      }

      changed<-FALSE
      for(model_name in model_names){
        m<-rf_models[[model_name]][[1]]
        if(!identical(attr(m,"Datalist"),datalist_name)){
          attr(m,"Datalist")<-datalist_name
          changed<-TRUE
        }
        if(!identical(attr(m,"model_name"),model_name)){
          attr(m,"model_name")<-model_name
          changed<-TRUE
        }
        rf_models[[model_name]][[1]]<-m
      }
      if(isTRUE(changed)){
        attr(vals$saved_data[[datalist_name]],"rf")<-rf_models
      }
      NULL
    }
    observeEvent(vals$cur_data_sl,{
      migrate_rf_attrs(vals$cur_data_sl)
    },ignoreInit = FALSE)
    output$print_train<-renderUI({

      req(vals$cur_xtrain)
      req(vals$cur_ytrain)

      div(

        div(style="display: flex; font-size: 11px; margin-top: 20px",
            div(style="margin-left: 10px; margin-top: 15px",
                div(strong('x:')),
                div(strong('y:'))),
            div(style="margin-left: 10px",
                div(strong("Training:")),
                div(emgreen(paste0(dim(vals$cur_xtrain),collapse=" x "))),
                div(emgreen(paste0(dim(vals$cur_ytrain),collapse=" x ")))),
            if(dim(vals$cur_xtest)[1]>0)
              div(style="margin-left: 10px",
                  div(strong("Test:")),
                  div(emgreen(paste0(dim(vals$cur_xtest),collapse=" x "))),
                  div(emgreen(paste0(dim(vals$cur_ytest),collapse=" x "))))

        )
      )
    })


    get_grid<-reactive({
      req(!vals$cmodel%in%'rfGA')
      req(vals$cur_caret_search)
      x=vals$cur_xtrain
      y=vals$cur_var_y
      model=vals$cmodel
      req(x)
      req(y)
      req(model)

      if(vals$cur_caret_search=="custom-grid"){
        req(vals$box_caret2_args)
        param<-expand.grid(vals$box_caret2_args)
      } else{
        req(vals$box_caret1_args$tuneLength)

        req(nrow(x)>0)
        req(ncol(x)>0)
        req(nrow(y)>0)
        req(ncol(y)>0)

        res<-run_gridcaret(x,y,model, len=vals$box_caret1_args$tuneLength)
        param<-res$param
      }
      param
    })
    get_wei<-reactive({
      req(input$wei_datalist)
      data<-vals$saved_data[[input$wei_datalist]]
      req(input$wei_var%in%colnames(data))
      w<-data[,input$wei_var]
      names(w)<-rownames(data)
      w
    })
    # weights of the training observations, matched by observation ID (row names of x):
    # with a partition or filtered IDs, x has only part of the rows of the weights Datalist
    wei_for<-function(x){
      w<-get_wei()
      ids<-rownames(x)
      miss<-setdiff(ids,names(w))
      if(length(miss)>0){
        showNotification(paste0("Weights: ",length(miss)," training observation(s) are not in the Datalist '",input$wei_datalist,"' (e.g. ",paste(utils::head(miss,3),collapse=", "),")."),type="error",duration=8)
        req(FALSE)
      }
      w<-w[ids]
      if(!is.numeric(w)||anyNA(w)||any(w<0)){
        showNotification("Weights must be numeric, non-negative and without missing values for the training observations.",type="error",duration=8)
        req(FALSE)
      }
      as.numeric(w)
    }
    accept_wei<-reactive({
      req(vals$cmodel)
      tags<-model_tags[[vals$cmodel]]
      pc<-grep('Accepts',tags)
      length(pc)>0
    })
    install_check_cache<-reactiveVal(list())
    to_install<-reactive({
      req(vals$cmodel)
      cache<-install_check_cache()
      if(vals$cmodel%in%names(cache)){
        return(cache[[vals$cmodel]]$value)
      }
      reqs<- sapply(model_library[[vals$cmodel]],is_installed)
      missing_pkgs<-if(any(reqs=="FALSE")){
        names(reqs[reqs=="FALSE"])
      } else{
        NULL
      }
      cache[[vals$cmodel]]<-list(value=missing_pkgs)
      install_check_cache(cache)
      missing_pkgs
    })
    user_defined_args<-reactive({
      req(vals$box_caret2_args)
      expand.grid(vals$box_caret2_args)
    })
    output$training_failed<-renderUI({
      req(inherits(vals$model_error,"try-error"))
      div(class="alert alert-danger",role="alert",
          style="overflow: auto; max-height: 150px",
          icon("triangle-exclamation"),strong('Training failed'),"error message:",
          renderPrint({cat(
            as.character(vals$model_error)
          )})
      )
    })
    output$training_failed0<-renderUI({
      req(inherits(vals$model_error0,"try-error"))
      req(is.null(vals$model_error))
      div(class="alert alert-danger",role="alert",
          style="overflow: auto; max-height: 150px",
          icon("triangle-exclamation"),strong('Training failed:'),
          renderPrint({cat(
            as.character(vals$model_error0)
          )})
      )
    })
    output$caret_tabs<-renderUI({

    })

    tuning_grid_ready<-reactive({
      req(!identical(vals$cmodel,"rfGA"))
      req(vals$cmodel)
      req(vals$cur_caret_search)
      req(vals$cur_xtrain)
      req(vals$cur_var_y)

      if(identical(vals$cur_caret_search,"custom-grid")){
        req(vals$box_caret2_args)
      } else{
        req(vals$box_caret1_args$tuneLength)
        req(nrow(vals$cur_xtrain)>0)
        req(ncol(vals$cur_xtrain)>0)
        req(nrow(vals$cur_var_y)>0)
        req(ncol(vals$cur_var_y)>0)
      }
      TRUE
    })
    output$current_tuning_ui<-renderUI({
      req(isTRUE(tuning_grid_ready()))

      box_caret(ns('6b'),
                title="Current tuning",
                div(style="padding: 10px;",
                    uiOutput(ns('print_interactions')),
                    uiOutput(ns("print_grid"))
                ))
    })
    current_tuning_started<-reactiveVal(FALSE)
    observeEvent(tuning_grid_ready(),{
      if(isTRUE(tuning_grid_ready()) && !isTRUE(current_tuning_started())){
        box_caret_server('6b')
        current_tuning_started(TRUE)
      }
    },ignoreInit = FALSE)

    output$print_interactions<-renderUI({
      req(isTRUE(tuning_grid_ready()))
      # random search: caret draws tuneLength combinations when training
      n_comb<-if(identical(vals$cur_caret_search,"random")) vals$box_caret1_args$tuneLength else nrow(get_grid())

      div(div(
        class="inline_pickers ",
        tipright('Number of tuning-parameter combinations evaluated (each one is fitted in every resample):'),strong("N\u00ba Combinations:"),
        strong(n_comb)

      ))
    })
    output$print_grid<-renderUI({
      req(isTRUE(tuning_grid_ready()))
      if(identical(vals$cur_caret_search,"random")){
        return(em("Random search: the combinations of tuning values are drawn at random when the model is trained. They are shown in the training results.",style="font-size: 12px"))
      }

      param<-get_grid()

      div(class="half-drop-inline",style="max-height: 150px;max-width: 250px; overflow: auto",
          render_list(param,F)
      )

    })
    output$panel_green<-renderUI({

      req(vals$cmodel)
      req(!vals$cmodel%in%'rfGA')
      lib<-model_library[[vals$cmodel]][1]

      div(
        p(tiphelp("Model name and tag"),strong("Model:"),em(model_labels[[vals$cmodel]]),strong_forest(paste0("(",vals$cmodel,")"))),
        if(length(lib)>0)
          if(lib!="NULL")
            p(tiphelp("R package"),strong('Library:'),style="white-space: normal;",
              strong_forest(paste0(lib,collapse=", ")),
              tiphelp_icon(actionLink(ns("model_help"),icon('fas fa-question-circle')),"About the algorithm and its R documentation","right"),

            ),
        if(!identical(as.character(model_parameters[[vals$cmodel]]$parameter),"parameter"))
          p(style="display: flex",class="mp0",
            tiphelp(paste0("Parameters included in the tuning grid search:</p> argument name (e.g. mtry), the type of data in the parameter grid (e.g. numeric, character) and textual labels for the parameter.")),
            strong("Tuning:"),
            renderTable(model_parameters[[vals$cmodel]],colnames =F)
          ),
        p(tiphelp("If variable importance metrics is available for the model"),strong("Variable Importance:"),
          strong_forest(length(model_varImp[[vals$cmodel]])>0)),
        p(tiphelp_icon(icon('tag'),"Subjects associated with the model"),strong('tags:'),style="white-space: normal;",
          emforest(paste0(model_tags[[vals$cmodel]],collapse=", ")))

      )
    })

    model_control_started<-reactiveVal(FALSE)
    model_params_ui_cache<-new.env(parent=emptyenv())
    model_params_ui_cache$key<-NULL
    model_params_ui_cache$ui<-NULL
    start_model_control<-function(){
      if(!isTRUE(model_control_started())){
        sl_model_params$server("arg3",vals)
        model_control_started(TRUE)
      }
    }
    output$sl_model_params<-renderUI({
      req(vals$cmodel)
      req(!identical(vals$cmodel,"rfGA"))
      req(vals$cur_xtrain)
      req(vals$cur_var_y)
      start_model_control()
      y_vec<-vals$cur_var_y[,1]
      y_signature<-paste(class(y_vec),if(is.factor(y_vec)) nlevels(y_vec) else "",sep=":")
      params_key<-paste0(
        vals$cmodel,"|",
        ncol(vals$cur_xtrain),"|",
        y_signature
      )
      if(!identical(model_params_ui_cache$key,params_key)){
        model_params_ui_cache$key<-params_key
        model_params_ui_cache$ui<-sl_model_params$ui(ns("arg3"),vals)
      }
      div(
        model_params_ui_cache$ui,
        uiOutput(ns("box3_output"))
      )
    })
    observeEvent(vals$cmodel, {
      vals$cur_model_params <- NULL
    }, ignoreInit = TRUE)

    output$panel_wei<-renderUI({
      choices<-names(vals$saved_data)
      choices<-choices[!choices%in%vals$cur_data_sl]
      selected<-get_selected_from_choices(vals$cur_caret_dl,choices)

      div(

        div(style="display: flex",
            hidden(pickerInput_fromtop(ns("wei_datalist"),"Datalist",choices,selected=selected, options=shinyWidgets::pickerOptions(liveSearch =T))),
            hidden(pickerInput_fromtop(ns("wei_var"),label=NULL,NULL, options=shinyWidgets::pickerOptions(liveSearch =T))))
      )
    })
    output$validate_twoclass<-renderUI({
      req(vals$cmodel)
      tags<-model_tags[[vals$cmodel]]
      pc<-grep('Two Class',tags)
      vals$two_class<-T
      if(length(pc)>0)
        if(!is.null(vals$cur_var_y))
          if(is.factor(vals$cur_var_y[,1]))
            if(nlevels(vals$cur_var_y[,1])>2){
              vals$two_class<-F
              column(12,class = "alert_warning",
                     "This model is not available for modelling variables with more than two levels"
              )
            }

    })
    output$prin_model_fit<-renderUI({
      req(vals$cmodel)
      renderPrint(
        model_fits[[vals$cmodel]]
      )
    })
    output$formals<-renderUI({
      renderPrint(formals_from_sring(train_functions[[input$sel_help_model]]))
    })
    output$model_help_page<-renderText({
      getHelp(do.call(utils::help,train_functions2[[input$sel_help_model]]))
    })
    output$pkg_installed<-renderUI({

      missing_pkgs<-to_install()
      req(missing_pkgs)
      req(missing_pkgs!="NULL")
      div(
        id=ns('pkg_install'),
        style="display: flex",
        div(
          p("The selected model requires the following packages:"),
          renderPrint(missing_pkgs)
        ),
        div(style="padding-top: 35px; margin-left: 20px",
            actionButton(ns("install_pkg"),"Install")
        )
      )
    })
    observeEvent(vals$cmodel,{
      shinyjs::toggle("panel_ga",condition=vals$cmodel%in%'rfGA')
    },ignoreInit = FALSE)
    observeEvent(vals$cmodel,{

      shinyjs::toggle("panel_train",condition=!vals$cmodel%in%'rfGA')
      shinyjs::toggle("tab",condition=!vals$cmodel%in%'rfGA')



    },ignoreInit = FALSE)
    box_caret_server('0')
    box_caret_server('1')
    box_caret_server('3')
    box_caret_server('4')
    box_caret_server('5')
    box_caret_server('6')
    observeEvent(input$tab,{
      shinyjs::toggle("panel_train",condition = input$tab=="tab1")
    },ignoreInit = FALSE)
    observeEvent(vals$cmodel,{
      shinyjs::toggle("use_wei",condition=accept_wei())
    },ignoreInit = FALSE)
    attached_model_libraries<-reactiveVal(character(0))
    observeEvent(vals$cmodel,{
      req(vals$cmodel)
      missing_pkgs<-to_install()
      has_missing<-length(missing_pkgs)>0 && any(missing_pkgs!="NULL")
      req(!isTRUE(has_missing))

      libs<-model_library[[vals$cmodel]]
      libs<-libs[!is.na(libs) & libs!="NULL"]
      req(length(libs)>0)

      attached<-attached_model_libraries()
      libs_to_attach<-setdiff(libs,attached)
      if(length(libs_to_attach)==0){
        return(NULL)
      }

      sapply(libs_to_attach,function(x){
        suppressPackageStartupMessages(library(x,character.only=T))
      })
      attached_model_libraries(unique(c(attached,libs_to_attach)))
      message("attached:",paste(libs_to_attach,collapse=", "))

    },ignoreInit = FALSE)
    observeEvent(vals$cmodel,{
      req(vals$cmodel)
      tags<-model_tags[[vals$cmodel]]
      pc<-grep('Ensemble',tags)
      shinyjs::toggle("ntree",condition=length(pc)>0)
    },ignoreInit = FALSE)
    update_run_train_visibility<-function(){
      missing_pkgs<-try(to_install(),silent=TRUE)
      if(inherits(missing_pkgs,"try-error")){
        missing_pkgs<-NULL
      }
      has_missing<-length(missing_pkgs)>0 && any(missing_pkgs!="NULL")
      valid_two_class<-is.null(vals$two_class)|isTRUE(vals$two_class)
      shinyjs::toggle("pkg_installed",condition=has_missing)
      shinyjs::toggle('run_train',condition=valid_two_class && !has_missing)
    }
    observeEvent(vals$two_class,{
      update_run_train_visibility()
    },ignoreInit = FALSE)
    observeEvent(to_install(),{
      update_run_train_visibility()
    },ignoreInit = FALSE)
    observeEvent(input$tab,{
      vals$cur_caret_tab<-input$tab
    },ignoreInit = FALSE)
    observeEvent(input$fine_tunning,{
      shinyjs::toggle("fine_params")
    })
    observeEvent(input$wei_datalist,{
      vals$cur_caret_dl<-input$wei_var
      choices<-colnames(vals$saved_data[[input$wei_datalist]])
      selected<-get_selected_from_choices(vals$cur_caret_wei,choices)
      updatePickerInput(session,"wei_var",choices=choices,selected=selected,options=shinyWidgets::pickerOptions(liveSearch=T))
    })
    observeEvent(input$wei_var,{
      vals$cur_caret_wei<-input$wei_var
    })
    observeEvent(input$sl_overview_help,{
      addResourcePath("imesc_www","inst/www")
      showModal(modalDialog(
        title="Supervised Algorithms",easyClose=TRUE,footer=modalButton("Close"),size="l",
        sl_overview_help()
      ))
    })
    # model help: the picker lists the algorithms of the Model selector; tab 1 explains the algorithm
    # (sl_algorithm_page, funs_sl_help.R), tab 2 shows its R documentation
    observeEvent(input$model_help,{
      addResourcePath("imesc_www","inst/www")
      selected<-vals$cmodel
      if(isTRUE(grepl("knn",selected))) selected<-"knn"
      if(!isTRUE(selected%in%sl_help_models)) selected<-sl_help_models[1]
      showModal(
        modalDialog(
          title="Model help",easyClose = T,footer=modalButton("Close"),size="l",
          div(class="help_page",
              pickerInput_fromtop(ns("sel_help_model"),"Model",
                                  choices =sl_help_models,
                                  selected=selected,
                                  choicesOpt =list(subtext =unname(vapply(sl_help_models,function(m) sl_algorithms_help[[m]]$name,character(1)))),
                                  options=shinyWidgets::pickerOptions(windowPadding="top",liveSearch =T)
              ),
              tabsetPanel(
                id=ns("model_help_tabs"),
                tabPanel("About the algorithm",value="about",
                         div(style="padding-top: 8px",uiOutput(ns("model_about_page")))),
                tabPanel("R documentation",value="doc",
                         div(style="white-space: normal; padding-top: 8px",htmlOutput(ns("model_help_page"))))
              )
          )
        )
      )
    })
    output$model_about_page<-renderUI({
      m<-input$sel_help_model
      req(m)
      sl_algorithm_page(m,varimp=length(model_varImp[[m]])>0,library=model_library[[m]])
    })
    observeEvent(input$sel_help_model,{
      selected<-input$sel_help_model
      if(grepl("knn",selected)){
        selected='knn'
      }
      vals$cmodel<-selected
    })
    observeEvent(input$install_pkg,{
      missing_pkgs<-to_install()
      withProgress(min=0,max=length(missing_pkgs),message="Installing packages",{
        lapply(missing_pkgs, function(x){
          install_packages(x)
          incProgress(1)
          # the installation only warns when it fails (offline, no compiler...)
          ok<-try(library(x,character.only=T),silent=TRUE)
          if(inherits(ok,"try-error")){
            showNotification(paste0("The package '",x,"' could not be installed. Check the internet connection, or install it in R with install.packages('",x,"')."),type="error",duration=15)
          }
        }
        )
      })
      cache<-install_check_cache()
      cache[[vals$cmodel]]<-list(value=NULL)
      install_check_cache(cache)
      attached_model_libraries(setdiff(attached_model_libraries(),missing_pkgs))
      shinyjs::hide('pkg_installed')

    })
    observeEvent(vals$update_tab_caret,{
      req(vals$update_tab_caret)
      updateTabsetPanel(session,"tab",selected=vals$update_tab_caret)
      vals$update_tab_caret<-NULL
    })
    observe({
      shinyjs::toggle('wei_datalist',condition=isTRUE(input$wei_use))
      shinyjs::toggle('wei_var',condition=isTRUE(input$wei_use))
    })
    observeEvent(input$run_train,ignoreInit = T,{
      if(length(vals$sl_setup_issues)){
        showNotification(paste("Training was not started.",paste(vals$sl_setup_issues,collapse=" ")),type="error",duration=12)
        return(NULL)
      }
      vals$model_error0<-try({
        req(vals$cmodel)

        args<-vals$trainSL_args
        args_r<-vals$box_caret4_args
        x<-args$x_train
        y<-args$y_train[,1]
        if(is.null(attr(vals$saved_data[[args$data_x]],vals$cmodel,exact=TRUE))){
          attr(vals$saved_data[[args$data_x]],vals$cmodel)<-list()
        }
        validate(need(!anyNA(x),"NAs not allowed in X"))
        validate(need(!anyNA(y),"NAs not allowed in Y"))
        seed<-if (!is.na(args_r$seed)) { args_r$seed} else{NULL}
        req(vals$cmodel)
        search=vals$box_caret1_args$search
        req(vals$cur_caret_search)
        if(vals$cur_caret_search=="custom-grid"){
          args_r$search<-"grid"
        } else{
          args_r$search<-vals$cur_caret_search
        }
        trControl_list=list(
          method = args_r$method,
          number = args_r$cv,
          repeats = args_r$repeats,
          p=args_r$pleaves/100,
          savePredictions = "final",
          search =args_r$search,verboseIter=F,
          selectionFunction =args_r$selfinal

        )
        if(args_r$method=='spat_cv'){
          validate(need(!is.null(vals$cvsp),"Spatial CV scheme not found!"))
          req(!is.null(vals$cvsp))
          caret_folds<-vals$cvsp
          trControl_list$method<-"cv"
          trControl_list$number<-attr(caret_folds,"params")$k
          trControl_list$repeats<-NULL
          trControl_list$p<-NULL
          trControl_list$index <-caret_folds$index
          trControl_list$indexOut <- caret_folds$indexOut
        }
        if(args_r$method=='time_cv'){
          validate(need(!is.null(vals$cvt),"Temporal CV scheme not found!"))
          req(!is.null(vals$cvt))
          caret_folds<-vals$cvt
          trControl_list$method<-"cv"
          trControl_list$number<-length(caret_folds$index)
          trControl_list$repeats<-NULL
          trControl_list$p<-NULL
          trControl_list$index <-caret_folds$index
          trControl_list$indexOut <- caret_folds$indexOut
          # recursive horizon evaluation: hyperparameters tuned on one-step predictions
          if(identical(attr(caret_folds,"params")$horizon_eval,"recursive")){
            of<-sl_onestep_folds(caret_folds)
            trControl_list$index<-of$index
            trControl_list$indexOut<-of$indexOut
            trControl_list$number<-length(of$index)
          }
        }
        if(args_r$method=='st_cv'){
          validate(need(!is.null(vals$cvst),"Spatiotemporal CV scheme not found!"))
          req(!is.null(vals$cvst))
          caret_folds<-vals$cvst
          trControl_list$method<-"cv"
          trControl_list$number<-length(caret_folds$index)
          trControl_list$repeats<-NULL
          trControl_list$p<-NULL
          trControl_list$index <-caret_folds$index
          trControl_list$indexOut <- caret_folds$indexOut
        }


        if(args_r$method=="adaptive_cv") {
          trControl_list$adaptive=list(
            min=args_r$adap_min,
            alpha=args_r$adap_alpha,
            method=args_r$adap_method,
            complete=args_r$adap_complete
          )
        }
        trControl=do.call(caret::trainControl,trControl_list)
        if(vals$cmodel=="gam"&&ncol(x)>8) showNotification(paste0("gam fits one smooth term (about 10 coefficients) per predictor: with ",ncol(x)," predictors training can take many minutes, more so for classification. Consider selecting fewer predictors."),type="warning",duration=12)
if(vals$cmodel%in%c("glm","gam")&&is.factor(y)&&nlevels(droplevels(y))>2){
          showNotification(paste0(vals$cmodel," classifies two classes only; Y has ",nlevels(droplevels(y))," classes. Use another model (e.g. lda, rf) or a two-class Y."),type="error",duration=10)
          req(FALSE)
        }
        method_train<-vals$cmodel
        if(method_train=="gaussprRadial"){
          method_train=SL_models$gaussprRadial
        } else if(method_train=="svmLinear"){
          method_train=SL_models$svmLinear
        } else if(method_train=="svmRadial"){
          method_train=SL_models$svmRadial
        } else if(method_train=="avNNet"){
          method_train=SL_models$avNNet
        }
        args_train<-list(
          as.matrix(x),y,method_train,
          trControl=trControl,
          tuneLength =vals$box_caret1_args$tuneLength
        )
        if(accept_wei()){
          if(length(input$wei_use)>0)
            if(input$wei_use){
              args_train$weights<-wei_for(x)
            }
        }
        req(vals$cur_caret_search)

        if(vals$cur_caret_search=="custom-grid"){
          args_train$tuneGrid<-user_defined_args()
        }
        box_caret3<-vals$box_caret3_args
        # parameters saved for another model (e.g. a model without parameters after rf) are not used
        if(!identical(attr(box_caret3,"model"),vals$cmodel)) box_caret3<-list()
        if(vals$cmodel=='rpart'){
          box_caret3<-list(control=do.call(
            rpart.control ,box_caret3))
        }
        if(vals$cmodel=='cforest'){
          box_caret3<-list(controls=do.call(
            cforest_control ,box_caret3))
        }
        if(vals$cmodel=='evtree'){
          # caret's evtree fit only reads 'control'; loose arguments are ignored by evtree()
          box_caret3<-list(control=do.call(
            evtree::evtree.control ,box_caret3))
        }
        args_train<-c(args_train,box_caret3)
        # pcaNNet/avNNet regression: linear output unit (nnet's default logistic output is bounded to 0-1)
        if(vals$cmodel%in%c("pcaNNet","avNNet") && is.numeric(args_train[[2]]) && is.null(args_train$linout)) args_train$linout<-TRUE
        # classification: linout=TRUE kept from a regression run made every nnet/pcaNNet/avNNet fit fail (all metrics NA)
        if(vals$cmodel%in%c("nnet","pcaNNet","avNNet") && is.factor(args_train[[2]]) && isTRUE(args_train$linout)) args_train$linout<-FALSE
        # classification: nnet.formula sets entropy (2 classes) or softmax itself; an explicit entropy collided ("matched by multiple actual arguments")
        if(vals$cmodel%in%c("nnet","pcaNNet","avNNet") && is.factor(args_train[[2]])) args_train$entropy<-NULL
        if(vals$cmodel=="rf"){
          args_train$localImp = TRUE
          args_train$keep.forest=TRUE
          args_train$keep.inbag=T
        }

        withProgress(
          message = paste("Running",vals$cmodel),
          min = NA,
          max = NA,
          {
            time0<-Sys.time()

            # clean evaluation env: rpart/cforest/evtree keep formula environments that otherwise reach this observer (vals, session) and bloat savepoints
            vals$model_error<-m<-try(suppressWarnings({
              set.seed(seed)

              do.call(caret::train,args_train,envir=new.env(parent=globalenv()))}), silent=T)
            time1<-Sys.time()
            if(args_r$method=='spat_cv'){
              attr(m,"cvsp")<-attr(vals$cvsp,"params")
            }
            if(args_r$method=='time_cv'){
              attr(m,"cvt")<-attr(vals$cvt,"params")
            }
            if(args_r$method=='st_cv'){
              attr(m,"cvst")<-attr(vals$cvst,"params")
            }

            req(!inherits(m,"try-error"))
            # recursive forecasts from each origin (Performance > By Horizon)
            if(args_r$method=='time_cv'&&identical(attr(vals$cvt,"params")$horizon_eval,"recursive")){
              data_x_full<-vals$saved_data[[args$data_x]]
              data_y_full<-vals$saved_data[[args$data_y]]
              y_all<-data_y_full[match(rownames(data_x_full),rownames(data_y_full)),args$var_y]
              attr(m,"recursive")<-tryCatch(
                sl_run_recursive(m,args_train,vals$cvt,x,y,args$var_y,data_x_full,y_all,seed=seed,
                                 progress=function(v,f) setProgress(message=paste0("Recursive forecasts (",round(100*v),"% of the folds)"))),
                error=function(e) list(pred=NULL,note=conditionMessage(e)))
            }
            attr(m,"test_partition")<-paste("Test data:",args$partition,"::",args$partition_ref)
            attr(m,"Y")<-paste(args$data_y,"::",args$var_y)
            attr(m,"Datalist")<-paste(args$data_x)
            if(args$partition!="None"){
              totest<-data.frame(args$x_test)
              attr(m,'test')<-totest
              attr(m,"sup_test")<-args$y_test
            } else{ attr(m,'test')<-c("None")}
            attr(m,"supervisor")<-args$var_y
            attr(m,"inputs")<-list(
              Ydatalist=args$data_y,
              Y=args$var_y,
              Xdatalist=args$data_x
            )
          }
        )

        #train
        attr(m,"model_tag")<-vals$cmodel
        attr(m,"model_name")<-"new model"
        attr(m,"run_time")<-difftime(time1,time0, units='secs')

        vals$saved_data[[args$data_x]]<-imesc_model_set(vals$saved_data[[args$data_x]],vals$cmodel,"new model",list(m=m))
        vals$cur_model_name<-"new model"
        updateTabsetPanel(session,"tab",selected="tab2")
        updateTabsetPanel(session,"caret_results-tab2",selected="tab1")
        vals$cur_model_results<-"t1"

      }, silent=T)
    })


    observeEvent(vals$train_loop,ignoreInit = T,{
      req(isTRUE(vals$train_loop))
      vals$train_loop<-FALSE
      loop_issues<-unique(unlist(lapply(seq_along(vals$partition_df),function(i){
        part<-vals$partition_df[[i]]
        var_i<-names(vals$partition_df)[i]
        sl_setup_issues(
          x_data=vals$cur_datax,
          train_ids=part$train_ids,
          test_ids=part$test_ids,
          y=vals$y_loop[part$train_ids,var_i],
          var_y=var_i,
          x_name=vals$trainSL_args$data_x,
          y_name=vals$trainSL_args$data_y
        )
      })))
      if(length(loop_issues)){
        showNotification(paste("Training was not started.",paste(loop_issues,collapse=" ")),type="error",duration=12)
        return(NULL)
      }
      #m_rsq<-c()
      vals$model_error0<-try({
        var_y_df<-vals$y_loop
        partition_df<-vals$partition_df
        vals$y_loop<-NULL
        args<-vals$trainSL_args
        model_names<-paste0(colnames(var_y_df),'~',args$data_x)
        model_results<-list()
        withProgress(
          message = paste0("Running..."),
          min = 1,
          max = ncol(var_y_df),
          {
            for(i in 1:ncol(var_y_df)) {
              partition=partition_df[[i]]$partition
              partition_ref<- partition_df[[i]]$partition_ref
              train_ids=partition_df[[i]]$train_ids
              test_ids<- partition_df[[i]]$test_ids
              model_name<-model_names[i]
              var_y<-colnames(var_y_df)[i]
              incProgress(1, message=paste(paste0(i,"/",ncol(var_y_df)),"Running",vals$cmodel,"> var-",model_name))
              x0<-vals$cur_datax
              x<-x0[train_ids,]
              y<-var_y_df[train_ids,var_y]
              if(is.factor(y)) y<-droplevels(y)
              y_test<-var_y_df[test_ids,var_y,drop=F]
              x_test<-x0[test_ids,]



              args_r<-vals$box_caret4_args


              if(is.null(attr(vals$saved_data[[args$data_x]],vals$cmodel,exact=TRUE))){
                attr(vals$saved_data[[args$data_x]],vals$cmodel)<-list()
              }
              validate(need(!anyNA(x),"NAs not allowed in X"))
              validate(need(!anyNA(y),"NAs not allowed in Y"))
              seed<-if (!is.na(args_r$seed)) { args_r$seed} else{NULL}
              req(vals$cmodel)
              search=vals$box_caret1_args$search
              req(vals$cur_caret_search)
              if(vals$cur_caret_search=="custom-grid"){
                args_r$search<-"grid"
              } else{
                args_r$search<-vals$cur_caret_search
              }
              trControl_list=list(
                method = args_r$method,
                number = args_r$cv,
                repeats = args_r$repeats,
                p=args_r$pleaves/100,
                savePredictions = "final",
                search =args_r$search,verboseIter=F,
                selectionFunction =args_r$selfinal

              )
              if(args_r$method=='spat_cv'){
                validate(need(!is.null(vals$cvsp),"Spatial CV scheme not found!"))
                req(!is.null(vals$cvsp))
                caret_folds<-vals$cvsp
                trControl_list$method<-"cv"
                trControl_list$number<-attr(caret_folds,"params")$k
                trControl_list$repeats<-NULL
                trControl_list$p<-NULL
                trControl_list$index <-caret_folds$index
                trControl_list$indexOut <- caret_folds$indexOut
              }
              if(args_r$method=='time_cv'){
                validate(need(!is.null(vals$cvt),"Temporal CV scheme not found!"))
                req(!is.null(vals$cvt))
                caret_folds<-vals$cvt
                trControl_list$method<-"cv"
                trControl_list$number<-length(caret_folds$index)
                trControl_list$repeats<-NULL
                trControl_list$p<-NULL
                trControl_list$index <-caret_folds$index
                trControl_list$indexOut <- caret_folds$indexOut
                if(identical(attr(caret_folds,"params")$horizon_eval,"recursive")){
                  of<-sl_onestep_folds(caret_folds)
                  trControl_list$index<-of$index
                  trControl_list$indexOut<-of$indexOut
                  trControl_list$number<-length(of$index)
                }
              }
              if(args_r$method=='st_cv'){
                validate(need(!is.null(vals$cvst),"Spatiotemporal CV scheme not found!"))
                req(!is.null(vals$cvst))
                caret_folds<-vals$cvst
                trControl_list$method<-"cv"
                trControl_list$number<-length(caret_folds$index)
                trControl_list$repeats<-NULL
                trControl_list$p<-NULL
                trControl_list$index <-caret_folds$index
                trControl_list$indexOut <- caret_folds$indexOut
              }
              if(args_r$method=="adaptive_cv") {
                trControl_list$adaptive=list(
                  min=args_r$adap_min,
                  alpha=args_r$adap_alpha,
                  method=args_r$adap_method,
                  complete=args_r$adap_complete
                )
              }
              trControl=do.call(caret::trainControl,trControl_list)
              if(vals$cmodel=="gam"&&ncol(x)>8) showNotification(paste0("gam fits one smooth term (about 10 coefficients) per predictor: with ",ncol(x)," predictors training can take many minutes, more so for classification. Consider selecting fewer predictors."),type="warning",duration=12)
if(vals$cmodel%in%c("glm","gam")&&is.factor(y)&&nlevels(droplevels(y))>2){
                showNotification(paste0(vals$cmodel," classifies two classes only; Y has ",nlevels(droplevels(y))," classes. Use another model (e.g. lda, rf) or a two-class Y."),type="error",duration=10)
                req(FALSE)
              }
              method_train<-vals$cmodel
              if(method_train=="gaussprRadial"){
                method_train=SL_models$gaussprRadial
              } else if(method_train=="svmLinear"){
                method_train=SL_models$svmLinear
              } else if(method_train=="svmRadial"){
                method_train=SL_models$svmRadial
              } else if(method_train=="avNNet"){
                method_train=SL_models$avNNet
              }
              args_train<-list(
                as.matrix(x),y,method_train,
                trControl=trControl,
                tuneLength =vals$box_caret1_args$tuneLength
              )
              if(accept_wei()){
                if(length(input$wei_use)>0)
                  if(input$wei_use){
                    args_train$weights<-wei_for(x)
                  }
              }
              req(vals$cur_caret_search)
              req(vals$cmodel)
              if(vals$cur_caret_search=="custom-grid"){
                args_train$tuneGrid<-user_defined_args()
              }
              box_caret3<-vals$box_caret3_args
              if(!identical(attr(box_caret3,"model"),vals$cmodel)) box_caret3<-list()
              if(vals$cmodel=='rpart'){
                box_caret3<-list(control=do.call(
                  rpart.control ,box_caret3))
              }
              if(vals$cmodel=='cforest'){
                box_caret3<-list(controls=do.call(
                  cforest_control ,box_caret3))
              }
              if(vals$cmodel=='evtree'){
                # caret's evtree fit only reads 'control'; loose arguments are ignored by evtree()
                box_caret3<-list(control=do.call(
                  evtree::evtree.control ,box_caret3))
              }
              args_train<-c(args_train,box_caret3)
              if(vals$cmodel%in%c("pcaNNet","avNNet") && is.numeric(args_train[[2]]) && is.null(args_train$linout)) args_train$linout<-TRUE
              # classification: linout=TRUE kept from a regression run made every nnet/pcaNNet/avNNet fit fail (all metrics NA)
              if(vals$cmodel%in%c("nnet","pcaNNet","avNNet") && is.factor(args_train[[2]]) && isTRUE(args_train$linout)) args_train$linout<-FALSE
              # classification: nnet.formula sets entropy (2 classes) or softmax itself; an explicit entropy collided ("matched by multiple actual arguments")
              if(vals$cmodel%in%c("nnet","pcaNNet","avNNet") && is.factor(args_train[[2]])) args_train$entropy<-NULL
              if(vals$cmodel=="rf"){
                args_train$localImp = TRUE
                args_train$keep.forest=TRUE
                args_train$keep.inbag=T
              }



              time0<-Sys.time()

              # clean evaluation env: rpart/cforest/evtree keep formula environments that otherwise reach this observer (vals, session) and bloat savepoints
              vals$model_error<-m<-try(suppressWarnings({
                set.seed(seed)
                do.call(caret::train,args_train,envir=new.env(parent=globalenv()))}), silent=T)



              time1<-Sys.time()
              req(!inherits(m,"try-error"))
              if(args_r$method=='spat_cv'){
                attr(m,"cvsp")<-attr(vals$cvsp,"params")
              }
              if(args_r$method=='time_cv'){
                attr(m,"cvt")<-attr(vals$cvt,"params")
                if(identical(attr(vals$cvt,"params")$horizon_eval,"recursive")){
                  data_x_full<-vals$saved_data[[args$data_x]]
                  y_all<-var_y_df[match(rownames(data_x_full),rownames(var_y_df)),var_y]
                  attr(m,"recursive")<-tryCatch(
                    sl_run_recursive(m,args_train,vals$cvt,x,y,var_y,data_x_full,y_all,seed=seed),
                    error=function(e) list(pred=NULL,note=conditionMessage(e)))
                }
              }
              if(args_r$method=='st_cv'){
                attr(m,"cvst")<-attr(vals$cvst,"params")
              }
              attr(m,"test_partition")<-paste("Test data:",partition,"::",partition_ref)
              attr(m,"Y")<-paste(args$data_y,"::",var_y)
              attr(m,"Datalist")<-paste(args$data_x)
              if(partition!="None"){
                attr(m,'test')<-x_test
                attr(m,"sup_test")<-y_test
              } else{ attr(m,'test')<-c("None")}
              attr(m,"supervisor")<-var_y
              attr(m,"inputs")<-list(
                Ydatalist=args$data_y,
                Y=var_y,
                Xdatalist=args$data_x
              )


              #train
              attr(m,"model_tag")<-vals$cmodel
              attr(m,"model_name")<-model_name
              attr(m,"run_time")<-difftime(time1,time0, units='secs')

              model_results[[i]]<-list(m=m)


            }





          }
        )


        dl<-vals$saved_data[[args$data_x]]
        for(k in seq_along(model_results)) dl<-imesc_model_set(dl,vals$cmodel,model_names[k],model_results[[k]])
        vals$saved_data[[args$data_x]]<-dl

        vals$cur_model_name<-model_name
        updateTabsetPanel(session,"tab",selected="tab2")
        updateTabsetPanel(session,"caret_results-tab2",selected="tab1")
        vals$cur_model_results<-"t1"

      }, silent=T)

      if(!inherits(vals$model_error0,"try-error")){
        showModal(
          modalDialog(
            easyClose = T,
            size="s",
            title=NULL,
            h4(emgreen("Success!")),
            div(length(model_names), "models were created:"),
            lapply(model_names,function(x)
              tags$li(em(x)))
          )
        )
      }
      if(inherits(vals$model_error0,"try-error")){
        # the confirmation dialog stayed open over the error message of the Training panel
        removeModal()
        msg<-if(inherits(vals$model_error,"try-error")) conditionMessage(attr(vals$model_error,"condition")) else ""
        showNotification(paste0("Training failed",if(nzchar(msg)) paste0(": ",msg) else ""," (see the Training panel)."),type="error",duration=10)
      }
    })


    observeEvent(list(vals$trainSL_args,
                      vals$box_caret1_args,
                      vals$box_caret4_args,
                      vals$cmodel,
                      vals$box_caret1_args$tuneLength,
                      input$wei_use,
                      input$wei_datalist,
                      input$wei_var,
                      vals$box_caret2_args,
                      vals$box_caret3_args),{
                        vals$model_error<-NULL
                        vals$model_error0<-NULL
                      })


    sl_model_setup$server("sl_model_setup",vals=vals)
    output$sl_model_setup_out<-renderUI({

      div(
        div(id=ns('panel_ga'),
            uiOutput(ns("fsga_ui")),
            uiOutput(ns("fsout"))
        ),


        column(12,class="mp0 nav_caret",
               tabsetPanel(NULL,id=ns("tab"),
                           tabPanel("1. Training",value="tab1",
                                    div(style="display: flex;",
                                        div(
                                          uiOutput(ns('pkg_installed')),
                                          uiOutput(ns('validate_twoclass')),
                                          #uiOutput(ns('prin_model_fit')),
                                        ),
                                        uiOutput(ns("tab1_out"))



                                    )),
                           tabPanel("2. Results",value="tab2",

                                    model_results$ui(ns("caret_results")),
                                    uiOutput(ns('tab2_out'))),
                           tabPanel("3. Predict",value="tab3",
                                    div(
                                      model_predic$ui(ns("caret_pred")),
                                      uiOutput(ns('tab3_out'))
                                    ))

               )),

        column(12, class="mp0",id=ns('panel_train'),
               div(class="mp0 train_button",
                   actionButton(ns("run_train"),span("Train",icon("fas fa-angles-right"))),


               ),
               column(4,class="mp0",
                      box_caret(ns('1'),
                                title="Tuning",
                                tip=tipright("<p>Tuning tries several values of the hyperparameters and keeps the best by resampling (Validation panel).</p><p><code>grid</code> and <code>random</code> build the candidates with the grid defined for the model in caret; <code>custom-grid</code> uses the values you type, and iMESc creates all their combinations.</p>"),
                                div(id=ns('box1_content'),
                                    sl_tuning$ui(ns("sl_tuning"))
                                )
                      ),
                      uiOutput(ns("grid_box_ui")),
                      box_caret(ns('3'),
                                title="Model parameters",
                                tip=tipright("Specify model-specific parameters that are not included in the tuning search"),
                                div(id=ns('box3_content'),
                                    uiOutput(ns("sl_model_params"))
                                )),

                      box_caret(ns('4'),
                                title="Validation",
                                tip=tipright("<p>Resampling method used to estimate the performance and choose the hyperparameters: random splits (e.g. cross-validation, bootstrap) or spatial, temporal and spatiotemporal blocks. Click the ? next to Method for details.</p>"),
                                div(id=ns('box4_content'),
                                    sl_validation$ui(ns("sl_validation"))
                                ))
               ),
               column(7,class='mp0',
                      uiOutput(ns("training_failed")),
                      uiOutput(ns("training_failed0")),
                      div(id=ns("use_wei"),
                          box_caret(ns("6"),
                                    title=inline(div(class="check_title",
                                                     checkboxInput(ns("wei_use"),span("Use weights",tipright("Use case weights")),F)
                                    )),
                                    div(style="padding: 10px",
                                        uiOutput(ns('panel_wei')),
                                    )
                          )),
                      box_caret(ns("5"),class="train_box box_deep",
                                title="Summary",
                                tip=tipright("<p>This panel provides a summary of the current selection of the model.</p><p>It serves as a quick reference for the user to review and confirm their chosen settings before running the analysis.</p>"),
                                div(style="padding: 10px",
                                    div(style="position: absolute; top: 0px;right: 0px; padding: 20px",uiOutput(ns('print_train'))),
                                    uiOutput(ns("validate_train")),
                                    uiOutput(ns('panel_green')),
                                )
                      ),

                      uiOutput(ns("current_tuning_ui"))
               )

        )


      )

    })

    output$tab1_out<-renderUI({

      NULL
    })
    sl_tuning$server('sl_tuning',vals)
    output$grid_box_ui<-renderUI({
      req(identical(vals$cur_caret_search,"custom-grid"))

      div(
        id=ns('grid_box'),
        box_caret(ns('2'),
                  div(id=ns('box2_content'),
                      sl_custom_grid$ui(ns("grid")),
                      uiOutput(ns("box2_output"))
                  ))
      )
    })
    custom_grid_started<-reactiveVal(FALSE)
    observeEvent(vals$cur_caret_search,{
      if(identical(vals$cur_caret_search,"custom-grid") && !isTRUE(custom_grid_started())){
        box_caret_server('2')
        sl_custom_grid$server("grid",vals)
        custom_grid_started(TRUE)
      }
    },ignoreInit = FALSE)
    sl_validation$server('sl_validation',vals)
    output$fsga_ui<-renderUI({
      req(identical(vals$cmodel,"rfGA"))
      fs$ui(ns("fsga"),help_id=ns("model_help"))
    })
    fs_started<-reactiveVal(FALSE)
    observeEvent(vals$cmodel,{
      if(identical(vals$cmodel,"rfGA") && !isTRUE(fs_started())){
        fs$server("fsga",vals)
        fs_started(TRUE)
      }
    },ignoreInit = FALSE)
    model_results_started<-reactiveVal(FALSE)
    observeEvent(list(input$tab,vals$update_tab_caret,vals$update_tab_results,vals$cur_caret_model),{
      if(!isTRUE(model_results_started()) &&
         (identical(input$tab,"tab2") ||
          identical(vals$update_tab_caret,"tab2") ||
          !is.null(vals$update_tab_results))){
        model_results$server("caret_results",vals)
        model_results_started(TRUE)
      }
    },ignoreInit = FALSE)
    model_predic_started<-reactiveVal(FALSE)
    observeEvent(list(input$tab,vals$update_tab_caret,vals$cur_caret_model),{
      if(!isTRUE(model_predic_started()) &&
         (identical(input$tab,"tab3") || identical(vals$update_tab_caret,"tab3"))){
        model_predic$server("caret_pred",vals)
        model_predic_started(TRUE)
      }
    },ignoreInit = FALSE)
    output$fsout<-renderUI({

      NULL
    })

    output$tab2_out<-renderUI({

      NULL
    })
    output$tab3_out<-renderUI({

      NULL
    })



    return(NULL)


  })



}
detach_package <- function(pkg) {

  pkg_name <- paste0("package:", pkg)

  if (pkg_name %in% search()) {
    tryCatch(
      {
        detach(pkg_name, unload = TRUE, character.only = TRUE)
      },
      error = function(e) {
        message("Erro ao desanexar ", pkg, ": ", conditionMessage(e))
      }
    )
  }
}
# Regression: the quantile groups of Y (Groups) only guide the allocation of the blocks to the
# folds. They are not classes, so the record table gives the number of training and test
# observations of each fold instead of the counts per group
cv_records_by_fold<-function(cv_list){
  if(is.null(cv_list)) return(cv_list)
  for(i in seq_along(cv_list)){
    rec<-cv_list[[i]]$records
    if(is.null(rec)) next
    tr<-grep("^train_",colnames(rec))
    te<-grep("^test_",colnames(rec))
    if(length(tr)&&length(te)){
      cv_list[[i]]$records<-data.frame(train=rowSums(rec[,tr,drop=FALSE]),test=rowSums(rec[,te,drop=FALSE]))
    }
  }
  cv_list
}
# warnings of the spatial blocks about classes without records (only meaningful for classification)
is_class_count_warning<-function(msg){
  grepl("class(es) with zero records",msg,fixed=TRUE)
}
fold_records_by_class<-function(records){
  length(grep("^test_",colnames(records)))>0
}
# record table plot: counts per class and test fold (classification) or training/test records per
# fold (regression)
plot_fold_records<-function(records){
  if(fold_records_by_class(records)){
    return(plot_test_fold_heatmap(records))
  }
  folds<-paste("Fold",seq_len(nrow(records)))
  df<-data.frame(fold=factor(rep(folds,2),levels=folds),
                 set=factor(rep(c("train","test"),each=nrow(records)),levels=c("test","train")),
                 n=c(records$train,records$test))
  ggplot2::ggplot(df,ggplot2::aes(x=fold,y=set,fill=n))+
    ggplot2::geom_tile(color="white",linewidth=0.6)+
    ggplot2::geom_text(ggplot2::aes(label=n),size=3.3)+
    ggplot2::scale_fill_gradient(low="#eef5fb",high="#6baed6",limits=c(0,NA),name="Records")+
    ggplot2::labs(x="Fold",y="",title="Training and test records per fold")+
    ggplot2::theme_classic()+
    ggplot2::theme(axis.text.x=ggplot2::element_text(angle=45,hjust=1),legend.position="right")
}
size_evaluation <- function(sf_dat,column = "y",autocor_column = NULL,k = 5,n_sizes = 5,size_min = NULL,size_max = NULL,range_multiplier = c(0.25, 1.25),min_blocks_per_fold = 2,selection = "random",iteration = 100,progress = FALSE,seed = 123, hexagon=T, repeats=1, regression=FALSE) {

  set.seed(seed)

  # ---------------------------------------------------------
  # 1) Check whether the sf object is in a projected CRS
  # ---------------------------------------------------------

  if (sf::st_is_longlat(sf_dat)) {
    stop(
      "The sf_dat object is in longitude/latitude coordinates. ",
      "Please transform it to a projected CRS in metres first, for example: sf::st_transform(sf_dat, 3857)."
    )
  }

  if (!column %in% names(sf_dat)) {
    stop("The column specified in 'column' does not exist in sf_dat.")
  }

  # ---------------------------------------------------------
  # 2) Define the column used to estimate spatial autocorrelation
  # ---------------------------------------------------------

  sf_work <- sf_dat

  if (is.null(autocor_column)) {

    autocor_column <- column

    if (!is.numeric(sf_work[[autocor_column]])) {
      autocor_column <- ".autocor_numeric"
      sf_work[[autocor_column]] <- as.numeric(as.factor(sf_work[[column]]))

      warning(
        "The variable '", column, "' is not numeric. ",
        "An artificial numeric version was created to estimate spatial autocorrelation. ",
        "This may be acceptable for exploratory diagnostics, but it is less defensible for nominal classes."
      )
    }
  }

  if (!autocor_column %in% names(sf_work)) {
    stop("The column specified in 'autocor_column' does not exist in sf_dat.")
  }

  # ---------------------------------------------------------
  # 3) Estimate spatial autocorrelation
  # ---------------------------------------------------------

  sac <- tryCatch(
    cv_spatial_autocor2(
      x = sf_work,
      column = autocor_column
    ),
    error = function(e) e
  )

  range_est <- NA_real_

  if (!inherits(sac, "error")) {
    if ("range_table" %in% names(sac)) {
      if ("range" %in% names(sac$range_table)) {
        range_est <- suppressWarnings(
          min(sac$range_table$range, na.rm = TRUE)
        )
      }
    }
  }

  if (!is.finite(range_est)) {
    range_est <- NA_real_
  }

  # ---------------------------------------------------------
  # 4) Calculate the spatial dimensions of the study area
  # ---------------------------------------------------------

  bb <- sf::st_bbox(sf_work)

  width_m  <- as.numeric(bb["xmax"] - bb["xmin"])
  height_m <- as.numeric(bb["ymax"] - bb["ymin"])

  short_side <- min(width_m, height_m)
  long_side  <- max(width_m, height_m)

  # Helper function to estimate the approximate number of blocks
  approx_n_blocks <- function(size) {
    ceiling(width_m / size) * ceiling(height_m / size)
  }

  # ---------------------------------------------------------
  # 5) Define the maximum block size compatible with k folds
  # ---------------------------------------------------------

  size_grid <- seq(
    from = short_side / 100,
    to = short_side,
    length.out = 1000
  )

  n_blocks_grid <- approx_n_blocks(size_grid)

  min_blocks_total <- k * min_blocks_per_fold

  possible_sizes <- size_grid[n_blocks_grid >= min_blocks_total]

  if (length(possible_sizes) == 0) {
    size_max_by_blocks <- short_side / sqrt(min_blocks_total)
  } else {
    size_max_by_blocks <- max(possible_sizes)
  }

  # ---------------------------------------------------------
  # 6) Define size_min and size_max automatically
  # ---------------------------------------------------------

  if (is.null(size_max)) {

    if (is.finite(range_est)) {
      size_max <- min(
        range_est * range_multiplier[2],
        size_max_by_blocks
      )
    } else {
      size_max <- size_max_by_blocks
    }
  }

  if (is.null(size_min)) {

    if (is.finite(range_est)) {
      size_min <- min(
        range_est * range_multiplier[1],
        size_max * 0.5
      )
    } else {
      size_min <- size_max * 0.25
    }

    size_min <- max(size_min, short_side / 100)
  }

  if (size_min >= size_max) {
    size_min <- size_max * 0.25
  }

  # ---------------------------------------------------------
  # 7) Create the sequence of block sizes to be tested
  # ---------------------------------------------------------

  sizes <- unique(round(seq(
    from = size_min,
    to = size_max,
    length.out = n_sizes
  )))

  # ---------------------------------------------------------
  # 8) Run blockCV for each block size
  # ---------------------------------------------------------

  results <- vector("list", length(sizes))
  cv_objects <- vector("list", length(sizes))
  cv_args<-list()
  withProgress(min=0,max=length(sizes),message="Running",{
    for (i in seq_along(sizes)) {

      incProgress(1,message=paste0("Running size ",i,"/",length(sizes)))
      s <- sizes[i]

      warnings_i <- character()

      set.seed(seed)
      cv_i <- tryCatch(
        withCallingHandlers(
          cv_spatial2(
            x = sf_work,
            k = k,
            column = column,
            size = s,
            selection = selection,
            iteration = iteration,
            progress = progress,
            hexagon=hexagon
          ),
          warning = function(w) {
            # regression: the groups of Y are not classes, their absence is not checked
            if(!(isTRUE(regression)&&is_class_count_warning(conditionMessage(w)))){
              warnings_i <<- c(warnings_i, conditionMessage(w))
            }
            invokeRestart("muffleWarning")
          }
        ),
        error = function(e) e
      )

      if (inherits(cv_i, "error")) {

        results[[i]] <- data.frame(
          size_m = s,
          size_km = s / 1000,
          approx_n_blocks = approx_n_blocks(s),
          worked = FALSE,
          warning = NA_character_,
          error = cv_i$message,
          min_n_test = NA_integer_,
          max_n_test = NA_integer_,
          mean_n_test = NA_real_,
          sd_n_test = NA_real_,
          folds_with_absent_classes = NA_integer_,
          total_absent_class_cells = NA_integer_,
          min_n_test_class = NA_integer_,
          stringsAsFactors = FALSE
        )

        cv_objects[[i]] <- NULL

      } else {

        diag_i <- evaluate_fold_classes(
          sf_dat = sf_work,
          re = cv_i,
          column = column
        )

        results[[i]] <- data.frame(
          size_m = s,
          size_km = s / 1000,
          approx_n_blocks = approx_n_blocks(s),
          worked = TRUE,
          warning = ifelse(
            length(warnings_i) == 0,
            NA_character_,
            paste(unique(warnings_i), collapse = " | ")
          ),
          error = NA_character_,
          min_n_test = min(diag_i$n_test),
          max_n_test = max(diag_i$n_test),
          mean_n_test = mean(diag_i$n_test),
          sd_n_test = stats::sd(diag_i$n_test),
          folds_with_absent_classes = sum(diag_i$n_classes_absent_test > 0),
          total_absent_class_cells = sum(diag_i$n_classes_absent_test),
          min_n_test_class = min(diag_i$min_n_test_class),
          stringsAsFactors = FALSE
        )

        cv_objects[[i]] <- cv_i
      }

      cv_args[[i]]<-list(
        size = s,
        selection = selection,
        iteration = iteration,
        seed=seed,
        hexagon=hexagon
      )
    }
  })


  summary <- do.call(rbind, results)
  if(isTRUE(regression)){
    summary<-summary[,setdiff(colnames(summary),c("folds_with_absent_classes","total_absent_class_cells","min_n_test_class")),drop=FALSE]
  }

  names(cv_objects) <- paste0(sizes / 1000, "_km")
  {
    # ---------------------------------------------------------
    # Select the best block size
    # ---------------------------------------------------------

    worked_rows <- which(summary$worked)

    wars<-NULL
    err<-NULL
    if (length(worked_rows) == 0) {

      err<-c(
        "Failed: No block size worked."
      )

      out <- list()
      attr(out,"err")<-err


      return(out)
    }

    valid_rows <- worked_rows[is.na(summary$warning[worked_rows])]

    if (length(valid_rows) > 0) {

      # Preferred case: no warnings, choose the largest block size
      candidate_rows <- valid_rows

      best_row <- candidate_rows[
        which.max(summary$size_m[candidate_rows])
      ]

    } else {

      # Fallback case: all working sizes generated warnings.
      # Choose the option with the fewest absent class cells.
      candidate_rows <- worked_rows

      if(isTRUE(regression)){
        ord <- order(
          -summary$size_m[candidate_rows],
          summary$sd_n_test[candidate_rows],
          na.last = TRUE
        )
        wars<-c(
          "All working block sizes generated warnings (see the table). ",
          "The largest block size was selected."
        )
      } else{
        ord <- order(
          summary$total_absent_class_cells[candidate_rows],
          summary$folds_with_absent_classes[candidate_rows],
          -summary$size_m[candidate_rows],
          summary$sd_n_test[candidate_rows],
          na.last = TRUE
        )
        wars<-c(
          "All working block sizes generated warnings related to absent classes. ",
          "The selected block size minimizes the number of absent class cells, ",
          "then the number of affected folds, and then maximizes block size."
        )
      }

      best_row <- candidate_rows[ord[1]]
    }

    best_result <- cv_args[[best_row]]
    best_cv <- cv_objects[[best_row]]
  }


  best_cv_list <- withCallingHandlers(create_repeated_spatial_cv(
    sf_dat = sf_work,
    column = column,
    best_cv = best_cv,
    size = best_result$size,
    k = k,
    repeats = repeats,
    selection = selection,
    iteration = iteration,
    hexagon = hexagon,
    progress = progress,
    seed = seed
  ),warning=function(w){
    if(isTRUE(regression)&&is_class_count_warning(conditionMessage(w))) invokeRestart("muffleWarning")
  })
  if(isTRUE(regression)){
    cv_objects<-cv_records_by_fold(cv_objects)
    best_cv<-cv_objects[[best_row]]
    best_cv_list<-cv_records_by_fold(best_cv_list)
  }

  out <- list(
    summary = summary,
    cv_objects = cv_objects,
    autocorrelation = sac,
    range_est_m = range_est,
    range_est_km = range_est / 1000,
    tested_sizes_m = sizes,
    tested_sizes_km = sizes / 1000,
    extent = data.frame(
      width_m = width_m,
      height_m = height_m,
      short_side_m = short_side,
      long_side_m = long_side
    ),
    best_result = best_result,
    best_cv = best_cv,
    best_cv_list = best_cv_list,
    best_row = best_row,
    repeats = repeats,
    seed = if(is.null(seed)) NA else seed
  )

  # ---------------------------------------------------------
  # 9) Return the best valid cv_spatial object
  # ---------------------------------------------------------


  return(out)
}
