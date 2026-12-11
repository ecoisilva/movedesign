#' tab_meta UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList
mod_tab_meta_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      
      # Introduction: -----------------------------------------------------
      
      div(class = "col-xs-12 col-sm-12 col-md-12 col-lg-12",
          
          shinydashboardPlus::box(
            title = span("Meta-analyses:", class = "ttl-tab"),
            icon = fontawesome::fa(name = "layer-group",
                                   height = "21px",
                                   margin_left = "14px",
                                   margin_right = "8px",
                                   fill = "var(--sea-dark)"),
            id = ns("meta_intro"),
            width = NULL,
            solidHeader = FALSE, headerBorder = FALSE,
            collapsible = TRUE, closable = FALSE,
            
            column(
              align = "center", width = 12,
              p(style = "max-width: 1000px;",
                
                "The main goal in this tab is to conduct",
                "population-level inference of key metrics, where",
                "multiple individual estimates are treated as samples",
                "from a broader population. This is crucial to evaluate",
                wrap_none(span("changes over time", 
                               class = "cl-jgl"), ","),
                span("space", class = "cl-jgl"), "or",
                span("covariates", class = "cl-jgl"), "(e.g.",
                "habitat quality or fragmentation) and for",
                "comparative analyses of",
                wrap_none(span("species averages", 
                               class = "cl-jgl"), ".")),
              
              p(style = "text-align: center;",
                "If population-level inferences are your goal,", br(), 
                "then click the", icon("paper-plane", class = "cl-mdn"),
                wrap_none(span("Run meta-analyses", class = "cl-mdn")),
                "button."),
              
              splitLayout(
                cellWidths = c("38px", "1%", "200px"),
                cellArgs = list(style = 'align: center;'),
                
                shiny::actionButton(
                  inputId = ns("metaHelp_method"),
                  label = NULL,
                  width = "100%",
                  icon = icon("circle-question"),
                  class = "btn-warning"),
                br(),
                shiny::actionButton(
                  inputId = ns("run_meta"),
                  label = "Run meta-analyses",
                  icon =  icon("paper-plane"),
                  width = "100%",
                  class = "btn-primary")
              ),
              
              br(),
              shinyWidgets::radioGroupButtons(
                inputId = ns("metaOutput_target"),
                width = "260px",
                label = "Show outputs for:",
                choices = c(
                  "Home range" = "hr",
                  "Speed & distance" = "ctsd"),
                selected = "hr",
                checkIcon = list(yes = icon("circle-check")),
                direction = "vertical",
                justified = TRUE),
              br()
              
            ) # end of column (for text)
            
          ) # end of box // meta_intro
      ), # end of div (top row)
      
      # [left column] -----------------------------------------------------
      
      div(class = "col-xs-12 col-sm-4 col-md-3 col-lg-2",
          
          ## Number of simulations: ---------------------------------------
          
          shinydashboardPlus::box(
            title = tagList(
              icon("bolt", class = "cl-jgl"),
              span("Population:", class = "ttl-box cl-jgl")),
            id = ns("metaBox_simulations"),
            width = NULL,
            solidHeader = FALSE,
            collapsible = FALSE,
            
            p(style = "text-align: right !important;",
              HTML("&nbsp;"), "Number of tags (total):") %>%
              tagAppendAttributes(class = 'label_split'),
            
            fluidRow(
              column(width = 12,
                     verbatimTextOutput(outputId = ns("nsims_total"))
              )), p(style = "padding: 0px;"),
            
            div(id = ns("txt_hr_ratio_label"),
                p(style = "text-align: right !important;",
                  HTML("&nbsp;"), "Home range ratio:") %>%
                  tagAppendAttributes(class = 'label_split')),
            fluidRow(
              column(width = 12,
                     verbatimTextOutput(outputId = ns("txt_hr_ratio"))
              )),
            
            br(),
            div(id = ns("txt_sd_ratio_label"),
                p(style = "text-align: right !important;",
                  HTML("&nbsp;"), "Speed ratio:") %>%
                  tagAppendAttributes(class = 'label_split')),
            fluidRow(
              column(width = 12,
                     verbatimTextOutput(outputId = ns("txt_sd_ratio"))
              ))
            
          ), # end of box // hrBox_sizes
          
          # Error: --------------------------------------------------------
          
          shinydashboardPlus::box(
            title = span("Mean home range:", class = "ttl-box"),
            id = ns("metaBox_err_hr"),
            status = "info",
            width = NULL,
            solidHeader = FALSE,
            collapsible = TRUE,
            
            mod_blocks_ui(ns("metaBlock_hr")),
            uiOutput(ns("metaBlock_hr_ratio"))
            
          ), # end of box // metaBox_err_hr
          
          shinydashboardPlus::box(
            title = span("Mean speed:", class = "ttl-box"),
            id = ns("metaBox_err_speed"),
            status = "info",
            width = NULL,
            solidHeader = FALSE,
            collapsible = TRUE,
            
            mod_blocks_ui(ns("metaBlock_speed")),
            uiOutput(ns("metaBlock_speed_ratio"))
            
          ) # end of box // metaBox_err_speed
          
      ), # end of div (left column)
      
      # [right column] ----------------------------------------------------
      
      div(class = "col-xs-12 col-sm-8 col-md-9 col-lg-10",
          
          # Outputs: ------------------------------------------------------
          
          shinydashboardPlus::box(
            title = span("Outputs:", class = "ttl-box"),
            id = ns("metaBox_outputs"),
            width = NULL,
            solidHeader = FALSE,
            collapsible = TRUE,
            
            p(style = "margin-top: 10px;"),
            tabsetPanel(
              id = ns("metaTabs_outputs"),
              
              tabPanel(
                value = ns("metaPanel_all"),
                title = tagList(
                  icon("paw", class = "cl-sea"),
                  span("Dataset", class = "ttl-panel")
                ),
                
                div(class = "col-xs-12 col-sm-12 col-md-12 col-lg-5",
                    reactable::reactableOutput(ns("metaTable_all")),
                    uiOutput(ns("metaUI_legend_all"))),
                
                div(class = "col-xs-12 col-sm-12 col-md-12 col-lg-7",
                    fluidRow(column(
                      width = 12,
                      
                      ggiraph::girafeOutput(
                        outputId = ns("metaPlot_all"),
                        width = "100%", height = "100%")
                      
                    ))) # end of column, fluidRow, div
              ), # end of panels (1 out of 2)
              
              tabPanel(
                value = ns("metaPanel_groups"),
                title = tagList(
                  icon("object-ungroup", class = "cl-jgl"),
                  span("Group level", class = "ttl-panel cl-jgl")
                ),
                
                p(style = "margin-top: 10px;"),
                div(class = "col-xs-12 col-sm-12 col-md-12 col-lg-5",
                    shiny::selectizeInput(
                      inputId = ns("metaInput_mod"),
                      label = "Type:",
                      choices = "",
                      selected = NULL,
                      multiple = FALSE,
                      options = list(
                        onInitialize = 
                          I('function() { this.setValue(""); }'))),
                    reactable::reactableOutput(ns("metaTable_groups")),
                    uiOutput(ns("metaUI_legend"))
                ),
                
                div(class = "col-xs-12 col-sm-12 col-md-12 col-lg-7",
                    ggiraph::girafeOutput(
                      outputId = ns("metaPlot_groups"),
                      width = "100%", height = "100%")),
                
              ) # end of panels (1 out of 2)
            ), # end of tabs
            
            footer = uiOutput("metaUI_outputs_footer")
            
          ), # end of box // metaBox_viz
          
          # Table: --------------------------------------------------------
          
          shinydashboardPlus::box(
            title = span("Optimal number of tracked individuals:",
                         class = "ttl-box"),
            id = ns("metaBox_summary"),
            width = NULL,
            solidHeader = FALSE,
            
            p(style = "margin-top: 10px;"),
            div(class = "col-xs-12 col-sm-12 col-md-12 col-lg-6",
                mod_viz_meta_ui("viz_meta_1"),
                uiOutput(ns("metaUI_legend_intervals"))),
            
            div(class = "col-xs-12 col-sm-12 col-md-12 col-lg-6",
                reactable::reactableOutput(
                  ns("metaTable_m_optimal")),
                p(style = "margin-top: 30px;"),
                uiOutput(ns("metaUI_legend_dev_failed"))
                # div(class = "sims-irs",
                #     shinyWidgets::sliderTextInput(
                #       inputId = ns("meta_nresample"),
                #       label = "Show resample up to:",
                #       choices = seq(1, 100, by = 1)))
                # div(class = "sims-irs",
                #     shinyWidgets::sliderTextInput(
                #       inputId = ns("meta_nreplicate"),
                #       label = "Show replicate up to:",
                #       choices = seq(1, 100, by = 1)))
            ),
            
            footer = uiOutput(ns("metaUI_summary_footer"))
            
          ), # end of box // metaBox_summary
          
          # Optimal population sample size: -------------------------------
          
          shinydashboardPlus::box(
            title = span("Minimum population sample size:",
                         class = "ttl-box"),
            id = ns("metaBox_optimal"),
            width = NULL,
            solidHeader = FALSE,
            
            p(style = "margin-top: 10px;"),
            uiOutput(ns("metaUI_optimal")),
            
            footer = uiOutput(ns("metaUI_optimal_footer"))
            
          ) # end of box // metaBox_optimal
          
      ) # end of column (right)
      
    ), # end of fluidRow
    
    # MODALS: -------------------------------------------------------------
    
    NULL
    
  ) # end of tagList
}

#' tab_meta Server Functions
#'
#' @noRd 
mod_tab_meta_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    pal <- load_pal()
    
    # MAIN REACTIVE VALUES ------------------------------------------------
    
    rv$meta <- reactiveValues(n_resample = 1)
    
    # Run meta-analyses multiple ways:
    
    observe({
      rv$run_meta <- input$run_meta
    }) %>% bindEvent(input$run_meta)
    
    observe({
      rv$run_meta_replicate <- input$run_meta_replicate
    }) %>% bindEvent(input$run_meta_replicate)
    
    to_run_meta <- reactive({
      list(input$run_meta, input$run_meta_replicate)
    })
    
    ## Switch if both research targets are available: ---------------------
    
    observe({
      if (length(rv$which_question) == 2) {
        req(input$metaOutput_target)
        rv$set_analysis <- input$metaOutput_target
      }
      
    }) %>% # end of observe,
      bindEvent(list(rv$which_question,
                     input$metaOutput_target,
                     input$run_meta))
    
    observe({
      req(rv$active_tab == 'meta', rv$which_m)
      
      if (rv$which_m == "get_all")
        rv$set_analysis <- rv$set_target
      
    }) # end of observe
    
    ## Update number of resamples: ----------------------------------------
    
    n_resamples_debounced <- reactive({
      req(!is.null(input$n_resamples))
      input$n_resamples
    }) %>%
      debounce(250)
    
    observe({
      req(rv$active_tab == 'meta')
      req(!is.null(rv$grouped), rv$set_analysis)
      
      input <- list()
      
      if (rv$set_analysis == "hr") {
        req(rv$akdeList)
        input[[1]] <- rv$akdeList
        input[[1]][sapply(input[[1]], is.null)] <- NULL
      }
      
      if (rv$set_analysis == "ctsd") {
        req(rv$ctsdList)
        input[[1]] <- rv$ctsdList[
          !.check_for_inf_speed(rv$ctsdList)]
        
        input[[1]][sapply(input[[1]], is.null)] <- NULL
      }
      
      names(input) <- "All"
      
      m_seq <- NULL
      m_seq <- .get_sequence(input[["All"]],
                             grouped = rv$grouped,
                             .step = 2,
                             .max_m = NULL,
                             .automate_seq = FALSE)
      
      max_m <- max(m_seq)
      combinations_df <- data.frame(
        m = m_seq,
        n_combinations = choose(max_m, m_seq))
      
      max_combinations <- max(
        combinations_df$n_combinations, na.rm = TRUE)
      
      if (n_resamples_debounced() > max_combinations) {
        
        warning(paste0(
          "n_resamples = ", n_resamples_debounced(),
          " exceeds the maximum number of unique combinations",
          if (rv$grouped) " per group." else ".",
          " Only ", max(combinations_df$n_combinations),
          " unique combinations will be drawn."
        ), call. = FALSE)
        
        shinyWidgets::updateAutonumericInput(
          session = session,
          inputId = "n_resamples",
          label = NULL,
          value = max_combinations,
          options = list(
            currencySymbol = " resamples(s)",
            currencySymbolPlacement = "s",
            decimalPlaces = 0,
            minimumValue = 1,
            maximumValue = max_combinations,
            wheelStep = 5))
        
        rv$n_resamples <- max_combinations
        
      } else {
        
        rv$n_resamples <- n_resamples_debounced()
        
      }
      
    }) %>% # end of observe,
      bindEvent(n_resamples_debounced())
    
    # observe({
    #   req(rv$active_tab == 'meta')
    #   req(rv$simList)
    #   
    #   shinyWidgets::updateAutonumericInput(
    #     session = session,
    #     inputId = "n_resamples",
    #     value = 0,
    #     minimumValue = 1,
    #     maximumValue = choose(length(rv$simList), 2))
    # 
    # }) %>% # end of observe,
    #   bindEvent(rv$simList)
    
    ## Update number of replicates: ---------------------------------------
    
    n_replicates_debounced <- reactive({
      req(!is.null(input$n_replicates))
      input$n_replicates
    }) %>%
      debounce(250)
    
    observe({
      req(rv$active_tab == 'meta')
      req(!is.null(rv$grouped), rv$set_analysis)
      rv$n_replicates <- n_replicates_debounced()
      
    }) %>% # end of observe,
      bindEvent(n_replicates_debounced())
    
    # DYNAMIC UI ELEMENTS -------------------------------------------------
    ## Hide elements at the start: ----------------------------------------
    
    shinyjs::hide(id = "metaBox_outputs")
    shinyjs::hide(id = "metaBox_optimal")
    
    observe({
      req(rv$active_tab == 'meta', rv$which_m)
      
      if (rv$is_meta) {
        
        if (rv$which_m != "set_m") {
          if (rv$which_m == "get_m") shinyjs::disable("run_meta")
          
          if ("hr" %in% rv$set_target) {
            shinyjs::hide(id = "metaBox_err_speed")
          }
          
          if ("ctsd" %in% rv$set_target) {
            shinyjs::hide(id = "metaBox_err_hr")
          }
        }
        
      } else {
        
        shinyjs::hide(id = "txt_ratio")
        
        boxnames <- c("simulations",
                      "outputs",
                      "summary",
                      "err_hr",
                      "err_speed")
        
        for (i in 1:length(boxnames)) {
          shinyjs::show(id = paste0("metaBox_", boxnames[i]))
        }
      }
      
    }) %>% # end of observe,
      bindEvent(list(rv$is_meta, rv$active_tab))
    
    ## Update ratio text based on workflow: -------------------------------
    
    observe({
      req(rv$active_tab == 'meta')
      req(rv$which_meta, rv$which_question)
      
      shinyjs::hide(id = "txt_hr_ratio")
      shinyjs::hide(id = "txt_hr_ratio_label")
      shinyjs::hide(id = "txt_sd_ratio")
      shinyjs::hide(id = "txt_sd_ratio_label")
      
      if ("compare" %in% rv$which_meta) {
        if ("Home range" %in% rv$which_question) {
          shinyjs::show(id = "txt_hr_ratio")
          shinyjs::show(id = "txt_hr_ratio_label")
        } 
        
        if ("Speed & distance" %in% rv$which_question) {
          shinyjs::show(id = "txt_sd_ratio")
          shinyjs::show(id = "txt_sd_ratio_label")
        }
      }
      
    }) # end of observe
    
    ## Update based on outputs: -------------------------------------------
    
    observe({
      req(rv$is_valid)
      
      if (rv$is_valid)
        shinyjs::show(id = "metaBox_simulations")
      else shinyjs::hide(id = "metaBox_simulations")
      
    }) # end of observe
    
    observe({
      req(rv$grouped)
      req(rv$metaList_groups[[3]], rv$set_analysis)
      
      out <- rv$metaList_groups[[2]][[rv$set_analysis]]$mods
      req(length(out) == 4)
      
      mod_choices <- as.list(names(out))
      names(mod_choices) <- c("Variation in Sub-population A",
                              "Variation in Sub-population B",
                              "Variation in Joint population",
                              "Joint versus sub-populations")
      
      shiny::updateSelectizeInput(
        session,
        inputId = "metaInput_mod",
        label = "Outputs to show:",
        choices = mod_choices,
        selected = mod_choices[[1]])
      
    }) # end of observe
    
    observe({
      hideTab(inputId = "metaTabs_outputs",
              target = ns("metaPanel_groups"))
      req(rv$metaList_groups)
      if (rv$metaList_groups[[3]])
        showTab(inputId = "metaTabs_outputs",
                target = ns("metaPanel_groups"))
      
    }) # end of observe
    
    output$nsims_total <- renderText({
      req(rv$which_m)
      
      if (rv$which_m == "get_all") {
        req(rv$n_units)
        return(paste(rv$n_units, "tags"))
      } else if (rv$which_m == "get_m") {
        req(length(rv$simList), rv$n_replicates, rv$n_tags)
        return(paste(rv$n_tags, "tags"))
      } else {
        return(length(rv$simList %||% 0))
      }
      
    }) # end of renderText, "nsims_total"
    
    ## Render new text (for effect size): ---------------------------------
    
    output$txt_hr_ratio <- renderText({
      req("compare" %in% rv$which_meta, rv$metaList_groups[[2]])
      
      out_txt <- NULL
      var <- "home range area"
      diff <- c("smaller", "larger")
      
      meta <- rv$metaList_groups[[2]][["hr"]]
      req(meta)
      ratio <- round(.get_ratios(meta)$est, 1)
      ratio
      
      if (ratio == 1) out_txt <- paste0(
        "Group A's ", var, " is equal to Group B's.")
      else if (ratio < 1) out_txt <- paste0(
        "Group A's ", var, " is ",
        round(abs(100 - ratio * 100), 1),
        "% ", diff[1], " than Group B's.")
      else if (ratio > 1) out_txt <- paste0(
        "Group A's ", var, " area is ",
        round(abs(100 - ratio * 100), 1),
        "% ", diff[2], " than Group B's.")
      
      return(out_txt)
      
    }) # end of renderText, "txt_hr_ratio"
    
    output$txt_sd_ratio <- renderText({
      req("compare" %in% rv$which_meta, rv$metaList_groups[[2]])
      
      out_txt <- NULL
      var <- "speed"
      diff <- c("slower", "faster")
      
      meta <- rv$metaList_groups[[2]][["ctsd"]]
      req(meta)
      ratio <- round(.get_ratios(meta)$est, 1)
      ratio
      
      if (ratio == 1) out_txt <- paste0(
        "Group A's ", var, " is equal to Group B's.")
      else if (ratio < 1) out_txt <- paste0(
        "Group A's ", var, " is ",
        round(abs(100 - ratio * 100), 1),
        "% ", diff[1], " than Group B's.")
      else if (ratio > 1) out_txt <- paste0(
        "Group A's ", var, " area is ",
        round(abs(100 - ratio * 100), 1),
        "% ", diff[2], " than Group B's.")
      
      return(out_txt)
      
    }) # end of renderText, "txt_sd_ratio"
    
    ## Show/update resampled outputs: -------------------------------------
    
    observe({
      req(rv$active_tab == 'meta')
      
      if (is.null(rv$meta_tbl_resample))
        shinyjs::hide(id = "meta_nresample")
      else shinyjs::show(id = "meta_nresample")
      
    }) # end of observe
    
    observe({
      req(rv$active_tab == 'meta',
          rv$meta_tbl_resample)
      
      rv$meta_nresample <- max(rv$meta_tbl_resample$sample)
      
      if (rv$meta_nresample <= 1) {
        shinyjs::hide(id = "meta_nresample")
      } else {
        shinyjs::show(id = "meta_nresample")
        div(class = "sims-irs",
            shinyWidgets::updateSliderTextInput(
              session = session,
              inputId = "meta_nresample",
              label = "Show resamples up to:",
              choices = seq(1, rv$meta_nresample, by = 1),
              selected = rv$meta_nresample))
      }
      
    }) %>% # end of observer,
      bindEvent(rv$meta_tbl_resample)
    
    observe({
      rv$meta_nresample <- input$meta_nresample
    }) %>% bindEvent(input$meta_nresample)
    
    ## Show/update replicate outputs: -------------------------------------
    
    observe({
      req(rv$active_tab == 'meta')
      
      if (is.null(rv$meta_tbl_replicates))
        shinyjs::hide(id = "meta_nreplicate")
      else shinyjs::show(id = "meta_nreplicate")
      
    }) # end of observe
    
    observe({
      req(rv$active_tab == 'meta',
          rv$meta_tbl_replicates)
      
      rv$meta_nreplicate <- max(rv$meta_tbl_replicates$replicate)
      
      if (rv$meta_nreplicate <= 1) {
        shinyjs::hide(id = "meta_nreplicate")
      } else {
        shinyjs::show(id = "meta_nreplicate")
        div(class = "sims-irs",
            shinyWidgets::updateSliderTextInput(
              session = session,
              inputId = "meta_nreplicate",
              label = "Show replicates up to:",
              choices = seq(1, rv$meta_nreplicate, by = 1),
              selected = rv$meta_nreplicate))
      }
      
    }) %>% # end of observer,
      bindEvent(rv$meta_tbl_replicates)
    
    observe({
      rv$meta_nreplicate <- input$meta_nreplicate
    }) %>% bindEvent(input$meta_nreplicate)
    
    ## Add notes explaining table outputs: --------------------------------
    
    output$metaUI_legend_all <- renderUI({
      req(rv$grouped, rv$metaList, rv$set_analysis,
          rv$metaList)
      req(!is.na(rv$grouped))
      
      out <- rv$metaList[[rv$set_analysis]]
      req(out)
      is_subpop_detected <- out$logs$subpop_detected
      
      txt <- txt_evidence <- NULL
      col_subpop <- ifelse(is_subpop_detected, "cl-sea-d", "cl-dgr")
      
      txt_match <- "correctly"
      if (rv$grouped) {
        
        meta_truth <- rv$metaList_groups[[1]][[rv$set_analysis]]
        is_subpop <- meta_truth$logs$subpop_detected
        
        if (is_subpop == is_subpop_detected) {
          txt_match <- "correctly"
          col_subpop <- "cl-sea"
        } else {
          txt_match <- "incorrectly"
          col_subpop <- "cl-dgr"
        }
        
        if (is_subpop) {
          txt_evidence <- span(
            span(ifelse(
              meta_truth$mods$subpop_detected[[2,2]] > 2,
              "strong", "weak"), "evidence", class = col_subpop),
            "of sub-populations.")
          
        } else {
          txt_evidence <- span(
            span("no evidence", class = col_subpop),
            "of sub-populations",
            ifelse(meta_truth$mods$subpop_detected[[2,2]] < 2, 
                   "(though with \u0394AICc \uFF1C 2).",
                   "(\u0394AICc \uFF1E 2)."))
        }
        
        txt <- span(
          style = paste("font-size: 14px;",
                        "font-family: var(--monosans);"),
          "The initial dataset from the",
          shiny::icon("paw", class = "cl-sea"),
          span("Species", class = "cl-sea"), "tab had",
          txt_evidence)
        
      } else {
        # txt_method <- span(
        #   "Model selection is performed between the \u03C7\u00B2-IG",
        #   "population model (with population mean and variance) and",
        #   "the Dirac-\u03B4 population model (population mean only).")
      }
      
      if (rv$grouped && is_subpop_detected) {
        txt_subpop <- tagList(span(
          "In the simulated dataset, sub-populations were", 
          span(txt_match, class = col_subpop),
          "detected."))
      } else if (!rv$grouped && !is_subpop_detected) {
        txt_subpop <- tagList(span(
          "In the simulated dataset, a single population was", 
          span(txt_match, class = col_subpop),
          "detected. No evidence of sub-populations in the",
          "current dataset."))
      } else if (rv$grouped && !is_subpop_detected) {
        txt_subpop <- tagList(span(
          "In the simulated dataset, sub-populations were", 
          wrap_none(span("not detected", class = col_subpop), ".")))
      } else if (!rv$grouped && is_subpop_detected) {
        txt_subpop <- tagList(span(
          "In the simulated dataset, sub-populations were", 
          wrap_none(span("detected", class = col_subpop), ".")))
        # "even though simulations were based on",
        # "a single set of parameters."))
      }
      
      ui <- tagList(
        p(style = "margin-top: 35px;"),
        span(class = "notes-block",
             style = "text-align: justify !important;",
             
             fontawesome::fa("circle-exclamation", fill = pal$dgr),
             span("Note:", class = "cl-dgr"),
             # txt_method, br(),
             txt, txt_subpop
        ))
      
      return(ui)
      
    }) # end of renderUI, "metaUI_legend_all"
    
    output$metaUI_legend <- renderUI({
      req(rv$metaList_groups[[3]])
      
      ui <- tagList(
        p(style = "margin-top: 35px;"),
        span(class = "notes-block",
             style = "text-align: justify !important;",
             
             fontawesome::fa("circle-exclamation", fill = pal$dgr),
             span("Note:", class = "cl-dgr"),
             "Model selection is performed between the \u03C7\u00B2-IG",
             "population model (with population mean and variance) and",
             "the Dirac-\u03B4 population model (population mean only)."
        ))
      
      return(ui)
      
    }) # end of renderUI, "metaUI_legend"
    
    output$metaUI_legend_intervals <- renderUI({
      req(rv$is_meta, rv$error_threshold)
      req(rv$meta_tbl_replicates)
      
      txt_type <- "resamples"
      if (!is.null(rv$n_replicates)) txt_type <- "replicates"
      
      ui <- tagList(
        p(style = "margin-top: 20px;"),
        span(class = "notes-block",
             style = "text-align: justify !important;",
             
             fontawesome::fa("circle-exclamation", fill = pal$dgr),
             span("Note:", class = "cl-dgr"),
             
             "Each grey point is one of the", txt_type,
             wrap_none("drawn at that ",
                       span("population", class = "cl-jgl"),
                       " sample size, and the colored point is",
                       " their mean."),
             
             "The", span("narrow bar", class = "cl-sea-d"),
             "is the 95% confidence interval: how precisely these",
             wrap_none(txt_type, " pin down that mean."),
             
             "The", span("wide bar", class = "cl-sea"),
             "is the 95% prediction interval: where a single new",
             "study of that size would be expected to land.",
             
             # "The verdict is read off the wide bar, since a design",
             # "is run once rather than averaged, so a mean inside",
             # "the threshold with a wide bar reaching outside it is",
             # wrap_none(span("accurate", class = "cl-sea-d"),
             #           " but not ",
             #           span("precise", class = "cl-dgr"), ".")
        ))
      
      return(ui)
      
    }) # end of renderUI, "metaUI_legend_intervals"
    
    output$metaUI_legend_dev_failed <- renderUI({
      req(any(rv$dev_failed))
      
      n_failed <- sum(rv$dev_failed, na.rm = TRUE)
      
      ui <- tagList(
        p(style = "margin-top: 35px;"),
        span(class = "notes-block",
             style = "text-align: justify !important;",
             
             fontawesome::fa("circle-exclamation", fill = pal$dgr),
             span("Note:", class = "cl-dgr"),
             "Out of", length(rv$simList), "tags,", n_failed,
             "failed before reaching the set maximum",
             "sampling duration.", p()
        ))
      
      return(ui)
      
    }) # end of renderUI, "metaUI_legend_dev_failed"
    
    ## Render footer for outputs box: -------------------------------------
    
    output$metaUI_outputs_footer <- renderUI({
      req(rv$is_meta, rv$which_m)
      
      if (rv$which_m == "get_m") {
        
        return(tagList(
          column(
            width = 12,
            style = "max-width: 250px; float: right;",
            
            splitLayout(
              cellWidths = c("20%", "1%", "79%"),
              cellArgs = list(style = "align: center;"),
              
              shiny::actionButton(
                inputId = ns("metaHelp_bias"),
                label = NULL,
                width = "100%",
                icon = icon("circle-question"),
                class = "btn-warning"),
              br(),
              shiny::actionButton(
                inputId = ns("add_meta_table"),
                label = span("Show", span("table", class = "cl-sea")),
                icon = icon("eye"),
                width = "100%")
              
            ))) # end of tagList
        ) # end of return
        
      } else {
        return(NULL)
      }
      
    }) # end of renderUI, "metaUI_outputs_footer"
    
    
    output$metaUI_summary_footer <- renderUI({
      req(rv$is_meta, rv$which_m)
      
      if (rv$which_m %in% c("get_all", "get_m")) {
        return(NULL)
        
      } else {
        return(column(
          width = 12,
          style = "max-width: 390px; float: right;",
          
          splitLayout(
            cellWidths = c("20%", "1%",
                           "41.5%", "1%",
                           "38.5%"),
            cellArgs = list(style = "align: center;"),
            
            shiny::actionButton(
              inputId = ns("metaHelp_replicate"),
              label = NULL,
              width = "100%",
              icon = icon("circle-question"),
              class = "btn-warning"),
            br(),
            
            shiny::actionButton(
              inputId = ns("run_meta_replicate"),
              label = span("Replicate"),
              icon =  icon("wand-sparkles"),
              width = "100%",
              class = "btn-sims"),
            br(),
            
            shinyWidgets::autonumericInput(
              inputId = ns("n_replicates"),
              label = NULL,
              currencySymbol = " replicate(s)",
              currencySymbolPlacement = "s",
              decimalPlaces = 0,
              minimumValue = 5,
              maximumValue = 1000,
              value = 5,
              wheelStep = 1))))
      }
      
    }) # end of renderUI, "metaUI_summary_footer"
    
    ## Render contents and footer for optimal m box: ----------------------
    
    meta_verdict <- reactive({
      req(rv$set_analysis, rv$error_threshold)
      
      tbl <- rv$meta_tbl_replicates
      if (is.null(tbl) || !nrow(tbl)) return(NULL)
      
      tbl <- tbl[tbl$type == rv$set_analysis &
                   tbl$group == "All", , drop = FALSE]
      if (!nrow(tbl)) return(NULL)
      
      m_at <- suppressWarnings(max(tbl$m, na.rm = TRUE))
      if (!is.finite(m_at)) return(NULL)
      
      x <- tbl[tbl$m == m_at, , drop = FALSE]$error
      
      diag <- .md_diagnostics(
        x,
        error_threshold = rv$error_threshold,
        precision_width = 2 * rv$error_threshold,
        n_min = 5,
        m = m_at)
      
      return(.md_verdict(diag))
      
    }) # end of reactive, meta_verdict()
    
    meta_n_rep <- reactive({
      
      tbl <- rv$meta_tbl_replicates
      if (is.null(tbl) || !nrow(tbl)) return(0L)
      
      n <- suppressWarnings(
        max(tbl$replicate[tbl$type == rv$set_analysis],
            na.rm = TRUE))
      
      if (!is.finite(n)) return(0L)
      return(as.integer(n))
      
    }) # end of reactive, meta_n_rep()
    
    # With a sufficient number of individuals and replicates:
    
    observe({
      req(rv$active_tab == 'meta')
      
      n_rep_min <- 10
      if (identical(meta_verdict(), "sufficient") &&
          meta_n_rep() >= n_rep_min) {
        shinyjs::show(id = "metaBox_optimal")
      } else {
        shinyjs::hide(id = "metaBox_optimal")
      }
      
    }) # end of observe
    
    cover_target <- 0.95
    
    meta_min_m <- reactive({
      req(rv$set_analysis, rv$error_threshold)
      
      tbl <- rv$meta_tbl_resample
      if (is.null(tbl) || !nrow(tbl)) return(NULL)
      
      out <- dplyr::filter(tbl, .data$type == rv$set_analysis)
      
      if (rv$grouped) {
        out <- dplyr::filter(out, .data$group != "All")
      } else if ("group" %in% names(out) &&
                 any(out$group == "All")) {
        out <- dplyr::filter(out, .data$group == "All")
      }
      
      if (!nrow(out)) return(NULL)
      
      thr <- rv$error_threshold
      
      .coverage <- function(e) {
        
        e <- e[is.finite(e)]
        if (length(e) < 2) return(NA_real_)
        
        mu <- mean(e)
        s <- stats::sd(e)
        
        if (!is.finite(s) || s <= 0) {
          return(as.numeric(abs(mu) <= thr))
        }
        
        return(1 - (stats::pnorm(-thr, mu, s) +
                      stats::pnorm(thr, mu, s,
                                   lower.tail = FALSE)))
      }
      
      ms <- sort(unique(out$m))
      max_m <- max(ms, na.rm = TRUE)
      
      ms_use <- ms[ms < max_m]
      
      if (!length(ms_use)) {
        return(list(
          m_cov = NA_integer_,
          cov_at = NA_real_,
          cov_best = NA_real_,
          max_m = max_m,
          only_max = TRUE,
          n_resamples = max(tbl$sample, na.rm = TRUE)))
      }
      
      cov_m <- vapply(ms_use, function(z) {
        e <- out$error[out$m == z]
        g <- out$group[out$m == z]
        suppressWarnings(min(
          vapply(split(e, g), .coverage, numeric(1))))
      }, numeric(1))
      
      ok <- is.finite(cov_m) & cov_m >= cover_target
      
      keep <- vapply(seq_along(ms_use), function(i) {
        all(ok[i:length(ms_use)])
      }, logical(1))
      
      m_cov <- if (any(keep)) {
        as.integer(ms_use[which(keep)[1]])
      } else {
        NA_integer_
      }
      
      return(list(
        m_cov = m_cov,
        cov_at = if (is.na(m_cov)) {
          NA_real_
        } else {
          cov_m[match(m_cov, ms_use)]
        },
        cov_best = suppressWarnings(max(cov_m, na.rm = TRUE)),
        max_m = max_m,
        only_max = FALSE,
        n_resamples = max(tbl$sample, na.rm = TRUE)))
      
    }) # end of reactive, meta_min_m()
    
    output$metaUI_optimal <- renderUI({
      req(rv$is_meta, rv$which_m)
      req(identical(meta_verdict(), "sufficient"))
      
      min_resamples <- 5
      out <- meta_min_m()
      
      .note <- function(...) {
        tagList(
          p(style = "margin-top: 10px;"),
          span(class = "notes-block",
               style = "text-align: justify !important;",
               fontawesome::fa("circle-exclamation",
                               fill = pal$dgr),
               span("Note:", class = "cl-dgr"), ...))
      }
      
      if (is.null(out)) {
        return(.note(
          "No resamples have been drawn yet, so the minimum",
          "cannot be read. Click",
          shiny::icon("wand-sparkles", class = "cl-sea"),
          span("Resample", class = "cl-sea"), "below to draw at",
          "least", min_resamples, "resamples. Each resample",
          "re-estimates the mean from a different subset of the",
          "individuals already tracked, so no new simulations",
          "are run."))
      }
      
      txt_thr <- paste0("\u00b1", rv$error_threshold * 100, "%")
      txt_target <- paste0(cover_target * 100, "%")
      
      .pct <- function(z) {
        if (length(z) != 1L || !is.finite(z)) return("N/A")
        return(paste0(round(z * 100, 1), "%"))
      }
      
      txt_m <- if (isTRUE(out$only_max)) {
        span("Resamples were drawn only at the largest",
             "population sample size, where a single subset",
             "exists, so the minimum cannot be read. Resample",
             "at smaller sizes first.")
        
      } else if (!is.na(out$m_cov)) {
        span("From", span(out$m_cov, class = "cl-sea-d"),
             "individuals onward, a new study lands within",
             txt_thr, "about", .pct(out$cov_at),
             "of the time.")
        
      } else {
        span("No population sample size up to",
             span(out$max_m, class = "cl-dgr"),
             "reached", wrap_none(txt_target, ":"),
             "the best was", .pct(out$cov_best),
             "of the time. Deploy more tags.")
      }
      
      txt_few <- NULL
      if (out$n_resamples < min_resamples) {
        txt_few <- .note(
          "Only", out$n_resamples,
          ngettext(out$n_resamples, "resample", "resamples"),
          "were drawn at each population sample size. Draw at",
          "least", min_resamples, "before relying on the value",
          "above.")
      }
      
      return(tagList(
        p(style = "margin-top: 10px;", txt_m),
        ggiraph::girafeOutput(
          outputId = ns("metaPlot_optimal"),
          width = "100%", height = "100%"),
        txt_few,
        .note(
          # "The share is read off the mean and spread of the",
          # "resamples at each size, and the size reported is the",
          # "smallest one from which every larger size also",
          # "cleared", wrap_none(txt_target, ","), "rather than",
          # "the first to cross it.",
          "Resamples reuse the",
          "individuals already tracked, so this share",
          "is optimistic; replicates are the stricter test.")))
      
    }) # end of renderUI, "metaUI_optimal"
    
    output$metaUI_optimal_footer <- renderUI({
      req(rv$is_meta, rv$which_m)
      req(identical(meta_verdict(), "sufficient"))
      
      return(column(
        width = 12,
        style = "max-width: 390px; float: right;",
        
        splitLayout(
          cellWidths = c("20%", "1%",
                         "41.5%", "1%",
                         "38.5%"),
          cellArgs = list(style = "align: center;"),
          
          shiny::actionButton(
            inputId = ns("metaHelp_resample"),
            label = NULL,
            width = "100%",
            icon = icon("circle-question"),
            class = "btn-warning"),
          br(),
          
          shiny::actionButton(
            inputId = ns("run_meta_resample"),
            label = span("Resample"),
            icon =  icon("wand-sparkles"),
            width = "100%",
            class = "btn-sims"),
          br(),
          
          shinyWidgets::autonumericInput(
            inputId = ns("n_resamples"),
            label = NULL,
            currencySymbol = " resamples(s)",
            currencySymbolPlacement = "s",
            decimalPlaces = 0,
            minimumValue = 1,
            maximumValue = 1000,
            value = 5,
            wheelStep = 5))))
      
    }) # end of renderUI, "metaUI_optimal_footer"
    
    ## Error distribution at the minimum population sample size: ----------
    
    output$metaPlot_optimal <- ggiraph::renderGirafe({
      req(rv$is_meta, rv$error_threshold, rv$set_analysis)
      req(identical(meta_verdict(), "sufficient"))
      
      out <- meta_min_m()
      req(!is.null(out))
      
      m_at <- out$m_cov
      req(!is.na(m_at))
      
      tbl <- rv$meta_tbl_resample
      req(!is.null(tbl), nrow(tbl) > 0)
      
      if ("group" %in% names(tbl) && any(tbl$group == "All")) {
        tbl <- dplyr::filter(tbl, .data$group == "All")
      }
      
      x <- tbl %>%
        dplyr::filter(.data$type == rv$set_analysis,
                      .data$m == m_at) %>%
        dplyr::pull(.data$error)
      
      x <- x[is.finite(x)]
      
      req(length(unique(x)) > 1)
      
      thr <- rv$error_threshold
      mu <- mean(x, na.rm = TRUE)
      
      txt_title <- paste0(
        "Resampled error at m = ", m_at,
        " (", length(x), " resamples)")
      
      if (length(x) >= 8) {
        
        ds <- stats::density(x)
        ds <- data.frame(x = ds$x, y = ds$y)
        
        cri <- suppressWarnings(.extract_cri(x, 0.95))
        band <- subset(ds, x >= cri$lci & x <= cri$uci)
        
        p <- ggplot2::ggplot(
          ds, ggplot2::aes(x = .data$x, y = .data$y)) +
          ggplot2::geom_area(
            data = band,
            mapping = ggplot2::aes(x = .data$x, y = .data$y),
            fill = pal$sea, alpha = 0.4) +
          ggplot2::geom_line(col = pal$sea_d, linetype = "dotted")
        
        y_lab <- "Density"
        
      } else {
        
        ds <- data.frame(x = x, y = 0)
        
        p <- ggplot2::ggplot(
          ds, ggplot2::aes(x = .data$x, y = .data$y)) +
          ggplot2::geom_segment(
            mapping = ggplot2::aes(
              x = min(x), xend = max(x), y = 0, yend = 0),
            col = pal$sea, linewidth = 2, alpha = 0.4) +
          ggplot2::geom_point(
            col = pal$sea_d, size = 3, alpha = 0.7)
        
        y_lab <- ""
      }
      
      p <- p +
        ggplot2::geom_vline(xintercept = 0, linewidth = 0.3) +
        ggplot2::geom_vline(
          xintercept = c(-thr, thr),
          linetype = "dotted", linewidth = 0.7) +
        ggplot2::geom_vline(
          xintercept = mu, col = pal$sea_d,
          linetype = "dashed", linewidth = 0.7) +
        
        ggplot2::scale_x_continuous(labels = scales::percent) +
        ggplot2::labs(title = txt_title,
                      x = "Relative error (%)",
                      y = y_lab) +
        
        theme_movedesign(font_available = rv$is_font) +
        ggplot2::theme(legend.position = "none")
      
      if (!identical(y_lab, "Density")) {
        p <- p + ggplot2::theme(
          axis.text.y = ggplot2::element_blank())
      }
      
      ggiraph::girafe(
        ggobj = suppressWarnings(p),
        width_svg = 5.5, height_svg = 2.5,
        options = list(
          ggiraph::opts_selection(type = "none"),
          ggiraph::opts_toolbar(saveaspng = FALSE))) %>%
        suppressWarnings()
      
    }) # end of renderGirafe, "metaPlot_optimal"
    
    # OPERATIONS ----------------------------------------------------------
    ## Run global meta-analyses: ------------------------------------------
    
    observe({
      req(rv$active_tab == 'meta')
      req(rv$truth, !rv$is_meta, rv$is_valid)
      req(rv$simList, length(rv$simList) <= 2)
      
      m <- length(rv$simList)
      m <- ifelse(m == 1, "one simulation", "two simulations")
      
      shinyalert::shinyalert(
        type = "warning",
        title = "Warning",
        text = tagList(span(
          "Only", m, "currently available.",
          "Run more", span("simulations", class = "cl-grn"), 
          "in one of the previous analyses tabs."
        )),
        html = TRUE,
        size = "xs")
      
    }) # end of observe
    
    observe({
      req(rv$active_tab == 'meta')
      req(rv$truth, !rv$is_meta, length(rv$simList) > 2)
      
      rv$metaEst <- NULL
      rv$metaErr <- NULL
      rv$metaEst_groups <- NULL
      rv$metaErr_groups <- NULL
      
      start <- Sys.time()
      shinybusy::show_modal_spinner(
        spin = "fading-circle",
        color = "var(--sea)",
        text = tagList(span(
          style = "font-size: 18px;",
          span("Running", style = "color: #797979;"),
          wrap_none(span("meta-analyses", class = "cl-sea"),
                    span("...", style = "color: #797979;")))
        ))
      
      shinyFeedback::showToast(
        type = "info",
        message = paste0("Running meta-analyses..."),
        .options = list(
          progressBar = FALSE,
          closeButton = TRUE,
          preventDuplicates = TRUE,
          positionClass = "toast-bottom-right")
      )
      
      msg_log(
        style = "warning",
        message = paste0("Meta-analyses ",
                         msg_warning("in progress"), "..."))
      
      set_target <- c()
      if ("Home range" %in% rv$which_question) {
        req(rv$akdeList)
        set_target <- c(set_target, "hr")
      }
      if ("Speed & distance" %in% rv$which_question) {
        req(rv$ctsdList)
        set_target <- c(set_target, "ctsd")
      }
      
      if (rv$grouped) {
        req(length(rv$groups[[2]]$A) > 0,
            length(rv$groups[[2]]$B) > 0)
      }
      
      datList <- truthList <- NULL
      
      lists <- .build_meta_objects(rv,
                                   set_target = set_target,
                                   subpop = rv$grouped,
                                   trace = FALSE)
      list2env(lists, envir = environment())
      
      metaList <- list()
      if ("Home range" %in% rv$which_question) {
        metaList[["hr"]] <- outList[["All"]][["hr"]] }
      if ("Speed & distance" %in% rv$which_question) {
        metaList[["ctsd"]] <- outList[["All"]][["ctsd"]] }
      
      metaList <- metaList[!vapply(metaList, is.null, logical(1))]
      
      # if ("Speed & distance" %in% rv$which_question &&
      #     is.null(outList[["All"]][["ctsd"]])) {
      #   msg_log(
      #     style = "danger",
      #     message = paste(
      #       msg_danger("Speed"), "meta-analyses unavailable:",
      #       "fewer than two individuals have valid estimates."))
      # }
      
      if (length(metaList) == 0) {
        shinybusy::remove_modal_spinner()
        return(NULL)
      }
      
      if (rv$grouped) {
        
        datList_groups <- list()
        
        if ("Home range" %in% rv$which_question) {
          datList_groups <- datList[["groups"]][["hr"]]
          rv$metaList_groups[[2]][["hr"]] <- 
            outList[["groups"]][["hr"]]
        }
        
        if ("Speed & distance" %in% rv$which_question) {
          datList_groups <- .get_groups(rv$ctsdList, rv$groups[[2]])
          rv$metaList_groups[[2]][["ctsd"]] <-
            outList[["groups"]][["ctsd"]]
        }
        
      } # end of if (rv$grouped)
      
      for (i in seq_along(metaList)) {
        out <- metaList[[i]]
        
        name <- "mean"
        sum.obj <- out$meta
        nms.obj <- rownames(sum.obj)
        tmp <- sum.obj[grep(name, nms.obj), ]
        tmpunit <- extract_units(nms.obj[grep(name, nms.obj)])
        
        if (out$type == "hr") {
          truth_summarized <- get_expected_area(
            sigma = rv$sigma,
            
            ind_var = rv$add_ind_var,
            fit = if (rv$add_ind_var) rv$meanfitList else NULL,
            
            grouped = rv$grouped,
            groups = if (rv$grouped) rv$groups[[2]] else NULL,
            summarized = TRUE)
          truth <- truth_summarized[["All"]]$area
        }
        
        if (out$type == "ctsd") {
          truth_summarized <- get_expected_speed(
            data = rv$simList,
            seed = rv$seedList,
            
            tau_p = rv$tau_p,
            tau_v = rv$tau_v,
            sigma = rv$sigma,
            
            ind_var = rv$add_ind_var,
            fit = if (rv$add_ind_var) rv$meanfitList else NULL,
            
            grouped = rv$grouped,
            groups = if (rv$grouped) rv$groups[[2]] else NULL,
            
            summarized = TRUE)
          truth <- truth_summarized[["All"]]
        }
        
        rv$metaEst <<- rbind(rv$metaEst, data.frame(
          type = out$type,
          group = "All",
          "lci" = tmp[[1]],
          "est" = tmp[[2]],
          "uci" = tmp[[3]],
          unit = tmpunit))
        
        rv$metaErr <<- rbind(rv$metaErr, data.frame(
          type = out$type,
          group = "All",
          "lci" = ((tmp[[1]] %#% tmpunit) - truth) / truth,
          "est" = ((tmp[[2]] %#% tmpunit) - truth) / truth,
          "uci" = ((tmp[[3]] %#% tmpunit) - truth) / truth))
      }
      
      if (rv$grouped) {
        for (target in rv$set_target) {
          out_groups <- rv$metaList_groups[[2]][[target]]
          
          sum.objA <- out_groups$meta$A
          sum.objB <- out_groups$meta$B
          nms.objA <- rownames(sum.objA)
          nms.objB <- rownames(sum.objB)
          
          tmpA <- sum.objA[grep(name, nms.objA), ]
          tmpB <- sum.objB[grep(name, nms.objB), ]
          tmpunitA <- extract_units(nms.objA[grep(name, nms.objA)])
          tmpunitB <- extract_units(nms.objB[grep(name, nms.objB)])
          
          if (out_groups$type == "hr") {
            
            truth_summarized <- get_expected_area(
              sigma = rv$sigma,
              ind_var = rv$add_ind_var,
              fit = if (rv$add_ind_var) rv$meanfitList else NULL,
              grouped = rv$grouped,
              groups = if (rv$grouped) rv$groups[[2]] else NULL,
              summarized = TRUE)
            
            truth_A <- truth_summarized[["A"]]$area
            truth_B <- truth_summarized[["B"]]$area
          }
          
          if (out_groups$type == "ctsd") {
            
            truth_summarized <- get_expected_speed(
              data = rv$simList,
              seed = rv$seedList,
              
              tau_p = rv$tau_p,
              tau_v = rv$tau_v,
              sigma = rv$sigma,
              
              ind_var = rv$add_ind_var,
              fit = if (rv$add_ind_var) rv$meanfitList else NULL,
              
              grouped = rv$grouped,
              groups = if (rv$grouped) rv$groups[[2]] else NULL,
              
              summarized = TRUE)
            
            truth_A <- truth_summarized[["A"]]
            truth_B <- truth_summarized[["B"]]
          }
          
          rv$metaEst_groups <<- rbind(rv$metaEst_groups, data.frame(
            type = out_groups$type,
            group = "A",
            lci = tmpA[[1]],
            est = tmpA[[2]],
            uci = tmpA[[3]],
            unit = tmpunitA))
          rv$metaEst_groups <<- rbind(rv$metaEst_groups, data.frame(
            type = out_groups$type,
            group = "B",
            lci = tmpB[[1]],
            est = tmpB[[2]],
            uci = tmpB[[3]],
            unit = tmpunitB))
          
          rv$metaErr_groups <<- rbind(rv$metaErr_groups, data.frame(
            type = out_groups$type,
            group = "A",
            lci = ((tmpA[[1]] %#% tmpunitB) - truth_A) / truth_A,
            est = ((tmpA[[2]] %#% tmpunitB) - truth_A) / truth_A,
            uci = ((tmpA[[3]] %#% tmpunitB) - truth_A) / truth_A))
          rv$metaErr_groups <<- rbind(rv$metaErr_groups, data.frame(
            type = out_groups$type,
            group = "B",
            lci = ((tmpB[[1]] %#% tmpunitB) - truth_B) / truth_B,
            est = ((tmpB[[2]] %#% tmpunitB) - truth_B) / truth_B,
            uci = ((tmpB[[3]] %#% tmpunitB) - truth_B) / truth_B))
        }
      }
      
      if (rv$which_m != "get_all" && rv$which_m == "get_m") {
        shinyjs::show(id = "metaBox_outputs")
      }
      
      if ("Home range" %in% rv$which_question) {
        shinyjs::show(id = "metaBox_err_hr")
      }
      
      if ("Speed & distance" %in% rv$which_question) {
        shinyjs::show(id = "metaBox_err_speed")
      }
      
      if (length(rv$which_question) == 1) {
        if ("Home range" %in% rv$which_question) {
          shinyjs::hide(id = "metaBox_err_speed")
        }
        
        if ("Speed & distance" %in% rv$which_question) {
          shinyjs::hide(id = "metaBox_err_hr")
        }
      }
      
      msg_log(
        style = "success",
        message = paste0("Meta-analyses ",
                         msg_success("completed"), "."),
        run_time = difftime(Sys.time(), start, units = "sec"))
      
      shinyFeedback::showToast(
        type = "success",
        message = "Meta-analyses completed!",
        .options = list(
          timeOut = 3000,
          extendedTimeOut = 3500,
          progressBar = FALSE,
          closeButton = TRUE,
          preventDuplicates = TRUE,
          positionClass = "toast-bottom-right"
        )
      )
      
      rv$is_meta <- TRUE
      rv$metaList <- metaList
      if (rv$grouped) rv$metaList_groups[[3]] <- TRUE
      
      shinybusy::remove_modal_spinner()
      
    }) %>% # end of observe,
      bindEvent(input$run_meta)
    
    ## Run meta-analyses (for each set of simulations): -------------------
    
    get_meta_outputs <- reactive({
      
      start <- Sys.time()
      shinybusy::show_modal_spinner(
        spin = "fading-circle",
        color = "var(--sea)",
        text = tagList(span(
          style = "font-size: 18px;",
          span("Running", style = "color: #797979;"),
          wrap_none(
            span("meta-analyses (combinations)", class = "cl-sea"),
            span("...", style = "color: #797979;")))))
      
      msg_log(
        style = "warning",
        message = paste0("Meta-analyses (combinations) ",
                         msg_warning("in progress"), "..."))
      
      get_analysis <- c()
      if ("Home range" %in% rv$which_question) {
        
        req(rv$akdeList)
        req(length(rv$akdeList) > 1)
        req(length(rv$simList) == length(rv$akdeList))
        if (any(is.null(rv$akdeList))) {
          tmp <- rv$akdeList
          tmp[sapply(tmp, is.null)] <- NULL
          req(length(tmp) > 1)
        }
        get_analysis <- c(get_analysis, "hr")
        
      }
      
      if ("Speed & distance" %in% rv$which_question) {
        
        skip_msg <- NULL
        
        if (is.null(rv$ctsdList) || length(rv$ctsdList) == 0) {
          skip_msg <- "no speed estimates available."
          
        } else if (length(rv$simList) != length(rv$ctsdList)) {
          warning("Movement is fractal")
          skip_msg <- paste0(
            "movement is fractal (",
            length(rv$ctsdList), " of ",
            length(rv$simList), ").")
        }
        
        if (is.null(skip_msg)) {
          tmp <- rv$ctsdList[!.check_for_inf_speed(rv$ctsdList)]
          
          if (length(tmp) > 0)
            tmp[vapply(tmp, is.null, logical(1))] <- NULL
          
          if (length(tmp) > 1) {
            get_analysis <- c(get_analysis, "ctsd")
          } else {
            skip_msg <- paste0(
              "only ", length(tmp),
              " individual(s) with valid estimates.")
          }
        }
        
        if (!is.null(skip_msg))
          msg_log(
            style = "danger",
            message = paste(
              "Meta-analyses for", msg_danger("speed"),
              "skipped."),
            detail = skip_msg)
      }
      
      if (rv$which_m != "get_all") {
        
        tmp <- run_meta_resamples(
          rv, set_target = get_analysis,
          subpop = rv$grouped,
          randomize = FALSE,
          trace = FALSE,
          .automate_seq = TRUE,
          .seed = rv$seedInit)
        
      } else {
        req(rv$n_units)
        
        m_seq <- .get_sequence(seq_len(rv$n_units),
                               grouped = rv$grouped,
                               .step = 2, .max_m = rv$n_units,
                               .automate_seq = TRUE)
        
        metaList <- list()
        for (i in seq_along(m_seq)) {
          tmp <- lapply(
            seq_len(rv$n_replicates), function(x) {
              run_meta_resamples(rv,
                                 set_target = get_analysis,
                                 subpop = rv$grouped,
                                 .m = m_seq[[i]],
                                 .seed = rv$seedInit + x)
            })
          
          if (length(tmp) > 0) {
            metaList[[i]] <- data.table::rbindlist(
              tmp, fill = TRUE, idcol = "replicate")
          } else {
            metaList[[i]] <- data.table::data.table()
          }
        }
        
        tmp <- data.table::rbindlist(metaList)
        
      }
      
      msg_log(
        style = "success",
        message = paste0("Meta-analyses (combinations) ",
                         msg_success("completed"), "."),
        run_time = difftime(Sys.time(), start, units = "sec"))
      
      shinybusy::remove_modal_spinner()
      return(tmp)
      
    }) %>% # end of reactive, "get_meta_outputs",
      bindCache(c(
        rv$which_question, 
        rv$simList, 
        rv$simfitList))
    
    observe({
      req(rv$active_tab == 'meta')
      req(rv$which_question,
          !is.null(rv$grouped),
          rv$set_analysis)
      req(length(rv$simList) > 2)
      
      shinyjs::hide(id = "metaBox_summary")
      shinyjs::hide(id = "metaBox_optimal")
      rv$random <- FALSE
      
      tmp <- get_meta_outputs()
      rv$meta_tbl <- tmp
      rv$meta_tbl_resample <- NULL
      
      shinyjs::show(id = "metaBox_summary")
      
    }) %>% # end of observe,
      bindEvent(input$run_meta)
    
    ### Resample: ---------------------------------------------------------
    
    get_meta_resampled_outputs <- reactive({
      
      start <- Sys.time()
      shinybusy::show_modal_spinner(
        spin = "fading-circle",
        color = "var(--sea)",
        text = tagList(span(
          style = "font-size: 18px;",
          span("Resampling individuals \n",
               "for", style = "color: #797979;"),
          wrap_none(span("meta-analyses", class = "cl-sea"),
                    span("...", style = "color: #797979;")))))
      
      msg_log(
        style = "warning",
        message = paste0("Resampling ",
                         msg_warning("in progress"), "..."))
      
      get_analysis <- c()
      if ("Home range" %in% rv$which_question) {
        req(rv$akdeList)
        req(length(rv$akdeList) > 0)
        req(length(rv$simList) == length(rv$akdeList))
        get_analysis <- c(get_analysis, "hr")
      }
      
      if ("Speed & distance" %in% rv$which_question) {
        req(rv$ctsdList)
        req(length(rv$ctsdList) > 0)
        req(length(rv$simList) == length(rv$ctsdList))
        get_analysis <- c(get_analysis, "ctsd")
      }
      
      # rv$meta_tbl_loocv <- run_meta_loocv(
      #   rv, set_target = get_analysis,
      #   subpop = rv$grouped,
      #   trace = TRUE,
      #   .only_max_m = TRUE)
      
      req(rv$n_resamples > 0)
      
      tmp <- run_meta_resamples(
        rv, set_target = get_analysis,
        subpop = rv$grouped,
        randomize = TRUE, 
        max_draws = rv$n_resamples,
        trace = TRUE,
        .automate_seq = TRUE,
        .seed = rv$seedList[[1]])
      
      msg_log(
        style = "success",
        message = paste0("Resampling ", msg_success("completed"), "."),
        run_time = difftime(Sys.time(), start, units = "sec"))
      
      shinyFeedback::showToast(
        type = "success",
        message = paste("Resampling completed!"),
        .options = list(
          timeOut = 3000,
          extendedTimeOut = 3500,
          progressBar = FALSE,
          closeButton = TRUE,
          preventDuplicates = TRUE,
          positionClass = "toast-bottom-right"
        )
      )
      
      shinybusy::remove_modal_spinner()
      return(tmp)
      
    }) %>% # end of reactive, "get_meta_resampled_outputs",
      bindCache(c(
        rv$which_question, 
        rv$simList, 
        rv$simfitList,
        rv$n_resamples))
    
    
    observe({
      req(rv$active_tab == 'meta')
      req(rv$which_question,
          !is.null(rv$grouped),
          rv$set_analysis,
          rv$meta_tbl,
          rv$n_resamples)
      
      rv$random <- TRUE
      
      if (!is.null(rv$meta_tbl_resample)) {
        max_n_resamples <- max(rv$meta_tbl_resample$sample)
        rv$n_resamples <- rv$n_resamples - max_n_resamples
      }
      
      tmp <- get_meta_resampled_outputs()
      
      if (is.null(tmp) || !nrow(tmp)) {
        
        shinybusy::remove_modal_spinner()
        shinyFeedback::showToast(
          type = "error",
          message = paste("Resampling failed; no new resamples",
                          "were added."),
          .options = list(
            timeOut = 4000,
            extendedTimeOut = 4500,
            progressBar = FALSE,
            closeButton = TRUE,
            preventDuplicates = TRUE,
            positionClass = "toast-bottom-right"))
        
        return(NULL)
      }
      
      if (!is.null(rv$meta_tbl_resample)) {
        tmp <- dplyr::mutate(tmp, sample = sample + max_n_resamples)
      }
      
      rv$meta_tbl_resample <<- dplyr::bind_rows(
        rv$meta_tbl_resample, dplyr::distinct(tmp))
      
    }) %>% # end of observe,
      bindEvent(input$run_meta_resample)
    
    ### Replicate: --------------------------------------------------------
    
    get_meta_replicated_outputs <- reactive({
      
      n <- type <- group <- NULL
      est <- error_sd <- speedEst <- NULL
      
      start <- Sys.time()
      shinybusy::show_modal_spinner(
        spin = "fading-circle",
        color = "var(--sea)",
        text = tagList(span(
          style = "font-size: 18px;",
          span("Replicating population sample size \n",
               "for", style = "color: #797979;"),
          wrap_none(span("meta-analyses", class = "cl-sea"),
                    span("...", style = "color: #797979;")))))
      
      msg_log(
        style = "warning",
        message = paste0("Replication ",
                         msg_warning("in progress"), "..."))
      
      if ("Home range" %in% rv$which_question) {
        req(rv$akdeList)
        req(length(rv$akdeList) > 0)
        req(length(rv$simList) == length(rv$akdeList))
      }
      
      if ("Speed & distance" %in% rv$which_question) {
        req(rv$ctsdList)
        req(length(rv$ctsdList) > 0)
        req(length(rv$simList) == length(rv$ctsdList))
      }
      
      req(rv$n_replicates > 0)
      
      groups <- NULL
      if (rv$grouped) {
        groups <- rv$groups
        groups[[2]] <- list(A = c(), B = c())
      }
      
      design <- movedesign_input(list(
        data = rv$datList,
        data_type = rv$data_type,
        get_species = rv$species,
        n_individuals = rv$n_sims,
        dur = rv$dur,
        dti = rv$dti,
        error = isTRUE((rv$error %||% 0) > 0),
        error_m = rv$error %||% 0,
        prob_failure = rv$fail_prob %||% 0,
        prob_fixsuccess = 1,
        use_global_parameters = is.list(rv$dur) &&
          all(c("value", "unit") %in% names(rv$dur)) &&
          !any(vapply(rv$dur, is.list, logical(1))),
        group_labels = if (isTRUE(rv$grouped)) {
          names(rv$groups[[2]])
        },
        add_ind_var = rv$add_ind_var,
        grouped = rv$grouped,
        groups = groups,
        set_target = rv$set_target,
        which_meta = rv$which_meta,
        which_m = rv$which_m,
        parallel = rv$parallel,
        fitList = rv$fitList,
        meanfitList = rv$meanfitList,
        sigma = rv$sigma,
        tau_p = rv$tau_p,
        tau_v = rv$tau_v,
        mu = rv$mu,
        seed = rv$seedInit))
      
      out_replicate <- tryCatch({
        md_replicate(design,
                     n_replicates = rv$n_replicates,
                     parallel = rv$parallel,
                     error_threshold = rv$error_threshold,
                     .override = TRUE)
      }, error = function(e) { e })
      
      if (inherits(out_replicate, "error")) {
        
        msg_log(
          style = "danger",
          message = paste0(
            "Replication ", msg_danger("failed"), "."),
          detail = conditionMessage(out_replicate))
        # print(out_replicate)
        return_obj <- NULL
        
      } else {
        
        data <- out_replicate$data
        if (rv$grouped) groups <- out_replicate$data$groups
        
        rv$merged <- out_replicate$data
        
        rv$metaEst <- NULL
        rv$metaErr <- NULL
        rv$metaEst_groups <- NULL
        rv$metaErr_groups <- NULL
        
        tmpsumm <- out_replicate$summary %>%
          dplyr::select(
            "type", "m", "group",
            "error", "error_lci", "error_uci") %>%
          dplyr::distinct() %>%
          dplyr::group_by(.data$type, .data$group) %>%
          dplyr::filter(m == max(.data$m)) %>%
          dplyr::summarize(
            n = dplyr::n(),
            error_sd = stats::sd(.data$error, na.rm = TRUE),
            est = mean(.data$error, na.rm = TRUE),
            
            half = if (n > 1) {
              stats::qt(0.975, df = n - 1) * error_sd / sqrt(n)
            } else {
              NA_real_
            },
            lci = .data$est - .data$half,
            uci = .data$est + .data$half,
            .groups = "drop") %>%
          dplyr::ungroup()
        
        rv$metaErr <- tmpsumm %>%
          dplyr::filter(group == "All") %>%
          dplyr::select("type", "group", "lci", "est", "uci")
        
        if (rv$grouped) {
          rv$metaErr_groups <- tmpsumm %>%
            dplyr::filter(group != "All") %>%
            dplyr::select("type", "group", "lci", "est", "uci")
        }
        
        rv$seedList_replicates <<- c(
          rv$seedList_replicates, out_replicate$data$seedList)
        
        seedList <- out_replicate$data$seedList
        simList <- out_replicate$data$simList
        simfitList <- out_replicate$data$simfitList
        
        rv$dev$tbl <- NULL
        rv$hr$tbl <- NULL
        rv$sd$tbl <- NULL
        
        rv$hrEst <- NULL
        rv$hrErr <- NULL
        
        lapply(seq_along(simfitList), function(x) {
          
          group <- 1
          if (rv$grouped) {
            
            get_group <- function(seed, groups) {
              if (as.character(seed) %in% groups[["A"]]) {
                return("A") } else { return("B") }
            }
            
            group <- get_group(seedList[[x]], groups[[2]])
          }
          
          if (rv$add_ind_var) {
            tau_p <- extract_pars(
              simulate_seeded(rv$meanfitList[[group]],
                              seedList[[x]]),
              "position")[[1]]
            tau_v <- extract_pars(
              simulate_seeded(rv$meanfitList[[group]],
                              seedList[[x]]),
              "velocity")[[1]]
            sigma <- extract_pars(
              simulate_seeded(rv$meanfitList[[group]],
                              seedList[[x]]),
              "sigma")[[1]]
          } else {
            tau_p <- rv$tau_p[[group]]
            tau_v <- rv$tau_v[[group]]
            sigma <- rv$sigma[[group]]
          }
          
          rv$dev$tbl <- rbind(
            rv$dev$tbl,
            .build_tbl(
              device = rv$device_type,
              group = if (rv$grouped) group else NA,
              data = simList[[x]],
              seed = seedList[[x]],
              obj = simfitList[[x]],
              tau_p = tau_p,
              tau_v = tau_v,
              sigma = sigma))
        })
        
        rv$report_dev_yn <- TRUE
        
        if ("hr" %in% rv$set_target) {
          
          akdeList <- out_replicate$data$akdeList
          truthList <- get_expected_area(
            data = simList,
            seed = seedList,
            sigma = rv$sigma,
            
            ind_var = rv$add_ind_var,
            fit = if (rv$add_ind_var) rv$meanfitList else NULL,
            
            grouped = rv$grouped,
            groups = if (rv$grouped) groups[[2]] else NULL)
          
          out_est_df <- data.frame(seed = numeric(0),
                                   lci = numeric(0),
                                   est = numeric(0),
                                   uci = numeric(0),
                                   unit = character(0))
          out_err_df <- data.frame(seed = numeric(0),
                                   lci = numeric(0),
                                   est = numeric(0),
                                   uci = numeric(0))
          
          for (i in seq_along(akdeList)) {
            
            group <- 1
            if (rv$grouped) {
              nm <- names(simList)[[i]]
              group <- ifelse(nm %in% groups[[2]]$A, "A", "B")
            }
            
            if (rv$add_ind_var) {
              tau_p <- extract_pars(
                simulate_seeded(rv$meanfitList[[group]],
                                seedList[[i]]),
                "position")[[1]]
              tau_v <- extract_pars(
                simulate_seeded(rv$meanfitList[[group]],
                                seedList[[i]]),
                "velocity")[[1]]
              sigma <- extract_pars(
                simulate_seeded(rv$meanfitList[[group]],
                                seedList[[i]]),
                "sigma")[[1]]
            } else {
              tau_p <- rv$tau_p[[group]]
              tau_v <- rv$tau_v[[group]]
              sigma <- rv$sigma[[group]]
            }
            
            seed <- as.character(seedList[[i]])
            hr_truth <- truthList[[seed]]$area
            N1 <- extract_dof(simfitList[[i]], "area")[[1]]
            
            tmpsum <- tryCatch(
              summary(akdeList[[i]]),
              error = function(e) e)
            
            if (is.null(akdeList[[i]]) ||
                is.null(tmpsum) || length(tmpsum) == 0 ||
                any(tmpsum[[1]] == 0) ||
                inherits(tmpsum, "error") || N1 < 0.001) {
              
              out_est_df <- out_est_df %>%
                dplyr::add_row(
                  seed = seedList[[i]],
                  lci = NA, est = NA, uci = NA, unit = NA)
              out_err_df <- out_err_df %>%
                dplyr::add_row(
                  seed = seedList[[i]],
                  lci = NA, est = NA, uci = NA)
              
              rv$hr$tbl <- rbind(
                rv$hr$tbl,
                .build_tbl(
                  target = "hr",
                  group = if (rv$grouped) group else NA,
                  data = simList[[i]],
                  seed = names(simList)[[i]],
                  obj = akdeList[[i]],
                  tau_p = tau_p,
                  tau_v = tau_v,
                  sigma = sigma,
                  area = out_est_df[i, ],
                  area_error = out_err_df[i, ]))
              next
            }
            
            tmpname <- rownames(summary(akdeList[[i]])$CI)
            tmpunit <- extract_units(tmpname[grep('^area', tmpname)])
            
            out_est_df <- out_est_df %>%
              dplyr::add_row(
                seed = seedList[[i]],
                lci = tmpsum$CI[1],
                est = tmpsum$CI[2],
                uci = tmpsum$CI[3],
                unit = tmpunit)
            out_err_df <- out_err_df %>%
              dplyr::add_row(
                seed = seedList[[i]],
                lci = ((tmpsum$CI[1] %#% tmpunit) - hr_truth) / hr_truth,
                est = ((tmpsum$CI[2] %#% tmpunit) - hr_truth) / hr_truth,
                uci = ((tmpsum$CI[3] %#% tmpunit) - hr_truth) / hr_truth)
            
            rv$hr$tbl <- rbind(
              rv$hr$tbl,
              .build_tbl(
                target = "hr",
                group = if (rv$grouped) group else NA,
                data = simList[[i]],
                seed = seedList[[i]],
                obj = akdeList[[i]],
                tau_p = tau_p,
                tau_v = tau_v,
                sigma = sigma,
                area = out_est_df[i, ],
                area_error = out_err_df[i, ]))
          }
          
          rv$hrEst <<- rbind(rv$hrEst, out_est_df)
          rv$hrErr <<- rbind(rv$hrErr, out_err_df)
          
          rv$hr_completed <- TRUE
        }
        
        if ("ctsd" %in% rv$set_target) {
          
          rv$sd_completed <- TRUE
          ctsdList <- out_replicate$data$ctsdList
          
          truthList <- get_expected_speed(
            data = simList,
            seed = seedList,
            
            tau_p = rv$tau_p,
            tau_v = rv$tau_v,
            sigma = rv$sigma,
            
            ind_var = rv$add_ind_var,
            fit = if (rv$add_ind_var) rv$meanfitList else NULL,
            
            grouped = rv$grouped,
            groups = if (rv$grouped) groups[[2]] else NULL)
          
          out_est_df <- data.frame(seed = numeric(0),
                                   lci = numeric(0),
                                   est = numeric(0),
                                   uci = numeric(0),
                                   unit = character(0))
          out_err_df <- data.frame(seed = numeric(0),
                                   lci = numeric(0),
                                   est = numeric(0),
                                   uci = numeric(0))
          
          for (i in seq_along(ctsdList)) {
            
            sdList <- ctsdList[[i]]
            
            # If speed() returns NULL (multiple simulation)
            if (is.null(sdList)) {
              out_est_df <- out_est_df %>%
                dplyr::add_row(seed = seedList[[i]],
                               lci = NA, est = NA, uci = NA, unit = NA)
              out_err_df <- out_err_df %>%
                dplyr::add_row(seed = seedList[[i]],
                               lci = NA, est = NA, uci = NA)
              next
            }
            
            if ("CI" %in% names(sdList))
              sdList <- sdList$CI
            
            # If speed() returns Inf
            to_check <- sdList[1, "est"]
            
            if (is.infinite(to_check)) {
              out_est_df <- out_est_df %>%
                dplyr::add_row(seed = seedList[[i]],
                               lci = NA, est = NA, uci = NA, unit = NA)
              out_err_df <- out_err_df %>%
                dplyr::add_row(seed = seedList[[i]],
                               lci = NA, est = NA, uci = NA)
              next
            }
            
            tmpname <- rownames(sdList)
            tmpunit <- extract_units(tmpname[grep("speed", tmpname)])
            
            group <- 1
            if (rv$grouped) {
              nm <- names(simList)[[i]]
              group <- ifelse(nm %in% groups[[2]]$A, "A", "B")
            }
            
            seed <- as.character(seedList[[i]])
            sd_truth <- truthList[[seed]]
            
            out_est_df <- out_est_df %>%
              dplyr::add_row(seed = seedList[[i]],
                             lci = sdList[1],
                             est = sdList[2],
                             uci = sdList[3],
                             unit = tmpunit)
            
            out_err_df <- out_err_df %>%
              dplyr::add_row(
                seed = seedList[[i]],
                lci = ((sdList[[1]] %#% tmpunit) - sd_truth) / sd_truth,
                est = ((sdList[[2]] %#% tmpunit) - sd_truth) / sd_truth,
                uci = ((sdList[[3]] %#% tmpunit) - sd_truth) / sd_truth)
          }
          
          rv$speedEst <- out_est_df
          rv$speedErr <- out_err_df
          
          out_dist_est_df <- data.frame(seed = numeric(0),
                                        lci = numeric(0),
                                        est = numeric(0),
                                        uci = numeric(0),
                                        unit = character(0))
          out_dist_err_df <- data.frame(seed = numeric(0),
                                        lci = numeric(0),
                                        est = numeric(0),
                                        uci = numeric(0))
          
          dur_days <- "days" %#% rv$dur$value %#% rv$dur$unit
          unit_new <- "kilometers/day"
          
          pathList <- list()
          for (i in seq_along(ctsdList)) {
            
            sdList <- ctsdList[[i]]
            pathList[[i]] <- estimate_trajectory(
              data = simList[i],
              fit = simfitList[i],
              groups = if (rv$grouped) groups[[2]] else NULL,
              dur = rv$dur,
              tau_v = rv$tau_v,
              seed = seedList[i])[[1]]
            
            if (is.null(sdList) ||
                is.null(pathList[[i]])) {
              out_dist_est_df <- out_dist_est_df %>%
                dplyr::add_row(seed = seedList[[i]],
                               lci = NA, est = NA, uci = NA, unit = NA)
              out_dist_err_df <- out_dist_err_df %>%
                dplyr::add_row(seed = seedList[[i]],
                               lci = NA, est = NA, uci = NA)
              next
            }
            
            truth <- sum(pathList[[i]]$dist, na.rm = TRUE)
            unit_old <- rv$speedEst$unit[i]
            
            if (!is.na(rv$speedEst$est[i])) {
              
              dist_lci <- (unit_new %#% rv$speedEst$lci[i]
                           %#% unit_old) * dur_days
              dist_est <- (unit_new %#% rv$speedEst$est[i]
                           %#% unit_old) * dur_days
              dist_uci <- (unit_new %#% rv$speedEst$uci[i]
                           %#% unit_old) * dur_days
              
              dist_unit <- "kilometers"
              truth <- dist_unit %#% truth
              
              out_dist_est_df <- out_dist_est_df %>%
                dplyr::add_row(seed = seedList[[i]],
                               lci = dist_lci,
                               est = dist_est,
                               uci = dist_uci,
                               unit = dist_unit)
              
              out_dist_err_df <- out_dist_err_df %>%
                dplyr::add_row(seed = seedList[[i]],
                               lci = (dist_lci - truth) / truth,
                               est = (dist_est - truth) / truth,
                               uci = (dist_uci - truth) / truth)
            } else {
              out_dist_est_df <- out_dist_est_df %>%
                dplyr::add_row(seed = seedList[[i]],
                               lci = NA, est = NA, uci = NA, unit = NA)
              out_dist_err_df <- out_dist_err_df %>%
                dplyr::add_row(seed = seedList[[i]],
                               lci = NA, est = NA, uci = NA)
            }
          }
          
          rv$distEst <- out_dist_est_df
          rv$distErr <- out_dist_err_df
          
          rv$sd$tbl <- NULL
          for (i in seq_along(ctsdList)) {
            
            group <- 1
            if (rv$grouped) {
              group <- ifelse(
                names(simList)[[i]] %in% groups[[2]]$A,
                "A", "B")
            }
            
            if (rv$add_ind_var) {
              tau_p <- extract_pars(
                simulate_seeded(rv$meanfitList[[group]],
                                seedList[[i]]),
                "position")[[1]]
              tau_v <- extract_pars(
                simulate_seeded(rv$meanfitList[[group]],
                                seedList[[i]]),
                "velocity")[[1]]
              sigma <- extract_pars(
                simulate_seeded(rv$meanfitList[[group]],
                                seedList[[i]]),
                "sigma")[[1]]
            } else {
              tau_p <- rv$tau_p[[group]]
              tau_v <- rv$tau_v[[group]]
              sigma <- rv$sigma[[group]]
            }
            
            rv$sd$tbl <- rbind(
              rv$sd$tbl,
              .build_tbl(
                target = "ctsd",
                group = if (rv$grouped) group else NA,
                data = simList[[i]],
                seed = names(simList)[[i]],
                obj = ctsdList[[i]],
                tau_p = tau_p,
                tau_v = tau_v,
                sigma = sigma,
                speed = rv$speedEst[i, ],
                speed_error = rv$speedErr[i, ],
                distance = rv$distEst[i, ],
                distance_error = rv$distErr[i, ]))
          }
          
          rv$sd_completed <- TRUE
        }
        
        rv$dev$tbl <- dplyr::distinct(rv$dev$tbl)
        if ("hr" %in% rv$set_target)
          rv$hr$tbl <- dplyr::distinct(rv$hr$tbl)
        if ("ctsd" %in% rv$set_target)
          rv$sd$tbl <- dplyr::distinct(rv$sd$tbl)
        
        shinyjs::hide(id = "metaBox_outputs")
        
        msg_log(
          style = "success",
          message = paste0("Replication ",
                           msg_success("completed"), "."),
          run_time = difftime(Sys.time(), start, units = "sec"))
        
        shinyFeedback::showToast(
          type = "success",
          message = paste("Resampling completed!"),
          .options = list(
            timeOut = 3000,
            extendedTimeOut = 3500,
            progressBar = FALSE,
            closeButton = TRUE,
            preventDuplicates = TRUE,
            positionClass = "toast-bottom-right"))
        
        return_obj <- out_replicate$summary
      }
      
      shinybusy::remove_modal_spinner()
      return(return_obj)
      
    }) %>% # end of reactive, "get_meta_replicated_outputs",
      bindCache(c(
        rv$which_question, 
        rv$simList, 
        rv$simfitList,
        rv$n_replicates))
    
    observe({
      req(rv$active_tab == 'meta')
      req(rv$which_question,
          !is.null(rv$grouped),
          rv$set_analysis,
          rv$meta_tbl,
          rv$n_replicates)
      
      if (!is.null(rv$meta_tbl_replicates)) {
        
        max_n_replicates <- max(rv$meta_tbl_replicates$replicate)
        n_replicates <- rv$n_replicates - max_n_replicates
        req(n_replicates > 0)
        
        groups <- NULL
        if (rv$grouped) groups <- rv$groups
        
        design <- movedesign_input(list(
          data = rv$datList,
          data_type = rv$data_type,
          get_species = rv$species,
          n_individuals = rv$n_sims,
          dur = rv$dur,
          dti = rv$dti,
          error = isTRUE((rv$error %||% 0) > 0),
          error_m = rv$error %||% 0,
          prob_failure = rv$fail_prob %||% 0,
          prob_fixsuccess = 1,
          use_global_parameters = is.list(rv$dur) &&
            all(c("value", "unit") %in% names(rv$dur)) &&
            !any(vapply(rv$dur, is.list, logical(1))),
          group_labels = if (isTRUE(rv$grouped)) {
            names(rv$groups[[2]])
          },
          add_ind_var = rv$add_ind_var,
          grouped = rv$grouped,
          groups = groups,
          set_target = rv$set_target,
          which_meta = rv$which_meta,
          which_m = rv$which_m,
          parallel = rv$parallel,
          fitList = rv$fitList,
          meanfitList = rv$meanfitList,
          sigma = rv$sigma,
          tau_p = rv$tau_p,
          tau_v = rv$tau_v,
          mu = rv$mu,
          seed = rv$seedInit))
        
        start <- Sys.time()
        shinybusy::show_modal_spinner(
          spin = "fading-circle",
          color = "var(--sea)",
          text = tagList(span(
            style = "font-size: 18px;",
            span("Replicating population sample size \n",
                 "for", style = "color: #797979;"),
            wrap_none(span("meta-analyses", class = "cl-sea"),
                      span("...", style = "color: #797979;")))))
        
        msg_log(
          style = "warning",
          message = paste0("Replication ",
                           msg_warning("in progress"), "..."))
        
        out_replicate <- tryCatch({
          md_replicate(design,
                       n_replicates = n_replicates,
                       parallel = rv$parallel,
                       error_threshold = rv$error_threshold,
                       .seed = rv$seedInit + max_n_replicates,
                       .override = TRUE)
          
        }, error = function(e) { e })
        
        if (inherits(out_replicate, "error")) {
          
          msg_log(
            style = "danger",
            message = paste0(
              "Replication ", msg_danger("failed"), "."),
            detail = conditionMessage(out_replicate))
          # print(out_replicate)
          tmp <- NULL
          
        } else {
          
          tmp <- .process_replicates(
            rv, out_replicate = out_replicate,
            start = Sys.time())
          
          tmp <- dplyr::mutate(
            tmp, replicate = replicate + max_n_replicates)
          rv$n_replicates <- max(tmp$replicate)
          
          msg_log(
            style = "success",
            message = paste0("Replication ",
                             msg_success("completed"), "."),
            run_time = difftime(Sys.time(), start, units = "sec"))
          
          shinyFeedback::showToast(
            type = "success",
            message = paste("Resampling completed!"),
            .options = list(
              timeOut = 3000,
              extendedTimeOut = 3500,
              progressBar = FALSE,
              closeButton = TRUE,
              preventDuplicates = TRUE,
              positionClass = "toast-bottom-right"))
        }
        
        shinybusy::remove_modal_spinner()
        
      } else {
        tmp <- get_meta_replicated_outputs()
      }
      
      if (is.null(tmp) || !nrow(tmp)) {
        
        shinybusy::remove_modal_spinner()
        shinyFeedback::showToast(
          type = "error",
          message = paste("Replication failed; no new replicates",
                          "were added."),
          .options = list(
            timeOut = 4000,
            extendedTimeOut = 4500,
            progressBar = FALSE,
            closeButton = TRUE,
            preventDuplicates = TRUE,
            positionClass = "toast-bottom-right"))
        
        return(NULL)
      }
      
      rv$meta_tbl_replicates <<- dplyr::bind_rows(
        rv$meta_tbl_replicates, dplyr::distinct(tmp))
      
      summ <- rv$meta_tbl_replicates %>%
        dplyr::select("type", "m", "group",
                      "error", "error_lci", "error_uci") %>%
        dplyr::distinct() %>%
        dplyr::group_by(.data$type, .data$group) %>%
        dplyr::filter(.data$m == max(.data$m)) %>%
        dplyr::summarize(
          n = dplyr::n(),
          error_sd = stats::sd(.data$error, na.rm = TRUE),
          est = mean(.data$error, na.rm = TRUE),
          half = if (n > 1) {
            stats::qt(0.975, df = n - 1) * error_sd / sqrt(n)
          } else {
            NA_real_
          },
          lci = .data$est - .data$half,
          uci = .data$est + .data$half,
          .groups = "drop") %>%
        dplyr::ungroup()
      
      rv$metaErr <- summ %>%
        dplyr::filter(.data$group == "All") %>%
        dplyr::select("type", "group", "lci", "est", "uci")
      
      if (rv$grouped) {
        rv$metaErr_groups <- summ %>%
          dplyr::filter(.data$group != "All") %>%
          dplyr::select("type", "group", "lci", "est", "uci")
      }
      
    }) %>% # end of observe,
      bindEvent(input$run_meta_replicate)
    
    # PLOTS ---------------------------------------------------------------
    ## Rendering meta plot at the individual-level: -----------------------
    
    observe({
      if (length(rv$which_question) == 2)
        shinyjs::show(id = "metaOutput_target") else
          shinyjs::hide(id = "metaOutput_target")
      
    }) # end of observe
    
    output$metaPlot_all <- ggiraph::renderGirafe({
      req(rv$which_question, rv$simList, rv$simfitList,
          rv$truth, !is.null(rv$add_ind_var))
      req(length(rv$simList) == length(rv$simfitList))
      req(length(rv$simfitList) > 1)
      
      if (length(rv$which_question) == 2) {
        req(rv$set_analysis)
        set_analysis <- rv$set_analysis
      } else {
        set_analysis <- switch(rv$which_question,
                               "Home range" = "hr",
                               "Speed & distance" = "ctsd")
      }
      
      proceed <- TRUE
      if (set_analysis == "hr") {
        N1 <- extract_dof(rv$simfitList, "area")
        if (all(N1 < 0.001)) proceed <- NULL
      }
      
      if (set_analysis == "ctsd") {
        N2 <- extract_dof(rv$simfitList, "speed")
        if (all(N2 < 0.001)) proceed <- NULL
      }
      
      req(proceed)
      cov_lci <- cov_uci <- NA
      
      if (set_analysis == "hr") {
        req(rv$akdeList)
        outList <- rv$akdeList
        x_label <- "Home range area (in "
        
        truth_summarized <- get_expected_area(
          sigma = rv$sigma,
          ind_var = rv$add_ind_var,
          fit = if (rv$add_ind_var) rv$meanfitList else NULL,
          grouped = rv$grouped,
          groups = if (rv$grouped) rv$groups[[2]] else NULL,
          summarized = TRUE)
        
        truth <- truth_summarized[["All"]]$area
        if (rv$grouped) {
          truth_A <- truth_summarized[["A"]]$area
          truth_B <- truth_summarized[["B"]]$area
        }
        
        if (rv$add_ind_var) {
          fit <- rv$meanfitList[[1]]
          COV <- fit$COV
          
          if (!is.null(COV) && all(
            c("major", "minor") %in% rownames(COV))) {
            
            level <- 0.95
            lambda <- eigen(matrix(
              as.numeric(fit$sigma),
              nrow = 2, ncol = 2),
              symmetric = TRUE,
              only.values = TRUE)$values
            lambda <- pmin(pmax(lambda, 0), Inf)
            sigma_g <- sqrt(prod(lambda))
            k <- -2 * log(1 - level)
            area <- k * pi * sigma_g
            
            M <- fit$sigma@par[["major"]]
            m <- fit$sigma@par[["minor"]]
            lv <- (COV["major", "major"] / M^2 +
                     COV["minor", "minor"] / m^2 +
                     2 * COV["major", "minor"] / (M * m)) / 4
            lv <- max(lv, 0)
            z <- stats::qnorm(1 - (1 - level) / 2)
            cov_lci <- area * exp(-z * sqrt(lv))
            cov_uci <- area * exp(+z * sqrt(lv))
            
          }
        }
      }
      
      if (set_analysis == "ctsd") {
        req(rv$ctsdList)
        outList <- rv$ctsdList
        x_label <- "Movement speed (in "
        
        truth_summarized <- get_expected_speed(
          data = rv$simList,
          seed = rv$seedList,
          
          tau_p = rv$tau_p,
          tau_v = rv$tau_v,
          sigma = rv$sigma,
          
          ind_var = rv$add_ind_var,
          fit = if (rv$add_ind_var) rv$meanfitList else NULL,
          
          grouped = rv$grouped,
          groups = if (rv$grouped) rv$groups[[2]] else NULL,
          
          summarized = TRUE)
        
        truth <- truth_summarized[["All"]]
        if (rv$grouped) {
          truth_A <- truth_summarized[["A"]]
          truth_B <- truth_summarized[["B"]]
        }
      }
      
      req(length(outList) > 0)
      outList[sapply(outList, is.null)] <- NULL # drop NULLs
      out <- extract_outputs(
        outList,
        name = set_analysis,
        groups = if (rv$grouped) rv$groups[[2]] else NULL,
        si_units = FALSE, 
        meta = TRUE)
      req(out)
      
      if (rv$grouped) { x_shape <- c(15, 16, 17)
      } else { x_shape <- c(15, 16) }
      
      truth <- out$unit[[1]] %#% truth
      
      if (rv$add_ind_var) {
        if (set_analysis == "hr") {
          truthList <- get_expected_area(
            data = rv$simList,
            seed = rv$seedList,
            sigma = rv$sigma,
            
            ind_var = rv$add_ind_var,
            fit = if (rv$add_ind_var) rv$meanfitList else NULL,
            grouped = rv$grouped,
            groups = if (rv$grouped) rv$groups[[2]] else NULL)
          
          true_value <- lapply(
            truthList, function(x) out$unit[[1]] %#% x$area)
          names(true_value) <- names(truthList)
        }
        
        if (set_analysis == "ctsd") {
          true_value <- get_expected_speed(
            data = rv$simList,
            seed = rv$seedList,
            sigma = rv$sigma,
            
            ind_var = rv$add_ind_var,
            fit = if (rv$add_ind_var) rv$meanfitList else NULL,
            grouped = rv$grouped,
            groups = if (rv$grouped) rv$groups[[2]] else NULL)
          
          tmp_names <- names(true_value)
          tmp_list <- list()
          for (x in seq_along(true_value)) {
            tmp_list[[x]] <- out$unit[[1]] %#% true_value[[x]]
          }
          true_value <- tmp_list
          names(true_value) <- tmp_names
        }
        
        out_truth <- out
        for (id in names(true_value)) {
          out_truth$true_value[out$id == id] <- true_value[[id]]
        }
      }
      
      if (rv$grouped) {
        x_color <- c("black", "#77b131", "#009da0")
        truth_A <- out$unit[[1]] %#% truth_A
        truth_B <- out$unit[[1]] %#% truth_B
        out$group <- factor(out$group,
                            levels = c("All", "A", "B"))
      } else {
        x_color <- c("black", "#009da0")
      }
      
      if (!is.na(cov_lci) && !is.na(cov_uci)) {
        cov_lci <- out$unit[[1]] %#% cov_lci
        cov_uci <- out$unit[[1]] %#% cov_uci
      }
      
      f <- .3
      x_label <- paste0(x_label, out$unit[[1]], ")")
      p.all <- out %>%
        ggplot2::ggplot(
          ggplot2::aes(x = .data$est,
                       y = .data$id,
                       group = as.factor(.data$group),
                       color = as.factor(.data$group))) +
        
        ggplot2::geom_vline(xintercept = truth,
                            color = "black",
                            linewidth = 0.8,
                            linetype = "solid") +
        
        # { if (!is.na(cov_lci) && !is.na(cov_uci))
        #   ggplot2::geom_rect(
        #     data = data.frame(x1 = cov_lci, x2 = cov_uci,
        #                       y1 = -Inf, y2 = Inf),
        #     inherit.aes = FALSE,
        #     mapping = ggplot2::aes(
        #       xmin = .data$x1, xmax = .data$x2,
        #       ymin = .data$y1, ymax = .data$y2),
        #     fill = "black", alpha = 0.10)
        # } +
        
        { if (rv$grouped)
          ggplot2::geom_vline(xintercept = truth_A,
                              color = "#77b131",
                              linewidth = 0.7,
                              linetype = "solid")
        } +
        { if (rv$grouped)
          ggplot2::geom_vline(xintercept = truth_B,
                              color = pal$sea,
                              linewidth = 0.7,
                              linetype = "solid")
        } +
        
        ggplot2::geom_point(
          ggplot2::aes(shape = as.factor(.data$group)),
          size = 3) +
        
        ggplot2::geom_linerange(
          ggplot2::aes(xmin = .data$lci,
                       xmax = .data$uci),
          linewidth = 2,
          alpha = 0.5) +
        
        ggplot2::facet_grid(subject ~ ., 
                            switch = "y",
                            scales = "free_y",
                            space = "free_y") +
        
        { if (rv$add_ind_var)
          ggplot2::geom_point(
            data = out_truth,
            mapping = ggplot2::aes(
              x = as.numeric(.data$true_value),
              y = .data$id,
              group = as.factor(.data$group),
              fill = "True area"),
            size = 3,
            shape = 4) } +
        
        { if (rv$add_ind_var)
          ggplot2::scale_fill_manual(
            "Truth:", values = c("True area" = "black")) } +
        
        ggplot2::scale_color_manual("Group:", values = x_color) +
        ggplot2::scale_shape_manual("Group:", values = x_shape) +
        ggplot2::labs(x = x_label, y = "") +
        
        theme_movedesign(font_available = rv$is_font) +
        ggplot2::theme(
          strip.placement = "outside",
          legend.position = "none",
          axis.text.y = ggplot2::element_blank()) %>%
        suppressWarnings() +
        ggplot2::theme(legend.position = "bottom")
      
      ggiraph::girafe(
        ggobj = suppressWarnings(p.all),
        width_svg = 5.5, height_svg = max(2, length(rv$simList) * f),
        options = list(
          ggiraph::opts_selection(type = "none"),
          ggiraph::opts_toolbar(saveaspng = FALSE),
          ggiraph::opts_tooltip(
            opacity = 1,
            use_fill = TRUE),
          ggiraph::opts_hover(
            css = paste("fill: #1279BF;",
                        "stroke: #1279BF;",
                        "cursor: pointer;")))) %>%
        suppressWarnings()
      
    }) # end of renderGirafe, "metaPlot_all"
    
    ## Rendering meta plot at the group-level (if available): -------------
    
    output$metaPlot_groups <- ggiraph::renderGirafe({
      req(rv$grouped, rv$truth, !is.null(rv$metaList_groups))
      req(rv$metaEst, rv$metaList_groups[[3]], rv$metaEst_groups)
      
      if (length(rv$which_question) == 2) {
        req(rv$set_analysis)
        set_analysis <- rv$set_analysis
      } else {
        set_analysis <- switch(rv$which_question,
                               "Home range" = "hr",
                               "Speed & distance" = "ctsd")
      }
      
      # out <- rbind(rv$metaErr, rv$metaErr_groups) %>% 
      #   dplyr::filter(.data$type == set_analysis)
      #  out$truth <- rep(0, nrow(out))
      
      out <- rbind(rv$metaEst, rv$metaEst_groups) %>%
        dplyr::filter(.data$type == set_analysis)
      
      # x_label <- "Error (%)"
      if (set_analysis == "hr") {
        req(rv$akdeList)
        outList <- rv$akdeList
        name <- "area"
        x_label <- "Home range area (in "
        
        truth_summarized <- get_expected_area(
          sigma = rv$sigma,
          ind_var = rv$add_ind_var,
          fit = if (rv$add_ind_var) rv$meanfitList else NULL,
          grouped = rv$grouped,
          groups = rv$groups[[2]],
          summarized = TRUE)
        
        truth <- out$unit[[1]] %#% truth_summarized[["All"]]$area
        truth_A <- out$unit[[1]] %#% truth_summarized[["A"]]$area
        truth_B <- out$unit[[1]] %#% truth_summarized[["B"]]$area
      }
      
      if (set_analysis == "ctsd") {
        req(rv$ctsdList)
        outList <- rv$ctsdList
        name <- "speed"
        x_label <- "Movement speed (in "
        
        truth_summarized <- get_expected_speed(
          data = rv$simList,
          seed = rv$seedList,
          
          tau_p = rv$tau_p,
          tau_v = rv$tau_v,
          sigma = rv$sigma,
          
          ind_var = rv$add_ind_var,
          fit = if (rv$add_ind_var) rv$meanfitList else NULL,
          
          grouped = rv$grouped,
          groups = rv$groups[[2]],
          
          summarized = TRUE)
        
        truth <- out$unit[[1]] %#% truth_summarized[["All"]]
        truth_A <- out$unit[[1]] %#% truth_summarized[["A"]]
        truth_B <- out$unit[[1]] %#% truth_summarized[["B"]]
      }
      
      out <- out %>%
        dplyr::mutate(
          group = dplyr::recode(
            .data$group, "A" = "Group A", "B" = "Group B")) %>%
        dplyr::mutate(
          group = factor(
            .data$group, levels = c("All", "Group A", "Group B")))
      
      x_label <- paste0(x_label, as.character(out$unit[1]), ")")
      x_color <- c("black", "#77b131", pal$sea)
      x_shape <- c(15, 16, 17)
      x_linetype <- c("solid", "dotted", "dotted")
      f <- .65
      
      p.groups <- out %>% 
        ggplot2::ggplot(
          ggplot2::aes(x = .data$est,
                       y =  as.factor(.data$group),
                       shape = as.factor(.data$group),
                       group = as.factor(.data$group),
                       color = as.factor(.data$group))) +
        
        ggplot2::geom_vline(
          xintercept = truth,
          color = "black",
          linewidth = 0.8,
          linetype = "solid") +
        
        ggplot2::geom_vline(xintercept = truth_A,
                            color = "#77b131",
                            linewidth = 0.7,
                            linetype = "solid") +
        ggplot2::geom_vline(xintercept = truth_B,
                            color = pal$sea,
                            linewidth = 0.7,
                            linetype = "solid") +
        
        ggplot2::geom_point(size = 4.5) +
        ggplot2::geom_linerange(
          ggplot2::aes(xmin = .data$lci,
                       xmax = .data$uci),
          linewidth = 3,
          alpha = 0.5) +
        
        ggplot2::facet_grid(group ~ .,
                            switch = "y",
                            scales = "fixed",
                            space = "fixed") +
        
        ggplot2::labs(x = x_label, y = "") +
        
        # ggplot2::scale_x_continuous(labels = scales::percent) +
        ggplot2::scale_color_manual("Group:", values = x_color) +
        ggplot2::scale_shape_manual("Group:", values = x_shape) +
        
        theme_movedesign(font_available = rv$is_font) +
        ggplot2::theme(
          panel.spacing = ggplot2::unit(0, "lines"),
          strip.placement = "outside",
          legend.position = "none",
          axis.text.y = ggplot2::element_blank()) %>%
        suppressWarnings() +
        ggplot2::theme(legend.position = "bottom")
      
      ggiraph::girafe(
        ggobj = p.groups,
        width_svg = 5.5, height_svg = 3,
        options = list(
          ggiraph::opts_selection(type = "none"),
          ggiraph::opts_toolbar(saveaspng = FALSE),
          ggiraph::opts_tooltip(
            opacity = 1,
            use_fill = TRUE),
          ggiraph::opts_hover(
            css = paste("fill: #1279BF;",
                        "stroke: #1279BF;",
                        "cursor: pointer;")))) %>%
        suppressWarnings()
      
    }) # end of renderGirafe, "metaPlot_groups"
    
    ## Rendering plots for optimal population sample sizes: ---------------
    
    ## Moved to mod_viz_meta.R
    
    ## Rendering error plot of optimal search outputs (ratios): -----------
    
    output$metaPlot_m_ratio_optimal <- ggiraph::renderGirafe({
      req(rv$which_meta == "compare", rv$grouped)
      req(rv$meta_tbl, rv$which_m, rv$which_meta,
          rv$which_question, rv$set_analysis)
      req(length(rv$simList) > 1)
      
      rv$random <- FALSE
      
      plot_title <- NULL
      if (length(rv$which_question) > 1) {
        plot_title <- ifelse(rv$set_analysis == "hr",
                             "For home range:",
                             "For speed & distance:")
      }
      
      pal_values <- c("Yes" = pal$sea,
                      "Near" = pal$grn,
                      "No" = pal$dgr)
      
      get_analysis <- c()
      if ("Home range" %in% rv$which_question) {
        req(rv$akdeList)
        req(length(rv$akdeList) > 0)
        req(length(rv$simList) == length(rv$akdeList))
        get_analysis <- c(get_analysis, "hr")
      }
      
      if ("Speed & distance" %in% rv$which_question) {
        req(rv$ctsdList)
        req(length(rv$ctsdList) > 0)
        req(length(rv$simList) == length(rv$ctsdList))
        get_analysis <- c(get_analysis, "ctsd")
      }
      
      truth <- c()
      truthList <- .get_expected_values(rv, get_analysis)
      
      if (rv$set_analysis == "hr") {
        truth[["hr"]] <- truthList[["hr"]][["A"]]$area/
          truthList[["hr"]][["B"]]$area
      }
      
      if (rv$set_analysis == "ctsd") {
        truth[["ctsd"]] <- truthList[["ctsd"]][["A"]]/
          truthList[["ctsd"]][["B"]]
      }
      
      out_all <- rv$meta_tbl
      
      req(rv$metaList_groups)
      req(rv$metaList[[rv$set_analysis]])
      dodge_width <- .4
      
      is_subpop <- rv$metaList_groups[["intro"]][[
        rv$set_analysis]]$logs$subpop_detected
      is_final_subpop <- out_all %>%
        dplyr::filter(.data$type == rv$set_analysis) %>% 
        dplyr::filter(.data$group == "All") %>%
        dplyr::pull(.data$subpop_detected)
      is_final_subpop <- ifelse(is_final_subpop == "FALSE", "No", "Yes")
      # Note: this refers to finding subpops within the population.
      
      pal1 <- c("Yes" = pal$sea, "No" = pal$dgr)
      pal2 <- c("Yes" = pal$dgr, "No" = pal$sea)
      pal_values <- if(is_subpop) pal1 else pal2
      
      color_title <- "Sub-population detected?"
      
      if (rv$random) {
        req(rv$meta_tbl_resample)
        
        out <- rv$meta_tbl_resample %>% 
          dplyr::select(
            -c(.data$truth,
               .data$est, 
               .data$lci, 
               .data$uci,
               .data$error, 
               .data$error_lci, 
               .data$error_uci,
               .data$group)) %>%
          dplyr::filter(.data$type == rv$set_analysis) %>% 
          dplyr::mutate(m == as.integer(.data$m)) %>% 
          tidyr::drop_na(.data$ratio_est) %>% 
          dplyr::distinct()
        
        max_samples <- max(unique(out$sample))
        
        out_mean <- out %>% 
          dplyr::group_by(.data$type, .data$m) %>% 
          dplyr::summarize(
            n = dplyr::n(),
            ratio_est = mean(.data$ratio_est, na.rm = TRUE),
            ratio_lci = mean(.data$ratio_lci, na.rm = TRUE),
            ratio_uci = mean(.data$ratio_uci, na.rm = TRUE)) %>%
          dplyr::rowwise() %>%
          dplyr::mutate(
            color = dplyr::case_when(
              (.data$ratio_lci < truth[[rv$set_analysis]] &
                 .data$ratio_uci > truth[[rv$set_analysis]]) ~ "Yes",
              TRUE ~ "No")) %>% 
          quiet() %>% 
          suppressMessages() %>% 
          suppressWarnings()
        
        color_title <- "Sub-population detected?"
        plot_subtitle <- paste(
          "<b>Maximum number of samples:</b>", max_samples)
        
        out_mean$color <- is_final_subpop
        
        p.ratio.optimal <- out_mean %>% 
          ggplot2::ggplot(
            ggplot2::aes(x = as.factor(.data$m),
                         y = .data$ratio_est,
                         fill = .data$m,
                         color = .data$color)) +
          
          ggplot2::geom_hline(
            yintercept = truth[[rv$set_analysis]],
            linewidth = 0.3,
            linetype = "solid") +
          
          ggplot2::geom_jitter(
            data = out,
            mapping = ggplot2::aes(x = as.factor(.data$m),
                                   y = .data$ratio_est,
                                   color = .data$color),
            position = ggplot2::position_jitterdodge(dodge.width = 0.4),
            size = 2, color = "grey80", alpha = 0.9) +
          
          ggplot2::geom_linerange(
            ggplot2::aes(ymin = .data$ratio_lci,
                         ymax = .data$ratio_uci),
            show.legend = TRUE,
            position = ggplot2::position_dodge(width = 0.4),
            linewidth = 2.2, alpha = 0.3) +
          ggplot2::geom_point(
            position = ggplot2::position_dodge(width = 0.4),
            show.legend = TRUE,
            size = 3.5) +
          
          ggplot2::labs(
            title = plot_title,
            subtitle = plot_subtitle,
            x = "<i>Population</i> sample size, <i>m</i>",
            y = "Ratio (Group A / Group B)",
            color = color_title) +
          
          ggplot2::scale_y_continuous(breaks = scales::breaks_pretty()) +
          ggplot2::scale_color_manual(values = pal_values, drop = FALSE) +
          
          theme_movedesign(font_available = rv$is_font) +
          ggplot2::theme(
            legend.position = "bottom",
            plot.title = ggtext::element_markdown(
              size = 15, face = 2, hjust = 1,
              margin = ggplot2::margin(b = 2)),
            plot.subtitle = ggtext::element_markdown(
              size = 14, hjust = 1, margin = ggplot2::margin(b = 15))) +
          ggplot2::guides(fill = "none")
        
      } else {
        
        out <- out_all %>% 
          dplyr::select(
            -c(.data$truth,
               .data$est,
               .data$lci,
               .data$uci,
               .data$error, 
               .data$error_lci,
               .data$error_uci,
               .data$group)) %>%
          dplyr::filter(.data$type == rv$set_analysis) %>% 
          dplyr::distinct()
        req(all(!is.na(out$est)))
        req(nrow(out) > 0)
        
        out <- out %>%
          dplyr::group_by(.data$type) %>% 
          dplyr::rowwise() %>%
          dplyr::mutate(
            color = dplyr::case_when(
              (.data$ratio_lci < truth[[rv$set_analysis]] &
                 .data$ratio_uci > truth[[rv$set_analysis]]) ~ "Yes",
              TRUE ~ "No"))
        
        p.ratio.optimal <- out %>%
          ggplot2::ggplot(
            ggplot2::aes(x = as.factor(.data$m),
                         y = .data$ratio_est,
                         color = .data$color)) +
          
          ggplot2::geom_hline(
            yintercept = truth[[rv$set_analysis]],
            linewidth = 0.3,
            linetype = "solid") +
          ggplot2::geom_point(
            size = 4,
            position = ggplot2::position_dodge(width = dodge_width)) +
          ggplot2::geom_linerange(
            ggplot2::aes(ymin = .data$ratio_lci,
                         ymax = .data$ratio_uci),
            position = ggplot2::position_dodge(width = dodge_width)) +
          
          ggplot2::labs(
            title = plot_title,
            x = "Number of individuals",
            y = "Ratio (Group A / Group B)",
            color = color_title) +
          
          ggplot2::scale_y_continuous(breaks = scales::breaks_pretty()) +
          ggplot2::scale_color_manual(values = pal_values) +
          theme_movedesign(font_available = rv$is_font) +
          ggplot2::theme(
            legend.position = "bottom",
            plot.title = ggtext::element_markdown(
              size = 14, hjust = 1, margin = ggplot2::margin(b = 15)))
      }
      
      ggiraph::girafe(
        ggobj = p.ratio.optimal,
        width_svg = 5.5, height_svg = 4,
        options = list(
          ggiraph::opts_selection(type = "none"),
          ggiraph::opts_toolbar(saveaspng = FALSE),
          ggiraph::opts_tooltip(
            opacity = 1,
            use_fill = TRUE),
          ggiraph::opts_hover(
            css = paste("fill: #1279BF;",
                        "stroke: #1279BF;",
                        "cursor: pointer;")))) %>%
        suppressWarnings()
      
    }) %>% # end of renderGirafe, "metaPlot_m_ratio_optimal"
      bindEvent(list(input$run_meta,
                     input$run_meta_replicate,
                     rv$set_analysis))
    
    ## Rendering error plot of optimal search outputs (LOOCV): -----------
    
    output$metaPlot_m_loocv <- ggiraph::renderGirafe({
      req(rv$meta_tbl, rv$which_m, rv$which_meta,
          rv$which_question, rv$set_analysis)
      req(length(rv$simList) > 1)
      
      req(rv$meta_tbl_loocv)
      
      plot_title <- NULL
      if (length(rv$which_question) > 1) {
        plot_title <- ifelse(rv$set_analysis == "hr",
                             "For home range:",
                             "For speed & distance:")
      }
      
      pal_values <- c("Yes" = pal$sea,
                      "Near" = pal$grn,
                      "No" = pal$dgr)
      
      color_title <- "Sub-population detected?"
      
      out <- rv$meta_tbl_loocv %>% 
        dplyr::mutate(overlaps = dplyr::between(
          .data$error, -rv$error_threshold, rv$error_threshold)) %>% 
        dplyr::mutate(overlaps = factor(
          .data$overlaps, levels = c("TRUE", "FALSE"))) %>% 
        dplyr::distinct()
      
      p.loocv <- out %>%
        ggplot2::ggplot(
          ggplot2::aes(x = .data$x,
                       y = .data$error,
                       group = .data$group,
                       color = .data$overlaps)) +
        
        ggplot2::geom_hline(
          yintercept = rv$error_threshold,
          alpha = 0.5,
          linetype = "dotted", linewidth = 0.7) +
        ggplot2::geom_hline(
          yintercept = - rv$error_threshold,
          alpha = 0.5,
          linetype = "dotted", linewidth = 0.7) +
        
        ggplot2::geom_hline(
          yintercept = 0,
          linewidth = 0.3,
          linetype = "solid") +
        
        ggplot2::geom_point(
          position = ggplot2::position_dodge(width = 0.4),
          show.legend = TRUE,
          size = 2) +
        
        ggplot2::geom_linerange(
          ggplot2::aes(ymin = .data$error_lci,
                       ymax = .data$error_uci),
          show.legend = TRUE,
          position = ggplot2::position_dodge(width = 0.4),
          linewidth = 2.2, alpha = 0.3) +
        
        ggplot2::labs(
          title = "Leave-one-out cross-validation",
          x = "Individual removed",
          y = "Relative error (%)",
          color = paste0("Within error threshold (\u00B1",
                         rv$error_threshold * 100, "%)?")) +
        
        ggplot2::scale_x_continuous(breaks = scales::breaks_pretty()) +
        ggplot2::scale_y_continuous(labels = scales::percent,
                                    breaks = scales::breaks_pretty()) +
        theme_movedesign(font_available = rv$is_font) +
        ggplot2::theme(
          legend.position = "bottom",
          plot.title = ggtext::element_markdown(
            size = 14, hjust = 1, margin = ggplot2::margin(b = 15)))
      
      ggiraph::girafe(
        ggobj = p.loocv,
        width_svg = 5.5, height_svg = 4,
        options = list(
          ggiraph::opts_selection(type = "none"),
          ggiraph::opts_toolbar(saveaspng = FALSE),
          ggiraph::opts_tooltip(
            opacity = 1,
            use_fill = TRUE),
          ggiraph::opts_hover(
            css = paste("fill: #1279BF;",
                        "stroke: #1279BF;",
                        "cursor: pointer;")))) %>%
        suppressWarnings()
      
    }) %>% # end of renderGirafe, "metaPlot_m_loocv"
      bindEvent(list(input$run_meta,
                     input$run_meta_replicate,
                     rv$set_analysis))
    
    # TABLES --------------------------------------------------------------
    ## Rendering meta-analyses outputs: -----------------------------------
    
    output$metaTable_all <- reactable::renderReactable({
      req(rv$metaList, rv$sigma)
      req(length(rv$metaList) > 0)
      
      if (length(rv$which_question) == 2) {
        req(rv$set_analysis)
        req(length(rv$metaList) == 2)
        set_analysis <- rv$set_analysis
        
        if (set_analysis == "hr") req(rv$akdeList)
        if (set_analysis == "ctsd") {
          tmp_ctsd <- rv$ctsdList[!.check_for_inf_speed(rv$ctsdList)]
          req(length(tmp_ctsd) >= 2)
        }
      } else {
        set_analysis <- switch(rv$which_question,
                               "Home range" = "hr",
                               "Speed & distance" = "ctsd")
        
        if ("Home range" == rv$which_question) req(rv$akdeList)
        if ("Speed & distance" == rv$which_question) req(rv$ctsdList)
        
      }
      
      dt_meta <- as.data.frame(rv$metaList[[set_analysis]]$meta)
      tmpunit <- extract_units(rownames(dt_meta[1, ]))
      rownames(dt_meta)[[1]] <- paste0("Mean (", tmpunit, ")")
      
      # if (rv$grouped == rv$metaList[[1]]$logs$subpop_detected) {
      #   format_cov <- function(value, col) {
      #     color <- case_when(
      #       abs(value) == 0 ~ "#dd4b39",
      #       TRUE ~ "#000000")
      #     list(color = color)
      #   }
      # } else {
      #   format_cov <- function(value, col) {
      #     color <- case_when(
      #       abs(value) == 0 ~ "#000000",
      #       TRUE ~ "#dd4b39")
      #     list(color = color)
      #   }
      # }
      
      reactable::reactable(
        dt_meta,
        searchable = FALSE,
        highlight = FALSE,
        compact = FALSE,
        striped = TRUE,
        
        defaultColDef = reactable::colDef(
          headerClass = "rtable_header", align = "left",
          minWidth = 50),
        columns = list(
          low = reactable::colDef(
            minWidth = 40, name = "Low",
            # style = format_cov,
            format = reactable::colFormat(
              separators = TRUE, locale = "en-US", digits = 3)),
          est = reactable::colDef(
            minWidth = 40, name = "Est",
            # style = format_cov,
            format = reactable::colFormat(
              separators = TRUE, locale = "en-US", digits = 3)),
          high = reactable::colDef(
            minWidth = 40, name = "High",
            # style = format_cov,
            format = reactable::colFormat(
              separators = TRUE, locale = "en-US", digits = 3))
        ))
      
    }) # end of renderReactable, "metaTable_all"
    
    ## Rendering meta-analyses outputs (for groups): ----------------------
    
    output$metaTable_groups <- reactable::renderReactable({
      req(rv$metaList_groups[[3]],
          rv$set_analysis,
          input$metaInput_mod)
      
      out <- rv$metaList_groups[[2]][[rv$set_analysis]]$mods
      req(length(out) == 4)
      
      dt_out <- out[[input$metaInput_mod]]
      req(dt_out)
      
      reactable::reactable(
        dt_out,
        searchable = FALSE,
        highlight = FALSE,
        compact = FALSE,
        striped = TRUE,
        
        defaultColDef = reactable::colDef(
          headerClass = "rtable_header", align = "left"),
        columns = list(
          model = reactable::colDef(name = "Model"),
          delta_AICc = reactable::colDef(
            name = "\u0394AICc",
            minWidth = 80,
            style = function(value) {
              list(color = case_when(
                abs(value) > 2 ~ "black",
                TRUE ~ "#dd4b39"))},
            format = reactable::colFormat(
              separators = TRUE, locale = "en-US", digits = 3))
        ))
      
    }) # end of renderReactable, "metaTable_groups"
    
    ## Rendering simulation summary table: --------------------------------
    
    # output$metaTable_m <- reactable::renderReactable({
    #   req(rv$which_question)
    #   
    #   if (length(rv$which_question) == 2) {
    #     req(rv$set_analysis)
    #     set_analysis <- rv$set_analysis
    #   } else {
    #     set_analysis <- switch(rv$which_question,
    #                            "Home range" = "hr",
    #                            "Speed & distance" = "ctsd")
    #   }
    #   
    #   if (set_analysis == "hr") {
    #     req(rv$hr$tbl)
    #     out_dt <- rv$hr$tbl[, -1]
    #   }
    #   
    #   if (set_analysis == "ctsd") {
    #     req(rv$sd$tbl)
    #     out_dt <- rv$sd$tbl[, -1]
    #   }
    #   
    #   out_dt <- dplyr::select(out_dt, -.data$data)
    #   
    #   nms <- list(
    #     group = "Group:",
    #     taup = "\u03C4\u209A",
    #     dur = "Duration",
    #     dti = "Interval",
    #     n = "n",
    #     N1 = "N (area)",
    #     area = "Area",
    #     area_err = "Error",
    #     area_err_min = "Error (95% LCI)",
    #     area_err_max = "Error (95% UCI)")
    #   
    #   reactable::reactable(
    #     data = out_dt,
    #     compact = TRUE,
    #     highlight = TRUE,
    #     striped = TRUE,
    #     
    #     defaultPageSize = 5,
    #     paginationType = "jump",
    #     showPageSizeOptions = TRUE,
    #     pageSizeOptions = c(5, 10, 20),
    #     showPageInfo = FALSE,
    #     
    #     defaultColDef =
    #       reactable::colDef(
    #         headerClass = "rtable_header",
    #         align = "center",
    #         minWidth = 60),
    #     
    #     columns = list(
    #       data = reactable::colDef(
    #         name = nms[["data"]]),
    #       taup = reactable::colDef(
    #         minWidth = 80, name = nms[["taup"]],
    #         style = list(fontWeight = "bold")),
    #       dur = reactable::colDef(
    #         minWidth = 80, name = nms[["dur"]],
    #         style = list(fontWeight = "bold")),
    #       dti = reactable::colDef(
    #         minWidth = 80, name = nms[["dti"]],
    #         style = list(fontWeight = "bold")),
    #       n = reactable::colDef(
    #         name = nms[["n"]],
    #         style = format_num,
    #         format = reactable::colFormat(separators = TRUE,
    #                                       digits = 0)),
    #       N1 = reactable::colDef(
    #         minWidth = 80, name = nms[["N1"]],
    #         style = format_num,
    #         format = reactable::colFormat(separators = TRUE,
    #                                       digits = 1)),
    #       area = reactable::colDef(
    #         minWidth = 80, name = nms[["area"]]),
    #       
    #       area_err = reactable::colDef(
    #         minWidth = 80, name = nms[["area_err"]],
    #         style = format_perc,
    #         format = reactable::colFormat(percent = TRUE,
    #                                       digits = 1)),
    #       area_err_min = reactable::colDef(
    #         minWidth = 80, name = nms[["area_err_min"]],
    #         style = format_perc,
    #         format = reactable::colFormat(percent = TRUE,
    #                                       digits = 1)),
    #       area_err_max = reactable::colDef(
    #         minWidth = 80, name = nms[["area_err_max"]],
    #         style = format_perc,
    #         format = reactable::colFormat(percent = TRUE,
    #                                       digits = 1))
    #     ))
    #   
    # }) # end of renderReactable, "metaTable_m"
    
    ## Rendering meta-analyses outputs: -----------------------------------
    
    output$metaTable_m_optimal <- reactable::renderReactable({
      req(rv$which_question, rv$meta_tbl, rv$set_analysis)
      
      n_digits <- 1
      
      has_spread <- !is.null(rv$meta_tbl_replicates)
      
      if (has_spread) {
        dt_meta <- rv$meta_tbl_replicates %>%
          .summarize_error(error_threshold = rv$error_threshold,
                           conf_level = 0.95)
      } else {
        dt_meta <- rv$meta_tbl %>%
          dplyr::mutate(subpop = as.logical(.data$subpop_detected))
        dt_meta$subpop <- ifelse(dt_meta$subpop, "Yes", "No")
        subpop_col_def <- reactable::colDef(
          minWidth = 80, name = "Detected?")
      }
      
      if (has_spread) {
        
        if (rv$grouped) {
          req(rv$metaList_groups)
          meta_group_truth <- rv$metaList_groups[[
            "intro"]][[rv$set_analysis]]
          is_subpop <- meta_group_truth$logs$subpop_detected
        } else {
          if (rv$set_analysis == "hr") {
            variable <- "area"
          } else if (rv$set_analysis == "ctsd") {
            variable <- "speed"
          }
          
          tmp <- .capture_meta(rv$fitList, 
                               variable = variable,
                               units = FALSE, 
                               verbose = FALSE, 
                               plot = FALSE)
          req(tmp)
          is_subpop <- tmp$logs$subpop_detected
        }
        
        subpop_col_def <- reactable::colDef(
          minWidth = 80,
          name = "Detected?",
          style = function(value) format_subpop_perc(
            value, is_subpop = is_subpop),
          format = reactable::colFormat(
            separators = TRUE, locale = "en-US",
            percent = TRUE, digits = n_digits))
        
      }
      
      if (rv$grouped) {
        dt_meta <- dt_meta %>%
          dplyr::filter(.data$group != "All")
        .default_page_size <- 6
      } else {
        .default_page_size <- 5
      }
      
      dt_meta <- dt_meta %>%
        dplyr::filter(.data$type == rv$set_analysis) %>% 
        dplyr::select(-c(.data$overlaps, .data$type)) %>% 
        dplyr::select(
          .data$m,
          .data$error_lci,
          .data$error,
          .data$error_uci,
          .data$group,
          .data$subpop)
      
      nms <- list(
        m = "m",
        lci = "95% LCI",
        est = "Mean",
        uci = "95% UCI",
        subpop = "Detected?",
        group = "Group")
      
      colgroups <- list(
        reactable::colGroup(
          name = "Error",
          columns = c("error_lci", "error", "error_uci")))
      
      reactable::reactable(
        data = dt_meta,
        compact = TRUE,
        highlight = TRUE,
        striped = TRUE,
        
        defaultPageSize = .default_page_size,
        paginationType = "jump",
        showPageSizeOptions = TRUE,
        pageSizeOptions = c(5, 10, 20),
        showPageInfo = FALSE,
        
        defaultSorted = list(m = "asc", group = "asc"),
        defaultColDef = reactable::colDef(
          headerClass = "rtable_header",
          align = "center",
          minWidth = 60),
        
        columns = list(
          m = reactable::colDef(
            name = nms[["m"]]),
          error_lci = reactable::colDef(
            name = nms[["lci"]],
            style = function(value)
              format_perc(value, rv$error_threshold),
            format = reactable::colFormat(
              separators = TRUE, locale = "en-US",
              percent = TRUE, digits = n_digits)),
          error = reactable::colDef(
            name = nms[["est"]],
            style = function(value)
              format_perc(value, rv$error_threshold),
            format = reactable::colFormat(
              separators = TRUE, locale = "en-US",
              percent = TRUE, digits = n_digits)),
          error_uci = reactable::colDef(
            name = nms[["uci"]],
            style = function(value)
              format_perc(value, rv$error_threshold),
            format = reactable::colFormat(
              separators = TRUE, locale = "en-US",
              percent = TRUE, digits = n_digits)),
          subpop = subpop_col_def,
          group = reactable::colDef(
            name = nms[["group"]])),
        
        columnGroups = colgroups
        
      ) # end of reactable
      
    }) %>% # end of renderReactable, "metaTable_m_optimal"
      bindEvent(list(input$add_meta_table, 
                     rv$ctsdList,
                     rv$akdeList,
                     rv$meta_tbl,
                     rv$meta_tbl_replicates,
                     rv$set_analysis))
    
    ## Rendering error by population sample size (resamples): -------------
    
    output$metaTable_m_resample <- reactable::renderReactable({
      req(rv$set_analysis, rv$meta_tbl_resample)
      
      n_digits <- 1
      
      dt_meta <- rv$meta_tbl_resample %>%
        .summarize_error(error_threshold = rv$error_threshold,
                         conf_level = 0.95)
      
      if (rv$grouped) {
        dt_meta <- dplyr::filter(dt_meta, .data$group != "All")
        .default_page_size <- 6
      } else {
        .default_page_size <- 5
      }
      
      dt_meta <- dt_meta %>%
        dplyr::filter(.data$type == rv$set_analysis) %>%
        dplyr::select(
          .data$m,
          .data$error_lci,
          .data$error,
          .data$error_uci,
          .data$group)
      
      .err_col <- function(nm) {
        return(reactable::colDef(
          name = nm,
          style = function(value)
            format_perc(value, rv$error_threshold),
          format = reactable::colFormat(
            separators = TRUE, locale = "en-US",
            percent = TRUE, digits = n_digits)))
      }
      
      reactable::reactable(
        data = dt_meta,
        compact = TRUE,
        highlight = TRUE,
        striped = TRUE,
        
        defaultPageSize = .default_page_size,
        paginationType = "jump",
        showPageSizeOptions = TRUE,
        pageSizeOptions = c(5, 10, 20),
        showPageInfo = FALSE,
        
        defaultSorted = list(m = "asc", group = "asc"),
        defaultColDef = reactable::colDef(
          headerClass = "rtable_header",
          align = "center",
          minWidth = 60),
        
        columns = list(
          m = reactable::colDef(name = "m"),
          error_lci = .err_col("95% LCI"),
          error = .err_col("Mean"),
          error_uci = .err_col("95% UCI"),
          group = reactable::colDef(name = "Group")),
        
        columnGroups = list(
          reactable::colGroup(
            name = "Error",
            columns = c("error_lci", "error", "error_uci")))
        
      ) # end of reactable
      
    }) %>% # end of renderReactable, "metaTable_m_resample"
      bindEvent(list(rv$meta_tbl_resample,
                     rv$set_analysis))
    
    # BLOCKS --------------------------------------------------------------
    ## Outputs: -----------------------------------------------------------
    
    observe({
      req(rv$which_m, rv$metaErr,
          "Home range" %in% rv$which_question)
      
      mod_blocks_server(
        id = "metaBlock_hr",
        rv = rv, type = "hr", name = "metaErr")
      
    }) # end of observe
    
    output$metaBlock_hr_ratio <- shiny::renderUI({
      req(rv$grouped, rv$metaList_groups[[3]])
      
      meta <- rv$metaList_groups[[2]][["hr"]]
      req(!is.null(meta))
      
      observed_ratio <- .get_ratios(meta)
      observed_ratio
      
      return(tagList(
        p(style = "margin-top: 10px;"),
        parBlock(
          icon = "divide",
          header = "Ratio",
          value = paste0(round(observed_ratio$est, 1), ":1"),
          subtitle = paste0(
            scales::label_comma(.1)(observed_ratio$lci),
            ":1 \u2014 ", scales::label_comma(.1)
            (observed_ratio$uci), ":1"))
      ))
      
    }) # end of renderUI, "metaBlock_hr_ratio"
    
    observe({
      req(rv$metaErr,
          "Speed & distance" %in% rv$which_question)
      
      tmp <- dplyr::filter(rv$metaErr, .data$type == "ctsd")
      req(nrow(tmp) > 0)
      
      mod_blocks_server(
        id = "metaBlock_speed",
        rv = rv, type = "ctsd", name = "metaErr")
      
    }) # end of observe
    
    output$metaBlock_speed_ratio <- shiny::renderUI({
      req(rv$grouped, rv$metaList_groups[[3]])
      
      meta <- rv$metaList_groups[[2]][["ctsd"]]
      req(!is.null(meta))
      
      observed_ratio <- .get_ratios(meta)
      observed_ratio
      
      return(tagList(
        p(style = "margin-top: 10px;"),
        parBlock(
          icon = "divide",
          header = "Ratio",
          value = paste0(round(observed_ratio$est, 1), ":1"),
          subtitle = paste0(
            scales::label_comma(.1)(observed_ratio$lci),
            ":1 \u2014 ", scales::label_comma(.1)
            (observed_ratio$uci), ":1"))
      ))
      
    }) # end of renderUI, "metaBlock_speed_ratio"
    
    # HELP MODALS ---------------------------------------------------------
    ## Help modal: --------------------------------------------------------
    
    observe({
      
      shiny::showModal(
        shiny::modalDialog(
          title = h4(span("Resampling", class = "cl-sea"),
                     "individuals:"),
          
          fluidRow(
            style = paste("margin-right: 20px;",
                          "margin-left: 20px;"),
            
            p("To evaluate how individual estimates contribute to",
              "variation in the population-level mean, we repeatedly",
              "reassign individuals into new groups and re-estimate",
              "the mean across these resampled sets.",
              br(),
              "This approach reveals the spread of estimates and helps",
              "assess the robustness of the observed mean at lower",
              "population sample sizes."),
            
            h4(style = "margin-top: 30px;", "For more information:"),
            p(style = "font-family: var(--monosans);",
              "Silva, I., Fleming, C. H., Noonan, M. J.,",
              "Fagan, W. F. & Calabrese, J. M. (2025). Too few, too",
              "many, or just right? Optimizing sample sizes for",
              "population-level inferences in animal tracking",
              "projects (in prep).")
            
          ), # end of fluidRow
          
          footer = modalButton("Dismiss"),
          size = "m")) # end of modal
      
    }) %>% # end of observe,
      bindEvent(input$metaHelp_resample)
    
  }) # end of moduleServer
  
}

## To be copied in the UI
# mod_tab_meta_ui("tab_meta_1")

## To be copied in the server
# mod_tab_meta_server("tab_meta_1")
