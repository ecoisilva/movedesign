#' tab_report UI Function
#' 
#' @description Final report tab
#' @param id,input,output,session Internal parameters for {shiny}
#' 
#' @noRd
#' 
#' @importFrom shiny NS tagList
mod_tab_report_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      
      # [left column] -----------------------------------------------------
      
      div(class = "col-xs-12 col-sm-4 col-md-4 col-lg-2",
          
          div(class = "tabBox_noheaders",
              shinydashboardPlus::box(
                id = ns("repBox_details"),
                width = NULL,
                headerBorder = FALSE,
                
                div(class = "tabBox_main",
                    shinydashboard::tabBox(
                      id = ns("repTabs_details"),
                      width = NULL, side = "right",
                      
                      tabPanel(
                        title = "Settings:",
                        value = ns("repPanel_settings"),
                        icon = icon("hammer"),
                        
                        ### Research question(s) --------------------------
                        
                        uiOutput(outputId = ns("report_question")),
                        uiOutput(outputId = ns("report_device")),
                        p(style = "padding-top: 0px"),
                        
                        p(HTML("&nbsp;"),
                          "No. of tags:") %>%
                          tagAppendAttributes(class = 'label_split'),
                        fluidRow(
                          column(width = 12,
                                 verbatimTextOutput(
                                   outputId = ns("rep_n_sims"))
                          )), p(style = "padding-bottom: 5px;"),
                        p(style = "padding-top: 0px"),
                        
                        p(HTML("&nbsp;"),
                          "No. of failed tags:") %>%
                          tagAppendAttributes(id = 'failed_tags',
                                              class = 'label_split'),
                        fluidRow(
                          column(width = 12,
                                 verbatimTextOutput(
                                   outputId = ns("rep_n_sims_failed"))
                          )), p(style = "padding-bottom: 5px;"),
                        
                        uiOutput(outputId = ns("report_emulate")),
                        p(style = "padding-bottom: 5px;"),
                        
                        shinyWidgets::autonumericInput(
                          inputId = ns("ci"),
                          label = span("Credible intervals:",
                                       style = "align: left !important;"),
                          currencySymbol = "%",
                          currencySymbolPlacement = "s",
                          decimalPlaces = 0,
                          minimumValue = 0,
                          maximumValue = 100,
                          value = 95),
                        
                        shiny::actionButton(
                          inputId = ns("build_report"),
                          icon = icon("bookmark"),
                          label = "Build report",
                          width = "100%",
                          class = "btn-primary"),
                        p(style = "padding-bottom: 0px;"),
                        shiny::downloadButton(
                          outputId = ns("download_script"), 
                          label = "Download R script",
                          icon = shiny::icon("download"),
                          style = "width: 100%")
                        
                      ) # end of panel
                    )) # end of tabBox // repTabs_details
              ) # end of box // repBox_details
              
          ), # end of div (no headers)
          
          shinydashboardPlus::box(
            title = span("Home range:", class = "ttl-box"),
            id = ns("repBox_hr_err"),
            status = "info",
            width = NULL,
            solidHeader = FALSE,
            collapsible = FALSE,
            
            mod_blocks_ui(ns("repBlock_hrErr")),
            br()
            
          ), # end of box
          
          shinydashboardPlus::box(
            title = span("Speed:", class = "ttl-box"),
            id = ns("repBox_speed_err"),
            status = "info",
            width = NULL,
            solidHeader = FALSE,
            collapsible = FALSE,
            
            mod_blocks_ui(ns("repBlock_speedErr")),
            br()
            
          ), # end of box
          
          shinydashboardPlus::box(
            title = span("Distance:", class = "ttl-box"),
            id = ns("repBox_dist_err"),
            status = "info",
            width = NULL,
            solidHeader = FALSE,
            collapsible = FALSE,
            
            mod_blocks_ui(ns("repBlock_distErr")),
            br()
            
          ) # end of box
          
      ), # end of UI column (left)
      
      # [right column] ----------------------------------------------------
      
      div(class = "col-xs-12 col-sm-8 col-md-8 col-lg-10",
          
          ## Parameter information: ---------------------------------------
          
          div(class = "col-lg-6 no-padding-left tabBox_noheaders",
              shinydashboardPlus::box(
                id = ns("repBox_pars"),
                width = NULL,
                headerBorder = FALSE,
                
                shinydashboard::tabBox(
                  id = ns("repTabs_pars"),
                  width = NULL,
                  
                  tabPanel(title = "Species:",
                           value = ns("regPanel_species"),
                           icon = icon("paw"),
                           
                           splitLayout(
                             mod_blocks_ui(ns("repBlock_taup")),
                             mod_blocks_ui(ns("repBlock_tauv"))
                           ), mod_blocks_ui(ns("repBlock_sigma"))
                           
                  ), # end of panel (1 out of 2)
                  
                  tabPanel(title = "Sampling design:",
                           value = ns("repPanel_schedule"),
                           icon = icon("stopwatch"),
                           
                           splitLayout(
                             mod_blocks_ui(ns("repBlock_dur")),
                             mod_blocks_ui(ns("repBlock_dti")))
                           
                  ) # end of panel (2 out of 2)
                  
                ) # end of tabBox
              )), # end of box // regBox_pars
          
          div(class = "col-lg-6 no-padding-right tabBox_noheaders",
              shinydashboardPlus::box(
                id = ns("regBox_pars_sizes"),
                width = NULL,
                headerBorder = FALSE,
                
                shinydashboard::tabBox(
                  id = ns("repTabs_pars_size"),
                  width = NULL,
                  
                  tabPanel(title = "Sample sizes:",
                           value = ns("repPanel_sizes"),
                           icon = icon("calculator"),
                           
                           uiOutput(ns("repUI_sizes")))
                ) # end of tabBox
                
              ) # end of box // regBox_pars_sizes
          ) # end of div
      ), # end of UI column (right)
      
      ## Final report: ----------------------------------------------------
      
      div(class = "col-xs-12 col-sm-8 col-md-8 col-lg-10",
          
          shinydashboardPlus::box(
            title = span("General report:", class = "ttl-tab"),
            icon = fontawesome::fa(name = "box-archive",
                                   height = "21px",
                                   margin_left = "14px",
                                   margin_right = "8px",
                                   fill = "var(--sea-dark)"),
            id = ns("repBox_analyses"),
            width = NULL,
            headerBorder = FALSE,
            
            div(class = "col-report-left no-padding-left",
                uiOutput(ns("end_report"))),
            
            div(class = "col-report-right no-padding-right",
                
                div(id = "section-two_questions",
                    uiOutput(ns("end_report_both"))),
                
                div(id = ns("section-comparison"),
                    
                    p("Quick comparison with other",
                      wrap_none(span("designs", 
                                     class = "cl-sea"), "?")) %>%
                      tagAppendAttributes(class = "subheader"),
                    
                    column(width = 12, align = "center",
                           style = paste("z-index: 999;"),
                           uiOutput(ns("highlighting_reg"))),
                    
                    uiOutput(outputId = ns("reportPlots_error")),
                    uiOutput(ns("repPlotLegend3")),
                    uiOutput(ns("end_comparison"))
                    
                ) # end of div [section-comparison]
                
            ) # end of div
          ), # end of box, "repBox_analyses"
          
          shinydashboardPlus::box(
            title = span("Population-level inferences report:",
                         class = "ttl-tab"),
            icon = fontawesome::fa(name = "box-archive",
                                   height = "21px",
                                   margin_left = "14px",
                                   margin_right = "8px",
                                   fill = "var(--sea-dark)"),
            id = ns("repBox_meta"),
            width = NULL,
            headerBorder = FALSE,
            
            div(class = "col-report-left no-padding-left",
                shinyWidgets::radioGroupButtons(
                  inputId = ns("reportInput_target"),
                  width = "100%",
                  label = "Show outputs for:",
                  choices = c(
                    "Home range" = "hr",
                    "Speed & distance" = "ctsd"),
                  selected = "hr",
                  checkIcon = list(yes = icon("circle-check")),
                  justified = TRUE),
                mod_viz_meta_ui("viz_meta_2")),
            
            div(class = "col-report-right no-padding-right",
                uiOutput(ns("end_meta")))
            
          ) # end of box, "repBox_meta"
          
      ), # end of div
      
      # [bottom column] ---------------------------------------------------
      
      div(class = "col-xs-12 col-sm-12 col-md-12 col-lg-12",
          
          ## Tables: ------------------------------------------------------
          
          shinydashboardPlus::box(
            title = span("Tables:", class = "ttl-box"),
            id = ns("repBox_tables"),
            width = NULL,
            solidHeader = FALSE,
            
            reactable::reactableOutput(ns("endTable"))
            
          ) # end of box // tables
          
      ) # end of UI column (bottom)
      
    ) # end of fluidRow
  ) # end of tagList
}

#' tab_report Server Functions
#' 
#' @noRd
mod_tab_report_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    pal <- load_pal()
    
    # MAIN REACTIVE VALUES ------------------------------------------------
    
    rv$report <- reactiveValues()
    sims_hrange <- get_hrange_file()
    sims_speed <- get_speed_file()
    
    # DYNAMIC UI ELEMENTS -------------------------------------------------
    
    sd_is_valid <- reactive({
      if (is.null(rv$speedErr)) return(FALSE)
      if (!("est" %in% names(rv$speedErr))) return(FALSE)
      return(sum(is.finite(rv$speedErr$est)) > 0)
    })
    
    observe({
      req(rv$which_question)
      
      if (length(rv$which_question) == 1) {
        shinyjs::hide(id = "reportInput_target")
      } else {
        rv$set_analysis <- "hr"
        shinyjs::show(id = "reportInput_target")
      }
      
    }) %>% # end of observe,
      bindEvent(input$build_report)
    
    observe({
      rv$set_analysis <- input$reportInput_target
    }) %>% bindEvent(input$reportInput_target)
    
    ## Hide elements at start: --------------------------------------------
    
    shinyjs::hide(id = "end_comparison")
    shinyjs::hide(id = "repBox_hr_err")
    shinyjs::hide(id = "repBox_speed_err")
    shinyjs::hide(id = "repBox_dist_err")
    shinyjs::hide(id = "repBox_analyses")
    shinyjs::hide(id = "repBox_tables")
    shinyjs::hide(id = "repBox_meta")
    
    observe({
      req(rv$active_tab == 'report')
      
      rv$report$species <- NULL
      rv$report$schedule <- NULL
      rv$report$analyses <- NULL
      shinyjs::hide(id = "repBox_analyses")
      output$end_report <- renderUI({ NULL })
      output$end_report_both <- renderUI({ NULL })
      
    }) %>% # end of observe,
      bindEvent(rv$active_tab)
    
    ## Rendering research questions: --------------------------------------
    
    output$report_question <- renderUI({
      
      ui_hr <- staticBlock("Home range", active = FALSE)
      ui_sd <- staticBlock("Speed & distance", active = FALSE)
      
      out_ui <- tagList(ui_hr, ui_sd)
      
      if (!is.null(rv$which_question)) {
        if ("Home range" %in% rv$which_question) {
          ui_hr <- staticBlock("Home range", active = TRUE)
        }
        
        if ("Speed & distance" %in% rv$which_question) {
          ui_sd <- staticBlock("Speed & distance", active = TRUE)
        }
        out_ui <- tagList(ui_hr, ui_sd)
      }
      
      return(out_ui)
      
    }) # end of renderUI, "report_question"
    
    ## Rendering device limitations: --------------------------------------
    
    output$report_device <- renderUI({
      req(rv$which_limitations)
      
      if ("loss" %in% rv$which_limitations) {
        ui_loss <- staticBlock(
          paste0(rv$lost$perc * 100, "%"), active = TRUE)
      } else if (!("loss" %in% rv$which_limitations)) {
        ui_loss <- staticBlock("No data loss", active = FALSE)
      }
      
      if ("error" %in% rv$which_limitations) {
        ui_error <- staticBlock(paste(rv$error, "meters"), active = TRUE)
      } else if (!("error" %in% rv$which_limitations)) {
        ui_error <- staticBlock("No error", active = FALSE)
      }
      
      if ("limit" %in% rv$which_limitations) {
        ui_limit <- staticBlock(paste(rv$storage, "locations"),
                                type = "max", active = TRUE)
      } else if (!("limit" %in% rv$which_limitations)) {
        ui_limit <- staticBlock("No limit", active = FALSE)
      }
      
      out <- tagList(
        br(),
        span("Data loss:", class = "txt-label"), ui_loss,
        p(style = "margin-top: 5px; margin-bottom: 0px"),
        span("Location error:", class = "txt-label"), ui_error,
        p(style = "margin-top: 5px; margin-bottom: 0px"),
        span("Storage limit:", class = "txt-label"), ui_limit)
      
      return(out)
      
    }) # end of renderUI, "report_device"
    
    ## Rendering if uncertainty was propagated or not: --------------------
    
    output$report_emulate <- renderUI({
      
      ui <- staticBlock("Without individual variation", active = FALSE)
      
      if (req(rv$add_ind_var)) {
        ui <- staticBlock("With individual variation", active = TRUE)
      }
      
      out_ui <- tagList(ui)
      return(out_ui)
      
    }) # end of renderUI, "report_emulate"
    
    ## Rendering schedule comparison inputs: ------------------------------
    
    output$highlighting_reg <- renderUI({
      req(rv$which_question, rv$which_meta)
      req(rv$which_meta == "none")
      
      if ("Home range" %in% rv$which_question) {
        
        out <- out_hr <- shinyWidgets::pickerInput(
          inputId = ns("highlight_dur"),
          label = span("Sampling duration (in days):",
                       class = "txt-label"),
          choices = 2^seq(1, 12, by = 1),
          options = list(title = "(select here)"),
          width = "200px")
      }
      
      if ("Speed & distance" %in% rv$which_question) {
        
        dat <- sims_speed[[2]]
        out <- out_sd <- shinyWidgets::pickerInput(
          inputId = ns("highlight_dti"),
          label = span("Sampling interval:",
                       class = "txt-label"),
          choices = unique(dat$dti_notes),
          options = list(title = "(select here)"),
          width = "200px")
      }
      
      if (length(rv$which_question) > 1) {
        out <- tagList(out_hr, out_sd)
      }
      
      return(out)
      
    }) # end of renderUI, "highlighting_reg"
    
    observe({
      req(input$highlight_dur)
      rv$highlight_dur <- input$highlight_dur
    })
    
    observe({
      req(input$highlight_dti)
      rv$highlight_dti <- input$highlight_dti
    })
    
    ## Rendering number of simulations: -----------------------------------
    
    output$rep_n_sims <- renderText({
      req(rv$which_m, rv$simList)
      
      if (rv$which_m == "get_all") {
        req(rv$n_units)
        return(paste(rv$n_units, "tags"))
      } else {
        return(length(rv$simList))
      }
      
    }) # end of renderText, "rep_n_sims"
    
    output$rep_n_sims_failed <- renderText({
      req(length(rv$dev_failed) >= 0)
      
      if (any(rv$dev_failed)) {
        return(sum(rv$dev_failed, na.rm = TRUE))
      } else {
        return(0)
      }
      
    }) # end of renderText, "rep_n_sims_failed"
    
    # OPERATIONS ----------------------------------------------------------
    ## Credible intervals for home range estimation: ----------------------
    
    observe({
      req(rv$active_tab == 'report')
      req(rv$which_meta, rv$tau_p[[1]], rv$dur$value, rv$dur$unit)
      
      ci <- ifelse(is.null(input$ci), .95, input$ci/100)
      
      taup_unit <- "days"
      input_taup <- taup_unit %#% 
        rv$tau_p[[1]]$value[2] %#% rv$tau_p[[1]]$unit[2]
      input_dur <- taup_unit %#% rv$dur$value %#% rv$dur$unit
      
      if (rv$which_meta == "none") {
        dat <- sims_hrange[[1]] %>%
          dplyr::mutate(tau_p = round("days" %#% .data$tau_p, 1)) %>%
          dplyr::mutate(duration = round("days" %#% .data$duration, 1))
        
        out_taup <- dat$tau_p[which.min(abs(dat$tau_p - input_taup))]
        out_dur <- dat$dur[which.min(abs(dat$dur - input_dur))]
        
        newdat <- dat %>%
          dplyr::filter(.data$tau_p == out_taup) %>%
          dplyr::filter(.data$duration == out_dur)
        
      } else {
        req(rv$hr$tbl)
        
        newdat <- data.frame(
          tau_p = input_taup,
          duration = input_dur,
          error = rv$hr$tbl$area_err,
          error_lci = rv$hr$tbl$area_err_min, 
          error_uci = rv$hr$tbl$area_err_max)
        
        out_taup <- input_taup
        out_dur <- input_dur
      }
      
      rv$hr_coi <- data.frame(
        lci = min(newdat$error, na.rm = TRUE),
        est = mean(newdat$error, na.rm = TRUE),
        uci = max(newdat$error, na.rm = TRUE),
        ci = ci)
      
      # Credible intervals:
      rv$hr_cri <- .extract_cri(newdat$error, ci)
      
    }) # end of observe
    
    observe({ # For comparison with new duration:
      req(rv$highlight_dur > 0)
      shinyjs::show(id = "end_comparison")
      
      ci <- ifelse(is.null(input$ci), .95, input$ci/100)
      
      input_taup <- "days" %#% rv$tau_p[[1]]$value[2] %#%
        rv$tau_p[[1]]$unit[2]
      
      dat <- sims_hrange[[1]] %>%
        dplyr::mutate(tau_p = round("days" %#% .data$tau_p, 1)) %>%
        dplyr::mutate(duration = round("days" %#% .data$duration, 1))
      
      out_taup <- dat$tau_p[which.min(abs(dat$tau_p - input_taup))]
      out_dur <- as.numeric(rv$highlight_dur)
      
      newdat <- dat %>%
        dplyr::filter(.data$tau_p == out_taup) %>%
        dplyr::filter(.data$duration == out_dur)
      
      rv$hr_coi_new <- data.frame(
        lci = mean(newdat$error_lci, na.rm = TRUE),
        est = mean(newdat$error, na.rm = TRUE),
        uci = mean(newdat$error_uci, na.rm = TRUE),
        ci = ci)
      
      # Credible intervals:
      rv$hr_cri_new <- .extract_cri(newdat$error, ci)
      
    }) %>% # end of observe,
      bindEvent(rv$highlight_dur)
    
    ## Credible intervals for speed & distance estimation: ----------------
    
    observe({
      req(rv$active_tab == 'report')
      req(rv$which_meta, rv$tau_v, rv$dti$value, rv$dti$unit)
      
      ci <- ifelse(is.null(input$ci), .95, input$ci/100)
      
      input_tauv <- rv$tau_v[[1]]$value[2] %#% rv$tau_v[[1]]$unit[2]
      input_dur <- "days" %#% rv$dur$value %#% rv$dur$unit
      input_dti <- rv$dti$value %#% rv$dti$unit
      
      if (rv$which_meta == "none") {
        dat <- sims_speed[[1]] %>%
          dplyr::mutate(dur = round("days" %#% .data$dur, 0))
        
        out_tauv <- dat$tau_v[which.min(abs(dat$tau_v - input_tauv))]
        out_dti <- dat$dti[which.min(abs(dat$dti - input_dti))]
        out_dur <- dat$dur[which.min(abs(dat$dur - input_dur))]
        
        newdat <- dat %>%
          dplyr::filter(.data$tau_v == out_tauv) %>%
          dplyr::filter(.data$dur == out_dur) %>%
          dplyr::filter(.data$dti == out_dti)
        
      } else {
        req(rv$sd$tbl)
        
        newdat <- data.table::data.table(
          # tau_v = input_tauv,
          # dur = input_dur,
          # dti = input_dti,
          error = rv$sd$tbl$ctsd_err,
          error_lci = rv$sd$tbl$ctsd_err_min, 
          error_uci = rv$sd$tbl$ctsd_err_max)
      }
      
      rv$sd_coi <- data.frame(
        lci = mean(newdat$error_lci, na.rm = TRUE),
        est = mean(newdat$error, na.rm = TRUE),
        uci = mean(newdat$error_uci, na.rm = TRUE),
        ci = ci)
      
      # Credible intervals:
      if (sum(is.finite(newdat$error)) < 2) {
        rv$sd_cri <- data.frame(lci = NA, est = NA, uci = NA, ci = ci)
      } else {
        rv$sd_cri <- .extract_cri(newdat$error, ci)
      }
      
    }) # end of observe
    
    observe({ # For comparison with new interval:
      req(rv$highlight_dti > 0)
      shinyjs::show(id = "end_comparison")
      
      ci <- ifelse(is.null(input$ci), .95, input$ci/100)
      
      input_tauv <- rv$tau_v[[1]]$value[2] %#% rv$tau_v[[1]]$unit[2]
      
      dat <- sims_speed[[1]]
      
      out_tauv <- dat$tau_v[which.min(abs(dat$tau_v - input_tauv))]
      opts <- sims_speed[[1]] %>%
        dplyr::select(.data$dti, .data$dti_notes) %>%
        unique()
      out_dti <- fix_unit(
        opts$dti[match(rv$highlight_dti, opts$dti_notes)], "seconds")
      
      newdat <- dat %>%
        dplyr::filter(.data$tau_v == out_tauv) %>%
        dplyr::filter(.data$dti == out_dti$value)
      
      rv$sd_coi_new <- data.frame(
        lci = mean(newdat$error_lci, na.rm = TRUE),
        est = mean(newdat$error, na.rm = TRUE),
        uci = mean(newdat$error_uci, na.rm = TRUE),
        ci = ci)
      
      # Credible intervals:
      if (sum(is.finite(newdat$error)) < 2) {
        rv$sd_cri_new <- data.frame(
          lci = NA, est = NA, uci = NA, ci = ci)
      } else {
        rv$sd_cri_new <- .extract_cri(newdat$error, ci)
      }
      
    }) %>% # end of observe,
      bindEvent(rv$highlight_dti)
    
    # REPORT --------------------------------------------------------------
    
    observe({
      req(rv$which_question,
          rv$data_type,
          rv$is_analyses,
          rv$simList)
      
      proceed <- TRUE
      questions <- NULL
      
      if ("Home range" %in% rv$which_question) {
        req(rv$hr_completed)
        questions <- "Home range"
        
        if (is.null(rv$hr_cri) || is.null(rv$hrErr)) {
          
          shinyalert::shinyalert(
            type = "error",
            title = "Warning",
            text = tagList(span(
              "No", span("home range estimation", class = "cl-dgr"), 
              "outputs were generated for the final report."
            )),
            html = TRUE,
            size = "xs")
          
          msg_log(
            style = "error",
            message = paste(
              "No",
              msg_danger("home range estimation"),
              "outputs available."),
            detail = "Return to the 'Sampling design' tab.")
          proceed <- FALSE
        }
      }
      
      if ("Speed & distance" %in% rv$which_question) {
        req(rv$sd_completed)
        add_to <- ifelse(length(rv$which_question) > 1, ", ", "")
        questions <- paste0(questions, add_to, "Speed & distance")
        
        if (is.null(rv$is_ctsd)) {
          
          # shinyalert::shinyalert(
          #   type = "error",
          #   title = "Warning",
          #   text = tagList(span(
          #     "No", span("speed estimation", class = "cl-dgr"), 
          #     "outputs were generated for the final report."
          #   )),
          #   html = TRUE,
          #   size = "xs")
          
          msg_log(
            style = "error",
            message = paste(
              "No",
              msg_danger("speed estimation"),
              "outputs available."),
            detail = "Return to the 'Sampling design' tab.")
          proceed <- FALSE
        }
      }
      
      msg_log(
        style = "warning",
        message = paste0("Building ",
                         msg_warning("report"), "..."),
        detail = paste("Current question(s):", questions))
      
      boxnames <- c("analyses", "tables")
      for (i in 1:length(boxnames)) {
        shinyjs::show(id = paste0("repBox_", boxnames[i]))
      }
      
    }) %>% # end of observe,
      bindEvent(input$build_report)
    
    ### Reporting DATA: ---------------------------------------------------
    
    observe({
      req(rv$which_question,
          rv$data_type,
          rv$is_analyses,
          rv$simList)
      
      css_bold <- "font-weight: bold;"
      css_mono <- "font-family: var(--monosans);"
      
      if (length(rv$id) == 1) {
        out_id <- span(rv$id, class = "cl-grn")
      } else {
        out_id <- span(
          "multiple individuals",
          wrap_none("(", span(toString(rv$id),
                              class = "cl-grn"), ")"))
      }
      
      switch(rv$data_type,
             "selected" = {
               out_species <- span(
                 "These outputs are based on parameters",
                 "extracted from", out_id, "of the species", 
                 span(rv$species_common, class = "cl-grn"),
                 wrap_none("(", em(rv$species_binom), ")."))
             },
             "uploaded" = {
               out_species <- span(
                 "These outputs are based on parameters extracted",
                 "from ", out_id, "and species",
                 wrap_none(em(rv$species, class = "cl-grn"), "."))
             },
             "simulated" = {
               out_species <- span(
                 "These outputs are based on a",
                 span("simulated", class = "cl-grn"),
                 "dataset.")
             }
      ) # end of switch
      
      out_bias <- NULL
      if (rv$add_note) {
        out_bias <- span(
          style = paste(css_mono, css_bold),
          "However, due to ",
          span("very low effective sample sizes", class = "cl-dgr"),
          "of the", rv$data_type, "data, these parameters may not be",
          "accurate, and lead to negatively biased outputs.")
      }
      
      rv$report$species <- p(
        out_species, 
        span(# style = paste(css_bold), # css_mono, 
          "Please see",
          icon("paw", class = "cl-sea"),
          span("Species", class = "cl-sea"),
          "parameters for more details."),
        out_bias)
      
    }) %>% # end of observe,
      bindEvent(input$build_report)
    
    ### Reporting DESIGN: -------------------------------------------------
    
    observe({
      req(rv$which_question,
          rv$data_type,
          rv$is_analyses,
          rv$simList)
      
      N1 <- N2 <- NULL
      tau_p <- tau_p <- NULL
      tau_v <- tau_v <- NULL
      dur <- dur <- NULL
      dti <- dti <- NULL
      dur_unit <- dur_unit <- NULL
      dti_unit <- dti_unit <- NULL
      ideal_dti <- ideal_dti <- NULL
      ideal_dur <- ideal_dur <- NULL
      
      if ("Home range" %in% rv$which_question) req(rv$hr_completed)
      if ("Speed & distance" %in% rv$which_question) req(rv$sd_completed)
      
      pars <- .build_parameters(rv)
      list2env(pars, envir = environment())
      
      rv$hr_col <- rv$ctsd_col <- data.frame(
        hex = pal$sea,
        css = "cl-sea")
      
      if (dur$value <= ideal_dur$value) {
        rv$hr_col$hex <- pal$dgr
        rv$hr_col$css <- "cl-dgr"
      }
      
      if (!is.infinite(ideal_dti$value)) {
        
        if (dti$value <= ideal_dti$value) {
          diff_dti <- tau_v / (rv$dti$value %#% rv$dti$unit)
        } else {
          diff_dti <- 1 / (tau_v / (rv$dti$value %#% rv$dti$unit))
        }
        
        min_dti <- fix_unit(dti_unit %#% (tau_v * 3), dti_unit)
        
        if (dti$value > 3 * ideal_dti$value) {
          rv$ctsd_col$hex <- pal$dgr
          rv$ctsd_col$css <- "cl-dgr"
        }
        
        if ((dti$value %#% dti$unit) <= tau_v) {
          dti_text <- span(
            wrap_none("\u03C4", tags$sub("v"), "/",
                      round(diff_dti, 1)))
        } else {
          dti_text <- span(
            round(diff_dti, 1), icon(name = "xmark"),
            wrap_none("\u03C4", tags$sub("v")))
        }
      }
      
      ### For home range estimation:
      
      if ("Home range" %in% rv$which_question) {
        req(rv$hr_cri)
        
        out_schedule <- out_reg_hr <-
          p("The recommended",
            span("sampling duration", class = "cl-sea"),
            "for", span("home range", class = "cl-grn"),
            "estimation should be no less than 30",
            icon(name = "xmark"),
            span("position autocorrelation", class = "cl-sea"),
            wrap_none("parameter (\u03C4", tags$sub("p"), "),"),
            "or \u2248", wrap_none(ideal_dur$value, " ", ideal_dur$unit,
                                   css = "cl-grn", end = "."),
            "Your current duration is",
            round(dur$value / (dur$unit %#% tau_p), 0),
            icon(name = "xmark"), wrap_none("\u03C4", tags$sub("p")),
            "\u2248", wrap_none(dur$value, " ", dur$unit, ","),
            "resulting in an effective sample size equivalent to",
            N1, "independent locations.")
        
      } # end of "Home range"
      
      ## Speed and distance estimation:
      
      if ("Speed & distance" %in% rv$which_question) {
        req(rv$sd_cri)
        
        out_schedule <- out_reg_ctsd <-
          p("The ", span("sampling interval", class = "cl-sea"),
            "for", span("speed & distance", class = "cl-grn"),
            "estimation should ideally be near or less than the",
            span("velocity autocorrelation", class = "cl-sea"),
            wrap_none("parameter (", tags$sub("v"), "),"),
            "or \u2264", wrap_none(ideal_dti$value, " ", ideal_dti$unit,
                                   css = "cl-grn", end = "."),
            "Or, at a minimum, less than 3", icon(name = "xmark"),
            wrap_none("\u03C4", tags$sub("v")), "(\u2264",
            wrap_none(min_dti$value, " ", min_dti$unit, ")"),
            "for longer sampling durations.",
            "Your current interval (\u0394t) is",
            dti_text,
            "\u2248", wrap_none(dti$value, " ", dti$unit,
                                color = rv$ctsd_col[1], end = ","),
            "resulting in an effective sample size equivalent to",
            N2, "independently sampled velocities.")
        
      } # end of "Speed & distance"
      
      ### Both home range and speed & distance:
      
      if (length(rv$which_question) > 1)
        out_schedule <- tagList(out_reg_hr, out_reg_ctsd)
      
      rv$report$schedule <- out_schedule
      
    }) %>% # end of observe,
      bindEvent(input$build_report)
    
    ### Reporting OUTPUTS: ------------------------------------------------
    
    observe({
      req(rv$which_question,
          rv$data_type,
          rv$is_analyses,
          rv$simList)
      if (rv$which_meta != "none") req(rv$meta_tbl)
      
      N1 <- N2 <- NULL
      tau_p <- tau_p <- NULL
      tau_v <- tau_v <- NULL
      dur <- dur <- NULL
      dti <- dti <- NULL
      dur_unit <- dur_unit <- NULL
      dti_unit <- dti_unit <- NULL
      ideal_dti <- ideal_dti <- NULL
      ideal_dur <- ideal_dur <- NULL
      
      ci <- ifelse(is.null(input$ci), .95, input$ci/100)
      
      if ("Home range" %in% rv$which_question) {
        req(rv$hr_cri, rv$hrErr)
      }
      if ("Speed & distance" %in% rv$which_question) {
        is_ctsd <- FALSE
        if (!is.null(rv$is_ctsd)) {
          if (rv$is_ctsd) {
            req(rv$sd_cri, rv$speedErr)
            is_ctsd <- TRUE
          }
        }
      }
      
      css_bold <- "font-weight: bold;"
      css_mono <- "font-family: var(--monosans);"
      
      #### Initialize:
      
      out_analyses <- NULL
      rv$report$analyses <- NULL
      
      if ("Home range" %in% rv$which_question) 
        req(rv$hrEst, rv$hr_completed)
      if ("Speed & distance" %in% rv$which_question)
        req(rv$sd_completed)
      
      pars <- .build_parameters(rv)
      list2env(pars, envir = environment())
      
      if (rv$which_meta == "none") {
        txt_single <- span(
          style = paste(css_mono, css_bold),
          "To obtain credible intervals from multiple",
          "simulations, select a different",
          span("analytical target", class = "cl-sea"),
          "(mean of sampled population, or comparing population means)",
          "in the", icon("house", class = "cl-mdn"),
          span("Home", class = "cl-mdn"), "tab.")
        
      } else {
        
        txt_meta_more <- NULL
        if (rv$which_m != "get_all") {
          txt_meta_more <- span(
            style = paste(css_mono, css_bold),
            "Run more simulations in the corresponding",
            shiny::icon("compass-drafting", class = "cl-sea"),
            span("Analyses", class = "cl-sea"), "tab(s) to obtain",
            wrap_none(span("valid CIs", class = "cl-dgr"), "."))
        }
        
        txt_meta_no_ci <- span(
          "The number of tags was insufficient so credible",
          "intervals (CIs) could", span("not", class = "cl-dgr"),
          "be calculated.",
          txt_meta_more)
      }
      
      #### Home range estimation:
      
      if ("Home range" %in% rv$which_question) {
        
        hr_cri <- c(.err_to_txt(rv$hr_cri$lci),
                    .err_to_txt(rv$hr_cri$est),
                    .err_to_txt(rv$hr_cri$uci))
        
        txt_hr_uncertainty <- "estimation."
        if (!is.na(rv$hr_cri$lci) && !is.na(rv$hr_cri$uci))
          txt_hr_uncertainty <- ifelse(
            rv$hr_cri$uci < .3 & rv$hr_cri$lci > -.3,
            "estimation, and with low uncertainty.", 
            "estimation, but with high uncertainty.")
        
        opts_dur <- 2^seq(1, 12, by = 1)
        plot_dur <- opts_dur[which.min(abs(
          opts_dur - ("days" %#% dur$value %#% dur$unit)))]
        
        if (abs(rv$hr_cri$est) < rv$error_threshold &&
            (dur$value >= ideal_dur$value)) {
          rv$report$is_hr <- TRUE
          txt_hr <- span(
            # style = paste(css_bold), # css_mono, 
            "Your current sampling duration appears sufficient",
            "for home range", txt_hr_uncertainty)
          
        } else {
          rv$report$is_hr <- FALSE
          txt_hr <- span(
            # style = paste(css_bold), # css_mono, 
            "Your current sampling duration may be insufficient",
            "for home range estimation.")
        }
        
        txt_hr_extra <- NULL
        if (rv$which_meta == "none") txt_hr_extra <- txt_single
        else {
          
          if (!is.na(hr_cri[1]) && !is.na(hr_cri[3])) {
            txt_hr_extra <- span(
              "For each individual home range estimate,",
              "there is a", wrap_none(ci * 100, "%", css = "cl-blk"),
              "probability the relative error will lie between",
              wrap_none(hr_cri[1], "%", css = "cl-blk"),
              "and", wrap_none(hr_cri[3], "%", end = ".", css = "cl-blk"))
          } else txt_hr_extra <- txt_meta_no_ci
        }
        
        out_analyses <- out_hr <- p(
          txt_hr,
          txt_hr_extra)
        
      } # end of 'Home range'
      
      ## Speed and distance estimation:
      
      if ("Speed & distance" %in% rv$which_question) {
        
        if (is_ctsd) {
          req(rv$speedEst, rv$distEst)
          
          sd_cri <- c(round(rv$sd_cri$lci * 100, 1),
                      round(rv$sd_cri$est * 100, 0),
                      round(rv$sd_cri$uci * 100, 1))
          
          txt_sd_uncertainty <- "estimation."
          if (!is.na(rv$sd_cri$lci) && !is.na(rv$sd_cri$uci))
            txt_sd_uncertainty <- ifelse(
              rv$sd_cri$uci < .3 & rv$sd_cri$lci > -.3,
              "estimation, and with low uncertainty.", 
              "estimation, but with high uncertainty.")
        }
        
        dti_options <- sims_speed[[1]] %>%
          dplyr::select(.data$dti, .data$dti_notes) %>%
          unique()
        
        index_dti <- which.min(
          abs(dti_options$dti - (dti$value %#% dti$unit)))
        plotted_dti <- sub('^\\w+\\s\\w+\\s\\w+\\s', '',
                           dti_options[index_dti, 2])
        
        N2 <- rv$dev$N2
        if (is.list(rv$dev$N2)) N2 <- do.call(c, N2)
        N2 <- mean(N2, na.rm = TRUE)
        
        if (N2 >= 100) {
          rv$report$is_sd <- TRUE
          txt_sd <- span(
            # style = paste(css_bold), # css_mono, 
            "Your current sampling interval appears sufficient",
            "for speed & distance", txt_sd_uncertainty)
        } else if (N2 >= 30) {
          rv$report$is_sd <- FALSE
          txt_sd <- span(
            # style = paste(css_bold), # css_mono, 
            "Your current sampling interval may be sufficient",
            "for speed & distance estimation.")
        } else if (N2 > 0) {
          rv$report$is_sd <- FALSE
          txt_sd <- span(
            # style = paste(css_bold), # css_mono, 
            "Your current sampling interval may be insufficient",
            "for speed & distance estimation.")
        } else {
          rv$report$is_sd <- FALSE
          txt_sd <- span(
            # style = paste(css_bold), # css_mono, 
            "Your current sampling interval was too coarse",
            "for speed & distance estimation.")
        }
        
        if (is_ctsd) {
          txt_sd_extra <- NULL
          
          if (rv$which_meta == "none") txt_sd_extra <- txt_single
          else {
            if (!is.na(sd_cri[1]) && !is.na(sd_cri[3]))
              txt_sd_extra <- span(
                "There is a", wrap_none(ci * 100, "%", css = "cl-blk"),
                "probability that the relative error will lie within",
                wrap_none(sd_cri[1], "%", css = "cl-blk"), "and",
                wrap_none(sd_cri[3], "%", end = ".", css = "cl-blk"))
            else txt_sd_extra <- txt_meta_no_ci
          }
          
          txt_nsim <- .format_mean_error(rv, set_target = "ctsd")
          
          out_analyses <- p(
            txt_sd,
            txt_nsim,
            txt_sd_extra)
          
        } else {
          
          txt_sd_extra <- NULL
          if (is.na(hr_cri[1]) || 
              is.na(hr_cri[3])) txt_sd_extra <- txt_meta_no_ci
          
          out_analyses <- p(
            txt_sd, 
            txt_sd_extra)
        }
        
      } # end of "Speed & distance"
      
      req(length(rv$which_question) == 1)
      rv$report$analyses <- out_analyses
      
    }) %>% # end of observe,
      bindEvent(input$build_report)
    
    observe({
      req(length(rv$which_question) > 1,
          rv$hr_completed,
          rv$sd_completed,
          rv$simList)
      if (rv$which_meta != "none") {
        req(rv$metaErr, rv$meta_tbl) }
      
      #### Initialize:
      
      is_hr <- rv$report$is_hr
      is_sd <- rv$report$is_sd
      req(!is.null(is_hr), !is.null(is_sd))
      req(rv$hr_completed, rv$sd_completed)
      
      txt_hr_uncertainty <- NULL
      txt_sd_uncertainty <- NULL
      is_hr_ci <- FALSE
      is_sd_ci <- FALSE
      
      #### Styles:
      
      css_bold <- "font-weight: bold;"
      css_mono <- "font-family: var(--monosans);"
      
      #### For number of simulations:
      
      sufficient <- span("sufficient", class = "cl-sea")
      insufficient <- span("insufficient", class = "cl-dgr")
      
      if (length(rv$simList) > 1) {
        txt_nsim <- span(length(rv$simList), "simulations",
                         style = css_bold)
      } else {
        txt_nsim <- span("a", span("single", style = css_bold),
                         "simulation")
      }
      
      #### For home range estimation:
      
      hrErr_est <- hrErr_lci <- hrErr_uci <- NA
      if (rv$which_meta == "none") {
        hrErr_lci <- .err_to_txt(rv[["hrErr"]]$lci)
        hrErr_est <- .err_to_txt(rv[["hrErr"]]$est)
        hrErr_uci <- .err_to_txt(rv[["hrErr"]]$uci)
      } else {
        tmp <- rv$meta_tbl %>%
          dplyr::filter(.data$group == "All") %>%
          dplyr::filter(.data$type == "hr") %>%
          dplyr::slice(which.max(.data$m))
        hrErr_lci <- tmp[["error_lci"]]
        hrErr_est <- tmp[["error"]]
        hrErr_uci <- tmp[["error_uci"]]
      }
      
      if (length(rv$simList) > 1) {
        hrErr_lci <- .err_to_txt(rv$hr_cri$lci)
        hrErr_uci <- .err_to_txt(rv$hr_cri$uci)
        
        if (!is.na(hrErr_lci) && !is.na(hrErr_uci)) {
          txt_hr_uncertainty <- case_when(
            abs(hrErr_uci) > 50 && abs(hrErr_lci) > 50 ~
              "(with high uncertainty)",
            abs(hrErr_uci) > 10 && abs(hrErr_lci) > 10 ~
              "(with low uncertainty)",
            TRUE ~ "(with very low uncertainty)")
          
          is_hr_ci <- TRUE
        }
      }
      
      # Speed and distance errors:
      
      sdErr_est <- sdErr_lci <- sdErr_uci <- NA
      sd_unavailable <- !sd_is_valid()
      
      if (any(rv$dev$N2 > 0) && !sd_unavailable) {
        sdErr_lci <- .err_to_txt(rv[["speedErr"]]$lci)
        sdErr_est <- .err_to_txt(rv[["speedErr"]]$est)
        sdErr_uci <- .err_to_txt(rv[["speedErr"]]$uci)
        
        if (length(rv$simList) > 1) {
          req(rv$sd_cri)
          sdErr_lci <- round(rv$sd_cri$lci * 100, 1)
          sdErr_uci <- round(rv$sd_cri$uci * 100, 1)
          
          if (!is.na(sdErr_lci) && !is.na(sdErr_uci)) {
            txt_sd_uncertainty <- case_when(
              abs(sdErr_uci) > 50 && abs(sdErr_lci) > 50 ~
                "(with high uncertainty)",
              abs(sdErr_uci) > 10 && abs(sdErr_lci) > 10 ~
                "(with low uncertainty)",
              TRUE ~ "(with very low uncertainty)")
            
            is_sd_ci <- TRUE
          }
        }
      }
      
      if (is_hr & !is_sd) {
        out <- span(
          # style = paste(css_bold), # css_mono, 
          
          "Your current sampling schedule appears",
          sufficient, "for home range",
          ifelse(is_hr_ci,
                 wrap_none("estimation ", txt_hr_uncertainty, ","),
                 "estimation,"),
          "but", insufficient, "for speed & distance",
          ifelse(is_sd_ci,
                 wrap_none("estimation ", txt_sd_uncertainty, "."),
                 "estimation."))
        
        if (any(rv$dev$N2 == 0))
          out <- span(
            # style = paste(css_bold), # css_mono, 
            
            "Your current sampling schedule appears",
            sufficient, "for home range",
            ifelse(is_hr_ci,
                   wrap_none("estimation ", txt_hr_uncertainty, ","),
                   "estimation,"),
            "and is",
            span("inappropriate", class = "cl-dgr"),
            "for speed & distance",
            ifelse(is_sd_ci,
                   wrap_none("estimation ", txt_sd_uncertainty, "."),
                   "estimation."))
      }
      
      if (!is_hr & is_sd) {
        out <- span(
          # style = paste(css_bold), # css_mono, 
          
          "Your current sampling schedule may be",
          insufficient, "for home range",
          ifelse(is_hr_ci,
                 wrap_none("estimation ", txt_hr_uncertainty, ","),
                 "estimation,"),
          "but appears", sufficient, "for speed & distance",
          ifelse(is_sd_ci,
                 wrap_none("estimation ", txt_sd_uncertainty, "."),
                 "estimation."))
      }
      
      if (is_hr & is_sd) {
        out <- span(
          # style = paste(css_bold), # css_mono, 
          
          "Your current sampling schedule appears",
          sufficient, "for both home range",
          ifelse(is_hr_ci,
                 wrap_none("estimation ", txt_hr_uncertainty, ","),
                 "estimation,"),
          "and for speed & distance",
          ifelse(is_sd_ci,
                 wrap_none("estimation ", txt_sd_uncertainty, "."),
                 "estimation."))
      }
      
      if (!is_hr & !is_sd) {
        out <- span(
          # style = paste(css_bold), # css_mono, 
          
          "Your current sampling schedule may be",
          insufficient, "for both home range",
          ifelse(is_hr_ci,
                 wrap_none("estimation ", txt_hr_uncertainty, ","),
                 "estimation,"),
          "and for speed & distance",
          ifelse(is_sd_ci,
                 wrap_none("estimation ", txt_sd_uncertainty, "."),
                 "estimation."))
        
        if (any(rv$dev$N2 == 0))
          out <- span(
            # style = paste(css_bold), # css_mono, 
            
            "Your current sampling schedule may be",
            insufficient, "for home range",
            ifelse(is_hr_ci,
                   wrap_none("estimation ", txt_hr_uncertainty, ","),
                   "estimation,"),
            "and is",
            span("inappropriate", class = "cl-dgr"),
            "for speed & distance",
            ifelse(is_sd_ci,
                   wrap_none("estimation ", txt_sd_uncertainty, "."),
                   "estimation."))
      }
      
      if (sd_unavailable) {
        out <- span(
          out, br(), br(),
          span("Speed and distance could not be estimated",
               class = "cl-dgr"),
          "for this sampling design: the sampling interval is too",
          "long relative to the velocity autocorrelation timescale,",
          "so no valid estimates were produced.")
      }
      
      if (rv$which_meta == "none") {
        if (is.na(hrErr_lci) || is.na(hrErr_uci)) {
          out_hr_err <- span(
            ifelse(hrErr_est == 0, "less than 0.01%",
                   paste0(round(hrErr_est * 100, 1), "%")),
            "for home range estimation,")
        } else {
          out_hr_err <- span(
            ifelse(hrErr_est == 0, "less than 0.01%",
                   paste0(hrErr_est, "%")),
            paste0("[", hrErr_lci,
                   ", ", hrErr_uci, "%]"),
            "for home range estimation,")
        }
        
        if (sd_unavailable || is.na(sdErr_est)) {
          out_sd_err <- span(
            "and", span("could not be estimated", class = "cl-dgr"),
            "for speed.")
          
        } else if (is.na(sdErr_lci) || is.na(sdErr_uci)) {
          out_sd_err <- span(
            "and", ifelse(sdErr_est == 0, "less than 0.01%",
                          paste0(sdErr_est, "%")),
            "for speed estimation.")
        } else {
          out_sd_err <- span(
            "and", ifelse(sdErr_est == 0, "less than 0.01%",
                          paste0(sdErr_est, "%")),
            paste0("[", sdErr_lci,
                   ", ", sdErr_uci, "%]"),
            "for speed estimation.")
        }
        
      } else  {
        hrmetaErr <- dplyr::filter(rv$metaErr, .data$type == "hr")
        sdmetaErr <- dplyr::filter(rv$metaErr, .data$type == "ctsd")
        
        hrmetaErr$est <- .err_to_txt(hrmetaErr$est)
        sdmetaErr$est <- .err_to_txt(sdmetaErr$est)
        
        if (is.na(hrmetaErr$lci) || is.na(hrmetaErr$uci)) {
          out_hr_err <- span(
            ifelse(hrmetaErr$est == 0, "less than 0.01%",
                   paste0(hrmetaErr$est, "%")),
            "for home range estimation,")
          
        } else {
          
          hrmetaErr$lci <- .err_to_txt(hrmetaErr$lci)
          hrmetaErr$uci <- .err_to_txt(hrmetaErr$uci)
          
          out_hr_err <- span(
            ifelse(hrmetaErr$est == 0, "less than 0.01%",
                   paste0(hrmetaErr$est, "%")),
            paste0("[", hrmetaErr$lci,
                   ", ", hrmetaErr$uci, "%]"),
            "for home range estimation,")
        }
        
        .is_missing <- function(z) {
          length(z) != 1L || !is.finite(z)
        }
        
        if (.is_missing(sdmetaErr$est)) {
          out_sd_err <- span(
            "and could not be estimated for speed.")
          
        } else if (.is_missing(sdmetaErr$lci) ||
                   .is_missing(sdmetaErr$uci)) {
          out_sd_err <- span(
            "and", ifelse(sdmetaErr$est == 0, "less than 0.01%",
                          paste0(sdmetaErr$est, "%")),
            "for speed estimation.")
          
        } else {
          
          sdmetaErr$lci <- .err_to_txt(sdmetaErr$lci)
          sdmetaErr$uci <- .err_to_txt(sdmetaErr$uci)
          
          out_sd_err <- span(
            "and", ifelse(sdmetaErr$est == 0, "less than 0.01%",
                          paste0(sdmetaErr$est, "%")),
            paste0("[", sdmetaErr$lci,
                   ", ", sdmetaErr$uci, "%]"),
            "for speed estimation.")
        }
      }
      
      out_extra <- ""
      if (is.null(txt_hr_uncertainty)) {
        if (rv$which_meta == "none") {
          out_extra <- span(
            style = paste(css_bold),
            "To obtain credible intervals from multiple",
            "simulations, select a different",
            span("analytical target", class = "cl-sea"),
            "in the", icon("house", class = "cl-mdn"),
            span("Home", class = "cl-mdn"), "tab.")
        } else {
          
          out_extra_more <- NULL
          if (rv$which_m != "get_all") {
            out_extra_more <- span(
              style = paste(css_bold),
              "Run more simulations in the corresponding",
              shiny::icon("compass-drafting", class = "cl-sea"),
              span("Analyses", class = "cl-sea"), "tab to obtain",
              wrap_none(span("valid CIs", class = "cl-dgr"), "."))
          }
          
          out_extra <- span(
            "The number of tags was insufficient so credible",
            "intervals (CIs) could", span("not", class = "cl-dgr"),
            "be calculated.", 
            out_extra_more)
        }
      }
      
      out_analyses <- p(
        out,
        # "Your error estimate based on",
        # txt_nsim, "was", out_hr_err,
        # if (any(rv$dev$N2 > 0)) { out_sd_err
        # } else { span("but the sampling interval was",
        #               "too coarse to estimate speed.") },
        out_extra
      )
      
      rv$report$analyses <- out_analyses
      
    }) %>% # end of observe,
      bindEvent(input$build_report)
    
    ## Reporting META-ANALYSES: -------------------------------------------
    
    observe({
      req(rv$which_meta)
      
      if (rv$which_meta == "none") {
        shinyjs::hide(id = "end_meta")
      } else { shinyjs::show(id = "end_meta") }
      
    }) # end of observe
    
    output$end_meta <- renderUI({
      req(rv$which_meta != "none")
      req(rv$report$meta, !is.null(rv$grouped))
      
      div(id = "report_meta",
          style = paste("padding-left: 14px;",
                        "padding-right: 14px;"),
          tagList(rv$report$meta))
      
    }) # end of renderUI, "end_meta"
    
    observe({
      req(rv$active_tab == "report",
          rv$which_m, rv$which_meta != "none")
      
      rv$report$meta <- out_meta <- span("")
      
      req(!is.null(rv$add_ind_var), rv$metaList)
      if (rv$which_meta == "compare") {
        req(
          rv$grouped, rv$groups, rv$metaErr,
          rv$metaList, rv$metaList_groups[["is_final"]])
      }
      
      n <- group <- NULL
      out_targets <- out_truth <- out_coi <- out_cri <- NULL
      txt_target <- txt_title <- txt_ratio_order <- NULL
      txt_meta_link <- txt_stable <- NULL
      css_title <- NULL
      
      css_bold <- "font-weight: bold;"
      css_mono <- "font-family: var(--monosans);"
      css_bold_mono <- paste(css_mono, css_bold)
      
      n_tags <- switch(rv$which_m, get_all = rv$n_units, rv$n_sims)
      n_tags_final <- if (is.null(rv$n_tags_current))
        n_tags else rv$n_tags_current
      
      rv$is_report <- FALSE
      
      .errors_at_max <- function(tbl, target) {
        
        if (is.null(tbl) || !nrow(tbl)) return(numeric(0))
        out <- dplyr::filter(tbl, .data$type == target)
        if ("group" %in% names(out)) {
          out <- dplyr::filter(out, .data$group == "All")
        }
        if (!nrow(out)) return(numeric(0))
        out <- out %>%
          dplyr::filter(.data$m == max(.data$m)) %>%
          dplyr::pull(.data$error)
        
        return(out[is.finite(out)])
      }
      
      .all_within <- function(x, threshold) {
        if (!length(x)) return(NA)
        return(all(abs(x) <= threshold))
      }
      
      .add_threshold_columns <- function(df, threshold) {
        
        if (is.null(df) || !nrow(df)) {
          return(data.frame(
            err = NA,
            err_lci = NA,
            err_uci = NA,
            within_threshold = FALSE,
            overlaps_threshold = FALSE,
            status = "No"))
        }
        
        return(df %>%
                 dplyr::ungroup() %>%
                 dplyr::slice(1) %>%
                 dplyr::mutate(
                   within_threshold = is.finite(.data$err) &
                     abs(.data$err) <= threshold,
                   overlaps_threshold =
                     is.finite(.data$err_lci) &
                     is.finite(.data$err_uci) &
                     pmax(.data$err_lci, -threshold) <=
                     pmin(.data$err_uci, threshold),
                   status = dplyr::case_when(
                     .data$within_threshold ~ "Yes",
                     .data$overlaps_threshold ~ "Near",
                     TRUE ~ "No")))
      }
      
      .diagnose_target <- function(rv,
                                   target,
                                   tol = 0.05,
                                   error_threshold = 0.05,
                                   spread = NULL,
                                   n_converge = 10) {
        
        tbl <- rv$meta_tbl_replicates
        if (is.null(tbl) || !nrow(tbl)) return(NULL)
        
        tbl_t <- tbl %>%
          dplyr::filter(
            .data$type == target,
            .data$group == "All")
        
        if (!nrow(tbl_t)) return(NULL)
        
        m_at <- suppressWarnings(max(tbl_t$m, na.rm = TRUE))
        if (!is.finite(m_at)) return(NULL)
        
        x <- dplyr::filter(tbl_t, .data$m == m_at)$error
        x <- x[is.finite(x)]
        if (!length(x)) return(NULL)
        
        if (is.null(spread)) {
          spread <- if (length(x) >= 50L) "quantile" else "sd"
        }
        
        out <- .md_diagnostics(
          x = x,
          error_threshold = error_threshold,
          precision_width = 2 * error_threshold,
          n_min = n_converge,
          spread = spread,
          m = m_at)
        
        if (is.null(out) || !nrow(out)) return(NULL)
        
        out$verdict <- .md_verdict(out)
        return(as.list(out[1, ]))
      }
      
      list2env(.format_outputs(rv), envir = environment())
      
      min_reps <- 5
      error_threshold <- rv$error_threshold
      tol <- error_threshold
      
      txt_threshold <- paste0("error threshold of ",
                              error_threshold * 100, "%")
      
      if (rv$which_m == "set_m") {
        txt_meta_word <- "set population sample size"
        txt_meta_icon <- "compass-drafting"
        txt_meta_tabs <- "Analyses"
      } else if (rv$which_m == "get_m") {
        txt_meta_word <- "maximum population sample size"
        txt_meta_icon <- "layer-group"
        txt_meta_tabs <- "Meta-analyses"
      } else if (rv$which_m == "get_all") {
        txt_meta_word <- "maximum budget"
        txt_meta_icon <- "layer-group"
        txt_meta_tabs <- "Meta-analyses"
      }
      
      txt_meta_extra <- NULL
      if ((rv$which_m == "get_m" || rv$which_m == "get_all") &&
          is.null(rv$n_tags_current)) {
        txt_meta_extra <- p(
          style = "font-weight: 800; font-family: var(--monosans);",
          "If the", txt_meta_word, "was deemed",
          "insufficient, run additional tags in the",
          shiny::icon(txt_meta_icon, class = "cl-sea"),
          span(txt_meta_tabs, class = "cl-sea"), "tab.")
      }
      
      txt_meta_type <- "resamples"
      if (!is.null(rv$n_replicates)) {
        txt_meta_type <- "replicates"
      }
      
      txt_opener <- switch(
        rv$which_m,
        set_m = paste(
          "You specified", n_tags, "tags"),
        get_m = paste(
          "You specified a maximum of", n_tags, "tags and",
          paste0(rv$n_replicates, " replicates")),
        get_all = paste(
          "You specified", n_tags, "tags and",
          paste0(rv$n_replicates, " replicates")))
      
      # Keep only targets with usable outputs:
      
      .has_target <- function(tg) {
        has_meta <- !is.null(rv$metaList[[tg]]) &&
          !is.null(rv$metaList[[tg]]$meta) &&
          nrow(as.data.frame(rv$metaList[[tg]]$meta)) > 0
        
        has_reps <- !is.null(rv$meta_tbl_replicates) &&
          any(rv$meta_tbl_replicates$type == tg, na.rm = TRUE)
        
        return(has_meta || has_reps)
      }
      
      if (length(out_targets)) {
        out_targets <- out_targets[
          vapply(out_targets, .has_target, logical(1))]
      }
      
      if (!length(out_targets)) {
        rv$report$meta <- p(
          style = css_bold_mono,
          "Population-level results are",
          span("not available", class = "cl-dgr"),
          "for the current run \u2014 no target had enough valid",
          "individual estimates to run a meta-analysis.")
        return(NULL)
      }
      
      for (t in seq_along(out_targets)) {
        target <- out_targets[[t]]
        
        ## Diagnostics across replicates:
        
        diag_target <- .diagnose_target(
          rv, target,
          tol = tol,
          error_threshold = error_threshold,
          n_converge = min_reps)
        
        has_diag <- !is.null(diag_target)
        txt_meta_type <- ifelse(
          has_diag, "replicates", "resamples")
        
        ## Overall verdict:
        
        if (has_diag) {
          
          verdict <- diag_target$verdict
          is_stable <- isTRUE(diag_target$is_stable)
          
        } else {
          
          meta <- as.data.frame(rv$metaList[[target]]$meta)
          tmpunit <- extract_units(
            rownames(meta[grep("mean", rownames(meta)), ]))
          
          if (length(tmpunit) != 1 || is.na(tmpunit)) next
          if (is.null(out_truth[[target]])) next
          
          truth <- tmpunit %#% out_truth[[target]]
          
          meta_dt <- meta[1, ] %>%
            dplyr::mutate(
              err = (.data$est - truth) / truth,
              err_lci = (.data$low - truth) / truth,
              err_uci = (.data$high - truth) / truth) %>%
            dplyr::select(
              .data$err, .data$err_lci, .data$err_uci) %>%
            .add_threshold_columns(error_threshold)
          
          stable_src <- NULL
          
          is_stable <- if (rv$which_m == "set_m" &&
                           !is.null(rv$meta_tbl_resample)) {
            stable_src <- "resamples"
            .all_within(
              .errors_at_max(rv$meta_tbl_resample, target),
              error_threshold)
          } else if (rv$which_m == "get_all") {
            stable_src <- "estimates at the largest sample size"
            .all_within(
              .errors_at_max(rv$meta_tbl, target), error_threshold)
          } else {
            
            prev <- utils::tail(rv$err_prev[[target]], 5)
            prev <- prev[is.finite(prev)]
            
            if (!length(prev) || all(prev == 1)) {
              NA
            } else {
              stable_src <- "most recent runs"
              .all_within(prev, error_threshold)
            }
          }
          
          verdict <- dplyr::case_when(
            identical(meta_dt$status, "Yes") &&
              isTRUE(is_stable) ~ "sufficient",
            identical(meta_dt$status, "Yes") &&
              is.na(is_stable) ~ "unknown",
            identical(meta_dt$status, "Yes") ~ "imprecise",
            identical(meta_dt$status, "Near") ~ "inaccurate",
            TRUE ~ "inaccurate")
        }
        
        txt_stable <- if (isTRUE(is_stable) &&
                          rv$which_m == "get_m") {
          span(
            "If the recommended number of tags is close to",
            "(or equal to) the maximum, consider increasing",
            "the number of tags to reduce uncertainty.")
        }
        
        ## The three criteria the verdict is based on:
        
        txt_criteria <- NULL
        txt_fix <- span("\u2014 deploy more tags.")
        
        if (has_diag) {
          
          .lbl <- function(ok) {
            if (isTRUE(ok)) {
              span("met", class = "cl-sea-d")
            } else {
              span("not met", class = "cl-dgr")
            }
          }
          
          .num <- function(z) {
            if (length(z) != 1L || !is.finite(z)) return("N/A")
            return(paste0(.err_to_txt(z), "%"))
          }
          
          mu <- diag_target$err_mean
          
          .p_outside <- function(d) {
            
            if (isTRUE(is.finite(d$err_sd)) && d$err_sd > 0) {
              return(
                stats::pnorm(-error_threshold, d$err_mean,
                             d$err_sd) +
                  stats::pnorm(error_threshold, d$err_mean,
                               d$err_sd, lower.tail = FALSE))
            }
            
            if (isTRUE(is.finite(d$n_within)) &&
                isTRUE(d$n_reps > 0)) {
              return(1 - d$n_within / d$n_reps)
            }
            
            return(NA_real_)
          }
          
          rate_hi <- 1 - .p_outside(diag_target)
          
          sd_hi <- if (isTRUE(is.finite(diag_target$err_sd)) &&
                       isTRUE(diag_target$n_reps > 2)) {
            diag_target$err_sd * sqrt(
              (diag_target$n_reps - 1) /
                stats::qchisq(0.025,
                              df = diag_target$n_reps - 1))
          } else {
            NA_real_
          }
          
          rate_lo <- if (isTRUE(is.finite(sd_hi))) {
            1 - .p_outside(
              list(err_mean = diag_target$err_mean,
                   err_sd = sd_hi,
                   n_within = NA_real_,
                   n_reps = diag_target$n_reps))
          } else {
            NA_real_
          }
          
          txt_range <- isTRUE(is.finite(rate_lo)) &&
            abs(rate_hi - rate_lo) >= 0.01
          
          txt_rate <- if (!isTRUE(is.finite(rate_hi))) {
            span("an unknown share of the time.")
          } else if (!txt_range) {
            span(if (rate_hi < 0.10) "only",
                 wrap_none("~", .num(rate_hi), " of the time."))
          } else {
            span(
              if (rate_hi < 0.10) "only",
              wrap_none("~", .err_to_txt(rate_lo), "\u2013",
                        .num(rate_hi), " of the time."))
          }
          
          mean_ok <- length(mu) == 1L && is.finite(mu) &&
            abs(mu) <= error_threshold
          mean_said <- verdict %in% c("sufficient",
                                      "imprecise_borderline")
          
          m_now <- suppressWarnings(
            as.numeric(diag_target$m %||% n_tags_final))
          
          m_needed <- local({
            
            half <- diag_target$err_width / 2
            slack <- error_threshold - abs(mu)
            
            if (!isTRUE(is.finite(half)) ||
                !isTRUE(is.finite(m_now)) ||
                !isTRUE(m_now > 0)) {
              return(NA_real_)
            }
            
            if (!isTRUE(slack > 0)) return(Inf)
            if (!isTRUE(half > slack)) return(m_now)
            
            return(m_now * (half / slack)^2)
          })
          
          m_ratio <- if (isTRUE(is.finite(m_needed)) &&
                         isTRUE(m_now > 0)) {
            m_needed / m_now
          } else {
            Inf
          }
          
          txt_schedule <- switch(
            target,
            hr = "increase the sampling duration",
            ctsd = "shorten the sampling interval",
            "revisit the sampling schedule")
          
          txt_fix <- if (m_ratio <= 3) {
            span("\u2014 deploy more tags.")
          } else if (m_ratio <= 10) {
            span("\u2014 deploy more tags to improve it, or",
                 wrap_none(txt_schedule, "."))
          } else {
            span("\u2014", wrap_none(txt_schedule, ":"),
                 "more tags alone would not be enough.")
          }
          
          txt_criteria <- span(
            "Across", diag_target$n_reps,
            wrap_none(txt_meta_type, ", the mean error was"),
            if (mean_said) {
              wrap_none(.num(mu), ",")
            } else {
              span(wrap_none(.num(mu), ","),
                   if (mean_ok) "within the" else "outside the",
                   wrap_none(txt_threshold, ";"))
            },
            "with individual", txt_meta_type, "ranging from",
            .num(diag_target$err_min), "to",
            wrap_none(.num(diag_target$err_max), "."),
            
            "Taken together, a single study would land within the",
            "threshold", txt_rate,
            
            if (identical(verdict, "imprecise_borderline") ||
                identical(verdict, "sufficient")) {
              NULL
            } else if (isTRUE(diag_target$is_stable)) {
              paste(diag_target$n_reps, txt_meta_type,
                    "are enough to settle the mean.")
            } else {
              paste(diag_target$n_reps, txt_meta_type,
                    "are not yet enough to settle the mean.")
            })
        }
        
        ## Group comparisons (if requested):
        
        txt_meta_groups <- NULL
        if (rv$which_meta == "compare") {
          meta_group <- rv$metaList_groups[["final"]][[target]]
          meta_group_truth <- rv$metaList_groups[["intro"]][[target]]
          
          is_subpop_detected <- meta_group$logs$subpop_detected
          is_subpop <- meta_group_truth$logs$subpop_detected
          is_uncertain <- if (rv$data_type == "simulated") {
            FALSE
          } else {
            meta_group_truth$mods$subpop_detected[[2, 2]] < 2
          }
          
          txt_subpop <- if (is_uncertain) {
            span(
              "There was insufficient evidence in the",
              rv$data_type, "dataset to detect sub-populations.")
          } else if (is_subpop) {
            span("We expected to detect a sub-population",
                 "through meta-analyses.")
          } else {
            span("We expected no sub-populations to be detected",
                 "through meta-analyses.")
          }
          
          txt_subpop_cont <- if (is_uncertain) {
            "With the current parameters, sub-populations were"
          } else if (is_subpop == is_subpop_detected) {
            paste(
              "With the current parameters,",
              "sub-populations were indeed")
          } else {
            "However, sub-populations were"
          }
          
          col_subpop <- if (is_subpop == is_subpop_detected) {
            "cl-sea-d"
          } else {
            "cl-dgr"
          }
          
          det_label <- if (is_subpop_detected) {
            "detected"
          } else {
            "not detected"
          }
          
          txt_subpop_detected <- if (rv$data_type == "simulated") {
            span(txt_subpop_cont,
                 wrap_none(span(det_label, class = col_subpop), "."))
          } else {
            span(txt_subpop_cont,
                 span(det_label, class = col_subpop),
                 ifelse(is_uncertain,
                        "(though with \u0394AICc \uFF1C 2).",
                        "(\u0394AICc \uFF1E 2)."))
          }
          
          expected_ratio <- .get_ratios(meta_group_truth)
          observed_ratio <- .get_ratios(meta_group)
          ratio <- paste0(round(observed_ratio$est, 2), ":1")
          
          status_ratio <- list(
            truth =
              dplyr::between(
                observed_ratio$est,
                expected_ratio$lci,
                expected_ratio$uci),
            one_expected =
              expected_ratio$lci <= 1 & expected_ratio$uci >= 1,
            one_observed =
              observed_ratio$lci <= 1 & observed_ratio$uci >= 1)
          
          txt_ratio <- span(
            "The", txt_target[[target]], "ratio", txt_ratio_order,
            ifelse(
              status_ratio$one_observed,
              paste(
                "overlapped with one",
                "(i.e., no difference between groups)."),
              paste0(
                "did not overlap with one ",
                "(ratio point estimate of ",
                wrap_none(ratio, ")."))))
          
          sufficient_simulations <-
            status_ratio$truth &&
            (status_ratio$one_expected ==
               status_ratio$one_observed) &&
            !is.null(out_cri[[target]]) &&
            !is.na(out_cri[[target]][["lci"]]) &&
            !is.na(out_cri[[target]][["uci"]])
          
          suf_col <- if (sufficient_simulations) pal$sea else pal$dgr
          suf_txt <- ifelse(sufficient_simulations,
                            "sufficient", "insufficient")
          
          txt_simulations <- span(
            style = paste(css_mono, css_bold),
            "The number of individuals appears", suf_txt,
            "to obtain valid",
            wrap_none(txt_target[[target]],
                      color = suf_col, " ratios."))
          
          txt_meta_groups <- p(
            txt_subpop, txt_subpop_detected,
            txt_ratio, txt_simulations)
        }
        
        txt_repro <- if (has_diag) {
          span("redrawing the population returns an error of",
               "comparable magnitude.")
        } else {
          span("the mean error stayed within the threshold across",
               "the runs available, but there were too few",
               wrap_none(txt_meta_type,
                         " to assess Monte Carlo error."))
        }
        
        txt_no_gain <- if (has_diag) {
          span("Running additional replicates beyond this point",
               "is unlikely to meaningfully change the estimate.")
        }
        
        txt_imprecise_why <- if (has_diag) {
          span("the spread across", txt_meta_type,
               "reaches outside the threshold, so the result",
               "still depends on which individuals were tagged.")
        } else {
          span("the", stable_src %||% "runs available",
               "did not all stay within the threshold, so the",
               "result still depends on which individuals were",
               "tagged.")
        }
        
        txt_unknown_why <- if (has_diag) {
          span("Only", diag_target$n_reps, txt_meta_type,
               "are available, below the", min_reps,
               "needed to assess the",
               span("accuracy", class = "cl-dgr"), "and",
               span("precision", class = "cl-dgr"), "of mean",
               wrap_none(txt_target[[target]], "."))
        } else {
          
          acc_ok <- identical(meta_dt$status, "Yes")
          
          span("Mean", txt_target[[target]], "was",
               if (acc_ok) {
                 span("accurate", class = "cl-sea-d")
               } else {
                 span("not accurate", class = "cl-dgr")
               },
               wrap_none("(a mean error of ",
                         .err_to_txt(meta_dt$err), "%, against an ",
                         txt_threshold, ")."),
               "With a single run there is no spread across",
               "replicates at this population sample size, so",
               span("precision", class = "cl-dgr"),
               "cannot be assessed.")
        }
        
        txt_meta <- switch(
          verdict,
          
          "sufficient" = tagList(p(
            paste0(txt_opener, "."),
            "Under the current assumptions and an",
            wrap_none(txt_threshold, end = ","),
            "an", span("accurate", class = "cl-sea-d"), "and",
            span("precise", class = "cl-sea-d"),
            "estimate of mean", txt_target[[target]],
            "below this threshold may be achieved with",
            n_tags_final, "tags:",
            txt_repro,
            txt_criteria,
            txt_no_gain)),
          
          "imprecise" = tagList(p(
            paste0(txt_opener, "."),
            "Mean", txt_target[[target]], "was",
            span("accurate", class = "cl-sea-d"),
            "but",
            wrap_none(span("not precise", class = "cl-dgr"), ":"),
            txt_imprecise_why,
            txt_criteria,
            "Deploy more tags before relying on this estimate.")),
          
          "imprecise_borderline" = tagList(p(
            paste0(txt_opener, "."),
            "Mean", txt_target[[target]], "falls within the",
            wrap_none(txt_threshold, end = ","),
            "as does its prediction band.",
            txt_criteria,
            "The uncertainty around that band is",
            wrap_none(span("high", class = "cl-dgr"), ":"),
            "the data are consistent with a band up to",
            wrap_none("\u00b1", .num(diag_target$width_uci / 2),
                      " wide."),
            diag_target$n_reps, txt_meta_type,
            "are enough to settle the mean, and more are needed",
            "to characterize the variability between",
            wrap_none(txt_meta_type, "."))),
          
          "inaccurate" = tagList(p(
            paste0(txt_opener, "."),
            txt_criteria,
            "Adding", txt_meta_type,
            "or tags will not correct this: revisit the sampling",
            wrap_none(
              "schedule (",
              switch(target,
                     hr = "longer sampling duration",
                     ctsd = "shorter sampling interval",
                     "longer duration, or shorter interval"),
              ")."))),
          
          "uncovered" = tagList(p(
            paste0(txt_opener, "."),
            txt_criteria)),
          
          "unstable" = tagList(p(
            paste0(txt_opener, "."),
            "The", span("Monte Carlo error", class = "cl-dgr"),
            "of mean", txt_target[[target]], "is above tolerance:",
            "redrawing the population would change the answer, so",
            "neither accuracy nor precision can be read yet.",
            txt_criteria,
            "Run more replicates.")),
          
          "unknown" = tagList(p(
            paste0(txt_opener, "."),
            txt_unknown_why,
            txt_criteria,
            if (has_diag) {
              "Run more replicates before drawing a conclusion."
            } else {
              "Run replicates before drawing a conclusion."
            })),
          
          tagList(p(paste0(txt_opener, "."), txt_criteria)))
        
        txt_mean <- .format_mean_error(rv, set_target = target)
        
        show_stable <- if (length(rv$which_question) == 1) {
          txt_stable
        } else {
          NULL
        }
        
        txt_meta_cont <- switch(
          verdict,
          
          "sufficient" = p(
            style = css_bold_mono,
            txt_mean,
            "Current study design is",
            wrap_none("sufficient", color = pal$sea),
            "to estimate mean",
            wrap_none(txt_target[[target]], ""),
            "accurately and precisely.",
            show_stable),
          
          "imprecise" = p(
            style = css_bold_mono,
            txt_mean,
            "The design is accurate on average, but",
            wrap_none("not precise", color = pal$dgr),
            "\u2014 deploy more tags.",
            show_stable),
          
          "imprecise_borderline" = p(
            style = css_bold_mono,
            txt_mean,
            "Precision",
            wrap_none("cannot be called yet", color = pal$dgr),
            "\u2014 run more replicates.",
            show_stable),
          
          "inaccurate" = p(
            style = css_bold_mono,
            txt_mean,
            "The design is",
            wrap_none("not accurate", color = pal$dgr),
            "\u2014 more tags or replicates will not help; change",
            "the sampling schedule.",
            show_stable),
          
          "uncovered" = p(
            style = css_bold_mono,
            txt_mean,
            "The mean sits inside the threshold, but the spread",
            "across replicates carries the error",
            wrap_none("outside", color = pal$dgr),
            "it",
            txt_fix,
            show_stable),
          
          "unstable" = p(
            style = css_bold_mono,
            txt_mean,
            "Accuracy and precision",
            wrap_none("cannot be read", color = pal$dgr),
            "yet \u2014 Monte Carlo error is above tolerance; run",
            "more replicates.",
            show_stable),
          
          "unknown" = p(
            style = css_bold_mono,
            txt_mean,
            if (has_diag) {
              span("Accuracy and precision",
                   wrap_none("cannot be assessed",
                             color = pal$dgr),
                   "yet \u2014 run more replicates.")
            } else {
              span("Precision",
                   wrap_none("cannot be assessed",
                             color = pal$dgr),
                   "without replicates \u2014 run replicates.")
            },
            show_stable),
          
          p(style = css_bold_mono, txt_mean, show_stable))
        
        cri_available <-
          !is.null(out_cri[[target]]) &&
          !is.na(out_cri[[target]][["lci"]]) &&
          !is.na(out_cri[[target]][["uci"]]) &&
          rv$which_m != "get_all"
        
        if (cri_available && length(rv$which_question) == 1) {
          txt_meta_cont <- tagList(txt_meta_cont,
                                   br(), txt_meta_extra)
        }
        
        target_block <- tagList(
          span(txt_title[[target]], style = css_title),
          br(),
          p(txt_meta, txt_meta_cont, txt_meta_groups))
        
        if (t == 1) {
          out_meta <- target_block
        } else {
          out_meta <- tagList(out_meta, br(), target_block)
        }
        
      } # end of [t] loop
      
      txt_stable_footer <- NULL
      if (rv$which_m != "get_all" &&
          length(rv$which_question) > 1) {
        txt_stable_footer <- tagList(txt_stable,
                                     br(), txt_meta_extra)
      }
      
      rv$report$meta <- tagList(
        out_meta,
        p(style = "font-weight: 800; font-family: var(--monosans);",
          txt_stable_footer,
          txt_meta_link))
      
    }) # end of observe
    
    ## Rendering complete report: -----------------------------------------
    
    observe({
      req(rv$which_question,
          rv$report$species,
          rv$report$schedule)
      
      if (is.null(rv$report$analyses)) {
        shinyjs::hide(id = "repBox_analyses")
        shinyjs::hide(id = "section-comparison")
        
        m <- length(rv$simList)
        m <- paste(ifelse(m == 1, "one", m),
                   ifelse(m == 1, "simulation", "simulations"))
        
        if (rv$which_meta != "none") {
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
          
          msg_log(
            style = "error",
            message = paste(
              msg_danger("Insufficient simulations"),
              "to generate a report."),
            detail = "Return to the analyses tab(s).")
        }
      }
      
      req(rv$report$analyses)
      
      if (length(rv$which_question) > 1) {
        shinyjs::hide(id = "section-comparison")
      } else { shinyjs::show(id = "section-comparison") }
      
      is_both <- ifelse(length(rv$which_question) > 1, "Yes", "No")
      
      switch(
        is_both,
        "No" = {
          if (rv$which_question == "Home range") {
            output$end_report <- renderUI({
              
              out <- tagList(
                rv$report$species,
                rv$report$schedule,
                
                div(width = 12, align = "center",
                    style = "z-index: 999;",
                    
                    shinyWidgets::awesomeCheckbox(
                      inputId = ns("scale_density"),
                      label = span("Scaled density to 1", 
                                   icon("wrench")),
                      value = TRUE)),
                
                ggiraph::girafeOutput(
                  outputId = ns("repPlot_hr"),
                  width = "100%", height = "100%"),
                uiOutput(ns("repPlotLegend1")),
                
                # fluidRow(
                #   style = "text-align: center;",
                #   span("Precision of",
                #        wrap_none(span("designs",
                #                       class = "cl-sea"), ":")) %>%
                #     tagAppendAttributes(class = "subheader"),
                #   actionButton(
                #     inputId = ns("explain_precision"),
                #     icon = icon("circle-question"),
                #     label = NULL,
                #     style = paste("background-color: #fff;",
                #                   "color: black;",
                #                   "padding: 0;",
                #                   "margin: -5px 0 0 0;")) %>%
                #     bsplus::bs_attach_modal(id_modal = "modal_precision")
                # ), # end of fluidRow
                
                ggiraph::girafeOutput(
                  outputId = ns("repPlot_precision"),
                  width = "100%", height = "100%"),
                uiOutput(ns("repPlotLegend2")),
                
                rv$report$analyses) # end of tagList
              
            }) # end of renderUI, "end_report"
          } # end of hr only section
          
          if (rv$which_question == "Speed & distance") {
            output$end_report <- renderUI({
              
              out <- tagList(
                rv$report$species,
                rv$report$schedule,
                
                div(width = 12, align = "center",
                    style = "z-index: 999;",
                    
                    shinyWidgets::awesomeCheckbox(
                      inputId = ns("scale_density"),
                      label = span("Scaled density to 1", 
                                   icon("wrench")),
                      value = TRUE)),
                
                ggiraph::girafeOutput(
                  outputId = ns("repPlot_sd"),
                  width = "100%", height = "100%"),
                uiOutput(ns("repPlotLegend1")),
                
                # fluidRow(
                #   span("Precision of",
                #        wrap_none(span("designs",
                #                       class = "cl-sea"), ":")) %>%
                #     tagAppendAttributes(class = "subheader"),
                #   actionButton(
                #     inputId = ns("explain_precision"),
                #     icon = icon("circle-question"),
                #     label = NULL,
                #     style = paste("background-color: #fff;",
                #                   "color: black;",
                #                   "padding: 0;",
                #                   "margin: -5px 0 0 0;")) %>%
                #     bsplus::bs_attach_modal(
                #       id_modal = "modal_precision")
                # ), # end of fluidRow
                
                ggiraph::girafeOutput(
                  outputId = ns("repPlot_precision"),
                  width = "100%", height = "100%"),
                uiOutput(ns("repPlotLegend2")),
                
                rv$report$analyses) # end of tagList
              
            }) # end of renderUI, "end_report"
          } # end of sd only section
        },
        "Yes" = {
          
          output$end_report <- renderUI({
            out <- tagList(
              rv$report$species,
              rv$report$schedule,
              rv$report$analyses)
          })
          
          output$end_report_both <- renderUI({
            req(length(rv$which_question) > 1)
            
            out <- div(
              tagList(
                splitLayout(
                  cellWidths = c("50%", "50%"), 
                  tagList(
                    p(span("AKDE error", class = "cl-mdn")) %>%
                      tagAppendAttributes(class = "subheader"),
                    ggiraph::girafeOutput(
                      outputId = ns("repPlot_hr"),
                      width = "100%", height = "100%")), 
                  tagList(
                    p(span("CTSD error", class = "cl-mdn")) %>%
                      tagAppendAttributes(class = "subheader"),
                    ggiraph::girafeOutput(
                      outputId = ns("repPlot_sd"),
                      width = "100%", height = "100%"))),
                uiOutput(ns("repPlotLegend1")),
                
                # fluidRow(
                #   span("Precision of",
                #        wrap_none(span("designs",
                #                       class = "cl-sea"), ":")) %>%
                #     tagAppendAttributes(class = "subheader"),
                #   actionButton(
                #     inputId = ns("explain_precision"),
                #     icon = icon("circle-question"),
                #     label = NULL,
                #     style = paste("background-color: #fff;",
                #                   "color: black;",
                #                   "padding: 0;",
                #                   "margin: -5px 0 0 0;")) %>%
                #     bsplus::bs_attach_modal(
                #       id_modal = "modal_precision")
                # ), # end of fluidRow
                
                ggiraph::girafeOutput(
                  outputId = ns("repPlot_precision"),
                  width = "100%", height = "100%"),
                
                uiOutput(ns("repPlotLegend2")),
                
                # div(id = "report_meta",
                #     style = paste0("background-color: #f4f4f4;",
                #                    "padding: 20px;",
                #                    "margin-top: 20px;"),
                #     rv$report$meta)
                
              ) # end of tagList
            ) # end of div
            
          }) # end of renderUI, "end_report_both"
          
        }) # end of switch
      
      if (rv$which_meta == "none") {
        shinyjs::show(id = "section-highlight_dur")
        shinyjs::show(id = "section-highlight_dti")
        shinyjs::hide(id = "repBox_meta")
      } else {
        shinyjs::hide(id = "section-highlight_dur")
        shinyjs::hide(id = "section-highlight_dti")
        shinyjs::show(id = "repBox_meta")
      }
      
    }) %>% bindEvent(input$build_report)
    
    ## Reporting COMPARISON (if available): ------------------------------
    
    observe({
      out_comp <- out_comp_hr <- span("")
      
      ci <- ifelse(is.null(input$ci), .95, input$ci/100)
      
      if (length(rv$which_question) == 1 &
          "Home range" %in% rv$which_question) {
        req(rv$highlight_dur)
        
        highlighted_dur <- as.numeric(rv$highlight_dur)
        
        est <- .err_to_txt(rv$hr_cri_new$est)
        lci <- .err_to_txt(rv$hr_cri_new$lci)
        uci <- .err_to_txt(rv$hr_cri_new$uci)
        
        txt_level <- ifelse(
          rv$hr_cri_new$uci < .3 & rv$hr_cri_new$lci > -.3,
          "and with low", "but with high")
        
        ideal_dur <- fix_unit(
          ("days" %#% rv$tau_p[[1]]$value[2] %#%
             rv$tau_p[[1]]$unit[2]) * 10,
          "days")
        
        if (highlighted_dur >= ideal_dur$value) {
          out_comp <- out_comp_hr <- p(
            "Your new sampling duration would likely be sufficient",
            "for", span("home range", class = "cl-grn"),
            "estimation,", txt_level, "uncertainty:",
            "for a duration of",
            highlighted_dur, "days, there is a",
            wrap_none(ci * 100, "%", css = "cl-blk"),
            "probability that the relative error will lie within",
            wrap_none(lci, "%", css = "cl-blk"),
            "and", wrap_none(uci, "%", end = ".", css = "cl-blk"))
          
        } else {
          out_comp <- out_comp_hr <- p(
            "Your new sampling duration would likely be insufficient",
            "for", span("home range", class = "cl-grn"),
            "estimation.", br(),
            "For a duration of", highlighted_dur,
            "days, there is high uncertainty",
            wrap_none("(", ci * 100, "%", css = "cl-blk"),
            "probability that the relative error will lie within",
            wrap_none(lci, "%", css = "cl-blk"),
            "and", wrap_none(uci, "%", end = ").", css = "cl-blk"))
        }
      } # end of 'Home range'
      
      ## Speed and distance estimation:
      
      if (length(rv$which_question) == 1 &
          "Speed & distance" %in% rv$which_question) {
        req(rv$highlight_dti)
        
        opts <- sims_speed[[1]] %>%
          dplyr::select(.data$dti, .data$dti_notes) %>%
          unique()
        
        highlighted_dti <- opts$dti[
          match(rv$highlight_dti, opts$dti_notes)]
        out_dti <- fix_unit(highlighted_dti, "seconds", convert = TRUE)
        
        est <- .err_to_txt(rv$sd_cri_new$est)
        lci <- .err_to_txt(rv$sd_cri_new$lci)
        uci <- .err_to_txt(rv$sd_cri_new$uci)
        
        txt_level <- ifelse(
          rv$sd_cri_new$uci < .3 & rv$sd_cri_new$lci > -.3,
          "and with low", "but with high")
        
        ideal_dti <- fix_unit(
          (rv$tau_v[[1]]$value[2] %#% 
             rv$tau_v[[1]]$unit[2]) / 3, "seconds")
        
        if (highlighted_dti <= ideal_dti$value) {
          out_comp <- out_comp_sd <- p(
            "Your new sampling interval would likely be sufficient",
            "for", span("speed & distance", class = "cl-grn"),
            "estimation,", txt_level, "uncertainty:",
            "for a sampling interval of",
            wrap_none(out_dti$value, " ", out_dti$unit, ", there"),
            "is a", wrap_none(ci * 100, "%", css = "cl-blk"),
            "probability that the relative error will lie within",
            wrap_none(lci, "%", css = "cl-blk"),
            "and", wrap_none(uci, "%", end = ".", css = "cl-blk"))
          
        } else {
          out_comp <- out_comp_sd <- p(
            "Your new sampling interval would likely be insufficient",
            "for", span("speed & distance", class = "cl-grn"),
            "estimation. For a sampling interval of",
            wrap_none(out_dti$value, " ", out_dti$unit, ", there is"),
            "high uncertainty",
            wrap_none("(", ci * 100, "%", css = "cl-blk"),
            "probability that the relative error will lie within",
            wrap_none(lci, "%", css = "cl-blk"),
            "and", wrap_none(uci, "%", end = ").", css = "cl-blk"))
        }
        
      } # end of "Speed & distance"
      
      ### Both home range and speed & distance:
      
      if (length(rv$which_question) > 1) {
        out_analyses <-
          span("Your new sampling schedule (...)",
               "for", span("home range", class = "cl-grn"), "...",
               "for", span("speed & distance", class = "cl-grn"), "...")
      }
      
      output$end_comparison <- renderUI({
        div(id = "report_comparison",
            style = paste0("background-color: #f4f4f4;",
                           "padding: 20px;",
                           "margin-top: 20px;"),
            out_comp)
        
      }) # end of renderUI, "end_comparison"
      
    }) # end of observe
    
    # PLOTS ---------------------------------------------------------------
    ## Rendering density plots: -------------------------------------------
    
    output$repPlotLegend1 <- renderUI({
      req(rv$which_question, rv$which_meta, input$ci)
      req(rv$tau_p[[1]], rv$tau_v[[1]], rv$dur, rv$dti)
      
      if (rv$which_meta == "none") {
        m <- 400
        txt_m <- paste("of", m, "simulations")
      } else {
        if (is.null(rv$meta_tbl_replicates)) {
          m <- length(rv$simList)
          txt_m <- paste("of", m, "tags")
        } else {
          req(rv$meta_tbl_replicates)
          m <- nrow(rv$dev$tbl)
          if (is.null(rv$n_tags_current)) {
            txt_m <- paste0("of ", m, " simulations ",
                            "(", rv$n_replicates,
                            " replicates \u00D7 ",
                            rv$n_sims, " tags)")
          } else {
            txt_m <- paste0("of ", m, " simulations ",
                            "(", rv$n_replicates,
                            " replicates \u00D7 ",
                            rv$n_tags_current, " tags)")
          }
        }
      }
      
      taup_unit <- ifelse(rv$which_meta == "none", 
                          "days", rv$tau_p[[1]]$unit[2])
      
      input_taup <- taup_unit %#% 
        rv$tau_p[[1]]$value[2] %#% rv$tau_p[[1]]$unit[2]
      input_tauv <- rv$tau_v[[1]]$value[2] %#% rv$tau_v[[1]]$unit[2]
      input_dur <- taup_unit %#% rv$dur$value %#% rv$dur$unit
      input_dti <- rv$dti$value %#% rv$dti$unit
      
      dt_hr <- sims_hrange[[1]] %>%
        dplyr::mutate(tau_p = round("days" %#% .data$tau_p, 1)) %>%
        dplyr::mutate(duration = round("days" %#% .data$duration, 1))
      
      out_taup <- dt_hr$tau_p[which.min(abs(dt_hr$tau_p - input_taup))]
      
      if (rv$which_meta != "none") {
        taup_unit <- fix_unit(input_taup, taup_unit)$unit
        tmp_value <- fix_unit(input_dur, "days", convert = TRUE)
        dur_for_hr <- paste0(round(tmp_value$value, 1),
                             " ", tmp_value$unit, ",")
      } else {
        tmp_value <- dt_hr$dur[which.min(abs(dt_hr$dur - input_dur))]
        tmp_value <- fix_unit(tmp_value, "days", convert = TRUE)
        dur_for_hr <- paste(
          tmp_value$value, " ", tmp_value$unit, ",")
      }
      
      dt_sd <- sims_speed[[1]] %>%
        dplyr::mutate(dur = round("days" %#% .data$dur, 1))
      out_tauv <- dt_sd$tau_v[which.min(abs(dt_sd$tau_v - input_tauv))]
      out_tauv <- fix_unit(out_tauv, "seconds", convert = TRUE)
      tauv_unit <- out_tauv$unit
      dur_for_sd <- dt_sd$dur[which.min(abs(dt_sd$dur - input_dur))]
      
      dt_sd <- sims_speed[[1]] %>%
        dplyr::select(.data$dti, .data$dti_notes) %>%
        unique()
      out_dti <- dt_sd$dti[which.min(abs(dt_sd$dti - input_dti))]
      dti_for_sd <- dt_sd$dti_notes[match(out_dti, dt_sd$dti)]
      
      txt_highlight <- ""
      
      add_txt_highlight <- FALSE
      if (!is.null(rv$highlight_dur)) {
        if (rv$highlight_dur != "") add_txt_highlight <- TRUE
      }
      
      if (!is.null(rv$highlight_dti)) {
        if (rv$highlight_dti != "") add_txt_highlight <- TRUE
      }
      
      if (add_txt_highlight) {
        txt_highlight <- span(
          "The comparison requested is in",
          wrap_none(
            fontawesome::fa("diamond", fill = "black"),
            " in ", span("black", style = "color: black;"), "."))
      }
      
      txt_now <- NULL
      if (rv$which_meta == "none") {
        txt_now <- tagList(
          "Your simulation(s)' median",
          "error is the circle", wrap_none(
            "(", fontawesome::fa("circle", prefer_type = "solid",
                                 fill = pal$sea_d), ")"),
          "in", wrap_none(span("darker blue",
                               class = "cl-sea-d"), "."),
          txt_highlight)
      }
      
      if (length(rv$which_question) > 1) {
        if (rv$which_meta == "none") {
          sim_hr_details <- paste0(
            "movement processes with \u03C4\u209A = ", 
            out_taup, " day(s);")
          sim_sd_details <- paste0(
            "\u03C4\u1D65 = ", 
            out_tauv$value, " ", out_tauv$unit, ".")
        } else {
          input_tauv <- tauv_unit %#% input_tauv
          tauv_unit <- abbrv_unit(tauv_unit)
          sim_hr_details <- paste0(
            "movement processes with \u03C4\u209A = ", 
            round(input_taup, 1), " ", taup_unit, ";")
          sim_sd_details <- paste0(
            "\u03C4\u1D65 = ", 
            round(input_tauv, 1), " ", tauv_unit, ".")
        }
        
        sim_details <- NULL
        if (rv$which_meta == "none") {
          sim_details <- tagList(
            "For AKDE, the ", m, " simulations were based on", 
            sim_hr_details,
            "for CTSD,",
            sim_sd_details)
        }
        
        interval_type <- "confidence intervals"
        if (!is.null(rv$hr_cri)) {
          if (!is.na(rv$hr_cri$lci) && !is.na(rv$hr_cri$lci)) {
            interval_type <- "credible intervals"
          }
        }
        
        ui <- tagList(
          fontawesome::fa("circle-exclamation", fill = pal$dgr),
          span("Note:", class = "cl-dgr"), 
          "These plots show the probability density of",
          span("individual", style =  "font-weight: bold;"),
          "estimate errors", wrap_none(txt_m, ","),
          "with the medians", wrap_none(
            "(", fontawesome::fa("diamond"), " in lighter colors),"),
          "and the", wrap_none(input$ci, "%"),
          interval_type, "(shaded areas + lines).",
          sim_details
        )
        # "Your simulation(s)' median",
        # "estimate errors are the circles", wrap_none(
        #   "(", fontawesome::fa("circle", prefer_type = "solid"), ")"),
        # "in darker colors.")
        
      } else {
        
        switch(
          rv$which_question,
          "Home range" = {
            
            if (rv$which_meta == "none") {
              sim_details <- paste0(
                "movement processes with \u03C4\u209A = ", 
                out_taup, " day(s),")
            } else {
              sim_details <- paste0(
                "movement processes with \u03C4\u209A = ", 
                round(input_taup, 1), " ", taup_unit, ",")
            }
            
            interval_type <- "confidence intervals"
            if (!is.null(rv$hr_cri)) {
              if (!is.na(rv$hr_cri$lci) && !is.na(rv$hr_cri$lci)) {
                interval_type <- "credible intervals"
              }
            }
            
            ui <- tagList(
              fontawesome::fa("circle-exclamation", fill = pal$dgr),
              span("Note:", class = "cl-dgr"), 
              "This plot shows the probability density of",
              span("individual", style =  "font-weight: bold;"),
              "estimate errors", txt_m, "for", sim_details, 
              "and for a sampling duration of", 
              dur_for_hr, "with the mean",
              wrap_none(
                "(", fontawesome::fa("diamond", fill = pal$sea),
                " in ", span("light blue", class = "cl-sea"), "),"),
              "and the", wrap_none(input$ci, "%"),
              interval_type, " (shaded area).",
              txt_now
            )
          },
          "Speed & distance" = {
            
            input_tauv <- tauv_unit %#% input_tauv
            tauv_unit <- abbrv_unit(tauv_unit)
            
            if (rv$which_meta == "none") {
              sim_details <- paste0(
                "movement processes with \u03C4\u1D65 = ", 
                out_tauv$value, " ", out_tauv$unit)
            } else {
              sim_details <- paste0(
                "movement processes with \u03C4\u1D65 = ", 
                round(input_tauv, 1), " ", tauv_unit)
            }
            
            interval_type <- "confidence intervals"
            if (!is.null(rv$sd_cri)) {
              if (!is.na(rv$sd_cri$lci) && !is.na(rv$sd_cri$lci)) {
                interval_type <- "credible intervals"
              }
            }
            
            ui <- tagList(
              fontawesome::fa("circle-exclamation", fill = pal$dgr),
              span("Note:", class = "cl-dgr"), 
              "This plot shows the probability density of",
              span("individual", style =  "font-weight: bold;"),
              "estimate errors", txt_m, "for", 
              sim_details, "and", 
              wrap_none(dti_for_sd, ","), "with the median",
              wrap_none(
                "(", fontawesome::fa("diamond", fill = pal$sea),
                " in ", span("light blue", class = "cl-sea"), "),"),
              "and the", wrap_none(input$ci, "%"),
              interval_type, "(shaded area).",
              txt_now
            )
          },
          stop(paste0("No handler for ",
                      rv$which_question, "."))
        )
      }
      
      ui <- span(class = "notes-block", ui)
      
      return(ui)
      
    }) # end of renderUI, "repPlotLegend1"
    
    #### Accuracy of home range simulations: ------------------------------
    
    output$repPlot_hr <- ggiraph::renderGirafe({
      req(rv$which_question, rv$which_meta, input$ci)
      
      x <- NULL
      m <- ifelse(rv$which_meta == "none", 400, length(rv$simList))
      taup_unit <- ifelse(rv$which_meta == "none", 
                          "days", rv$tau_p[[1]]$unit[2])
      
      input_ci <- ifelse(is.null(input$ci), .95, input$ci/100)
      input_taup <- taup_unit %#% 
        rv$tau_p[[1]]$value[2] %#% rv$tau_p[[1]]$unit[2]
      input_dur <- taup_unit %#% rv$dur$value %#% rv$dur$unit
      
      is_both <- FALSE
      rv$ft_size <- 13
      if (length(rv$which_question) > 1) {
        is_both <- TRUE
        rv$ft_size <- 16
      }
      
      tooltip_css <- paste(
        "font-family: 'Roboto Condensed', sans-serif;",
        "background-color: #222d32;",
        "font-size: 14px;",
        "padding: 5px;",
        "color: #fff;")
      
      # Preparing if () statements:
      
      is_dur <- FALSE
      if (!is.null(rv$highlight_dur))
        if (!is.na(as.numeric(rv$highlight_dur))) 
          is_dur <- TRUE
      
      is_log <- FALSE
      if (!is.null(input$scale_density))
        if (input$scale_density) 
          is_log <- TRUE
      
      # Prepare datasets:
      
      if (rv$which_meta == "none") {
        
        dt_hr <- sims_hrange[[1]] %>%
          dplyr::mutate(tau_p = round("days" %#% .data$tau_p, 1)) %>%
          dplyr::mutate(duration = round("days" %#% .data$duration, 1))
        
        out_taup <- dt_hr$tau_p[which.min(abs(dt_hr$tau_p - input_taup))]
        dur_for_hr <- dt_hr$dur[which.min(abs(dt_hr$dur - input_dur))]
        
        # Prepare density data frames:
        ds1_hr <- dt_hr %>%
          dplyr::filter(.data$tau_p == out_taup) %>%
          dplyr::filter(.data$duration == dur_for_hr) %>%
          stats::na.omit()
        
        tmp_value <- dt_hr$dur[which.min(abs(dt_hr$dur - input_dur))]
        tmp_value <- fix_unit(tmp_value, "days", convert = TRUE)
        
      } else {
        req(rv$hr$tbl)
        
        dt_hr <- data.frame(
          tau_p = input_taup,
          duration = input_dur,
          error = rv$hr$tbl$area_err,
          error_lci = rv$hr$tbl$area_err_min, 
          error_uci = rv$hr$tbl$area_err_max)
        
        out_taup <- input_taup
        dur_for_hr <- input_dur
        
        # Prepare density data frames:
        ds1_hr <- stats::na.omit(dt_hr)
        
        taup_unit <- fix_unit(input_taup, taup_unit)$unit
        tmp_value <- fix_unit(input_dur, "days", convert = TRUE)
        
      }
      
      rv$report$dur_for_hr <- paste(
        round(tmp_value$value, 1), tmp_value$unit)
      
      # Calculate median + CIs:
      mean <- mean(ds1_hr$error)
      median <- stats::median(ds1_hr$error)
      ds1_hr <- stats::density(ds1_hr$error)
      ds1_hr <- data.frame(x = ds1_hr$x, y = ds1_hr$y)
      rv$report$ds1_hr <- data.frame(
        "mean" = mean,
        "median" = median,
        "max" = max(ds1_hr$x),
        "min" = min(ds1_hr$x),
        "done" = FALSE)
      if (is_log) ds1_hr$y <- ds1_hr$y / max(ds1_hr$y)
      
      if (!is.na(rv$hr_cri$lci) && !is.na(rv$hr_cri$lci)) {
        interval_type <- "credible intervals"
        ci1_hr <- subset(
          ds1_hr, x >= rv$hr_cri$lci & x <= rv$hr_cri$uci)
      } else {
        interval_type <- "confidence intervals"
        ci1_hr <- subset(
          ds1_hr, x >= rv$hr_coi$lci & x <= rv$hr_coi$uci)
      }
      
      if (is_dur) {
        req(rv$hr_cri_new)
        
        out_dur_new <- dt_hr$dur[
          abs(dt_hr$dur - as.numeric(rv$highlight_dur)) %>%
            which.min()]
        
        ds2_hr <- dt_hr %>%
          dplyr::filter(.data$tau_p == out_taup) %>%
          dplyr::filter(.data$duration == out_dur_new) %>%
          stats::na.omit()
        med <- stats::median(ds2_hr$error)
        
        ds2_hr <- stats::density(ds2_hr$error)
        ds2_hr <- data.frame(x = ds2_hr$x, y = ds2_hr$y)
        rv$report$ds2_hr <- data.frame(
          "median" = med,
          "max" = max(ds2_hr$x),
          "min" = min(ds2_hr$x))
        
        rv$hr_cri_new <- suppressWarnings(
          .extract_cri(ds2_hr$x, ci = input_ci))
        if (is_log) ds2_hr$y <- ds2_hr$y / max(ds2_hr$y)
        
        ci2_hr <- subset(
          ds2_hr, x >= rv$hr_cri_new$lci & x <= rv$hr_cri_new$uci)
        
        hr_p1 <- ggplot2::geom_line(
          data = ds2_hr, mapping = ggplot2::aes(
            x = .data$x,
            y = .data$y),
          col = pal$mdn, linetype = "dotted")
        
        hr_p2 <- ggplot2::geom_area(
          data = ci2_hr,
          mapping = ggplot2::aes(x = .data$x,
                                 y = .data$y),
          alpha = 0.2, fill = pal$mdn)
        
        hr_p3 <- ggplot2::geom_segment(
          data = rv$hr_cri_new,
          mapping = ggplot2::aes(
            x = .data$lci,
            xend = .data$uci,
            y = 0, yend = 0,
            col = "est_new", linetype = "est_new"),
          linewidth = .8) %>% 
          suppressWarnings()
        
        hr_p4 <- ggplot2::geom_point(
          mapping = ggplot2::aes(
            x = rv$report$ds2_hr[["median"]],
            y = 0,
            col = "est_new", shape = "est_new"),
          size = 6) %>% 
          suppressWarnings()
      }
      
      lbl <- c(
        paste0("AKDE error"),
        paste0("Median AKDE error + ", rv$hr_cri$ci * 100,
               "% HDI for ", rv$report$dur_for_hr))
      brk <- c("now", "est")
      
      val_fill <- val_col <- c("now" = pal$sea_d, "est" = pal$sea)
      val_linetype <- c("now" = "blank", "est" = "solid")
      val_shape <- c("now" = 19, "est" = 18)
      
      override_size <- c(.8, .8)
      override_stroke <- c(4, 4)
      
      if (is_dur) {
        lbl <- c(
          lbl, paste0("Median AKDE error + ", rv$hr_cri$ci * 100,
                      "% HDI for ", rv$highlight_dur, " days"))
        brk <- c(brk, "est_new")
        
        val_fill <- val_col <- c(val_fill, "est_new" = pal$mdn)
        val_linetype <- c(val_linetype, "est_new" = "solid")
        val_shape <- c(val_shape, "est_new" = 18)
        
        override_size <- c(override_size, .8)
        override_stroke <- c(override_stroke, 4)
      }
      
      y_lab <- ifelse(input$scale_density,
                      "Probability density", "Density")
      
      p <- ds1_hr %>%
        ggplot2::ggplot(
          ggplot2::aes(x = .data$x,
                       y = .data$y)) +
        ggplot2::geom_vline(xintercept = 0, alpha = 1) +
        
        { if (is_dur) hr_p1 } +
        { if (is_dur) hr_p2 } +
        
        ggplot2::geom_line(
          ggplot2::aes(col = "est"),
          linetype = "dotted") +
        
        { if (!is.na(rv$hr_coi$lci) && !is.na(rv$hr_coi$lci))
          ggplot2::geom_area(
            data = ci1_hr,
            mapping = ggplot2::aes(x = .data$x, 
                                   y = .data$y,
                                   fill = "est"),
            alpha = 0.4) } +
        
        { if (!is.na(rv$hr_cri$lci) && !is.na(rv$hr_cri$lci))
          ggplot2::geom_segment(
            data = ~ head(.x, 1),
            mapping = ggplot2::aes(
              x = rv$hr_cri$lci,
              xend = rv$hr_cri$uci,
              y = 0, yend = 0, col = "est",
              linetype = "est"),
            linewidth = .8) %>% 
            suppressWarnings() } +
        
        { if (is_dur) hr_p3 } +
        
        { if (!is.na(rv$hr_cri$lci) && !is.na(rv$hr_cri$lci))
          ggplot2::geom_segment(
            data = ~ head(.x, 1),
            mapping = ggplot2::aes(
              x = rv$hr_cri$lci,
              xend = rv$hr_cri$uci,
              y = 0, yend = 0, col = "est",
              linetype = "est"),
            linewidth = .8) %>% 
            suppressWarnings() } +
        
        { if (is_dur) hr_p4 } +
        
        ggiraph::geom_point_interactive(
          data = ~ head(.x, 1),
          mapping = ggplot2::aes(
            x = rv$report$ds1_hr[["mean"]], y = 0,
            col = "est", shape = "est"),
          # tooltip = paste0("Mean error"),
          size = 6) +
        
        { if (!is.null(rv$hrErr) && rv$which_meta == "none")
          ggplot2::geom_point(
            data = ~ head(.x, 1),
            ggplot2::aes(
              x = mean(rv$hrErr$est, na.rm = TRUE),
              y = 0, col = "now", shape = "now"),
            size = 6, alpha = .7)
        } +
        
        ggplot2::scale_x_continuous(labels = scales::percent) +
        { if (!is.null(input$scale_density))
          if (input$scale_density)
            ggplot2::scale_y_continuous(breaks = seq(0, 1, .5))
        } +
        
        ggplot2::scale_color_manual(
          name = "", labels = lbl, breaks = brk,
          values = val_col) +
        ggplot2::scale_fill_manual(
          name = "", labels = lbl, breaks = brk,
          values = val_fill) +
        { if (!is.na(rv$hr_cri$lci) && !is.na(rv$hr_cri$lci))
          ggplot2::scale_linetype_manual(
            name = "", labels = lbl, breaks = brk,
            values = val_linetype) } +
        ggplot2::scale_shape_manual(
          name = "", labels = lbl, breaks = brk,
          values = val_shape) +
        
        ggplot2::labs(x = "Estimate error (%)",
                      y = y_lab) +
        
        theme_movedesign(font_available = rv$is_font,
                         ft_size = rv$ft_size,
                         title_y = FALSE) +
        ggplot2::theme(
          legend.position = "none",
          axis.title.x = ggplot2::element_blank())
      
      rv$report$ds1_hr[["done"]] <- TRUE
      
      ggiraph::girafe(
        ggobj = suppressMessages(suppressWarnings(p)),
        width_svg = 6, height_svg = 4,
        options = list(
          ggiraph::opts_tooltip(css = tooltip_css),
          # ggiraph::opts_hover_inv(css = "opacity: 0.1;"),
          ggiraph::opts_hover(
            css = paste("r: 4pt;",
                        "fill: #006263;",
                        "stroke: #006263;")),
          ggiraph::opts_selection(
            type = "single",
            css = paste("r: 4pt;",
                        "fill: #004647;",
                        "stroke: #004647;")),
          ggiraph::opts_toolbar(saveaspng = TRUE)))
      
    }) %>% # end of renderGirafe // repPlot_hr
      bindEvent(list(input$build_report,
                     input$scale_density,
                     rv$highlight_dur))
    
    #### Accuracy of speed & distance simulations: ------------------------
    
    observe({
      req(rv$simList, rv$tau_v[[1]],
          rv$dur, rv$dti,
          input$ci, rv$which_question)
      
      if (!sd_is_valid()) {
        output$repPlot_sd <- ggiraph::renderGirafe({
          ggiraph::girafe(
            ggobj = ggplot2::ggplot() +
              ggplot2::annotate(
                "text", x = 0, y = 0,
                size = 4.5, color = "#797979",
                label = paste("Speed could not be estimated\n",
                              "for this sampling design.")) +
              ggplot2::theme_void())
        })
        return(NULL)
      }
      
      is_both <- FALSE
      rv$ft_size <- 13
      if (!is.null(rv$which_question)) {
        if (length(rv$which_question) > 1) {
          is_both <- TRUE
          rv$ft_size <- 16
        }
      }
      
      req("Speed & distance" %in% rv$which_question)
      input_ci <- ifelse(is.null(input$ci), .95, input$ci/100)
      
      input_tauv <- rv$tau_v[[1]]$value[2] %#% rv$tau_v[[1]]$unit[2]
      input_dur <- "days" %#% rv$dur$value %#% rv$dur$unit
      input_dti <- rv$dti$value %#% rv$dti$unit
      
      tooltip_css <- paste(
        "font-family: 'Roboto Condensed', sans-serif;",
        "background-color: #222d32;",
        "font-size: 14px;",
        "padding: 5px;",
        "color: #fff;")
      
      # Preparing if () statements:
      
      is_dti <- FALSE
      if (!is.null(rv$highlight_dti)) {
        if (rv$highlight_dti != "")
          is_dti <- TRUE
      }
      
      is_log <- FALSE
      if (!is.null(input$scale_density)) {
        if (input$scale_density)
          is_log <- TRUE
      }
      
      # Prepare datasets:
      
      if (rv$which_meta == "none") {
        
        dt_sd <- sims_speed[[1]] %>%
          dplyr::mutate(dur = round("days" %#% .data$dur, 0)) %>%
          dplyr::mutate(tau_p = round("days" %#% .data$tau_p, 0))
        sd_opts <- sims_speed[[1]] %>%
          dplyr::mutate(dur = round("days" %#% .data$dur, 0)) %>%
          dplyr::select(.data$dti, .data$dti_notes) %>%
          unique()
        
        out_tauv <- dt_sd$tau_v[which.min(abs(dt_sd$tau_v - input_tauv))]
        dur_for_sd <- dt_sd$dur[which.min(abs(dt_sd$dur - input_dur))]
        out_dti <- dt_sd$dti[which.min(abs(dt_sd$dti - input_dti))]
        txt_dti <- sd_opts$dti_notes[match(out_dti, sd_opts$dti)]
        
        # Prepare density data frames:
        ds1_sd <- dt_sd %>%
          dplyr::filter(.data$tau_v == out_tauv) %>%
          dplyr::filter(.data$dur == dur_for_sd) %>%
          dplyr::filter(.data$dti == out_dti) %>% 
          stats::na.omit()
        
      } else {
        req(rv$sd$tbl)
        
        dt_sd <- data.frame(
          tau_v = input_tauv,
          dur = input_dur,
          dti = input_dti,
          error = rv$sd$tbl$ctsd_err,
          error_lci = rv$sd$tbl$ctsd_err_min, 
          error_uci = rv$sd$tbl$ctsd_err_max)
        
        out_tauv <- input_tauv
        dur_for_sd <- input_dur
        out_dti <- input_dti
        
        # Prepare density data frames:
        ds1_sd <- stats::na.omit(dt_sd)
        
        tmp_unit <- fix_unit(out_dti, "seconds", convert = TRUE)$unit
        txt_dti <- paste("1 fix every", tmp_unit %#% out_dti, tmp_unit)
      }
      
      if (sum(is.finite(rv$speedErr$est)) < 2) {
        msg_log(
          style = "danger",
          message = paste(
            msg_danger("Speed"), "distribution unavailable."),
          detail = "At least two valid estimates are required.")
        shinybusy::remove_modal_spinner()
        return(NULL)
      }
      
      rv$report$txt_dti <- txt_dti
      
      # Calculate mean + median + CIs:
      mean <- mean(ds1_sd$error)
      median <- stats::median(ds1_sd$error)
      ds1_sd <- stats::density(ds1_sd$error)
      ds1_sd <- data.frame(x = ds1_sd$x, y = ds1_sd$y)
      rv$report$ds1_sd <- data.frame(
        "mean" = mean,
        "median" = median,
        "max" = max(ds1_sd$x),
        "min" = min(ds1_sd$x),
        "done" = FALSE)
      if (is_log) ds1_sd$y <- ds1_sd$y / max(ds1_sd$y)
      
      if (!is.na(rv$sd_cri$lci) && !is.na(rv$sd_cri$lci)) {
        interval_type <- "credible intervals"
        ci1_sd <- subset(
          ds1_sd, x >= rv$sd_cri$lci & x <= rv$sd_cri$uci)
      } else {
        interval_type <- "confidence intervals"
        ci1_sd <- subset(
          ds1_sd, x >= rv$sd_coi$lci & x <= rv$sd_coi$uci)
      }
      
      if (is_dti) {
        req(rv$sd_cri_new)
        
        dti_new <- sd_opts$dti[match(rv$highlight_dti,
                                     sd_opts$dti_notes)]
        out_dti_new <- dt_sd$dti[which.min(abs(dt_sd$dti - dti_new))]
        txt_dti_new <- sd_opts$dti_notes[match(out_dti_new,
                                               sd_opts$dti)]
        rv$report$txt_dti_new <- txt_dti_new
        
        ds2_sd <- dt_sd %>%
          dplyr::filter(.data$tau_v == out_tauv) %>%
          dplyr::filter(.data$dur == dur_for_sd) %>%
          dplyr::filter(.data$dti == out_dti_new) %>%
          stats::na.omit()
        
        mean <- mean(ds2_sd$error)
        median <- stats::median(ds2_sd$error)
        
        if (nrow(ds2_sd) > 2) {
          msg_log(style = "warning",
                  message = paste0("Duration too low for ",
                                   msg_warning("comparison"), "."))
          
          shinyFeedback::showToast(
            type = "error",
            message = "Interval invalid.",
            .options = list(
              timeOut = 2500,
              extendedTimeOut = 3500,
              progressBar = TRUE,
              closeButton = TRUE,
              preventDuplicates = TRUE,
              positionClass = "toast-bottom-right")
          )
          req(nrow(ds2_sd) > 2)
        }
        
        ds2_sd <- stats::density(ds2_sd$error)
        ds2_sd <- data.frame(x = ds2_sd$x, y = ds2_sd$y)
        rv$report$ds2_sd <- data.frame(
          "mean" = mean,
          "median" = median,
          "max" = max(ds2_sd$x),
          "min" = min(ds2_sd$x))
        
        rv$sd_cri_new <- suppressWarnings(
          .extract_cri(ds2_sd$x, ci = input_ci))
        
        if (is_log) ds2_sd$y <- ds2_sd$y / max(ds2_sd$y)
        
        ci2_sd <- subset(
          ds2_sd, x >= rv$sd_cri_new$lci & x <= rv$sd_cri_new$uci)
        
        sd_p1 <- ggplot2::geom_line(
          data = ds2_sd, mapping = ggplot2::aes(x = .data$x,
                                                y = .data$y),
          col = pal$mdn, linetype = "dotted")
        
        sd_p2 <- ggplot2::geom_area(
          data = ci2_sd,
          mapping = ggplot2::aes(x = .data$x,
                                 y = .data$y),
          alpha = 0.2, fill = pal$mdn)
        
        sd_p3 <- ggplot2::geom_segment(
          data = rv$sd_cri_new,
          mapping = ggplot2::aes(
            x = .data$lci,
            xend = .data$uci,
            y = 0, yend = 0,
            col = "est_new", linetype = "est_new"),
          linewidth = .8)
        
        sd_p4 <- ggplot2::geom_point(
          data = ds2_sd,
          mapping = ggplot2::aes(
            x = mean(.data$x), y = 0,
            col = "est_new", shape = "est_new"),
          size = 6)
      }
      
      lbl <- c(
        paste0("CTSD error"),
        paste0("Median CTSD error + ", rv$sd_cri$ci * 100,
               "% HDI for ", txt_dti))
      brk <- c("now", "est")
      
      val_fill <- val_col <- c(
        "now" = ifelse(is_both, pal$grn_d, pal$sea_d), 
        "est" = ifelse(is_both, pal$grn, pal$sea))
      val_linetype <- c("now" = "blank", "est" = "solid")
      val_shape <- c("now" = 19, "est" = 18)
      
      override_size <- c(.8, .8)
      override_stroke <- c(4, 4)
      
      if (is_dti) {
        lbl <- c(
          lbl, paste0("Median CTSD error + ", rv$sd_cri$ci * 100,
                      "% HDI for ", txt_dti_new))
        brk <- c(brk, "est_new")
        
        val_fill <- val_col <- c(val_fill, "est_new" = pal$mdn)
        val_linetype <- c(val_linetype, "est_new" = "solid")
        val_shape <- c(val_shape, "est_new" = 18)
        
        override_size <- c(override_size, .8)
        override_stroke <- c(override_stroke, 4)
      }
      
      y_lab <- ifelse(input$scale_density,
                      "Probability density", "Density")
      
      #### Speed simulations:
      output$repPlot_sd <- ggiraph::renderGirafe({
        
        p <- ds1_sd %>%
          ggplot2::ggplot(
            ggplot2::aes(x = .data$x,
                         y = .data$y)) +
          ggplot2::geom_vline(xintercept = 0, alpha = 1) +
          
          {if (is_dti) sd_p1 } +
          {if (is_dti) sd_p2 } +
          
          ggplot2::geom_line(
            ggplot2::aes(col = "est"),
            linetype = "dotted") +
          
          { if (!is.na(rv$sd_coi$lci) && !is.na(rv$sd_coi$lci))
            ggplot2::geom_area(
              data = ci1_sd,
              mapping = ggplot2::aes(x = .data$x, 
                                     y = .data$y,
                                     fill = "est"),
              alpha = 0.4) } +
          
          { if (is_dti) sd_p3 } +
          
          { if (!is.na(rv$sd_cri$lci) && !is.na(rv$sd_cri$lci))
            ggplot2::geom_segment(
              data = ~ head(.x, 1),
              mapping = ggplot2::aes(
                x = rv$sd_cri$lci,
                xend = rv$sd_cri$uci,
                y = 0, yend = 0, col = "est",
                linetype = "est"),
              linewidth = .8)
          } +
          
          { if (is_dti) sd_p4 } +
          
          ggiraph::geom_point_interactive(
            data = ~ head(.x, 1),
            mapping = ggplot2::aes(
              x = rv$report$ds1_sd[["mean"]], y = 0,
              col = "est", shape = "est"),
            size = 6) +
          
          { if (!is.null(rv$speedErr) && rv$which_meta == "none")
            ggplot2::geom_point(
              data = ~ head(.x, 1),
              ggplot2::aes(
                x = mean(rv$speedErr$est, na.rm = TRUE),
                y = 0, col = "now", shape = "now"),
              size = 6, alpha = .7)
          } +
          
          ggplot2::scale_x_continuous(labels = scales::percent) +
          { if (!is.null(input$scale_density))
            if (input$scale_density)
              ggplot2::scale_y_continuous(breaks = seq(0, 1, .5))
          } +
          
          ggplot2::scale_color_manual(
            name = "", labels = lbl, breaks = brk,
            values = val_col) +
          ggplot2::scale_fill_manual(
            name = "", labels = lbl, breaks = brk,
            values = val_fill) +
          { if (!is.na(rv$sd_cri$lci) && !is.na(rv$sd_cri$lci))
            ggplot2::scale_linetype_manual(
              name = "", labels = lbl, breaks = brk,
              values = val_linetype) } +
          ggplot2::scale_shape_manual(
            name = "", labels = lbl, breaks = brk,
            values = val_shape) +
          
          ggplot2::labs(x = "Estimate error (%)",
                        y = y_lab) +
          
          theme_movedesign(font_available = rv$is_font,
                           ft_size = rv$ft_size,
                           title_y = FALSE) +
          ggplot2::theme(
            legend.position = "none",
            axis.title.x = ggplot2::element_blank())
        
        rv$report$ds1_sd[["done"]] <- TRUE
        
        ggiraph::girafe(
          ggobj = suppressMessages(suppressWarnings(p)),
          width_svg = 6, height_svg = 4,
          options = list(
            ggiraph::opts_tooltip(css = tooltip_css),
            ggiraph::opts_hover(
              css = paste("r: 4pt;",
                          "fill: #006263;",
                          "stroke: #006263;")),
            ggiraph::opts_selection(
              type = "single",
              css = paste("r: 4pt;",
                          "fill: #004647;",
                          "stroke: #004647;")),
            ggiraph::opts_toolbar(saveaspng = TRUE)))
        
      }) # end of renderGirafe // repPlot_sd
      
    }) %>% # end of observe,
      bindEvent(list(input$build_report,
                     input$scale_density,
                     rv$highlight_dti))
    
    ## Rendering precision plot: ------------------------------------------
    
    output$repPlotLegend2 <- renderUI({
      req(rv$which_question, rv$which_meta, input$ci)
      req(rv$which_meta == "none")
      req(rv$tau_p[[1]], rv$tau_v[[1]], rv$dur, rv$dti)
      
      m <- ifelse(rv$which_meta == "none", 400, length(rv$simList))
      taup_unit <- ifelse(rv$which_meta == "none", 
                          "days", rv$tau_p[[1]]$unit[2])
      
      input_taup <- taup_unit %#% 
        rv$tau_p[[1]]$value[2] %#% rv$tau_p[[1]]$unit[2]
      input_dur <- taup_unit %#% rv$dur$value %#% rv$dur$unit
      input_dti <- rv$dti$value %#% rv$dti$unit
      
      dt_hr <- sims_hrange[[1]] %>%
        dplyr::mutate(tau_p = round("days" %#% .data$tau_p, 1)) %>%
        dplyr::mutate(duration = round("days" %#% .data$duration, 1))
      
      out_taup <- dt_hr$tau_p[which.min(abs(dt_hr$tau_p - input_taup))]
      
      if (rv$which_meta != "none") {
        taup_unit <- fix_unit(input_taup, taup_unit)$unit
        tmp_value <- fix_unit(input_dur, "days", convert = TRUE)
        dur_for_hr <- paste0(round(tmp_value$value, 1),
                             " ", tmp_value$unit, ",")
      } else {
        tmp_value <- dt_hr$dur[which.min(abs(dt_hr$dur - input_dur))]
        tmp_value <- fix_unit(tmp_value, "days", convert = TRUE)
        dur_for_hr <- paste(
          tmp_value$value, " ", tmp_value$unit, ",")
      }
      
      if (!is.null(rv$tau_v)) {
        input_tauv <- rv$tau_v[[1]]$value[2] %#% rv$tau_v[[1]]$unit[2]
        
        dt_sd <- sims_speed[[1]] %>%
          dplyr::mutate(dur = round("days" %#% .data$dur, 1))
        out_tauv <- dt_sd$tau_v[which.min(abs(dt_sd$tau_v - input_tauv))]
        out_tauv <- fix_unit(out_tauv, "seconds", convert = TRUE)
      }
      
      dt_sd <- sims_speed[[1]] %>%
        dplyr::mutate(dur = round(input_dur, 0)) %>%
        dplyr::select(.data$dti, .data$dti_notes) %>%
        unique()
      
      out_dti <- dt_sd$dti[which.min(abs(dt_sd$dti - input_dti))]
      dti_for_sd <- dt_sd$dti_notes[match(out_dti, dt_sd$dti)]
      dti_for_sd
      
      if (length(rv$which_question) > 1) {
        ui <- tagList(
          fontawesome::fa("circle-exclamation", fill = pal$dgr),
          span("Note:", class = "cl-dgr"), 
          "This plot has the same information as above,",
          "but showing each expected error in a different line.",
          "If your simulations",
          wrap_none(
            "(", fontawesome::fa("circle", prefer_type = "solid"),
            " and ", fontawesome::fa("diamond"), " in darker colors)"),
          "do not show lines, then the credible intervals (CIs) were",
          "too large or the number of tags",
          wrap_none("insufficient", color = pal$dgr, end = "."),
          "Run more simulations to obtain valid CIs.")
        
      } else {
        
        switch(
          rv$which_question,
          "Home range" = {
            
            if (rv$which_meta == "none") {
              sim_details <- paste0(
                "movement processes with \u03C4\u209A = ", 
                out_taup, " day(s),")
            } else {
              sim_details <- paste0(
                "movement processes with \u03C4\u209A = ", 
                round(input_taup, 1), " ", taup_unit, ",")
            }
            
            ui <- tagList(
              fontawesome::fa("circle-exclamation", fill = pal$dgr),
              span("Note:", class = "cl-dgr"), 
              "This plot shows the expected error",
              "based on", m, "simulations for",
              sim_details,
              "for a sampling duration of", 
              dur_for_hr, "with the means",
              wrap_none(
                "(", fontawesome::fa("diamond", fill = pal$sea),
                " in ", span("light blue", class = "cl-sea"), "),"),
              "and the", wrap_none(input$ci, "%"),
              "credible intervals (lines in",
              wrap_none(span("light blue", class = "cl-sea"), ")."),
              "For comparison, your simulation(s)",
              "median error (with CIs if applicable) is the circle",
              wrap_none(
                "(", fontawesome::fa("circle", prefer_type = "solid",
                                     fill = pal$sea_d), ")"),
              "in", wrap_none(span("darker blue",
                                   class = "cl-sea-d"), "."))
          },
          "Speed & distance" = {
            
            # if (rv$which_meta == "none") {
            #   sim_details <- paste0(
            #     "movement processes with \u03C4\u1D65 = ", 
            #     out_tauv$value, out_tauv$unit)
            # } else {
            #   sim_details <- paste0(
            #     "movement processes with \u03C4\u1D65 = ", 
            #     out_tauv$value, out_tauv$unit)
            # }
            
            ui <- tagList(
              fontawesome::fa("circle-exclamation", fill = pal$dgr),
              span("Note:", class = "cl-dgr"), 
              "This plot shows the expected error",
              "based on", m, "simulations for",
              
              "movement processes with \u03C4\u1D65 = ", 
              out_tauv$value, out_tauv$unit,
              
              "for a sampling interval of", 
              wrap_none(dti_for_sd, ","), "with the medians",
              wrap_none(
                "(", fontawesome::fa("diamond", fill = pal$sea),
                " in ", span("light blue", class = "cl-sea"), "),"),
              "and the", wrap_none(input$ci, "%"),
              "credible intervals (lines in",
              wrap_none(span("light blue", class = "cl-sea"), ")."),
              "For comparison, your simulation(s)",
              "median error (with CIs, if applicable) is the circle",
              wrap_none(
                "(", fontawesome::fa("circle", prefer_type = "solid",
                                     fill = pal$sea_d), ")"),
              "in", wrap_none(span("darker blue",
                                   class = "cl-sea-d"), "."))
          },
          stop(paste0("No handler for ",
                      rv$which_question, "."))
        )
      }
      
      ui <- span(class = "notes-block", ui)
      
      return(ui)
      
    }) # end of renderUI, "repPlotLegend2"
    
    output$repPlot_precision <- ggiraph::renderGirafe({
      req(rv$hr_cri, rv$sd_cri)
      req(rv$which_meta == "none")
      
      is_both <- FALSE
      if (!is.null(rv$which_question))
        if (length(rv$which_question) > 1)
          is_both <- TRUE
      
      is_dur <- FALSE
      if (!is.null(rv$highlight_dur)) {
        if (!is.na(as.numeric(rv$highlight_dur)))
          is_dur <- TRUE
      }
      
      is_dti <- FALSE
      if (!is.null(rv$highlight_dti)) {
        if (rv$highlight_dti != "")
          is_dti <- TRUE
      }
      
      girafe_height <- 2
      details <- data.frame(
        # To plot:
        question = character(0),
        group = character(0),
        type = character(0),
        value = numeric(0),
        lci = numeric(0),
        uci = numeric(0),
        # For scale_manual:
        label = character(0),
        fill = character(0),
        col = character(0),
        linetype = character(0),
        shape = numeric(0))
      
      details_length <- 0
      xmin <- xmax <- NA
      
      if (is_dur && !is_both) {
        req(rv$report$ds2_hr, rv$hr_cri_new)
        
        details <- details %>%
          dplyr::add_row(
            question = "Home range",
            group = "est_new",
            type = "hr_est_new",
            value = rv$report$ds2_hr[["median"]],
            lci = rv$hr_cri_new$lci,
            uci = rv$hr_cri_new$uci,
            label = paste0("AKDE error for ",
                           rv$highlight_dur, " days"),
            fill = pal$mdn,
            col = pal$mdn,
            linetype = "solid",
            shape = 18)
        
        girafe_height <- 2.5
        details_length <- details_length + 1
        xmin <- min(xmin, rv$report$ds2_hr[["min"]])
        xmax <- max(xmax, rv$report$ds2_hr[["max"]])
      }
      
      if (is_dti && !is_both) {
        req(rv$report$ds2_sd, rv$sd_cri_new)
        
        details <- details %>%
          dplyr::add_row(
            question = "Speed & distance",
            group = "est_new",
            type = "sd_est_new",
            value = rv$report$ds2_sd[["median"]],
            lci = rv$sd_cri_new$lci,
            uci = rv$sd_cri_new$uci,
            label = paste0("CTSD error for ",
                           rv$report$txt_dti_new),
            fill = pal$mdn,
            col = pal$mdn,
            linetype = "solid",
            shape = 18)
        
        girafe_height <- 2.5
        details_length <- details_length + 1
        xmin <- min(xmin, rv$report$ds2_sd[["min"]])
        xmax <- max(xmax, rv$report$ds2_sd[["max"]])
      }
      
      if ("Home range" %in% rv$which_question) {
        req(rv$report$ds1_hr[["done"]])
        
        details <- details %>%
          dplyr::add_row(
            question = "Home range",
            group = "est",
            type = "hr_est",
            value = rv$report$ds1_hr[["median"]],
            lci = rv$hr_cri$lci,
            uci = rv$hr_cri$uci,
            label = paste0("AKDE error for ",
                           rv$report$dur_for_hr),
            fill = pal$sea,
            col = pal$sea,
            linetype = "solid",
            shape = 18)
        
        if (!is.null(rv$simList)) {
          ci <- ifelse(is.null(input$ci), .95, input$ci/100)
          err <- suppressWarnings(.extract_cri(rv$hrErr$est, ci))
          err <- data.frame(
            lci = ifelse(is.null(err$lci), NA, err$lci),
            mean = mean(rv$hrErr$est, na.rm = TRUE),
            uci = ifelse(is.null(err$uci), NA, err$uci))
        }
        
        input_dur <- "days" %#% rv$dur$value %#% rv$dur$unit
        details <- details %>%
          dplyr::add_row(
            question = "Home range",
            group = "now",
            type = "hr_now",
            value = ifelse(!is.null(rv$hrErr), err[[2]], NA),
            lci = ifelse(!is.null(rv$hrErr), err[[1]], NA),
            uci = ifelse(!is.null(rv$hrErr), err[[3]], NA),
            label = paste0("AKDE error for ",
                           round(input_dur, 1), " days"),
            fill = pal$sea_d,
            col = pal$sea_d,
            linetype = "dashed",
            shape = 19)
        
        details_length <- details_length + 2
        xmin <- rv$report$ds1_hr[["min"]]
        xmax <- rv$report$ds1_hr[["max"]]
        
      } # end of hr
      
      if ("Speed & distance" %in% rv$which_question) {
        req(rv$report$ds1_sd[["done"]])
        
        details <- details %>%
          dplyr::add_row(
            question = "Speed & distance",
            group = "est",
            type = "sd_est",
            value = rv$report$ds1_sd[["median"]],
            lci = rv$sd_cri$lci,
            uci = rv$sd_cri$uci,
            label = paste0("CTSD error for ",
                           rv$report$txt_dti),
            fill = ifelse(is_both, pal$grn, pal$sea),
            col = ifelse(is_both, pal$grn, pal$sea),
            linetype = "solid",
            shape = 18)
        
        if (!is.null(rv$simList)) {
          ci <- ifelse(is.null(input$ci), .95, input$ci/100)
          err <- suppressWarnings(
            .extract_cri(rv$speedErr$est, ci = ci))
          err <- data.frame(
            lci = err$lci,
            mean = mean(rv$speedErr$est, na.rm = TRUE),
            uci =  err$uci)
        }
        
        input_dur <- "days" %#% rv$dur$value %#% rv$dur$unit
        input_dti <- rv$dti$value %#% rv$dti$unit
        sd_opts <- movedesign::fixrates %>%
          dplyr::select(.data$dti, .data$dti_notes) %>%
          unique()
        
        out_dti <- sd_opts$dti[which.min(abs(sd_opts$dti - input_dti))]
        input_dti <- sd_opts$dti_notes[match(out_dti, sd_opts$dti)]
        
        details <- details %>%
          dplyr::add_row(
            question = "Speed & distance",
            group = "now",
            type = "sd_now",
            value = ifelse(!is.null(rv$speedErr), err[[2]], NA),
            lci = ifelse(!is.null(rv$speedErr), err[[1]], NA),
            uci = ifelse(!is.null(rv$speedErr), err[[3]], NA),
            label = paste0("CTSD error for ", input_dti),
            fill = ifelse(is_both, pal$grn_d, pal$sea_d),
            col = ifelse(is_both, pal$grn_d, pal$sea_d),
            linetype = "dashed",
            shape = 19)
        
        details_length <- details_length + 2
        xmin <- min(xmin, rv$report$ds1_sd[["min"]])
        xmax <- max(xmax, rv$report$ds1_sd[["max"]])
        
      } # end of sd
      
      details <- details %>%
        dplyr::filter(!is.na(.data$value)) %>%
        dplyr::mutate(group = factor(.data$group,
                                     levels = c("est_new",
                                                "est",
                                                "now"))) %>%
        droplevels()
      
      if (is_both) {
        add_val <- ifelse(is.null(rv$speedErr), 1, 0)
        details_length <- 2 + add_val
        girafe_height <- 3
      }
      
      override_size <- rep(4, details_length)
      override_stroke <- rep(1, details_length)
      y_labels <- rep("___", details_length)
      
      p <- ggplot2::ggplot() +
        ggplot2::geom_vline(xintercept = 0) +
        
        ggplot2::geom_point(
          data = details,
          mapping = ggplot2::aes(
            x = .data$value,
            y = .data$type,
            group = .data$question,
            col = .data$type,
            fill = .data$type,
            shape = .data$type),
          size = 5) +
        
        ggplot2::geom_segment(
          data = details,
          mapping = ggplot2::aes(
            x = .data$lci,
            y = .data$type,
            group = .data$question,
            col = .data$type,
            xend = .data$uci,
            yend = .data$type),
          linewidth = .8) +
        
        { if (is_both) {
          ggplot2::scale_x_continuous(
            labels = scales::percent)
        } else {
          ggplot2::scale_x_continuous(
            labels = scales::percent,
            limits = c(xmin, xmax)) }
        } +
        ggplot2::scale_y_discrete(
          labels = y_labels) +
        
        ggplot2::scale_color_manual(
          name = "", labels = details$label,
          breaks = details$type,
          values = details$col) +
        ggplot2::scale_fill_manual(
          name = "", labels = details$label,
          breaks = details$type,
          values = details$fill) +
        ggplot2::scale_shape_manual(
          name = "", labels = details$label,
          breaks = details$type,
          values = details$shape) +
        ggplot2::scale_linetype_manual(
          name = "", labels = details$label,
          breaks = details$type,
          values = details$linetype) +
        
        ggplot2::labs(x = "Estimate error (%)", y = "") +
        
        theme_movedesign(font_available = rv$is_font) +
        ggplot2::theme(
          axis.text.y = ggplot2::element_text(color = "#ffffff"),
          legend.position = "bottom",
          legend.direction = "vertical",
          legend.title = ggplot2::element_blank()) +
        ggplot2::guides(
          shape = ggplot2::guide_legend(
            override.aes = list(
              alpha = 1,
              size = override_size,
              stroke = override_stroke)))
      
      ggiraph::girafe(
        ggobj = p,
        width_svg = 6, height_svg = girafe_height,
        options = list(
          ggiraph::opts_zoom(max = 5),
          ggiraph::opts_hover(
            css = paste("r: 4pt;",
                        "fill: #006263;",
                        "stroke: #006263;")),
          ggiraph::opts_selection(
            type = "single",
            css = paste("r: 4pt;",
                        "fill: #004647;",
                        "stroke: #004647;")),
          ggiraph::opts_toolbar(saveaspng = FALSE)))
      
    }) # end of renderGirafe // repPlot_precision
    
    ## Rendering simulations + quick comparison plots: --------------------
    
    output$repPlotLegend3 <- renderUI({
      req(rv$which_question, 
          input$ci, rv$tau_p[[1]], rv$tau_v[[1]], rv$dur, rv$dti)
      req(length(rv$which_question) == 1)
      
      input_taup <- "days" %#%
        rv$tau_p[[1]]$value[2] %#% rv$tau_p[[1]]$unit[2]
      input_dur <- "days" %#% rv$dur$value %#% rv$dur$unit
      input_dti <- rv$dti$value %#% rv$dti$unit
      
      dat <- sims_hrange[[1]] %>%
        dplyr::mutate(tau_p = round("days" %#% .data$tau_p, 1)) %>%
        dplyr::mutate(duration = round("days" %#% .data$duration, 1))
      
      out_taup <- dat$tau_p[which.min(abs(dat$tau_p - input_taup))]
      
      switch(
        rv$which_question,
        "Home range" = {
          
          max_dur <- max(dat$duration)
          unit <- ifelse(out_taup == 1, "day", "days")
          
          ui <- tagList(
            fontawesome::fa("triangle-exclamation", fill = pal$dgr),
            span("Warning:", class = "cl-dgr"), 
            "This plot shows only the mean expected errors and",
            "(confidence intervals) simulated for",
            
            "movement processes with \u03C4\u209A = ", 
            span(out_taup, unit, class = "cl-dgr"),
            
            "and for different sampling",
            "durations (from 1 day to", wrap_none(
              scales::comma(max_dur), " days)"),
            "in grey.",
            "As sampling duration increases, we will expect lower",
            "estimate errors (points) and",
            "lower uncertainty (shaded area).", br(),
            "These are based on aggregated information from",
            "pre-run simulations, so values may not match.",
            "Evaluate with",
            wrap_none("caution", css = "cl-dgr", "."))
          
        },
        "Speed & distance" = {
          
          dt_sd <- sims_speed[[1]] %>%
            dplyr::mutate(duration = round("days" %#% .data$dur, 1)) %>%
            dplyr::select(.data$duration) %>%
            unique()
          max_dur <- max(dt_sd$duration)
          
          ui <- tagList(
            fontawesome::fa("circle-exclamation", fill = pal$dgr),
            span("Note:", class = "cl-dgr"), 
            "This plot shows only the mean expected errors and",
            "(confidence intervals) simulated",
            "for different sampling durations",
            "(from 1 day to", wrap_none(max_dur, " days)"), "in grey.",
            "As sampling duration increases, we will expect lower",
            "estimate errors (points) and",
            "lower uncertainty (shaded area).", br(),
            "These are based on aggregated information from",
            "pre-run simulations, so values may not match.",
            "Evaluate with",
            wrap_none("caution", css = "cl-dgr", "."))
          
        },
        stop(paste0("No handler for ",
                    rv$which_question, "."))
      )
      
      ui <- span(class = "notes-block", ui)
      
      return(ui)
      
    }) # end of renderUI, "repPlotLegend3"
    
    output$repPlot_comp_hr <- ggiraph::renderGirafe({
      req(rv$which_meta, rv$hrErr)
      duration <- error <- error_lci <- error_uci <- NULL
      tau_p <- tooltip_label <- tooltip_class <- NULL
      
      tooltip_css <- paste(
        "font-family: 'Roboto Condensed', sans-serif;",
        "background-color: #22394a;",
        "font-size: 14px;",
        "padding: 5px;",
        "color: #fff;")
      
      input_taup <- "days" %#% 
        rv$tau_p[[1]]$value[2] %#% rv$tau_p[[1]]$unit[2]
      input_dur <- "days" %#% rv$dur$value %#% rv$dur$unit
      
      dat <- sims_hrange[[2]] %>%
        dplyr::mutate(tau_p = round("days" %#% .data$tau_p, 1)) %>%
        dplyr::mutate(duration = round("days" %#% .data$duration, 1))
      
      index_taup <- which.min(abs(dat$tau_p - input_taup))
      filtering <- dat$tau_p[index_taup]
      newdat_filtered <- dat_filtered <- dat %>% 
        dplyr::filter(tau_p == filtering)
      index_dur <- which.min(abs(dat_filtered$duration - input_dur))
      
      if (rv$which_meta != "none") {
        req(rv$hr$tbl)
        newdat_filtered <- data.frame(
          tau_p = input_taup,
          duration = input_dur,
          error = mean(rv$hr$tbl$area_err, na.rm = TRUE),
          error_lci = mean(rv$hr$tbl$area_err_min, na.rm = TRUE),
          error_uci = mean(rv$hr$tbl$area_err_max, na.rm = TRUE))
        index_dur <- 1
      }
      
      dat$id <- 1:nrow(dat)
      
      is_highlight_dur <- isTRUE(
        suppressWarnings(as.numeric(rv$highlight_dur) > 0))
      
      if (is_highlight_dur) {
        dur_NEW <- as.numeric(rv$highlight_dur)
        is_highlight <- TRUE
      } else {
        is_highlight <- NULL
      }
      
      pd <- ggplot2::position_dodge(width = 0.6)
      
      if (is_highlight_dur) {
        
        newdat <- dat_filtered %>%
          dplyr::filter(.data$duration == dur_NEW)
        y_start <- dplyr::pull(newdat, .data$error_lci)
        y_end <- dplyr::pull(newdat, .data$error_uci)
        
        p1 <- ggplot2::geom_segment(
          ggplot2::aes(x = .data$dur_NEW,
                       xend = .data$dur_NEW,
                       y = .data$y_start,
                       yend = .data$y_end),
          col = pal$mdn,
          linetype = "solid",
          linewidth = 1.5, alpha = .8)
        
        p2 <- ggiraph::geom_point_interactive(
          data = newdat,
          mapping = ggplot2::aes(
            x = !!rlang::sym("duration"),
            y = !!rlang::sym("error")),
          size = 3, col = pal$mdn)
      }
      
      dat_filtered$tooltip_label <- paste0(
        scales::comma(dat_filtered$duration), " days")
      newdat_filtered$tooltip_label <- paste0(
        scales::comma(newdat_filtered$duration), " days")
      
      dat_filtered$tooltip_class <- "tooltip-dark"
      newdat_filtered$tooltip_class <- "tooltip-blue"
      
      p <- ggplot2::ggplot() +
        
        ggplot2::geom_ribbon(
          data = dat_filtered,
          mapping = ggplot2::aes(
            x = duration,
            y = error,
            ymin = error_lci,
            ymax = error_uci
          ),
          col = NA, fill = "grey90",
          alpha = .5) +
        
        ggplot2::geom_line(
          data = dat_filtered,
          mapping = ggplot2::aes(x = duration,
                                 y = error,
                                 group = tau_p),
          col = "grey20", linetype = "dotted",
          linewidth = 0.5) +
        
        ggiraph::geom_point_interactive(
          data = dat_filtered,
          mapping = ggplot2::aes(x = duration,
                                 y = error,
                                 group = tau_p,
                                 tooltip = tooltip_label,
                                 data_id = tooltip_class),
          size = 2.5, shape = 18, col = "grey40") +
        
        ggplot2::geom_segment(
          data = newdat_filtered[index_dur,],
          ggplot2::aes(x = duration,
                       xend = duration,
                       y = error_lci,
                       yend = error_uci),
          col = pal$sea,
          linetype = "solid",
          linewidth = 1.5, alpha = .8) +
        
        ggiraph::geom_point_interactive(
          data = newdat_filtered[index_dur,],
          mapping = ggplot2::aes(x = duration,
                                 y = error,
                                 group = tau_p,
                                 tooltip = tooltip_label,
                                 data_id = tooltip_class),
          col = pal$sea, fill = pal$sea,
          position = pd, shape = 23, size = 5) +
        
        ggplot2::geom_hline(yintercept = 0,
                            linetype = "solid", linewidth = .5) +
        
        ggplot2::scale_x_continuous(label = scales::comma) +
        ggplot2::scale_y_continuous(labels = scales::percent) +
        ggplot2::labs(x = "Sampling duration (in days)",
                      y = "Estimate error (%)") +
        
        { if (is_highlight_dur) p1 } +
        { if (is_highlight_dur) p2 } +
        
        theme_movedesign(font_available = rv$is_font,
                         ft_size = rv$ft_size) +
        ggplot2::theme(legend.position = "none")
      
      ggiraph::girafe(
        ggobj = p,
        width_svg = 6, height_svg = 4.5,
        options = list(
          ggiraph::opts_tooltip(
            use_fill = TRUE,
            css = paste(tooltip_css,
                        ".tooltip-dark {
              font-family: 'Roboto Condensed', sans-serif;
              background-color: #22394a;
              font-size: 14px;
              padding: 5px;
              color: #fff;
            }
            .tooltip-blue {
              font-family: 'Roboto Condensed', sans-serif;
              background-color: #004647;
              font-size: 14px;
              padding: 5px;
              color: #fff;
            }")),
          # ggiraph::opts_tooltip(css = tooltip_css),
          # ggiraph::opts_zoom(max = 5),
          ggiraph::opts_hover(
            css = paste("r: 4pt;",
                        "fill: #006263;",
                        "stroke: #006263;")),
          ggiraph::opts_selection(
            type = "single",
            css = paste("r: 4pt;",
                        "fill: #004647;",
                        "stroke: #004647;"))))
      
    }) # end of renderGirafe // repPlot_comp_hr
    
    output$repPlot_comp_sd <- ggiraph::renderGirafe({
      req(rv$speedErr)
      
      tooltip_css <- paste(
        "font-family: 'Roboto Condensed', sans-serif;",
        "background-color: #222d32;",
        "font-size: 14px;",
        "padding: 5px;",
        "color: #fff;")
      
      input_tauv <- rv$tau_v[[1]]$value[2] %#% rv$tau_v[[1]]$unit[2]
      input_dur <- "days" %#% rv$dur$value %#% rv$dur$unit
      input_dti <- rv$dti$value %#% rv$dti$unit
      
      reveal_if <- FALSE
      if (!is.null(rv$highlight_dti)) {
        if (rv$highlight_dti != "") reveal_if <- TRUE
      }
      
      dat <- sims_speed[[2]] %>%
        dplyr::mutate(dur = round("days" %#% .data$dur, 0))
      dat$id <- 1:nrow(dat)
      
      opts <- sims_speed[[2]] %>%
        dplyr::select(.data$dti, .data$dti_notes) %>%
        unique()
      
      if (reveal_if) {
        dti_new <- opts$dti[match(rv$highlight_dti,
                                  opts$dti_notes)]
        is_highlight <- TRUE
      } else {
        is_highlight <- NULL
      }
      
      index_dur <- which.min(abs(dat$dur - input_dur))
      filtering_dur <- dat$dur[index_dur]
      
      index_tauv <- which.min(abs(dat$tau_v - input_tauv))
      filtering_tauv <- dat$tau_v[index_tauv]
      
      index_dti <- which.min(abs(dat$dti - input_dti))
      filtering_dti <- dat$dti[index_dti]
      
      dat_filtered <- dat %>%
        dplyr::filter(.data$tau_v == filtering_tauv) %>%
        dplyr::filter(.data$dti == filtering_dti) %>%
        stats::na.omit()
      
      pd <- ggplot2::position_dodge(width = 0.6)
      
      if (reveal_if) {
        newdat <- dat %>%
          dplyr::filter(.data$tau_v == filtering_tauv) %>%
          dplyr::filter(.data$dti == dti_new) %>%
          stats::na.omit()
      }
      
      p <- ggplot2::ggplot(
        data = dat_filtered,
        mapping = ggplot2::aes(
          x = .data$dur,
          y = .data$error,
          group = as.factor(.data$dti),
          ymin = .data$error_lci,
          ymax = .data$error_uci)) +
        
        ggplot2::geom_hline(yintercept = 0,
                            linetype = "solid", linewidth = .5) +
        
        ggplot2::geom_ribbon(
          fill = pal$sea,
          alpha = .2) +
        
        ggplot2::geom_line(
          col = pal$sea, linetype = "dotted",
          linewidth = 0.5) +
        
        ggplot2::geom_point(
          size = 2.5, shape = 18, col = pal$sea) +
        
        { if (reveal_if)
          ggplot2::geom_ribbon(
            data = newdat,
            ggplot2::aes(x = .data$dur,
                         y = .data$error,
                         group = as.factor(.data$dti),
                         ymin = .data$error - .data$ci,
                         ymax = .data$error + .data$ci),
            alpha = .1, fill = pal$mdn,
            position = ggplot2::position_dodge(width = 0.3)) } +
        
        { if (reveal_if)
          ggplot2::geom_line(
            data = newdat,
            ggplot2::aes(x = .data$dur,
                         y = .data$error,
                         group = as.factor(.data$dti)),
            linewidth = .5, alpha = .8,
            linetype = "solid", col = pal$mdn,
            position = ggplot2::position_dodge(
              width = 0.3)) } +
        
        { if (reveal_if)
          ggiraph::geom_point_interactive(
            data = newdat,
            ggplot2::aes(x = .data$dur,
                         y = .data$error,
                         group = as.factor(.data$dti)),
            size = 3, col = pal$mdn) } +
        
        ggplot2::scale_y_continuous(labels = scales::percent) +
        ggplot2::labs(x = "Sampling duration (in days)",
                      y = "Estimate error (%)") +
        theme_movedesign(font_available = rv$is_font) +
        ggplot2::theme(legend.position = "none")
      
      ggiraph::girafe(
        ggobj = p,
        width_svg = 6, height_svg = 4.5,
        options = list(
          ggiraph::opts_tooltip(css = tooltip_css),
          ggiraph::opts_zoom(max = 5),
          ggiraph::opts_hover(
            css = paste("r: 4pt;",
                        "fill: #006263;",
                        "stroke: #006263;")),
          ggiraph::opts_selection(
            type = "single",
            css = paste("r: 4pt;",
                        "fill: #004647;",
                        "stroke: #004647;"))))
      
    }) # end of renderGirafe // repPlot_comp_sd
    
    output$reportPlots_error <- renderUI({
      req(rv$which_question)
      
      if ("Home range" %in% rv$which_question) {
        out <- out_hr <- ggiraph::girafeOutput(
          outputId = ns("repPlot_comp_hr"),
          width = "100%", height = "100%")
      }
      
      if ("Speed & distance" %in% rv$which_question) {
        out <- out_sd <- ggiraph::girafeOutput(
          outputId = ns("repPlot_comp_sd"),
          width = "100%", height = "100%")
      }
      
      # if (length(rv$which_question) > 1) {
      #   out <- tagList(out_hr, out_sd)
      # }
      
      return(out)
      
    }) # end of renderUI, "reportPlots_error"
    
    # TABLES --------------------------------------------------------------
    ## Final report table (combining previous results): -------------------
    
    build_tbl_report <- reactive({
      
      n_sims <- length(rv$simList)
      dt_dv <- rv$dev$tbl
      
      if (is.null(rv$n_replicates)) {
        if (is.null(rv$meta_tbl_replicates)) {
          dt_dv <- dt_dv %>% dplyr::slice_tail(n = n_sims)
        }
      }
      
      if ("Home range" %in% rv$which_question) {
        req(rv$hr$tbl)
        dt_hr <- rv$hr$tbl
        dt_hr <- dplyr::filter(dt_hr, .data$data == "Initial")
        if (is.null(rv$n_replicates)) {
          dt_hr <- dplyr::slice_tail(dt_hr, n = n_sims)
        }
      }
      
      if ("Speed & distance" %in% rv$which_question) {
        req(rv$sd$tbl)
        dt_sd <- rv$sd$tbl
        dt_sd <- dplyr::filter(dt_sd, .data$data == "Initial")
        if (is.null(rv$n_replicates)) {
          dt_sd <- dplyr::slice_tail(dt_sd, n = n_sims)
        }
      }
      
      dat <- data.frame(
        seed = numeric(0),
        device = character(0),
        taup = character(0),
        tauv = character(0),
        sigma = character(0),
        dur = character(0),
        dti = character(0),
        n = numeric(0),
        N1 = numeric(0),
        N2 = numeric(0))
      
      out <- suppressMessages(dplyr::full_join(dat, dt_dv))
      
      if ("Home range" %in% rv$which_question) {
        tmphr <- dt_hr %>% dplyr::select(-c(.data$device))
        out <- suppressMessages(
          out %>%
            dplyr::group_by(.data$seed) %>% 
            dplyr::full_join(dt_hr))
      }
      
      if ("Speed & distance" %in% rv$which_question) {
        out <- suppressMessages(
          out %>%
            dplyr::full_join(dt_sd))
      }
      
      out <- out %>%
        dplyr::distinct() %>% 
        dplyr::group_by(.data$seed) %>%
        dplyr::summarize(dplyr::across(
          dplyr::everything(), 
          ~ifelse(all(is.na(.)), NA, .[!is.na(.)][1])))
      
      # if (!is.null(rv$n_replicates)) {
      #   if (!is.null(rv$meta_tbl_replicates)) {
      #     out$replicate <- rep(1:rv$n_replicates,
      #                          each = nrow(out) / rv$n_replicates)
      #   }
      # }
      
      return(out)
      
    }) # end of reactive
    
    observe({
      req(rv$active_tab == 'report',
          rv$which_question,
          rv$dev$tbl,
          rv$simList,
          !rv$is_report)
      
      rv$report$tbl <- build_tbl_report()
      dat <- rv$report$tbl
      
      if (length(rv$simList) == 1) {
        if (nrow(dat) >= 2) {
          if (all(dat[nrow(dat) - 1,3:7] == dat[nrow(dat), 3:7]))
            dat <- dplyr::coalesce(dat[1, ], dat[2, ])
        }
      }
      
      rv$report$tbl <- dplyr::distinct(dat)
      rv$is_report <- TRUE
      
    }) # end of observe
    
    output$endTable <- reactable::renderReactable({
      req(rv$report$tbl,
          rv$is_analyses, 
          rv$which_question,
          rv$is_report)
      
      if (length(rv$which_question) == 2)
        req(rv$hr_completed, rv$sd_completed)
      
      # Column metadata:
      # i.e. each entry: list(label, min_width, bold, format)
      col_metadata <- list(
        replicate = list("Replicate", 80, FALSE, NULL),
        group = list("Group", 80, FALSE, NULL),
        taup = list("\u03C4\u209A", 100, TRUE, NULL),
        tauv = list("\u03C4\u1D65", 100, TRUE, NULL),
        sigma = list("\u03C3\u209A", 100, FALSE, NULL),
        dur = list("Duration", 80, TRUE, NULL),
        dti = list("Interval", 80, TRUE, NULL),
        n = list("n", 50, FALSE, "num_dig0"),
        N1 = list("N (area)", 80, FALSE, "num_dig1"),
        N2 = list("N (speed)", 80, FALSE, "num_dig1"),
        area = list("Area", 100, FALSE, NULL),
        area_err = list("Error", 80, FALSE, "pct_dig1"),
        area_err_min = list("95% LCI", 80, FALSE, "pct_dig1"),
        area_err_max = list("95% UCI", 80, FALSE, "pct_dig1"),
        ctsd = list("Speed", 100, FALSE, NULL),
        ctsd_err = list("Error", 80, FALSE, "pct_dig1"),
        ctsd_err_min = list("95% LCI", 80, FALSE, "pct_dig1"),
        ctsd_err_max = list("95% UCI", 80, FALSE, "pct_dig1"),
        dist = list("Distance", 100, FALSE, NULL),
        dist_err = list("Error", 80, FALSE, "pct_dig1"))
      
      format_map <- list(
        num_dig0 = reactable::colFormat(
          separators = TRUE, locale = "en-US", digits = 0),
        num_dig1 = reactable::colFormat(
          separators = TRUE, locale = "en-US", digits = 1),
        pct_dig1 = reactable::colFormat(
          separators = TRUE, locale = "en-US",
          percent = TRUE, digits = 1))
      
      .make_reactable_col <- function(id) {
        
        m <- col_metadata[[id]]
        label <- m[[1]]
        width <- m[[2]]
        bold <- m[[3]]
        fmt <- m[[4]]
        
        style_fn <- if (bold) {
          list(fontWeight = "bold")
        } else if (!is.null(fmt) && startsWith(fmt, "pct")) {
          function(value, index, name) format_perc(value)
        } else if (!is.null(fmt) && startsWith(fmt, "num")) {
          format_num
        } else {
          NULL
        }
        
        return(reactable::colDef(
          name = label,
          minWidth = width,
          style = style_fn,
          format = if (!is.null(fmt)) format_map[[fmt]] else NULL))
      }
      
      has_reps <- "replicate" %in% names(rv$report$tbl)
      
      base_columns <- c(
        if (has_reps) "replicate",
        "group", "taup", "tauv", "sigma",
        "dur", "dti", "n",
        "N1", "N2",
        "area", "area_err", "area_err_min", "area_err_max",
        "ctsd", "ctsd_err", "ctsd_err_min", "ctsd_err_max",
        "dist", "dist_err")
      
      offset <- if (has_reps) 1L else 0L
      
      choices_subset <- switch(
        paste(sort(rv$which_question), collapse = "+"),
        "Home range" = base_columns[c(
          seq_len(8L + offset),
          (10L + offset):(13L + offset))],
        "Speed & distance" = base_columns[c(
          seq_len(7L + offset), 
          9L + offset,
          (14L + offset):(19L + offset))],
        base_columns)
      
      out <- dplyr::select(rv$report$tbl,
                           -c(.data$device, .data$seed))
      
      if (!rv$grouped) {
        out <- dplyr::select(out, -.data$group)
        choices_subset <- setdiff(choices_subset, "group")
      }
      
      out <- dplyr::select(out, dplyr::all_of(choices_subset))
      
      if (has_reps) out <- dplyr::select(
        out, .data$replicate, dplyr::everything())
      
      grp_hr <- reactable::colGroup(
        name = "Home range",
        columns = c("area", "area_err", "area_err_min", "area_err_max"))
      grp_sd <- reactable::colGroup(
        name = "Speed",
        columns = c("ctsd", "ctsd_err", "ctsd_err_min", "ctsd_err_max"))
      grp_dist <- reactable::colGroup(
        name = "Distance",
        columns = c("dist", "dist_err"))
      
      grp_sizes_hr <- reactable::colGroup(
        name = "Sample sizes", columns = c("n", "N1"))
      grp_sizes_sd <- reactable::colGroup(
        name = "Sample sizes", columns = c("n", "N2"))
      grp_sizes_both <- reactable::colGroup(
        name = "Sample sizes", columns = c("n", "N1", "N2"))
      
      column_groups <- if (length(rv$which_question) == 2) {
        list(grp_sizes_both, grp_hr, grp_sd, grp_dist)
      } else if (rv$which_question == "Home range") {
        list(grp_sizes_hr, grp_hr)
      } else {
        list(grp_sizes_sd, grp_sd, grp_dist)
      }
      
      column_names <- Filter(
        Negate(is.null),
        stats::setNames(lapply(choices_subset, .make_reactable_col),
                        choices_subset))
      
      tbl <- reactable::reactable(
        out,
        compact = TRUE,
        highlight = TRUE,
        striped = TRUE,
        
        defaultPageSize = 5,
        paginationType = "jump",
        showPageSizeOptions = TRUE,
        pageSizeOptions = c(5, 10, 20),
        showPageInfo = FALSE,
        
        defaultColDef = reactable::colDef(
          headerClass = "rtable_header",
          align = "center",
          minWidth = 50),
        
        columns = column_names,
        columnGroups = column_groups
        
      ) # end of reactable
      
      return(tbl)
      
    }) # end of renderReactable // endTable
    
    
    # BLOCKS --------------------------------------------------------------
    ## Timescale parameters: ----------------------------------------------
    
    observe({
      req(rv$tau_p[[1]])
      
      mod_blocks_server(
        id = "repBlock_taup", 
        rv = rv, type = "tau", name = "tau_p",
        input_name = list(
          chr = "data_taup0",
          html = wrap_none("Position autocorrelation ",
                           "(\u03C4", tags$sub("p"), ")")))
      
    }) # end of observe
    
    observe({
      req(rv$tau_v[[1]])
      
      mod_blocks_server(
        id = "repBlock_tauv",
        rv = rv, type = "tau", name = "tau_v",
        input_name = list(
          chr = "data_tauv0",
          html = wrap_none("Velocity autocorrelation ",
                           "(\u03C4", tags$sub("v"), ")")))
      
    }) # end of observe
    
    ## Location variance: -------------------------------------------------
    
    observe({
      req(rv$sigma[[1]])
      
      mod_blocks_server(
        id = "repBlock_sigma",
        rv = rv, type = "sigma", name = "sigma",
        input_name = list(
          chr = "data_sigma0",
          html = wrap_none("Location variance ",
                           "(\u03C3", tags$sub("p"), ")")))
      
    }) # end of observe
    
    ## Sampling schedule: -------------------------------------------------
    
    observe({
      req(rv$active_tab == 'report')
      req(rv$datList, rv$id)
      
      mod_blocks_server(
        id = "repBlock_dur",
        rv = rv, data = rv$simList,
        type = "dur")
      
      mod_blocks_server(
        id = "repBlock_dti", 
        rv = rv, data = rv$simList,
        type = "dti")
      
    }) # end of observe
    
    ## Sample sizes: ------------------------------------------------------
    
    output$repUI_sizes <- renderUI({
      req(rv$dev$is_valid)
      
      if (is.null(rv$which_question) ||
          length(rv$which_question) > 1) {
        out <- tagList(
          mod_blocks_ui(ns("repBlock_n")),
          splitLayout(
            mod_blocks_ui(ns("repBlock_Narea")),
            mod_blocks_ui(ns("repBlock_Nspeed"))
          ))
      }
      
      if (length(rv$which_question) == 1 &&
          "Home range" %in% rv$which_question) {
        out <- splitLayout(
          mod_blocks_ui(ns("repBlock_n")),
          mod_blocks_ui(ns("repBlock_Narea"))) }
      
      if (length(rv$which_question) == 1 &&
          "Speed & distance" %in% rv$which_question) {
        out <- splitLayout(
          mod_blocks_ui(ns("repBlock_n")),
          mod_blocks_ui(ns("repBlock_Nspeed"))) }
      
      return(out)
    }) # end of renderUI, "repUI_sizes"
    
    observe({
      req(rv$active_tab == 'report', rv$simList)
      
      mod_blocks_server(
        id = "repBlock_n", 
        rv = rv, data = rv$simList, type = "n",
        options = list(rightBorder = FALSE,
                       marginBottom = TRUE))
      
    }) # end of observe
    
    observe({
      req(rv$active_tab == 'report', rv$simList, rv$simfitList)
      
      mod_blocks_server(
        id = "repBlock_Narea", 
        rv = rv, 
        data = rv$simList,
        obj = rv$simfitList,
        type = "N", name = "area")
      
    }) # end of observe
    
    observe({
      req(rv$active_tab == 'report',
          rv$simList, rv$ctsdList)
      
      req(length(rv$ctsdList) >= 1)
      
      mod_blocks_server(
        id = "repBlock_Nspeed", 
        rv = rv, 
        data = rv$simList,
        obj = rv$ctsdList,
        type = "N", name = "speed")
      
    }) # end of observe
    
    ## Outputs: -----------------------------------------------------------
    
    observe({
      req(!is.null(rv$simList), rv$hrErr, 
          rv$which_meta, rv$which_m)
      
      if (rv$which_meta == "none") {
        req(nrow(rv$hrErr) == length(rv$simList))
        mod_blocks_server(
          id = "repBlock_hrErr",
          rv = rv, type = "hr", name = "hrErr")
      } else {
        req(rv$metaErr)
        mod_blocks_server(
          id = "repBlock_hrErr",
          rv = rv, type = "hr", name = "metaErr")
      }
      
      if ("Home range" %in% rv$which_question) {
        shinyjs::show(id = "repBox_hr_err") 
      } else { shinyjs::hide(id = "repBox_hr_err") }
      
    }) # end of observe
    
    observe({
      req(rv$simList, rv$speedErr, rv$which_meta)
      
      if (rv$which_meta == "none") {
        req(nrow(rv$speedErr) == length(rv$simList))
        mod_blocks_server(
          id = "repBlock_speedErr",
          rv = rv, type = "ctsd", name = "speedErr")
        
      } else {
        req(rv$metaErr)
        mod_blocks_server(
          id = "repBlock_speedErr",
          rv = rv, type = "ctsd", name = "metaErr")
      }
      
      if ("Speed & distance" %in% rv$which_question)
        shinyjs::show(id = "repBox_speed_err") else
          shinyjs::hide(id = "repBox_speed_err")
      
    }) # end of observe
    
    # observe({
    #   req(rv$ctsdList, rv$distErr)
    #   req(nrow(rv$distErr) == length(rv$simList))
    #   
    #   if ("Speed & distance" %in% rv$which_question)
    #     shinyjs::show(id = "repBox_dist_err") else
    #       shinyjs::hide(id = "repBox_dist_err")
    #   
    #   mod_blocks_server(
    #     id = "repBlock_distErr",
    #     rv = rv, type = "dist", name = "distErr")
    #   
    # }) # end of observe
    
    # DOWNLOAD R SCRIPT ---------------------------------------------------
    
    output$download_script <- downloadHandler(
      filename = function() {
        paste0("movedesign-script_", 
               rv$species, "_", Sys.Date(), ".R")
      },
      content = function(file) {
        
        if (rv$which_m == "get_all") {
          n_tags <- rv$n_units
        } else if (rv$which_m == "get_m") {
          n_tags <- rv$n_tags
        } else {
          n_tags <- length(rv$simList)
        }
        
        .add_break <- "\n"
        
        r_code <- paste0(
          "# Load package:\n",
          "library(movedesign)\n")
        
        if (rv$data_type == "selected") {
          r_code <- paste0(
            r_code,
            "library(ctmm)\n")
        }
        
        n_seeds <- length(unlist(rv$seedList))
        
        txt_grouped <- if (isTRUE(rv$grouped)) {
          ", grouped = TRUE"
        } else {
          ""
        }
        
        txt_seeds <- paste0(
          "# Derive the simulation seeds (one per tag):\n",
          "seedList <- md_seeds(seedInit, ", n_seeds,
          txt_grouped, ")\n")
        
        r_code <- paste0(
          r_code,
          .add_break,
          "# Set initial seed:\n",
          "seedInit <- ", rv$seedInit, "\n",
          .add_break,
          txt_seeds,
          .add_break)
        
        if (rv$data_type == "simulated") {
          
          if (!rv$grouped) {
            
            .get_estimate <- function(x) {
              list(value = x$All["est", "value"],
                   unit = x$All["est", "unit"])
            }
            
            tau_p_est <- .get_estimate(rv$tau_p)
            tau_v_est <- .get_estimate(rv$tau_v)
            sigma_est <- .get_estimate(rv$sigma)
            
            r_code <- paste0(
              r_code,
              "input <- md_simulate(\n",
              "  grouped = ", rv$grouped, ",\n",
              "  tau_p = list(value = ", tau_p_est$value,
              ", unit = \"", tau_p_est$unit, "\"),\n",
              "  tau_v = list(value = ", tau_v_est$value,
              ", unit = \"", tau_v_est$unit, "\"),\n",
              "  sigma = list(value = ", sigma_est$value,
              ", unit = \"", sigma_est$unit, "\"),\n",
              "  dur = list(value = ", rv$dur$value[[1]],
              ", unit = \"", rv$dur$unit[[1]], "\"),\n",
              "  dti = list(value = ", rv$dti$value[[1]],
              ", unit = \"", rv$dti$unit[[1]], "\"),\n",
              "  n_individuals = ", n_tags, ",\n")
            
          } else {
            
            .get_grouped_parameters <- function(param, name) {
              groups <- setdiff(names(param), "All")
              
              group_strings <- vapply(groups, function(g) {
                val <- param[[g]]$value[2]
                unit <- param[[g]]$unit[2]
                paste0("  ", g, " = list(value = ",
                       val, ", unit = \"", unit, "\")")
              }, character(1))
              
              paste0(name, " = list(\n",
                     paste(group_strings, collapse = ",\n"), "\n)")
            }
            
            tau_p_str <- .get_grouped_parameters(rv$tau_p, "tau_p")
            tau_v_str <- .get_grouped_parameters(rv$tau_v, "tau_v")
            sigma_str <- .get_grouped_parameters(rv$sigma, "sigma")
            
            r_code <- paste0(
              r_code,
              "input <- md_simulate(\n",
              "  grouped = ", rv$grouped, ",\n",
              "  ", tau_p_str, ",\n",
              "  ", tau_v_str, ",\n",
              "  ", sigma_str, ",\n",
              "  dur = list(value = ", rv$dur$value[[1]],
              ", unit = \"", rv$dur$unit[[1]], "\"),\n",
              "  dti = list(value = ", rv$dti$value[[1]],
              ", unit = \"", rv$dti$unit[[1]], "\"),\n",
              "  n_individuals = ", n_tags, ",\n")
          }
          
        } else {
          
          if (rv$data_type == "uploaded") {
            
            txt_ids <- paste0(
              '"', names(rv$datList)[
                names(rv$datList) %in% rv$id], '"',
              collapse = ", ")
            
            r_code <- paste0(
              r_code,
              "# Read-in data:\n",
              "data <- read.csv(...)\n",
              "data_tel <- as.telemetry(data)\n",
              " \n",
              "# Keep the individuals selected in the app:\n",
              "ids <- c(", txt_ids, ")\n",
              "data_tel <- data_tel[ids]\n",
              " \n",
              # "# NOTE: model selection runs again here, so the fits\n",
              # "# may differ from the ones the app used.\n",
              "# Run movement model selection:\n",
              "fits <- list()\n",
              "for (i in seq_along(data_tel)) {\n",
              "  print(paste(i, \"out of\", length(data_tel)))\n",
              "  guess <- ctmm.guess(data_tel[[i]], ",
              "interactive = F)\n",
              "  fits[[i]] <- ctmm.select(data_tel[[i]], guess, ",
              "trace = 2)\n",
              "}\n",
              "summary(fits)\n",
              " \n")
          }
          
          if (rv$data_type == "selected") {
            
            txt_ids <- paste0(
              '"', names(rv$datList)[
                names(rv$datList) %in% rv$id], '"',
              collapse = ", ")
            
            r_code <- paste0(
              r_code,
              "# Read-in data:\n",
              "data(", rv$species, ")\n",
              "data_tel <- ", rv$species, "\n",
              " \n",
              "# Run movement model selection:\n",
              "fits <- list()\n",
              "for (i in seq_along(data_tel)) {\n",
              "  guess <- ctmm.guess(data_tel[[i]], ",
              "interactive = F)\n",
              "  fits[[i]] <- ctmm.select(data_tel[[i]], guess)\n",
              "}\n",
              "summary(fits)\n",
              " \n")
          }
          
          if (!rv$grouped) {
            
            if (rv$which_m == "get_all") {
              n_individuals <- rv$n_units
            } else if (rv$which_m == "get_m") { 
              n_individuals <- rv$n_tags * 2
            } else {
              n_individuals <- length(rv$simList)
            }
            
            r_code <- paste0(
              r_code,
              "# Prepare initial study design object:\n",
              "input <- md_prepare(\n",
              "  species = \"", rv$species, "\",\n",
              "  data = data_tel,\n",
              "  models = fits,\n",
              "  n_individuals = ", n_individuals, ",\n")
            
            if (rv$which_m != "get_all") {
              r_code <- paste0(
                r_code,
                "  dur = list(value = ", rv$dur$value,
                ", unit = \"", rv$dur$unit,"\"),\n",
                "  dti = list(value = ", rv$dti$value,
                ", unit = \"", rv$dti$unit,"\"),\n")
            }
            
            r_code <- paste0(
              r_code,
              "  add_individual_variation = ",
              rv$add_ind_var, ",\n")
            
          } else {
            
            # Extract groups:
            groups <- rv$groups$intro
            group_code <- paste0(
              "  groups = list(\n",
              "    A = c(", paste0('"', groups$A, '"', 
                                   collapse = ", "), "),\n",
              "    B = c(", paste0('"', groups$B, '"', 
                                   collapse = ", "), ")),\n")
            
            r_code <- paste0(
              r_code,
              "# Prepare initial study design object:\n",
              "input <- md_prepare(\n",
              "  species = \"", rv$species, "\",\n",
              "  data = data_tel,\n",
              "  models = fits,\n",
              group_code,
              "  n_individuals = ", n_tags, ",\n")
            
            if (rv$which_m != "get_all") {
              r_code <- paste0(
                r_code,
                "  dur = list(value = ", rv$dur$value,
                ", unit = \"", rv$dur$unit,"\"),\n",
                "  dti = list(value = ", rv$dti$value,
                ", unit = \"", rv$dti$unit,"\"),\n")
            }
            
            r_code <- paste0(
              r_code,
              "  add_individual_variation = ",
              rv$add_ind_var, ",\n")
          }
        }
        
        if (length(rv$which_question) == 2) {
          r_code <- paste0(
            r_code,
            "  set_target = c(\"", rv$set_target[[1]], "\", \"",
            rv$set_target[[2]], "\"),\n")
          
        } else {
          r_code <- paste0(
            r_code,
            "  set_target = c(\"", rv$set_target[[1]], "\"),\n")
        }
        
        if (rv$which_meta == "compare") {
          which_meta <- "ratio"
        } else {
          which_meta <- rv$which_meta
        }
        
        r_code <- paste0(
          r_code,
          "  which_meta = \"", which_meta, "\",\n",
          "  parallel = ", rv$parallel, ",\n",
          "  .seed = seedInit)\n")
        
        if (rv$which_m == "get_all") {
          
          r_code <- paste0(
            r_code,
            " \n",
            "# Run optimization function:\n",
            "out_optimal <- md_optimize(\n",
            "  input,\n",
            "  n_replicates = ", rv$n_replicates, ",\n",
            "  error_threshold = ", rv$error_threshold, ",\n",
            "  .seeds = seedList,\n",
            "  plot = TRUE)\n")
          
        } else {
          
          r_code <- paste0(
            r_code,
            " \n",
            "# Run initial study design simulation:\n",
            "output_run <- md_run(input, .seeds = seedList)\n",
            " \n")
          
          if (isTRUE(rv$random)) {
            r_code <- paste0(
              r_code,
              "# Preview outputs from current simulation ",
              "(one replicate):\n",
              "md_plot_preview(output_run, .seed = seedList[[1]],\n",
              "                n_resamples = ", rv$n_resamples, ",\n",
              "                error_threshold = ", rv$error_threshold,
              ")\n \n")
          } else {
            r_code <- paste0(
              r_code,
              "# Preview outputs from current simulation ",
              "(one replicate):\n",
              "md_plot_preview(output_run, .seed = seedInit,\n",
              "                error_threshold = ", rv$error_threshold,
              ")\n \n")
          }
          
          if (rv$data_type != "simulated") {
            
            r_code <- paste0(
              r_code,
              "# Run more replicates to stabilize outputs:\n",
              "n_replicates <- ", rv$n_replicates %||% 5, "\n",
              "output_run_rep <- md_replicate(\n",
              "  input,\n",
              "  n_replicates = n_replicates,\n",
              "  error_threshold = ", rv$error_threshold, ",\n",
              "  parallel = ", rv$parallel, ")\n",
              "md_check(output_run_rep)\n",
              " \n",
              "# Plot final study design evaluation:\n",
              "md_plot(output_run_rep)\n",
              " \n")
          }
        }
        
        writeLines(r_code, file)
        
      }
    )
    
  }) # end of moduleServer
}

## To be copied in the UI
# mod_tab_report_ui("tab_report_1")

## To be copied in the server
# mod_tab_report_server("tab_report_1")
