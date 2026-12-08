#' comp_m UI Function
#' 
#' @description Module for running multiple simulations
#' 
#' @param id,input,output,session Internal parameters for {shiny}
#' 
#' @noRd
#' 
#' @importFrom shiny NS tagList
mod_comp_m_ui <- function(id) {
  ns <- NS(id)
  tagList(
    
    # Number of simulations: ----------------------------------------------
    
    shinydashboardPlus::box(
      title = span("Simulations", class = "ttl-box_solid"),
      id = ns("mBox_nsims"),
      status = "warning",
      width = NULL,
      solidHeader = TRUE,
      collapsible = FALSE,
      
      column(
        width = 12, align = "left",
        
        fluidRow(
          p(style = "padding: 0px;"),
          
          shinyWidgets::autonumericInput(
            inputId = ns("nsims"),
            label = "Number of tags:",
            currencySymbol = " tag(s)",
            currencySymbolPlacement = "s",
            decimalPlaces = 0,
            minimumValue = 1,
            maximumValue = 100,
            value = 1, wheelStep = 1),
          
          shinyWidgets::autonumericInput(
            inputId = ns("nsims_max"),
            label = "Number of tags (maximum):",
            currencySymbol = " tag(s)",
            currencySymbolPlacement = "s",
            decimalPlaces = 0,
            minimumValue = 2,
            maximumValue = 500,
            value = 2, wheelStep = 2),
          
          shinyWidgets::autonumericInput(
            inputId = ns("n_replicates_minimize"),
            label = "Number of replicates:",
            currencySymbol = " replicates(s)",
            currencySymbolPlacement = "s",
            decimalPlaces = 0,
            minimumValue = 5,
            maximumValue = 500,
            value = 5,
            wheelStep = 1),
          
          fluidRow(
            column(width = 12,
                   verbatimTextOutput(outputId = ns("txt_m_groups")))),
          br(),
          
          shiny::uiOutput(ns("mUI_nsims_iter")),
          uiOutput(ns("error_threshold_for_m")),
          
          fluidRow(
            column(width = 12,
                   div(id = ns("txt_ratio_label"),
                       p(style = "text-align: left !important;",
                         HTML("&nbsp;"), "Ratio:") %>%
                         tagAppendAttributes(class = 'label_split')),
                   
                   verbatimTextOutput(outputId = ns("txt_ratio"))))
          
        ) # end of fluidRow
      ), # end of column
      
      footer = column(
        width = 12, align = "right",
        style = "padding-left: 0px; padding-right: 0px;",
        
        shiny::actionButton(
          inputId = ns("mButton_repeat"),
          icon = icon("bolt"),
          label = "Simulate",
          class = "btn-sims",
          width = "125px")
        
      ) # end of column (footer)
    ), # end of box, "mBox_nsims"
    
  ) # end of tagList
}

#' comp_m Server Functions
#' 
#' @noRd
mod_comp_m_server <- function(id, rv,
                              set_analysis = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    pal <- load_pal()
    
    # MAIN REACTIVE VALUES ------------------------------------------------
    
    rv$m <- reactiveValues(proceed = NULL,
                           needs_fit = NULL,
                           history = NULL,
                           tmpList = NULL)
    
    observeEvent(input$error_threshold, {
      rv$error_threshold <- input$error_threshold / 100
    }, priority = 1, ignoreInit = TRUE)
    
    observe({
      req(rv$which_m)
      req(rv$which_m == "get_m")
      rv$n_replicates <- input$n_replicates_minimize
    })
    
    ## Estimating time: ---------------------------------------------------
    
    estimating_time <- reactive({
      
      out_time <- guess_time(data = rv$simList,
                             error = rv$error,
                             parallel = rv$parallel)
      return(out_time)
      
    }) %>% # end of reactive, estimating_time()
      bindCache(c(rv$tau_p,
                  rv$tau_v,
                  rv$dur,
                  rv$dti,
                  length(rv$simList),
                  rv$error,
                  rv$parallel))
    
    # DYNAMIC UI ELEMENTS -------------------------------------------------
    ## Hide elements at start: --------------------------------------------
    
    shinyjs::hide(id = "mBox_nsims")
    
    shinyjs::hide(id = "ratio")
    shinyjs::hide(id = "txt_ratio")
    shinyjs::hide(id = "txt_ratio_label")
    
    shinyjs::hide(id = "nsims")
    shinyjs::hide(id = "nsims_max")
    shinyjs::hide(id = "n_replicates_minimize")
    shinyjs::hide(id = "mUI_nsims_iter")
    
    ## Reveal elements based on workflow: ---------------------------------
    
    observe({
      req(rv$which_meta)
      
      if ("compare" == rv$which_meta) {
        shinyjs::show(id = "ratio")
        shinyjs::show(id = "txt_ratio_label")
        shinyjs::show(id = "txt_ratio")
        
      }
      
      if ("mean" == rv$which_meta) {
        shinyjs::hide(id = "ratio")
        shinyjs::hide(id = "txt_ratio_label")
        shinyjs::hide(id = "txt_ratio")
      }
      
      if ("none" == rv$which_meta) {
        shinyjs::hide(id = "nsims")
        shinyjs::hide(id = "nsims_max")
      }
      
    }) %>% # end of observe,
      bindEvent(rv$which_meta)
    
    observe({
      req(rv$which_m)
      shinyjs::show("error_threshold")
      
      if (rv$which_m == "set_m") {
        req(input$nsims)
        rv$n_sims <- as.numeric(input$nsims)
      } else if (rv$which_m == "get_m") {
        req(input$nsims_max)
        rv$n_sims <- as.numeric(input$nsims_max)
      }
      
    }) %>% # end of observe,
      bindEvent(list(rv$active_tab,
                     input$nsims,
                     input$nsims_max))
    
    observe({
      req(rv$which_m, rv$which_meta)
      req(rv$active_tab == 'hr' || rv$active_tab == 'ctsd')
      
      if (rv$which_m == "set_m") {
        shinyjs::show(id = "nsims")
        shinyjs::hide(id = "nsims_max")
        shinyjs::hide(id = "n_replicates_minimize")
      } else if (rv$which_m == "get_m") {
        shinyjs::hide(id = "nsims")
        shinyjs::show(id = "nsims_max")
        shinyjs::show(id = "n_replicates_minimize")
      } else {
        shinyjs::hide(id = "nsims")
        shinyjs::hide(id = "nsims_max")
        shinyjs::hide(id = "n_replicates_minimize")
      }
      
      req(length(rv$simList) >= 2)
      wheel_step <- ifelse("compare" %in% rv$which_meta, 2, 1)
      
      req(rv$which_m == "set_m")
      set_value <- length(rv$simList)
      
      shinyWidgets::updateAutonumericInput(
        session = session,
        inputId = "nsims",
        label = "Number of tags (total):",
        value = set_value,
        options = list(
          decimalPlaces = 0,
          minimumValue = 1,
          maximumValue = 100,
          wheelStep = wheel_step))
      
    }) %>% # end of observe,
      bindEvent(rv$active_tab)
    
    observe({
      req(rv$which_meta, rv$is_analyses)
      
      if (rv$is_analyses && rv$which_meta != "none")
        shinyjs::show(id = "mBox_nsims") else
          shinyjs::hide(id = "mBox_nsims")
      
    }) # end of observe
    
    observe({
      req(rv$active_tab == 'meta')
      shinyjs::show(id = "mBox_nsims")
      
    }) # end of observe
    
    ## Render number of simulations: --------------------------------------
    
    observe({
      req(rv$which_m)
      
      if (rv$which_m == "set_m")
        shinyjs::hide(id = "nsims") else
          shinyjs::show(id = "nsims")
      
    }) # end of observe
    
    ## Update number of tags: ---------------------------------------------
    
    observe({
      req(rv$simList)
      req(rv$active_tab == 'hr' || rv$active_tab == 'ctsd')
      req(length(rv$simList) == 1)
      
      wheel_step <- ifelse("compare" %in% rv$which_meta, 2, 1)
      
      shinyWidgets::updateAutonumericInput(
        session = session,
        inputId = "nsims",
        label = "Number of tags (total):",
        value = 1,
        options = list(
          decimalPlaces = 0,
          minimumValue = 1,
          maximumValue = 100,
          wheelStep = wheel_step))
      
    }) %>% # end of observe,
      bindEvent(rv$simList)
    
    ## Rendering effect size (based on groups): ---------------------------
    
    output$txt_ratio <- renderText({
      req("compare" %in% rv$which_meta)
      req(rv$metaList_groups[[1]],
          rv$set_analysis)
      req(rv$set_analysis == set_analysis)
      
      meta <- rv$metaList_groups[[1]][[rv$set_analysis]]
      req(meta)
      
      ratio <- round(.get_ratios(meta)$est, 1)
      req(ratio)
      
      out_txt <- NULL
      if (rv$set_analysis == "hr") {
        var <- "home range area"
        txt_diff <- c("smaller", "larger")
      } else if (rv$set_analysis == "ctsd") {
        var <- "speed"
        txt_diff <- c("slower", "faster")
      } else {
        return(NULL)
      }
      
      if (ratio == 1) {
        out_txt <- paste0(
          "Group A's ", var, " should be equal to Group B's.")
      } else if (ratio < 1) {
        out_txt <- paste0(
          "Group A's ", var, " should be ",
          round(abs(100 - ratio * 100), 1),
          "% ", txt_diff[[1]], " than Group B's.")
      } else if (ratio > 1) {
        out_txt <- paste0(
          "Group A's ", var, " should be ",
          round(abs(100 - ratio * 100), 1),
          "% ", txt_diff[[2]], " than Group B's.")
      }
      
      return(out_txt)
      
    }) %>% # end of renderText, "txt_ratio",
      bindEvent(rv$set_analysis)
    
    ## Rendering number of tags per group: --------------------------------
    
    output$txt_m_groups <- renderText({
      req(input$nsims, "compare" %in% rv$which_meta)
      req(input$nsims > 1)
      
      m_each <- floor(input$nsims / 2)
      return(paste(m_each, ifelse(m_each == 1, "tag", "tags"),
                   "per group"))
      
    }) %>% # end of renderText, "txt_m_groups",
      bindEvent(input$nsims)
    
    ## Rendering (and updating) error threshold: --------------------------
    
    output$error_threshold_for_m <- renderUI({
      
      shinyWidgets::numericInputIcon(
        inputId = ns("error_threshold"),
        label = "Error threshold:",
        min = 1, max = 100, step = 1,
        value = rv$error_threshold * 100,
        icon = list(NULL, icon("percent")),
        help_text =  "Must be between 1 and 100.")
    })
    
    observe({
      req(rv$active_tab == 'hr' || rv$active_tab == 'ctsd')
      
      shinyWidgets::updateNumericInputIcon(
        session = session,
        input = "error_threshold",
        value = rv$error_threshold * 100)
      
    }, priority = 1) %>% # end of observe,
      bindEvent(rv$active_tab)
    
    ## Rendering iteration size: ------------------------------------------
    
    output$mUI_nsims_iter <- shiny::renderUI({
      req(rv$which_m, rv$n_sims)
      req(rv$n_sims > 0)
      
      v <- input$nsims_iter %||% 2
      
      shinyWidgets::sliderTextInput(
        inputId = ns("nsims_iter"),
        label = paste0("Check convergence every ", v, " tags:"),
        choices = seq(2, max(2, round(rv$n_sims / 2, 0)), by = 2),
        selected = v)
      
    }) # end of renderUI
    
    observe({
      if (rv$which_m == "set_m") {
        shinyjs::hide(id = "mUI_nsims_iter")
      } else if (rv$n_sims <= 8) {
        shinyjs::hide(id = "mUI_nsims_iter")
      } else {
        shinyjs::show(id = "mUI_nsims_iter")
      }
    }) %>% # end of observe,
      bindEvent(rv$n_sims)
    
    # SIMULATIONS ---------------------------------------------------------
    ## Run multiple simulations (set number of tags): ---------------------
    
    observe({
      req(rv$which_meta,
          rv$which_m == "set_m")
      req(rv$datList,
          rv$dur, rv$dti,
          rv$dev$is_valid,
          rv$simList)
      
      if (rv$data_type != "simulated") req(rv$fitList)
      else req(rv$modList)
      
      if ("compare" %in% rv$which_meta) req((rv$n_sims - 2) > 0)
      else req((rv$n_sims - 1) > 0)
      
      rv$m$needs_fit <- FALSE
      
      start <- Sys.time()
      tmpList <- list()
      
      m_available <- input$nsims - length(rv$simList)
      if (rv$grouped) m_available <- floor(m_available / 2)
      
      if (length(m_available) == 0 || m_available == 0) {
        shinybusy::remove_modal_spinner()
        
        # If more simulations are requested for both questions
        # (case when simList is done, but ctsdList is not):
        if (!is.null(rv$ctsdList) && !is.null(rv$akdeList))
          if (length(rv$simList) == length(rv$akdeList) &&
              length(rv$simList) != length(rv$ctsdList) &&
              rv$active_tab == "ctsd") {
            rv$sd_completed <- FALSE
            rv$m$proceed <- TRUE
          }
      }
      
      req(length(m_available) > 0)
      req(m_available > 0)
      if (rv$which_meta == "compare") req(rv$groups)
      if (rv$add_ind_var) req(rv$meanfitList)
      
      rv$meta_tbl <- NULL
      
      shinybusy::show_modal_spinner(
        spin = "fading-circle",
        color = "var(--sea)",
        text = tagList(span(
          style = "font-size: 18px;",
          span("Simulating multiple", style = "color: #797979;"),
          wrap_none(span("datasets", class = "cl-sea"),
                    span("...", style = "color: #797979;")))
        ))
      
      shinyFeedback::showToast(
        type = "info",
        message = paste0("Simulating ", rv$n_sims, " datasets..."),
        .options = list(
          progressBar = FALSE,
          closeButton = TRUE,
          preventDuplicates = TRUE,
          positionClass = "toast-bottom-right")
      )
      
      msg_log(
        style = "warning",
        message = paste0("Simulations ",
                         msg_warning("in progress"), "..."))
      
      tmpnames_new <- list()
      for (i in seq_len(m_available)) {
        
        rv$seed0 <- generate_seed(rv$seedList)
        simList <- simulating_data(rv, rv$seed0)
        if (!rv$grouped) {
          names(simList) <- c(rv$seed0)
        } else {
          rv$groups[[2]][["A"]] <- c(as.character(rv$groups[[2]]$A),
                                     as.character(rv$seed0))
          rv$groups[[2]][["B"]] <- c(as.character(rv$groups[[2]]$B),
                                     as.character(rv$seed0 + 1))
          names(simList) <- c(rv$seed0, rv$seed0 + 1)
        }
        
        # If there is tag failure:
        
        failure_occurred <- FALSE
        if (!is.null(rv$fail_prob)) {
          if (req(rv$fail_prob) > 0) {
            
            fail_prob <- rv$fail_prob
            simList <- lapply(simList, function(x) {
              
              failure_occurred <- sample(
                c(FALSE, TRUE), size = 1,
                prob = c(1 - fail_prob, fail_prob))
              
              to_keep_vec <- rep(1, nrow(x))
              if (failure_occurred) {
                
                to_keep_vec <- c(rep(1, 10), cumprod(
                  1 - stats::rbinom(nrow(x) - 10, 1, prob = 0.01)))
                if (!any(to_keep_vec == 0)) failure_occurred <- FALSE
                
                rv$dev_failed <- c(rv$dev_failed, failure_occurred)
                return(x[to_keep_vec == 1, ])
                
              } else {
                rv$dev_failed <- c(rv$dev_failed, failure_occurred)
                return(x)
              }
              
            }) # end of lapply
            
          } # end of if (rv$fail_prob > 0)
        } else rv$dev_failed <- c(rv$dev_failed, failure_occurred)
        
        # If there is data loss:
        
        if (!is.null(rv$lost))
          if (rv$lost$perc > 0) {
            
            simList <- lapply(simList, function(x) {
              to_keep <- round(nrow(x) * (1 - rv$lost$perc), 0)
              to_keep_vec <- sort(
                sample(seq_len(nrow(x)), to_keep, replace = FALSE))
              x[to_keep_vec, ] })
            
          } # end of data loss
        
        # If there are errors associated with each location:
        
        if (!is.null(rv$error))
          if (req(rv$error) > 0) {
            
            simList <- lapply(simList, function(x) {
              
              x$error_x <- x$error_y <- stats::rnorm(
                nrow(x), mean = 0, sd = rv$error)
              
              x$HDOP <- sqrt(2) * sqrt(x$error_x^2 + x$error_y^2) /
                sqrt(-2 * log(0.05))
              
              x$original_x <- x$x
              x$original_y <- x$y
              x[c("x", "y")] <- x[c("x", "y")] + c(x$error_x,
                                                   x$error_y)
              
              ctmm::uere(x) <- 1
              
              return(x) })
            
          } # end of location error
        
        # Add to lists:
        
        if (rv$grouped) {
          tmpList <- c(tmpList, simList)
          tmpnames_new[[i]] <- names(simList)
          tmpnames <- names(rv$simList)
          
          rv$simList <- c(rv$simList, simList)
          rv$seedList <- c(rv$seedList, rv$seed0, rv$seed0 + 1)
          names(rv$simList) <- c(tmpnames, rv$seed0, rv$seed0 + 1)
        } else {
          tmpList[[i]] <- simList[[1]]
          tmpnames_new[[i]] <- names(simList)
          tmpnames <- names(rv$simList)
          
          rv$simList[[length(rv$simList) + 1]] <- simList[[1]]
          rv$seedList[[length(rv$seedList) + 1]] <- rv$seed0
          names(rv$simList) <- c(tmpnames, rv$seed0)
        }
        
      } # end of for loop
      
      rv$tmpList <- tmpList
      names(rv$tmpList) <- do.call(c, tmpnames_new)
      
      rv$dev$n <- lapply(seq_along(rv$simList), function(x)
        nrow(rv$simList[[x]]))
      
      rv$m$needs_fit <- TRUE
      rv$is_analyses <- FALSE
      rv$hr_completed <- FALSE
      rv$sd_completed <- FALSE
      
      msg_log(
        style = "success",
        message = paste0("Simulations ",
                         msg_success("completed"), "."),
        run_time = difftime(Sys.time(), start, units = "sec"))
      
      shinyFeedback::showToast(
        type = "success",
        message = "Simulations completed!",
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
      
    }, label = "o-m_sims") %>% # end of observer
      bindEvent(input$mButton_repeat)
    
    observe({
      req(rv$which_m == "set_m",
          rv$datList,
          rv$simList,
          rv$simfitList,
          rv$dur,
          rv$dti,
          rv$dev$is_valid,
          rv$m$needs_fit)
      req(rv$set_analysis == set_analysis)
      
      rv$m$proceed <- NULL
      
      loading_modal("Calculating run time")
      expt <- estimating_time()
      
      confirm_time <- NULL
      if ((as.numeric(expt$max) %#% expt$unit) > 900) {
        
        shinyalert::shinyalert(
          className = "modal_warning",
          title = "Do you wish to proceed?",
          callbackR = function(x) {
            confirm_time <- x
          },
          text = tagList(span(
            "Expected run time for the next phase", br(),
            "is approximately",
            span(expt$min, "\u2013", expt$max,
                 class = "cl-dgr"),
            wrap_none(span(expt$unit,
                           class = "cl-dgr"), ".")
          )),
          type = "warning",
          showCancelButton = TRUE,
          cancelButtonText = "Stop",
          confirmButtonCol = pal$mdn,
          confirmButtonText = "Proceed",
          html = TRUE
        )
      } else { confirm_time <- TRUE }
      
      shinybusy::remove_modal_spinner()
      
      req(confirm_time)
      
      start <- Sys.time()
      m_available <- length(rv$tmpList)
      loading_modal("Selecting movement model", type = "fit",
                    exp_time = rv$expt,
                    n = m_available,
                    parallel = rv$parallel)
      
      simList <- rv$tmpList
      
      if (is.null(rv$error)) {
        guessList <- lapply(seq_along(simList), function (x)
          ctmm::ctmm.guess(simList[[x]], interactive = FALSE))
      } else {
        guessList <- lapply(seq_along(simList), function (x)
          ctmm::ctmm.guess(simList[[x]],
                           CTMM = ctmm::ctmm(error = TRUE),
                           interactive = FALSE))
      }
      
      if (rv$parallel) {
        
        msg_log(
          style = "warning",
          message = paste0("Model selection for ", m_available,
                           " simulation(s) (out of ", rv$n_sims, ") ",
                           msg_warning("in progress"), ","),
          detail = "This may take a while...")
        
        simfitList <- fitting_models(simList,
                                     set_target = rv$set_analysis,
                                     .dur = rv$dur,
                                     .dti = rv$dti,
                                     .tau_p = rv$tau_p,
                                     .tau_v = rv$tau_v,
                                     .error_m = rv$error,
                                     .check_sampling = TRUE,
                                     .rerun = TRUE,
                                     parallel = rv$parallel)
        
        rv$dev$N1 <- c(rv$dev$N1, extract_dof(simfitList, "area"))
        rv$dev$N2 <- c(rv$dev$N2, extract_dof(simfitList, "speed"))
        
        rv$simfitList <- c(rv$simfitList, simfitList)
        names(rv$simfitList) <- names(rv$simList)
        
        lapply(seq_along(simList), function(x) {
          nm <- names(rv$simList)[[(rv$n_sims - m_available) + x]]
          
          group <- 1
          if (rv$grouped) {
            group <- ifelse(nm %in% rv$groups[[2]]$A, "A", "B")
          }
          
          pars <- .get_ind_pars(
            rv, group, rv$seedList[[(rv$n_sims - m_available) + x]])
          tau_p <- pars$tau_p
          tau_v <- pars$tau_v
          sigma <- pars$sigma
          
          rv$dev$tbl <- rbind(
            rv$dev$tbl,
            .build_tbl(
              device = rv$device_type,
              group = if (rv$grouped) group else NA,
              data = simList[[x]],
              seed = names(simList)[[x]],
              obj = simfitList[[x]],
              tau_p = tau_p,
              tau_v = tau_v,
              sigma = sigma))
        })
        
      } else {
        
        for (i in seq_along(simList)) {
          msg_log(
            style = "warning",
            message = paste0("Model fit for sim no. ", i,
                             " ", msg_warning("in progress"), ","),
            detail = "Please wait for model selection to finish:")
          
          start_i <- Sys.time()
          fit <- par.ctmm.select(simList[i], guessList[i])
          time_i <- difftime(Sys.time(), start_i, units = "secs")
          
          rv$simfitList[[length(rv$simfitList) + 1]] <- fit
          rv$dev$N1 <- c(rv$dev$N1, extract_dof(fit, "area"))
          rv$dev$N2 <- c(rv$dev$N2, extract_dof(fit, "speed"))
          
          nm <- names(rv$simList)[[(rv$n_sims - m_available) + i]]
          
          group <- 1
          if (rv$grouped) {
            group <- ifelse(nm %in% rv$groups[[2]]$A, "A", "B")
          }
          
          pars <- .get_ind_pars(
            rv, group, rv$seedList[[(rv$n_sims - m_available) + i]])
          tau_p <- pars$tau_p
          tau_v <- pars$tau_v
          sigma <- pars$sigma
          
          rv$dev$tbl <- rbind(
            rv$dev$tbl,
            .build_tbl(
              device = rv$device_type,
              group = if (rv$grouped) group else NA,
              data = simList[[i]],
              seed = rv$seedList[[(rv$n_sims - m_available) + i]],
              obj = fit,
              tau_p = tau_p,
              tau_v = tau_v,
              sigma = sigma))
          
          msg_log(
            style = "warning",
            message = paste0("Model fit for sim no. ", i, " ",
                             msg_success("completed"), "..."),
            run_time = time_i)
        }
      }
      
      rv$m$needs_fit <- FALSE
      fit_time <- difftime(Sys.time(), start, units = "secs")
      msg_log(
        style = 'success',
        message = paste0("Model selection for ", m_available,
                         " simulation(s) ",
                         msg_success("completed"), "."),
        run_time = fit_time)
      
      rv$m$proceed <- TRUE
      
      shinyFeedback::showToast(
        type = "success",
        message = "Simulations completed!",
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
      
    }, label = "o-m_sims_fit") %>% # end of observe,
      bindEvent(rv$m$needs_fit)
    
    ## Run multiple simulations (minimum number of tags): -----------------
    
    observe({
      req(rv$which_question,
          rv$which_meta != "none",
          rv$which_m == "get_m")
      req(rv$datList,
          rv$dur, rv$dti,
          rv$dev$is_valid,
          rv$simList,
          input$error_threshold)
      
      if (rv$data_type != "simulated")
        req(rv$fitList) else req(rv$modList)
      
      mode_compare <- "compare" %in% rv$which_meta
      mode_mean <- "mean" %in% rv$which_meta
      req(rv$n_sims - (if (mode_compare) 2 else 1) > 0)
      
      out_meta <- outList <- NULL
      
      n_tags <- if (is.null(rv$n_tags)) 0 else rv$n_tags
      m_max <- input$nsims_max
      rv$m$needs_fit <- FALSE
      req(m_max > 0)
      
      q_map <- c("Home range" = "hr", "Speed & distance" = "ctsd")
      q_targets <- unname(q_map[intersect(
        names(q_map), rv$which_question)])
      
      shinybusy::show_modal_spinner(
        spin = "fading-circle",
        color = "var(--sea)",
        text = tagList(span(
          style = "font-size: 18px;",
          span("Simulating multiple", style = "color: #797979;"),
          wrap_none(span("datasets", class = "cl-sea"),
                    span("...", style = "color: #797979;")))))
      on.exit(shinybusy::remove_modal_spinner(), add = TRUE)
      
      msg_log(
        style = "warning",
        message = paste0("Simulations ",
                         msg_warning("in progress"), "..."))
      
      # Initialize:
      
      trace <- TRUE
      start_time <- Sys.time()
      iter_step <- input$nsims_iter %||% 2
      
      error_threshold <- input$error_threshold / 100
      precision_width <- 2 * error_threshold
      
      min_reps <- 5
      m_min <- 5L
      n_pass_required <- 2
      
      toast_opts <- list(
        progressBar = FALSE,
        closeButton = TRUE,
        preventDuplicates = TRUE,
        positionClass = "toast-bottom-right")
      
      m_seq <- .get_sequence(seq_len(m_max),
                             .step = iter_step,
                             .max_m = m_max,
                             .automate_seq = TRUE,
                             grouped = rv$grouped)
      m_seq_new <- m_seq[m_seq > n_tags]
      
      if (length(m_seq_new) == 0) {
        msg_log(
          style = "error",
          message = paste0(
            "Maximum number of tags already ",
            msg_danger("reached"), ","),
          detail = paste0("Currently at ", n_tags, " tag(s). ",
                          "Increase the maximum to continue."))
        shinybusy::remove_modal_spinner()
        return(NULL)
      }
      
      m_each <- if (rv$grouped) m_seq_new / 2 else m_seq_new
      
      if (any(m_each >= m_min)) {
        m_seq_new <- m_seq_new[m_each >= m_min]
      } else {
        msg_log(
          style = "error",
          message = paste0("Every candidate below ", m_min, " tag(s)",
                           if (rv$grouped) " per group" else "", " ",
                           msg_danger("cannot be evaluated"), ","),
          detail = paste0("Increase the maximum number of tags to ",
                          "continue."))
        shinybusy::remove_modal_spinner()
        return(NULL)
      }
      
      # Convergence loop:
      
      broke <- FALSE
      replicate_rows <- list()
      history_rows <- list()
      n_pass_streak <- 0
      m_first_pass <- NA
      m_last_fail <- NA
      
      for (i in seq_along(m_seq_new)) {
        
        start_set <- Sys.time()
        m_current <- m_seq_new[[i]]
        set_label <- paste0("Set ", i, " out of ", length(m_seq_new))
        
        if (trace) {
          
          shinyFeedback::showToast(
            type = "info",
            message = paste0(set_label, "..."),
            .options = toast_opts)
          
          msg_log(
            style = "warning",
            message = paste0(set_label, " ",
                             msg_warning("in progress"), ","),
            detail = "or until outputs are stable and within threshold.")
        }
        
        for (rep in seq_len(rv$n_replicates)) {
          
          init_m <- NULL
          n_seed <- if (rv$grouped) 2 else 1
          
          if (rep == 1 && length(rv$simList) <= n_seed) {
            init_m <- m_current - length(rv$simList)
            if (rv$grouped) init_m <- init_m / 2
            if (init_m <= 0) next
          }
          
          if (trace) writeLines(paste0(
            crayon::yellow(strrep("\u2015", 6)),
            " Replicate ", crayon::yellow(rep),
            " out of ", crayon::yellow(rv$n_replicates)))
          
          seeds_before <- unlist(rv$seedList)
          
          .md_add_m(rv,
                    m = if (i == 1 && m_current %in% c(2, 3))
                      m_current else iter_step,
                    init_m = init_m,
                    has_groups = rv$grouped,
                    trace = TRUE)
          
          new_seeds <- setdiff(unlist(rv$seedList), seeds_before)
          if (length(new_seeds) > 0) {
            replicate_rows[[length(replicate_rows) + 1]] <- data.frame(
              set = m_current, rep = rep, seed = new_seeds)
          }
          
          .msg_time(start_set, "Elapsed time: ")
          
        } # end of [rep] loop
        
        # Run meta-analyses:
        
        dt_meta <- suppressWarnings(
          run_meta_resamples(rv,
                             set_target = rv$set_target,
                             subpop = rv$grouped,
                             randomize = TRUE,
                             max_draws = 30,
                             .m = m_current,
                             .only_max_m = TRUE))
        
        # Compute study design diagnostics:
        
        dt_keep <- .keep_groups(dt_meta, rv$grouped)
        
        tbl_n <- table(
          interaction(dt_keep$type, dt_keep$group, drop = TRUE))
        .n_per_target <- if (length(tbl_n) > 0) min(tbl_n) else 0L
        
        .spread <- if (.n_per_target >= 50L) "quantile" else "sd"
        
        diag <- dt_keep %>%
          dplyr::group_by(.data$type, .data$group) %>%
          dplyr::group_modify(
            ~ .md_diagnostics(
              x = .x$error,
              error_threshold = error_threshold,
              precision_width = precision_width,
              n_min = min_reps,
              spread = .spread,
              m = m_current)) %>%
          dplyr::ungroup() %>%
          dplyr::arrange(dplyr::desc(.data$type))
        
        diag$verdict <- vapply(
          seq_len(nrow(diag)),
          function(k) .md_verdict(diag[k, ]),
          character(1))
        
        diag$n_needed <- vapply(
          seq_len(nrow(diag)),
          function(k) .md_required_n(
            err_mean = diag$err_mean[k],
            err_sd = diag$err_sd[k],
            error_threshold = error_threshold,
            conf = 0.95),
          integer(1))
        
        if (any(diag$n_reps < min_reps)) {
          msg_log(
            style = "warning",
            message = paste0("Fewer than ", min_reps, " replicates: ",
                             msg_warning("spread poorly estimated"),
                             ","),
            detail = "Diagnostics are provisional at this set.")
        }
        
        dt_means <- .summarize_error(
          dt_meta, conf_level = 0.95,
          error_threshold = error_threshold) %>%
          .keep_groups(rv$grouped)
        
        out_error <- dt_means %>%
          dplyr::filter(.data$type == rv$set_target) %>%
          dplyr::slice_max(.data$m, with_ties = FALSE)
        
        error_ok <- nrow(diag) > 0 &&
          !any(diag$verdict %in% c("inaccurate", "uncovered"))
        
        if (trace) {
          
          msg_log(
            style = "warning",
            message = paste0(
              "Estimation for set no. ", i, " ",
              msg_success("completed"), "..."),
            run_time = difftime(Sys.time(), start_set, units = "secs"))
        }
        
        shinyFeedback::showToast(
          type = "success",
          message = paste0(set_label, " completed."),
          .options = toast_opts)
        
        # Break conditions:
        
        flags <- if (mode_mean || mode_compare) {
          .ci_flags(dt_means,
                    rv$set_target,
                    mode_compare, error_threshold)
        } else {
          c(lci_within = NA, uci_within = NA, overlaps_zero = NA)
        }
        
        err <- out_error$error
        history_rows[[i]] <- data.frame(
          m = m_current,
          err = if (length(err) > 0) {
            err[which.max(abs(err))]
          } else {
            NA_real_
          },
          is_accurate = error_ok,
          verdict = paste(unique(diag$verdict), collapse = ", "),
          is_stable = nrow(diag) > 0 && all(diag$is_stable),
          is_sufficient = nrow(diag) > 0 &&
            all(diag$verdict == "sufficient"),
          as.list(flags))
        
        if (mode_mean || mode_compare) {
          
          passes <- nrow(diag) > 0 &&
            all(diag$is_stable) &&
            all(diag$verdict == "sufficient")
          
          if (passes && mode_compare) {
            out_meta <- tryCatch(
              .build_meta_objects(
                rv,
                set_target = rv$set_target,
                subpop = rv$grouped,
                trace = FALSE)[["outList"]],
              error = function(e) NULL)
            passes <- .compare_passes(rv, dt_meta, out_meta)
          }
          
          if (passes) {
            n_pass_streak <- n_pass_streak + 1
            if (is.na(m_first_pass)) m_first_pass <- m_current
          } else {
            n_pass_streak <- 0
            m_first_pass <- NA_real_
            m_last_fail <- m_current
          }
          
          if (n_pass_streak >= n_pass_required) {
            writeLines(paste0(
              crayon::cyan("\u2015\u2015\u2015 Criteria met. "),
              "Stopping loop at m = ", crayon::cyan(m_current), "."))
            rv$n_tags_current <- m_first_pass
            broke <- TRUE
            break
          }
        }
      }
      
      rv$m$history <- do.call(rbind, history_rows)
      
      replicate_dt <- if (length(replicate_rows) > 0) {
        do.call(rbind, replicate_rows)
      } else {
        data.frame(set = integer(0), rep = integer(0), seed = numeric(0))
      }
      
      truth_inds <- .get_expected_values(
        rv, rv$set_target, summarized = FALSE)
      if ("hr" %in% q_targets)
        rv$truth$hr <- truth_inds[[rv$set_target]]
      if ("ctsd" %in% q_targets)
        rv$truth$ctsd <- truth_inds[[rv$set_target]]
      
      rv$dev$n <- unname(lapply(rv$simList, nrow))
      
      if (rv$set_analysis == "hr") rv$hr_completed <- TRUE
      if (rv$set_analysis == "ctsd") rv$sd_completed <- TRUE
      rv$is_analyses <- TRUE
      rv$is_report <- FALSE
      
      if (broke) m_seq <- m_seq[m_seq <= m_current]
      rv$n_tags <- max(m_seq)
      
      # Replicated meta-analyses across m:
      
      summary_dt <- lapply(m_seq, function(m) {
        reps <- lapply(seq_len(rv$n_replicates), function(x) {
          run_meta_resamples(
            rv, set_target = rv$set_target, subpop = rv$grouped, .m = m)
        })
        data.table::rbindlist(reps, fill = TRUE, idcol = "replicate")
      }) %>%
        data.table::rbindlist(fill = TRUE)
      
      rv$is_meta <- TRUE
      rv$meta_tbl_replicates <- dplyr::distinct(summary_dt)
      
      rv$meta_tbl <- run_meta_resamples(
        rv,
        set_target = rv$set_target,
        subpop = rv$grouped,
        randomize = FALSE,
        trace = FALSE,
        .max_m = max(m_seq),
        .automate_seq = TRUE,
        .seed = if (is.na(rv$seedInit)) NULL else rv$seedInit)
      
      rep_summary <- .summarize_replicates(summary_dt)
      
      rv$metaEst <- NULL
      rv$metaEst_groups <- NULL
      rv$metaErr <- dplyr::filter(rep_summary, .data$group == "All")
      rv$metaErr_groups <- if (rv$grouped) {
        dplyr::filter(rep_summary, .data$group != "All")
      } else {
        NULL
      }
      
      # Per-individual tables:
      
      seedList <- rv$seedList
      simList <- rv$simList
      simfitList <- rv$simfitList
      groups <- if (rv$grouped) rv$groups[[2]] else NULL
      
      rv$seedList_replicates <- c(rv$seedList_replicates, seedList)
      
      rv$dev$tbl <- do.call(rbind, lapply(
        seq_along(simfitList), function(i) {
          group <- .group_of(seedList[[i]], groups)
          pars <- .get_ind_pars(rv, group, seedList[[i]])
          .build_tbl(
            device = rv$device_type,
            group = if (rv$grouped) group else NA,
            data = simList[[i]],
            seed = seedList[[i]],
            obj = simfitList[[i]],
            tau_p = pars$tau_p,
            tau_v = pars$tau_v,
            sigma = pars$sigma)
        }))
      
      rv$dev$tbl <- .join_replicates(rv$dev$tbl, replicate_dt)
      rv$report_dev_yn <- TRUE
      
      rv$hr$tbl <- NULL
      rv$sd$tbl <- NULL
      rv$hrEst <- NULL
      rv$hrErr <- NULL
      
      if ("hr" %in% rv$set_target) {
        hr_out <- .hr_outputs(rv, simList, seedList, simfitList, groups)
        rv$hrEst <- hr_out$est
        rv$hrErr <- hr_out$err
        rv$hr$tbl <- .join_replicates(hr_out$tbl, replicate_dt)
        rv$hr_completed <- TRUE
      }
      
      if ("ctsd" %in% rv$set_target) {
        sd_out <- .ctsd_outputs(rv, simList, seedList, groups)
        rv$speedEst <- sd_out$speed_est
        rv$speedErr <- sd_out$speed_err
        rv$distEst <- sd_out$dist_est
        rv$distErr <- sd_out$dist_err
        rv$sd$tbl <- .join_replicates(sd_out$tbl, replicate_dt)
        rv$sd_completed <- TRUE
      }
      
      # Population-level meta-analyses:
      
      outList <- .build_meta_objects(
        rv,
        set_target = rv$set_target,
        subpop = rv$grouped,
        trace = FALSE)[["outList"]]
      
      metaList <- stats::setNames(
        lapply(q_targets, function(t) outList[["All"]][[t]]),
        q_targets)
      metaList <- Filter(Negate(is.null), metaList)
      
      if (rv$grouped) {
        for (t in q_targets) {
          rv$metaList_groups[[2]][[t]] <- outList[["groups"]][[t]]
        }
      }
      
      truth_targets <- unique(c(
        names(metaList),
        if (rv$grouped) rv$set_target))
      truths <- stats::setNames(
        lapply(truth_targets, function(t) .truth_summary(rv, t)),
        truth_targets)
      
      pop_rows <- lapply(names(metaList), function(t) {
        .meta_rows(
          metaList[[t]]$meta,
          type = metaList[[t]]$type,
          group = "All",
          truth = truths[[t]][["All"]])
      })
      rv$metaEst <- do.call(rbind, lapply(pop_rows, `[[`, "est"))
      rv$metaErr <- rbind(
        rv$metaErr,
        do.call(rbind, lapply(pop_rows, `[[`, "err")))
      
      if (rv$grouped) {
        grp_rows <- unlist(lapply(rv$set_target, function(t) {
          out <- rv$metaList_groups[[2]][[t]]
          lapply(c("A", "B"), function(g) {
            .meta_rows(
              out$meta[[g]],
              type = out$type,
              group = g,
              truth = truths[[t]][[g]])
          })
        }), recursive = FALSE)
        
        rv$metaEst_groups <- rbind(
          rv$metaEst_groups,
          do.call(rbind, lapply(grp_rows, `[[`, "est")))
        rv$metaErr_groups <- rbind(
          rv$metaErr_groups,
          do.call(rbind, lapply(grp_rows, `[[`, "err")))
        rv$metaList_groups[[3]] <- TRUE
      }
      
      rv$metaList <- metaList
      
      msg_log(
        style = "success",
        message = paste0("Simulations ", msg_success("completed"), "."),
        run_time = difftime(Sys.time(), start_time, units = "sec"))
      
      shinyFeedback::showToast(
        type = "success",
        message = "Simulations completed!",
        .options = c(toast_opts, list(
          timeOut = 3000, extendedTimeOut = 3500)))
      
      shinybusy::remove_modal_spinner()
      
      meta_tab <- shiny::tagList(
        "For a more detailed evaluation, explore the outputs",
        "in the", shiny::icon("layer-group", class = "cl-sea"),
        shiny::span("Meta-analyses", class = "cl-sea"), "tab.")
      
      max_tags <- wrap_none(
        shiny::span("maximum number of tags",
                    style = "font-weight: bold;"), ",")
      
      body <- if (broke) {
        shiny::tagList(
          shiny::p(
            "You specified a maximum of", rv$n_sims, "tags.",
            "Under the current assumptions and an accuracy threshold of",
            wrap_none(error_threshold * 100, "%,"),
            "an accurate and precise estimate of the population mean",
            "may be achieved by deploying", rv$n_tags_current, "tags."),
          if (!is.na(m_last_fail)) {
            shiny::p(
              "This was the smallest value tested that met the criteria;",
              m_last_fail, "did not. The minimum therefore lies between",
              m_last_fail + 1, "and", wrap_none(rv$n_tags_current, "."),
              "This estimate comes from one simulated population, so",
              "repeating the analysis with a different seed may give a",
              "different answer.")
          },
          shiny::p(
            "If the",
            shiny::span("recommended number of tags",
                        style = "font-weight: bold;"),
            "is close to (or equal to) the", max_tags, "consider",
            "increasing the number of tags to reduce uncertainty.",
            meta_tab))
      } else {
        shiny::p(
          "You specified a maximum of", rv$n_sims, "tags,",
          "which was not sufficient to estimate the population mean",
          "accurately and precisely within the accuracy threshold of",
          wrap_none(error_threshold * 100, "%."),
          shiny::br(),
          "If you wish to continue testing, please increase the",
          max_tags, "or change sampling parameters in the",
          fontawesome::fa("stopwatch", fill = pal$sea),
          shiny::span("Sampling design", class = "cl-sea"),
          "tab.",
          meta_tab)
      }
      
      shiny::showModal(
        shiny::modalDialog(
          title = shiny::h4(
            shiny::span("Minimum", class = "cl-sea"),
            "number of tags:"),
          shiny::fluidRow(
            style = "margin-right: 20px; margin-left: 20px;", body),
          footer = shiny::modalButton("Dismiss"),
          size = "m"))
      
    }, label = "o-m_sims_minimum_m") %>%
      bindEvent(input$mButton_repeat)
    
  }) # end of moduleServer
}

## To be copied in the UI
# mod_comp_m_ui("comp_m_1")

## To be copied in the server
# mod_comp_m_server("comp_m_1")
