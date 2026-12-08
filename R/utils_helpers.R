
#' Suppress printed outputs
#' 
#' @noRd
quiet <- function(x) {
  sink(tempfile())
  on.exit(sink())
  invisible(force(x))
}

#' Clamp values to a closed interval
#' 
#' @param num numeric vector
#' @param min,max scalar bounds of the interval
#' 
#' @noRd
.clamp <- function(num, min = 0, max = 1) {
  pmin(pmax(num, min), max)
}

#' Negate %in%
#' 
#' @noRd
`%!in%` <- Negate(`%in%`)

#' Null coalescing
#' 
#' @noRd
`%||%` <- function(a, b) if (!is.null(a)) a else b

#' Check single numeric within bounds
#' 
#' @noRd
.check_numeric <- function(x,
                           lower = -Inf,
                           upper = Inf,
                           name = deparse(substitute(x))) {
  
  if (!is.numeric(x) || length(x) != 1 ||
      x < lower || x > upper) {
    stop(sprintf("%s must be a single numeric between %s and %s",
                 name, lower, upper))
  }
}

#' Check single logical (TRUE/FALSE)
#' 
#' @noRd
.check_logical <- function(x, name = deparse(substitute(x))) {
  
  if (!is.logical(x) || length(x) != 1) {
    stop(sprintf("%s must be TRUE or FALSE", name))
  }
}

#' Check positive integer
#' 
#' @noRd
.check_integer <- function(x, name = deparse(substitute(x))) {
  
  if (!is.numeric(x) || length(x) != 1 || x < 1 || x %% 1 != 0) {
    stop(sprintf("%s must be a positive integer", name))
  }
}

# Keep rows corresponding to the requested grouping structure
#' 
#' @noRd
.keep_groups <- function(df, grouped) {
  
  keep <- if (grouped) df$group != "All" else df$group == "All"
  return(df[which(keep), , drop = FALSE])
}

# Assign an individual to group A or B
#' 
#' @noRd
.group_of <- function(id, groups) {
  
  if (is.null(groups)) return(1)
  if (as.character(id) %in% as.character(groups$A)) "A" else "B"
}

# Safely extract degrees of freedom from a model object
#' 
#' @noRd
.safe_extract_dof <- function(obj, par) {
  
  out <- tryCatch(extract_dof(obj, par), error = function(e) NULL)
  if (length(out) == 0) NULL else out[[1]]
}

# Calculate relative error of an estimate or confidence interval
#' 
#' @noRd
.rel_error <- function(ci, truth, unit = NULL) {
  
  if (!is.null(unit)) ci <- ci %#% unit
  (ci - truth) / truth
}

# Create a row containing an estimate and its confidence interval
#' 
#' @noRd
.est_row <- function(seed, ci, unit) {
  
  data.frame(seed = seed,
             lci = ci[[1]],
             est = ci[[2]],
             uci = ci[[3]],
             unit = unit)
}

# Create a row containing relative error and its confidence interval
#' 
#' @noRd
.err_row <- function(seed, err) {
  
  data.frame(seed = seed,
             lci = err[[1]],
             est = err[[2]],
             uci = err[[3]])
}

# Create an estimate row containing missing values
#' 
#' @noRd
.na_est_row <- function(seed) .est_row(seed, rep(NA, 3), NA)

# Create an error row containing missing values
#' 
#' @noRd
.na_err_row <- function(seed) .err_row(seed, rep(NA, 3))

# Combine corresponding components across a list of result objects
#' 
#' @noRd
.bind_parts <- function(rows) {
  
  if (length(rows) == 0) return(list())
  parts <- names(rows[[1]])
  stats::setNames(
    lapply(parts, function(p) 
      do.call(rbind, lapply(rows, `[[`, p))), parts)
}

#' Join replicate identifiers and metadata to a result table
#' 
#' @noRd
.join_replicates <- function(tbl, replicate_dt) {
  
  if (is.null(tbl)) return(NULL)
  key <- dplyr::distinct(
    replicate_dt, .data$seed, .keep_all = TRUE)
  
  tmpl <- tbl$seed
  key$seed <- if (is.factor(tmpl)) {
    factor(as.character(key$seed), levels = levels(tmpl))
  } else if (is.character(tmpl)) {
    as.character(key$seed)
  } else if (is.integer(tmpl)) {
    as.integer(key$seed)
  } else if (is.numeric(tmpl)) {
    as.numeric(key$seed)
  } else {
    key$seed
  }
  
  tbl <- dplyr::left_join(tbl, key, by = "seed")
  tbl <- dplyr::rename(tbl, replicate = "rep")
  
  return(dplyr::distinct(tbl))
}

#' Check if a fitted model has a velocity process
#' 
#' @param fit a fitted `ctmm` object
#' 
#' @noRd
.has_velocity <- function(fit) {
  
  if (isTRUE(fit$omega > 0)) return(TRUE)
  
  tau <- fit$tau
  tv <- if ("velocity" %in% names(tau)) {
    tau[["velocity"]]
  } else if (length(tau) >= 2L) {
    tau[[2]]
  } else NULL
  
  return(!is.null(tv) && is.finite(tv) && tv > 0)
}

#' Assign color based on flag
#' 
#' @noRd
.color <- function(x, ok) {
  if (ok) crayon::cyan(x) else crayon::red(x)
}

#' Assign color based on error threshold
#' 
#' @noRd
.color_error <- function(x, error_threshold) {
  
  val <- abs(x)
  label <- paste0(round(x * 100, 1), "%")
  
  if (val < error_threshold) {
    crayon::cyan(label)
    # } else if (val < (error_threshold + 0.05)) {
    #  crayon::yellow(label)
  } else {
    crayon::red(label)
  }
}

#' Minimum effective sample size
#' 
#' @noRd
.min_N <- 5

#' Unicode names
#' 
#' @noRd
txt_taup <- "\u03C4\u209A"
txt_tauv <- "\u03C4\u1D65"
txt_sigp <- "\u03C3\u209A"
txt_sigv <- "\u03C3\u1D65"

#' Get confidence interval (uci)
#' 
#' @noRd
CI.upper <- Vectorize(function(k, level) {
  stats::qchisq((1 - level)/2, k, lower.tail = FALSE) / k} )

#' Get confidence interval (lci)
#' 
#' @noRd
CI.lower <- Vectorize(function(k, level) {
  stats::qchisq((1 - level)/2, k, lower.tail = TRUE) / k} )

#' Message types
#' 
#' @noRd
msg_main <- crayon::make_style("dimgray")
msg_success <- crayon::make_style("#009da0")
msg_danger <- crayon::make_style("#dd4b39")
msg_warning <- crayon::make_style("#ffbf00")

#' Banner for low effective sample sizes
#' 
#' @noRd
low_N_banner <- function(rv, target = c("area", "speed")) {
  
  target <- match.arg(target)
  N <- rv$low_N[[target]]
  if (is.null(N) || !is.finite(N) || N >= .min_N) return(NULL)
  
  pal <- load_pal()
  nm <- if (target == "area") "N[area]" else "N[speed]"
  
  span(
    class = "notes-block",
    fontawesome::fa("triangle-exclamation", fill = pal$dgr),
    span("Warning:", class = "cl-dgr"),
    "The mean", span(nm, class = "cl-dgr"),
    "from the", rv$data_type, "dataset is",
    wrap_none(span(round(N, 1), class = "cl-dgr"), "."),
    "Movement parameters estimated at these effective sample",
    "sizes may be unreliable, and every error estimate shown",
    "in the preceding or following tabs are conditional",
    "on them being correct. Treat these outputs with",
    wrap_none(span("caution", class = "cl-dgr"), "."))
}

#' Parameter blocks
#' 
#' @noRd
parBlock <- function(icon = NULL,
                     header = NULL,
                     value = NULL,
                     subtitle = NULL) {
  
  cl <- "parblock"
  
  shiny::tags$div(
    class = cl,
    
    if (!is.null(icon)) {
      shiny::tags$span(
        class = paste0(cl, "-icon"), icon(icon), br()) },
    shiny::tags$span(class = paste0(cl, "-text"), header, br()),
    shiny::tags$span(class = paste0(cl, "-value"), value),
    if (is.null(subtitle)) { NULL } else {
      shiny::tags$span(class = paste0(cl, "-subtitle"),
                       br(), subtitle) }
  )
}

#' Sample size blocks
#' 
#' @noRd
sizeBlock <- function(type = c("n", "N_area", "N_speed"),
                      percentage = NULL,
                      icon = FALSE,
                      value = NULL,
                      intervals = NULL,
                      rightBorder = TRUE,
                      marginBottom = FALSE) {
  
  type <- match.arg(type)
  
  if (is.null(intervals)) {
    line1 <- dplyr::case_when(
      type == "n" ~ "Absolute sample size",
      TRUE ~ "Effective sample size")
    line2 <- dplyr::case_when(
      type == "n" ~ "n",
      type == "N_area" ~ "area",
      type == "N_speed" ~ "speed")
    if (startsWith(type, "N"))
      line2 <- HTML(paste0("(N", tags$sub(line2), ")"))
  } else {
    line1 <- intervals
    line2 <- dplyr::case_when(
      type == "n" ~ "Absolute sample size (n)",
      type == "N_area" ~ "area",
      type == "N_speed" ~ "speed")
    if (startsWith(type, "N"))
      line2 <- HTML(paste0("Effective sample size (N", 
                           tags$sub(line2), ")"))
  }
  
  cl <- "sizeblock"
  if (isTRUE(rightBorder))
    cl <- paste0(cl, " border-right")
  if (isTRUE(marginBottom))
    cl <- paste0(cl, " margin-bottom")
  
  percentageColor <- "color: var(--gold) !important;"
  
  if (!is.null(value)) {
    
    if (as.numeric(value) <= 5) {
      percentageColor <- "color: var(--danger) !important;"
      if (icon) { icon <- icon("angles-down")
      } else { icon <- HTML("&nbsp;") }
    } else { if (as.numeric(value) >= 30) {
      percentageColor <- "color: var(--sea) !important;"
      value <- scales::label_comma(accuracy = 1)(value)
      if (icon) { icon <- icon("angle-down")
      } else { icon <- HTML("&nbsp;") }
    } else {
      percentageColor <- "color: var(--gold) !important;"
      if (icon) { icon <- icon("angle-down")
      } else { icon <- HTML("&nbsp;") }
    }}
  }
  
  if (is.null(intervals)) {
    shiny::tags$div(
      class = cl,
      
      shiny::tags$span(
        class = "sizeblock-percentage", percentage,
        if (!is.null(icon)) icon, br(), style = percentageColor),
      shiny::tags$span(class = "sizeblock-header", value,
                       style = percentageColor),
      shiny::tags$span(class = "sizeblock-text", br(), line1),
      shiny::tags$span(class = "sizeblock-text", br(), line2))
  } else {
    shiny::tags$div(
      class = cl,
      
      shiny::tags$span(class = "sizeblock-text", br(), line2),
      br(),
      shiny::tags$span(
        class = "sizeblock-percentage", percentage,
        if (!is.null(icon)) icon, br(), style = percentageColor),
      shiny::tags$span(class = "sizeblock-header", value,
                       style = percentageColor),
      shiny::tags$span(class = "sizeblock-text", br(), line1))
  }
}

#' Relative error blocks
#' 
#' @noRd
errorBlock <- function(icon = NULL,
                       text = NULL,
                       value = NULL,
                       min = NULL,
                       max = NULL,
                       nsims = NULL,
                       rightBorder = FALSE) {
  
  cl <- "errorblock"
  if (isTRUE(rightBorder)) cl <- paste0(cl, " border-right")
  
  if (length(value) != 1L || !is.finite(value)) {
    return(shiny::tags$div(
      class = cl,
      if (!is.null(icon)) { shiny::tags$span(
        class = "errorblock-icon", icon(icon), br()) },
      shiny::tags$span(class = "errorblock-text", text, br()),
      shiny::tags$span(class = "errorblock-header",
                       span("Not estimable"), br(),
                       style = "color: #808080 !important;")))
  }
  
  if (value > 0) {
    tmptext <- span("Overestimation", icon("angle-up"))
  } else {
    tmptext <- span("Underestimation", icon("angle-down"))
  }
  
  getColor <- function(v) {
    
    if (is.na(v)) return( "#808080" )
    if (abs(v) >= 0.8) {
      "#dd4b39"
    } else if (abs(v) > 0.1 && abs(v) < 0.8) {
      "#ffa700"
    } else if (abs(v) <= 0.1) {
      "#009da0"
    }
  }
  
  color_err <- paste("color:", getColor(value), "!important;")
  color_err_min <- getColor(min)
  color_err_max <- getColor(max)
  
  value <- sigdigits(value * 100, 2)
  
  .fmt_bound <- function(b) {
    if (length(b) != 1L || !is.finite(b)) return("NA")
    ifelse((b * 100) %% 1 == 0,
           scales::label_comma(accuracy = 1)(b * 100),
           scales::label_comma(accuracy = .1)(b * 100))
  }
  
  min <- .fmt_bound(min)
  max <- .fmt_bound(max)
  
  range <- wrap_none(
    "[", wrap_none(min, color = color_err_min),
    ", ", wrap_none(max, "%", color = color_err_max), "]")
  
  if (abs(value) < .01) value <- paste0("< 0.01")
  else if (abs(value) < .1) value <- round(value, 2)
  
  out_nsims <- NULL
  if (!is.null(nsims)) {
    out_nsims <- tagList(
      p(),
      shiny::tags$span(class = "errorblock-text", "Based on:", br()),
      shiny::tags$span(class = "errorblock-header",
                       nsims, ifelse(nsims == 1,
                                     "simulation", "simulations")))
  }
  
  shiny::tags$div(
    class = "errorblock",
    
    if (!is.null(icon)) { shiny::tags$span(
      class = "errorblock-icon", icon(icon), br()) },
    shiny::tags$span(class = "errorblock-text", text, br()),
    shiny::tags$span(class = "errorblock-header",
                     tmptext, br(), style = color_err),
    shiny::tags$span(class = "errorblock-value",
                     span(HTML(paste0(value, "%")), 
                          style = color_err)),
    shiny::tags$span(class = "errorblock-header", br(),
                     range), out_nsims
  ) # end of div
  
}

#' Parameter blocks
#' 
#' @noRd
staticBlock <- function(text,
                        type = "logical",
                        active = FALSE) {
  
  if (type == "logical") {
    icon_T <- "square-check"
    icon_F <- "circle-xmark"
  }
  
  if (type == "maximum" | type == "max") {
    icon_T <- "less-than-equal"
    icon_F <- "circle-xmark"
  }
  
  if (type == "none") {
    icon_T <- "square-check"
    icon_F <- "square-check"
  }
  
  if (active) {
    cl <- "staticblock_active"
    icon <- icon(name = icon_T)
  } else {
    cl <- "staticblock"
    icon <- icon(name = icon_F)
  }
  
  shiny::tags$div(
    class = cl,
    
    tagList(
      shiny::tags$span(class = "staticblock-icon",
                       shiny::HTML("&nbsp;"), icon),
      shiny::tags$span(class = "staticblock-text",
                       text)
    )
  )
  
}

#' Extract units
#' 
#' @description Extracting units from ctmm summaries
#' 
#' @noRd
extract_units <- function(input, name = NULL) {
  
  if (length(input) == 0) return(NULL)
  
  tryCatch(
    expr = {
      string <- gsub(
        "\\(([^()]+)\\)", "\\1",
        stringr::str_extract_all(input,
                                 "\\(([^()]+)\\)")[[1]])
      return(string)
      
    }, error = function(e) return(NULL))
}

#' Add helper text
#' 
#' @noRd
help_text <- function(title, subtitle, content) {
  
  shiny::fluidRow(
    title,
    bsplus::bs_embed_popover(
      bsplus::shiny_iconlink(
        name = "circle-info",
        class = "icon_help"),
      title = subtitle,
      content = content,
      placement = "bottom"),
    style = "margin-bottom: -14px;")
}

#' Add helper tip
#' 
#' @importFrom dplyr %>%
#' 
#' @noRd
help_tip <- function(input, text, placement = "bottom") {
  
  bsplus::shinyInput_label_embed(
    input,
    bsplus::shiny_iconlink(
      name = "circle-info",
      class = "icon_help") %>%
      bsplus::bs_embed_tooltip(
        title = text, placement = placement))
}

#' Message formatting
#' 
#' @description Formats a message string according to the message type
#' 
#' @noRd
.msg <- function(txt, type = "main") {
  
  switch(type,
         main = msg_main(txt),
         success = msg_success(txt),
         danger = msg_danger(txt),
         warning = msg_warning(txt),
         txt)
}

#' Create message logs
#' 
#' @description Create message logs to show throughout app run
#' 
#' @importFrom crayon make_style
#' @importFrom ctmm %#%
#' 
#' @noRd
msg_log <- function(..., detail, 
                    exp_time = NULL,
                    run_time = NULL,
                    style = NULL) {
  
  if (!is.null(run_time)) {
    total_time <- fix_unit(run_time[[1]], "seconds", convert = TRUE)
    
    if (round(run_time, 0) <= 1 %#% "minute") {
      detail <- "This step took less than one minute."
    } else {
      detail <- paste0("This step took approximately ",
                       round(total_time$value, 1), " ",
                       total_time$unit, ".")
    }
  }
  
  if (is.null(style)) {
    out <- cat(' ', HTML(...), "\n")
  } else {
    
    time_stamp <- stringr::str_c(
      "[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "]")
    
    switch(
      style,
      "success" = { 
        line1 <- msg_success("\u2713")
        line2 <- crayon::bold(msg_success("Success:")) },
      "warning" = { 
        line1 <- msg_warning("!")
        line2 <- NULL },
      "danger" = { 
        line1 <- msg_danger("!")
        line2 <- crayon::bold(msg_danger("Warning:")) },
      "error" = { 
        line1 <- crayon::bold(msg_danger("\u2716"))
        line2 <- crayon::bold(msg_danger("Error:")) }
    )
    
    if (missing(detail)) {
      out <- cat(msg_main(time_stamp), "\n",
                 ' ', line1,
                 line2, ..., "\n")
    } else {
      out <- cat(msg_main(time_stamp), "\n",
                 ' ', line1,
                 line2, ..., "\n",
                 ' ', msg_main(detail), "\n")  }
  }
  
  return(invisible(out))
}


#' Create message steps
#' 
#' @description Create message logs
#' 
#' @noRd
msg_step <- function(current, total, style) {
  
  if (style == "success") 
    txt <- msg_success(current)
  if (style == "warning") 
    txt <- msg_warning(current)
  if (style == "danger") 
    txt <- msg_danger(current)
  if (style == "error") 
    txt <- crayon::bold(msg_danger(current))
  
  return(paste0(" (step ", txt, " out of ", total, ")."))
}

#' Reset reactive values
#' 
#' @noRd
reset_reactiveValues <- function(rv) {
  
  rv$is_valid <- FALSE
  rv$is_analyses <- FALSE
  
  if (!is.null(isolate(rv$species))) rv$species <- NULL
  if (!is.null(isolate(rv$id))) rv$id <- NULL
  
  if (!is.null(isolate(rv$sigma))) rv$sigma <- NULL
  if (!is.null(isolate(rv$tau_p))) rv$tau_p <- NULL
  if (!is.null(isolate(rv$tau_v))) rv$tau_v <- NULL
  if (!is.null(isolate(rv$speed))) rv$speed <- NULL
  if (!is.null(isolate(rv$mu))) rv$mu <- NULL
  
  if (!is.null(isolate(rv$tmp$id))) rv$tmp$id <- NULL
  if (!is.null(isolate(rv$tmp$sp))) rv$tmp$sp <- NULL
  if (!is.null(isolate(rv$tmp$sp_common))) rv$tmp$sp_common <- NULL
  
  if (!is.null(isolate(rv$data_type))) rv$data_type <- NULL
  if (!is.null(isolate(rv$datList))) rv$datList <- NULL
  if (!is.null(isolate(rv$fitList))) rv$fitList <- NULL
  if (!is.null(isolate(rv$simdatList))) rv$simdatList <- NULL
  if (!is.null(isolate(rv$simfitList))) rv$simfitList <- NULL
  
  if (!is.null(isolate(rv$hr$datList))) rv$hr$datList <- NULL
  if (!is.null(isolate(rv$hr$fitList))) rv$hr$fitList <- NULL
  if (!is.null(isolate(rv$sd$datList))) rv$sd$datList <- NULL
  if (!is.null(isolate(rv$sd$fitList))) rv$sd$fitList <- NULL
  
  if (!is.null(isolate(rv$hr))) rv$hr <- NULL
  if (!is.null(isolate(rv$sd))) rv$sd <- NULL
  if (!is.null(isolate(rv$n_sims))) rv$n_sims <- NULL
  
  rv$low_N <- list(area = NA, speed = NA)
  rv$low_N_ack <- NULL
}

#' Reset analyses outputs
#' 
#' @noRd
reset_outputs <- function(rv, which = c("hr", "ctsd")) {
  
  which <- match.arg(which, several.ok = TRUE)
  
  if ("hr" %in% which) {
    rv$hr_completed <- FALSE
    rv$hrEst <- rv$hrErr <- NULL
    rv$hrEst_new <- rv$hrErr_new <- NULL
    rv$hr_cri <- rv$hr_cri_new <- NULL
    rv$hr_coi <- rv$hr_coi_new <- NULL
    rv$akdeList <- NULL
    rv$hr <- NULL
    rv$hr_nsim <- 1
    if (!is.null(rv$truth)) rv$truth[["hr"]] <- NULL
  }
  
  if ("ctsd" %in% which) {
    rv$sd_completed <- FALSE
    rv$speedEst <- rv$speedErr <- NULL
    rv$speedEst_new <- rv$speedErr_new <- NULL
    rv$distEst <- rv$distErr <- NULL
    rv$distEst_new <- rv$distErr_new <- NULL
    rv$sd_cri <- rv$sd_cri_new <- NULL
    rv$sd_coi <- rv$sd_coi_new <- NULL
    rv$ctsdList <- NULL
    rv$sd <- NULL
    rv$sd_nsim <- 1
    if (!is.null(rv$truth)) rv$truth[["ctsd"]] <- NULL
  }
  
  return(invisible(rv))
}

#' Add help modal
#' 
#' @importFrom dplyr %>%
#' 
#' @noRd
help_modal <- function(input, file) {
  
  bsplus::shinyInput_label_embed(
    input, bsplus::shiny_iconlink(
      name = "circle-question", class = "icon_help") %>%
      bsplus::bs_attach_modal(id_modal = file))
}

#' @title movedesign ggplot2 custom theme
#' @encoding UTF-8
#' 
#' @description Custom ggplot2 theme for movedesign plot outputs
#' @author Inu00EAs Silva \email{i.simoes-silva@@hzdr.de}
#' @keywords internal
#' 
#' @importFrom ggplot2 %+replace%
#' @importFrom dplyr %>%
#' 
#' @param ft_size base font size
#' 
#' @noRd
theme_movedesign <- function(ft_size = 13,
                             font = "Roboto Condensed",
                             font_available = TRUE,
                             title_y = TRUE) {
  
  if (!font_available) {
    
    ggplot2::theme_minimal() %+replace%
      ggplot2::theme(
        
        text = ggplot2::element_text(size = ft_size),
        
        plot.title = ggtext::element_markdown(
          size = ft_size + 3, vjust = 1.2, hjust = .5),
        plot.subtitle = ggtext::element_markdown(
          color = "#666666", hjust = .5),
        plot.margin = ggplot2::unit(c(0.2, 0.2, 0.3, 0.2), "cm"),
        
        panel.grid.minor = ggplot2::element_line(color = "#f7f7f7"),
        panel.grid.major = ggplot2::element_line(color = "#f7f7f7"),
        
        axis.text.x = ggplot2::element_text(color = "#878787"),
        axis.text.y = ggplot2::element_text(color = "#878787"),
        axis.title.x = ggtext::element_markdown(
          hjust = 1, margin = ggplot2::margin(t = 2.5)),
        axis.title.y = ggtext::element_markdown(
          angle = 90, margin = ggplot2::margin(r = 2.5))) %>% 
      suppressWarnings()
    
  } else {
    
    ggplot2::theme_minimal() %+replace%
      ggplot2::theme(
        
        text = ggplot2::element_text(family = font, size = ft_size),
        
        plot.title = ggtext::element_markdown(
          size = ft_size + 3, vjust = 1.2, hjust = .5),
        
        plot.subtitle = ggtext::element_markdown(
          color = "#666666", hjust = .5),
        plot.margin = ggplot2::unit(c(0.2, 0.2, 0.3, 0.2), "cm"),
        
        panel.grid.minor = ggplot2::element_line(color = "#f7f7f7"),
        panel.grid.major = ggplot2::element_line(color = "#f7f7f7"),
        
        axis.text.x = ggplot2::element_text(color = "#878787"),
        axis.text.y = ggplot2::element_text(color = "#878787"),
        axis.title.x = ggtext::element_markdown(
          hjust = 1, margin = ggplot2::margin(t = 2.5)),
        
        axis.title.y = if (title_y) {
          ggtext::element_markdown(
            angle = 90, margin = ggplot2::margin(r = 2.5))
        } else {
          ggplot2::element_blank()
        }
        
      ) %>%
      suppressWarnings()
  }
}

#' @title movedesign ggplot2 report custom theme
#' @encoding UTF-8
#' 
#' @description Custom ggplot2 theme for movedesign reports
#' @author Inu00EAs Silva \email{i.simoes-silva@@hzdr.de}
#' @keywords internal
#' 
#' @importFrom ggplot2 %+replace%
#' @importFrom dplyr %>%
#' 
#' @param ft_size base font size
#' 
#' @noRd
.theme_movedesign_report <- function(base_size = 13,
                                     font = NULL) {
  
  ggplot2::theme_classic(base_size = base_size) +
    ggplot2::theme(
      
      # Canvas
      # plot.background = ggplot2::element_rect(
      #   fill = "grey98", color = NA),
      # panel.background = ggplot2::element_rect(
      #   fill = "white", color = NA),
      panel.grid.major = ggplot2::element_line(
        color = "grey92", linewidth = 0.4),
      panel.grid.minor = ggplot2::element_blank(),
      
      # Axes
      axis.title = ggplot2::element_text(size = base_size - 2),
      axis.title.x = ggplot2::element_text(face = "bold", hjust = 1),
      axis.title.y = ggplot2::element_text(face = "bold", hjust = 1),
      axis.text = ggplot2::element_text(
        color = "grey40", size = 9),
      axis.ticks = ggplot2::element_line(
        color = "grey80", linewidth = 0.3),
      
      # Facet strips
      strip.text = ggplot2::element_text(
        face = "bold",
        color = "grey20", size = base_size,
        margin = ggplot2::margin(b = 6)),
      strip.background.x = ggplot2::element_rect(
        color = NA, fill = NA),
      strip.background.y = ggplot2::element_rect(
        color = NA, fill = NA),
      
      # Titles and captions
      plot.caption = ggplot2::element_text(
        color = "grey60", size = base_size - 4,
        hjust = 0.5, margin = ggplot2::margin(t = 8)),
      plot.subtitle = ggplot2::element_text(
        color = "grey45", size = base_size - 3,
        margin = ggplot2::margin(b = 10)),
      plot.title = ggplot2::element_text(
        face = "bold",
        size = base_size + 2,
        margin = ggplot2::margin(b = 4)),
      
      # Legend
      legend.title = ggplot2::element_text(
        face = "bold",
        color = "grey25", size = base_size - 2),
      legend.text = ggplot2::element_text(
        color = "grey35", size = base_size - 3),
      legend.key.size = ggplot2::unit(0.9, "lines"),
      legend.margin = ggplot2::margin(t = 6),
      legend.box.spacing = ggplot2::unit(0.2, "cm"),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "horizontal",
      
      plot.margin = ggplot2::unit(
        c(0.5, 0.5, 0.5, 0.5), "cm"))
}


#' @title movedesign ggplot2 density custom theme
#' @encoding UTF-8
#' 
#' @description Custom ggplot2 theme for movedesign density plots.
#' @author Inu00EAs Silva \email{i.simoes-silva@@hzdr.de}
#' @keywords internal
#' 
#' @importFrom ggplot2 %+replace%
#' @importFrom dplyr %>%
#' 
#' @param ft_size base font size
#' 
#' @noRd
.theme_movedesign_density <- function() {
  
  ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      
      # Canvas
      panel.background = ggplot2::element_rect(
        fill = "#F7F7F5", color = NA),
      panel.grid.major.x = ggplot2::element_line(
        color = "grey92", linewidth = 0.4),
      panel.grid.minor.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor.y = ggplot2::element_blank(),
      panel.spacing = ggplot2::unit(0.8, "cm"),
      
      # Axes
      axis.text.x = ggplot2::element_text(
        color = "grey30", size = 9,
        margin = ggplot2::margin(t = 5)),
      axis.title.x = ggplot2::element_text(
        face = "bold", margin = ggplot2::margin(t = 10)),
      
      axis.text.y = ggplot2::element_blank(),
      axis.title.y = ggplot2::element_blank(),
      
      axis.line.x = ggplot2::element_line(linewidth = 0.5),
      
      axis.ticks.x = ggplot2::element_line(
        color = "#C8CDD8", linewidth = 0.4),
      axis.ticks.y = ggplot2::element_blank(),
      
      axis.ticks.length = ggplot2::unit(4, "pt"),
      
      # Facet strips
      strip.text = ggplot2::element_text(
        color = "grey20", size = 13, face = "bold",
        margin = ggplot2::margin(b = 6)),
      strip.background.x = ggplot2::element_rect(
        color = NA, fill = NA),
      strip.background.y = ggplot2::element_rect(
        color = NA, fill = NA),
      strip.clip = "off",
      
      # Titles and captions
      plot.title = ggplot2::element_text(
        face = "bold", size = 15,
        margin = ggplot2::margin(b = 4)),
      plot.subtitle = ggplot2::element_text(
        color = "grey45", size = 10,
        margin = ggplot2::margin(b = 10)),
      plot.caption = ggplot2::element_text(
        color = "grey60", size = 9, hjust = 0.5,
        margin = ggplot2::margin(t = 8)),
      
      plot.margin = ggplot2::unit(
        c(0.5, 0.5, 0.5, 0.5), "cm"))
}

#' Plot home range
#' 
#' @description Plotting home range output from ctmm
#' 
#' @noRd
plotting_hr <- function(input1,
                        input2 = NULL,
                        show_both = FALSE,
                        truth = NULL,
                        show_truth = FALSE,
                        show_locations,
                        contours,
                        color,
                        extent,
                        font_available = TRUE) {
  
  if (!is.list(input1)) stop("Input is not a list.")
  data <- data1 <- input1[["data"]]
  to_plot <- "initial"
  
  if (!is.null(input2)) {
    if (!is.list(input2)) stop("Input is not a list.")
    data <- input2[["data"]]
    to_plot <- "modified"
  }
  
  if (to_plot == "initial") {
    ud <- input1[["ud"]]
    if (!inherits(input1[["ud"]], "UD"))
      stop("'ud' element is not UD class.")
    pal <- c("#007d80", "#00484a")
  } else if (to_plot == "modified") {
    ud <- input2[["ud"]]
    if (!inherits(input2[["ud"]], "UD"))
      stop("'ud' element is not UD class.")
    pal <- c("#dd4b39", "#cc1b34")
  }
  
  show_col <- ifelse(show_both, "#00484a", "white")
  show_alpha <- ifelse(show_both, 0.3, 0)
  
  has_truth <- !is.null(truth) &&
    is.data.frame(truth) &&
    nrow(truth) > 0 &&
    all(c("x", "y") %in% names(truth)) &&
    any(is.finite(truth$x) & is.finite(truth$y))
  
  if (has_truth) {
    truth <- truth[is.finite(truth$x) & is.finite(truth$y), ]
    if (!("id" %in% names(truth))) truth$id <- 1L
    
    truth <- do.call(rbind, lapply(
      split(truth, truth$id), function(z) {
        rbind(z, z[1, , drop = FALSE])
      }))
    
  } else {
    show_truth <- FALSE
  }
  
  x_rng <- range(c(extent[, "x"], data$x), na.rm = TRUE)
  y_rng <- range(c(extent[, "y"], data$y), na.rm = TRUE)
  
  if (has_truth) {
    x_rng <- range(c(x_rng, truth$x), na.rm = TRUE)
    y_rng <- range(c(y_rng, truth$y), na.rm = TRUE)
  }
  
  extent[, "x"] <- x_rng + diff(x_rng) * c(-.01, .01)
  extent[, "y"] <- y_rng + diff(y_rng) * c(-.01, .01)
  
  ud <- ctmm::as.sf(ud, level = .95, level.UD = .95)
  
  if ("uci" %in% contours) {
    p1 <- ggplot2::geom_sf(
      data = ud[3, ],
      fill = color, color = color,
      linetype = "dotted", alpha = .2)
  }
  
  p2 <- ggplot2::geom_sf(
    data = ud[2, ],
    fill = pal[1], color = NA, alpha = .1)
  if ("est" %in% contours) {
    p2 <- ggplot2::geom_sf(
      data = ud[2, ],
      fill = pal[1], color = color, alpha = .1)
  }
  
  if ("lci" %in% contours) {
    p3 <- ggplot2::geom_sf(
      data = ud[1, ],
      fill = color, color = pal[2],
      linetype = "dotted", alpha = .2)
  }
  
  p <- ggplot2::ggplot() +
    
    { if (show_truth)
      ggplot2::geom_polygon(
        data = truth,
        mapping = ggplot2::aes(x = .data$x,
                               y = .data$y,
                               group = .data$id),
        fill = "#353c42", color = NA,
        linewidth = 0.3, alpha = .2)
    } +
    
    { if (show_locations)
      ggplot2::geom_path(
        data = data,
        mapping = ggplot2::aes(x = .data$x, y = .data$y),
        color = pal[2], linewidth = 0.4, alpha = .4)
    } +
    { if (show_locations)
      ggplot2::geom_point(
        data = if (nrow(data) > 5000)
          data[seq(1, nrow(data), length.out = 5000), ] else data,
        mapping = ggplot2::aes(x = .data$x, y = .data$y),
        color = pal[2], size = 1, alpha = .3)
    } +
    
    { if ("uci" %in% contours) p1 } +
    p2 +
    { if ("lci" %in% contours) p3 } +
    
    { if (show_both && !is.null(input2))
      ggplot2::geom_point(
        data = data1,
        mapping = ggplot2::aes(x = .data$x, y = .data$y),
        color = show_col, alpha = show_alpha,
        size = 1)
    } +
    
    ggplot2::scale_x_continuous(labels = scales::comma) +
    ggplot2::scale_y_continuous(labels = scales::comma) +
    ggplot2::coord_sf(xlim = extent[, "x"],
                      ylim = extent[, "y"],
                      expand = FALSE) +
    
    ggplot2::labs(x = "X coordinate", y = "Y coordinate") +
    theme_movedesign(font_available = font_available) +
    ggplot2::theme(legend.position = "none")
  
  return(p)
}

#' Plot variogram
#' 
#' @description Plot variogram from ctmm
#' 
#' @noRd
plotting_svf <- function(data, fill,
                         fraction = .5,
                         add_fit = FALSE,
                         x_unit = "days",
                         y_unit = "km^2",
                         font_available = TRUE) {
  out <- list()
  if (class(data[[1]])[1] != "list") data <- list(data)
  m <- length(data)
  
  if (y_unit == "km^2") y_lab <- 
    expression("Semi-variance"~"("*km^{"2"}*")")
  if (y_unit == "m^2") y_lab <- 
    expression("Semi-variance"~"("*m^{"2"}*")")
  if (y_unit == "hectares") y_lab <- "Semi-variance (ha)"
  
  data[sapply(data, is.null)] <- NULL
  
  out <- lapply(seq_along(data), function(x) {
    if (is.null(data[[x]]$fit)) {
      svf <- dplyr::slice_min(data[[x]]$data,
                              .data$lag, prop = fraction)
      add_fit <- FALSE
    } else {
      fit <- dplyr::slice_min(data[[x]]$fit,
                              .data$lag, prop = fraction)
      svf <- data[[x]]$data[data[[x]]$data$lag <= max(fit$lag), ]
    }
    
    ft_size <- ifelse(m == 1, 13, ifelse(m >= 10, 6, 11))
    
    p <- ggplot2::ggplot() +
      ggplot2::geom_ribbon(
        data = svf,
        mapping = ggplot2::aes(x = .data$lag,
                               ymin = .data$svf_lower,
                               ymax = .data$svf_upper),
        fill = "grey50",
        alpha = 0.25) +
      ggplot2::geom_ribbon(
        data = svf,
        mapping = ggplot2::aes(x = .data$lag,
                               ymin = .data$svf_low50,
                               ymax = .data$svf_upp50),
        fill = "grey40",
        alpha = 0.25) +
      ggplot2::geom_line(
        data = svf,
        mapping = ggplot2::aes(x = .data$lag,
                               y = .data$svf),
        linewidth = 0.5) +
      
      { if (add_fit) 
        ggplot2::geom_line(
          data = fit,
          mapping = ggplot2::aes(x = .data$lag,
                                 y = .data$svf),
          color = fill[[x]], linetype = "dashed") 
      } +
      
      { if (add_fit) 
        ggplot2::geom_ribbon(
          data = fit, 
          mapping = ggplot2::aes(x = .data$lag,
                                 ymin = .data$svf_lower,
                                 ymax = .data$svf_upper),
          fill = fill[[x]], alpha = 0.2)
      } +
      
      ggplot2::labs(
        title = names(data)[[x]],
        x = "Time lag (in days)",
        y = y_lab) +
      theme_movedesign(font_available = font_available,
                       ft_size = ft_size)
    
    return(p)
    
  })
  
  return(out)
  
}

#' Plot outliers
#' 
#' @description Plot outliers from ctmm
#' 
#' @noRd
plotting_outliers <- function(data,
                              font_available = TRUE) {
  
  m <- length(data)
  
  out_data <- tryCatch(
    suppressMessages(ctmm::outlie(data, plot = FALSE)),
    error = function(e) {
      message("Error in ctmm::outlie: ", e$message)
      return(NULL)
    }
  )
  
  out_plot <- lapply(seq_along(data), function(x) {
    
    ind <- data[[x]]
    UERE <- ctmm::uere(ind)
    
    if ("VAR.xy" %!in% names(ind)) {
      ctmm::uere(ind) <- UERE
    }
    
    error <- UERE$UERE[, "horizontal"]
    names(error) <- rownames(UERE$UERE)
    error <- ctmm::ctmm(error = error, axes = c("x", "y"))
    error <- get.error(ind, error, calibrate = TRUE)
    
    DT <- diff(data[[x]]$t)
    time.res <- time_res(DT)
    ZERO <- DT == 0
    if (any(ZERO)) {
      DT[ZERO] <- time.res[2]
    }
    
    Vs <- assign_speeds(data[[x]],
                        UERE = error, 
                        DT = DT, axes = c("x", "y"))
    
    v <- Vs$v.t
    VAR.v <- Vs$VAR.t
    mu <- ctmm::median(data[[x]])
    d <- get.telemetry(data[[x]], axes = c("x", "y"))
    mu <- get.telemetry(mu, axes = c("x", "y"))
    mu <- c(mu)
    d <- t(d) - mu
    if (length(dim(error)) == 3) {
      d <- t(d)
    } else {
      d <- colSums(d^2)
      d <- sqrt(d)
    }
    D <- distanceMLE(d, error, return.VAR = TRUE)
    d <- D[, 1]
    
    lwd <- Vs$v.dt
    lwd <- if (diff(range(lwd))) { lwd/max(lwd) } else { 0 }
    col <- grDevices::rgb(0, 0, lwd, lwd)
    lwd <- 2 * lwd
    n <- length(data$t)
    
    by <- D[, 1]
    cex <- if (diff(range(by))) { by/max(by) } else { 0 }
    gamma <- 0.5
    cex2 <- cex ^ gamma
    palette <- grDevices::rgb(cex, 0, 0, cex)
    
    ft_size <- ifelse(m == 1, 13, ifelse(m >= 10, 6, 11))
    
    p <- ggplot2::ggplot(data[[x]]) +
      ggplot2::geom_segment(
        data = data.frame(
          x0 = data[[x]]$x[-length(data[[x]]$x)],
          y0 = data[[x]]$y[-length(data[[x]]$y)],
          x1 = data[[x]]$x[-1],
          y1 = data[[x]]$y[-1],
          lwd = lwd),
        ggplot2::aes(x = .data$x0,
                     y = .data$y0, 
                     xend = .data$x1,
                     yend = .data$y1, 
                     color = .data$lwd),
        linewidth = lwd) +
      
      viridis::scale_color_viridis(
        option = "mako", direction = -1) +
      
      ggplot2::geom_point(
        ggplot2::aes(x = .data$x, y = .data$y),
        color = palette, size = cex * 2, shape = 20) +
      
      ggplot2::scale_size_identity() +
      
      ggplot2::labs(x = NULL, y = NULL) +
      theme_movedesign(font_available = font_available,
                       ft_size = ft_size) +
      ggplot2::theme(legend.position = "none")
    
    return(p)
  })
  
  return(list(data = out_data, plot = out_plot))
}

#' To significant digits
#' 
#' @importFrom stringr str_pad
#' 
#' @noRd
sigdigits <- function(x, digits) {
  
  new_x <- format(x, digits = digits)
  out <- ifelse(
    grepl("[.]", new_x),
    stringr::str_pad(new_x, digits + 1, "right", "0"),
    new_x)
  
  return(as.numeric(out))
}


#' Subset time frame
#' 
#' @importFrom dplyr %>%
#' 
#' @noRd
subset_timeframe <- function(var, value) {
  as.data.frame(var) %>% dplyr::top_frac(value)
}

#' Show loading modal
#' 
#' @importFrom dplyr %>%
#' @importFrom ctmm %#%
#' 
#' @noRd
loading_modal <- function(x,
                          exp_time = NULL,
                          parallel = FALSE,
                          n = NULL, type = "speed") {
  
  if (missing(x))
    stop("`x` argument not provided.")
  if (!is.character(x))
    stop("`unit` argument must be a character string.")
  
  note_parallel <- ifelse(parallel, "core", "simulation")
  
  x <- stringr::str_split(x, " ")[[1]]
  num_words <- length(x)
  if (num_words > 2) x[2] <- paste(x[2:num_words], collapse = " ")
  
  n <- ifelse(is.null(n), 1, n)
  if (!is.numeric(n)) stop("`n` argument must be numeric.")
  
  out_txt <- p()
  
  if (!is.null(exp_time)) {
    
    if (!("mean" %in% names(exp_time)) ||
        !("unit" %in% names(exp_time)) ||
        !("range" %in% names(exp_time)))
      stop(paste0("input must contain named columns 'mean'",
                  "'range', and 'unit'."))
    
    is_unknown <- identical(as.character(exp_time$range), "unknown") ||
      !is.finite(exp_time$max) ||
      exp_time$max <= 0
    
    if (!is_unknown) {
      
      header_css <- paste("background-color: #eaeaea;",
                          "color: #797979;",
                          "font-size: 16px;",
                          "text-align: center;")
      time_css <- paste("background-color: #eaeaea;",
                        "color: #009da0;",
                        "font-size: 15px;",
                        "text-align: center;",
                        "margin-top: -40px;")
      
      mean_time <- fix_unit(exp_time$mean * n, exp_time$unit,
                            convert = TRUE)
      max_time <- fix_unit(exp_time$max * n, exp_time$unit,
                           convert = TRUE)
      
      floor_min <- max_time$unit %#% (2 %#% "minutes")
      tmp <- max_time$unit %#% (
        ifelse(exp_time$min == 0, .001, exp_time$min) * n) %#%
        exp_time$unit
      min_time <- fix_unit(ifelse(tmp <= floor_min, floor_min, tmp),
                           max_time$unit)
      
      out_txt_range <- if (min_time$value >= max_time$value) {
        paste(max_time$value, max_time$unit)
      } else {
        paste0(min_time$value,
               "\u2013", max_time$value,
               " ", max_time$unit)
      }
      
      out_txt_parallel <- span("")
      if (type == "fit") {
        if (parallel) {
          n_cores <- parallel::detectCores(logical = FALSE)/2
          tmp_time <- fix_unit(mean_time$value / n_cores,
                               mean_time$unit, convert = TRUE)
          out_txt_range <- paste(tmp_time$value, tmp_time$unit)
          out_txt_parallel <- p(
            style = paste("font-size: 14px;",
                          "line-height: 1;",
                          "text-align: center;"),
            span("[Running in parallel!].", class = "cl-sea"))
          
        } else {
          out_txt_range <- paste(mean_time$value, mean_time$unit)
        }
      }
      
      out_txt <- tagList(
        p(),
        p("Expected run time:",
          style = header_css), br(),
        p(exp_time$range, style = time_css), p())
      
      out_txt_total <- tagList(
        p("Total run time:",
          style = header_css), br(),
        p("\u2248", out_txt_range,
          style = time_css), p())
      
      if (n > 1) {
        out_txt <- tagList(
          p(),
          p("Expected run time:",
            style = header_css), br(),
          p(exp_time$range, paste0("(per ", note_parallel, ")"),
            style = time_css), p(),
          if (!parallel) out_txt_total,
          out_txt_parallel
        )
      }
      
    } # end of if (!is_unknown)
  } # end of if (!is.null(exp_time))
  
  shinybusy::show_modal_spinner(
    spin = "fading-circle",
    color = "var(--sea)",
    text = tagList(
      span(x[1], style = "color: #797979;"),
      HTML(paste0(span(x[2], class = "cl-sea"),
                  span("...", style = "color: #797979;"))),
      out_txt)
  ) # end of modal
  
}

#' wrap_none
#'
#' @description Wrap text without spaces
#' 
#' @noRd
wrap_none <- function(text, 
                      ...,
                      end = "",
                      color = NULL,
                      css = NULL) {
  
  inner <- paste0(text, ...)
  
  if (is.null(css) && is.null(color))
    return(shiny::HTML(paste0(inner, end)))
  
  style <- if (is.null(color)) NULL else
    paste0("color:", color, " !important;")
  
  out <- shiny::span(shiny::HTML(inner),
                     class = css,
                     style = style)
  
  return(shiny::HTML(paste0(out, end)))
}

#' format_num
#' 
#' @noRd
format_num <- function(value) {
  list(color = dplyr::case_when(
    value < 5 ~ "#dd4b39",
    value > 5 & value < 30 ~ "#ffa600",
    TRUE ~ "#222d32")) #, fontWeight = "bold")
}

#' format_perc
#' 
#' @noRd
format_perc <- function(value, index = NULL, name = NULL,
                        error_threshold = NULL, tol = 0.05) {
  
  if (is.null(error_threshold)) {
    
    col <- dplyr::case_when(
      abs(value) > 0.5 ~ "#dd4b39",
      abs(value) > 0.1 & abs(value) <= 0.5 ~ "#ffa600",
      TRUE ~ "#006669")
    
  } else {
    
    col <- dplyr::case_when(
      abs(value) < error_threshold ~ "#006669",
      abs(value) >= error_threshold &
        abs(value) <= (error_threshold + 0.05) ~ "#ffa600",
      TRUE ~ "#dd4b39")
  }
  
  return(list(color = col))
}

#' format_subpop_perc
#' 
#' @noRd
format_subpop_perc <- function(value, is_subpop) {
  
  col <- if (is_subpop) {
    dplyr::case_when(
      abs(value) > 0.5 ~ "#006669",
      abs(value) > 0.1 & abs(value) <= 0.5 ~ "#ffa600",
      TRUE ~ "#dd4b39")
  } else {
    dplyr::case_when(
      abs(value) < 0.1 ~ "#006669",
      abs(value) >= 0.1 & abs(value) <= 0.5 ~ "#ffa600",
      TRUE ~ "#dd4b39")
  }
  
  return(list(color = col))
}

#' Calculate limits for plots
#' 
#' @noRd
extract_limits <- function(data1, data2, data3 = NULL, scale = .1) {
  
  xmin <- min(
    min(data1$x) - diff(range(data1$x)) * scale,
    min(data2$x) - diff(range(data2$x)) * scale)
  if (!is.null(data3)) {
    xmin <- min(xmin, min(data3$x) - diff(range(data3$x)) * scale)
  }
  
  xmax <- max(
    max(data1$x) + diff(range(data1$x)) * scale,
    max(data2$x) + diff(range(data2$x)) * scale)
  if (!is.null(data3)) {
    xmax <- max(xmax, max(data3$x) + diff(range(data3$x)) * scale)
  }
  
  ymin <- min(
    min(data1$y) - diff(range(data1$y)) * scale,
    min(data2$y) - diff(range(data2$y)) * scale)
  if (!is.null(data3)) {
    ymin <- min(ymin, min(data3$y) - diff(range(data3$y)) * scale)
  }
  ymax <- max(
    max(data1$y) + diff(range(data1$y)) * scale,
    max(data2$y) + diff(range(data2$y)) * scale)
  if (!is.null(data3)) {
    ymax <- max(ymax, max(data3$y) + diff(range(data3$y)) * scale)
  }
  
  out <- data.frame("xmin" = xmin, 
                    "xmax" = xmax, 
                    "ymin" = ymin, 
                    "ymax" = ymax)
  
  return(out)
}

#' Create palette
#'
#' @noRd
load_pal <- function() {
  
  list(mdn = "#222d32",
       sea = "#009da0",
       sea_m = "#007d80",
       sea_d = "#00585A",
       grn = "#77b131",
       grn_d = "#385c13",
       dgr = "#dd4b39",
       dgr_d = "#A12C3B",
       gld = "#ffb300",
       gld_d = "#D47800")
}

#' create_modal
#' 
#' @noRd
create_modal <- function(var, id) {
  
  if (var == "taup") {
    out_title <- shiny::h4(
      span("Position autocorrelation", class = "cl-sea"),
      "parameter:")
    
    out_body <- fluidRow(
      style = paste("margin-right: 20px;",
                    "margin-left: 20px;"),
      
      p("The", span("position autocorrelation", class = "cl-sea"),
        "timescale", HTML(paste0("(\u03C4", tags$sub("p"), ")")),
        "is the", HTML(paste0(span("home range crossing time",
                                   class = "cl-sea"), "."))),
      p(span("What does this mean?",
             class = "cl-mdn", style = "text-align: center;"),
        "The", span("home range crossing time", class = "cl-sea"),
        "is the time is takes (on average) for an animal to cross",
        "the linear extent of its home range. As",
        HTML(paste0("\u03C4", tags$sub("p"))),
        "increases, we can expect an animal to take longer to travel",
        "this linear extent. For example:"
      ),
      
      column(
        width = 12,
        shiny::img(src = "www/explain_taup.gif",
                   width = "100%", align = "center")),
      p(HTML('&nbsp;')),
      
      p("Typically, the",
        span("sampling duration",  class = "cl-dgr"),
        "needs to be at least as long as the home range crossing time",
        "(if not many times longer) for",
        span("home range", class = "cl-sea-d"), "estimation.")
      
    ) # end of fluidRow
  } # end of taup
  
  if (var == "tauv") {
    out_title <- shiny::h4(
      span("Velocity autocorrelation", class = "cl-sea"),
      "parameter:")
    
    out_body <- fluidRow(
      style = paste("margin-right: 20px;",
                    "margin-left: 20px;"),
      
      p("The", span("velocity autocorrelation", class = "cl-sea"),
        "timescale", HTML(paste0("(\u03C4", tags$sub("v"), ")")),
        "is the", HTML(paste0(span("directional persistence",
                                   class = "cl-sea"), "."))),
      p("Animals with strong", span("directional persistence",
                                    class = "cl-sea"),
        "(ballistic or more linear movement bursts), will tend to have",
        "a", span("long", class = "cl-mdn"),
        HTML(paste0("\u03C4", tags$sub("v"))), "parameter.",
        "On the other hand, animals with more tortuous",
        "movement (less linear), will tend to have a much",
        span("shorter", class = "cl-mdn"),
        HTML(paste0("\u03C4", tags$sub("v"), " parameter.")),
        "For example:"
      ),
      
      p(HTML('&nbsp;')),
      column(
        width = 12,
        shiny::img(src = "www/explain_tauv.gif",
                   width = "100%", align = "center")),
      p(HTML('&nbsp;')),
      
      p("Typically, the",
        span("sampling interval", HTML("(\u0394t)"),
             class = "cl-dgr"),
        "needs to be at least as long as the",
        span("velocity autocorrelation", class = "cl-sea"),
        "timescale for", span("distance/speed traveled",
                              class = "cl-sea-d"), "estimation.",
        "If", span(HTML("\u0394t"), class = "cl-dgr"), ">",
        HTML(paste0("3\u03C4", tags$sub("v"))), "then no",
        "statistically significant signature of the animal's",
        "velocity will remain in the tracking dataset.")
      
    ) # end of fluidRow
  } # end of tauv
  
  if (var == "sigma") {
    out_title <- shiny::h4(
      span("Location variance", class = "cl-sea"), "parameter:")
    
    out_body <- fluidRow(
      style = paste("margin-right: 20px;",
                    "margin-left: 20px;"),
      
      p("The", span("location variance", class = "cl-sea"),
        "parameter", wrap_none("(\u03C3", tags$sub("p"), ")"), "is the",
        "average square distance observed",
        "at two different times,",
        "and ultimately measures the spatial variability",
        "between any two locations."
      ),
      
      p("We are simulating an",
        span("isotropic", class = "cl-sea-d"), "movement process,",
        "so", wrap_none("\u03C3", tags$sub("p")),
        "is the same in both the x and the y directions,",
        "resulting in a circular", span("home range", class = "cl-sea-d"),
        "area."
      ),
      
      p("As we are also modeling",
        span("range resident", class = "cl-sea-d"),
        "individuals (with a tendency to remain within their",
        "home range),", HTML("\u03C3\u209A"), "is asymptotic:",
        "if the", span("sampling duration", class = "cl-dgr"),
        "is sufficient, the average square distance between any two",
        "locations will be equal to the chosen",
        HTML("\u03C3\u209A"), "value.")
      
    ) # end of fluidRow
  } # end of tauv
  
  # if (var == "speed") {
  #   out_title <- shiny::h4(
  #     span("Movement speed", class = "cl-sea"), "parameter:")
  #   
  #   out_body <- fluidRow(
  #     style = paste("margin-right: 20px;",
  #                   "margin-left: 20px;"),
  #     
  #     
  #     p("WIP")
  #     
  #   ) # end of fluidRow
  # } # end of speed
  
  if (var == "loss") {
    out_title <- shiny::h4(
      span("Missing data", class = "cl-sea"), "bias:")
    
    out_body <- fluidRow(
      style = paste("margin-right: 20px;",
                    "margin-left: 20px;"),
      
      p("Many real-world issues can lead to animal locations",
        "being sampled", span("irregularly", class = "cl-dgr"),
        "in time: duty-cycling tags to avoid wasting battery",
        "during periods of inactivity, device malfunctions,",
        "habitat-related signal loss, and many others.",
        "Ultimately, missing data equate to",
        "a loss of", wrap_none(
          span("information", class = "cl-sea-d"), "."))
      
    ) # end of fluidRow
  } # end of loss
  
  if (var == "failure") {
    out_title <- shiny::h4(
      wrap_none(
        span("Deployment disruption", class = "cl-sea"), " bias:"))
    
    out_body <- fluidRow(
      style = paste("margin-right: 20px;",
                    "margin-left: 20px;"),
      
      p("Some tracking devices stop recording data before the end",
        "of the study due to",
        wrap_none(
          span("deployment disruptions", class = "cl-sea"), "."),
        "These disruptions can result from technical malfunctions",
        "(such as battery failure,",
        "antenna damage, or software errors)", 
        "or from biological events like animal mortality or premature",
        "tag detachment.",
        "Setting this input to ",
        wrap_none(
          span("5%", class = "txt_code_light inline"), ","),
        "for example, means that each",
        "simulated device has a 5% chance of experiencing a",
        span("permanent recording failure", class = "cl-dgr"),
        "at some point during the simulation.",
        br(),
        "For illustrative purposes, the initial tags/simulations",
        "created in the", 
        fontawesome::fa("stopwatch", fill = "#009da0"),
        span("Sampling design", class = "cl-sea"), "tab",
        "will never fail, this will only be applicable to any",
        "subsequent simulation in the",
        fontawesome::fa("compass-drafting", fill = "#009da0"),
        span("Analyses", class = "cl-sea"), "tabs.",
        p(),
        
        span(
          class = "notes-block",
          style = paste0(
            "text-align: justify !important;",
            "font-size: 14px;"),
          
          fontawesome::fa("circle-exclamation", fill = "#dd4b39"),
          span("Note:", class = "cl-dgr"), 
          "When the risk of device failure or animal",
          "mortality during deployment is high, we",
          "recommend proportionally increasing the",
          span("number of deployed tags", class = "cl-sea"),
          "to compensate for these losses.")
      )
      
    ) # end of fluidRow
  } # end of failure
  
  if (var == "error") {
    out_title <- shiny::h4(
      span("Location error", class = "cl-sea"), "bias:")
    
    out_body <- fluidRow(
      style = paste("margin-right: 20px;",
                    "margin-left: 20px;"),
      
      p("Tracking devices do not provide perfectly",
        "accurate location estimates. Each recorded position",
        "is subject to some level of",
        wrap_none(
          span("location error", class = "cl-sea"), ","),
        "typically caused by factors such as satellite geometry,",
        "atmospheric interference, terrain obstruction, or",
        "hardware limitations.",
        br(),
        "This input controls the magnitude of simulated",
        "location error by specifying the standard deviation",
        "of random noise added to each position.",
        "For example, setting this value to",
        span("20 meters", class = "txt_code_light inline"),
        "means that each recorded location is offset",
        "from the true position by a random error drawn from",
        "a distribution with a 20-meter standard deviation."
      )
      
    ) # end of fluidRow
    
  } # end of error
  
  out <- bsplus::bs_modal(
    id = paste0("modal_", var, "_", id),
    title = out_title,
    body = out_body, size = "medium")
  
  return(out)
}


#' One tab to put inside a tab items container
#' 
#' @description A modified version of the `shinydashboard` function
#'   that includes `data-*` attributes, to fix an `rintrojs` issue.
#' 
#' @noRd
newTabItem <- function(tabName = NULL, ...) {
  
  if (is.null(tabName))
    stop("Need tabName")
  
  if (grepl(".", tabName, fixed = TRUE)) {
    stop("tabName must not have a '.' in it.")
  }
  
  return(div(
    role = "tabpanel",
    class = "tab-pane",
    id = paste0("shiny-tab-", tabName),
    `data-value` = tabName,
    ...))
}

#' Convert as.telemetry to data.frame
#' 
#' @noRd
telemetry_as_df <- function(object) {
  
  if (class(object)[1] != "list" && class(object)[1] != "ctmm") 
    stop("Object must be a telemetry object.")
  
  out_df <- lapply(seq_along(object), function(x) {
    df <- cbind(object[[x]], id = names(object)[x])
    df[, c("timestamp", "longitude", "latitude", "t", "x", "y", "id")]
  })
  
  out_df <- do.call(rbind.data.frame, out_df)
  head(out_df)
  
  return(out_df)
}

#' round_any from plyr
#' 
#' @description round_any from plyr
#' 
#' @noRd
round_any <- function(x, accuracy, f = round) {
  f(x/accuracy) * accuracy
}


#' Give false origin, orientation, dispatch epoch from ctmm
#' 
#' @noRd
pseudonymize <- function(data, 
                         center = c(0, 0), 
                         datum = "WGS84", 
                         origin = "1111-11-11 11:11.11 UTC", 
                         tz = "GMT", proj = NULL) {
  
  if (is.null(data)) { stop("No data selected.") }
  
  DROP <- class(data)[1] == "telemetry"
  if (class(data)[1] != "list") {
    data <- list(data)
    names(data) <- attr(data[[1]],'info')$identity
  }
  
  if (is.null(proj))
    proj <- paste0("+proj=aeqd +lon_0=", center[1],
                   " +lat_0=", center[2], 
                   " +datum=", datum)
  
  for (i in seq_along(data)) {
    
    axes <- c("x", "y")
    if (all(axes %in% names(data[[i]]))) {
      xy <- as.matrix(data.frame(data[[i]])[, axes], dimnames = axes)
    } else {
      xy <- numeric(0)
    }
    
    xy <- terra::project(xy, from = proj,
                         to = "+proj=longlat +datum=WGS84")
    data[[i]]$longitude <- xy[, 1]
    data[[i]]$latitude <- xy[, 2]
    attr(data[[i]], "info")$projection <- proj
    
    data[[i]]$timestamp <- as.POSIXct(data[[i]]$t,
                                      tz = tz, origin = origin)
    attr(data[[i]], "info")$timezone <- tz
  }
  
  if (DROP) data <- data[[1]]
  return(data)
}

#' Extract location variance from ctmm
#' 
#' @description Extract total variance or average variance
#' 
#' @noRd
var.covm <- function(sigma, average = FALSE) {
  
  if (ncol(sigma) == 1)
    return(attr(sigma, "par")[["major"]])
  
  sigma <- attr(sigma, "par")[c("major", "minor")]
  sigma <- sort(sigma, decreasing = TRUE)
  
  sigma <- ifelse(average,
                  mean(sigma, na.rm = TRUE),
                  sum(sigma, na.rm = TRUE))
  
  return(sigma)
}

#' Check whether a result contains an error
#' 
#' @description check if error function from ctmmweb
#' 
#' @noRd
has_error <- function(result) {
  
  if (inherits(result, "try-error")) return(TRUE)
  else return(sapply(result, function(x) {
    inherits(x, "try-error")
  }))
}

#' Coerce telemetry object to list
#' 
#' @description coerce telemetry object to list from ctmmweb
#' 
#' @noRd
as_tele_list <- function(object) { 
  
  if (!inherits(object, "list")) { 
    tele_list <- list(object) 
    names(tele_list) <- attr(tele_list[[1]],"info")$identity 
    return(tele_list) 
  } else { 
    return(object) 
  } 
} 

#' Convert as.telemetry to data.table
#' 
#' @noRd
tele_to_dt <- function(object) {
  
  if (!inherits(object, "list")) {
    stop("Requires list")
  }
  
  animal_count <- length(object)
  animal_data_list <- vector(mode = "list", length = animal_count)
  
  for (i in 1:animal_count) {
    animal_data_list[[i]] <- data.frame(object[[i]])
    animal_data_list[[i]]$id <- object[[i]]@info$identity
    animal_data_list[[i]]$row_name <- row.names(object[[i]])
  }
  
  data_dt <- do.call(rbind, animal_data_list)
  data_dt$id <- factor(data_dt$id)
  data_dt$row_no <- seq_along(data_dt$id)
  
  duplicated_rows <- duplicated(data_dt[, c("id", "row_name")])
  if (any(duplicated_rows)) {
    message("Duplicated row name found within same individual.")
    return(NULL)
  }
  
  return(data_dt)
}

#' Build tables row-by-row
#' 
#' @noRd
.build_tbl <- function(data_type = "Initial",
                       target = NULL,
                       group = NULL,
                       device = NULL,
                       data,
                       seed,
                       obj,
                       tau_p,
                       tau_v,
                       sigma,
                       area,
                       area_error,
                       speed,
                       speed_error,
                       distance, 
                       distance_error) {
  
  if (is.null(group)) group <- NA
  if (is.null(device)) device <- NA
  if (is.null(target)) target <- ""
  
  out <- data.frame(
    data = data_type,
    device = device,
    seed = as.numeric(seed),
    group = group,
    taup = NA,
    tauv = NA,
    sigma = NA,
    dur = NA,
    dti = NA,
    n = nrow(data),
    N1 = NA,
    N2 = NA,
    area = NA,
    area_err = NA,
    area_err_min = NA,
    area_err_max = NA,
    ctsd = NA,
    ctsd_err = NA,
    ctsd_err_min = NA,
    ctsd_err_max = NA,
    dist = NA,
    dist_err = NA)
  
  out$taup <- paste(
    scales::label_comma(.1)(tau_p$value[2]), abbrv_unit(tau_p$unit[2]))
  out$tauv <- paste(
    scales::label_comma(.1)(tau_v$value[2]), abbrv_unit(tau_v$unit[2]))
  out$sigma <- paste(
    scales::label_comma(.1)(sigma$value[2]), abbrv_unit(sigma$unit[2]))
  
  dur <- extract_sampling(data, name = "period")[[1]]
  dur <- fix_unit(dur$value, dur$unit, convert = TRUE)
  out$dur <- paste(dur$value, abbrv_unit(dur$unit))
  
  dti <- extract_sampling(data, name = "interval")[[1]]
  dti <- fix_unit(dti$value, dti$unit)
  out$dti <- paste(dti$value, abbrv_unit(dti$unit))
  
  if (target == "") {
    out$N1 <- extract_dof(obj, name = "area")[[1]]
    out$N2 <- extract_dof(obj, name = "speed")[[1]]
  }
  
  if (target == "hr") {
    
    out$N1 <- extract_dof(obj, name = "area")[[1]]
    if (is.null(out$N1)) out$N1 <- 0
    
    if (is.na(area$est)) out$area <- NA
    else out$area <- paste(
      scales::label_comma(.1)(area$est), abbrv_unit(area$unit))
    
    out$area_err <- area_error$est
    out$area_err_min <- area_error$lci
    out$area_err_max <- area_error$uci
    
  } # end of if (target == "hr")
  
  if (target == "ctsd") {
    out$N2 <- extract_dof(obj, name = "speed")[[1]]
    if (is.null(out$N2)) out$N2 <- 0
    
    if (is.na(speed$est) || is.infinite(speed$est)) {
      out$ctsd <- NA
    } else {
      out_ctsd <- fix_unit(speed$est, speed$unit)
      out$ctsd <- paste(
        scales::label_comma(.1)(out_ctsd$value), 
        abbrv_unit(out_ctsd$unit))
    }
    
    if (is.na(distance$est)) {
      out$dist <- NA
    } else {
      out_dist <- fix_unit(distance$est, distance$unit, convert = TRUE)
      out$dist <- paste(
        scales::label_comma(.1)(out_dist$value), 
        abbrv_unit(out_dist$unit))
    }
    
    out$ctsd_err <- speed_error$est
    out$ctsd_err_min <- speed_error$lci
    out$ctsd_err_max <- speed_error$uci
    out$dist_err <- distance_error$est
    
  } # end of if (target == "ctsd")
  
  return(out)
  
} # end of function, .build_tbl()

#' Chooser input
#' 
#' @noRd
chooserInput <- function(inputId, 
                         leftLabel, rightLabel,
                         leftChoices, rightChoices,
                         size = 5, multiple = FALSE,
                         width = 100) {
  
  leftChoices <- lapply(leftChoices, tags$option)
  rightChoices <- lapply(rightChoices, tags$option)
  
  if (multiple) multiple <- "multiple"
  else multiple <- NULL
  
  class <- paste("shiny-input-select form-control")
  
  tagList(
    singleton(tags$head(
      tags$script(src = "chooser-binding.js"))),
    
    div(id = inputId, # class = "chooser",
        class = "chooser form-group shiny-input-container",
        fluidRow(
          style = paste("display: flex;",
                        "justify-content: space-evenly;",
                        "align-items: center !important;",
                        "padding: 10px;"),
          column(
            width = 5, align = "center",
            div(class = "chooser-container chooser-left-container",
                tags$label(leftLabel,
                           style = "font-size: 17px;",
                           class = "cl-jgl"),
                tags$br(),
                tags$select(class = paste("left", class),
                            size = size, 
                            multiple = multiple,
                            leftChoices))
          ),
          column(
            width = 2, align = "center",
            fluidRow(
              style = "display: inherit;",
              p(style = "margin-top: 20px;"),
              style = paste("display: inline;",
                            "position: relative;",
                            "top: 50%;"),
              icon("circle-right", class = "right-arrow fa-2x cl-jgl"),
              p(),
              icon("circle-left", class = "left-arrow fa-2x cl-jgl"))
          ),
          column(
            width = 5, align = "center",
            div(class = "chooser-container chooser-right-container",
                tags$label(rightLabel,
                           style = "font-size: 17px;",
                           class = "cl-jgl"),
                tags$br(),
                tags$select(class = paste("right", class),
                            size = size, 
                            multiple = multiple,
                            rightChoices))
          )
        )) # end of div
  ) # end of tagList
}

shiny::registerInputHandler("shinyjsexamples.chooser", 
                            function(data, ...) {
                              if (is.null(data)) NULL
                              else list(A = as.character(data$left),
                                        B = as.character(data$right))
                            }, force = TRUE)

#' Parallel lapply
#' 
#' @description Parallel lapply adapted from ctmmweb
#' 
#' @param obj Input list of two lists (telemetry and CTMM objects)
#' @param fun the function to be applied to each element of `obj`
#' @param cores integer. Number of cores
#' @param parallel logical. Uses a single core when FALSE
#' 
#' @noRd
par.lapply <- function(obj,
                       fun, 
                       cores = NULL,
                       parallel = TRUE,
                       win_init = expression({
                         requireNamespace("ctmm", quietly = TRUE)})) {
  
  num_cores <- parallel::detectCores(logical = FALSE)
  
  if (parallel) {
    if (!is.null(cores) && cores > 0)
      cluster_size <- cores
    
    if (!is.null(cores) && cores < 0)
      cluster_size <- max(num_cores + cores, 1)
    
    sysinfo <- Sys.info()
    tryCatch({
      if (sysinfo["sysname"] == "Windows") {
        if (is.null(cores))
          cluster_size <- min(length(obj), num_cores * 2)
        
        message(
          " Running in parallel SOCKET cluster of ",
          cluster_size, "...")
        
        cl <- parallel::makeCluster(cluster_size, outfile = "")
        parallel::clusterExport(cl, c("win_init"), envir = environment())
        parallel::clusterEvalQ(cl, eval(win_init))
        out <- parallel::parLapplyLB(cl = cl, X = obj, fun = fun)
        parallel::stopCluster(cl)
        # message(" ... done!")
        
      } else {
        if (is.null(cores))
          cluster_size <- min(length(obj), num_cores * 4)
        
        message(
          " Running in parallel with mclapply cluster of ",
          cluster_size, "...")
        
        out <- parallel::mclapply(obj, fun, mc.cores = cluster_size)
        # message(" ... done!")
      }
      
    }, error = function(e) {
      cat(crayon::bgRed$white(
        "Parallel error, try restarting R session.\n"))
      # cat(e, "\n")
      print(e)
      
    }) # end of tryCatch
    
  } else {
    out <- lapply(obj, fun)
  }
  
  return(out)
}

#' Parallel model selection
#' 
#' @description Parallel model selection, adapted from ctmmweb
#' 
#' @param data telemetry object from as.telemetry()
#' @param guess ctmm object from ctmm.guess()
#' @param parallel True/false. Uses a single core when FALSE
#' 
#' @noRd
par.ctmm.select <- function(data,
                            guess,
                            trace = TRUE,
                            cores = NULL,
                            parallel = TRUE) {
  
  if (class(data)[1] != "list" && class(data[[1]])[1] != "ctmm") {
    stop("'input' must be a list of ctmm objects.")
  } else {
    if (length(data) != length(guess)) 
      stop("'data' and 'guess' must be same length.")
    
    input <- lapply(seq_along(data),
                    function(x) list(data[[x]], 
                                     guess[[x]],
                                     trace))
  }
  
  # if (parallel && length(data) > 1)
  #   message("No. of cores detected: ",
  #           parallel::detectCores(logical = FALSE))
  
  fall_back <- function(f1, f1_args_list, f2, f2_args_list, msg) {
    out <- try(do.call(f1, f1_args_list))
    if (inherits(out, "try-error")) {
      cat(crayon::white$bgBlack(msg), "\n")
      out <- do.call(f2, f2_args_list)
    }
    return(out)
  }
  
  try_select <- function(input) {
    
    fall_back(ctmm::ctmm.select,
              list(input[[1]],
                   CTMM = input[[2]],
                   control = list(method = "pNewton",
                                  cores = internal_cores),
                   trace = input[[3]]),
              ctmm::ctmm.select,
              list(input[[1]],
                   CTMM = input[[2]],
                   control = list(cores = internal_cores),
                   trace = input[[3]]),
              paste0("ctmm.select() failed with pNewton,",
                     "switching to Nelder-Mead."))
  }
  
  if (length(input) == 1) {
    # Process one individual on multiple cores:
    internal_cores <- if (parallel) -1 else 1
    out <- try(try_select(input[[1]]))
    
  } else {
    # Process multiple individuals:
    internal_cores <- 1
    out <- try(par.lapply(input,
                          try_select,
                          cores = cores,
                          parallel = parallel))
  }
  
  if (any(has_error(out))) {
    message("Error in model selection")
    return(NULL)
  }
  
  return(out)
}


#' Parallel model fit
#' 
#' @description Parallel model fit, adapted from ctmmweb
#' 
#' @param data telemetry object from as.telemetry()
#' @param guess ctmm object from ctmm.guess()
#' @param parallel True/false. Uses a single core when FALSE
#' 
#' @noRd
par.ctmm.fit <- function(data,
                         guess,
                         cores = NULL,
                         parallel = TRUE) {
  
  # if (parallel && length(data) > 1)
  #   message("No. of cores detected: ",
  #           parallel::detectCores(logical = FALSE))
  
  input <- lapply(seq_along(data),
                  function(x) list(data[[x]], guess[[x]]))
  
  fall_back <- function(f1, f1_args_list, f2, f2_args_list, msg) {
    out <- try(do.call(f1, f1_args_list))
    if (inherits(out, "try-error")) {
      cat(crayon::white$bgBlack(msg), "\n")
      out <- do.call(f2, f2_args_list)
    }
    return(out)
  }
  
  try_fit <- function(input) {
    fall_back(ctmm::ctmm.fit,
              list(input[[1]],
                   CTMM = input[[2]],
                   method = "pHREML",
                   control = list(cores = internal_cores)),
              ctmm::ctmm.fit,
              list(input[[1]],
                   CTMM = input[[2]],
                   method = "ML",
                   control = list(cores = internal_cores)),
              paste0("ctmm.fit() failed with pHREML,",
                     "switching to ML."))
  }
  
  if (length(input) == 1) {
    # Process one individual on multiple cores:
    internal_cores <- if (parallel) -1 else 1
    out <- try(try_fit(input[[1]]))
    
  } else {
    # Process multiple animals on multiple cores:
    internal_cores <- 1
    out <- try(par.lapply(input,
                          try_fit,
                          cores = cores,
                          parallel = parallel))
  }
  
  if (any(has_error(out))) {
    message("Error in model fit")
    return(NULL)
  }
  
  return(out)
}

#' Parallel home range estimation
#' 
#' @param input Telemetry (data) and model (fit) lists
#' @inheritParams par_lapply
#' 
#' @noRd
par.akde <- function(data,
                     fit,
                     cores = NULL,
                     trace = TRUE,
                     parallel = TRUE) {
  
  if (class(fit)[1] != "list" && class(fit[[1]])[1] != "ctmm") {
    stop("'input' must be a list of ctmm objects.")
  } else {
    if (length(data) != length(fit)) 
      stop("'data' and 'fit' must be same length.")
    input <- lapply(seq_along(data),
                    function(x) list(data[[x]], 
                                     fit[[x]]))
  }
  
  try_akde <- function(input) {
    out <- tryCatch({
      ctmm::akde(input[[1]], input[[2]])
    }, error = function(e) return(NULL))
    return(out)
  }
  
  if (length(input) == 1) {
    # Process one individual on multiple cores:
    internal_cores <- if (parallel) -1 else 1
    out_akde <- try(try_akde(input[[1]]))
    
  } else {
    # Process multiple animals on multiple cores:
    internal_cores <- 1
    out_akde <- par.lapply(input,
                           try_akde, 
                           cores = cores,
                           parallel = parallel)
  }
  
  if (any(has_error(out_akde))) {
    msg_log(
      style = "danger",
      message = paste0("Home range estimation ",
                       msg_danger("failed"), "."))
  }
  
  set.seed(NULL)
  return(out_akde)
}


#' Parallel speed estimation
#' 
#' @param input Telemetry and model list, adapted from ctmmweb
#' @inheritParams par_lapply
#' 
#' @noRd
par.speed <- function(data,
                      fit,
                      cores = NULL,
                      trace = TRUE,
                      parallel = TRUE,
                      seed = NULL) {
  
  if (class(fit)[1] != "list" && class(fit[[1]])[1] != "ctmm")
    stop("'input' must be a list of ctmm objects.")
  
  is_one <- length(data) == 1
  if (length(data) != length(fit)) 
    stop("'data' and 'fit' must be same length.")
  input <- lapply(seq_along(data),
                  function(x) list(data[[x]], 
                                   fit[[x]],
                                   seed[[x]]))
  
  try_speed <- function(input) {
    set.seed(input[[3]])
    out <- tryCatch({
      ctmm::speed(input[[1]],
                  input[[2]],
                  cores = internal_cores,
                  trace = trace)
    }, error = function(e) return(NULL))
    return(out)
  }
  
  if (length(input) == 1) {
    
    # Process one individual on multiple cores:
    internal_cores <- if (parallel) -1 else 1
    out_speed <- try(try_speed(input[[1]]))
    
  } else {
    
    # Process multiple animals on multiple cores:
    internal_cores <- 1
    out_speed <- par.lapply(input,
                            try_speed, 
                            cores = cores,
                            parallel = parallel)
  }
  
  if (any(has_error(out_speed))) {
    msg_log(
      style = "danger",
      message = paste0("Speed estimation ",
                       msg_danger("failed"), "."))
  }
  
  if (is_one) out_speed <- list(out_speed)
  
  set.seed(NULL)
  return(out_speed)
}

#' Align lists
#' 
#' @noRd
align_lists <- function(...) {
  
  list_of_lists <- list(...)
  if (dplyr::n_distinct(lengths(list_of_lists)) != 1) 
    stop("Input lists must be of the same length.")
  
  out_lists <- lapply(
    seq_along(list_of_lists[[1]]), function(i) 
      lapply(list_of_lists, "[[", i))
  
  if (length(out_lists) == 0) out_lists <- NULL
  return(out_lists)
}

#' This function is a direct copy of the \code{ellipse} function from
#' the \code{ellipse} package (version 0.5.0). See
#' \url{https://cran.r-project.org/package=ellipse} for more details.
#' 
#' @noRd
ellipse <- function(x, scale = c(1, 1),
                    centre = c(0, 0),
                    level = 0.95,
                    t = sqrt(qchisq(level, 2)),
                    which = c(1, 2), npoints = 100,
                    center = centre, ...) {
  
  if(!missing(centre) && !missing(center)) {
    warning("Specify centre or center, not both. The value from center will be used.")
  }
  
  names <- c("x", "y")
  if (is.matrix(x)) {
    xind <- which[1]
    yind <- which[2]
    r <- x[xind, yind]
    if (missing(scale)) {
      scale <- sqrt(c(x[xind, xind], x[yind, yind]))
      if (scale[1] > 0) r <- r/scale[1]
      if (scale[2] > 0) r <- r/scale[2]
    }
    if (!is.null(dimnames(x)[[1]])) 
      names <- dimnames(x)[[1]][c(xind, yind)]
  }
  else r <- x
  r <- min(max(r,-1),1)
  d <- acos(r)
  a <- seq(0, 2 * pi, len = npoints)
  matrix(c(t * scale[1] * cos(a + d/2) + center[1],
           t * scale[2] * cos(a - d/2) + center[2]), 
         npoints, 2, 
         dimnames = list(NULL, names))
}

#' This function is a direct copy of the \code{ellipke} function from
#' the \code{pracma} package (version 2.4.4). See
#' \url{https://cran.r-project.org/package=pracma} for more details.
#' 
#' @noRd
ellipke <- function(m, tol = .Machine$double.eps) {
  
  isempty <- function (x) length(x) == 0
  finds <- function (v) which(if (is.logical(v)) v else v != 0)
  
  ones <- function (n, m = n) {
    stopifnot(is.numeric(n), length(n) == 1, is.numeric(m), 
              length(m) == 1)
    n <- floor(n)
    m <- floor(m)
    if (n <= 0 || m <= 0) 
      return(matrix(1, 0, 0))
    else return(matrix(1, n, m))
  }
  
  stopifnot(is.numeric(m))
  m <- c(m)
  if (any(m < 0) || any(m > 1)) 
    stop("Some elements of argument 'm' are out of range.")
  a0 <- 1
  b0 <- sqrt(1 - m)
  s0 <- m
  i1 <- 0
  mm <- 1
  while (mm > tol) {
    a1 <- (a0 + b0)/2
    b1 <- sqrt(a0 * b0)
    c1 <- (a0 - b0)/2
    i1 <- i1 + 1
    w1 <- 2^i1 * c1^2
    mm <- max(w1)
    s0 <- s0 + w1
    a0 <- a1
    b0 <- b1
  }
  k <- pi/(2 * a1)
  e <- k * (1 - s0/2)
  im <- finds(m == 1)
  if (!isempty(im)) {
    e[im] <- ones(length(im), 1)
    k[im] <- Inf
  }
  return(list(k = k, e = e))
}

#' Summarize error metrics with confidence and prediction intervals
#' 
#' @noRd
.summarize_error <- function(data,
                             error_col = "error",
                             subpop_col = "subpop_detected",
                             group_vars = c("type", "group", "m"),
                             error_threshold = 0.05,
                             conf_level = 0.95) {
  
  if (!is.data.frame(data))
    stop("`data` must be a data.frame.")
  if (!error_col %in% names(data))
    stop("`error_col` must exist in `data`.")
  if (!all(group_vars %in% names(data)))
    stop("All `group_vars` must exist in `data`.")
  
  if (!is.numeric(error_threshold) ||
      !(length(error_threshold) %in% c(1, 2))) {
    stop("`error_threshold` must be a single numeric value",
         " or a numeric vector of length 2.")
  }
  if (length(error_threshold) == 2L &&
      error_threshold[1] >= error_threshold[2]) {
    stop("If `error_threshold` is a vector of length 2,",
         "the first element must be smaller than the second.")
  }
  
  if (!is.numeric(conf_level) ||
      conf_level <= 0 ||
      conf_level >= 1) {
    stop("`conf_level` must lie strictly between 0 and 1.")
  }
  
  alpha <- 1 - conf_level
  t_prob <- 1 - alpha / 2
  
  out <- suppressWarnings(suppressMessages(
    data %>%
      dplyr::group_by(
        dplyr::across(dplyr::all_of(group_vars))) %>%
      dplyr::summarize(
        n = dplyr::n(),
        sd_error = stats::sd(.data[[error_col]], na.rm = TRUE),
        error = base::mean(.data[[error_col]], na.rm = TRUE),
        .groups = "drop")))
  
  df <- out$n - 1L
  t_crit <- suppressWarnings(
    ifelse(df > 0, stats::qt(t_prob, df = df), NA))
  se <- out$sd_error / sqrt(out$n)
  
  # Confidence intervals
  error_lci <- out$error - t_crit * se
  error_uci <- out$error + t_crit * se
  
  # Prediction intervals
  pred_scale <- sqrt(1 + 1 / out$n)
  pred_lci <- out$error - t_crit * out$sd_error * pred_scale
  pred_uci <- out$error + t_crit * out$sd_error * pred_scale
  
  # Threshold checks
  if (length(error_threshold) == 1L) {
    within_threshold <- abs(out$error) <= error_threshold
    overlaps_with_threshold <- error_lci <= error_threshold &
      error_uci >= -error_threshold
  } else {
    within_threshold <- out$error >= error_threshold[1] &
      out$error <= error_threshold[2]
    overlaps_with_threshold <- error_lci <= error_threshold[2] &
      error_uci >= error_threshold[1]
  }
  
  overlaps <- factor(ifelse(within_threshold, TRUE, FALSE),
                     levels = c(TRUE, FALSE),
                     labels = c("TRUE", "FALSE"))
  
  out <- dplyr::bind_cols(
    out, data.frame(
      error_lci = error_lci,
      error_uci = error_uci,
      pred_lci = pred_lci,
      pred_uci = pred_uci,
      ci = conf_level,
      within_threshold = within_threshold,
      overlaps_with_threshold = overlaps_with_threshold,
      overlaps = overlaps,
      stringsAsFactors = FALSE))
  
  # Subpopulation summary (only if column exists):
  if (subpop_col %in% names(data)) {
    out_subpop <- data %>%
      dplyr::group_by(
        dplyr::across(dplyr::all_of(group_vars))) %>%
      dplyr::summarize(
        n_detected = sum(
          .data[[subpop_col]] == TRUE, na.rm = TRUE),
        subpop = mean(
          .data[[subpop_col]] == TRUE, na.rm = TRUE),
        .groups = "drop")
    
    return(dplyr::left_join(
      out, out_subpop, by = group_vars))
  }
  
  return(out)
}


#' Find initial stable value in sequence
#' 
#' @noRd
.find_stable <- function(delta_vec, tol, n) {
  
  if (length(delta_vec) == 0L || n <= 0L ||
      n > length(delta_vec) || !is.finite(tol) || tol < 0) {
    return(NA_integer_)
  }
  
  valid <- !is.na(delta_vec) & abs(delta_vec) <= tol
  if (!valid[length(delta_vec)]) return(NA_integer_)
  
  run_vec <- 0
  for (i in length(delta_vec):1) {
    if (valid[i]) {
      run_vec <- run_vec + 1
    } else {
      break
    }
  }
  
  if (run_vec < n) return(NA_integer_)
  return(length(delta_vec) - n + 1L)
}


#' Coerce a ctmm covariance to a numeric matrix
#' 
#' @param sigma a `covm` object or 2x2 matrix
#' 
#' @noRd
.as_covm_matrix <- function(sigma) {
  
  x <- as.numeric(sigma)
  
  if (length(x) != 4L)
    stop("Expected a 2x2 covariance, got ", 
         length(x), " element(s).", call. = FALSE)
  
  return(matrix(x, nrow = 2, ncol = 2))
}

#' Stationary velocity covariance
#' 
#' @param fit a fitted `ctmm` object
#' @noRd
.velocity_covm <- function(fit) {
  
  if (!.has_velocity(fit))
    stop("Model has no velocity process (BM/OU): mean speed is ",
         "undefined.", call. = FALSE)
  
  if (isTRUE(fit$omega > 0))
    stop("Oscillatory (OU-Omega) models are not supported by the ",
         "closed-form velocity covariance.", call. = FALSE)
  
  sigma <- .as_covm_matrix(fit$sigma)
  tau <- fit$tau
  
  tv <- if ("velocity" %in% names(tau)) {
    tau[["velocity"]]
  } else if (length(tau) >= 2L) {
    tau[[2]]
  } else NULL
  
  if (!fit$range) return(sigma / tv)
  
  tp <- if ("position" %in% names(tau)) {
    tau[["position"]]
  } else tau[[1]]
  
  if (is.null(tp) || !is.finite(tp) || tp <= 0)
    stop("Range-resident model with an invalid position timescale: ",
         tp, ".", call. = FALSE)
  
  return(sigma / (tp * tv))
}

#' Eigenvalue ratio of a model's covariance
#' 
#' @param fit a fitted `ctmm` object, or NULL
#' @noRd
.covm_ratio <- function(fit) {
  
  p <- tryCatch(fit$sigma@par, error = function(e) NULL)
  
  if (is.null(p)) {
    lambda <- eigen(.as_covm_matrix(fit$sigma), symmetric = TRUE,
                    only.values = TRUE)$values
    if (!is.finite(lambda[1]) || lambda[1] <= 0)
      stop("Covariance has a non-positive major axis; cannot form ",
           "an eigenvalue ratio.", call. = FALSE)
    return(.clamp(lambda[2] / lambda[1], min = 0, max = 1))
  }
  
  if (!("minor" %in% names(p))) return(1)
  
  M <- p[["major"]]
  m <- p[["minor"]]
  
  if (!is.finite(M) || M <= 0)
    stop("Covariance has a non-positive major axis (", M,
         "); cannot form an eigenvalue ratio.", call. = FALSE)
  
  return(.clamp(m / M, min = 0, max = 1))
}

#' Reconstruct two variances from their geometric mean and ratio
#' 
#' @param sigma_g scalar geometric mean of the two variances
#' @param ratio eigenvalue ratio lambda2/lambda1 in (0, 1)
#' 
#' @noRd
.eigen_from_scalar <- function(sigma_g, ratio = 1) {
  
  if (!is.finite(ratio) || ratio <= 0)
    stop("Degenerate covariance: cannot reconstruct axes from a ",
         "geometric mean when one axis has zero variance.",
         call. = FALSE)
  
  ratio <- .clamp(ratio, min = .Machine$double.eps, max = 1)
  lambda1 <- sigma_g / sqrt(ratio)
  
  return(c(lambda1, ratio * lambda1))
}

#' Mean speed of a stationary bivariate Gaussian velocity
#' 
#' @param sigma_v 2x2 velocity covariance matrix
#' 
#' @noRd
.gaussian_mean_speed <- function(sigma_v) {
  
  lambda <- eigen(sigma_v, symmetric = TRUE,
                  only.values = TRUE)$values
  
  lambda <- .clamp(lambda, min = 0, max = Inf)
  if (lambda[1] == 0) return(0)
  
  ratio <- .clamp(lambda[2] / lambda[1], min = 0, max = 1)
  
  return(sqrt(2/pi) * sqrt(lambda[1]) * ellipke(1 - ratio)$e)
}

#' Weighted average speed by simulation (approximate only)
#' 
#' @param tau_v velocity autocorrelation timescale, in seconds
#' @param fit a fitted `ctmm` object
#' @param seed integer, simulation seed
#' @param err target relative standard error of the estimate
#' @param pts_per_tau grid points per velocity correlation time
#' 
#' @noRd
.weighted_average_speed <- function(tau_v, fit, seed,  
                                    err = 0.01, pts_per_tau = 10) { 
  
  t_max <- tau_v / err^2
  
  dt <- tau_v / pts_per_tau
  t <- seq(0, t_max, by = dt)
  
  dat <- ctmm::simulate(fit, t = t, seed = seed, precompute = FALSE)
  v <- sqrt(dat$vx^2 + dat$vy^2)
  
  gaps <- diff(dat$t)
  w <- c(0, gaps) + c(gaps, 0)
  
  return(sum(w * v) / sum(w))
} 

#' Uncertainty in a derived quantity from a covariance matrix
#' 
#' @noRd
.par_interval <- function(fit, V, est, w, level = 0.95) {
  
  .get_ctmm_pars <- function(fit, nms) {
    
    if (is.null(fit) || is.null(nms)) return(NULL)
    
    sig <- fit$sigma
    major <- minor <- NA_real_
    
    if (!is.null(sig)) {
      par <- attr(sig, "par")
      
      if (!is.null(par) && 
          all(c("major", "minor") %in% names(par))) {
        major <- unname(par[["major"]])
        minor <- unname(par[["minor"]])
        
      } else {
        e <- eigen(.as_covm_matrix(sig),
                   symmetric = TRUE)$values
        major <- e[1]
        minor <- e[min(2, length(e))]
      }
    }
    
    angle <- NA_real_
    if (!is.null(sig)) {
      par <- attr(sig, "par")
      if (!is.null(par) && "angle" %in% names(par)) {
        angle <- unname(par[["angle"]])
      }
    }
    
    tau <- fit$tau
    tau_p <- if ("position" %in% names(tau))
      tau[["position"]] else NA_real_
    tau_v <- if ("velocity" %in% names(tau))
      tau[["velocity"]] else NA_real_
    
    lookup <- c("major" = major,
                "minor" = minor,
                "angle" = angle,
                "tau position" = tau_p,
                "tau velocity" = tau_v)
    
    out <- stats::setNames(rep(NA_real_, length(nms)), nms)
    shared <- intersect(nms, names(lookup))
    if (length(shared)) out[shared] <- unname(lookup[shared])
    
    return(out)
  }
  
  if (is.null(V) || is.null(rownames(V)) ||
      !is.finite(est) || est <= 0) return(NULL)
  
  p <- tryCatch(.get_ctmm_pars(fit, rownames(V)),
                error = function(e) NULL)
  if (is.null(p)) return(NULL)
  
  p <- stats::setNames(as.numeric(p), rownames(V))
  
  if (!("minor" %in% names(p)) && ("minor" %in% names(w))) {
    w[["major"]] <- w[["major"]] + w[["minor"]]
    w <- w[names(w) != "minor"]
  }
  
  nm <- names(w)
  if (!all(nm %in% rownames(V))) return(NULL)
  if (any(!is.finite(p[nm]) | p[nm] <= 0)) return(NULL)
  
  S <- V[nm, nm, drop = FALSE] / outer(p[nm], p[nm])
  a <- unname(w[nm])
  lv <- as.numeric(t(a) %*% S %*% a)
  
  if (!is.finite(lv)) return(NULL)
  lv <- max(lv, 0)
  
  sd_log <- sqrt(lv)
  z <- stats::qnorm(1 - (1 - level) / 2)
  
  return(c(sd_log = sd_log,
           lci = est * exp(-z * sd_log),
           est = est,
           uci = est * exp(+z * sd_log),
           fold = exp(z * sd_log)))
}

#' Confidence interval for a population mean quantity
#' 
#' @noRd
.get_cov <- function(fit, est, target = "hr", level = 0.95) {
  # sampling covariance of the estimated mean:
  # given the source dataset, where is the true population mean?
  # (shrinks toward zero as more individuals are added)
  
  if (target == "hr")
    spec <- list(w = c(major = 1/2, minor = 1/2),
                 si_unit = "m^2")
  
  if (target == "ctsd")
    spec <- list(w = c(major = 1/4,
                       minor = 1/4,
                       `tau position` = -1/2,
                       `tau velocity` = -1/2),
                 si_unit = "meters/second")
  
  return(.par_interval(fit, fit$COV, est, spec$w, level = level))
}

#' Prediction interval for an individual's quantity
#' 
#' @noRd
.get_pov <- function(fit, est, target = "hr", level = 0.95) {
  
  # population variance across individuals:
  # where would a newly tagged animal fall?
  # (converges to the true population variance rather than to zero)
  
  if (target == "hr")
    spec <- list(w = c(major = 1/2, minor = 1/2),
                 si_unit = "m^2")
  
  if (target == "ctsd")
    spec <- list(w = c(major = 1/4,
                       minor = 1/4,
                       `tau position` = -1/2,
                       `tau velocity` = -1/2),
                 si_unit = "meters/second")
  
  return(.par_interval(fit, fit$POV, est, spec$w, level = level))
}

#' Bound the population variance
#' 
#' @noRd
pov_area_bounds <- function(fits, levels = c(0.90, 0.95)) {
  
  per <- vapply(fits, function(f) {
    s <- tryCatch(summary(f, units = FALSE)$CI,
                  error = function(e) NULL)
    if (is.null(s)) return(c(est = NA_real_, sd = NA_real_))
    
    i <- grep("^area", rownames(s))[1]
    if (is.na(i)) return(c(est = NA_real_, sd = NA_real_))
    
    c(est = unname(s[i, "est"]),
      sd = unname(asinh((s[i, "high"] - s[i, "low"]) /
                          s[i, "est"] / 2) / 1.96))
  }, numeric(2))
  
  ok <- is.finite(per["est", ]) & is.finite(per["sd", ]) &
    per["est", ] > 0
  per <- per[, ok, drop = FALSE]
  n <- ncol(per)
  if (n < 3) return(NULL)
  
  var_total <- stats::var(log(per["est", ]))
  var_within <- mean(per["sd", ]^2)
  
  v <- c(0, vapply(levels, function(q) {
    max((n - 1) * var_total / stats::qchisq(1 - q, n - 1) -
          var_within, 0)
  }, numeric(1)))
  
  out <- data.frame(
    quantity = c("point estimate",
                 paste0(100 * levels, "% upper bound")),
    var_log_area = v,
    sd_log_area = sqrt(v),
    individuals_within = exp(1.96 * sqrt(v)),
    stringsAsFactors = FALSE)
  
  attr(out, "n_individuals") <- n
  attr(out, "observed_sd") <- sqrt(var_total)
  attr(out, "within_sd") <- sqrt(var_within)
  attr(out, "boundary") <- var_total <= var_within
  
  return(out)
}
