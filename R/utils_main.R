
#' @title Internal utility for styled message header
#' @noRd
.header <- function(title, n_dash = 5) {
  
  emdash <- "\u2500"
  header_line <- paste0(
    strrep(emdash, n_dash), " ", title, ":")
  
  return(message(crayon::bold(header_line)))
}


#' @title Internal utility for styled message output
#' @noRd
.msg <- function(txt, type = "main") {
  
  switch(type,
         main = msg_main(txt),
         success = msg_success(txt),
         danger = msg_danger(txt),
         warning = msg_warning(txt),
         txt)
}


#' @title Format an elapsed duration as hh:mm:ss
#' @noRd
.fmt_hms <- function(seconds) {
  
  total <- max(1L, as.integer(round(seconds)))
  
  return(sprintf("%02d:%02d:%02d (hh:mm:ss)",
                 total %/% 3600L,
                 (total %% 3600L) %/% 60L,
                 total %% 60L))
}


#' @title Function to calculate elapsed time in hh:mm:ss
#' @noRd
.msg_time <- function(start, text) {
  
  elapsed <- as.numeric(difftime(Sys.time(), start, units = "secs"))
  
  return(message(
    text, crayon::yellow(crayon::bold(.fmt_hms(elapsed)))))
  
}


#' @title Emit a report built by a summary method
#' @noRd
.md_emit <- function(lines, color = TRUE) {
  
  if (!isTRUE(color)) lines <- crayon::strip_style(lines)
  cat(paste(lines, collapse = "\n"), "\n")
  
  return(invisible(NULL))
}


#' @title Section header for a summary report
#' @noRd
.md_hdr <- function(title, n_dash = 5L) {
  return(crayon::bold(paste0(
    strrep("\u2500", n_dash), " ", title, ":")))
}


#' @title Titled rule within a summary report
#' @noRd
.md_sec <- function(title, width = 60L) {
  
  rule <- paste(rep("\u2500", width), collapse = "")
  
  return(c("",
           paste0("     ", crayon::bold(title)),
           paste0("     ", rule)))
}


#' @title Dotted label/value line
#' @noRd
.md_ln <- function(label, value, width = 40L) {
  
  pad <- width - nchar(crayon::strip_style(label), type = "chars")
  dots <- paste(rep(".", max(pad, 1L)), collapse = "")
  
  return(paste0("     ", crayon::silver(label),
                crayon::silver(dots), " ", value))
}


#' @title Pass, undecided or fail mark
#' @noRd
.md_mark <- function(ok) {
  
  if (isTRUE(ok)) return(crayon::yellow("\u2713"))
  if (length(ok) == 1L && is.na(ok)) return(crayon::silver("~"))
  
  return(crayon::red("\u2718"))
}


#' @title Yes/no value with its mark
#' @noRd
.md_yn <- function(ok) {
  if (isTRUE(ok)) return(crayon::cyan("\u2713 Yes"))
  return(crayon::red("\u2718 No"))
}


#' @title Color a value by whether a criterion was met
#' @noRd
.md_col <- function(x, ok) {
  if (isTRUE(ok)) return(crayon::yellow(x))
  return(crayon::red(x))
}


#' @title Signed percentage
#' @noRd
.md_pct <- function(x) {
  
  if (!isTRUE(is.finite(x))) return("\u2014")
  
  return(paste0(.err_to_txt(x), "%"))
}


#' @title Coerce object to a `movedesign` object
#' 
#' @description
#' Internal constructor that validates and wraps a list object as a
#' `movedesign_processed` object. The function checks that the input
#' file contains required metadata fields and either output objects.
#' 
#' @keywords internal
#' 
#' @noRd
.as_md <- function(obj, outputs = NULL, ...) {
  
  dots <- list(...)
  
  if (!is.list(obj)) {
    stop("Object must be a list.")
  }
  
  # For input object:
  
  missing_fields <- setdiff(c("datList",
                              "species",
                              "n_sims"), names(obj))
  if (length(missing_fields) > 0) {
    stop("The provided file is not a valid `movedesign` output.",
         call. = FALSE)
  }
  
  names(obj)[names(obj) == "datList"] <- "data"
  names(obj)[names(obj) == "species"] <- "get_species"
  names(obj)[names(obj) == "n_sims"] <- "n_individuals"
  
  if (is.null(obj$version)) obj$seedInit <- obj$seedList[[1]]
  
  metadata_fields <- c(
    "data", "data_type",
    "get_species", "n_individuals",
    "dur", "dti", "add_ind_var",
    "grouped", "groups",
    "set_target", "which_meta", "which_m", "parallel",
    "fitList", "meanfitList",
    "sigma", "tau_p", "tau_v", "mu",
    "seedInit")
  
  missing_fields <- setdiff(metadata_fields, names(obj))
  if (length(missing_fields) > 0) {
    stop("Missing required metadata fields: ",
         paste(missing_fields, collapse = ", "))
  }
  
  if (!("akdeList" %in% names(obj) ||
        "ctsdList" %in% names(obj))) {
    stop("Object must contain either 'akdeList' or 'ctsdList'.")
  }
  
  use_global_parameters <- is.list(obj$dur) &&
    all(c("value", "unit") %in% names(obj$dur)) &&
    !any(sapply(obj$dur, is.list))
  
  design_input <- movedesign_input(list(
    data = obj$data,
    data_type = obj$data_type,
    get_species = obj$get_species,
    n_individuals = as.numeric(obj$n_individuals),
    dur = obj$dur,
    dti = obj$dti,
    use_global_parameters = use_global_parameters,
    add_ind_var = obj$add_ind_var,
    grouped = obj$grouped,
    groups = if (obj$grouped) obj$groups else NULL,
    set_target = obj$set_target,
    which_meta = obj$which_meta,
    which_m = obj$which_m,
    parallel = obj$parallel,
    fitList = obj$fitList,
    meanfitList = obj$meanfitList,
    sigma = obj$sigma,
    tau_p = obj$tau_p,
    tau_v = obj$tau_v,
    mu = obj$mu,
    seed = obj$seedInit))
  
  # For processed object:
  
  design_processed <- movedesign_processed(list(
    data = design_input$data,
    get_species = design_input$get_species,
    data_type = design_input$data_type,
    n_individuals = design_input$n_individuals,
    dur = design_input$dur,
    dti = design_input$dti,
    use_global_parameters = design_input$use_global_parameters,
    add_ind_var = design_input$add_ind_var,
    grouped = design_input$grouped,
    groups = design_input$groups,
    set_target = design_input$set_target,
    which_meta = design_input$which_meta,
    parallel = design_input$parallel,
    fitList = design_input$fitList,
    meanfitList = design_input$meanfitList,
    sigma = design_input$sigma,
    tau_p = design_input$tau_p,
    tau_v = design_input$tau_v,
    mu = design_input$mu,
    simList = design_input$simList,
    seedInit = design_input$seed,
    seedList = obj$seedList,
    simfitList = obj$simfitList,
    akdeList = obj$akdeList,
    ctsdList = obj$ctsdList))
  
  if (!is.null(obj$merged)) {
    
    # For output object:
    design_output <- structure(
      list(input = design_processed,
           data = obj$merged,
           summary = obj$meta_tbl_replicates,
           error_threshold = obj$error_threshold,
           verbose = TRUE), class = "movedesign")
    class(design_output) <- unique(c("movedesign_output",
                                     class(design_output)))
    
    outList <- list(design_input = design_input,
                    design_processed = design_processed,
                    design_output = design_output)
  } else {
    
    outList <- list(design_input = design_input,
                    design_processed = design_processed)
  }
  
  return(invisible(outList))
}


#' @title Construct a `movedesign` S3 object
#'
#' @description
#' A generic internal constructor for creating S3 objects
#' representing different stages of a "movedesign" workflow, such as
#' input, preprocessing, simulation, output, diagnostics, and plots.
#'
#' @param x The underlying data or object to be wrapped.
#' @param subclass Character string specifying the subclass
#'   (e.g., `movedesign_input`, `movedesign_output`).
#' @param ... Additional attributes to set on the object.
#'
#' @return An object of class `subclass` and `movedesign`.
#'
#' @keywords internal
new_movedesign <- function(x, subclass, ...) {
  structure(x, class = c(subclass, "movedesign"), ...)
}


#' @title Create a `movedesign_input` object for simulation workflows
#' 
#' @description
#' Constructs an S3 object of class `movedesign_input`, encapsulating
#' all parameters and metadata required for a simulation-based
#' study design. This object includes elements such as number of
#' individuals (*population* sample size), study duration, sampling
#' interval, movement models, grouping structure (if specified), and
#' estimation targets. The standardized `movedesign_input` object is
#' the expected input for downstream `movedesign` functions.
#' 
#' Use [`md_prepare()`] to construct a complete study design input
#' object, which can then be passed to functions like
#' [`md_run()`] and [`md_replicate()`].
#' 
#' @param design A named list containing user-specified inputs for
#'   a `movedesign` workflow. At a minimum, this includes elements
#'   such as `data`, `dur`, `dti`, `n_individuals`, and `set_target`.
#' 
#' @return
#' An object of class `movedesign_input` and `movedesign`,
#' which contains all input parameters and metadata required
#' for a `movedesign` workflow.
#' 
#' @seealso [`md_prepare()`]
#' 
#' @keywords internal
movedesign_input <- function(design) {
  new_movedesign(design, subclass = "movedesign_input")
}


#' @title Create a `movedesign_processed` object for preprocessed results
#' 
#' @description
#' Creates an S3 object of class `movedesign_processed` to
#' store preprocessing steps or outputs during a `movedesign` workflow.
#' 
#' @param input A list, containing preprocessed results and metadata.
#' 
#' @return
#' An object of class `movedesign_processed` and `movedesign`.
#' 
#' @seealso [`md_run()`]
#' 
#' @keywords internal
movedesign_processed <- function(input) {
  new_movedesign(input, subclass = "movedesign_processed")
}


#' @title Create a `movedesign_output` object to store simulation outputs
#' 
#' @description
#' Constructs an S3 object of class `movedesign_output` that stores the
#' outputs and summaries from a specific simulation workflow. The
#' resulting object bundles all relevant metadata from the original
#' study design (inputs), simulation outputs (e.g., home range or
#' speed estimates), and post-processing summaries (e.g., errors,
#' credible intervals).
#' 
#' The `movedesign_output` object is returned by simulation functions like
#' [`md_run()`] or [`md_replicate()`], and acts as the primary data
#' structure for downstream analyses and visualization via
#' functions such as [`md_plot()`] or [`md_check()`].
#' 
#' @return
#' An S3 object of class `movedesign_output` containing simulation
#' outputs, summaries, and associated metadata.
#' 
#' @seealso
#'   [`md_run()`],
#'   [`md_replicate()`],
#'   [`md_check()`],
#'   [`md_plot()`]
#' 
#' @keywords internal
#' @export
movedesign_output <- function(input) {
  new_movedesign(input, subclass = "movedesign_output")
}


#' Summary method for `movedesign_input`
#' 
#' @param object An object of class `movedesign_input`
#' @param color Logical. Emit ANSI styling. The print method calls
#'   this with `FALSE`.
#' @param ... Additional arguments
#' 
#' @importFrom ctmm %#%
#' 
#' @export
summary.movedesign_input <- function(object, color = TRUE, ...) {
  
  data_src <- if (
    identical(object$data_type, "simulated")
  ) "simulated" else "empirical"
  
  target_map <- c(hr = "Home range",
                  ctsd = "Speed & distance")
  
  meta_label <- switch(
    object$which_meta %||% "mean",
    mean = "Population mean",
    compare = "Group comparison",
    "Individual")
  
  species <- object$get_species %||% "Unknown"
  
  limitations <- list(
    error = if (object$error_m > 0) object$error_m else NULL,
    prob_failure = if (object$prob_failure != 0) {
      object$prob_failure
    } else {
      NULL
    },
    prob_fixsuccess = if (object$prob_fixsuccess != 1) {
      object$prob_fixsuccess
    } else {
      NULL
    })
  
  lines <- c("", .md_hdr("Input summary", 5L))
  
  if (object$data_type != "simulated") {
    
    lines <- c(
      lines,
      .md_sec("Data:"),
      paste0("     ", crayon::silver("Species: "),
             crayon::bold(species),
             crayon::yellow(paste0(" [", data_src, "]"))))
    
    if (object$which_m == "set_m") {
      lines <- c(
        lines,
        .md_ln("No. of individuals used", length(object$data)))
    }
    
    if (object$grouped) {
      lines <- c(
        lines,
        .md_ln("Groups", crayon::yellow("\u2713 Yes")),
        paste0("             ",
               crayon::yellow(names(object$groups[[2]])[[1]]),
               " = ",
               paste0('"', object$groups[[1]][[1]], '"',
                      collapse = ", ")),
        paste0("             ",
               crayon::yellow(names(object$groups[[2]])[[2]]),
               " = ",
               paste0('"', object$groups[[1]][[2]], '"',
                      collapse = ", ")))
    }
    
    if ("hr" %in% object$set_target) {
      lines <- c(
        lines,
        .md_ln("Effective sample size (area)",
               round(mean(unlist(
                 extract_dof(object$fitList, "area")),
                 na.rm = TRUE), 1)))
    }
    
    if ("ctsd" %in% object$set_target) {
      lines <- c(
        lines,
        .md_ln("Effective sample size (speed)",
               round(mean(unlist(
                 extract_dof(object$fitList, "speed")),
                 na.rm = TRUE), 1)))
    }
  }
  
  lines <- c(
    lines,
    .md_sec("Species parameters:"),
    .md_ln("Position autocorrelation timescale",
           paste(round(object$tau_p[["All"]]$value[2], 1),
                 fix_unit(object$tau_p[["All"]][2, ])$unit)))
  
  if ("ctsd" %in% object$set_target ||
      object$data_type == "simulated") {
    
    lines <- c(
      lines,
      .md_ln("Velocity autocorrelation timescale",
             paste(round(object$tau_v[["All"]]$value[2], 1),
                   fix_unit(object$tau_v[["All"]][2, ])$unit)))
  }
  
  sig <- fix_unit(
    object$sigma[["All"]]$value[2],
    unit = object$sigma[["All"]]$unit[2],
    convert = TRUE, ui = TRUE)
  
  lines <- c(
    lines,
    .md_ln("Location variance", paste(sig$value, sig$unit)),
    "", .md_hdr("Workflow requested", 5L),
    .md_sec("Study design parameters:"),
    .md_ln("No. of individuals requested",
           object$n_individuals))
  
  if (!is.null(object$dur) && !is.null(object$dti)) {
    
    dur0 <- round(object$dur$value %#% object$dur$unit, 0)
    dti0 <- round(object$dti$value %#% object$dti$unit, 0)
    t0 <- seq(0, dur0, by = dti0)[-1]
    
    lines <- c(
      lines,
      .md_ln("Sampling duration requested",
             paste(object$dur$value, object$dur$unit)),
      .md_ln("Sampling interval requested",
             paste(object$dti$value, object$dti$unit)),
      .md_ln("Expected absolute sample size", length(t0)))
    
  } else {
    
    lines <- c(
      lines,
      paste0("     Optimizing both ",
             crayon::yellow("sampling duration"), " and ",
             crayon::yellow("interval"), "."))
  }
  
  lines <- c(
    lines,
    .md_ln("Estimation target",
           paste(target_map[object$set_target], collapse = ", ")),
    .md_ln("Inference target", meta_label),
    .md_ln("Individual variation", .md_yn(object$add_ind_var)),
    "")
  
  if (object$which_m == "set_m") {
    lines <- c(lines, crayon::silver(paste0(
      "     Assessing study design for a specific ",
      .msg("population sample size", "success"), ",")))
  }
  
  if (object$which_m == "get_m") {
    lines <- c(lines, crayon::silver(paste0(
      "     Find the minimum ",
      .msg("population sample size", "success"),
      " required for a target,")))
  }
  
  if (object$which_m == "get_all") {
    lines <- c(lines, crayon::silver(paste0(
      "     Find the recommended ",
      .msg("sampling parameters", "success"),
      " required for a target,")))
  }
  
  if (object$which_meta == "mean") {
    lines <- c(lines, crayon::silver(paste0(
      "     Estimating the population mean for a ",
      .msg("sampled population", "success"), ".")))
  }
  
  if (object$which_meta == "compare") {
    lines <- c(lines, crayon::silver(paste0(
      "     Comparing estimates of ",
      .msg("two", "success"), " sampled groups.")))
  }
  
  if (any(!vapply(limitations, is.null, logical(1)))) {
    
    lines <- c(lines, .md_sec("Limitations:"))
    
    if (!is.null(limitations$error)) {
      lines <- c(
        lines,
        .md_ln("Location error",
               paste(limitations$error, "meters")))
    }
    
    if (!is.null(limitations$prob_failure)) {
      lines <- c(
        lines,
        .md_ln("Deployment disruption (%)",
               paste0(limitations$prob_failure * 100, "%")))
    }
    
    if (!is.null(limitations$prob_fixsuccess)) {
      lines <- c(
        lines,
        .md_ln("Fix success rate (%)",
               paste0(limitations$prob_fixsuccess * 100, "%")))
    }
  }
  
  .md_emit(c(lines, ""), color = color)
  
  return(invisible(object))
}


#' @title Print method for `movedesign_input`
#'
#' @param x An object of class `movedesign_input`
#' @param ... Passed to [summary.movedesign_input()]
#' @export
print.movedesign_input <- function(x, ...) {
  
  summary(x, color = FALSE, ...)
  
  return(invisible(x))
}


#' Summary method for `movedesign_processed`
#'
#' @param object An object of class `movedesign_processed`
#' @param color Logical. Emit ANSI styling. The print method calls
#'   this with `FALSE`.
#' @param ... Additional arguments
#' @export
summary.movedesign_processed <- function(object,
                                         color = TRUE,
                                         ...) {
  
  dur0 <- round(object$dur$value %#% object$dur$unit, 0)
  dti0 <- round(object$dti$value %#% object$dti$unit, 0)
  t0 <- seq(0, dur0, by = dti0)[-1]
  
  lines <- c(
    "", .md_hdr("Workflow summary", 4L), "",
    .md_ln("No. of individuals",
           as.character(object$n_individuals)),
    .md_ln("Mean absolute sample size", length(t0)))
  
  if ("hr" %in% object$set_target) {
    lines <- c(
      lines,
      .md_ln("Mean effective sample size (area)",
             round(mean(unlist(
               extract_dof(object$fitList, "area")),
               na.rm = TRUE), 1)))
  }
  
  if ("ctsd" %in% object$set_target) {
    lines <- c(
      lines,
      .md_ln("Mean effective sample size (speed)",
             round(mean(unlist(
               extract_dof(object$fitList, "speed")),
               na.rm = TRUE), 1)))
  }
  
  lines <- c(
    lines,
    "", .md_hdr("Notes", 4L), "",
    .md_ln("No. of replicates", .msg(1, "danger")),
    "",
    paste0("     This object contains preliminary outputs from",
           " a single replicate."),
    paste0("     Use ", .msg("`md_plot_preview()`", "success"),
           " to examine its performance."),
    crayon::bold(paste0(
      "     For more robust inferences, run more replicates",
      " using ", .msg("`md_replicate()`", "success"), ".")),
    "")
  
  .md_emit(lines, color = color)
  
  return(invisible(object))
}


#' @title Print method for `movedesign_processed`
#'
#' @param x An object of class `movedesign_processed`
#' @param ... Passed to [summary.movedesign_processed()]
#' @export
print.movedesign_processed <- function(x, ...) {
  
  summary(x, color = FALSE, ...)
  
  return(invisible(x))
}


#' @title Summarise a study design output
#'
#' @description
#' Print a structured summary of a `movedesign_output` object
#' produced by [md_replicate()] or [md_stack()]. The summary
#' reports the study design, replication settings, estimation
#' performance for each target metric, and, when `verbose = TRUE`,
#' the study design diagnostics.
#'
#' @param object A `movedesign_output` object returned by
#'   [md_replicate()] or [md_stack()].
#'
#' @param verbose Logical. If `TRUE`, run [md_check()] and
#'   print the full diagnostics. This can also display the
#'   diagnostic plot when `plot = TRUE`. If `FALSE` (default),
#'   only the status is printed.
#'
#' @param m Numeric (Optional). If provided, restricts the results to
#'   a specific number of tags (`m`). Defaults to `NULL`, which
#'   uses the largest number of tags available.
#'
#' @param error_threshold Numeric. Upper limit of the relative error
#'   in estimation (e.g., `0.05` for 5%) deemed acceptable.
#'
#' @param ci Confidence level for the intervals. Applied to both
#'   the narrow confidence bars and wide prediction bands. Must be
#'   between `0` and `1`. Default: `0.95` (95%).
#'
#' @param plot Logical. If `TRUE` (default), generates the
#'   diagnostic plot of replicate errors against the accuracy
#'   threshold and the allowed precision width.
#'
#' @param pal Character vector of color(s) of the plot, such as
#'   `c("#007d80", "#A12C3B")`) (default).
#'
#' @param color Logical. Emit ANSI styling. The print method calls
#'   this with `FALSE`.
#'
#' @param ... Additional arguments
#'
#' @examples
#' if(interactive()) {
#'
#' data(buffalo)
#'
#' input <- md_prepare(
#'   species = "African buffalo",
#'   data = buffalo,
#'   n_individuals = 5,
#'   dur = list(value = 1, unit = "month"),
#'   dti = list(value = 1, unit = "day"),
#'   set_target = "hr",
#'   which_meta = "mean")
#'
#' output <- md_replicate(input, n_replicates = 20)
#'
#' # Print standard summary:
#' summary(output)
#'
#' # Run full diagnostics:
#' summary(output, verbose = TRUE)
#'
#' }
#'
#' @seealso
#' [md_replicate()], [md_stack()] to generate results.
#' [md_check()] to inspect the diagnostics directly.
#' [md_compare()] to compare designs.
#'
#' @method summary movedesign_output
#' @export
summary.movedesign_output <- function(object,
                                      verbose = FALSE,
                                      m = NULL,
                                      error_threshold = NULL,
                                      ci = 0.95,
                                      plot = TRUE,
                                      pal = c("#007d80",
                                              "#A12C3B"),
                                      color = TRUE,
                                      ...) {
  
  dots <- list(...)
  dots[.md_defunct_args(
    dots, "summary.movedesign_output")] <- NULL
  
  data <- object$data
  summ <- object$summary
  
  n_reps <- max(summ$replicate, na.rm = TRUE)
  n_sims <- length(data$simList)
  if (is.null(error_threshold)) {
    error_threshold <- object$error_threshold
  }
  
  tags_per_rep <- suppressWarnings(max(summ$m, na.rm = TRUE))
  
  grouped <- isTRUE(data$grouped)
  targets <- data$set_target
  species <- data$get_species %||% "Unknown"
  
  data_src <- if (
    identical(data$data_type, "simulated")
  ) "simulated" else "empirical"
  
  target_map <- c(
    hr = "Home range",
    ctsd = "Speed & distance")
  
  meta_label <- switch(
    data$which_meta %||% "mean",
    mean = "Population mean",
    compare = "Group comparison",
    "Individual")
  
  lines <- c("", .md_hdr("Workflow summary", 5L))
  
  if (data_src == "simulated") {
    lines <- c(lines, paste0(
      "     ", crayon::silver("Species: "),
      crayon::yellow(paste0("[", data_src, "]"))))
  } else {
    lines <- c(lines, paste0(
      "     ", crayon::silver("Species: "),
      crayon::bold(species),
      crayon::yellow(paste0(" [", data_src, "]"))))
  }
  
  lines <- c(
    lines,
    .md_sec("Study design:"),
    .md_ln("Sampling duration",
           paste(data$dur$value, data$dur$unit)),
    .md_ln("Sampling interval",
           paste(data$dti$value, data$dti$unit)),
    .md_ln("No. of individuals requested",
           as.character(data$n_individuals)))
  
  if (grouped) {
    lines <- c(
      lines,
      .md_ln("Grouped design", .md_yn(grouped)),
      .md_ln("No. of individuals per group",
             data$n_individuals / 2))
  }
  
  lines <- c(
    lines,
    .md_ln("Inference target", meta_label),
    .md_ln("Estimation target",
           paste(target_map[targets], collapse = ", ")),
    .md_ln("Individual variation", .md_yn(data$add_ind_var)),
    
    .md_sec("Replication:"),
    .md_ln("No. of replicates", as.character(n_reps)),
    .md_ln("No. of tags per replicate",
           as.character(tags_per_rep)),
    .md_ln("No. of tags across replicates",
           as.character(n_sims)),
    
    .md_sec("Estimator performance:"))
  
  summ_mean <- .summarize_error(
    summ, conf_level = ci,
    error_threshold = error_threshold) %>%
    dplyr::group_by(.data$type, .data$group) %>%
    dplyr::filter(m == max(m))
  
  if (grouped) {
    summ_mean <- dplyr::filter(summ_mean, .data$group != "All")
  }
  
  for (i in seq_len(nrow(summ_mean))) {
    
    row <- summ_mean[i, ]
    
    t_lbl <- target_map[row$type]
    t_lbl <- if (is.na(t_lbl)) row$type else t_lbl
    
    grp_tag <- if (grouped &&
                   !is.na(row$group) &&
                   row$group != "") {
      paste0(" [Group ", row$group, "]")
    } else {
      ""
    }
    
    err_col <- if (is.na(row$error)) {
      crayon::silver("n/a")
    } else if (abs(row$error) <= error_threshold) {
      crayon::cyan(.md_pct(row$error))
    } else {
      crayon::red(.md_pct(row$error))
    }
    
    cis_str <- if (!is.na(row$error_lci) &&
                   !is.na(row$error_uci)) {
      paste0(" [", .md_pct(row$error_lci),
             ", ", .md_pct(row$error_uci), "]")
    } else {
      ""
    }
    
    lines <- c(
      lines,
      .md_ln(paste0(t_lbl, grp_tag),
             paste0(err_col, cis_str)))
  }
  
  if (verbose) {
    
    lines <- c(lines, .md_sec("Diagnostics:"))
    
    out_check <- tryCatch(
      md_check(object,
               m = m,
               error_threshold = error_threshold,
               plot = plot,
               pal = pal),
      error = function(e) e)
    
    if (inherits(out_check, "error")) {
      
      lines <- c(
        lines,
        .md_ln("Status", crayon::red("\u2718 Could not assess")),
        "",
        paste0("     \u2015\u2015\u2015 Add more replicates: ",
               crayon::silver(
                 "md_replicate(output, n_replicates = n)")))
      
    } else {
      
      diag <- out_check$diagnostics_table
      
      lines <- c(
        lines,
        .md_ln("Replicates evaluated",
               .md_reps_txt(diag, n_reps)),
        .md_ln("Accuracy threshold",
               paste0("\u00b1", .md_pct(error_threshold))),
        .md_ln("Precision width allowed",
               .md_pct(out_check$precision_width)),
        .md_ln("Status",
               .md_status(diag, grouped, color = TRUE,
                          n_min = out_check$n_min)),
        "",
        paste0("     \u2015\u2015\u2015 See further details: ",
               crayon::silver("md_check(output)")))
      
      if (.md_needs_reps(diag)) {
        lines <- c(
          lines,
          paste0("     \u2015\u2015\u2015 Add more replicates: ",
                 crayon::silver(
                   "md_replicate(output, n_replicates = n)")))
      }
      
      if (n_reps < out_check$n_min) {
        lines <- c(
          lines,
          "",
          crayon::red(paste(
            "     Warning: fewer than", out_check$n_min,
            "replicates \u2014 the spread is poorly estimated.")))
      }
    }
  }
  
  .md_emit(c(lines, ""), color = color)
  
  return(invisible(object))
}


#' @title Print method for `movedesign_output`
#'
#' @param x An object of class `movedesign_output`.
#' @param ... Passed to [summary.movedesign_output()], including
#'   `verbose`, `m`, `ci`, `plot` and `pal`.
#'
#' @method print movedesign_output
#' @export
print.movedesign_output <- function(x, ...) {
  
  summary(x, color = FALSE, ...)
  
  return(invisible(x))
}


#' @title Spread of the relative error at each population sample size
#' @noRd
.md_width_by_m <- function(data,
                           variable = "error",
                           spread = c("sd", "quantile")) {
  
  spread <- match.arg(spread)
  
  out <- data %>%
    dplyr::filter(is.finite(.data[[variable]])) %>%
    dplyr::group_by(.data$type, .data$group, .data$m) %>%
    dplyr::summarize(
      n_reps = dplyr::n(),
      err_sd = stats::sd(.data[[variable]]),
      q_lo = stats::quantile(
        .data[[variable]], 0.025, names = FALSE),
      q_hi = stats::quantile(
        .data[[variable]], 0.975, names = FALSE),
      .groups = "drop")
  
  out$err_width <- if (identical(spread, "sd")) {
    2 * 1.96 * out$err_sd
  } else {
    out$q_hi - out$q_lo
  }
  
  return(out)
}


#' @title Scaling exponent of the spread with tag count
#' @noRd
.md_fit_exponent <- function(m, width) {
  
  ok <- is.finite(m) & is.finite(width) & m > 0 & width > 0
  if (length(unique(m[ok])) < 2L) return(NA_real_)
  
  p <- tryCatch(
    -stats::coef(stats::lm(log(width[ok]) ~ log(m[ok])))[[2]],
    error = function(e) NA_real_)
  
  if (!is.finite(p) || p <= 0.05 || p > 1) return(NA_real_)
  
  return(p)
}


#' @title Replicates required to settle the accuracy verdict
#'
#' @description
#' The verdict is settled at `n` when a run of `n` replicates
#' would place the Monte Carlo interval wholly inside or wholly
#' outside `error_threshold` with probability at least `conf`.
#'
#' @noRd
.md_required_n <- function(err_mean,
                           err_sd,
                           error_threshold,
                           conf = 0.95,
                           alpha = 0.05,
                           n_max = 1e4L) {
  
  gap <- abs(abs(err_mean) - error_threshold)
  if (!is.finite(gap) || !is.finite(err_sd) ||
      gap <= 0 || err_sd <= 0) {
    return(NA_integer_)
  }
  
  for (n in 2:n_max) {
    
    ncp <- gap / (err_sd / sqrt(n))
    crit <- stats::qt(1 - alpha / 2, df = n - 1L)
    power <- 1 - stats::pt(crit, df = n - 1L, ncp = ncp)
    
    if (is.finite(power) && power >= conf) return(as.integer(n))
  }
  
  return(NA_integer_)
}


#' @title Status line for a diagnostics table
#' @noRd
.md_status <- function(diag,
                       has_groups = FALSE,
                       color = TRUE,
                       n_min = NA_integer_) {
  
  .ok <- function(z) if (color) crayon::yellow(z) else z
  .no <- function(z) if (color) crayon::red(z) else z
  .wait <- function(z) if (color) crayon::silver(z) else z
  
  scope <- if (nrow(diag) == 1L) {
    ""
  } else if (has_groups) {
    " for all groups"
  } else {
    " for all targets"
  }
  
  if (any(diag$verdict == "unknown")) {
    
    txt <- if (isTRUE(is.finite(n_min))) {
      paste("Fewer than", n_min, "replicates")
    } else {
      "Too few replicates to assess"
    }
    
    return(.no(paste("\u2718", txt)))
  }
  
  if (any(!diag$is_stable)) {
    return(.wait("~ Not enough replicates"))
  }
  
  if (all(diag$verdict == "sufficient")) {
    return(.ok(paste0("\u2713 Criteria met", scope)))
  }
  
  return(.no(paste0("\u2718 Criteria not met", scope)))
}

#' @title Replicates run, against the count the gate needs
#' @noRd
.md_reps_txt <- function(diag, n_reps) {
  
  if (all(diag$is_stable)) {
    return(paste0(n_reps, " (enough)"))
  }
  
  need <- suppressWarnings(max(diag$n_band, na.rm = TRUE))
  
  if (!is.finite(need)) {
    return(paste0(n_reps, " (more needed)"))
  }
  
  return(paste0(n_reps, " of ", need, " needed"))
}


#' @title Whether more replicates would change the verdict
#'
#' @description
#' Replicates resolve an undecided verdict. They do not fix a design
#' that is inaccurate (revisit the schedule) or imprecise (deploy
#' more tags), so those are not reported as needing replicates.
#'
#' @noRd
.md_needs_reps <- function(diag) {
  
  undecided <- c("unknown", "unstable", "imprecise_borderline")
  
  return(any(diag$verdict %in% undecided) ||
           any(!diag$is_stable))
}

#' @title Summarise study design diagnostics
#'
#' @description
#' Prints the result of [md_check()]: whether the replicate count
#' settles the accuracy verdict, then one block per target giving
#' its verdict, the share of simulated studies that landed within
#' the threshold, and what to do about it.
#'
#' @param object A `movedesign_check` object from [md_check()].
#'
#' @param color Logical. Emit ANSI styling.
#'
#' @param ... Unused.
#'
#' @details
#' **Study design diagnostics:** gives the tags evaluated and the
#' replicates run, against the count needed for the verdict to
#' hold. Where that count has not been reached, no verdict about
#' the design is reported.
#'
#' **Each target** then gets its verdict, the share of simulated
#' studies that landed within the threshold, and the options for
#' moving forward. A check marks the criterion met, a cross marks
#' it unmet, and a tilde marks it undecided at the replicates
#' available, which is neither a pass nor a failure.
#'
#' @return `object`, invisibly.
#'
#' @seealso
#' [md_check()]
#'
#' @export
summary.movedesign_check <- function(object,
                                     color = TRUE,
                                     ...) {
  
  .make_subline <- function(text, indent = 7L) {
    return(paste0(strrep(" ", indent), text))
  }
  
  .cap <- function(x) {
    return(paste0(toupper(substr(x, 1, 1)),
                  substr(x, 2, nchar(x))))
  }
  
  .map_target <- function(target) {
    switch(target,
           hr = "Home range estimation",
           ctsd = "Movement speed estimation",
           target)
  }
  
  .map_verdict <- function(v) {
    switch(v,
           sufficient = "Criteria met",
           uncovered = "Study may miss the threshold",
           imprecise = "Not precise",
           imprecise_borderline = "Borderline precision",
           inaccurate = "Not accurate",
           unknown = paste("Fewer than", n_min, "replicates"),
           unstable = "Not enough replicates",
           v)
  }
  
  .mark_of <- function(v) {
    if (identical(v, "sufficient")) return(TRUE)
    if (v %in% c("unstable", "imprecise_borderline")) {
      return(NA)
    }
    return(FALSE)
  }
  
  .fix_lever <- function(type) {
    switch(as.character(type),
           hr = "increase sampling duration",
           ctsd = "shorten sampling interval",
           "revisit sampling schedule")
  }
  
  .fix_cap <- function(type) {
    txt <- .fix_lever(type)
    return(paste0(toupper(substr(txt, 1, 1)),
                  substr(txt, 2, nchar(txt))))
  }
  
  .fix_schedule <- function(type) {
    return(paste0(.fix_cap(type), "."))
  }
  
  .half_known <- function(row) {
    if (!isTRUE(is.finite(row$err_sd))) return(NA)
    return(stats::qnorm(1 - (1 - conf) / 2) * row$err_sd)
  }
  
  .band_known <- function(row) {
    half <- .half_known(row)
    if (!isTRUE(is.finite(half))) return(c(NA, NA))
    return(c(row$err_mean - half, row$err_mean + half))
  }
  
  .margin_pred <- function(row) {
    if (!isTRUE(is.finite(row$err_lci)) ||
        !isTRUE(is.finite(row$err_uci))) {
      return(NA_real_)
    }
    return(error_threshold -
             max(abs(row$err_lci), abs(row$err_uci)))
  }
  
  .margin <- function(row) {
    
    half <- .half_known(row)
    
    if (!isTRUE(is.finite(half)) ||
        !isTRUE(is.finite(row$err_mean))) {
      return(NA_real_)
    }
    
    return(error_threshold -
             max(abs(row$err_mean - half),
                 abs(row$err_mean + half)))
  }
  
  m_practical <- 200L
  
  .tags_needed <- function(row) {
    
    half <- .half_known(row)
    h_req <- error_threshold - abs(row$err_mean)
    
    if (!isTRUE(h_req > 0) || !isTRUE(is.finite(half)) ||
        !isTRUE(is.finite(row$m)) ||
        !isTRUE(is.finite(row$exponent))) {
      return(NA_integer_)
    }
    
    f <- half / h_req
    if (!isTRUE(f > 1)) return(NA_integer_)
    
    return(as.integer(
      ceiling(row$m * f^(1 / row$exponent))))
  }
  
  .route_flags <- function(row) {
    
    budget <- error_threshold - .half_known(row)
    m_t <- .tags_needed(row)
    p_out <- .p_outside(row)
    
    return(list(
      tags = isTRUE(is.finite(m_t)) &&
        isTRUE(m_t <= m_practical),
      schedule = isTRUE(budget > 0) &&
        isTRUE(abs(row$err_mean) > budget),
      accept = isTRUE(p_out <= 0.25),
      m_t = m_t,
      budget = budget,
      p_out = p_out))
  }
  
  .lever_inline <- function(type) {
    switch(as.character(type),
           hr = "lengthen sampling duration",
           ctsd = "shorten sampling interval",
           "change schedule")
  }
  
  .routes_inline <- function(row) {
    
    f <- .route_flags(row)
    out <- character(0)
    
    if (f$accept) {
      out <- c(out, paste0("accept a ", .md_pct(f$p_out),
                           " risk"))
    }
    
    if (f$tags) out <- c(out, "Track more individuals")
    if (f$schedule) out <- c(out, .lever_inline(row$type))
    
    if (!f$tags && !f$schedule &&
        !isTRUE(row$is_stable) &&
        isTRUE(.margin(row) >= 0)) {
      out <- c(out, paste("add tags or",
                          .lever_inline(row$type),
                          "to reduce that risk"))
    }
    
    if (!length(out)) return(NA_character_)
    
    return(paste(vapply(out, .cap, character(1),
                        USE.NAMES = FALSE),
                 collapse = "\n"))
  }
  
  .remedy <- function(row) {
    
    inline <- .routes_inline(row)
    if (!is.na(inline)) return(inline)
    
    if (isTRUE(.p_outside(row) <= 0.25)) {
      return(paste0(.fix_cap(row$type),
                    ", or accept that risk."))
    }
    
    if (isTRUE(.half_known(row) <= error_threshold)) {
      return(.fix_schedule(row$type))
    }
    
    if (isTRUE(.tags_needed(row) <= m_practical)) {
      return(paste0("Deploy more tags (about ",
                    .tags_needed(row), ")."))
    }
    
    return(paste0("Deploy more tags and ",
                  .fix_lever(row$type),
                  "; neither alone is enough."))
  }
  
  .p_outside <- function(row) {
    
    if (identical(spread, "sd") &&
        isTRUE(is.finite(row$err_sd)) && row$err_sd > 0) {
      return(
        stats::pnorm(-error_threshold, row$err_mean,
                     row$err_sd) +
          stats::pnorm(error_threshold, row$err_mean,
                       row$err_sd, lower.tail = FALSE))
    }
    
    if (isTRUE(is.finite(row$n_within)) &&
        isTRUE(row$n_reps > 0)) {
      return(1 - row$n_within / row$n_reps)
    }
    
    return(NA_real_)
  }
  
  n_practical <- 200L
  
  diag <- object$diagnostics_table
  
  error_threshold <- object$error_threshold
  precision_width <- if (is.null(object$precision_width)) {
    2 * error_threshold
  } else {
    object$precision_width
  }
  n_min <- if (is.null(object$n_min)) 5 else object$n_min
  conf <- if (is.null(object$conf)) 0.95 else object$conf
  has_groups <- object$grouped
  group_labels <- object$group_labels
  
  .group_txt <- function(g) {
    if (!is.null(group_labels) &&
        !is.null(names(group_labels)) &&
        g %in% names(group_labels)) {
      return(unname(group_labels[[g]]))
    }
    return(paste("Group", g))
  }
  
  spread <- if (is.null(object$spread)) "sd" else object$spread
  
  .cover_txt <- function(row) {
    
    base <- sprintf(
      "%d of %d simulated studies landed within \u00b1%s",
      row$n_within, row$n_reps, .md_pct(error_threshold))
    
    if (!is.finite(row$n_within) || !is.finite(row$n_reps) ||
        row$n_reps < 1L) {
      return(base)
    }
    
    rate <- 1 - .p_outside(row)
    
    if (!isTRUE(is.finite(rate))) return(base)
    
    note <- paste0("(New study within threshold ~",
                   .md_pct(rate), " of the time)")
    
    return(c(base, crayon::silver(note)))
  }
  
  .width_txt <- function(row) {
    if (isTRUE(is.finite(row$width_lci)) &&
        isTRUE(is.finite(row$width_uci))) {
      return(paste0(.md_pct(row$err_width), " [",
                    .md_pct(row$width_lci), "\u2013",
                    .md_pct(row$width_uci), "]"))
    }
    return(.md_pct(row$err_width))
  }
  
  .headline <- function(row) {
    out <- switch(
      row$verdict,
      sufficient = c(
        paste("mean error", .md_pct(row$err_mean), "with spread",
              paste0("[", .md_pct(row$err_lci), ", ",
                     .md_pct(row$err_uci), "]")),
        NA_character_),
      uncovered = c(
        paste0("spread [", .md_pct(row$err_lci), ", ",
               .md_pct(row$err_uci), "] reaches past \u00b1",
               .md_pct(error_threshold)),
        .remedy(row),
        
        NA_character_),
      imprecise = c(
        paste("spread across replicates is",
              .width_txt(row), "wide, above the",
              .md_pct(precision_width), "allowed"),
        .remedy(row)),
      imprecise_borderline = c(
        paste0("spread is ", .md_pct(row$err_width),
               " wide, but could be as much as ",
               .md_pct(row$width_uci), " \u2014 above the ",
               .md_pct(precision_width), " allowed"),
        "Run more replicates to resolve it."),
      inaccurate = c(
        paste("mean error", .md_pct(row$err_mean),
              "against a threshold of",
              paste0("\u00b1", .md_pct(error_threshold))),
        .remedy(row)),
      unknown = c(
        paste(row$n_reps, "replicates available,",
              n_min, "needed to compute the diagnostics"),
        "Run more replicates."),
      unstable = c(
        paste0("predicted range ", .md_pct(row$err_lci),
               " to ", .md_pct(row$err_uci), ", ",
               if (isTRUE(.margin_pred(row) >= 0)) {
                 "clears"
               } else {
                 "misses"
               },
               " \u00b1", .md_pct(error_threshold), " by ",
               .md_pct(abs(.margin_pred(row)))),
        
        if (isTRUE(is.finite(row$n_band)) &&
            isTRUE(row$n_band <= n_practical)) {
          
          more <- row$n_band - row$n_reps
          
          paste0("Run at least ", more, " more replicate",
                 if (more == 1L) "" else "s", ".")
        } else {
          .remedy(row)
        },
        
        NA_character_),
      c(row$verdict, NA_character_))
    
    length(out) <- 3L
    return(out)
  }
  
  .detail <- function(row) {
    
    k <- row$n_reps
    
    mult <- stats::qt(1 - (1 - conf) / 2, df = k - 1L) *
      sqrt(1 + 1 / k)
    
    f_lo <- sqrt(
      (k - 1) / stats::qchisq(1 - (1 - conf) / 2, df = k - 1L))
    f_hi <- sqrt(
      (k - 1) / stats::qchisq((1 - conf) / 2, df = k - 1L))
    
    out <- c(
      "",
      .make_subline(crayon::bold("Diagnostic"), indent = 5L),
      .md_ln(paste0("Range must stay within \u00b1",
                    .md_pct(error_threshold)),
             paste(paste0(.md_pct(row$err_lci), " to ",
                          .md_pct(row$err_uci)),
                   .md_mark(row$covers))))
    
    if (!isTRUE(row$is_stable) &&
        isTRUE(is.finite(row$reach_lo))) {
      out <- c(
        out, "",
        .make_subline(crayon::bold("Why no verdict yet"),
                      indent = 5L),
        .md_ln("Range reaches, mean and SD known",
               .md_pct(row$reach_lo)),
        .md_ln("Range reaches, at this count",
               .md_pct(row$reach_hi)),
        .make_subline(crayon::silver(paste(
          "The threshold falls between the two, so the",
          "replicate count decides.")), indent = 5L))
    }
    
    # return(c(
    #   out,
    #   "",
    #   .make_subline(crayon::bold("The numbers behind this"),
    #                 indent = 5L),
    #   .md_ln("Mean error",
    #          paste0(.md_pct(row$err_mean), " [",
    #                 .md_pct(row$accuracy_lci), ", ",
    #                 .md_pct(row$accuracy_uci), "]")),
    #   .md_ln("Spread",
    #          paste0(.md_pct(row$err_sd), " [",
    #                 .md_pct(row$err_sd * f_lo), ", ",
    #                 .md_pct(row$err_sd * f_hi), "]")),
    #   .md_ln("Range measured as",
    #          sprintf("mean \u00b1 %.2f SD", mult))))
    
    return(c(out))
    
  }
  
  stable <- all(diag$is_stable)
  
  report <- c(
    "", .md_hdr("Study design diagnostics", 4L), "",
    .md_ln("Tags (individuals) evaluated", diag$m[1]),
    .md_ln("Replicates", .md_reps_txt(diag, max(diag$n_reps))))
  
  if (!stable) {
    report <- c(
      report,
      .make_subline(paste(
        .md_mark(NA),
        crayon::silver("Not enough replicates")),
        indent = 5L))
  }
  
  if (any(diag$n_reps < n_min)) {
    report <- c(
      report,
      .make_subline(crayon::red(paste(
        "Fewer than", n_min,
        "replicates \u2014 the spread is poorly estimated.")),
        indent = 5L))
  }
  
  ## What this design does: ---------------------------------------
  
  for (i in seq_len(nrow(diag))) {
    
    row <- diag[i, ]
    
    mark <- .mark_of(row$verdict)
    
    label <- .map_target(row$type)
    if (has_groups) {
      label <- paste0(label, " \u2014 ", .group_txt(row$group))
    }
    
    txt_verdict <- .map_verdict(row$verdict)
    txt_verdict <- if (length(mark) == 1L && is.na(mark)) {
      crayon::silver(txt_verdict)
    } else {
      .md_col(txt_verdict, mark)
    }
    
    head_txt <- .headline(row)
    
    report <- c(
      report,
      "",
      .make_subline(crayon::bold(label), indent = 2L),
      .make_subline(paste(.md_mark(mark), txt_verdict),
                    indent = 5L))
    
    cov <- vapply(.cover_txt(row), .make_subline, character(1),
                  USE.NAMES = FALSE)
    
    report <- c(
      report,
      cov[1],
      .make_subline(.cap(head_txt[1])),
      cov[-1])
    
    if (!is.na(head_txt[3])) {
      report <- c(
        report,
        .make_subline(crayon::silver(head_txt[3])))
    }
    
    if (!is.na(head_txt[2])) {
      
      report <- c(
        report, "",
        .make_subline(
          crayon::bold("Options moving forward:")))
      
      report <- c(
        report,
        vapply(
          strsplit(head_txt[2], "\n", fixed = TRUE)[[1]],
          function(z) .make_subline(
            paste("\u2015\u2015\u2015", z)),
          character(1), USE.NAMES = FALSE))
    }
    
    report <- c(report, .detail(row))
  }
  
  .md_emit(c(report, ""), color = color)
  
  if (!stable) {
    
    warning(paste0(
      crayon::yellow("Not enough replicates"),
      " to decide whether the design is sufficient."),
      call. = FALSE)
  }
  
  return(invisible(object))
}


#' Print method for `movedesign_check` objects
#'
#' @param x An object of class `movedesign_check`
#' @param ... Passed to [summary.movedesign_check()]
#' @export
print.movedesign_check <- function(x, ...) {
  
  summary(x, color = FALSE, ...)
  
  return(invisible(x))
}


#' @title Summarise a study design optimization
#'
#' @description
#' Print a structured summary of a `movedesign_optimized` object
#' produced by [md_optimize()]. The summary reports the study
#' design, replication settings, estimation performance for each
#' target metric, and the study design diagnostics.
#'
#' @param object A `movedesign_optimized` object returned by
#'   [md_optimize()].
#'
#' @param verbose Logical. If `TRUE`, run [md_check()] and
#'   print the full diagnostics. This can also display the
#'   diagnostic plot when `plot = TRUE`. If `FALSE` (default),
#'   only the status is printed.
#'
#' @param error_threshold Numeric. Upper limit of the relative error
#'   in estimation (e.g., `0.05` for 5%) deemed acceptable.
#'
#' @param m Numeric (Optional). If provided, restricts the results to
#'   a specific number of tags (`m`). Defaults to `NULL`, which
#'   uses the largest number of tags available.
#'
#' @param ci Confidence level for the intervals. Applied to both
#'   the narrow confidence bars and wide prediction bands. Must be
#'   between `0` and `1`. Default: `0.95` (95%).
#'
#' @param plot Logical. If `TRUE` (default), generates the
#'   diagnostic plot.
#'
#' @param pal Character vector of color(s) of the plot, such as
#'   `c("#007d80", "#A12C3B")`) (default).
#'
#' @param color Logical. Emit ANSI styling. The print method calls
#'   this with `FALSE`.
#'
#' @param ... Additional arguments
#'
#' @method summary movedesign_optimized
#' @export
summary.movedesign_optimized <- function(object,
                                         verbose = FALSE,
                                         error_threshold = NULL,
                                         m = NULL,
                                         ci = 0.95,
                                         plot = TRUE,
                                         pal = c("#007d80",
                                                 "#A12C3B"),
                                         color = TRUE,
                                         ...) {
  
  dots <- list(...)
  dots[.md_defunct_args(
    dots, "summary.movedesign_optimized")] <- NULL
  
  if (!verbose) {
    
    extra_args_used <- !missing(m) ||
      !missing(ci) ||
      !missing(plot) ||
      !missing(pal) ||
      length(dots) > 0
    
    if (extra_args_used) {
      stop("Additional arguments require verbose = TRUE.",
           call. = FALSE)
    }
  }
  
  .map_target <- function(target) {
    switch(target,
           hr = "Home range estimation",
           ctsd = "Movement speed estimation",
           target)
  }
  
  set_target <- object$data$set_target
  if (is.null(error_threshold)) {
    error_threshold <- object$error_threshold
  }
  
  if (!is.numeric(error_threshold) ||
      length(error_threshold) != 1L) {
    stop("`error_threshold` must be a single numeric value.")
  }
  
  has_groups <- object$data$grouped
  groups <- if (has_groups) c("A", "B") else c("All")
  
  n_replicates <- object$data$n_replicates
  m_current <- object$minimum_m
  
  set_species <- object$data$get_species %||% "Unknown"
  set_source <- if (
    identical(object$data_type, "simulated")
  ) "simulated" else "empirical"
  
  out <- .md_plot_meta(object$summary,
                       error_threshold = error_threshold,
                       set_target = set_target,
                       has_groups = has_groups)
  
  # Begin report:
  
  report <- c(
    " ", .md_hdr("Workflow summary", 4L),
    .md_ln("Species",
           paste(crayon::bold(set_species),
                 crayon::yellow(paste0("[", set_source, "]")))),
    .md_ln("Tags (individuals) evaluated",
           crayon::yellow(m_current)),
    " ", .md_hdr("Study design performance", 4L))
  
  for (target in set_target) {
    
    report <- c(report, .md_sec(.map_target(target), 65L))
    
    for (g in seq_along(groups)) {
      
      all_broke_when <- out$dt_plot_means %>%
        dplyr::inner_join(
          out$dt_plot %>%
            dplyr::group_by(.data$type, .data$group, .data$m) %>%
            dplyr::summarize(
              all_within_threshold = all(
                abs(.data$error) <= error_threshold),
              .groups = "drop"),
          by = c("type", "group", "m")) %>%
        dplyr::filter(.data$overlaps == TRUE,
                      .data$all_within_threshold == TRUE) %>%
        dplyr::group_by(.data$type, .data$group) %>%
        dplyr::filter(.data$type == target) %>%
        dplyr::filter(.data$group == groups[[g]]) %>%
        dplyr::slice_min(.data$m, n = 1, with_ties = FALSE) %>%
        dplyr::ungroup()
      
      broke_when <- out$dt_plot_means %>%
        dplyr::filter(abs(.data$error) <= error_threshold) %>%
        dplyr::group_by(.data$type, .data$group) %>%
        dplyr::arrange(.data$m, .by_group = TRUE) %>%
        dplyr::filter(.data$type == target) %>%
        dplyr::filter(.data$group == groups[[g]]) %>%
        dplyr::slice_head(n = 1) %>%
        dplyr::ungroup()
      
      error <- out$dt_plot_means %>%
        dplyr::filter(.data$type == target) %>%
        dplyr::filter(.data$group == groups[[g]]) %>%
        .summarize_error(error_threshold = error_threshold) %>%
        dplyr::slice_max(.data$m, n = 1, with_ties = FALSE) %>%
        dplyr::pull(.data$error)
      
      error_ok <- abs(error) <= error_threshold
      
      # No. of tags that achieves mean error below threshold:
      error_ok_m <- if (error_ok) broke_when$m else NA
      
      all_error_ok <- !is.na(all_broke_when$m)
      if (length(all_error_ok) == 0) all_error_ok <- FALSE
      
      if (g == 1) {
        
        report <- c(
          report,
          .md_ln(
            paste("Recommended sampling",
                  crayon::yellow("duration")),
            paste("at least",
                  crayon::yellow(object$sampling_duration))),
          .md_ln(
            paste("Recommended sampling",
                  crayon::yellow("interval")),
            paste("no more than",
                  crayon::yellow(object$sampling_interval))))
        
        if (error_ok) {
          
          has_m <- length(error_ok_m) == 1L &&
            isTRUE(is.finite(error_ok_m))
          
          if (has_m) {
            report <- c(
              report,
              .md_ln(paste("Minimum no. of",
                           .md_col("tags", TRUE)),
                     .md_col(error_ok_m, TRUE)))
          }
          
        } else {
          report <- c(
            report,
            .md_ln(paste("No. of", crayon::red("tags")),
                   paste(crayon::red(m_current),
                         crayon::red("[insufficient]"))))
        }
      }
      
      if (length(groups) > 1) {
        report <- c(
          report,
          "",
          paste0(strrep(" ", 63L),
                 crayon::yellow(paste("Group", groups[[g]]))),
          paste0("     ", crayon::yellow(
            paste(rep("\u2500", 65L), collapse = ""))))
      }
      
      if (error_ok) {
        
        report <- c(
          report,
          "",
          paste0("     ", crayon::yellow("\u2713 "),
                 "Mean relative error ",
                 crayon::yellow("within threshold"),
                 " (\u00b1", round(error_threshold * 100, 0),
                 "%) achieved at m = ",
                 crayon::yellow(error_ok_m)))
        
        n_outside_threshold <- out$dt_plot %>%
          dplyr::group_by(.data$type, .data$group) %>%
          dplyr::filter(.data$m == error_ok_m) %>%
          dplyr::summarise(
            n_outside_threshold = sum(
              abs(.data$error) > error_threshold, na.rm = TRUE),
            n_replicates = dplyr::n(),
            .groups = "keep") %>%
          dplyr::pull(n_outside_threshold)
        set_m <- error_ok_m
        
      } else {
        
        report <- c(
          report,
          if (!has_groups) "" else NULL,
          paste0("     ", crayon::red("\u2717 "),
                 "Mean relative error ",
                 crayon::red("outside threshold"),
                 " (\u00b1", round(error_threshold * 100, 0), "%)"),
          paste0("     Increase the number of ",
                 crayon::red("tags"), "!"))
        
        n_outside_threshold <- out$dt_plot %>%
          dplyr::group_by(.data$type, .data$group) %>%
          dplyr::filter(.data$m == max(.data$m, na.rm = TRUE)) %>%
          dplyr::summarise(
            n_outside_threshold = sum(
              abs(.data$error) > error_threshold, na.rm = TRUE),
            n_replicates = dplyr::n(),
            .groups = "keep") %>%
          dplyr::pull(n_outside_threshold)
        set_m <- m_current
      }
      
      if (all_error_ok) {
        
        extra_words <- ifelse(error_ok, "All", "However, all")
        report <- c(
          report,
          paste0("     ", crayon::yellow("\u2713 "), extra_words,
                 " replicates ",
                 crayon::yellow("within threshold"),
                 " (\u00b1", round(error_threshold * 100, 0),
                 "%) achieved at m = ",
                 crayon::yellow(all_broke_when$m)))
        
      } else {
        
        set_m <- if (has_groups) set_m / 2 else set_m
        extra_words <- ifelse(error_ok, "However, with", "With")
        report <- c(
          report,
          paste0("     ", crayon::red("\u2717 "), extra_words, " ",
                 crayon::red(set_m), " individuals, ",
                 crayon::red(n_outside_threshold[[g]]),
                 " of ", crayon::red(n_replicates),
                 " replicates exceeded threshold"))
      }
      
      ci_when <- out$dt_plot_means %>%
        dplyr::filter(.data$type == target) %>%
        dplyr::filter(.data$group == groups[[g]]) %>%
        dplyr::mutate(
          lci_within = .data$pred_lci > -error_threshold,
          uci_within = .data$pred_uci < error_threshold) %>%
        dplyr::filter(.data$lci_within == TRUE,
                      .data$uci_within == TRUE) %>%
        dplyr::slice_min(.data$m, n = 1, with_ties = FALSE)
      
      if (nrow(ci_when) > 0) {
        
        extra_words <- ifelse(error_ok, "CIs", "However, CIs")
        report <- c(
          report,
          paste0("     ", crayon::yellow("\u2713 "), extra_words,
                 " fall entirely ",
                 crayon::yellow("within threshold"),
                 " (\u00b1", round(error_threshold * 100, 0),
                 "%) at m = ", crayon::yellow(ci_when$m)))
        
      } else {
        
        extra_words <- ifelse(error_ok, "However, with", "With")
        report <- c(
          report,
          paste0("     ", crayon::red("\u2717 "), extra_words, " ",
                 crayon::red(m_current), " individuals, CIs",
                 " do not fall ", crayon::red("entirely"),
                 " within threshold"))
      }
      
    } # end of [group] loop
    
    if (verbose) {
      
      out_check <- tryCatch(
        md_check(object,
                 m = m,
                 error_threshold = object$error_threshold,
                 plot = plot,
                 pal = pal),
        error = function(e) e)
      
      report <- c(report, .md_sec("Diagnostics:", 65L))
      
      if (inherits(out_check, "error")) {
        
        report <- c(
          report,
          .md_ln("Status", crayon::red("\u2718 Could not assess")),
          "",
          paste0("     \u2015\u2015\u2015 Add more replicates: ",
                 crayon::silver(
                   "md_optimize(input, n_replicates = n)")))
        
      } else {
        
        diag <- out_check$diagnostics_table
        
        report <- c(
          report,
          .md_ln("Replicates evaluated",
                 .md_reps_txt(diag, n_replicates)),
          .md_ln("Accuracy threshold",
                 paste0("\u00b1", .md_pct(error_threshold))),
          .md_ln("Precision width allowed",
                 .md_pct(out_check$precision_width)),
          .md_ln("Status",
                 .md_status(diag, has_groups, color = TRUE,
                            n_min = out_check$n_min)),
          "",
          paste0("     \u2015\u2015\u2015 See further details: ",
                 crayon::silver("md_check(output)")))
        
        if (.md_needs_reps(diag)) {
          report <- c(
            report,
            paste0("     \u2015\u2015\u2015 Add more replicates: ",
                   crayon::silver(
                     "md_optimize(input, n_replicates = n)")))
        }
      }
    }
    
  } # end of [target] loop
  
  if (!verbose) print(out$plot)
  
  .md_emit(c(report, ""), color = color)
  
  return(invisible(object))
}


#' @title Print method for `movedesign_optimized`
#'
#' @param x An object of class `movedesign_optimized`.
#' @param ... Passed to [summary.movedesign_optimized()], including
#'   `verbose`, `error_threshold`, `m`, `ci`, `plot` and `pal`.
#'
#' @method print movedesign_optimized
#' @export
print.movedesign_optimized <- function(x, ...) {
  
  summary(x, color = FALSE, ...)
  
  return(invisible(x))
}


#' @title Plot movedesign report outputs
#'
#' @description
#' S3 method for plotting a `movedesign_optimized` object.
#' Returns the precomputed ggplot stored in the object.
#'
#' @param x A `movedesign_optimized` object returned by
#'   `md_optimized()` or similar.
#' @param ... Unused
#'
#' @export
plot.movedesign_optimized <- function(x, ...) {
  
  if (is.null(x$plot)) {
    stop("No plot stored in this `movedesign_optimized` object.")
  }
  
  return(x$plot)
}


#' Summary method for `movedesign_report` objects
#'
#' @param object An object of class `movedesign_report`
#' @param color Logical. Emit ANSI styling. The print method calls
#'   this with `FALSE`.
#' @param ... Additional arguments
#' @export
summary.movedesign_report <- function(object, color = TRUE, ...) {
  
  .map_target <- function(target) {
    switch(target,
           hr = "Home range estimation",
           ctsd = "Movement speed estimation",
           target)
  }
  
  ranking <- object$ranking
  joint_winners <- object$winners
  
  has_groups <- object$info$grouped
  set_targets <- unique(joint_winners$type)
  
  lines <- c("", .md_hdr("Design comparison for", 3L))
  
  if (nrow(joint_winners) == 0) {
    
    lines <- c(lines, .msg(
      "   No designs achieved rank 1 for any target.", "warning"))
    
    .md_emit(c(lines, ""), color = color)
    return(invisible(object))
  }
  
  for (target in set_targets) {
    
    lines <- c(lines, crayon::bold(paste0(
      strrep("\u2500", 8L), " ", .map_target(target))))
    
    # Joint winners for this target:
    
    jw_rows <- joint_winners[
      joint_winners$type == target, , drop = FALSE]
    
    # When every design ties, no single one can be recommended:
    
    if (nrow(jw_rows) > 1 &&
        nrow(jw_rows) == length(unique(ranking$design_id))) {
      
      lines <- c(
        lines,
        crayon::bold(paste("     Multiple designs are",
                           crayon::yellow("equally optimal"),
                           "for this target;")),
        paste0("     No single design outperforms the others",
               " across all groups."),
        "")
      next
    }
    
    for (winner in seq_len(nrow(jw_rows))) {
      
      jw <- jw_rows[winner, , drop = FALSE]
      d_id <- jw$design_id
      
      rank_rows <- ranking[ranking$design_id == d_id &
                             ranking$type == target &
                             ranking$rank == 1L, , drop = FALSE]
      
      if ((nrow(rank_rows) > 1 && !has_groups) ||
          (nrow(rank_rows) > 2 && has_groups)) {
        lines <- c(lines, .md_ln(
          "Best study design",
          paste0("multiple designs are ",
                 .msg("equally optimal", "danger"), "."),
          width = 20L))
      } else {
        lines <- c(lines, .md_ln(
          "Best study design", crayon::yellow(d_id),
          width = 20L))
      }
      
      if (has_groups && "groups_won" %in% names(jw)) {
        lines <- c(lines, .md_ln(
          "Wins for groups", .msg(jw$groups_won, "success"),
          width = 20L))
      }
      
      lines <- c(
        lines,
        .md_sec("Parameters of best study design:", 70L))
      
      if (has_groups) {
        lines <- c(lines, .md_ln(
          "No. of individuals",
          paste0(crayon::yellow(unique(rank_rows$m)), " (",
                 crayon::yellow(
                   as.numeric(unique(rank_rows$m)) / 2),
                 " per group)"),
          width = 20L))
      } else {
        lines <- c(lines, .md_ln(
          "No. of individuals",
          .msg(unique(rank_rows$m), "success"),
          width = 20L))
      }
      
      lines <- c(
        lines,
        .md_ln("Sampling duration",
               paste(round(unique(rank_rows$dur), 1),
                     unique(rank_rows$dur_unit)),
               width = 20L),
        .md_ln("Sampling interval",
               paste(round(unique(rank_rows$dti), 1),
                     unique(rank_rows$dti_unit)),
               width = 20L),
        .md_sec("Estimator performance:", 70L))
      
      est_rows <- ranking[ranking$design_id == d_id &
                            ranking$type == target, , drop = FALSE]
      
      for (r in seq_len(nrow(est_rows))) {
        
        w <- est_rows[r, ]
        
        if (has_groups) {
          lines <- c(lines, paste0(
            "     ", crayon::yellow(paste("For group", w$group))))
        }
        
        if (is.na(w$error_lci) || is.na(w$error_uci)) {
          lines <- c(
            lines,
            .md_ln("Relative error",
                   .msg(.md_pct(w$error), "danger"), width = 20L),
            .md_ln("CI", .msg("N/A", "danger"), width = 20L))
        } else {
          lines <- c(
            lines,
            .md_ln("Relative error", .md_pct(w$error),
                   width = 20L),
            .md_ln("CI",
                   paste0("[", .md_pct(w$error_lci), ", ",
                          .md_pct(w$error_uci), "]"),
                   width = 20L))
        }
        
        reason <- if (is.na(w$overlaps_with_zero)) {
          "Absolute error minimized."
        } else if (w$overlaps_with_zero) {
          paste0("Absolute error ", .msg("minimized", "success"),
                 ", and CI overlaps with ",
                 .msg("0", "success"), ".")
        } else {
          paste0("Absolute error ", .msg("minimized", "success"),
                 ", and CI closest to 0.")
        }
        
        lines <- c(lines, .md_ln("Reason", reason, width = 20L))
      }
      
      lines <- c(lines, "")
    }
  }
  
  .md_emit(c(lines, ""), color = color)
  
  return(invisible(object))
}


#' Print method for `movedesign_report` objects
#'
#' @param x An object of class `movedesign_report`
#' @param ... Passed to [summary.movedesign_report()]
#' @export
print.movedesign_report <- function(x, ...) {
  
  summary(x, color = FALSE, ...)
  
  return(invisible(x))
}


#' @title CI threshold flags at maximum m
#' @noRd
.ci_flags <- function(dt_means, target, group_rows, threshold) {
  
  dt <- .keep_groups(dt_means, group_rows)
  dt <- dt[which(dt$type == target), , drop = FALSE]
  
  return(c(
    lci_within = all(dt$pred_lci >= -threshold),
    uci_within = all(dt$pred_uci <= threshold),
    overlaps_zero = all(dt$pred_lci <= 0 & dt$pred_uci >= 0)))
}


#' @title Additional criterion for compare
#' @noRd
.compare_passes <- function(rv, dt_meta, out_meta) {
  target <- rv$set_target
  if (is.null(out_meta)) return(FALSE)
  
  meta_all <- out_meta[["All"]][[target]]$meta
  meta_grp <- out_meta[["groups"]][[target]]
  if (is.null(meta_all) || is.null(meta_grp)) return(FALSE)
  
  tmp <- dt_meta[which(dt_meta$type == target), , drop = FALSE]
  if (nrow(tmp) == 0 || is.na(tmp$est[nrow(tmp)])) return(FALSE)
  
  cov_rows <- grep("CoV", rownames(meta_all))
  if (length(cov_rows) < 2) return(FALSE)
  cov <- meta_all[cov_rows[2], 2]
  if (!is.finite(cov)) return(FALSE)
  
  truth <- .get_ratios(rv$metaList_groups[[1]][[target]])
  return(isTRUE(dplyr::between(
    .get_ratios(meta_grp)$est,
    truth$lci,
    truth$uci)))
}


#' @title Summarize replicate errors at maximum m
#' @noRd
.summarize_replicates <- function(summary_dt) {
  
  summary_dt %>%
    dplyr::select(
      "type", "m", "group", "error", "error_lci", "error_uci") %>%
    dplyr::distinct() %>%
    dplyr::group_by(.data$type, .data$group) %>%
    dplyr::filter(.data$m == max(.data$m)) %>%
    dplyr::summarize(
      n = dplyr::n(),
      error_sd = stats::sd(.data$error, na.rm = TRUE),
      est = mean(.data$error, na.rm = TRUE),
      .groups = "drop") %>%
    dplyr::mutate(
      half = ifelse(
        .data$n > 1,
        stats::qt(0.975, df = pmax(.data$n - 1, 1)) *
          .data$error_sd / sqrt(.data$n),
        NA_real_),
      lci = .data$est - .data$half,
      uci = .data$est + .data$half) %>%
    dplyr::select("type", "group", "lci", "est", "uci")
}


#' @title Summarize true values by group
#' @noRd
.truth_summary <- function(rv, target) {
  fit <- if (rv$add_ind_var) rv$meanfitList else NULL
  groups <- if (rv$grouped) rv$groups[[2]] else NULL
  
  if (target == "hr") {
    out <- get_expected_area(
      sigma = rv$sigma,
      ind_var = rv$add_ind_var,
      fit = fit,
      grouped = rv$grouped,
      groups = groups,
      summarized = TRUE)
    return(lapply(out, function(x) x$area))
  }
  
  get_expected_speed(
    data = rv$simList,
    seed = rv$seedList,
    tau_p = rv$tau_p,
    tau_v = rv$tau_v,
    sigma = rv$sigma,
    ind_var = rv$add_ind_var,
    fit = fit,
    grouped = rv$grouped,
    groups = groups,
    summarized = TRUE)
}


#' @title Create meta-analysis estimate and error rows
#' @noRd
.meta_rows <- function(meta, type, group, truth) {
  
  nms <- rownames(meta)
  idx <- grep("mean", nms)[1]
  ci <- meta[idx, 1:3]
  unit <- extract_units(nms[idx])
  err <- .rel_error(ci, truth, unit)
  
  return(list(
    est = data.frame(
      type = type, group = group,
      lci = ci[[1]], est = ci[[2]], uci = ci[[3]],
      unit = unit),
    err = data.frame(
      type = type, group = group,
      lci = err[[1]], est = err[[2]], uci = err[[3]])))
}


#' @title Create home-range estimates and errors
#' @noRd
.hr_outputs <- function(rv, simList, seedList, simfitList, groups) {
  
  truthList <- get_expected_area(
    data = simList,
    seed = seedList,
    sigma = rv$sigma,
    ind_var = rv$add_ind_var,
    fit = if (rv$add_ind_var) rv$meanfitList else NULL,
    grouped = rv$grouped,
    groups = groups)
  
  rows <- lapply(seq_along(rv$akdeList), function(i) {
    
    seed <- seedList[[i]]
    akde <- rv$akdeList[[i]]
    group <- .group_of(names(simList)[[i]], groups)
    
    dof <- .safe_extract_dof(simfitList[[i]], "area")
    smry <- if (is.null(akde)) NULL else
      tryCatch(summary(akde), error = function(e) NULL)
    
    invalid <- is.null(smry) ||
      length(smry) == 0 ||
      isTRUE(any(smry[[1]] == 0)) ||
      length(dof) != 1 ||
      !is.finite(dof) ||
      dof < 0.001
    
    if (invalid) {
      est <- .na_est_row(seed)
      err <- .na_err_row(seed)
    } else {
      nms <- rownames(smry$CI)
      idx <- grep("^area", nms)[1]
      unit <- extract_units(nms[idx])
      ci <- smry$CI[idx, 1:3]
      truth <- truthList[[as.character(seed)]]$area
      est <- .est_row(seed, ci, unit)
      err <- .err_row(seed, .rel_error(ci, truth, unit))
    }
    
    pars <- .get_ind_pars(rv, group, seed)
    tbl <- .build_tbl(
      target = "hr",
      group = if (rv$grouped) group else NA,
      data = simList[[i]],
      seed = seed,
      obj = akde,
      tau_p = pars$tau_p,
      tau_v = pars$tau_v,
      sigma = pars$sigma,
      area = est,
      area_error = err)
    
    list(est = est, err = err, tbl = tbl)
  })
  
  return(.bind_parts(rows))
}


#' @title Create speed and distance estimates and errors
#' @noRd
.ctsd_outputs <- function(rv, simList, seedList, groups) {
  
  truthList <- get_expected_speed(
    data = simList,
    seed = seedList,
    tau_p = rv$tau_p,
    tau_v = rv$tau_v,
    sigma = rv$sigma,
    ind_var = rv$add_ind_var,
    fit = if (rv$add_ind_var) rv$meanfitList else NULL,
    grouped = rv$grouped,
    groups = groups)
  
  dur_days <- ("days" %#% rv$dur$value) %#% rv$dur$unit
  
  rows <- lapply(seq_along(rv$ctsdList), function(i) {
    
    seed <- seedList[[i]]
    nm <- names(simList)[[i]]
    obj <- rv$ctsdList[[i]]
    group <- .group_of(nm, groups)
    
    speed_est <- dist_est <- .na_est_row(seed)
    speed_err <- dist_err <- .na_err_row(seed)
    
    ci_mat <- if (is.null(obj)) NULL else
      if ("CI" %in% names(obj)) obj$CI else obj
    
    if (!is.null(ci_mat) && !is.infinite(ci_mat[1, "est"])) {
      nms <- rownames(ci_mat)
      unit <- extract_units(nms[grep("speed", nms)][1])
      ci <- ci_mat[1, 1:3]
      truth <- truthList[[as.character(seed)]]
      
      speed_est <- .est_row(seed, ci, unit)
      speed_err <- .err_row(seed, .rel_error(ci, truth, unit))
      
      if (!is.na(ci[[2]])) {
        truefit <- stats::setNames(
          list(get_true_fit(
            rv, group = if (rv$grouped) group else "All",
            seed = as.integer(nm))), nm)
        
        path <- estimate_trajectory(
          data = simList[i],
          fit = truefit,
          groups = groups,
          dur = rv$dur,
          tau_v = rv$tau_v,
          seed = seedList[i])[[1]]
        
        if (!is.null(path)) {
          dist_ci <- ("kilometers/day" %#% ci %#% unit) * dur_days
          dist_truth <- "kilometers" %#% sum(path$dist, na.rm = TRUE)
          dist_est <- .est_row(seed, dist_ci, "kilometers")
          dist_err <- .err_row(seed, .rel_error(dist_ci, dist_truth))
        }
      }
    }
    
    pars <- .get_ind_pars(rv, group, seed)
    tbl <- .build_tbl(
      target = "ctsd",
      group = if (rv$grouped) group else NA,
      data = simList[[i]],
      seed = seed,
      obj = obj,
      tau_p = pars$tau_p,
      tau_v = pars$tau_v,
      sigma = pars$sigma,
      speed = speed_est,
      speed_error = speed_err,
      distance = dist_est,
      distance_error = dist_err)
    
    list(
      speed_est = speed_est,
      speed_err = speed_err,
      dist_est = dist_est,
      dist_err = dist_err,
      tbl = tbl)
  })
  
  return(.bind_parts(rows))
}


#' @title Diagnostics for one target at one population sample size
#'
#' @param x Numeric vector of relative errors, one per replicate
#' @param error_threshold Maximum absolute error allowed
#' @param precision_width Maximum width of the spread across
#'   replicates. Reported, not part of the sufficiency criterion
#' @param conf Confidence level for every interval computed here
#'   All are two-sided.
#' @param n_min Minimum replicates for the diagnostics to be
#'   computed at all
#' @param spread `"sd"` or `"quantile"`.
#' @param m Population sample size these errors were computed at
#' @param n_boot Bootstrap draws for the interval on the spread
#'   width when `spread = "quantile"`
#' @param boot_seed Seed for that bootstrap. The caller's random
#'   stream is restored afterwards
#'
#' @return A one-row data frame.
#' @noRd
.md_diagnostics <- function(x,
                            error_threshold = 0.05,
                            precision_width = 0.10,
                            conf = 0.95,
                            n_min = 5,
                            spread = c("sd", "quantile"),
                            m = NA_real_,
                            n_boot = 2000L,
                            boot_seed = 1L) {
  
  spread <- match.arg(spread)
  
  p_lo <- (1 - conf) / 2
  p_hi <- 1 - p_lo
  
  x <- x[is.finite(x)]
  n <- length(x)
  has_enough_reps <- n >= n_min
  
  .empty <- data.frame(
    m = m,
    error_threshold = error_threshold,
    precision_width = precision_width,
    n_reps = 0L,
    has_enough_reps = FALSE,
    err_mean = NA_real_,
    err_sd = NA_real_,
    err_min = NA_real_,
    err_max = NA_real_,
    err_lci = NA_real_,
    err_uci = NA_real_,
    err_width = NA_real_,
    width_lci = NA_real_,
    width_uci = NA_real_,
    mc_se = NA_real_,
    accuracy = NA_real_,
    accuracy_lci = NA_real_,
    accuracy_uci = NA_real_,
    n_within = 0L,
    is_accurate = FALSE,
    is_borderline = FALSE,
    is_precise = FALSE,
    is_precise_borderline = FALSE,
    covers = FALSE,
    reach_lo = NA_real_,
    reach_hi = NA_real_,
    band_inflation = NA_real_,
    is_stable = FALSE,
    n_band = NA_integer_,
    has_converged = FALSE,
    stringsAsFactors = FALSE)
  
  if (n == 0L) return(.empty)
  
  err_mean <- mean(x)
  err_sd <- if (n > 1L) stats::sd(x) else NA_real_
  err_min <- min(x)
  err_max <- max(x)
  
  # Spread across replicates:
  
  .band <- function(z) {
    
    n_z <- length(z)
    if (n_z < 2L) return(c(mean(z), mean(z)))
    
    if (identical(spread, "sd")) {
      mu <- mean(z)
      s <- stats::sd(z)
      half <- stats::qt(p_hi, df = n_z - 1L) *
        s * sqrt(1 + 1 / n_z)
      return(c(mu - half, mu + half))
    }
    
    return(stats::quantile(z, c(p_lo, p_hi), names = FALSE))
  }
  
  band <- .band(x)
  err_lci <- band[1]
  err_uci <- band[2]
  err_width <- err_uci - err_lci
  
  width_lci <- width_uci <- NA_real_
  
  if (n > 2L && is.finite(err_width)) {
    
    if (identical(spread, "sd")) {
      
      width_lci <- err_width *
        sqrt((n - 1L) / stats::qchisq(p_hi, df = n - 1L))
      width_uci <- err_width *
        sqrt((n - 1L) / stats::qchisq(p_lo, df = n - 1L))
      
    } else {
      
      has_seed <- exists(".Random.seed", envir = globalenv())
      old_seed <- if (has_seed) {
        get(".Random.seed", envir = globalenv())
      } else {
        NULL
      }
      
      set.seed(boot_seed)
      
      w <- vapply(seq_len(n_boot), function(b) {
        z <- x[sample.int(n, n, replace = TRUE)]
        q <- stats::quantile(z, c(p_lo, p_hi), names = FALSE)
        return(q[2] - q[1])
      }, numeric(1))
      
      if (has_seed) {
        assign(".Random.seed", old_seed, envir = globalenv())
      } else {
        rm(".Random.seed", envir = globalenv())
      }
      
      width_lci <- stats::quantile(w, p_lo, names = FALSE)
      width_uci <- stats::quantile(w, p_hi, names = FALSE)
    }
  }
  
  # Monte Carlo error:
  
  mc_se <- if (n > 1L) err_sd / sqrt(n) else NA_real_
  tq <- if (n > 1L) stats::qt(p_hi, df = n - 1L) else NA_real_
  
  accuracy <- err_mean
  accuracy_lci <- err_mean - tq * mc_se
  accuracy_uci <- err_mean + tq * mc_se
  
  n_within <- sum(abs(x) <= error_threshold)
  
  has_ci <- is.finite(accuracy_lci) && is.finite(accuracy_uci)
  
  inside <- has_ci &&
    accuracy_lci >= -error_threshold &&
    accuracy_uci <= error_threshold
  
  overlaps <- has_ci &&
    accuracy_uci >= -error_threshold &&
    accuracy_lci <= error_threshold
  
  is_accurate <- inside
  is_borderline <- overlaps && !inside
  
  has_width_ci <- is.finite(width_lci) && is.finite(width_uci)
  
  is_precise <- has_width_ci && width_uci <= precision_width
  is_precise_borderline <- has_width_ci &&
    width_lci <= precision_width &&
    width_uci > precision_width
  
  covers <- is.finite(err_lci) && is.finite(err_uci) &&
    abs(err_lci) <= error_threshold &&
    abs(err_uci) <= error_threshold
  
  .reach <- function(k) {
    
    if (!is.finite(err_sd) || !is.finite(err_mean) || k < 2L) {
      return(c(NA_real_, NA_real_))
    }
    
    z <- stats::qnorm(p_hi)
    f <- stats::qt(p_hi, df = k - 1L) * sqrt(1 + 1 / k)
    
    return(c(
      abs(err_mean) + z * err_sd,
      abs(err_mean) + f * err_sd))
  }
  
  .stable_at <- function(k) {
    
    r <- .reach(k)
    if (any(!is.finite(r))) return(FALSE)
    
    return(isTRUE((r[1] <= error_threshold) ==
                    (r[2] <= error_threshold)))
  }
  
  is_stable <- .stable_at(n)
  
  reach <- .reach(n)
  reach_lo <- reach[1]
  reach_hi <- reach[2]
  
  band_inflation <- if (n > 1L) {
    stats::qt(p_hi, df = n - 1L) * sqrt(1 + 1 / n) /
      stats::qnorm(p_hi)
  } else {
    NA_real_
  }
  
  n_band <- NA_integer_
  
  if (!is_stable && is.finite(err_sd) && err_sd > 0) {
    k <- max(n, 2L)
    while (k < 1000L && !.stable_at(k)) k <- k + 1L
    if (.stable_at(k)) n_band <- as.integer(k)
  }
  
  has_converged <- is_accurate && is_precise
  
  return(data.frame(
    m = m,
    error_threshold = error_threshold,
    precision_width = precision_width,
    n_reps = n,
    has_enough_reps = has_enough_reps,
    err_mean = err_mean,
    err_sd = err_sd,
    err_min = err_min,
    err_max = err_max,
    err_lci = err_lci,
    err_uci = err_uci,
    err_width = err_width,
    width_lci = width_lci,
    width_uci = width_uci,
    mc_se = mc_se,
    accuracy = accuracy,
    accuracy_lci = accuracy_lci,
    accuracy_uci = accuracy_uci,
    n_within = n_within,
    is_accurate = is_accurate,
    is_borderline = is_borderline,
    is_precise = is_precise,
    is_precise_borderline = is_precise_borderline,
    covers = covers,
    reach_lo = reach_lo,
    reach_hi = reach_hi,
    band_inflation = band_inflation,
    is_stable = is_stable,
    n_band = n_band,
    has_converged = has_converged,
    stringsAsFactors = FALSE))
}


#' @title Single verdict from one row of diagnostics
#' @noRd
.md_verdict <- function(diag) {
  
  if (is.null(diag) || !length(diag)) return("unknown")
  
  if (is.data.frame(diag)) {
    if (!nrow(diag)) return("unknown")
    diag <- as.list(diag[1, ])
  }
  
  if (!isTRUE(diag$has_enough_reps))
    return("unknown")
  
  if (!isTRUE(diag$is_stable))
    return("unstable")
  
  if (!isTRUE(diag$covers)) {
    
    et <- diag$error_threshold
    if (is.null(et) || !is.finite(et)) et <- 0.05
    
    offset <- abs(diag$err_mean)
    
    if (is.finite(offset) && offset > et)
      return("inaccurate")
    
    if (!isTRUE(diag$is_precise) &&
        !isTRUE(diag$is_precise_borderline))
      return("imprecise")
    
    return("uncovered")
  }
  
  if (isTRUE(diag$is_precise_borderline))
    return("imprecise_borderline")
  
  return("sufficient")
}


#' @title Running Monte Carlo behavior across replicate counts
#'
#' @description
#' Averaged over random orderings, so the curve reflects the
#' number of replicates rather than the order they arrived in.
#' Also returns the proportion of orderings in which the verdict
#' is settled, used when the verdict is not yet reliable.
#'
#' @noRd
.md_mc_curve <- function(x,
                         error_threshold = 0.05,
                         conf = 0.95,
                         n_perm = 200L,
                         .seed = NULL) {
  
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 2L) return(NULL)
  
  if (!is.null(.seed)) set.seed(.seed)
  
  k <- seq_len(n)
  tq <- stats::qt(1 - (1 - conf) / 2, df = pmax(k - 1L, 1L))
  
  mat_mean <- matrix(NA_real_, nrow = n, ncol = n_perm)
  mat_se <- matrix(NA_real_, nrow = n, ncol = n_perm)
  mat_set <- matrix(NA, nrow = n, ncol = n_perm)
  
  for (j in seq_len(n_perm)) {
    
    xs <- sample(x)
    cm <- cumsum(xs) / k
    cv <- (cumsum(xs^2) - k * cm^2) / pmax(k - 1L, 1L)
    cv[1L] <- NA_real_
    se <- sqrt(pmax(cv, 0) / k)
    
    lci <- cm - tq * se
    uci <- cm + tq * se
    
    inside <- lci >= -error_threshold & uci <= error_threshold
    outside <- lci > error_threshold | uci < -error_threshold
    
    mat_mean[, j] <- cm
    mat_se[, j] <- se
    mat_set[, j] <- is.finite(se) & (inside | outside)
  }
  
  return(data.frame(
    n_reps = k,
    err_mean = rowMeans(mat_mean),
    mc_se = rowMeans(mat_se, na.rm = TRUE),
    p_settled = rowMeans(mat_set, na.rm = TRUE)))
}


#' @title Plot study design diagnostics
#'
#' @description
#' Three panels, one per criterion.
#'
#' * **Accuracy**: replicate errors against the error threshold,
#'   with the mean replicate error marked. Accuracy is tested on
#'   that mean, so the replicates themselves are drawn neutrally.
#' * **Precision**: the spread a single study faces, with the
#'   replicates colored by whether they fell inside the
#'   threshold (coverage).
#' * **Tags needed**: the width of that spread against the number
#'   of tags, with the allowed width and the projected
#'   requirement. The spread of a population mean scales as
#'   `1 / sqrt(m)`, so the dashed curve extrapolates from the
#'   largest sample size available.
#'
#' @param data Data frame of replicate-level errors, with columns
#'   `type`, `group`, `m`, `error` and the x-axis variable.
#' @param diag Diagnostics table from [md_check()], one row per
#'   `type` by `group`.
#' @param error_threshold Maximum absolute error allowed.
#' @param precision_width Maximum width of the spread across
#'   replicates.
#' @param spread `"sd"` or `"quantile"`, matching the measure used
#'   to build `diag`.
#' @param x_axis X-axis variable for the first two panels:
#'   `"replicate"` or `"sample"`.
#' @param pal Length-2 character vector: criterion met, criterion
#'   not met.
#'
#' @return A `patchwork` object.
#'
#' @importFrom dplyr %>%
#' @noRd
.md_diagnostics_plot <- function(data,
                                 diag,
                                 error_threshold,
                                 precision_width,
                                 spread = c("sd", "quantile"),
                                 x_axis = c("replicate", "sample"),
                                 pal = c("#007d80", "#A12C3B")) {
  
  spread <- match.arg(spread)
  x_axis <- match.arg(x_axis)
  
  .is_scalar <- function(z) {
    is.numeric(z) && length(z) == 1L && is.finite(z)
  }
  
  stopifnot(
    is.data.frame(data),
    is.data.frame(diag),
    nrow(diag) > 0,
    x_axis %in% names(data),
    all(c("type", "group", "m", "error") %in% names(data)),
    .is_scalar(error_threshold) && error_threshold > 0,
    .is_scalar(precision_width) && precision_width > 0)
  
  col_met <- pal[1]
  col_unmet <- pal[2]
  
  band_pal <- c(within = col_met,
                outside = col_unmet,
                insufficient = "grey55")
  
  has_groups <- length(unique(as.character(diag$group))) > 1L ||
    !identical(unique(as.character(diag$group)), "All")
  
  .type_f <- function(df) {
    df$type_f <- factor(df$type, levels = c("hr", "ctsd"))
    return(df)
  }
  
  .facet <- function() {
    if (has_groups) {
      ggplot2::facet_grid(
        rows = ggplot2::vars(.data$type_f),
        cols = ggplot2::vars(.data$group),
        labeller = ggplot2::labeller(
          type_f = c(
            "hr" = "Home range",
            "ctsd" = "Speed \u0026 distance")))
    } else {
      ggplot2::facet_wrap(
        . ~ .data$type_f,
        labeller = ggplot2::labeller(
          type_f = c(
            "hr" = "Home range estimation",
            "ctsd" = "Speed \u0026 distance estimation")))
    }
  }
  
  .threshold_layers <- function() {
    list(
      ggplot2::annotate(
        "rect",
        xmin = -Inf, xmax = Inf,
        ymin = -error_threshold, ymax = error_threshold,
        fill = "grey70", alpha = 0.18),
      ggplot2::geom_hline(
        yintercept = c(-error_threshold, error_threshold),
        color = "grey45",
        linetype = "dashed",
        linewidth = 0.5))
  }
  
  .base_theme <- function() {
    ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(
          fill = "#FFFFFF", color = NA),
        panel.background = ggplot2::element_rect(
          fill = "#F7F7F5", color = NA),
        panel.spacing = ggplot2::unit(0.6, "cm"),
        panel.grid.major.y = ggplot2::element_line(
          color = "#E8E8E8", linewidth = 0.35),
        panel.grid.major.x = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank(),
        axis.title = ggplot2::element_text(size = 10),
        axis.text = ggplot2::element_text(
          color = "grey40", size = 8),
        axis.ticks = ggplot2::element_line(
          color = "grey80", linewidth = 0.3),
        strip.text = ggplot2::element_text(
          color = "grey20", size = 11, face = "bold",
          margin = ggplot2::margin(b = 4)),
        strip.background = ggplot2::element_rect(
          color = NA, fill = NA),
        strip.clip = "off",
        plot.title = ggplot2::element_text(
          face = "bold", size = 13,
          margin = ggplot2::margin(b = 2)),
        plot.subtitle = ggplot2::element_text(
          color = "grey45", size = 9,
          margin = ggplot2::margin(b = 8)),
        legend.position = "none")
  }
  
  m_at <- diag$m[1]
  
  diag_plot <- .type_f(diag)
  
  diag_plot$col_accuracy <- ifelse(
    abs(diag_plot$err_mean) <= error_threshold,
    "within", "outside")
  diag_plot$col_precision <- ifelse(
    diag_plot$is_precise, "within", "outside")
  
  diag_plot$lab_coverage <- sprintf(
    "%d of %d replicates within \u00B1%.0f%%",
    diag_plot$n_within, diag_plot$n_reps,
    error_threshold * 100)
  
  dt_points <- data %>%
    dplyr::filter(is.finite(.data$error)) %>%
    dplyr::filter(.data$m == m_at) %>%
    dplyr::semi_join(diag, by = c("type", "group")) %>%
    dplyr::left_join(
      dplyr::select(diag, "type", "group", "err_mean"),
      by = c("type", "group")) %>%
    dplyr::mutate(
      band = dplyr::case_when(
        abs(.data$error) <= error_threshold ~ "within",
        TRUE ~ "outside")) %>%
    .type_f()
  
  if (!nrow(dt_points)) {
    stop("No finite relative errors to plot.", call. = FALSE)
  }
  
  x_sym <- rlang::sym(x_axis)
  
  y_rng <- range(
    c(dt_points$error,
      diag$err_lci, diag$err_uci,
      -error_threshold, error_threshold),
    na.rm = TRUE)
  
  ## Accuracy: ------------------------------------------------------------
  
  p_accuracy <- ggplot2::ggplot(
    dt_points,
    ggplot2::aes(x = !!x_sym, y = .data$error)) +
    
    .threshold_layers() +
    
    ggplot2::geom_hline(
      yintercept = 0,
      color = "grey25",
      linewidth = 0.35,
      alpha = 0.6) +
    
    ggplot2::geom_segment(
      ggplot2::aes(xend = !!x_sym, yend = .data$err_mean),
      color = "grey55", linewidth = 0.4, alpha = 0.55) +
    
    ggplot2::geom_point(color = "grey45", size = 1.8) +
    
    ggplot2::geom_hline(
      data = diag_plot,
      ggplot2::aes(yintercept = .data$err_mean,
                   color = .data$col_accuracy),
      linewidth = 0.7,
      show.legend = FALSE) +
    
    .facet() +
    
    ggplot2::scale_color_manual(
      values = band_pal, guide = "none") +
    ggplot2::scale_y_continuous(labels = scales::percent) +
    ggplot2::scale_x_continuous(
      breaks = scales::breaks_pretty(),
      expand = ggplot2::expansion(mult = 0.08)) +
    ggplot2::coord_cartesian(ylim = y_rng) +
    
    ggplot2::labs(
      title = "Accuracy",
      subtitle = sprintf(
        paste("Mean relative error across replicates within",
              "\u00B1%.1f%%"),
        error_threshold * 100),
      x = paste0("Draw (", x_axis, ")"),
      y = "Relative error") +
    
    .base_theme()
  
  ## Precision: -----------------------------------------------------------
  
  txt_spread <- if (identical(spread, "sd")) {
    "mean \u00B1 1.96 SD"
  } else {
    "central 95%"
  }
  
  p_precision <- ggplot2::ggplot(
    dt_points,
    ggplot2::aes(x = !!x_sym, y = .data$error)) +
    
    .threshold_layers() +
    
    ggplot2::geom_rect(
      data = diag_plot,
      ggplot2::aes(xmin = -Inf, xmax = Inf,
                   ymin = .data$err_lci,
                   ymax = .data$err_uci,
                   fill = .data$col_precision),
      inherit.aes = FALSE,
      alpha = 0.12) +
    
    ggplot2::geom_hline(
      data = diag_plot,
      ggplot2::aes(yintercept = .data$err_lci,
                   color = .data$col_precision),
      linetype = "dotted",
      linewidth = 0.6,
      show.legend = FALSE) +
    ggplot2::geom_hline(
      data = diag_plot,
      ggplot2::aes(yintercept = .data$err_uci,
                   color = .data$col_precision),
      linetype = "dotted",
      linewidth = 0.6,
      show.legend = FALSE) +
    
    ggplot2::geom_point(
      ggplot2::aes(color = .data$band),
      size = 1.8, show.legend = FALSE) +
    
    ggplot2::geom_text(
      data = diag_plot,
      ggplot2::aes(x = -Inf, y = Inf,
                   label = .data$lab_coverage),
      inherit.aes = FALSE,
      hjust = -0.05, vjust = 1.6,
      size = 3, color = "grey35") +
    
    .facet() +
    
    ggplot2::scale_color_manual(
      values = band_pal, guide = "none") +
    ggplot2::scale_fill_manual(
      values = band_pal, guide = "none") +
    ggplot2::scale_y_continuous(labels = scales::percent) +
    ggplot2::scale_x_continuous(
      breaks = scales::breaks_pretty(),
      expand = ggplot2::expansion(mult = 0.08)) +
    ggplot2::coord_cartesian(ylim = y_rng) +
    
    ggplot2::labs(
      title = "Precision",
      subtitle = sprintf(
        paste("Spread across replicates (%s) no wider than",
              "%.1f%%"),
        txt_spread,
        precision_width * 100),
      x = paste0("Draw (", x_axis, ")"),
      y = "Relative error") +
    
    .base_theme()
  
  ## Tags needed: ---------------------------------------------------------
  
  spread_m <- data %>%
    dplyr::filter(is.finite(.data$error)) %>%
    dplyr::semi_join(diag, by = c("type", "group")) %>%
    dplyr::group_by(.data$type, .data$group, .data$m) %>%
    dplyr::summarize(
      n_reps = dplyr::n(),
      err_mean = mean(.data$error),
      err_sd = stats::sd(.data$error),
      q05 = stats::quantile(.data$error, 0.025, names = FALSE),
      q95 = stats::quantile(.data$error, 0.975, names = FALSE),
      .groups = "drop") %>%
    dplyr::mutate(
      err_lci = if (identical(spread, "sd")) {
        .data$err_mean - 1.96 * .data$err_sd
      } else {
        .data$q05
      },
      err_uci = if (identical(spread, "sd")) {
        .data$err_mean + 1.96 * .data$err_sd
      } else {
        .data$q95
      },
      err_width = .data$err_uci - .data$err_lci) %>%
    dplyr::filter(is.finite(.data$err_width)) %>%
    dplyr::mutate(
      status = dplyr::case_when(
        .data$n_reps < 5L ~ "insufficient",
        .data$err_width <= precision_width ~ "within",
        TRUE ~ "outside")) %>%
    .type_f()
  
  proj <- NULL
  
  if (nrow(spread_m)) {
    
    proj <- do.call(rbind, lapply(
      split(spread_m, list(spread_m$type, spread_m$group),
            drop = TRUE),
      function(df) {
        
        df <- df[order(df$m), , drop = FALSE]
        m0 <- df$m[nrow(df)]
        w0 <- df$err_width[nrow(df)]
        
        if (!is.finite(m0) || !is.finite(w0) || m0 <= 0) {
          return(NULL)
        }
        
        hit <- diag$type == df$type[1] &
          diag$group == df$group[1]
        
        m_req <- diag$m_needed[hit]
        m_req <- if (length(m_req) &&
                     isTRUE(diag$is_accurate[hit][1])) {
          m_req[1]
        } else {
          NA_integer_
        }
        
        p_fit <- diag$exponent[hit]
        p_fit <- if (length(p_fit) && is.finite(p_fit[1])) {
          p_fit[1]
        } else {
          0.5
        }
        
        m_hi <- max(m0 * 3, 2 * m0)
        if (isTRUE(is.finite(m_req))) {
          m_hi <- max(m_hi, m_req * 1.3)
        }
        
        k <- seq.int(m0, ceiling(m_hi))
        
        data.frame(
          type = df$type[1],
          group = df$group[1],
          m = k,
          err_width = w0 * (m0 / k)^p_fit,
          m_needed = m_req,
          stringsAsFactors = FALSE)
        
      }))
    
    if (!is.null(proj) && nrow(proj)) proj <- .type_f(proj)
  }
  
  vline_m <- NULL
  if (!is.null(proj) && nrow(proj)) {
    vline_m <- proj %>%
      dplyr::filter(is.finite(.data$m_needed)) %>%
      dplyr::distinct(
        .data$type, .data$group, .data$type_f, .data$m_needed)
  }
  
  p_tags <- ggplot2::ggplot(
    spread_m,
    ggplot2::aes(x = .data$m, y = .data$err_width)) +
    
    ggplot2::geom_hline(
      yintercept = precision_width,
      color = "grey45",
      linetype = "dashed",
      linewidth = 0.5) +
    
    { if (!is.null(vline_m) && nrow(vline_m))
      ggplot2::geom_vline(
        data = vline_m,
        ggplot2::aes(xintercept = .data$m_needed),
        color = col_unmet,
        linewidth = 0.6,
        inherit.aes = FALSE) } +
    
    { if (!is.null(proj) && nrow(proj))
      ggplot2::geom_line(
        data = proj,
        ggplot2::aes(x = .data$m, y = .data$err_width),
        color = "grey45",
        linetype = "22",
        linewidth = 0.5,
        inherit.aes = FALSE) } +
    
    { if (nrow(spread_m) > 1L)
      ggplot2::geom_line(
        color = "grey60", linewidth = 0.4) } +
    
    ggplot2::geom_point(
      ggplot2::aes(color = .data$status),
      size = 2.2,
      show.legend = FALSE) +
    
    .facet() +
    
    ggplot2::scale_color_manual(
      values = band_pal, guide = "none") +
    ggplot2::scale_y_continuous(labels = scales::percent) +
    ggplot2::scale_x_continuous(
      breaks = scales::breaks_pretty()) +
    
    ggplot2::labs(
      title = "Tags needed",
      subtitle = sprintf(
        paste("Width of the spread against tag count, against",
              "%.1f%%;\ndashed: projected as 1/\u221Am"),
        precision_width * 100),
      x = "Tags (individuals)",
      y = "Spread width") +
    
    .base_theme()
  
  return(
    patchwork::wrap_plots(
      list(p_accuracy, p_precision, p_tags), nrow = 1) +
      patchwork::plot_annotation(
        title = "Study design diagnostics",
        subtitle = sprintf(
          "Evaluated for: %s tag%s",
          format(m_at, big.mark = ","),
          ifelse(m_at == 1, "", "s")),
        theme = ggplot2::theme(
          plot.title = ggplot2::element_text(
            face = "bold", size = 16),
          plot.subtitle = ggplot2::element_text(
            color = "grey45", size = 10))))
}


#' @title Validate group specification
#' @noRd
.md_check_groups <- function(groups, data_names) {
  
  if (!is.list(groups)) {
    stop("`groups` must be a named list with two groups.",
         call. = FALSE)
  }
  
  group_names <- names(groups)
  
  if (is.null(group_names) || any(group_names == "")) {
    stop("All groups must be named in `groups`.", call. = FALSE)
  }
  
  if (length(groups) != 2L) {
    stop(sprintf(
      paste("`groups` must contain exactly two groups;",
            "%d were supplied (%s)."),
      length(groups), paste(group_names, collapse = ", ")),
      call. = FALSE)
  }
  
  for (g in group_names) {
    
    if (length(groups[[g]]) == 0L) {
      stop(sprintf(
        "Group '%s' must contain at least one individual.", g),
        call. = FALSE)
    }
    
    absent <- setdiff(groups[[g]], data_names)
    
    if (length(absent) > 0L) {
      stop(sprintf(
        paste("Group '%s' contains individuals not present in",
              "`data`: %s"),
        g, paste(absent, collapse = ", ")), call. = FALSE)
    }
  }
  
  shared <- intersect(groups[[1]], groups[[2]])
  
  if (length(shared) > 0L) {
    stop(sprintf(
      "An individual cannot belong to both groups: %s",
      paste(shared, collapse = ", ")), call. = FALSE)
  }
  
  labels <- stats::setNames(group_names, c("A", "B"))
  names(groups) <- c("A", "B")
  
  return(list(groups = groups, labels = labels))
}


#' @title Warn on arguments removed by the diagnostics rewrite
#' @noRd
.md_defunct_args <- function(dots, fn) {
  
  gone <- c(
    tol = paste(
      "Monte Carlo error is no longer a criterion; precision is",
      "judged against `precision_width` in `md_check()`."),
    n_converge = paste(
      "renamed to `n_min`, and set in `md_check()`."))
  
  hit <- intersect(names(dots), names(gone))
  if (length(hit) == 0L) return(character(0))
  
  for (a in hit) {
    warning(sprintf("`%s` is defunct in `%s()`: %s",
                    a, fn, gone[[a]]), call. = FALSE)
  }
  
  return(hit)
}


#' @title Replicate target for one extension of a run
#'
#' @description
#' The count at which the gate would close, computed once from the
#' replicates already in hand.
#'
#' Computing it once and running to it is a fixed-sample
#' procedure. Re-checking the gate after every replicate and
#' stopping at the first agreement is optional stopping: the
#' estimates are noisy, so the run halts on a favourable
#' fluctuation and designs clear the threshold more often than
#' they should. The bias is largest where it matters most, when
#' the range reaches close to the threshold. So the caller
#' extends a run at most once, and reports the verdict from the
#' completed run whatever it says.
#'
#' @param diag A diagnostics table from `.md_diagnostics()`, one
#'   row per target and group.
#' @param n_reps Replicates already run.
#' @param n_max Largest total this will ask for.
#'
#' @return A list with `target` (total replicates to reach, or
#'   `NA_integer_`), `more` (how many to add, `0L` when none) and
#'   `reason`, a sentence for the caller to print.
#' @noRd
.md_auto_target <- function(diag, n_reps, n_max = 200L) {
  
  .out <- function(target, more, reason) {
    return(list(target = target, more = more, reason = reason))
  }
  
  if (is.null(diag) || !nrow(diag)) {
    return(.out(NA_integer_, 0L, "No diagnostics to read."))
  }
  
  if (all(diag$is_stable)) {
    return(.out(NA_integer_, 0L, paste(
      n_reps, "replicates already settle the verdict.")))
  }
  
  # The largest count any target needs, since one unsettled
  # target leaves the run as a whole unsettled.
  
  need <- suppressWarnings(max(diag$n_band, na.rm = TRUE))
  
  if (!is.finite(need)) {
    return(.out(NA_integer_, 0L, paste(
      "No replicate count settles this design: the range",
      "reaches the threshold even once the mean and the SD",
      "stop being estimates.\n  Change the tags or the",
      "sampling schedule instead.")))
  }
  
  if (need > n_max) {
    return(.out(NA_integer_, 0L, sprintf(
      paste("Settling the verdict would take %d replicates,",
            "beyond the %d allowed here."),
      need, n_max)))
  }
  
  more <- as.integer(max(need - n_reps, 0L))
  
  if (more == 0L) {
    return(.out(as.integer(need), 0L, paste(
      n_reps, "replicates already settle the verdict.")))
  }
  
  return(.out(as.integer(need), more, sprintf(
    paste("Running %d more replicate%s, for %d in total.",
          "\n  The target is fixed now and the run is not",
          "extended again: the verdict stands whatever it is."),
    more, ifelse(more == 1L, "", "s"), need)))
}


#' @title One sampling schedule from several per-group schedules
#'
#' @description
#' Groups with different movement parameters are not equally
#' served by one schedule, so the search can return a different
#' one for each. They are not used as they stand.
#'
#' Bias in home range estimation depends on duration relative to
#' the position autocorrelation timescale, and bias in speed
#' estimation on interval relative to the velocity timescale. Two
#' schedules therefore give the two groups different biases, and
#' a ratio or comparison between them inherits the difference. The
#' design change would manufacture the effect being measured.
#'
#' So one schedule is used, set by whichever group binds each
#' lever: the longest duration asked for, and the shortest
#' interval. The schedule is adequate for both, and which group
#' set it is reported.
#'
#' @param schedules A named list, one entry per group, each a list
#'   with `dur` and `dti`, themselves lists of `value` and `unit`.
#'
#' @return A list with `dur`, `dti` and the group that set each,
#'   as `dur_from` and `dti_from`.
#'
#' @importFrom ctmm %#%
#' @noRd
.md_bind_schedule <- function(schedules) {
  
  if (!length(schedules)) {
    stop("`schedules` must hold at least one group.",
         call. = FALSE)
  }
  
  nms <- names(schedules)
  
  if (is.null(nms) || any(nms == "")) {
    stop("Every entry of `schedules` must be named.",
         call. = FALSE)
  }
  
  .secs <- function(z) {
    if (is.null(z) || is.null(z$value) || is.null(z$unit)) {
      return(NA_real_)
    }
    return(z$value %#% z$unit)
  }
  
  dur_s <- vapply(schedules, function(z) .secs(z$dur), numeric(1))
  dti_s <- vapply(schedules, function(z) .secs(z$dti), numeric(1))
  
  if (all(!is.finite(dur_s)) || all(!is.finite(dti_s))) {
    stop("No usable duration or interval in `schedules`.",
         call. = FALSE)
  }
  
  # Longest duration and shortest interval:
  
  i_dur <- which.max(replace(dur_s, !is.finite(dur_s), -Inf))
  i_dti <- which.min(replace(dti_s, !is.finite(dti_s), Inf))
  
  return(list(
    dur = schedules[[i_dur]]$dur,
    dti = schedules[[i_dti]]$dti,
    dur_from = nms[i_dur],
    dti_from = nms[i_dti]))
}


#' @title Schedule lines naming the group that set each lever
#' @noRd
.md_schedule_lines <- function(bound, has_groups = FALSE) {
  
  .tag <- function(g) {
    if (!has_groups || is.null(g) || is.na(g)) return("")
    return(paste0(" (set by ", g, ")"))
  }
  
  return(c(
    .md_ln(paste("Recommended sampling",
                 crayon::yellow("duration")),
           paste0("at least ",
                  crayon::yellow(paste(bound$dur$value,
                                       bound$dur$unit)),
                  crayon::silver(.tag(bound$dur_from)))),
    .md_ln(paste("Recommended sampling",
                 crayon::yellow("interval")),
           paste0("no more than ",
                  crayon::yellow(paste(bound$dti$value,
                                       bound$dti$unit)),
                  crayon::silver(.tag(bound$dti_from))))))
}


#' @title Simulation seeds derived from a single integer
#' 
#' @description
#' Returns the `n` seeds a `movedesign` run uses, one per tag, as a
#' deterministic function of `seed`. Both the app and the workflow
#' functions draw their tag seeds from this stream, so a script that
#' sets the initial seed reproduces the entire run.
#' 
#' @param seed A single integer: the initial seed, stored as
#'   `seedInit` in the objects returned by [md_run()] and
#'   [md_replicate()].
#' @param n A single positive integer. The number of seeds to
#'   return, one per tag, whether or not the design is grouped.
#' @param grouped Logical. Set to `TRUE` for a design with two
#'   groups. Defaults to `FALSE`.
#' 
#' @details
#' The stream is a function of `seed` alone, so two runs that start
#' from the same initial seed simulate the same individuals. The
#' realized seeds are also stored on every output object, as
#' `seedList`, and passing those to the `.seeds` argument of
#' [md_run()] reproduces a run without going through the stream.
#' 
#' @return An integer vector of length `n`, or `NULL` where `seed`
#'   is missing or not finite.
#' 
#' @examples
#' md_seeds(2635753, 10)
#' 
#' # Two groups, six individuals (three per group):
#' md_seeds(2635753, 6, grouped = TRUE)
#' 
#' @seealso [md_run()], [md_replicate()]
#' 
#' @export
md_seeds <- function(seed, n, grouped = FALSE) {
  
  if (!is.numeric(seed) ||
      length(seed) != 1L ||
      !is.finite(seed)) {
    stop("'seed' must be a single finite integer.", call. = FALSE)
  }
  
  if (!is.numeric(n) ||
      length(n) != 1L ||
      !is.finite(n) ||
      n < 1) {
    stop("'n' must be a single positive integer.", call. = FALSE)
  }
  
  if (!is.logical(grouped) ||
      length(grouped) != 1L ||
      is.na(grouped)) {
    stop("'grouped' must be TRUE or FALSE.", call. = FALSE)
  }
  
  n <- as.integer(n)
  
  if (!grouped) return(.md_seed_stream(seed, n))
  
  stream <- .md_seed_stream(seed, ceiling(n / 2))
  if (is.null(stream)) return(NULL)
  
  return(utils::head(rep(stream, each = 2L) + c(0L, 1L), n))
}


#' Derive a reproducible seed stream from a single seed
#' 
#' @description
#' Expands one initial seed into `n` tag seeds. A downloaded script
#' stores the initial seed and calls [md_seeds()] to recover the
#' rest, so which individuals a given seed simulates is defined by
#' the range, the sampler and the draw used here. Changing any of
#' them changes the individuals an existing seed produces.
#' 
#' @noRd
.md_seed_stream <- function(seed, n, max_seed = 1e7) {
  
  if (is.null(seed) || !is.finite(seed) || n < 1) return(NULL)
  
  has_state <- exists(".Random.seed", envir = .GlobalEnv)
  old <- if (has_state) {
    get(".Random.seed", envir = .GlobalEnv)
  } else NULL
  old_kind <- RNGkind()[3]
  
  on.exit({
    if (!is.na(old_kind)) {
      suppressWarnings(RNGkind(sample.kind = old_kind))
    }
    if (has_state) {
      assign(".Random.seed", old, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  
  suppressWarnings(RNGkind(sample.kind = "Rejection"))
  set.seed(as.integer(seed))
  
  return(sample.int(as.integer(max_seed), as.integer(n),
                    replace = FALSE))
}
