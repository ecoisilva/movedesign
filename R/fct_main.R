
#' @title Simulate movement data from species parameters
#' 
#' @description
#' Simulates continuous-time movement trajectories based on
#' user-specified movement parameters. The function is designed to
#' support study design workflows by generating synthetic tracking data
#' under the specified movement, sampling, and analytical assumptions.
#' 
#' Use this function when you do not have empirical data available.
#' For workflows grounded in real data, use [md_prepare()] instead,
#' which extracts movement parameters directly from fitted models.
#' 
#' @param n_individuals Integer. Number of tracked individuals (tags)
#'   to simulate. Defines the target population sample size. When
#'   `grouped = TRUE`, this number is currently split evenly between
#'   the two groups, so it must be even.
#' 
#' @param tau_p Position autocorrelation timescale, corresponding to
#'   the average *home range crossing time*.
#' 
#'   Provide a list with two elements:
#'   \itemize{
#'     \item `value` - a numeric value (e.g. `6`)
#'     \item `unit`  - a character string: one of `"second"`,
#'       `"minute"`, `"hour"`, `"day"`, `"month"`, or `"year"`
#'   }
#' 
#'   **Example:** `list(value = 6, unit = "hours")`
#' 
#'   When `grouped = TRUE`, provide a named list with two entries,
#'   one per group:
#' 
#'   ```r
#'   list(
#'     A = list(value = 6,  unit = "hours"),
#'     B = list(value = 12, unit = "hours")
#'   )
#'   ```
#' 
#' @param tau_v Velocity autocorrelation timescale, corresponding to
#'   directional persistence (how long does an animal maintains a
#'   consistent direction and speed before changing course).
#' 
#'   Same format as `tau_p`.
#' 
#' @param sigma Location variance parameter. Captures the overall
#'   spatial extent of movement.
#' 
#'   Same format as `tau_p`.
#' 
#' @param dur Sampling duration. A list with elements `value`
#'   (numeric) and `unit` (character).
#' 
#'   **Example:** `list(value = 3, unit = "months")`
#' 
#' @param dti Sampling interval between relocations.
#'   A list with elements `value` (numeric) and `unit` (character).
#' 
#'   **Example:** `list(value = 2, unit = "hours")`
#' 
#' @param error Location error, in meters. This location
#'   error is added to each simulated fix. Defaults to `0` (no error).
#'   `NULL` is treated as `0`.
#' 
#' @param prob_failure Deployment disruption. Probability that a tag
#'   fails before the end of the sampling period, truncating the
#'   track (between `0` and `1`). Defaults to `0` (no failure).
#'    `NULL` is treated as `0`.
#' 
#' @param prob_fixsuccess Fix success rate. Probability that any
#'   individual fix is successfully recorded.
#'   Values below `1` thin the sampling schedule at random. Defaults
#'   to `1` (no data loss). `NULL` is treated as `1`.
#' 
#' @param set_target Character vector specifying the target metrics
#'   to be evaluated in the study design workflow. Choose one or
#'   both:
#'   \itemize{
#'     \item `"hr"`   - home range area
#'     \item `"ctsd"` - continuous-time speed and distance
#'   }
#'   Defaults to `c("hr", "ctsd")`.
#' 
#' @param which_meta Character specifying the population-level
#'   analytical target. Choose one:
#'   \itemize{
#'     \item `"mean"` (default) - estimates the average value
#'       across all individuals.
#'     \item `"ratio"` - compares the mean between groups A and B.
#'       Requires `grouped = TRUE`.
#'   }
#' 
#' @param grouped Logical. Set to `TRUE` to simulate two distinct
#'   groups (e.g. males and females) with different movement
#'   parameters. When `TRUE`, all three parameter arguments
#'   (`tau_p`, `tau_v`, `sigma`) must be named lists for both groups,
#'   and `n_individuals` must be even. Defaults to `FALSE`.
#' 
#' @param parallel Logical. Whether to use parallel processing
#'   during model fitting. Defaults to `FALSE`.
#' 
#' @param seed Optional integer. Random seed for reproducibility.
#'   If `NULL` (default), a seed is chosen automatically and stored
#'   in the returned object so results can be reproduced later.
#' 
#' @details
#' 
#' Each simulated trajectory represents a single continuously-tracked
#' animal, generated from a continuous-time movement model with the
#' parameters you supply. The time vector is constructed from `dur`
#' and `dti`, and then one trajectory per individual is drawn from
#' that model.
#' 
#' Simulated data are immediately passed through the full
#' `movedesign` workflow (model fitting, aggregation, and
#' estimation of the target metrics) so the returned object is
#' ready for study design evaluation without further steps.
#' 
#' When `grouped = TRUE`, simulations are generated independently for
#' each group using its own movement parameters, but currently share the
#' same sampling parameters (`dur` and `dti`).  Group structure
#' only affects downstream inference when `which_meta = "ratio"`.
#' 
#' @note
#' Results are only as informative as the parameters you provide.
#' Where possible, derive parameters from real tracking data using
#' [md_prepare()]. Simulations based on arbitrary or weakly justified
#' parameter values may be useful for exploration purposes, but should
#' be interpreted with caution in any design or inference context.
#' 
#' @return
#' An object of class `movedesign_input`. This is the standard input
#' object for the `movedesign` workflow and can be passed directly
#' to downstream functions such as `md_run()` or `md_replicate()`.
#' It contains the simulated trajectories, fitted movement models,
#' and all metadata needed for study design evaluation.
#' 
#' @examples
#' if(interactive()) {
#' 
#' # Single group:
#' # (simulate 10 individuals over 3 months with fixes every 2 hours)
#' 
#' input <- md_simulate(
#'   n_individuals = 4,
#'   tau_p = list(value = 6, unit = "hours"),
#'   tau_v = list(value = 30, unit = "minutes"),
#'   sigma = list(value = 1, unit = "km^2"),
#'   dur = list(value = 1, unit = "month"),
#'   dti = list(value = 2, unit = "hours"))
#' 
#' # Two groups with different parameters:
#' 
#' input_grouped <- md_simulate(
#'   n_individuals = 10,
#'   tau_p  = list(
#'     A = list(value = 6,  unit = "hours"),
#'     B = list(value = 12, unit = "hours")
#'   ),
#'   tau_v  = list(
#'     A = list(value = 0.5, unit = "hours"),
#'     B = list(value = 1,   unit = "hours")
#'   ),
#'   sigma  = list(
#'     A = list(value = 1, unit = "km^2"),
#'     B = list(value = 2, unit = "km^2")
#'   ),
#'   dur = list(value = 3, unit = "months"),
#'   dti = list(value = 2, unit = "hours"),
#'   grouped = TRUE,
#'   which_meta = "ratio")
#' 
#' }
#' 
#' @seealso [md_prepare()] to derive parameters from real tracking
#'   data.
#' 
#' @importFrom ctmm %#%
#' 
#' @family workflow_steps
#' @export
md_simulate <- function(n_individuals = NULL,
                        tau_p,
                        tau_v,
                        sigma,
                        dur = NULL,
                        dti = NULL,
                        error = 0,
                        prob_failure = 0,
                        prob_fixsuccess = 1,
                        set_target = c("hr", "ctsd"),
                        which_meta = "mean",
                        grouped = FALSE,
                        parallel = FALSE,
                        seed = NULL) {
  
  if (grouped && which_meta == "mean") {
    warning(paste0(
      "Groups were specified, but the analytical target is set",
      " to `mean`. Therefore, group structure will be ignored.",
      " If this is not the intended behavior, set",
      " `which_meta = \"ratio\"` to compare group means."))
  }
  
  if (which_meta == "ratio") which_meta <- "compare"
  
  if (missing(n_individuals) ||
      !is.numeric(n_individuals) ||
      length(n_individuals) != 1)
    stop("'n_individuals' must be a single integer.", call. = FALSE)
  
  if (missing(dur) ||
      !is.list(dur) ||
      !all(c("value", "unit") %in% names(dur)))
    stop("'dur' must be a list with elements 'value' and 'unit'.",
         call. = FALSE)
  if (missing(dti) ||
      !is.list(dti) ||
      !all(c("value", "unit") %in% names(dti)))
    stop("'dti' must be a list with elements 'value' and 'unit'.",
         call. = FALSE)
  
  if (grouped && n_individuals %% 2 != 0)
    stop("'n_individuals' must be even when 'grouped' is TRUE.",
         call. = FALSE)
  
  if (!is.logical(parallel) ||
      length(parallel) != 1L ||
      is.na(parallel)) {
    stop("'parallel' must be TRUE or FALSE.", call. = FALSE)
  }
  
  species <- "simulated"
  add_individual_variation <- FALSE
  
  .stop_if <- function(cond, msg) {
    if (cond) stop(msg, call. = FALSE)
  }
  
  .validate_parameters <- function(x, grouped, name) {
    
    .make_df <- function(value, unit) {
      data.frame(value = c(NA, value, NA),
                 unit  = rep(unit, 3),
                 row.names = c("low", "est", "high"))
    }
    
    if (!grouped) {
      .stop_if(
        !all(c("value", "unit") %in% names(x)),
        paste0(name, " must contain 'value' and 'unit'"))
      .stop_if(
        length(x$value) != 1L || length(x$unit) != 1L,
        paste0(name, " must contain a single 'value' and 'unit'"))
      
      return(list(All = .make_df(x$value[[1]], x$unit[[1]])))
    }
    
    .stop_if(
      !is.list(x) || is.null(names(x)),
      paste0(name,
             " must be a named list when grouped = TRUE"))
    .stop_if(
      !identical(sort(names(x)), c("A", "B")),
      paste0(name,
             " must be named 'A' and 'B' when grouped = TRUE"))
    
    out <- lapply(names(x), function(g) {
      xi <- x[[g]]
      .stop_if(
        !is.list(xi),
        paste0(name, "[[", g, "]] must be a list"))
      .stop_if(
        !all(c("value", "unit") %in% names(xi)),
        paste0(name, "[[", g,
               "]] must contain 'value' and 'unit'"))
      .stop_if(
        length(xi$value) != 1L || length(xi$unit) != 1L,
        paste0(name, "[[", g,
               "]] must contain a single 'value' and 'unit'"))
      
      .make_df(xi$value[[1]], xi$unit[[1]])
    })
    
    names(out) <- names(x)
    return(out)
  }
  
  .validate_target <- function(set_target) {
    if (!is.character(set_target) || anyDuplicated(set_target) ||
        !all(set_target %in% c("hr", "ctsd"))) {
      stop("`set_target` must be 'hr', 'ctsd', or both.")
    }
    return(set_target)
  }
  
  .validate_sampling <- function(param, key = NULL) {
    
    .check_entry <- function(x) {
      is.list(x) &&
        all(c("value", "unit") %in% names(x)) &&
        is.numeric(x$value) &&
        is.character(x$unit) &&
        length(x$value) == 1 &&
        length(x$unit) == 1
    }
    
    is_simple <- is.list(param) && .check_entry(param)
    
    is_list_of_simple <- is.list(param) &&
      length(param) > 0 &&
      all(vapply(param, .check_entry, logical(1)))
    
    if (!(is_simple || is_list_of_simple)) {
      stop(paste0(
        "Invalid '", key, "':",
        "must be either a simple list with numeric 'value' and",
        "character 'unit', or a list of such lists."
      ))
    }
  }
  
  .validate_error <- function(error) {
    if (is.null(error)) return(0)
    if (!is.numeric(error) ||
        length(error) != 1L ||
        is.na(error) ||
        error < 0) {
      stop(paste("'error' must be a single non-negative number,",
                 "in meters."),
           call. = FALSE)
    }
    return(as.numeric(error))
  }
  
  .validate_prob <- function(param, key, default) {
    if (is.null(param)) return(default)
    if (!is.numeric(param) ||
        length(param) != 1L ||
        is.na(param) ||
        param < 0 || param > 1) {
      stop(sprintf(
        "'%s' must be a single number between 0 and 1.", key),
        call. = FALSE)
    }
    return(as.numeric(param))
  }
  
  .validate_sampling(dur, "dur")
  .validate_sampling(dti, "dti")
  set_target <- .validate_target(set_target)
  
  tau_p <- .validate_parameters(tau_p, grouped, "tau_p")
  tau_v <- .validate_parameters(tau_v, grouped, "tau_v")
  sigma <- .validate_parameters(sigma, grouped, "sigma")
  
  error_m <- .validate_error(error)
  error <- ifelse(error_m > 0, TRUE, FALSE)
  prob_failure <- .validate_prob(
    prob_failure, "prob_failure", default = 0)
  prob_fixsuccess <- .validate_prob(
    prob_fixsuccess, "prob_fixsuccess", default = 1)
  
  if (is.null(dur) || is.null(dti)) {
    stop("Both dur and dti must be provided", call. = FALSE)
  }
  
  seed0 <- if (is.null(seed)) generate_seed() else seed
  
  dur0 <- round(dur$value %#% dur$unit, 0)
  dti0 <- round(dti$value %#% dti$unit, 0)
  t0 <- seq(0, dur0, by = dti0)[-1]
  
  data <- vector("list", length(tau_p))
  modList <- vector("list", length(tau_p))
  names(data) <- names(tau_p)
  names(modList) <- names(tau_p)
  
  for (gr in names(tau_p)) {
    
    modList[[gr]] <- prepare_mod(
      tau_p = tau_p[[gr]]$value[[2]],
      tau_p_unit = tau_p[[gr]]$unit[[2]],
      tau_v = tau_v[[gr]]$value[[2]],
      tau_v_unit = tau_v[[gr]]$unit[[2]],
      sigma = sigma[[gr]]$value[[2]],
      sigma_unit = sigma[[gr]]$unit[[2]])
    
    tmp_seed <- seed0
    if (gr == "B") tmp_seed <- seed0 + 1
    dat <- ctmm::simulate(modList[[gr]], t = t0, seed = tmp_seed)
    
    dat <- pseudonymize(dat)
    dat$index <- seq_len(nrow(dat))
    dat$id <- as.character(tmp_seed)
    dat$group <- gr
    data[[gr]] <- dat
    
  }
  
  groups <- NULL
  if (!grouped) {
    names(data) <- as.character(seed0)
    names(modList) <- as.character(seed0)
    seedList <- list(seed0)
    
  } else {
    names(data) <- c(as.character(seed0),
                     as.character(seed0 + 1))
    names(modList) <- c(as.character(seed0),
                        as.character(seed0 + 1))
    seedList <- list(seed0, seed0 + 1)
    
    groups <- vector("list", 2)
    groups[[1]] <- list(A = seed0, B = seed0 + 1)
    groups[[2]] <- list(A = c(), B = c())
    names(groups) <- NULL
  }
  
  # Fit movement models:
  
  fitList <- fitting_models(data, parallel = parallel)
  names(fitList) <- names(data)
  
  meanfitList <- list(NULL)
  names(meanfitList) <- "All"
  
  mu <- list(array(0, dim = 2, dimnames = list(c("x", "y"))))
  names(mu) <- "All"
  
  use_global_parameters <- is.list(dur) &&
    all(c("value", "unit") %in% names(dur)) &&
    !any(sapply(dur, is.list))
  
  design <- movedesign_input(list(
    data = data,
    data_type = "simulated",
    get_species = species,
    n_individuals = as.numeric(n_individuals),
    dur = dur,
    dti = dti,
    error = error,
    error_m = error_m,
    prob_failure = prob_failure,
    prob_fixsuccess = prob_fixsuccess,
    use_global_parameters = use_global_parameters,
    add_ind_var = add_individual_variation,
    grouped = grouped,
    groups = groups,
    set_target = set_target,
    which_meta = which_meta,
    which_m = "set_m",
    parallel = parallel,
    modList = modList,
    fitList = fitList,
    meanfitList = meanfitList,
    sigma = sigma,
    tau_p = tau_p,
    tau_v = tau_v,
    mu = mu,
    seed = seed0))
  
  return(design)
  
}


#' @title Prepare movement study design inputs
#' 
#' @description
#' Prepares and validates all inputs needed to evaluate the study design
#' of animal movement projects using parameters derived from empirical
#' tracking data. The function checks data integrity, fits or verifies
#' movement models, extracts key parameters, and consolidates all
#' settings into a structured object for reproducible and streamlined
#' downstream analyses.
#' 
#' If you do not have empirical data, use [md_simulate()]
#' instead, which builds inputs from user-specified parameters.
#' 
#' @param species Character. A label for the focal species
#'   (scientific or common name). Used for display and
#'   bookkeeping only, does not affect outputs.
#' 
#' @param data A named list of telemetry objects, created with
#'   [ctmm::as.telemetry()], to be used as the empirical basis for the
#'   simulations. Each telemetry object must contain valid metadata
#'   and timestamped locations.
#' 
#' @param models (Optional) Named list of fitted movement
#'   models, one per individual, created with `ctmm::ctmm.select()`.
#'   Names must match those in `data`. If not supplied, models are
#'   fitted automatically.
#' 
#' @param n_individuals A single positive integer. The target number
#'   of animals in the study design (equivalent to number of tags to
#'   be deployed in the field). This defines the *population* sample
#'   size used in downstream analyses, and does not need to match the
#'   number of individuals in `data`.
#' 
#' @param dur Study duration. A list with elements `value`
#'   (numeric) and `unit` (character).
#' 
#'   **Example:** `list(value = 2, unit = "months")`
#' 
#'   Valid units: `"second"`, `"minute"`, `"hour"`,
#'   `"day"`, `"month"`, `"year"`.
#' 
#' @param dti Sampling interval between consecutive GPS fixes.
#'   A list with elements `value` (numeric) and `unit` (character).
#'   Same valid units as `dur`.
#' 
#'   **Example:** `list(value = 1, unit = "day")`
#' 
#' @param set_target Character vector specifying the target metrics
#'   to be evaluated in the study design workflow. Choose one or
#'   both:
#'   \itemize{
#'     \item `"hr"`   - home range area
#'     \item `"ctsd"` - continuous-time speed and distance
#'   }
#'   Defaults to `c("hr", "ctsd")`.
#' 
#' @param error Location error, in meters. This location
#'   error is added to each simulated fix. Defaults to `0` (no error).
#'   `NULL` is treated as `0`.
#' @param prob_failure Deployment disruption. Probability that a tag
#'   fails before the end of the sampling period, truncating the
#'   track (between `0` and `1`). Defaults to `0` (no failure).
#'    `NULL` is treated as `0`.
#' @param prob_fixsuccess Fix success rate. Probability that any
#'   individual fix is successfully recorded.
#'   Values below `1` thin the sampling schedule at random. Defaults
#'   to `1` (no data loss). `NULL` is treated as `1`.
#' 
#' @param which_meta Character. Specifies the analytical target for
#'   population-level inference. Choose one:
#'   \itemize{
#'     \item `"mean"` (default) - estimates the average
#'       across all individuals.
#'     \item `"ratio"` - compares the mean between groups
#'       `"A"` and `"B"`. Requires `groups` to be specified.
#'   }
#'
#'   Single-individual inference is not currently supported.
#' 
#' @param add_individual_variation Logical. If `TRUE`, simulates
#'   variation by drawing movement parameters from the population
#'   distribution. This produces more realistic
#'   between-individual variability. Defaults to `FALSE`.
#' 
#' @param groups (Optional) A named list assigning individuals
#'   to two groups, required when `which_meta = "ratio"`.
#'   Each element is a character vector of individual names
#'   (matching `data`).
#' 
#'   **Example:**
#'   ```r
#'   list(
#'     A = c("Animal_01", "Animal_02"),
#'     B = c("Animal_03", "Animal_04")
#'   )
#'   ```
#' 
#' @param parallel Logical. Whether to use parallel processing
#'   during model fitting. Defaults to `FALSE`.
#' 
#' @param .seed (Optional) Integer. Random seed for reproducibility.
#'   If `NULL` (default), a seed is chosen automatically and stored
#'   in the returned object so results can be reproduced later.
#'   Only needs to be specified when reproducing Shiny app analyses
#'   in the R console.
#' 
#' @details
#' This function is designed to streamline and standardize the
#' preparation of input data and study design parameters for
#' simulation-based movement ecology analyses. It performs the
#' following key steps:
#' 
#' \itemize{
#'   \item Validates that `data` is a non-empty list of telemetry
#'     objects.
#'   \item Fits movement models to each individual if not supplied.
#'   \item Checks supplied movement models for validity.
#'   \item Extracts parameters (`tau_p`, `tau_v`, `sigma`) from fitted
#'     models for use in downstream simulations.
#'   \item Consolidates all settings, parameters, and model objects
#'     into a single structured object.
#' }
#' 
#' By default (`add_individual_variation = FALSE`), all
#' simulated animals share the same movement parameters,
#' estimated from the population mean. Setting
#' `add_individual_variation = TRUE` instead randomly draws parameters
#' from the population distribution for each individual, which
#' better reflects natural variability but increases
#' uncertainty in downstream estimates.
#' 
#' @return
#' An object of class `movedesign_input`, accepted by all
#' downstream functions such as [md_run()] and
#' [md_replicate()]. Contains the validated inputs, fitted
#' models, extracted movement parameters, and all metadata
#' needed for study design evaluation.
#' 
#' @examples
#' if(interactive()) {
#' 
#'   data(buffalo)
#'   input <- md_prepare(
#'     data = buffalo,
#'     species = "buffalo",
#'     n_individuals = 5,
#'     dur = list(value = 1, unit = "month"),
#'     dti = list(value = 1, unit = "day"),
#'     set_target = "hr",
#'     which_meta = "mean")
#' 
#'  summary(input)
#' }
#' 
#' @seealso
#'   [md_simulate()] to build inputs from directly specified
#'   parameters rather than empirical data,
#'   [md_run()],
#'   [md_replicate()].
#' 
#' @importFrom ctmm %#%
#' 
#' @family workflow_steps
#' @export
md_prepare <- function(species = NULL,
                       data,
                       models = NULL,
                       n_individuals = NULL,
                       dur = NULL,
                       dti = NULL,
                       error = 0,
                       prob_failure = 0,
                       prob_fixsuccess = 1,
                       set_target = c("hr", "ctsd"),
                       which_meta = "mean",
                       add_individual_variation = FALSE,
                       groups = NULL,
                       parallel = FALSE,
                       .seed = NULL) {
  
  if (is.null(species) ||
      !is.character(species) ||
      nchar(trimws(species)) == 0L) {
    stop("'species' must be a non-empty string.",
         call. = FALSE)
  }
  
  if (!is.logical(parallel) ||
      length(parallel) != 1L ||
      is.na(parallel)) {
    stop("'parallel' must be TRUE or FALSE.",
         call. = FALSE)
  }
  
  .validate_target <- function(set_target) {
    if (!is.character(set_target) || anyDuplicated(set_target) ||
        !all(set_target %in% c("hr", "ctsd"))) {
      stop("`set_target` must be 'hr', 'ctsd', or both.")
    }
    return(set_target)
  }
  
  .validate_meta <- function(which_meta, data) {
    
    valid_meta <- c("mean", "ratio")
    
    if (!is.character(which_meta) ||
        length(which_meta) != 1L ||
        !(which_meta %in% valid_meta)) {
      stop("`which_meta` must be \"mean\" or \"ratio\".",
           call. = FALSE)
    }
    
    if (!is.list(data) ||
        length(data) == 0 ||
        !inherits(data[[1]], "telemetry")) {
      stop("`data` must be a list of telemetry objects.",
           call. = FALSE)
    }
    
    return(invisible(TRUE))
  }
  
  .validate_sampling <- function(param, key = NULL) {
    .check_entry <- function(x) {
      is.list(x) &&
        all(c("value", "unit") %in% names(x)) &&
        is.numeric(x$value) &&
        is.character(x$unit) &&
        length(x$value) == 1 &&
        length(x$unit) == 1
    }
    
    is_simple <- is.list(param) && .check_entry(param)
    
    is_list_of_simple <- is.list(param) &&
      length(param) > 0 &&
      all(vapply(param, .check_entry, logical(1)))
    
    if (!(is_simple || is_list_of_simple)) {
      stop(paste0(
        "Invalid '", key, "':",
        "must be either a simple list with numeric 'value' and",
        "character 'unit', or a list of such lists."
      ))
    }
  }
  
  .validate_error <- function(error) {
    if (is.null(error)) return(0)
    if (!is.numeric(error) ||
        length(error) != 1L ||
        is.na(error) ||
        error < 0) {
      stop(paste("'error' must be a single non-negative number,",
                 "in meters."),
           call. = FALSE)
    }
    return(as.numeric(error))
  }
  
  .validate_prob <- function(param, key, default) {
    if (is.null(param)) return(default)
    if (!is.numeric(param) ||
        length(param) != 1L ||
        is.na(param) ||
        param < 0 || param > 1) {
      stop(sprintf(
        "'%s' must be a single number between 0 and 1.", key),
        call. = FALSE)
    }
    return(as.numeric(param))
  }
  
  stopifnot(is.list(data))
  if (length(data) == 0) stop("Input 'data' cannot be empty.")
  
  set_target <- .validate_target(set_target)
  .validate_meta(which_meta, data)
  
  error_m <- .validate_error(error)
  error <- ifelse(error_m > 0, TRUE, FALSE)
  prob_failure <- .validate_prob(
    prob_failure, "prob_failure", default = 0)
  prob_fixsuccess <- .validate_prob(
    prob_fixsuccess, "prob_fixsuccess", default = 1)
  
  if (!is.null(dur)) {
    if (missing(dur) ||
        !is.list(dur) ||
        !all(c("value", "unit") %in% names(dur)))
      stop("'dur' must be a list with elements 'value' and 'unit'.")
    if (missing(dti) ||
        !is.list(dti) ||
        !all(c("value", "unit") %in% names(dti)))
      stop("'dti' must be a list with elements 'value' and 'unit'.")
    .validate_sampling(dur, "dur")
  }
  
  if (!is.null(dti)) {
    if (missing(dur) ||
        !is.list(dur) ||
        !all(c("value", "unit") %in% names(dur)))
      stop("'dur' must be a list with elements 'value' and 'unit'.")
    if (missing(dti) ||
        !is.list(dti) ||
        !all(c("value", "unit") %in% names(dti)))
      stop("'dti' must be a list with elements 'value' and 'unit'.")
    .validate_sampling(dti, "dti")
  }
  
  which_m <- ifelse(is.null(dur) && is.null(dti),
                    "get_all", "set_m")
  
  group_labels <- NULL
  
  if (!is.null(groups)) {
    .grp <- .md_check_groups(groups, names(data))
    groups <- .grp$groups
    group_labels <- .grp$labels
  }
  
  if (!is.null(groups) && which_meta == "mean") {
    warning(paste0(
      "Groups were specified, but the analytical target is set",
      " to `mean`. Therefore, group structure will be ignored.",
      " If this is not the intended behavior, set",
      " `which_meta = \"ratio\"` to compare group means."
    ))
    groups <- NULL
    group_labels <- NULL
  }
  
  if (which_meta == "ratio") {
    if (is.null(groups)) {
      stop(paste("To use `which_meta = \"ratio\"`, you must",
                 "provide a valid `groups` argument."))
    }
    which_meta <- "compare"
  }
  
  info_ok <- all(sapply(data, function(x) !is.null(x@info)))
  if (!info_ok) stop(
    "Each telemetry object in 'data' must have @info metadata.")
  
  if (missing(n_individuals) ||
      !is.numeric(n_individuals) ||
      length(n_individuals) != 1)
    stop("'n_individuals' must be a single integer.")
  
  if (!is.null(groups) && n_individuals %% 2 != 0)
    stop("'n_individuals' must be even when 'groups' is not NULL.")
  
  m_min <- 5
  m_each <- if (!is.null(groups)) n_individuals / 2 else n_individuals
  
  if (m_each < m_min) {
    warning(sprintf(
      paste("Only %g tag%s%s requested,\n%g needed before the",
            "spread across replicates is well estimated."),
      m_each,
      ifelse(m_each == 1, "", "s"),
      ifelse(!is.null(groups), " per group", ""),
      m_min), call. = FALSE)
  }
  
  # Fit or validate models:
  
  fitList <- if (is.null(models)) {
    fitting_models(data, parallel = parallel)
  } else {
    if (!all(sapply(models, function(m)
      inherits(m, c("ctmm", "ctmm.select")))))
      stop("Models must be from ctmm.select().")
    models
  }
  names(fitList) <- names(data)
  
  if (is.null(.seed)) {
    seedInit <- generate_seed()
  } else {
    seedInit <- .seed
  }
  
  meanfitList <- list(mean_seeded(fitList, seedInit))
  names(meanfitList) <- "All"
  
  if (add_individual_variation) {
    sigma <- suppressWarnings(extract_pars(meanfitList, "sigma"))
    tau_p <- suppressWarnings(extract_pars(meanfitList, "position"))
    tau_v <- suppressWarnings(extract_pars(meanfitList, "velocity"))
  } else {
    sigma <- extract_pars(fitList, "sigma", meta = TRUE)
    tau_p <- extract_pars(fitList, "position", meta = TRUE)
    tau_v <- extract_pars(fitList, "velocity", meta = TRUE)
  }
  
  if (is.null(tau_p)) {
    if ("hr" %in% set_target)
      stop("Position autocorrelation timescale (tau_p) ",
           "is required for home range estimation.")
  } else {
    names(tau_p) <- "All"
  }
  
  if (is.null(tau_v)) {
    if ("ctsd" %in% set_target)
      stop("Velocity autocorrelation timescale (tau_v) ",
           "is required for speed & distance estimation.")
    
  } else {
    names(tau_v) <- "All"
  }
  
  mu <- list(array(0, dim = 2, dimnames = list(c("x", "y"))))
  names(sigma) <- names(mu) <- "All"
  
  if (!is.null(groups)) {
    
    groups <- list(groups, list(A = c(), B = c()))
    
    fitA <- fitList[groups[[1]][["A"]]]
    fitB <- fitList[groups[[1]][["B"]]]
    
    meanfitA <- tryCatch(
      mean_seeded(fitA, seedInit) %>%
        suppressMessages() %>%
        suppressWarnings() %>%
        quiet(),
      error = function(e) e)
    meanfitB <- tryCatch(
      mean_seeded(fitB, seedInit) %>%
        suppressMessages() %>%
        suppressWarnings() %>%
        quiet(),
      error = function(e) e)
    
    if (inherits(meanfitA, "error") ||
        inherits(meanfitB, "error")) {
      
      failed <- c(
        if (inherits(meanfitA, "error")) group_labels[["A"]],
        if (inherits(meanfitB, "error")) group_labels[["B"]])
      
      stop(paste0(
        "Extraction ", .msg("failed", "danger"),
        " for group(s): ",
        .msg(toString(failed), "danger")), call. = FALSE)
      
    } else {
      meanfitList <- list(
        "All" = meanfitList[[1]],
        "A" = meanfitA,
        "B" = meanfitB)
    }
    
    mu <- list(mu[[1]], mu[[1]], mu[[1]])
    
    fitA <- tryCatch({
      simulate_seeded(meanfitList[["A"]], seedInit)
    }, error = function(e) {
      message("A warning occurred:", conditionMessage(e), "\n")
    })
    
    fitB <- tryCatch({
      simulate_seeded(meanfitList[["B"]], seedInit + 1)
    }, error = function(e) {
      message("A warning occurred:", conditionMessage(e), "\n")
    })
    
    validate_A <- tryCatch({
      ctmm::simulate(fitA, t = seq(0, 100, by = 1),
                     seed = seedInit)
    }, error = function(e) {
      return(NULL)
    })
    
    validate_B <- tryCatch({
      ctmm::simulate(fitB, t = seq(0, 100, by = 1),
                     seed = seedInit + 1)
    }, error = function(e) {
      return(NULL)
    })
    
    if (is.null(validate_A) || is.null(validate_B)) {
      bug_group <- c(
        if (is.null(validate_A)) group_labels[["A"]],
        if (is.null(validate_B)) group_labels[["B"]])
      
      stop("Validation ", .msg("failed", "danger"),
           " of group(s): ", .msg(toString(bug_group), "danger"))
    }
    
    fit <- list(A = fitA, B = fitB)
    
    sigma <- c(sigma, lapply(1:2, function(x) {
      suppressWarnings(extract_pars(
        obj = fit[[x]],
        name = "sigma", meta = TRUE)[[1]])
    }))
    names(sigma) <- c("All", "A", "B")
    
    tau_p <- c(tau_p, lapply(1:2, function(x) {
      suppressWarnings(extract_pars(
        obj = fit[[x]],
        name = "position", meta = TRUE)[[1]])
    }))
    names(tau_p) <- c("All", "A", "B")
    
    if (!is.null(tau_v)) {
      tau_v <- c(tau_v, lapply(1:2, function(x) {
        suppressWarnings(extract_pars(
          obj = fit[[x]],
          name = "velocity", meta = TRUE)[[1]])
      }))
      names(tau_v) <- c("All", "A", "B")
    }
    
    mu <- list(array(0, dim = 2,
                     dimnames = list(c("x", "y"))),
               array(0, dim = 2,
                     dimnames = list(c("x", "y"))),
               array(0, dim = 2,
                     dimnames = list(c("x", "y"))))
    names(mu) <- c("All", "A", "B")
    
  } # end of if (!is.null(groups))
  
  use_global_parameters <- is.list(dur) &&
    all(c("value", "unit") %in% names(dur)) &&
    !any(sapply(dur, is.list))
  
  design <- movedesign_input(list(
    data = data,
    data_type = "selected",
    get_species = species,
    n_individuals = as.numeric(n_individuals),
    dur = dur,
    dti = dti,
    error = error,
    error_m = error_m,
    prob_failure = prob_failure,
    prob_fixsuccess = prob_fixsuccess,
    use_global_parameters = use_global_parameters,
    add_ind_var = add_individual_variation,
    grouped = ifelse(!is.null(groups), TRUE, FALSE),
    groups = groups,
    group_labels = group_labels,
    set_target = set_target,
    which_meta = which_meta,
    which_m = which_m,
    parallel = parallel,
    fitList = fitList,
    meanfitList = meanfitList,
    sigma = sigma,
    tau_p = tau_p,
    tau_v = tau_v,
    mu = mu,
    seed = seedInit))
  
  return(design)
}


#' @title Run study design workflow
#' 
#' @description
#' The main workhorse of the `movedesign` workflow. Runs one full round
#' of simulation and analyses to evaluate whether the design meets its
#' estimation targets. Call this function once your design has been
#' built using [md_prepare()] for empirical data, or [md_simulate()]
#' for user-specified parameters.
#' 
#' Because a single run is subject to stochastic
#' variation, treat outputs from [md_run()] as exploratory, and use
#' [md_replicate()] for more robust inferences (as it aggregates
#' results across multiple replicates).
#' 
#' @param design An object of class `movedesign_input`, as returned by
#'   [md_prepare()] or [md_simulate()].
#' 
#' @param trace Logical. If `TRUE` (default), prints progress messages
#'   and elapsed time for each step. Set to `FALSE` for silent execution.
#' 
#' @param .seeds (Optional) List of integer seeds, one per individual,
#'   used to reproduce a previous run exactly.
#'   Seeds from a prior run are stored in the `$seedList` slot of the
#'   object returned by this function. Leave as `NULL` (default) for
#'   a fresh run with automatically generated seeds.
#' 
#' @return
#' An object of class `movedesign_processed`, accepted by
#' downstream functions such as [md_plot_preview()],
#' or [md_compare_preview()].
#' 
#' @details
#' Progress messages are printed by default.
#' Every individual simulation is assigned a unique random
#' seed, stored in `$seedList` of the returned object.
#' Passing that list to `.seeds` in a subsequent call
#' reproduces the run exactly. This is particularly useful
#' when replicating a result first produced in the Shiny
#' app.
#' 
#' Typical workflow:
#' \itemize{
#'   \item Prepare a study design with [md_prepare()].
#'   \item Run all simulations and analyses with [md_run()].
#'   \item Summarize or plot outputs from the returned object.
#' }
#' 
#' @seealso
#' [md_prepare()] and [md_simulate()] to build the input
#' object. [md_replicate()] to run the workflow multiple
#' times and aggregate results, which is recommended over
#' a single [md_run()] call for any final design
#' evaluation.
#' [md_plot_preview()] and [md_compare_preview()] to inspect
#' or compare these preliminary outputs.
#' 
#' @examples
#' if(interactive()) {
#' 
#' input <- md_prepare(
#'   data = buffalo,
#'   models = models,
#'   species = "buffalo",
#'   n_individuals = 5,
#'   dur = list(value = 1, unit = "month"),
#'   dti = list(value = 1, unit = "day"),
#'   add_individual_variation = FALSE,
#'   set_target = "hr",
#'   which_meta = "mean")
#' 
#' output <- md_run(input)
#' }
#' 
#' @family workflow_steps
#' @export
md_run <- function(design,
                   trace = TRUE,
                   .seeds = NULL) {
  
  if (!inherits(design, "movedesign")) {
    stop(paste("The object must be of class 'movedesign'.",
               "Run md_prepare() first."))
  }
  
  if (!is.logical(trace) ||
      length(trace) != 1L ||
      is.na(trace)) {
    stop("'trace' must be TRUE or FALSE.",
         call. = FALSE)
  }
  
  if (is.null(design$dur) || is.null(design$dti)) {
    stop(paste(
      "No sampling schedule set on this design.",
      "\n  Set both, or call `md_optimize()` instead."),
      call. = FALSE)
  }
  
  if (is.null(design$error_m)) design$error_m <- 0
  if (is.null(design$prob_failure)) design$prob_failure <- 0
  if (is.null(design$prob_fixsuccess)) design$prob_fixsuccess <- 1
  
  start_total <- Sys.time()
  
  if (trace) writeLines(paste0(
    crayon::yellow("  \u2015\u2015\u2015\u2015\u2015\u2015"),
    " Simulating ", crayon::yellow("data"), "..."))
  if (trace) start <- Sys.time()
  
  m <- as.integer(design$n_individuals)
  design$simList <- vector("list", m)
  design$seedList <- vector("list", m)
  design$simfitList <- vector("list", m)
  design$akdeList <- vector("list", m)
  design$ctsdList <- vector("list", m)
  
  nms <- list()
  for (i in seq_len(m)) {
    
    if (is.null(.seeds)) {
      seed0 <- generate_seed(nms)
    } else {
      seed0 <- .seeds[[i]]
    }
    
    if (design$grouped) {
      if (i %% 2 == 0) next
      
      tmp <- simulating_data(design, seed0)
      
      design$simList[[i]] <- tmp[[1]]
      design$simList[[i + 1]] <- tmp[[2]]
      
      design$groups[[2]][["A"]] <- c(
        as.character(design$groups[[2]]$A),
        as.character(seed0))
      design$groups[[2]][["B"]] <- c(
        as.character(design$groups[[2]]$B),
        as.character(seed0 + 1))
      nms[[i]] <- seed0
      nms[[i + 1]] <- seed0 + 1
      
    } else {
      
      design$simList[[i]] <- simulating_data(design, seed0)[[1]]
      nms[[i]] <- seed0
      
    }
  }
  
  design$seedList <- nms
  names(design$simList) <- names(design$seedList) <- nms
  if (trace) .msg_time(start, "        Run time: ")
  
  # If there is data loss:
  
  design$simList <- .trigger_fix_success(
    design$simList, prob = design$prob_fixsuccess)
  
  # If there is tag failure:
  
  tmp <- .trigger_disruption(
    design$simList, fail_prob = design$prob_failure)
  devices_failed <- tmp[[2]]
  design$simList <- tmp[[1]]
  
  # If there are errors associated with each location:
  
  if (design$error_m > 0)
    design$simList <- suppressMessages(.trigger_error(
      design$simList, error = design$error_m))
  
  if (trace) writeLines(paste0(
    crayon::yellow("  \u2015\u2015\u2015\u2015\u2015\u2015"),
    " Fitting ", crayon::yellow("movement models"), "..."))
  if (trace) start <- Sys.time()
  
  design$simfitList <- fitting_models(
    design$simList, parallel = design$parallel)
  names(design$simfitList) <- names(design$simList)
  if (trace) .msg_time(start, "        Run time: ")
  gc()
  
  if ("hr" %in% design$set_target) {
    
    if (trace) writeLines(paste0(
      crayon::yellow("  \u2015\u2015\u2015\u2015\u2015\u2015"),
      " Estimating ", crayon::yellow("home range"), "..."))
    if (trace) start <- Sys.time()
    design$akdeList <- estimate_hr(design)
    if (trace) .msg_time(start, "        Run time: ")
  }
  
  if ("ctsd" %in% design$set_target) {
    if (trace) writeLines(paste0(
      crayon::yellow("  \u2015\u2015\u2015\u2015\u2015\u2015"),
      " Estimating ", crayon::yellow("speed"), "..."))
    if (trace) start <- Sys.time()
    design$ctsdList <- estimate_speed(design)
    if (trace) .msg_time(start, "        Run time: ")
  }
  
  if ("ctsd" %in% design$set_target) {
    
    n_total <- design$n_individuals
    is_finite <- !.check_for_inf_speed(design$ctsdList)
    n_valid <- sum(is_finite)
    
    if (n_valid == 0)
      stop("The movement model is fractal in all simulations.")
    
    if (n_total >= 2L && n_valid < 2L)
      stop(paste(
        "Only one individual has a finite speed estimate; the",
        "movement model was fractal for the rest.",
        "\n  Population-level inference needs at least two.",
        "\n  Shorten the sampling interval, or add tags."),
        call. = FALSE)
    
    n_fractal <- n_total - n_valid
    
    if (n_fractal > 0) {
      warning(paste0(
        "The movement model is fractal in ",
        n_fractal, " out of ", n_total, " simulations."),
        call. = FALSE)
    }
  }
  
  # message("\nExecution ended: ",
  #         crayon::yellow(crayon::bold(
  #           format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"))))
  
  # .msg_time(start_total, " Elapsed time: ")
  
  return(movedesign_processed(list(
    data = design$data,
    get_species = design$get_species,
    data_type = design$data_type,
    n_individuals = design$n_individuals,
    dur = design$dur,
    dti = design$dti,
    use_global_parameters = design$use_global_parameters,
    add_ind_var = design$add_ind_var,
    grouped = design$grouped,
    groups = design$groups,
    set_target = design$set_target,
    which_meta = design$which_meta,
    parallel = design$parallel,
    fitList = design$fitList,
    meanfitList = design$meanfitList,
    sigma = design$sigma,
    tau_p = design$tau_p,
    tau_v = design$tau_v,
    mu = design$mu,
    simList = design$simList,
    seedInit = design$seed,
    seedList = design$seedList,
    simfitList = design$simfitList,
    akdeList = design$akdeList,
    ctsdList = design$ctsdList)))
  
}


#' @title Merge multiple simulation outputs
#' 
#' @description
#' Pools two or more [md_run()] outputs into a single
#' `movedesign_processed` object by concatenating all simulated
#' individuals, fitted models, and seeds. The merged object behaves
#' exactly as if all individuals had been simulated in one call:
#' if each input contains 5 individuals, the merged output contains
#' 10.
#' 
#' The distinction from [md_stack()] is important. `md_merge()`
#' treats all inputs as parts of one larger dataset; replicate
#' identity is lost and individual counts accumulate. [md_stack()]
#' instead assigns a replicate ID to each [md_run()] output and
#' aggregates population-level inference across them, keeping each
#' run as a separate replicate.
#' 
#' Call `md_merge()` directly only when you have run [md_run()]
#' separately and need to pool the raw outputs before downstream
#' analyses.
#' 
#' @param x Either a list of `movedesign_processed` objects, or the
#'   first of multiple objects passed individually. All objects must
#'   share the same `set_target` and sampling parameters.
#' 
#' @param ... Reserved for internal use.
#' 
#' @details
#' Before merging, all inputs are checked for consistent metadata
#' (e.g. `dur`, `dti`, `set_target`). Movement timescale parameters
#' (`tau_p`, `tau_v`) are compared after rounding to one decimal
#' place, to tolerate minor numerical differences arising from
#' separate model fitting runs. If any field mismatches are found,
#' the function stops with an informative message listing the
#' affected fields.
#' 
#' @return
#' A single `movedesign_output` object that contains all merged
#' simulation outputs and inherits metadata from the first input
#' object.
#' 
#' @examples
#' if (interactive()) {
#' 
#'   data(buffalo)
#'   input <- md_prepare(
#'     data = buffalo,
#'     models = models,
#'     species = "buffalo",
#'     n_individuals = 5,
#'     dur = list(value = 1, unit = "month"),
#'     dti = list(value = 1, unit = "day"),
#'     add_individual_variation = FALSE,
#'     set_target = "hr",
#'     which_meta = "mean")
#' 
#'   output1 <- md_run(input)
#'   output2 <- md_run(input)
#' 
#'   # Both of the following are equivalent:
#' 
#'   md_merge(output1, output2)
#'   md_merge(list(output1, output2))
#' 
#' }
#' 
#' @seealso
#'   [md_prepare],
#'   [md_run]
#' 
#' @export
md_merge <- function(x, ...) {
  
  dots <- list(...)
  .ignore_mismatch <- dots[[".ignore_mismatch"]] %||% FALSE
  extra <- if (is.null(names(dots))) {
    dots } else {  dots[is.na(names(dots)) | names(dots) == ""] }
  
  outs <- if (
    is.list(x) &&
    length(x) > 0L &&
    inherits(x[[1L]], c("movedesign_processed",
                        "movedesign_output"))) {
    x
  } else {
    c(list(x), extra)
  }
  
  if (length(outs) == 1 &&
      is.list(outs[[1]]) &&
      all(sapply(outs[[1]], is.list))) {
    outs <- outs[[1]]
  }
  
  data_type <- outs[[1]]$data_type
  
  class_list <- vapply(outs, function(x)
    if (is.list(x) && length(class(x)) > 0)
      class(x)[1] else NA_character_, character(1))
  
  allowed_classes <- c("movedesign_processed",
                       "movedesign_output")
  if (!all(class_list %in% allowed_classes)) {
    stop(
      "All inputs to md_merge() must be of class ",
      "'movedesign_processed' or 'movedesign_output'.\n",
      "Offending element(s): ",
      paste(which(!class_list %in% allowed_classes),
            collapse = ", "))
  }
  
  if (!all(sapply(outs, is.list))) {
    stop("All elements must be outputs from 'movedesign' functions.")
  }
  
  required_fields <- c("simList", "simfitList", "seedList")
  for (f in required_fields) {
    if (!all(sapply(outs, function(x) f %in% names(x)))) {
      stop(sprintf("Missing field '%s' in one or more inputs.", f))
    }
  }
  
  set_target_all <- unique(unlist(lapply(outs, `[[`, "set_target")))
  if (!all(set_target_all %in% c("hr", "ctsd", "none"))) {
    stop("Unknown target(s) in `set_target`.")
  }
  
  # Pull shared metadata from first entry:
  metadata_fields <- c(
    "data", "data_type",
    "get_species", "n_individuals",
    "dur", "dti",
    "error", "error_m",
    "prob_failure", "prob_fixsuccess",
    "add_ind_var",
    "grouped", "groups",
    "set_target", "which_meta", "parallel",
    "sigma", "tau_p", "tau_v", "mu"
  )
  
  # Helper function to compare metadata element-wise:
  find_mismatches <- function(metadatas) {
    ref <- metadatas[[1]]
    n <- length(metadatas)
    mismatches <- vector("list", length(metadata_fields))
    names(mismatches) <- metadata_fields
    
    for (field in metadata_fields) {
      vals <- lapply(metadatas, `[[`, field)
      
      if (field %in% c("tau_p", "tau_v")) {
        ref_val <- round(ref[[field]]$All$value, 1)
        
        if (data_type != "simulated") {
          identicals <- vapply(vals[-1], function(v) {
            if (is.null(v)) return(FALSE)
            all(round(v$All$value, 1) == ref_val)
          }, logical(1))
        } else {
          identicals <- vapply(vals[-1], function(v) {
            if (is.null(v)) return(FALSE)
            all(round(v$All$value, 1) == ref_val, na.rm = TRUE)
          }, logical(1))
          
        }
        
      } else {
        identicals <- vapply(vals[-1], function(v)
          identical(v, vals[[1]]), logical(1))
      }
      
      if (!all(identicals)) {
        mismatches[[field]] <- vals
        if (field %in% c("tau_p", "tau_v")) {
          stop(sprintf(
            "Metadata field '%s' does not match at precision 0.1",
            field))
        }
      } else {
        mismatches[[field]] <- NULL
      }
    }
    
    Filter(Negate(is.null), mismatches)
  }
  
  # Extract metadata:
  metadatas <- lapply(outs, function(x) x[metadata_fields])
  
  # Check and stop if mismatches exist:
  mismatched_elements <- NULL
  if (!.ignore_mismatch) {
    mismatched_elements <- find_mismatches(metadatas)
  }
  
  if (length(mismatched_elements) > 0 && !.ignore_mismatch) {
    mismatched_names <- names(mismatched_elements)
    stop(
      "Metadata mismatch across simulation outputs. Merge aborted.\n",
      "Mismatched fields: ",
      paste(mismatched_names, collapse = ", "), "\n",
      "Inspect elements in `mismatched_elements` for more detail."
    )
  }
  
  # Helper to merge and sequentially rename list elements:
  .merge_named_lists <- function(outs, field) {
    lists <- lapply(outs, `[[`, field)
    merged <- do.call(c, lists)
    
    names(merged) <- unlist(Map(function(x, i) {
      nm <- names(x)
      n <- length(x)
      
      if (is.null(nm) || all(nm == "") || all(is.na(nm))) {
        paste0(seq_len(n))
      } else {
        nm[is.na(nm) | nm == ""] <- seq_len(n)[is.na(nm) | nm == ""]
        paste0(nm)
      }
    }, lists, seq_along(lists)))
    
    merged
  }
  
  # Merge core simulation outputs
  combined_simList <- .merge_named_lists(outs, "simList")
  combined_seedList <- .merge_named_lists(outs, "seedList")
  combined_simfitList <- .merge_named_lists(outs, "simfitList")
  
  # Merge optional outputs
  combined_akdeList <- if (
    "hr" %in% set_target_all &&
    all(sapply(outs, function(x) "akdeList" %in% names(x)))) {
    .merge_named_lists(outs, "akdeList")
  } else NULL
  
  combined_ctsdList <- if (
    "ctsd" %in% set_target_all &&
    all(sapply(outs, function(x) "ctsdList" %in% names(x)))) {
    .merge_named_lists(outs, "ctsdList")
  } else NULL
  
  meta <- outs[[1]][metadata_fields]
  meta$meanfitList <- outs[[1]]$meanfitList
  meta$n_tags_total <- length(combined_simList)
  
  out <- c(meta, list(
    simList = combined_simList,
    simfitList = combined_simfitList,
    seedList = combined_seedList,
    akdeList = combined_akdeList,
    ctsdList = combined_ctsdList
  ))
  
  out[sapply(out, is.null)] <- NULL
  class(out) <- "movedesign_processed"
  
  return(out)
}


#' @title Stack simulation outputs as replicates
#' 
#' @description
#' Assigns a replicate ID to each [md_run()] output, re-runs
#' population-level resampling for each, and aggregates inference
#' results into a unified output. Calling `md_stack()` on
#' a list of `n` [md_run()] outputs produces the same result as
#' calling [md_replicate()] with `n_replicates = n`.
#' 
#' Use this function when the [md_run()] calls have already been
#' made; for example, when runs were executed in parallel outside
#' the standard workflow, or recovered after an interruption.
#' 
#' The distinction from [md_merge()] is important. [md_merge()]
#' pools all inputs into one larger dataset (*e.g.*, if each run has
#' `5` individuals, the output has `10`), and the design corresponds
#' to a single replicate.
#' `md_stack()` assigns each run a separate replicate ID:
#' number of individuals does not accumulate, and population-level
#' inference is aggregated across replicates.
#' 
#' @param obj A list of `movedesign_processed` objects, each
#'   returned by [md_run()]. All objects must share the same
#'   `set_target`, `dur`, and `dti`.
#' 
#' @param error_threshold Numeric. The acceptable error
#'   threshold used when summarising estimation performance across
#'   replicates (e.g. `0.05` for 5%).
#' 
#' @param ... Reserved for internal use.
#' 
#' @return
#' A list of class `movedesign_output`.
#' 
#' @export
md_stack <- function(obj, error_threshold = 0.05, ...) {
  
  dots <- list(...)
  
  if (!is.list(obj)) {
    stop("Object must be a list.")
  }
  
  if (is.null(dots[[".ignore_mismatch"]])) {
    .ignore_mismatch <- FALSE
  } else {
    .ignore_mismatch <- dots[[".ignore_mismatch"]]
  }
  
  n_replicates <- length(obj)
  
  outputs <- list()
  for (i in seq_along(obj)) {
    
    outputs[[i]] <- run_meta_resamples(
      obj[[i]], set_target = obj[[i]]$set_target,
      iter_step = 1,
      subpop = obj[[i]]$grouped,
      randomize = FALSE,
      trace = FALSE,
      .automate_seq = FALSE)
    outputs[[i]]$sample <- i
    
  }
  
  if (length(outputs) > 0) {
    summary <- data.table::rbindlist(
      outputs, fill = TRUE, idcol = "replicate")
  } else {
    summary <- data.table::data.table()
  }
  
  if (length(obj) > 0) {
    
    if (obj[[1]]$grouped) {
      group_keys <- c("A", "B")
      common_names <- obj[[1]]$groups[[1]]
      merged_ids <- lapply(obj, function(x) x$groups[[2]])
      merged_ids <- Reduce(
        function(x, y) Map(c, x, y), merged_ids)
      
      for (x in seq_along(obj)) {
        obj[[x]]$groups <- list(common_names, merged_ids)
      }
    }
    
    merged <- md_merge(obj, .ignore_mismatch = .ignore_mismatch)
    class(merged) <- unique(c("movedesign_output", class(merged)))
  } else {
    merged <- NULL
  }
  
  merged$n_replicates <- n_replicates
  
  out <- structure(
    list(data = merged,
         summary = summary,
         error_threshold = error_threshold), class = "movedesign")
  class(out) <- unique(c("movedesign_output", class(out)))
  return(out)
  
}


#' @title Replicate study design workflow and aggregate outputs
#' 
#' @description
#' Runs the full `movedesign` workflow multiple times and aggregates
#' outputs across independent replicates. Use this function after
#' [md_run()] to quantify how stochasticity and design choices affect
#' estimation performance, and to produce the robust, replicated
#' results needed for a reliable design evaluation. Use [md_check()]
#' afterwards to assess whether enough replicates have been run for
#' stable inference.
#' 
#' Can also extend a previous run of [md_replicate()]: passing an
#' existing `movedesign_output` object appends new replicates to the
#' existing outputs rather than starting over.
#' 
#' @param obj An object of class `movedesign_input`, as returned by
#'   [md_prepare()] or [md_simulate()], or a `movedesign_output`
#'   object from a previous call of this function. Passing a
#'   `movedesign_output` appends `n_replicates` to
#'   the existing results.
#' 
#' @param n_replicates A single positive integer. The number of
#'   independent replicates to run. Must be at least `5`. Start with
#'   a modest number (*e.g.*, `20`), then use [md_check()] to assess
#'   convergence. If convergence has not been reached, pass the
#'   output back to this function to append more replicates.
#' 
#' @param verbose Logical. If `TRUE` (default), evaluates
#'   population-level inference at every *population* sample size
#'   up to `n_individuals`, saving results at each step. This shows how
#'   estimation performance changes as sample size grows. If `FALSE`,
#'   inference is run only once at the maximum sample size defined
#'   by `n_individuals` in [`md_prepare()`].
#' 
#' @param trace Logical. If `TRUE` (default), prints progress and
#'   timing messages to the console for each replicate. Set to `FALSE`
#'   for silent execution.
#' 
#' @param parallel Logical. If `TRUE`, runs replicates in parallel.
#'   Defaults to `FALSE`. Not supported on Windows, where execution
#'   falls back to sequential automatically.
#' 
#' @param error_threshold Numeric. The acceptable error
#'   threshold used when summarising estimation performance across
#'   replicates (e.g. `0.05` for 5%).
#' 
#' @param ncores Integer. Number of CPU cores to use when
#'   `parallel = TRUE`. Defaults to all available cores via
#'   [parallel::detectCores()]. Ignored when `parallel = FALSE` or
#'   on Windows.
#' 
#' @param .seed (Optional) A single integer, expanded into the full
#'   seed stream: one seed per tag, per replicate. Defaults to `NULL`,
#'   which falls back to a new seed.
#' 
#' @param auto_replicate Logical. If `TRUE`, the replicate count
#'   needed to settle the verdict is computed once from the run
#'   just completed, and that many further replicates are added in
#'   a single extension. Defaults to `FALSE`.
#' 
#' @param auto_max Integer. Largest total replicate count
#'   `auto_replicate` will ask for. Beyond it no replicates are
#'   added and the reason is reported. Defaults to `100`.
#' 
#' @param ... Reserved for internal use.
#' 
#' @return
#' An object of class `movedesign_output`, accepted by [md_check()],
#' [md_plot()], and [md_plot_replicates()].
#' 
#' @details
#' If the function is
#' interrupted, it returns all results completed up to that point
#' rather than discarding them. This makes it safe to stop a long run
#' early and still retrieve partial results.
#' 
#' ## Parallel processing
#' 
#' Setting `parallel = TRUE` can substantially reduce runtime for
#' large replication runs.
#' 
#' ## Appending replicates
#' 
#' Passing a `movedesign_output` object as `obj` adds new
#' replicates to the existing results. This is useful when an
#' initial run needs more replicates for stable inference without
#' discarding completed work.
#' 
#' ## Assessing convergence
#' 
#' There is no universal rule for how many replicates are sufficient.
#' After an initial run, use [md_check()] to evaluate whether the
#' cumulative mean of the tracked error metric has stabilised across
#' replicates. If convergence has not been reached, pass the returned
#' `movedesign_output` object back to [md_replicate()] to append
#' more replicates without discarding completed work. Repeat until
#' [md_check()] confirms convergence.
#' 
#' @seealso
#'   [md_prepare()] and [md_simulate()] to build the input object.
#'   [md_run()] for a single exploratory run before committing to
#'   full replication.
#'   [md_check()] to assess whether cumulative estimation error has
#'   stabilised across replicates (the recommended criterion for
#'   deciding when enough replicates have been run).
#'   [md_plot()] and [md_plot_replicates()] to visualize outputs.
#' 
#' @examples
#' if (interactive()) {
#' 
#'   data(buffalo)
#'   input <- md_prepare(
#'     data = buffalo,
#'     models = models,
#'     species = "buffalo",
#'     n_individuals = 5,
#'     dur = list(value = 1, unit = "month"),
#'     dti = list(value = 1, unit = "day"),
#'     add_individual_variation = TRUE,
#'     grouped = FALSE,
#'     set_target = "hr",
#'     which_meta = "mean")
#' 
#'   output <- md_replicate(input, n_replicates = 5)
#'   md_check(output)
#' 
#'   # Append more replicates to an existing result:
#'   output <- md_replicate(output, n_replicates = 10)
#' }
#' 
#' @family workflow_steps
#' @export
md_replicate <- function(obj,
                         n_replicates,
                         verbose = TRUE,
                         trace = TRUE,
                         parallel = FALSE,
                         error_threshold = 0.05,
                         ncores = parallel::detectCores(),
                         auto_replicate = FALSE,
                         auto_max = 100L,
                         .seed = NULL,
                         ...) {
  
  stopifnot(is.numeric(n_replicates) && n_replicates > 0)
  
  if (!is.logical(auto_replicate) ||
      length(auto_replicate) != 1L ||
      is.na(auto_replicate)) {
    stop("'auto_replicate' must be TRUE or FALSE.", call. = FALSE)
  }
  
  if (!is.numeric(auto_max) ||
      length(auto_max) != 1L ||
      !is.finite(auto_max) ||
      auto_max < 1) {
    stop("'auto_max' must be a single positive number.",
         call. = FALSE)
  }
  
  is_input <- inherits(obj, "movedesign_input")
  is_output <- inherits(obj, "movedesign_output")
  
  dots <- list(...)
  .override <- dots[[".override"]] %||% FALSE
  
  if (!is_input && !is_output) {
    stop("`obj` must be a `movedesign_input` ",
         "or `movedesign_output` object.")
  }
  
  if (is_output) {
    base_input <- obj$input
    existing_out <- obj$data
    existing_meta <- obj$summary
    offset <- as.integer(obj$data$n_replicates %||% 0L)
    
  } else {
    if (!.override && n_replicates < 5)
      stop("`n_replicates` must be set to at least 5.")
    
    base_input <- obj
    existing_out <- NULL
    existing_meta <- NULL
    offset <- 0
  }
  
  n_per_rep <- as.integer(base_input$n_individuals)
  n_replicates <- as.integer(n_replicates)
  
  seeds <- NULL
  seed_from <- .seed %||% base_input$seed
  
  if (!is.null(seed_from) &&
      is.numeric(seed_from) &&
      length(seed_from) == 1L &&
      is.finite(seed_from)) {
    
    n_total <- (offset + n_replicates) * n_per_rep
    stream <- .md_seed_stream(seed_from, n_total)
    
    if (!is.null(stream) && length(stream) == n_total) {
      seeds <- stream[(offset * n_per_rep + 1L):n_total]
    }
  }
  
  .worker <- function(i) {
    rep_id <- offset + i
    
    if (trace) writeLines(paste0(
      crayon::yellow("  \u2015\u2015\u2015"),
      " Replicate ", crayon::yellow(rep_id), " out of ",
      crayon::yellow(offset + n_replicates)))
    
    seeds_i <- NULL
    if (!is.null(seeds)) {
      idx <- ((i - 1L) * n_per_rep + 1L):(i * n_per_rep)
      seeds_i <- as.list(seeds[idx])
    }
    
    rep_input <- base_input
    if (isTRUE(parallel)) rep_input$parallel <- FALSE
    
    out <- md_run(rep_input, trace = trace, .seeds = seeds_i)
    
    set_m <- if (verbose) NULL else base_input$n_individuals
    meta <- run_meta_resamples(out,
                               set_target = base_input$set_target,
                               subpop = base_input$grouped,
                               .m = set_m)
    
    return(list(out = out, meta = meta))
  }
  
  outList <- vector("list", n_replicates)
  metaList <- vector("list", n_replicates)
  completed <- 0
  
  start_total <- Sys.time()
  message("Execution started: ",
          crayon::yellow(crayon::bold(
            format(start_total, "%Y-%m-%d %H:%M:%S %Z"))))
  
  tryCatch({
    
    sysname <- Sys.info()[["sysname"]]
    if (sysname != "Windows" && parallel) {
      
      tmp <- parallel::mclapply(
        seq_len(n_replicates),
        .worker, mc.cores = ncores)
      
      for (i in seq_len(n_replicates)) {
        outList[[i]] <- tmp[[i]]$out
        metaList[[i]] <- tmp[[i]]$meta
        completed <- i
      }
      
    } else if (sysname == "Windows" && parallel) {
      
      cl <- parallel::makeCluster(ncores)
      tmp <- tryCatch(parallel::parLapply(
        cl, seq_len(n_replicates), .worker),
        finally = parallel::stopCluster(cl))
      
      for (i in seq_len(n_replicates)) {
        outList[[i]] <- tmp[[i]]$out
        metaList[[i]] <- tmp[[i]]$meta
        completed <- i
      }
      
    } else {
      
      if (!trace)
        pb <- utils::txtProgressBar(
          min = 0, max = n_replicates, style = 3)
      
      for (i in seq_len(n_replicates)) {
        out <- .worker(i)
        outList[[i]] <- out$out
        metaList[[i]] <- out$meta
        completed <- i
        if (!trace) utils::setTxtProgressBar(pb, i)
      }
      
      if (!trace) close(pb)
      
    }
    
    TRUE
    
  }, interrupt = function(e) {
    
    if (!is_output) {
      message(.msg(sprintf(
        "\nUser interrupt detected. Returning %s out of %s results.",
        completed, n_replicates), "error"))
    } else {
      message(.msg(sprintf(
        "User interrupt detected. Returning %s new replicates.",
        completed), "error"))
    }
    
    FALSE
    
  })
  
  # Remove NULL elements (if interrupted):
  outList <- outList[seq_len(completed)]
  metaList <- metaList[seq_len(completed)]
  
  if (length(metaList) > 0) {
    new_meta <- data.table::rbindlist(
      metaList, fill = TRUE, idcol = "replicate")
  } else {
    new_meta <- data.table::data.table()
  }
  
  if (!is.null(existing_meta)) {
    new_meta$replicate <- new_meta$replicate +
      max(existing_meta$replicate)
    summary <- data.table::rbindlist(
      list(existing_meta, new_meta), fill = TRUE)
  } else {
    summary <- new_meta
  }
  
  if (length(outList) > 0) {
    
    if (base_input$grouped) {
      
      group_keys <- c("A", "B")
      init_names <- outList[[1]]$groups[[1]]
      merged_ids <- lapply(outList, function(x) x$groups[[2]])
      merged_ids <- Reduce(
        function(x, y) Map(c, x, y), merged_ids)
      
      for (x in seq_along(outList)) {
        outList[[x]]$groups <- list(init_names, merged_ids)
      }
    }
    
    if (!is.null(existing_out)) {
      merged <- md_merge(c(list(existing_out), outList),
                         .ignore_mismatch = TRUE)
    } else {
      merged <- md_merge(outList)
    }
    
    class(merged) <- unique(c("movedesign_output", class(merged)))
    
  } else {
    
    merged <- NULL
    
  }
  
  if (trace) {
    
    message(.msg(sprintf(
      "Replication completed! %s replicates merged.",
      completed), "success"))
    
    if (completed < n_replicates) {
      message(.msg(sprintf(
        "Warning: Only %s out of %s replicates were run.",
        completed, n_replicates), "warning"))
    }
    
    message(.msg(
      sprintf("Total number of simulations: %s",
              if (!is.null(merged))
                length(merged$simList) else 0), "success"))
  }
  
  if (!is.null(merged))
    merged$n_replicates <- offset + completed
  
  message("\nExecution ended: ",
          crayon::yellow(crayon::bold(
            format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"))))
  
  .msg_time(start_total, " Elapsed time: ")
  
  out <- structure(
    list(input = base_input,
         data = merged,
         summary = summary,
         error_threshold = error_threshold,
         verbose = verbose), class = "movedesign")
  class(out) <- unique(c("movedesign_output", class(out)))
  
  if (isTRUE(auto_replicate) && completed > 0L) {
    
    chk <- tryCatch(
      suppressWarnings(md_check(
        out, error_threshold = error_threshold, plot = FALSE)),
      error = function(e) NULL)
    
    if (!is.null(chk)) {
      
      plan <- .md_auto_target(
        chk$diagnostics_table,
        n_reps = offset + completed,
        n_max = as.integer(auto_max))
      
      message(plan$reason)
      
      if (plan$more > 0L) {
        return(md_replicate(
          out,
          n_replicates = plan$more,
          verbose = verbose,
          trace = trace,
          parallel = parallel,
          error_threshold = error_threshold,
          ncores = ncores,
          auto_replicate = FALSE,
          .seed = .seed))
      }
    }
  }
  
  return(out)
}


#' @title Preview plot for movedesign workflow outputs (single replicate)
#' 
#' @description
#' Generates a quick visualization of relative error for home range or
#' movement speed estimation from a single replicate of a movedesign
#' workflow.
#' The plot can display either the estimates from that replicate for a
#' random combination of individuals, or, when resampling is enabled,
#' summaries derived from repeated draws of individuals at each population
#' sample size (based on the specified number of resamples).
#' 
#' This functions shows preliminary outputs for a single stochastic run
#' from [md_run()] (a `movedesign_processed` object) and should not be
#' used to evaluate study design by itself. Instead, users should run
#' [md_replicate()] and check for convergence with [md_check()].
#' 
#' @param obj An object of class `movedesign_processed`, as returned
#'   by [md_run()].
#' 
#' @param n_resamples A single positive integer. The number of
#'   random combinations of individuals generated at each population
#'   sample size. Each combination produces one population-level
#'   estimate. Set to `NULL` to plot raw estimates without
#'   resampling.
#' 
#' @param error_threshold Numeric. Relative error threshold shown as
#'   a reference line in the plot (e.g. `0.05` for 5%).
#' 
#' @param pal A character vector of two colors, used for estimates
#'   within and outside the error threshold respectively.
#'   Defaults to `c("#007d80", "#A12C3B")`.
#' 
#' @param ... Reserved for internal use.
#' 
#' @return
#' A `ggplot` object. Displays relative error as a function of
#' population sample size, with point estimates, confidence
#' intervals, and a horizontal reference line at `error_threshold`.
#' 
#' @details
#' This plot summarizes a single replicate, so it is subject to
#' stochastic variation. The plot shown here may look very
#' different with another run of the same design. Use [md_replicate()]
#' to aggregate results across many independent runs, and [md_check()]
#' to confirm that estimates have stabilised before drawing conclusions.
#' 
#' @examples
#' if (interactive()) {
#' 
#'   data(buffalo)
#'   input <- md_prepare(
#'     data = buffalo,
#'     models = models,
#'     species = "buffalo",
#'     n_individuals = 5,
#'     dur = list(value = 1, unit = "month"),
#'     dti = list(value = 1, unit = "day"),
#'     add_individual_variation = FALSE,
#'     grouped = TRUE,
#'     set_target = "hr",
#'     which_meta = "mean")
#' 
#'   output <- md_run(input)
#'   md_plot_preview(output, error_threshold = 0.05)
#' }
#' 
#' @seealso
#'   [md_run()] to generate the input object.
#'   [md_replicate()] for robust outputs based on multiple replicates.
#'   [md_check()] to assess convergence across replicates.
#' 
#' @export
md_plot_preview <- function(obj,
                            n_resamples = NULL,
                            error_threshold = 0.05,
                            pal = c("#007d80", "#A12C3B"),
                            ...) {
  
  dots <- list(...)
  .seed <- dots[[".seed"]] %||% NULL
  resampled <- ifelse(is.null(n_resamples), FALSE, TRUE)
  
  n <- x <- y <- id <- NULL
  type <- group <- error <- error_sd <- NULL
  
  if (!inherits(obj, "movedesign_processed")) {
    stop(paste("Input must be a 'movedesign_processed'",
               "object from `md_run()`."))
  }
  
  if ("ctsd" %in% obj$set_target) {
    iter_step <- ifelse(
      sum(!.check_for_inf_speed(obj$ctsdList)) <= 16, 2, 4)
  } else {
    iter_step <- ifelse(length(obj$simList) <= 16, 2, 4)
  }
  
  # Run meta-analyses:
  
  if (resampled) {
    out <- run_meta_resamples(obj,
                              set_target = obj$set_target,
                              subpop = obj$grouped,
                              randomize = resampled,
                              max_draws = n_resamples,
                              trace = TRUE,
                              .automate_seq = TRUE,
                              .seed = .seed)
  } else {
    out <- run_meta(obj,
                    set_target = obj$set_target,
                    subpop = obj$grouped,
                    iter_step = iter_step,
                    trace = TRUE,
                    .seed = .seed)
  }
  
  out <- out %>%
    dplyr::mutate(
      dplyr::across(
        "type", ~factor(., levels = c("hr", "ctsd")))) %>%
    dplyr::mutate(
      overlaps = factor(
        abs(.data$error) <= error_threshold,
        levels = c(TRUE, FALSE)))
  
  max_draws <- max(unique(out$sample))
  
  max_m <- max(unique(out$m))
  only_one_m <- ifelse(length(unique(out$m)) == 1, TRUE, FALSE)
  if (only_one_m) {
    out$m <- factor(out$m)
    warning(paste0(
      "Only ", .msg("one", "danger"),
      " unique value of `m` detected per group.\n",
      "No resampling possible for this design.\n"),
      call. = FALSE)
  }
  
  dti <- fix_unit(obj$dti$value, obj$dti$unit)
  txt_tdi <- ifelse(dti$value == 1,
                    dti$unit, paste(dti$value, dti$unit))
  
  set_subtitle <- paste0(
    max_m, " tags, tracked for ",
    paste(obj$dur$value, obj$dur$unit), " every ",
    txt_tdi)
  
  grouped <- unique(out$is_grouped)
  set_target <- unique(out$type)
  
  label_threshold <- sprintf("%s%%", error_threshold * 100)
  labels_target <- c(
    "hr" = "Home range area estimation",
    "ctsd" = "Speed & distance estimation")
  
  if (resampled) {
    
    max_draws <- max(unique(out$sample))
    if (grouped) out <- dplyr::filter(out, group != "All")
    
    out_mean <- .summarize_error(out, error_threshold = error_threshold)
    label_ci <- sprintf("%g%%", unique(out_mean$ci) * 100)
    
    m_resampled <- out_mean$m[out_mean$n > 1L]
    
    p <- out_mean %>%
      ggplot2::ggplot(
        ggplot2::aes(x = .data$m,
                     y = .data$error,
                     group = .data$group,
                     shape = .data$group,
                     color = .data$overlaps)) +
      
      ggplot2::geom_hline(
        yintercept = 0,
        linewidth = 0.3,
        linetype = "solid") +
      ggplot2::annotate(
        "rect",
        xmin = -Inf, xmax = Inf,
        ymin = -error_threshold,
        ymax = error_threshold,
        alpha = 0.05) +
      ggplot2::geom_hline(
        yintercept = c(-error_threshold, error_threshold),
        linetype = "dashed",
        linewidth = 0.35, alpha = 0.8) +
      ggplot2::annotate(
        "text",
        x = Inf, y = error_threshold,
        label = paste0("+", label_threshold),
        hjust = 1.08, vjust = -0.5,
        size = 3.2) +
      ggplot2::annotate(
        "text",
        x = Inf, y = -error_threshold,
        label = paste0("\u2212", label_threshold),
        hjust = 1.08, vjust = 1.5,
        size = 3.2) +
      
      { if (!only_one_m)
        ggplot2::geom_jitter(
          data = dplyr::filter(out, .data$m %in% m_resampled),
          mapping = ggplot2::aes(x = .data$m,
                                 y = .data$error,
                                 group = .data$group,
                                 shape = .data$group,
                                 color = .data$overlaps),
          position = ggplot2::position_jitterdodge(
            dodge.width = 0.4),
          color = "grey80", size = 3, alpha = 0.9) } +
      
      # Prediction intervals:
      ggplot2::geom_linerange(
        ggplot2::aes(ymin = .data$pred_lci,
                     ymax = .data$pred_uci),
        position = ggplot2::position_dodge(width = 0.5),
        linewidth = 3,
        alpha = 0.18,
        show.legend = FALSE) +
      
      # Confidence intervals:
      ggplot2::geom_linerange(
        ggplot2::aes(ymin = .data$error_lci,
                     ymax = .data$error_uci),
        position = ggplot2::position_dodge(width = 0.5),
        linewidth = 1.1,
        alpha = 0.55,
        show.legend = FALSE) +
      
      ggplot2::geom_point(
        position = ggplot2::position_dodge(width = 0.5),
        size = 4,
        show.legend = TRUE) +
      
      { if (length(set_target) > 1)
        ggplot2::facet_wrap(
          . ~ .data$type, scales = "free_y",
          labeller = ggplot2::labeller(type = labels_target))
      } +
      
      ggplot2::labs(
        title = "Design",
        subtitle = set_subtitle,
        x = "Population sample size",
        y = "Relative error (%)",
        color = sprintf(
          "Within error threshold (\u00B1%g%%)?",
          error_threshold * 100),
        caption = sprintf(
          paste0(
            "Wide bars: %s prediction interval  \u2022  ",
            "Narrow bars: %s confidence interval\n",
            "Based on %d resamples"),
          label_ci, label_ci, max_draws)) +
      
      { if (length(unique(out$m)) == 2) {
        ggplot2::scale_x_continuous(
          breaks = unique(out$m))
      } else if (!only_one_m) {
        ggplot2::scale_x_continuous(
          breaks = scales::breaks_pretty())
      }
      } +
      
      ggplot2::scale_y_continuous(
        labels = scales::percent,
        breaks = scales::breaks_pretty(),
        expand = ggplot2::expansion(mult = c(0.05, 0.10))) +
      ggplot2::scale_color_manual(
        values = c("TRUE" = pal[1], "FALSE" = pal[2]),
        # labels = c("TRUE" = "Yes", "FALSE" = "No"),
        drop = FALSE) +
      
      { if (grouped)
        ggplot2::scale_shape_manual(
          "Groups:", values = c(16, 17)) } +
      
      { if (grouped)
        ggplot2::guides(
          color = ggplot2::guide_legend(
            override.aes = list(
              shape = 22, size = 4,
              fill = c(pal[1], pal[2])))) } +
      
      .theme_movedesign_report()
    
    if (!grouped) p <- p + ggplot2::guides(shape = "none")
    
  } else {
    
    if (grouped) out <- dplyr::filter(out, group != "All")
    
    label_ci <- "95%"
    
    p <- out %>%
      ggplot2::ggplot(
        ggplot2::aes(x = .data$m,
                     y = .data$error,
                     shape = .data$group,
                     group = .data$group,
                     color = .data$overlaps)) +
      
      ggplot2::geom_hline(
        yintercept = 0,
        linewidth = 0.3,
        linetype = "solid") +
      ggplot2::annotate(
        "rect",
        xmin = -Inf, xmax = Inf,
        ymin = -error_threshold,
        ymax = error_threshold,
        alpha = 0.05) +
      ggplot2::geom_hline(
        yintercept = c(-error_threshold, error_threshold),
        linetype = "dashed",
        linewidth = 0.35, alpha = 0.8) +
      ggplot2::annotate(
        "text",
        x = Inf, y = error_threshold,
        label = paste0("+", label_threshold),
        hjust = 1.08, vjust = -0.5,
        size = 3.2) +
      ggplot2::annotate(
        "text",
        x = Inf, y = -error_threshold,
        label = paste0("\u2212", label_threshold),
        hjust = 1.08, vjust = 1.5,
        size = 3.2) +
      
      # Confidence intervals:
      ggplot2::geom_linerange(
        ggplot2::aes(ymin = .data$error_lci,
                     ymax = .data$error_uci),
        position = if (grouped)
          ggplot2::position_dodge(width = 0.5) else
            ggplot2::position_identity(),
        linewidth = 1.1,
        alpha = 0.55,
        show.legend = FALSE) +
      
      ggplot2::geom_point(
        position = if (grouped)
          ggplot2::position_dodge(width = 0.5) else
            ggplot2::position_identity(),
        size = 4,
        show.legend = TRUE) +
      
      { if (length(set_target) > 1)
        ggplot2::facet_wrap(
          . ~ .data$type, scales = "free_y",
          labeller = ggplot2::labeller(type = labels_target))
      } +
      
      ggplot2::labs(
        title = "Design",
        subtitle = set_subtitle,
        x = "Population sample size",
        y = "Relative error (%)",
        color = paste0("Within error threshold (\u00B1",
                       error_threshold * 100, "%)?"),
        caption = sprintf(
          "Narrow bars: %s confidence interval", label_ci)) +
      
      { if (length(unique(out$m)) == 2) {
        ggplot2::scale_x_continuous(
          breaks = unique(out$m),
          expand = ggplot2::expansion(mult = c(0.10, 0.10)))
      } else if (!only_one_m) {
        ggplot2::scale_x_continuous(
          breaks = scales::breaks_pretty(),
          expand = ggplot2::expansion(mult = c(0.10, 0.10)))
      }
      } +
      
      ggplot2::scale_y_continuous(
        labels = scales::percent,
        breaks = scales::breaks_pretty(),
        expand = ggplot2::expansion(mult = c(0.10, 0.10))) +
      ggplot2::scale_color_manual(
        values = c("TRUE" = pal[1], "FALSE" = pal[2]),
        drop = FALSE) +
      
      { if (grouped)
        ggplot2::scale_shape_manual(
          "Groups:", values = c(16, 17),
        ) } +
      
      { if (grouped)
        ggplot2::guides(
          color = ggplot2::guide_legend(
            override.aes = list(
              shape = 22, size = 4,
              fill = c(pal[1], pal[2])))) } +
      { if (grouped)
        ggplot2::guides(
          shape = ggplot2::guide_legend(
            override.aes = list(size = 4))) } +
      
      .theme_movedesign_report()
    
    if (!grouped) p <- p + ggplot2::guides(shape = "none")
    
  }
  
  if (resampled && obj$n_individuals < 15) {
    warning(
      crayon::bold("! PRELIMINARY RESULTS ONLY\n"),
      " This plot displays outputs from ",
      crayon::yellow(paste0(
        "1 replicate + ",
        length(unique(out$sample)), " resample(s)")),
      ".\n Results may change substantially",
      " with additional replicates or resamples.\n\n",
      crayon::bold("  Run `md_replicate()`"),
      crayon::bold(" for more robust inferences.\n"),
      call. = FALSE)
    
  } else if (!resampled && obj$n_individuals < 15) {
    warning(
      crayon::bold("! PRELIMINARY RESULTS ONLY\n"),
      " This plot displays outputs from ",
      crayon::yellow("a single replicate"),
      " and no resampling.\n",
      "  Results may change substantially",
      " with additional replicates or resamples.\n\n",
      crayon::bold("  Run `md_replicate()`"),
      crayon::bold(" for more robust inferences.\n"),
      call. = FALSE)
  } else if (!resampled && obj$n_individuals >= 15) {
    warning(
      crayon::bold("! PRELIMINARY RESULTS ONLY\n"),
      " This plot displays outputs with no ",
      crayon::yellow("resampling"), ".\n",
      crayon::bold("  Run `md_plot_preview()`"),
      crayon::bold(" with resampling.\n"),
      call. = FALSE)
  }
  
  return(suppressWarnings(print(p)))
  
}


#' @title Visualize study design outputs
#' 
#' @description
#' Produces a publication-ready density plot showing the distribution of
#' relative error estimates from study design simulations. The plot
#' highlights the mean and a shaded credible interval (CI) region,
#' following the computation of credible intervals as implemented in
#' `bayestestR::ci()`. If groups are present, density curves for each
#' group are overlaid for comparison, using customizable colors.
#' 
#' This function is typically used after running [`md_replicate()`],
#' providing a visual diagnostic of simulation results.
#' 
#' @param x A `movedesign_output` object, as returned by
#'   [`md_replicate()`]. The object must contain a
#'   `summary` data frame with, at a minimum, the following columns:
#'   \describe{
#'     \item{error}{Relative error values for each replicate.}
#'     \item{error_lci}{Lower credible interval bound for error.}
#'     \item{error_uci}{Upper credible interval bound for error.}
#'     \item{group}{(Optional) Group label for comparing densities.}
#'   }
#' @param stat Character string specifying which summary statistic to
#'   display. Must be `"mean"` or `"median"`. Defaults to `"mean"`.
#' @param ci Numeric scalar between 0 and 1. The probability of the
#'   credible interval (CI) to be estimated. Default to `0.80` (80%).
#' @param method Character. Credible interval estimation method (passed
#'   to `bayestestR::ci()`; default: `"HDI"`). See `?bayestestR::ci()`
#'   for more details.
#' @param error_threshold Numeric. Maximum allowed absolute relative
#'   error, used to color each curve: `pal[1]` where the `stat`
#'   error clears it, `pal[2]` where it does not. Defaults to
#'   `NULL`, which reads the threshold stored on the object, and
#'   falls back to `0.05`.
#' @param pal Character vector of two colors. The first is used where
#'   the `stat` error clears `error_threshold`, the second where it
#'   does not; the second group of a grouped design takes a darker
#'   shade of whichever applies. Defaults to
#'   `c("#007d80", "#A12C3B")`.
#' @param m Numeric (Optional). If provided, restricts the results to a
#'   specific population sample size (`m`). Defaults to `NULL`, which
#'   checks up to the maximum population sample size.
#' @param show_text Logical, whether to display text annotations in
#'   the plots. Default is `TRUE`.
#' @param ... Reserved for internal use.
#' 
#' @return
#' A `ggplot` object showing:
#'   \itemize{
#'     \item Density curve(s) of the relative error distribution.
#'     \item Shaded region for the central credible interval.
#'     \item Vertical dashed lines at mean(s).
#'     \item Overlaid densities if multiple groups are present.
#'     \item Percent-formatted x-axis for interpretation.
#'   }
#' 
#' This object can be further customized with additional `ggplot2`
#' layers if needed.
#' 
#' @details
#' This plot helps users assess the reliability of simulation outputs
#' by visualizing the distribution of relative errors. When multiple
#' groups are simulated, the plot enables direct visual comparison
#' of performance across groups. If credible intervals cannot be
#' calculated, a warning is issued and only the density curves
#' are displayed.
#' 
#' **It is strongly recommended to use [`md_check()`] to assess whether
#' the distributions shown here have stabilized.** Checking for
#' convergence ensures that the summary statistics and uncertainty
#' estimates depicted in the plot are reliable and not unduly
#' influenced by too few replicates or ongoing variability.
#' Running [`md_check()`] helps you determine if additional simulation
#' replicates are needed to achieve stable inference in your design
#' evaluation.
#' 
#' @seealso
#' [`md_replicate()`],
#' [`md_check()`] for convergence diagnostics,
#' and refer to `bayestestR::ci()` for details on credible interval
#' computation and interpretation.
#' 
#' @examples
#' if (interactive()) {
#'   input <- md_prepare(
#'     data = buffalo,
#'     models = models,
#'     species = "buffalo",
#'     n_individuals = 5,
#'     dur = list(value = 1, unit = "month"),
#'     dti = list(value = 1, unit = "day"),
#'     add_individual_variation = TRUE,
#'     grouped = TRUE,
#'     set_target = "hr",
#'     which_meta = "mean"
#'   )
#' 
#'   output <- md_replicate(input, n_replicates = 20)
#' 
#'   # Plot with 80% credible intervals:
#'   md_plot(output, ci = 0.80, method = "HDI")
#' }
#' 
#' @export
md_plot <- function(x,
                    stat = c("mean", "median"),
                    ci = 0.8,
                    method = "HDI",
                    error_threshold = NULL,
                    pal = c("#007d80", "#A12C3B"),
                    m = NULL,
                    show_text = TRUE,
                    ...) {
  
  dots <- list(...)
  .verbose <- dots[[".verbose"]] %||% FALSE
  .override <- dots[[".override"]] %||% FALSE
  
  # Input validation:
  stat <- match.arg(stat)
  
  warnings_list <- character(0L)
  
  if (!is.numeric(ci) || length(ci) != 1 || ci <= 0 || ci >= 1)
    stop("`ci` must be a single numeric value strictly between ",
         " 0 and 1 (e.g. `ci = 0.80` for an 80% credible interval).")
  
  if (!(inherits(x, "movedesign_output") ||
        inherits(x, "movedesign_optimized"))) {
    if (!.override) stop("`x` must be 'movedesign_output' object.")
  } else {
    x <- list(x)
  }
  
  if (!is.null(m) && (!is.numeric(m) ||
                      length(m) != 1L ||
                      is.na(m) || m < 1L)) {
    stop("`m` must be a single positive integer ",
         "specifying a population sample ",
         "size, but received: ",
         paste(m, collapse = ", "), ".")
  }
  
  
  # Helper functions:
  
  .get_stat <- function(x) {
    switch(stat,
           mean = mean(x, na.rm = TRUE),
           median = median(x, na.rm = TRUE))
  }
  
  .darken <- function(hex, factor = 0.65) {
    v <- grDevices::col2rgb(hex) * factor
    return(grDevices::rgb(t(v), maxColorValue = 255))
  }
  
  pal_within <- c(pal[1], .darken(pal[1]))
  pal_outside <- c(pal[2], .darken(pal[2]))
  
  .safe_extract_cri <- function(x, method = method, ci = ci) {
    
    warnings_list <- character(0L)
    cri <- withCallingHandlers(
      suppressWarnings(
        .extract_cri(x, method = method, ci = ci)),
      warning = function(w) {
        warnings_list <<- unique(c(
          warnings_list, conditionMessage(w)))
        invokeRestart("muffleWarning") })
    
    if (anyNA(c(cri$lci, cri$uci))) {
      warnings_list <<- unique(c(
        warnings_list,
        "CI could not be computed (returned NA). ",
        "Consider reducing `ci` or increasing `n_replicates`."))
    }
    
    return(invisible(cri))
  }
  
  .validate_design <- function(input) {
    
    if ( !(inherits(input, "movedesign_output") ||
           inherits(input, "movedesign_optimized")) ||
         !("summary" %in% names(input))) {
      stop("Each element of `x` must be a `movedesign_output` ",
           "object produced by `md_replicate()`.")
    }
    
    data <- input$summary
    if (!is.data.frame(data)) {
      stop("`summary` slot must be a data frame, ",
           "but found: <", class(data)[[1L]], ">.")
    }
    
    required_cols <- c("error", "error_lci", "error_uci")
    missing_cols <- setdiff(required_cols, names(data))
    
    if (length(missing_cols) > 0L) {
      stop("`summary` is missing required column(s): ",
           paste(missing_cols, collapse = ", "), ".\n",
           "  - Expected: ", paste(required_cols,
                                   collapse = ", "), ".")
    }
    
    return(invisible(data))
  }
  
  .filter_m <- function(data, input) {
    
    max_m <- max(data$m, na.rm = TRUE)
    target_m <- if (!is.null(m)) m else max_m
    
    if (!is.null(m)) {
      if (!input$verbose) {
        stop("`md_replicate()` must be run with ",
             "`verbose = TRUE` to use the `m` argument.")
      }
      
      valid_m <- sort(unique(data$m))
      if (!target_m %in% valid_m) {
        stop(paste0("Population sample size '", m,
                    "' not found in design. Valid `m` values: ",
                    paste(sort(unique(data$m)), collapse = ", ")))
      }
    }
    return(data[data$m == target_m, , drop = FALSE])
  }
  
  .build_density <- function(d, tp, gr = "All", shaded = TRUE) {
    
    if (nrow(d) == 0) return(NULL)
    
    dens <- stats::density(d$error, na.rm = TRUE)
    df <- data.frame(x = dens$x,
                     y = dens$y,
                     type = tp,
                     group = gr,
                     stringsAsFactors = FALSE)
    
    if (!shaded) return(df)
    
    cri <- suppressMessages(
      .safe_extract_cri(d$error, method = method, ci = ci))
    if (anyNA(c(cri$lci, cri$uci))) return(NULL)
    
    df <- df[df$x >= cri$lci & df$x <= cri$uci, , drop = FALSE]
    if (nrow(df) == 0L) return(NULL)
    df$shaded <- TRUE
    
    return(df)
  }
  
  .build_text <- function(d, tp, gr = "All", x_range) {
    
    if (nrow(d) == 0L) return(NULL)
    
    cri <- suppressMessages(
      .safe_extract_cri(d$error, method = method, ci = ci))
    dens <- stats::density(d$error, na.rm = TRUE)
    stat_value <- .get_stat(d$error)
    
    local_y <- stats::approx(dens$x, dens$y, xout = stat_value)$y
    local_y <- if (is.na(local_y)) max(dens$y) else local_y
    
    x_adj <- diff(x_range) * 0.012
    direction <- ifelse(stat_value > mean(x_range), -x_adj, x_adj)
    
    data.frame(group = gr,
               type = tp,
               stat_value = stat_value,
               lci = cri$lci,
               uci = cri$uci,
               max_y = max(dens$y),
               min_y = min(dens$y),
               local_y = local_y,
               label_y = NA_real_,
               x_adjust = direction,
               hjust = NA_real_,
               stringsAsFactors = FALSE)
  }
  
  .resolve_label_positions <- function(text_data,
                                       pad = 0.08,
                                       x_tol = NULL,
                                       y_tol = NULL,
                                       y_step = 0.1) {
    
    if (is.null(text_data) || nrow(text_data) == 0L)
      return(text_data)
    
    n <- nrow(text_data)
    sv <- text_data$stat_value
    lci <- text_data$lci
    uci <- text_data$uci
    max_y <- text_data$max_y
    max_y_g <- max(max_y)
    
    # Tolerances
    x_range_vals <- range(c(sv, lci, uci), na.rm = TRUE)
    x_span <- diff(x_range_vals)
    if (is.null(x_tol)) x_tol <- max(x_span * 0.08, 0.02)
    if (is.null(y_tol)) y_tol <- max_y_g * 0.15
    
    # Label y anchor
    text_data$label_y <- max_y * (1 + pad)
    
    # x nudge and adjust
    x_mid <- mean(x_range_vals)
    x_nudge <- x_span * 0.012
    
    if (is.null(text_data$x_adjust))
      text_data$x_adjust <- NA_real_
    
    na_idx <- is.na(text_data$x_adjust)
    text_data$x_adjust[na_idx] <- ifelse(
      sv[na_idx] > x_mid, -x_nudge, x_nudge)
    text_data$hjust <- ifelse(text_data$x_adjust < 0, 1, 0)
    
    # Force horizontal separation for x-close pairs
    if (n >= 2L) {
      ord <- order(sv)
      text_data <- text_data[ord, ]
      sv <- text_data$stat_value
      
      for (i in seq_len(n - 1L)) {
        for (j in (i + 1L):n) {
          if (!is.na(sv[i]) && !is.na(sv[j]) &&
              abs(sv[i] - sv[j]) < x_tol) {
            text_data$x_adjust[i] <- -abs(x_nudge)
            text_data$x_adjust[j] <-  abs(x_nudge)
          }
        }
      }
    }
    
    # Vertical stagger for y-close pairs
    if (n >= 2L) {
      
      ord <- order(text_data$label_y)
      text_data <- text_data[ord, ]
      sv <- text_data$stat_value
      ly <- text_data$label_y
      
      for (i in seq_len(n - 1L)) {
        for (j in (i + 1L):n) {
          if (!is.na(sv[i]) && !is.na(sv[j]) &&
              abs(sv[i] - sv[j]) < x_tol &&
              abs(ly[j] - ly[i]) < y_tol) {
            ly[j] <- ly[i] + y_step * max_y_g
          }
        }
      }
      
      text_data$label_y <- ly
    }
    
    return(text_data)
  }
  
  # Preprocess designs:
  
  processed <- lapply(x, function(input) {
    
    data <- .validate_design(input)
    data <- .filter_m(data, input)
    data$type <- factor(data$type, levels = c("hr", "ctsd"))
    has_groups <- "group" %in% names(data) &&
      all(c("A", "B") %in% unique(as.character(data$group)))
    facet_by_type <- length(input$input$set_target) == 2L
    
    return(list(data = data,
                input = input,
                has_groups = has_groups,
                facet_by_type = facet_by_type))
  })
  
  global_x_range <- local({
    
    all_x <- unlist(lapply(processed, function(p) {
      
      data <- p$data
      types <- unique(data$type)
      groups <- if (p$has_groups) c("A", "B") else "All"
      
      unlist(lapply(groups, function(gr) {
        lapply(types, function(tp) {
          d <- data[data$type  == tp &
                      data$group == gr, , drop = FALSE]
          if (nrow(d) == 0L) return(NULL)
          return(stats::density(d$error, na.rm = TRUE)$x)
        })
      }))
      
    }))
    
    r <- range(all_x, na.rm = TRUE)
    if (!all(is.finite(r))) c(-Inf, Inf) else r
    
  })
  
  # Build plots:
  
  label_target <- c(
    hr = "Home range estimation",
    ctsd = "Speed \u0026 distance estimation")
  
  plots <- list()
  for (i in seq_along(processed)) {
    
    data <- processed[[i]]$data
    input <- processed[[i]]$input
    has_groups <- processed[[i]]$has_groups
    facet_by_type <- processed[[i]]$facet_by_type
    
    types <- unique(data$type)
    groups <- if (has_groups) c("A", "B") else "All"
    
    if (has_groups) {
      data <- data[data$group != "All", , drop = FALSE]
    } else {
      data <- data[data$group == "All", , drop = FALSE]
    }
    
    .apply_builder <- function(FUN) {
      dplyr::bind_rows(
        lapply(groups, function(gr) {
          lapply(types, function(tp) {
            FUN(data[data$type  == tp &
                       data$group == gr, ,
                     drop = FALSE], tp, gr) })
        }))
    }
    
    thr <- error_threshold %||% input$error_threshold %||% 0.05
    
    .pal_for <- function(gr, is_out) {
      k <- match(as.character(gr), groups)
      if (is.na(k)) k <- 1L
      base <- if (isTRUE(is_out)) pal_outside else pal_within
      return(base[[min(k, length(base))]])
    }
    
    status_map <- unlist(lapply(groups, function(gr) {
      out <- lapply(types, function(tp) {
        d <- data[data$type == tp & data$group == gr, ,
                  drop = FALSE]
        if (!nrow(d)) return(NULL)
        sv <- .get_stat(d$error)
        is_out <- is.finite(sv) && abs(sv) > thr
        stats::setNames(
          .pal_for(gr, is_out),
          paste(as.character(tp), as.character(gr)))
      })
      return(unlist(out))
    }))
    
    .col_of <- function(tp, gr) {
      if (!length(tp)) return(character(0))
      out <- unname(status_map[
        paste(as.character(tp), as.character(gr))])
      out[is.na(out)] <- pal_within[[1]]
      return(out)
    }
    
    data$col <- .col_of(data$type, data$group)
    
    dens_full <- .apply_builder(
      function(d, tp, gr)
        .build_density(d, tp, gr, shaded = FALSE))
    
    dens_shaded <- .apply_builder(
      function(d, tp, gr)
        .build_density(d, tp, gr, shaded = TRUE))
    
    text_data <- .apply_builder(
      function(d, tp, gr)
        .build_text(d, tp, gr, global_x_range))
    text_data <- .resolve_label_positions(text_data)
    
    if (nrow(dens_full)) {
      dens_full$col <- .col_of(dens_full$type, dens_full$group)
    }
    if (nrow(dens_shaded)) {
      dens_shaded$col <- .col_of(dens_shaded$type,
                                 dens_shaded$group)
    }
    if (nrow(text_data)) {
      text_data$col <- .col_of(text_data$type, text_data$group)
    }
    
    if (length(processed) > 1) {
      set_title <- paste("Design", i)
    } else { set_title <- "Design" }
    
    n_tags <- max(data$m, na.rm = TRUE)
    set_n_tags <- if (has_groups) {
      paste0(n_tags * 2L, " tags (", n_tags, " per group)")
    } else {
      paste0(n_tags, " tags")
    }
    
    dti <- fix_unit(input$data$dti$value, input$data$dti$unit)
    txt_tdi <- ifelse(dti$value == 1,
                      dti$unit, paste(dti$value, dti$unit))
    
    set_subtitle <- paste0(
      set_n_tags, ", tracked for ",
      input$data$dur$value, " ", input$data$dur$unit,
      " every ", txt_tdi, "\n", input$data$n_replicates, " replicates")
    
    .stat_label <- function(row) {
      value <- scales::percent(row$stat_value, accuracy = 0.1)
      if (has_groups) {
        sprintf("%s = %s", row$group, value)
      } else {
        sprintf("%s", value)
      }
    }
    
    text_data$label <- vapply(
      seq_len(nrow(text_data)),
      function(i) .stat_label(text_data[i, ]),
      character(1L))
    
    # Assemble plot:
    
    glow_widths <- c(5.5, 3.2, 1.8, 0.65)
    glow_alphas <- c(0.04, 0.10, 0.22, 0.90)
    ci_area_alphas <- c(0.04, 0.08, 0.13, 0.18)
    
    overlaps_zero <- (global_x_range[1] <= 0 &
                        global_x_range[2] >= 0)
    
    p <- ggplot2::ggplot(data) +
      
      # Zero reference:
      { if (overlaps_zero)
        ggplot2::geom_vline(
          xintercept = 0,
          linetype = "solid", linewidth = 0.7)
      } +
      
      # Replicates as ticks:
      ggplot2::geom_jitter(
        ggplot2::aes(
          x = .data$error, y = 0,
          color = .data$col),
        height = 0, width = 0.001,
        shape = "|", size = 8, alpha = 0.8) +
      
      # Distribution (full, shade):
      ggplot2::geom_area(
        data = dens_full,
        ggplot2::aes(
          x = .data$x,
          y = .data$y,
          fill = .data$col),
        alpha = 0.05, position = "identity")
    
    # Layered CI shading:
    if (nrow(dens_shaded) > 0) {
      for (i_glow in seq_along(ci_area_alphas)) {
        p <- p + ggplot2::geom_area(
          data = dens_shaded,
          ggplot2::aes(x = .data$x,
                       y = .data$y,
                       fill = .data$col),
          alpha = ci_area_alphas[i_glow],
          position = "identity")
      }
    }
    
    # Central tendency:
    p <- p + ggplot2::geom_vline(
      data = text_data,
      ggplot2::aes(
        xintercept = .data$stat_value,
        color = .data$col),
      linetype = "dotted",
      linewidth = 0.5)
    
    # Density outline:
    for (i_glow in seq_along(glow_widths)) {
      p <- p + ggplot2::geom_line(
        data = dens_full,
        ggplot2::aes(
          x = .data$x,
          y = .data$y,
          color = .data$col),
        linewidth = glow_widths[i_glow],
        alpha = glow_alphas[i_glow])
    }
    
    # Scales:
    p <- p +
      ggplot2::scale_color_identity() +
      ggplot2::scale_fill_identity() +
      ggplot2::scale_x_continuous(
        labels = scales::percent_format(accuracy = 1),
        breaks = scales::breaks_pretty(n = 5),
        limits = global_x_range) +
      ggplot2::scale_y_continuous(
        expand = ggplot2::expansion(mult = c(0, 0.22)),
        limits = c(0, NA))
    
    # Labels:
    p <- p + ggplot2::labs(
      title = set_title,
      subtitle = set_subtitle,
      caption = paste0(
        "Shaded region: ", as.integer(ci * 100L),
        "% credible interval \u2022 ",
        "Dotted vertical line(s): ", stat,
        "\nEach tick mark represents one replicate",
        "\nColor marks whether the ", stat,
        " error clears the threshold"),
      x = "Relative error (%)",
      y = NULL) +
      ggplot2::guides(color = "none", fill = "none") +
      .theme_movedesign_density()
    
    if (facet_by_type) {
      p <- p + ggplot2::facet_wrap(
        . ~ .data$type, scales = "free",
        labeller = ggplot2::labeller(type = label_target))
    }
    
    if (show_text && nrow(text_data) > 0L) {
      
      p <- p +
        ggplot2::geom_text(
          data = text_data,
          ggplot2::aes(
            x = .data$stat_value + .data$x_adjust,
            y = .data$label_y,
            label = .data$label),
          color = "white",
          size = 3.9,
          hjust = text_data$hjust,
          # fontface = "bold",
          # family = "mono",
          lineheight = 0.9,
          show.legend = FALSE) +
        ggplot2::geom_text(
          data = text_data,
          ggplot2::aes(
            x = .data$stat_value + .data$x_adjust,
            y = .data$label_y,
            label = .data$label,
            color = .data$col),
          size = 3.6,
          hjust = text_data$hjust,
          # fontface = "bold",
          # family = "mono",
          show.legend = FALSE)
    }
    
    p <- p + ggplot2::guides(color = "none", fill = "none")
    plots[[i]] <- p
  }
  
  if (length(warnings_list) > 0) {
    warning(
      "\n",
      "  The requested credible interval could not be computed.\n",
      "  This can occur if `ci` is too high or `n_replicates` too low.\n",
      "  ", crayon::yellow$bold("Reduce `ci`"),
      " or ", crayon::yellow$bold("increase `n_replicates`"),
      " for more reliable results.\n",
      call. = FALSE)
  }
  
  if (.verbose) {
    
    out <- suppressMessages(
      lapply(processed, function(p) {
        
        data <- p$data
        types_p <- unique(data$type)
        groups_p <- if (p$has_groups) c("A", "B") else "All"
        
        return(dplyr::bind_rows(
          lapply(groups_p, function(gr) {
            lapply(types_p, function(tp) {
              
              d <- data[data$type == tp &
                          data$group == gr, , drop = FALSE]
              if (!nrow(d)) return(NULL)
              
              tmp <- .safe_extract_cri(
                d$error, method = method, ci = ci)
              tmp$type <- tp
              tmp$group <- gr
              
              return(tmp)
              
            })})))
      })
    )
    
    return(list(
      outputs = out,
      plots = patchwork::wrap_plots(plots, nrow = length(plots))))
    
  }
  
  return(patchwork::wrap_plots(plots, nrow = length(plots)))
  
}


#' @title Study design diagnostics across replicates
#' 
#' @description
#' Evaluates whether a replicated design puts a single study's
#' relative error inside `error_threshold`, and whether enough
#' replicates were run for that assessment to hold. Returns
#' diagnostics and draws the coverage panel, with precision and
#' replicate panels available on request.
#' 
#' @details
#' **The criterion.** One requirement decides whether a design is
#' sufficient: a study run once should land within
#' `error_threshold` 95% of the time. The range tested is a
#' prediction interval for one further replicate,
#' `mean +/- t * SD * sqrt(1 + 1/n)`, so it describes where a new
#' study lands rather than how well the replicates already run
#' pinned down their mean.
#' 
#' **The two terms, and the lever each one names.** The range
#' reaches `|mean| + half-width` from the truth, so coverage
#' decomposes into an offset and a half-width. These are not
#' separate requirements, they are the two ways the requirement
#' can fail, and each points at a different adjustment:
#' 
#' * **Offset (the mean error).** Systematic, and tags do not
#'   remove it. It follows from the sampling schedule: increasing
#'   `dur` may improve home range estimation, whereas decreasing
#'   `dti` may improve speed estimation.
#' * **Half-width (the spread across replicates).** Variability
#'   between repeated studies. Increasing the number of tags may
#'   reduce it, down to the floor set by variation between
#'   individuals.
#' 
#' A design can be accurate and still miss half the time, and can
#' be precise and miss constantly, which is why neither term is
#' checked on its own.
#' 
#' **The stability gate.** The range is wider at `n` replicates
#' than it will be once the mean and the SD stop being estimates,
#' so a verdict read off it could flip as replicates accumulate.
#' The gate compares the range at `n` replicates against the
#' range it converges to, `mean +/- 1.96 * SD`, and asks whether
#' both fall on the same side of `error_threshold`. Agreement
#' means the replicate count is not what decided the verdict.
#' Disagreement returns no verdict about the design, and `n_band`
#' reports the count at which the two agree. Both ends are the
#' same quantity, so the gate charges once for estimating the
#' mean and the SD; the prediction interval already carries that
#' cost.
#' 
#' **Diagnostic verdicts.** A verdict is assigned to each target
#' and, for grouped designs, to each group:
#' 
#' \describe{
#'   \item{`sufficient`}{The predicted range for a new study sits
#'     inside `error_threshold`, and the gate confirms it.}
#'   \item{`inaccurate`}{Coverage fails and the mean error sits
#'     outside the threshold on its own. The sampling schedule may
#'     need to be adjusted.}
#'   \item{`imprecise`}{Coverage fails and the spread is too wide
#'     to fit inside the threshold however it is centred.
#'     Increasing the number of tags may help.}
#'   \item{`uncovered`}{Coverage fails with neither term failing
#'     on its own: the offset and the half-width together reach
#'     past the threshold. Either lever applies.}
#'   \item{`unstable`}{The gate is not passed, so the replicates
#'     in hand cannot settle the verdict either way. Additional
#'     replicates may resolve it, and `n_band` reports how many.}
#'   \item{`borderline`}{Coverage holds, and the interval for the
#'     mean error overlaps the threshold.}
#'   \item{`imprecise_borderline`}{Coverage holds, and the
#'     interval for the spread width overlaps `precision_width`.}
#'   \item{`unknown`}{Fewer than five replicates are available,
#'     so the diagnostics cannot be evaluated.}
#' }
#' 
#' Remedies divide cleanly: `unstable`, `borderline` and
#' `imprecise_borderline` describe this simulation and are
#' answered with more replicates. Every other failing verdict
#' describes the design and is answered with tags or sampling
#' schedule.
#' 
#' **Verdict reliability.** Returned as `n_needed` and
#' `is_settled`, and drawn in the "Replicates needed" panel. A
#' property of the simulation, not of the design: the accuracy
#' verdict is settled when a new run with the same number of
#' replicates would reach the same conclusion at least 95% of the
#' time. This probability increases with the difference between
#' the mean error and the threshold, so a mean error close to the
#' threshold may not settle at any replicate count.
#' 
#' **Required tags.** Reported as "Tags projected" by
#' `summary(verbose = TRUE)`, drawn in the "Precision" panel, and
#' returned as `m_needed`. Where simulations span several tag
#' counts, the rate at which spread falls with tag count is fitted
#' from the results rather than assumed to be `1 / sqrt(m)`, which
#' is optimistic when some variance does not pool away. No count is
#' projected while the mean error is unmet, since tags reduce
#' spread but not bias.
#' 
#' **Terminology.** Replicates are repeated draws of a population,
#' whereas resamples are draws taken within a single population.
#' 
#' @param obj A `movedesign` object returned by [md_run()] or
#'   [md_replicate()].
#' @param m Number of tags (individuals) to evaluate. Defaults to
#'   the largest available sample size, or to the largest sample
#'   size shared across groups.
#' @param error_threshold Numeric. Maximum allowed absolute relative
#'   error. The predicted range for a new study is tested against
#'   it. Defaults to `0.05` (5%).
#' @param precision_width Numeric. Maximum allowed width of the
#'   spread across replicates. Reported alongside the verdict and
#'   drawn in the precision panel; it does not decide sufficiency.
#'   Defaults to `2 * error_threshold`.
#' @param spread Method used to estimate the spread across
#'   replicates. `"sd"` builds the range as
#'   `mean +/- t * SD * sqrt(1 + 1/n)` and assumes a symmetric
#'   distribution. `"quantile"` uses empirical quantiles and makes
#'   fewer distributional assumptions, but estimates of the tails
#'   may be unstable when replicate counts are small. If omitted,
#'   the method is selected according to the replicate count, with
#'   a switching threshold chosen to reduce the likelihood of
#'   using different methods in repeated runs of the same design.
#' @param plot_what Character. Panels to draw: `"coverage"`
#'   (default), `"all"`, `"precision"`, or `"replicates"`. The
#'   coverage panel carries the verdict, the gate and the
#'   replicates themselves, so it is the default on its own. With
#'   `"all"`, the replicate panel is drawn only where the verdict
#'   is unsettled or settled without margin; naming it overrides
#'   that rule.
#' @param plot Logical. If `TRUE` (default), draw the diagnostic
#'   figure.
#' @param pal Character vector of length two specifying the colors
#'   used to indicate whether a criterion is met or unmet,
#'   respectively.
#' 
#' @return
#' An object of class `movedesign_check`. The `summary()` method
#' reports the diagnostic verdicts and the options for moving
#' forward, while `summary(x, verbose = TRUE)` additionally reports
#' the test, why no verdict is available where that applies, and
#' the numbers behind it. The main components are:
#' 
#' \describe{
#'   \item{`diagnostics_table`}{A data frame with one row per target
#'     and group, containing the verdict, the predicted range and
#'     its two terms, the gate (`is_stable`, `reach_lo`,
#'     `reach_hi`, `n_band`), `n_needed`, and `m_needed`.}
#'   \item{`width_by_m`}{Estimated spread at each evaluated tag
#'     sample size.}
#'   \item{`mc_curve`}{The running mean and the estimated probability
#'     that the accuracy verdict has settled.}
#'   \item{`plot`}{The diagnostic figure.}
#' }
#' 
#' @examples
#' if (interactive()) {
#' 
#' data(buffalo)
#' 
#' input <- md_prepare(
#'   species = "African buffalo",
#'   data = buffalo,
#'   n_individuals = 10,
#'   dur = list(value = 1, unit = "year"),
#'   dti = list(value = 1, unit = "day"),
#'   set_target = "hr",
#'   which_meta = "mean")
#' 
#' output <- md_replicate(input, n_replicates = 20)
#' 
#' out_check <- md_check(output)
#' summary(out_check, verbose = TRUE)
#' 
#' # Stricter error threshold, one panel:
#' md_check(output, error_threshold = 0.02,
#'          plot_what = "precision")
#' 
#' }
#' 
#' @seealso
#' [md_replicate()] to generate the replicates,
#' [md_optimize()] to search for optimal sampling parameters.
#' 
#' @importFrom dplyr %>%
#' @export
md_check <- function(obj,
                     m = NULL,
                     error_threshold = NULL,
                     precision_width = NULL,
                     spread = c("sd", "quantile"),
                     plot = TRUE,
                     plot_what = c("coverage", "all",
                                   "precision", "replicates"),
                     pal = c("#007d80", "#A12C3B")) {
  
  plot_what <- match.arg(plot_what)
  auto_spread <- missing(spread)
  if (!auto_spread) spread <- match.arg(spread)
  
  if (!inherits(obj, "movedesign") ||
      !("summary" %in% names(obj))) {
    stop(paste(
      "Input does not appear to be a 'movedesign' object.",
      "\nPlease provide the output of md_run()."))
  }
  
  if (!is.null(m) && !obj$verbose) {
    stop(paste(
      "`md_replicate()` must be run with",
      "`verbose = TRUE` to use the `m` argument."))
  }
  
  if (is.null(error_threshold)) {
    error_threshold <- obj$error_threshold %||% 0.05
  }
  
  if (is.null(precision_width)) {
    precision_width <- 2 * error_threshold
  }
  
  .is_scalar <- function(z) {
    is.numeric(z) && length(z) == 1L && is.finite(z)
  }
  
  n_min <- 5
  settle_target <- 0.95
  conf <- 0.95
  
  stopifnot(
    .is_scalar(error_threshold) &&
      error_threshold > 0 &&
      error_threshold < 1,
    .is_scalar(precision_width) &&
      precision_width > 0 &&
      precision_width < 2)
  
  alpha <- 1 - conf
  
  if (!is.character(pal) || length(pal) != 2L) {
    stop("`pal` must be a length-2 character vector.", call. = FALSE)
  }
  
  variable <- "error"
  all_data <- obj$summary
  set_target <- obj$data$set_target
  
  has_groups <- "group" %in% names(all_data) &&
    any(c("A", "B") %in% unique(as.character(all_data$group)))
  
  if (has_groups) {
    all_data <- all_data[all_data$group != "All", , drop = FALSE]
  } else if ("group" %in% names(all_data)) {
    all_data <- all_data[all_data$group == "All", , drop = FALSE]
  }
  
  data <- all_data
  
  if (!is.null(m)) {
    
    if (m %!in% unique(data$m)) {
      stop(paste0(
        "Number of tags '", m,
        "' not found in data. Valid values: ",
        paste(sort(unique(data$m)), collapse = ", ")))
    }
    
    data <- dplyr::filter(data, .data$m == !!m)
    
  } else if (has_groups) {
    
    m_common <- Reduce(
      intersect,
      split(data$m, as.character(data$group)))
    
    if (!length(m_common)) {
      stop(paste(
        "No population sample size is shared across groups;",
        "pass `m` explicitly."), call. = FALSE)
    }
    
    data <- dplyr::filter(data, .data$m == max(m_common))
    
  } else {
    data <- dplyr::filter(data, .data$m == max(.data$m))
  }
  
  stopifnot(
    is.data.frame(data),
    nrow(data) > 0,
    variable %in% names(data))
  
  if (!"group" %in% names(data)) data$group <- "All"
  if (!"group" %in% names(all_data)) all_data$group <- "All"
  
  m_at <- suppressWarnings(max(data$m, na.rm = TRUE))
  if (!is.finite(m_at)) m_at <- NA_real_
  
  if (auto_spread) {
    n_per_target <- min(table(
      interaction(data$type, data$group, drop = TRUE)))
    spread <- if (n_per_target >= 50L) "quantile" else "sd"
  }
  
  n_practical <- 200L
  
  # DIAGNOSTICS
  
  diag <- data %>%
    dplyr::group_by(.data$type, .data$group) %>%
    dplyr::group_modify(
      ~ .md_diagnostics(
        x = .x[[variable]],
        error_threshold = error_threshold,
        precision_width = precision_width,
        conf = conf,
        n_min = n_min,
        spread = spread,
        m = m_at)) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(dplyr::desc(.data$type))
  
  diag$verdict <- vapply(
    seq_len(nrow(diag)),
    function(j) .md_verdict(diag[j, ]),
    character(1))
  
  min_valid <- min(diag$n_reps)
  is_provisional <- min_valid < n_min
  
  if (min_valid < n_min) {
    warning(sprintf(
      paste("Only %d replicates available, %d needed for the",
            "diagnostics to be computed.",
            "\n  The spread and the required replicate count",
            "are poorly estimated."),
      min_valid, n_min), call. = FALSE)
  }
  
  m_min <- 5L
  
  if (isTRUE(m_at < m_min)) {
    
    warning(sprintf(
      paste("Only %s tag%s evaluated%s, %d needed before the",
            "spread across replicates is well estimated.",
            "\n  The verdict and any projected tag count are",
            "provisional, and more replicates will not",
            "improve them."),
      m_at, ifelse(m_at == 1, "", "s"),
      ifelse(has_groups, " per group", ""),
      m_min), call. = FALSE)
    
    is_provisional <- TRUE
  }
  
  if (length(unique(all_data$m)) < 2L) {
    warning(paste(
      "Only one population sample size was simulated, so the",
      "rate at which the spread falls with tags cannot be",
      "fitted.\n  Any projected tag count assumes 1 / sqrt(m),",
      "which is optimistic."), call. = FALSE)
  }
  
  diag$n_needed <- vapply(
    seq_len(nrow(diag)),
    function(j) .md_required_n(
      err_mean = diag$err_mean[j],
      err_sd = diag$err_sd[j],
      error_threshold = error_threshold,
      conf = settle_target,
      alpha = alpha),
    integer(1))
  
  diag$is_settled <- is.finite(diag$n_needed) &
    diag$n_reps >= diag$n_needed
  
  width_m <- .md_width_by_m(all_data, variable, spread)
  
  exponents <- width_m %>%
    dplyr::group_by(.data$type, .data$group) %>%
    dplyr::summarize(
      exponent = .md_fit_exponent(.data$m, .data$err_width),
      .groups = "drop")
  
  diag <- dplyr::left_join(
    diag, exponents, by = c("type", "group"))
  
  diag$exponent_fitted <- is.finite(diag$exponent)
  diag$exponent[!diag$exponent_fitted] <- 0.5
  
  diag$m_needed <- as.integer(ifelse(
    diag$is_accurate &
      is.finite(diag$err_width) &
      diag$err_width > precision_width &
      is.finite(m_at),
    ceiling(m_at * (diag$err_width /
                      precision_width)^(1 / diag$exponent)),
    NA_integer_))
  
  is_provisional <- is_provisional || any(!diag$is_stable)
  
  .type_f <- function(df) {
    df$type_f <- factor(df$type, levels = c("hr", "ctsd"))
    return(df)
  }
  
  curve <- data %>%
    dplyr::group_by(.data$type, .data$group) %>%
    dplyr::group_modify(
      ~ .md_mc_curve(
        .x[[variable]],
        error_threshold = error_threshold,
        conf = conf,
        .seed = 1L)) %>%
    dplyr::ungroup()
  
  has_curve <- !is.null(curve) && nrow(curve) > 0
  
  if (has_curve) {
    curve <- .type_f(curve)
    tq <- stats::qt(1 - (1 - conf) / 2,
                    df = pmax(curve$n_reps - 1L, 1L))
    curve$lci <- curve$err_mean - tq * curve$mc_se
    curve$uci <- curve$err_mean + tq * curve$mc_se
  }
  
  n_start <- if (has_curve) {
    max(2L, min(5L, max(curve$n_reps) - 2L))
  } else {
    2L
  }
  
  col_met <- pal[1]
  col_unmet <- pal[2]
  
  band_pal <- c(within = col_met,
                outside = col_unmet,
                undecided = "grey55")
  
  dt_plot <- .type_f(data)
  diag_plot <- .type_f(diag)
  
  z_known <- stats::qnorm(1 - alpha / 2)
  
  diag_plot$lci_known <- diag_plot$err_mean -
    z_known * diag_plot$err_sd
  diag_plot$uci_known <- diag_plot$err_mean +
    z_known * diag_plot$err_sd
  
  not_stable <- diag_plot[!diag_plot$is_stable, , drop = FALSE]
  
  diag_plot$col_covers <- ifelse(
    !diag_plot$is_stable, "undecided",
    ifelse(diag_plot$covers, "within", "outside"))
  
  diag_plot$col_precision <- ifelse(
    diag_plot$is_precise, "within",
    ifelse(diag_plot$is_precise_borderline,
           "undecided", "outside"))
  
  txt_threshold <- .md_pct(error_threshold)
  
  diag_plot$lab_coverage <- sprintf(
    "%d of %d replicates within \u00b1%s",
    diag_plot$n_within, diag_plot$n_reps,
    txt_threshold)
  
  dt_points <- dt_plot %>%
    dplyr::filter(is.finite(.data[[variable]])) %>%
    dplyr::left_join(
      dplyr::select(diag, "type", "group", "err_mean"),
      by = c("type", "group")) %>%
    dplyr::mutate(
      band = dplyr::case_when(
        abs(.data[[variable]]) <= error_threshold ~ "within",
        TRUE ~ "outside"))
  
  if (!nrow(dt_points)) {
    stop("No finite relative errors to plot.", call. = FALSE)
  }
  
  .breaks_int <- function(z) {
    b <- unique(round(scales::breaks_pretty()(z)))
    return(b[b >= 1])
  }
  
  .facet <- function() {
    if (has_groups) {
      ggplot2::facet_grid(
        rows = ggplot2::vars(.data$type_f),
        cols = ggplot2::vars(.data$group),
        labeller = ggplot2::labeller(
          type_f = c(
            "hr" = "Home range",
            "ctsd" = "Speed & distance")))
    } else if (length(set_target) > 1) {
      ggplot2::facet_wrap(
        . ~ .data$type_f,
        labeller = ggplot2::labeller(
          type_f = c(
            "hr" = "Home range estimation",
            "ctsd" = "Speed & distance estimation")))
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
  
  .coverage_label <- function() {
    ggplot2::geom_label(
      data = diag_plot,
      ggplot2::aes(x = -Inf, y = Inf,
                   label = .data$lab_coverage),
      inherit.aes = FALSE,
      hjust = -0.04, vjust = 1.25,
      size = 2.9, color = "grey30",
      fill = "#FFFFFF", alpha = 0.75,
      linewidth = 0, label.padding = ggplot2::unit(2, "pt"))
  }
  
  .base_theme <- function() {
    ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(
          fill = "#FFFFFF", color = NA),
        panel.background = ggplot2::element_rect(
          fill = "#FAFAF8", color = NA),
        panel.spacing = ggplot2::unit(0.6, "cm"),
        panel.grid.major = ggplot2::element_line(
          color = "#E8E8E8", linewidth = 0.3),
        panel.grid.minor = ggplot2::element_blank(),
        axis.title = ggplot2::element_text(
          color = "grey30", size = 10),
        axis.title.x = ggplot2::element_text(
          margin = ggplot2::margin(t = 6)),
        axis.title.y = ggplot2::element_text(
          margin = ggplot2::margin(r = 6)),
        axis.text = ggplot2::element_text(
          color = "grey40", size = 8.5),
        axis.ticks = ggplot2::element_line(
          color = "grey80", linewidth = 0.3),
        strip.text = ggplot2::element_text(
          color = "grey20", size = 11, face = "bold",
          margin = ggplot2::margin(b = 4)),
        strip.background = ggplot2::element_rect(
          color = NA, fill = NA),
        strip.clip = "off",
        plot.title.position = "plot",
        plot.title = ggplot2::element_text(
          face = "bold", size = 13,
          margin = ggplot2::margin(b = 1)),
        plot.subtitle = ggplot2::element_text(
          color = "grey35", size = 9,
          margin = ggplot2::margin(b = 10)),
        plot.margin = ggplot2::margin(4, 10, 4, 4),
        legend.position = "none")
  }
  
  .pct_axis <- function() {
    return(ggplot2::scale_y_continuous(
      labels = scales::label_percent(accuracy = 1)))
  }
  
  ## Coverage:
  
  k_from <- n_start
  n_perm_band <- 200L
  
  .pred_band <- function(z, k) {
    
    .one <- function(zz) {
      mu <- mean(zz)
      s <- stats::sd(zz)
      h <- stats::qt(1 - alpha / 2, df = k - 1L) *
        s * sqrt(1 + 1 / k)
      return(c(mu, mu - h, mu + h))
    }
    
    if (k >= length(z)) return(.one(z))
    
    return(rowMeans(vapply(
      seq_len(n_perm_band),
      function(b) .one(sample(z, k, replace = FALSE)),
      numeric(3))))
  }
  
  pred <- do.call(rbind, lapply(
    seq_len(nrow(diag)),
    function(i) {
      
      row <- diag[i, ]
      
      z <- dt_points[[variable]][
        dt_points$type == row$type &
          dt_points$group == row$group]
      
      n_obs <- length(z)
      if (n_obs < 3L) return(NULL)
      
      k <- seq.int(min(max(k_from, 2L), n_obs - 1L), n_obs)
      
      set.seed(1L)
      b <- t(vapply(k, function(kk) .pred_band(z, kk),
                    numeric(3)))
      
      return(data.frame(
        type = row$type,
        group = row$group,
        n_reps = k,
        err_mean = b[, 1],
        lci = b[, 2],
        uci = b[, 3],
        stringsAsFactors = FALSE))
    }))
  
  has_pred <- !is.null(pred) && nrow(pred) >= 2L
  
  if (has_pred) {
    pred <- .type_f(pred)
    pred <- dplyr::left_join(
      pred,
      dplyr::select(diag_plot, "type", "group", "col_covers"),
      by = c("type", "group"))
  }
  
  y_rng <- range(
    c(dt_points[[variable]],
      if (has_pred) c(pred$lci, pred$uci),
      -error_threshold, error_threshold),
    na.rm = TRUE)
  
  if (has_pred) {
    
    p_acc <- ggplot2::ggplot(
      pred,
      ggplot2::aes(x = .data$n_reps, y = .data$err_mean)) +
      
      .threshold_layers() +
      
      ggplot2::geom_hline(
        yintercept = 0,
        color = "grey25",
        linewidth = 0.35,
        alpha = 0.6) +
      
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = .data$lci, ymax = .data$uci,
                     fill = .data$col_covers),
        alpha = 0.22) +
      ggplot2::geom_line(
        ggplot2::aes(color = .data$col_covers),
        linewidth = 0.7) +
      
      # { if (nrow(not_stable))
      #   ggplot2::geom_hline(
      #     data = not_stable,
      #     ggplot2::aes(yintercept = .data$lci_known),
      #     color = "grey35",
      #     linetype = "dotted",
      #     linewidth = 0.5,
      #     inherit.aes = FALSE) } +
      #
      # { if (nrow(not_stable))
      #   ggplot2::geom_hline(
      #     data = not_stable,
      #     ggplot2::aes(yintercept = .data$uci_known),
      #     color = "grey35",
      #     linetype = "dotted",
      #     linewidth = 0.5,
      #     inherit.aes = FALSE) } +
      
      ggplot2::geom_rug(
        data = dt_points,
        ggplot2::aes(y = .data[[variable]],
                     color = .data$band),
        inherit.aes = FALSE,
        sides = "r",
        linewidth = 0.5,
        length = ggplot2::unit(0.045, "npc"),
        show.legend = FALSE) +
      
      ggplot2::labs(
        title = "Coverage",
        subtitle = if (nrow(not_stable)) {
          paste0("Where a new study lands; no verdict at ",
                 max(diag$n_reps), " replicates")
        } else {
          paste0("Where a new study lands, against the \u00b1",
                 txt_threshold, " threshold")
        },
        x = "Replicates",
        y = "Relative error")
    
  } else {
    
    p_acc <- ggplot2::ggplot(
      dt_points,
      ggplot2::aes(x = .data$replicate,
                   y = .data[[variable]])) +
      
      .threshold_layers() +
      
      ggplot2::geom_hline(
        yintercept = 0,
        color = "grey25",
        linewidth = 0.35,
        alpha = 0.6) +
      
      ggplot2::geom_segment(
        ggplot2::aes(xend = .data$replicate,
                     yend = .data$err_mean),
        color = "grey55", linewidth = 0.4, alpha = 0.55) +
      ggplot2::geom_point(
        ggplot2::aes(color = .data$band), size = 1.8) +
      
      ggplot2::geom_hline(
        data = diag_plot,
        ggplot2::aes(yintercept = .data$err_mean,
                     color = .data$col_covers),
        linewidth = 0.7,
        show.legend = FALSE) +
      
      ggplot2::labs(
        title = "Coverage",
        subtitle = paste0(
          "Each replicate against the \u00b1", txt_threshold,
          " threshold"),
        x = "Replicate",
        y = "Relative error")
  }
  
  p_acc <- p_acc +
    .coverage_label() +
    .facet() +
    ggplot2::scale_color_manual(
      values = band_pal, guide = "none") +
    ggplot2::scale_fill_manual(
      values = band_pal, guide = "none") +
    .pct_axis() +
    ggplot2::scale_x_continuous(
      breaks = .breaks_int,
      expand = ggplot2::expansion(mult = 0.08)) +
    .base_theme()
  
  ## Precision:
  
  n_proj_max <- 500L
  n_perm_w <- 200L
  n_boot_w <- 399L
  
  .width_of <- function(z) {
    if (identical(spread, "sd")) {
      return(2 * 1.96 * stats::sd(z))
    }
    q <- stats::quantile(z, c(0.025, 0.975), names = FALSE)
    return(q[2] - q[1])
  }
  
  .scale_chisq <- function(k) {
    df <- pmax(k - 1L, 1L)
    return(data.frame(
      k = k,
      f_lo = sqrt(df / stats::qchisq(1 - alpha / 2, df)),
      f_hi = sqrt(df / stats::qchisq(alpha / 2, df))))
  }
  
  .scale_boot <- function(z, k) {
    
    w0 <- .width_of(z)
    if (!is.finite(w0) || w0 <= 0) return(.scale_chisq(k))
    
    grid <- unique(round(exp(seq(
      log(2), log(max(k)), length.out = 24L))))
    
    set.seed(1L)
    f <- t(vapply(grid, function(kk) {
      w <- vapply(seq_len(n_boot_w), function(b) {
        .width_of(sample(z, kk, replace = TRUE))
      }, numeric(1))
      stats::quantile(w / w0, c(alpha / 2, 1 - alpha / 2),
                      names = FALSE)
    }, numeric(2)))
    
    return(data.frame(
      k = k,
      f_lo = stats::approx(grid, f[, 1], k, rule = 2)$y,
      f_hi = stats::approx(grid, f[, 2], k, rule = 2)$y))
  }
  
  err_all <- data %>%
    dplyr::filter(is.finite(.data[[variable]]))
  
  prec <- do.call(rbind, lapply(
    seq_len(nrow(diag)),
    function(i) {
      
      row <- diag[i, ]
      
      z <- err_all[[variable]][
        err_all$type == row$type &
          err_all$group == row$group]
      
      if (length(z) < 3L || !is.finite(row$err_width) ||
          row$err_width <= 0) {
        return(NULL)
      }
      
      n_obs <- length(z)
      w0 <- row$err_width
      
      k_try <- seq.int(2L, n_proj_max)
      f_try <- if (identical(spread, "sd")) {
        .scale_chisq(k_try)
      } else {
        .scale_boot(z, k_try)
      }
      
      hit <- which(w0 * f_try$f_hi <= precision_width)
      k_need <- if (length(hit)) k_try[hit[1]] else NA_integer_
      
      k_show <- n_obs
      
      k_lo <- min(max(k_from, 2L), max(2L, n_obs - 2L))
      k <- seq.int(k_lo, k_show)
      f <- f_try[match(k, f_try$k), , drop = FALSE]
      
      set.seed(1L)
      w_run <- vapply(k, function(kk) {
        if (kk >= n_obs) return(w0)
        return(mean(vapply(seq_len(n_perm_w), function(b) {
          .width_of(sample(z, kk, replace = FALSE))
        }, numeric(1))))
      }, numeric(1))
      
      return(data.frame(
        type = row$type,
        group = row$group,
        k = k,
        w = w_run,
        lo = w_run * f$f_lo,
        hi = w_run * f$f_hi,
        observed = k <= n_obs,
        n_obs = n_obs,
        k_need = k_need,
        stringsAsFactors = FALSE))
    }))
  
  has_prec <- !is.null(prec) && nrow(prec) > 0
  
  if (has_prec) {
    
    prec <- .type_f(prec)
    
    prec <- prec %>%
      dplyr::left_join(
        dplyr::select(diag_plot, "type", "group",
                      "col_precision"),
        by = c("type", "group"))
    
    prec_obs <- prec[prec$observed, , drop = FALSE]
    prec_prj <- prec[!prec$observed, , drop = FALSE]
    
    prec_key <- prec %>%
      dplyr::group_by(.data$type, .data$type_f, .data$group) %>%
      dplyr::summarize(
        n_obs = .data$n_obs[1],
        k_need = .data$k_need[1],
        w_at_n = .data$w[match(.data$n_obs[1], .data$k)],
        .groups = "drop")
    
    y_prec <- c(0, max(c(prec$hi, precision_width),
                       na.rm = TRUE) * 1.08)
    
    p_prec <- ggplot2::ggplot(
      prec,
      ggplot2::aes(x = .data$k)) +
      
      ggplot2::annotate(
        "rect",
        xmin = -Inf, xmax = Inf,
        ymin = 0, ymax = precision_width,
        fill = "grey70", alpha = 0.18) +
      
      ggplot2::geom_hline(
        yintercept = precision_width,
        color = "grey25",
        linetype = "dashed",
        linewidth = 0.4) +
      
      ggplot2::geom_ribbon(
        data = prec_obs,
        ggplot2::aes(ymin = .data$lo, ymax = .data$hi,
                     fill = .data$col_precision),
        alpha = 0.22) +
      
      { if (nrow(prec_prj))
        ggplot2::geom_ribbon(
          data = prec_prj,
          ggplot2::aes(ymin = .data$lo, ymax = .data$hi),
          fill = "grey60", alpha = 0.14) } +
      
      ggplot2::geom_line(
        data = prec_obs,
        ggplot2::aes(y = .data$w,
                     color = .data$col_precision),
        linewidth = 0.7) +
      
      { if (nrow(prec_prj))
        ggplot2::geom_line(
          data = prec_prj,
          ggplot2::aes(y = .data$w),
          color = "grey45",
          linetype = "dotted",
          linewidth = 0.6) } +
      
      ggplot2::geom_point(
        data = prec_key,
        ggplot2::aes(x = .data$n_obs, y = .data$w_at_n),
        color = "grey25", size = 1.9,
        inherit.aes = FALSE) +
      
      ggplot2::annotate(
        "text",
        x = -Inf, y = precision_width,
        label = paste0("allowed ", .md_pct(precision_width),
                       " (\u00b1", .md_pct(precision_width / 2),
                       ")"),
        hjust = -0.08, vjust = -0.6,
        size = 2.8, color = "grey40") +
      
      .facet() +
      
      ggplot2::scale_color_manual(
        values = band_pal, guide = "none") +
      ggplot2::scale_fill_manual(
        values = band_pal, guide = "none") +
      .pct_axis() +
      ggplot2::scale_x_continuous(
        breaks = .breaks_int,
        expand = ggplot2::expansion(mult = 0.08)) +
      
      ggplot2::labs(
        title = "Precision",
        
        subtitle = paste0(
          "Spread across replicates; no wider than ",
          .md_pct(precision_width), " (\u00b1",
          .md_pct(precision_width / 2), ")"),
        x = "Replicates",
        y = "Spread width") +
      
      .base_theme()
    
  } else {
    
    p_prec <- ggplot2::ggplot() +
      ggplot2::annotate(
        "text", x = 0, y = 0,
        label = "Too few replicates to estimate the spread.",
        size = 3.2, color = "grey40") +
      ggplot2::labs(title = "Precision") +
      ggplot2::theme_void()
  }
  
  ## Replicates needed:
  
  prob <- do.call(rbind, lapply(
    seq_len(nrow(diag)),
    function(i) {
      
      row <- diag[i, ]
      
      if (!is.finite(row$err_sd) || row$err_sd <= 0) {
        return(NULL)
      }
      
      gap <- abs(abs(row$err_mean) - error_threshold)
      if (!is.finite(gap) || gap <= 0) return(NULL)
      
      n_target <- if (isTRUE(row$n_needed <= n_practical)) {
        row$n_needed
      } else {
        NA_integer_
      }
      
      n_hi <- max(row$n_reps, n_target, 10L, na.rm = TRUE)
      n_hi <- as.integer(ceiling(n_hi * 1.15))
      
      k <- seq.int(2L, n_hi)
      ncp <- gap / (row$err_sd / sqrt(k))
      crit <- stats::qt(1 - alpha / 2, df = k - 1L)
      
      dt_proj <- data.frame(
        n_reps = k,
        p_settled = 1 - stats::pt(
          crit, df = k - 1L, ncp = ncp),
        stringsAsFactors = FALSE)
      
      p_at <- if (row$n_reps >= 2L) {
        1 - stats::pt(
          stats::qt(1 - alpha / 2, df = row$n_reps - 1L),
          df = row$n_reps - 1L,
          ncp = gap / (row$err_sd / sqrt(row$n_reps)))
      } else {
        NA_real_
      }
      
      out <- dt_proj
      out$band <- ifelse(
        out$p_settled >= settle_target, "within", "outside")
      out$type <- row$type
      out$group <- row$group
      out$n_needed <- row$n_needed
      out$n_reps_at <- row$n_reps
      out$p_at <- p_at
      out$is_settled <- row$is_settled
      
      return(out)
    }))
  
  p_rep <- NULL
  
  if (!is.null(prob) && nrow(prob)) {
    
    prob <- .type_f(prob)
    
    .bridge <- function(df) {
      
      df <- df[order(df$n_reps), , drop = FALSE]
      if (nrow(df) < 2L) return(df)
      
      chg <- which(df$band[-1] != df$band[-nrow(df)])
      if (!length(chg)) return(df)
      
      extra <- df[chg + 1L, , drop = FALSE]
      extra$band <- df$band[chg]
      
      return(rbind(df, extra))
    }
    
    prob <- do.call(rbind, lapply(
      split(prob,
            interaction(prob$type, prob$group, drop = TRUE)),
      .bridge))
    
    marks <- prob %>%
      dplyr::distinct(
        .data$type, .data$group, .data$type_f,
        .data$n_needed, .data$n_reps_at, .data$p_at,
        .data$is_settled)
    
    marks$col_settled <- ifelse(
      marks$is_settled, "within", "outside")
    
    vline_need <- marks[
      is.finite(marks$n_needed) &
        marks$n_needed <= n_practical, , drop = FALSE]
    
    over_need <- marks[
      is.finite(marks$n_needed) &
        marks$n_needed > n_practical, , drop = FALSE]
    
    p_rep <- ggplot2::ggplot(
      prob,
      ggplot2::aes(x = .data$n_reps,
                   y = .data$p_settled,
                   color = .data$band,
                   group = interaction(.data$type, .data$group,
                                       .data$band))) +
      
      ggplot2::geom_hline(
        yintercept = settle_target,
        color = "grey45",
        linetype = "dashed",
        linewidth = 0.5) +
      
      { if (nrow(vline_need))
        ggplot2::geom_vline(
          data = vline_need,
          ggplot2::aes(xintercept = .data$n_needed),
          color = "grey45",
          linetype = "dashed",
          linewidth = 0.5,
          inherit.aes = FALSE) } +
      
      { if (nrow(vline_need))
        ggplot2::geom_text(
          data = vline_need,
          ggplot2::aes(x = .data$n_needed, y = 0.08,
                       label = paste(.data$n_needed, "needed")),
          inherit.aes = FALSE,
          hjust = -0.12, size = 2.8, color = "grey40") } +
      
      { if (nrow(over_need))
        ggplot2::geom_text(
          data = over_need,
          ggplot2::aes(x = Inf, y = 0.5,
                       label = paste("not settled within",
                                     n_practical, "replicates")),
          inherit.aes = FALSE,
          hjust = 1.08, size = 2.8, color = "grey40") } +
      
      ggplot2::geom_line(linewidth = 0.7) +
      
      ggplot2::geom_point(
        data = marks[is.finite(marks$p_at), , drop = FALSE],
        ggplot2::aes(x = .data$n_reps_at, y = .data$p_at,
                     color = .data$col_settled),
        inherit.aes = FALSE,
        size = 2.4,
        show.legend = FALSE) +
      
      .facet() +
      
      ggplot2::scale_color_manual(
        values = band_pal, guide = "none") +
      ggplot2::scale_y_continuous(
        labels = scales::label_percent(accuracy = 1),
        breaks = seq(0, 1, by = 0.25),
        limits = c(0, 1),
        expand = ggplot2::expansion(mult = c(0, 0.12))) +
      ggplot2::scale_x_continuous(
        breaks = .breaks_int,
        expand = ggplot2::expansion(mult = 0.06)) +
      
      ggplot2::annotate(
        "text",
        x = Inf, y = settle_target,
        label = paste(.md_pct(settle_target), "target"),
        hjust = 1.1, vjust = 1.5,
        size = 2.8, color = "grey40") +
      
      ggplot2::labs(
        title = "Replicates needed",
        subtitle = paste0(
          "Against a ", .md_pct(settle_target), " target"),
        x = "Replicates in a repeat run",
        y = "Chance of a conclusive verdict") +
      
      .base_theme()
  }
  
  x_rep <- range(
    c(if (has_pred) pred$n_reps else dt_points$replicate,
      if (has_prec) prec$k),
    na.rm = TRUE)
  
  x_pad <- max(0.04 * diff(x_rep), 0.5)
  x_lim <- x_rep + c(-1, 1) * x_pad
  
  p_acc <- p_acc +
    ggplot2::coord_cartesian(
      xlim = x_lim,
      ylim = y_rng + c(-1, 1) * 0.08 * diff(y_rng))
  
  if (has_prec) {
    p_prec <- p_prec +
      ggplot2::coord_cartesian(xlim = x_lim, ylim = y_prec)
  }
  
  ## Assembly:
  
  panels <- list()
  
  if (plot_what %in% c("coverage", "all")) {
    panels <- c(panels, list(p_acc))
  }
  if (plot_what %in% c("all", "precision")) {
    panels <- c(panels, list(p_prec))
  }
  
  show_rep <- any(
    !diag$is_settled |
      (is.finite(diag$n_needed) &
         diag$n_reps < 2L * diag$n_needed))
  
  if (!is.null(p_rep) &&
      (identical(plot_what, "replicates") ||
       (identical(plot_what, "all") && show_rep))) {
    panels <- c(panels, list(p_rep))
  }
  if (!length(panels)) panels <- list(p_acc)
  
  set_subtitle <- if (is.finite(m_at)) {
    sprintf(
      "Evaluated for: %s tag%s%s",
      format(m_at, big.mark = ","),
      ifelse(m_at == 1, "", "s"),
      ifelse(has_groups, " per group", ""))
  } else {
    NULL
  }
  
  p <- patchwork::wrap_plots(panels, nrow = 1, widths = 1) +
    patchwork::plot_annotation(
      title = "Study design diagnostics",
      subtitle = set_subtitle,
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(
          face = "bold", size = 16),
        plot.subtitle = ggplot2::element_text(
          color = "grey45", size = 10)))
  
  if (plot) suppressWarnings(print(p))
  
  return(
    structure(
      list(
        summary = obj$summary,
        grouped = has_groups,
        targets = set_target,
        m = m_at,
        error_threshold = error_threshold,
        precision_width = precision_width,
        conf = conf,
        settle_target = settle_target,
        alpha = alpha,
        n_min = n_min,
        spread = spread,
        provisional = is_provisional,
        diagnostics_table = diag,
        width_by_m = width_m,
        mc_curve = if (has_curve) curve else NULL,
        plot = p),
      class = "movedesign_check"))
}


#' @title Interactively configure movement design setup
#' 
#' @description
#' Guides the user to assign each argument required for a movement design
#' workflow, including species label and key simulation settings. Users
#' may choose to set a specific population sample size (number of animals
#' tagged/to be tagged) or optimize the population sample size considering
#' a specific analytical target.
#' 
#' @details
#' The argument `data` is **required** and must be supplied directly (as
#' a list of telemetry objects, obtained from `ctmm::as.telemetry()`).
#' The argument `models` is optional, and if omitted, models will be
#' fitted automatically.
#' 
#' @param data A named list of simulated movement datasets, each a
#'   `telemetry` object compatible with `ctmm` `R` package. Each object
#'   must contain valid metadata and timestamped locations.
#' @param models (Optional) Named list of fitted ctmm models (from
#'   `ctmm::ctmm.fit()` or `ctmm::ctmm.select()`). If not supplied,
#'   models are fitted automatically.
#' @param parallel Logical. If `TRUE`, enables parallel processing.
#' 
#' @return
#' An object of class `movedesign_input` (and `movedesign`). This is
#' a structured S3 list containing all validated inputs, model fits,
#' and derived parameters for the study design workflow.
#' 
#' @examples
#' if(interactive()) {
#'   data(buffalo)
#'   md_params <- md_configure(data = buffalo)
#' }
#' 
#' @seealso [`md_prepare()`]
#' 
#' @importFrom ctmm %#%
#' 
#' @export
md_configure <- function(data, models = NULL, parallel = FALSE) {
  
  if (is.null(data)) stop(
    "'data' is a required argument and must not be NULL.")
  
  valid_units <- c("day", "days",
                   "hour", "hours",
                   "week", "weeks",
                   "year", "years")
  
  # Maps any valid unit input to its plural form for consistency:
  normalize_unit <- function(unit) {
    unit <- tolower(unit)
    if (unit %in% c("day", "days")) return("days")
    if (unit %in% c("hour", "hours")) return("hours")
    if (unit %in% c("week", "weeks")) return("weeks")
    if (unit %in% c("year", "years")) return("years")
    return(NULL)
  }
  
  # Prompt for value with optional validation:
  .ask_input <- function(prompt,
                         default = NULL,
                         validate = NULL,
                         details = "") {
    
    repeat {
      cat("\n", .msg(prompt, "success"))
      if (nzchar(details)) cat(.msg(paste("", details), "success"))
      if (!is.null(default)) cat(paste0(" [", default, "]"))
      cat("\n")
      
      input <- readline(.msg("  Enter value: ", "main"))
      input <- if (input == "" && !is.null(default))
        default else input
      
      result <- tryCatch(
        if (is.null(validate)) TRUE else validate(input),
        error = function(e) "Validation failed."
      )
      
      if (isTRUE(result)) return(input)
      
      # Show specific error message if returned
      cat(.msg(paste0("\n  ", if (is.character(result))
        result else "Invalid input. Try again."), "danger"))
    }
  }
  
  
  # Prompt for choice from options:
  .ask_choice <- function(prompt, choices) {
    
    repeat {
      cat("\n", .msg(prompt, "success"), "\n")
      for (i in seq_along(choices)) {
        cat(.msg(paste0("  [", i, "] "), "success"),
            choices[i], "\n", sep = "")
      }
      
      value <- readline(.msg("  Select option number: ", "main"))
      if (value %in% as.character(seq_along(choices)))
        return(as.integer(value))
      cat(.msg("\n  Invalid input. Please enter a valid number.\n",
               "danger"))
    }
  }
  
  cat(.header("Movement design interactive setup"))
  
  # Prompt for species label:
  species <- .ask_input(
    "Species label", NULL, function(x) nzchar(x),
    "(scientific or common name)?"
  )
  
  # Fit models automatically (if not provided):
  if (is.null(models)) {
    cat("\nNo models provided. Fitting models automatically...\n")
    models <- fitting_models(data, parallel = FALSE)
    cat("Models fitted successfully!\n")
  } else {
    if (!all(sapply(models, function(m)
      inherits(m, c("ctmm")))))
      stop("Models must be from ctmm.fit() or ctmm.select().")
  }
  names(models) <- names(data)
  
  # Workflows:
  
  sample_mode <- .ask_choice(
    "Do you want to:",
    c("Verify study design for a specific population sample size",
      "Find the optimal study design required for a target")
  )
  # sample_mode <- .ask_choice(
  #   "Do you want to:",
  #   c("Verify study design for a specific population sample size",
  #     "Find the minimum population sample size required for a target")
  # )
  
  which_m <- NULL
  n_individuals <- NULL
  dur <- dti <- NULL
  objective <- NULL
  target_param <- NULL
  
  # Research target:
  
  # set_target <- .ask_choice(
  #   "Which research target:",
  #   c("Home range estimation",
  #     "Speed & distance estimation",
  #     "Both"))
  set_target <- .ask_choice(
    "Which research target:",
    c("Home range estimation",
      "Speed & distance estimation"))
  set_target <- switch(set_target,
                       "hr", "ctsd", c("hr", "ctsd"))
  
  # Analytical target:
  
  which_meta <- .ask_choice(
    "Which analytical target:",
    c(paste0("Mean estimate of ",
             .msg("sampled population", "success")),
      paste0("Compare estimates of ", .msg("two", "success"),
             " sampled groups")))
  
  if (which_meta == 1) which_meta <- "mean"
  if (which_meta == 2) which_meta <- "ratio"
  
  # Population sample size:
  
  if (sample_mode == 1) {
    n_individuals <- as.integer(.ask_input(
      "Enter population sample size (number of individuals):",
      NULL, function(x) {
        val <- suppressWarnings(as.integer(x))
        if (is.na(val) || val <= 0)
          return("Must be a positive integer.")
        if (!is.null(groups) && val %% 2 != 0)
          return("Must be even when 'groups' is defined.")
        TRUE  } ))
    which_m <- "set_m"
  } else {
    n_individuals <- as.integer(.ask_input(
      "Enter maximum population sample size (number of individuals):",
      NULL, function(x) {
        val <- suppressWarnings(as.integer(x))
        if (is.na(val) || val <= 0)
          return("Must be a positive integer.")
        if (!is.null(groups) && val %% 2 != 0)
          return("Must be even when 'groups' is defined.")
        TRUE  } ))
    which_m <- "get_m"
    
    # opt_choices <- c("Duration", "Interval")
    # opt_idx <- .ask_choice(
    #   "Which sampling parameter to optimize?", opt_choices)
    # objective <- "sampling_parameters"
    # target_param <- opt_choices[opt_idx]
  }
  
  # Groups (optional):
  
  groups <- NULL
  grouped <- FALSE
  if (which_meta == "ratio") {
    
    groups_var <- .ask_input(
      "Groups object:", NULL,
      function(x) x == "" || exists(x, .GlobalEnv),
      "(named list of groups in environment)")
    groups <- if (groups_var != "") {
      get(groups_var, .GlobalEnv)
    } else {
      NULL
    }
    
    if (!is.null(groups)) {
      groups <- .md_check_groups(groups, names(data))$groups
    }
    
    grouped <- TRUE
  }
  
  # Sampling duration:
  
  if (sample_mode == 1) {
    .header("Sampling parameters")
    
    dur_unit <- .ask_input(
      "Sampling duration unit", "days",
      function(x) !is.null(normalize_unit(x)),
      "(day[s], hour[s], week[s], year[s]):")
    dur_value <- as.numeric(.ask_input(
      "Sampling duration value:", NULL, function(x)
        suppressWarnings(!is.na(as.numeric(x))),
      paste0("(e.g. '10' for 10 ", dur_unit, ")")))
    
    # dur_unit <- normalize_unit(dur_unit)
    dur <- list(value = dur_value, unit = dur_unit)
  }
  
  # Sampling interval:
  
  if (sample_mode == 1) {
    dti_unit <- .ask_input(
      "Sampling interval unit", "hours",
      function(x) !is.null(normalize_unit(x)),
      "(second[s], minute[s], hour[s]):")
    dti_value <- as.numeric(.ask_input(
      "Sampling interval value", NULL, function(x)
        suppressWarnings(!is.na(as.numeric(x))),
      paste0("(e.g. '1' for 1 ", dti_unit, ")")))
    
    # dti_unit <- normalize_unit(dti_unit)
    dti <- list(value = dti_value, unit = dti_unit)
  }
  
  # Individual variation:
  
  add_individual_variation <- as.logical(.ask_input(
    "Add individual variation?", "FALSE",
    function(x) x %in% c("TRUE", "FALSE"),
    "(TRUE or FALSE)"
  ))
  
  # Parallel execution:
  
  parallel <- as.logical(.ask_input(
    "Run in parallel?", "FALSE",
    function(x) x %in% c("TRUE", "FALSE"),
    "(TRUE or FALSE)"
  ))
  
  cat(.msg("\nAll arguments assigned.\n", "success"))
  
  meanfitList <- list(mean(models))
  names(meanfitList) <- "All"
  
  if (add_individual_variation) {
    sigma <- suppressWarnings(extract_pars(meanfitList, "sigma"))
    tau_p <- suppressWarnings(extract_pars(meanfitList, "position"))
    tau_v <- suppressWarnings(extract_pars(meanfitList, "velocity"))
  } else {
    sigma <- extract_pars(models, "sigma", meta = TRUE)
    tau_p <- extract_pars(models, "position", meta = TRUE)
    tau_v <- extract_pars(models, "velocity", meta = TRUE)
  }
  
  mu <- list(array(0, dim = 2, dimnames = list(c("x", "y"))))
  names(sigma) <- names(tau_p) <- names(tau_v) <- "All"
  names(mu) <- "All"
  
  if (!is.null(groups)) {
    
    groups <- list(groups, list(A = c(), B = c()))
    
    fitA <- models[groups[[1]][["A"]]]
    fitB <- models[groups[[1]][["B"]]]
    
    meanfitA <- tryCatch(
      mean(fitA) %>%
        suppressMessages() %>%
        suppressWarnings() %>%
        quiet(),
      error = function(e) e)
    
    meanfitB <- tryCatch(
      mean(fitB) %>%
        suppressMessages() %>%
        suppressWarnings() %>%
        quiet(),
      error = function(e) e)
    
    if (inherits(meanfitA, "error") ||
        inherits(meanfitB, "error")) {
      stop(paste0(
        "Extraction ", .msg("failed", "danger"),
        " for one or both groups."))
      
    } else {
      meanfitList <- list(meanfitList[[1]], meanfitA, meanfitB)
      names(meanfitList) <- c("All", "A", "B")
    }
    
    mu <- list(mu[[1]], mu[[1]], mu[[1]])
    
    seed0 <- generate_seed()
    
    fitA <- tryCatch({
      simulate_seeded(meanfitList[["A"]], seed0)
    }, error = function(e) {
      message("A warning occurred:", conditionMessage(e), "\n")
    })
    
    fitB <- tryCatch({
      simulate_seeded(meanfitList[["B"]], seed0)
    }, error = function(e) {
      message("A warning occurred:", conditionMessage(e), "\n")
    })
    
    validate_A <- tryCatch({
      ctmm::simulate(fitA, t = seq(0, 100, by = 1), seed = seed0)
    }, error = function(e) {
      return(NULL)
    })
    
    validate_B <- tryCatch({
      ctmm::simulate(fitB, t = seq(0, 100, by = 1), seed = seed0)
    }, error = function(e) {
      return(NULL)
    })
    
    if (is.null(validate_A) || is.null(validate_B)) {
      bug_group <- c()
      if (is.null(validate_A)) bug_group <- c(bug_group, "A")
      if (is.null(validate_B)) bug_group <- c(bug_group, "B")
      
      stop("Validation ", .msg("failed", "danger"),
           " of group(s): ", .msg(toString(bug_group), "danger"))
    }
    
    fit <- list(A = fitA, B = fitB)
    
    sigma <- c(sigma, lapply(1:2, function(x) {
      suppressWarnings(extract_pars(
        obj = fit[[x]],
        name = "sigma", meta = TRUE)[[1]])
    }))
    names(sigma) <- c("All", "A", "B")
    
    tau_p <- c(tau_p, lapply(1:2, function(x) {
      suppressWarnings(extract_pars(
        obj = fit[[x]],
        name = "position", meta = TRUE)[[1]])
    }))
    names(tau_p) <- c("All", "A", "B")
    
    tau_v <- c(tau_v, lapply(1:2, function(x) {
      suppressWarnings(extract_pars(
        obj = fit[[x]],
        name = "velocity", meta = TRUE)[[1]])
    }))
    names(tau_v) <- c("All", "A", "B")
    
    mu <- list(array(0, dim = 2,
                     dimnames = list(c("x", "y"))),
               array(0, dim = 2,
                     dimnames = list(c("x", "y"))),
               array(0, dim = 2,
                     dimnames = list(c("x", "y"))))
    names(mu) <- c("All", "A", "B")
    
  } # end of if (!is.null(groups))
  
  if (which_meta == "ratio") which_meta <- "compare"
  
  design <- movedesign_input(list(
    data = data,
    data_type = "selected",
    get_species = species,
    n_individuals = as.numeric(n_individuals),
    dur = dur,
    dti = dti,
    add_ind_var = add_individual_variation,
    grouped = ifelse(!is.null(groups), TRUE, FALSE),
    groups = groups,
    set_target = set_target,
    which_meta = which_meta,
    which_m = which_m,
    parallel = parallel,
    fitList = models,
    meanfitList = meanfitList,
    sigma = sigma,
    tau_p = tau_p,
    tau_v = tau_v,
    mu = mu))
  
  return(design)
}


#' @title Plot meta-analyses outputs
#' 
#' @description
#' Computes summary statistics and generates a ggplot object visualizing
#' relative error across population sample sizes for one or more
#' metrics. Supports both one or two groups.
#' 
#' @keywords internal
#' @noRd
.md_plot_meta <- function(x,
                          error_threshold = NULL,
                          set_target = c("hr", "ctsd"),
                          has_groups = FALSE) {
  
  ci <- 0.95
  pal <- c("TRUE" = "#007d80", "FALSE" = "#A12C3B")
  
  if (has_groups) {
    out <- x[x$group != "All", ]
    set_shapes <- c(21, 24)
    set_shapes_manual <- c(16, 17)
  } else {
    out <- x[x$group == "All", ]
    set_shapes <- c(21, 21)
    set_shapes_manual <- c(16, 16)
  }
  
  if (!is.null(error_threshold)) {
    out <- out %>%
      dplyr::mutate(
        overlaps = factor(
          if (length(error_threshold) == 1L) {
            abs(.data$error) <= error_threshold
          } else {
            abs(.data$error) >= error_threshold[1] &
              abs(.data$error) <= error_threshold[2]
          },
          levels = c(TRUE, FALSE)
        ),
        highlight = FALSE
      )
  } else {
    out <- out %>%
      dplyr::mutate(overlaps = TRUE)
  }
  
  out_mean <- .summarize_error(out, conf_level = ci,
                               error_threshold = error_threshold)
  
  if (!is.null(error_threshold)) {
    out_mean <- out_mean %>%
      dplyr::mutate(top_facet = .data$type == "hr") %>%
      dplyr::ungroup()
  } else {
    out_mean <- out_mean %>%
      dplyr::mutate(top_facet = .data$type == "hr",
                    overlaps = TRUE) %>%
      dplyr::ungroup()
  }
  
  label_ci <- paste0(ci * 100, "%")
  label_threshold <- if (length(error_threshold) == 1L) {
    sprintf("%s%%", round(error_threshold * 100, 0))
  } else {
    sprintf("%s\u2013%s%%", round(error_threshold[1] * 100, 0),
            round(error_threshold[2] * 100, 0))
  }
  label_threshold_lower <- if (length(error_threshold) == 1L) {
    sprintf("%s%%", round(error_threshold * 100, 0))
  } else {
    sprintf("%s%%", round(error_threshold[1] * 100, 0))
  }
  label_threshold_upper <- if (length(error_threshold) == 1L) {
    sprintf("%s%%", round(error_threshold * 100, 0))
  } else {
    sprintf("%s%%", round(error_threshold[2] * 100, 0))
  }
  labels_target <- c("hr" = "Home range area estimation",
                     "ctsd" = "Speed \u0026 distance estimation")
  
  only_one_m <- ifelse(length(unique(out$m)) == 1, TRUE, FALSE)
  # if (only_one_m) out$m <- factor(out$m)
  
  m_resampled <- out_mean$m[out_mean$n > 1L]
  
  p <- out_mean %>%
    ggplot2::ggplot(
      ggplot2::aes(
        x = if (has_groups && length(unique(.data$m)) == 1) {
          as.factor(.data$m)
        } else {
          .data$m
        },
        y = .data$error,
        group = .data$group,
        shape = .data$group,
        color = .data$overlaps,
        fill = .data$overlaps)) +
    
    ggplot2::geom_hline(
      yintercept = 0,
      linewidth = 0.3,
      linetype = "solid") +
    
    {
      ymin <- if (length(error_threshold) == 1L)
        -error_threshold else error_threshold[1]
      ymax <- if (length(error_threshold) == 1L)
        error_threshold else error_threshold[2]
      
      ggplot2::annotate(
        "rect",
        xmin = -Inf, xmax = Inf,
        ymin = ymin, ymax = ymax,
        alpha = 0.05)
    } +
    
    {
      y_lines <- if (length(error_threshold) == 1L)
        c(-error_threshold, error_threshold) else error_threshold
      
      ggplot2::geom_hline(
        yintercept = y_lines,
        linetype = "dashed",
        linewidth = 0.35,
        alpha = 0.8)
    } +
    
    {
      ymax <- if (length(error_threshold) == 1L)
        error_threshold else error_threshold[2]
      
      ggplot2::annotate(
        "text",
        x = Inf, y = ymax,
        label = paste0("+", label_threshold_upper),
        hjust = 1.08,
        vjust = -0.5,
        size = 3.2)
    } +
    
    {
      ymin <- if (length(error_threshold) == 1L)
        -error_threshold else error_threshold[1]
      
      ggplot2::annotate(
        "text",
        x = Inf, y = ymin,
        label = paste0("\u2212", label_threshold_lower),
        hjust = 1.08,
        vjust = 1.5,
        size = 3.2)
    } +
    
    {
      if (!only_one_m)
        ggplot2::geom_jitter(
          data = dplyr::filter(out, .data$m %in% m_resampled),
          mapping = ggplot2::aes(
            x = .data$m,
            y = .data$error,
            group = .data$group,
            shape = .data$group,
            color = .data$overlaps,
            fill = .data$overlaps),
          position = ggplot2::position_jitterdodge(
            dodge.width = 1.5),
          size = 3,
          alpha = 0.25)
    } +
    
    ggplot2::geom_linerange(
      ggplot2::aes(
        ymin = .data$pred_lci,
        ymax = .data$pred_uci),
      position = ggplot2::position_dodge(width = 0.5),
      color = "grey20",
      linewidth = 3,
      alpha = 0.18,
      show.legend = FALSE ) +
    
    ggplot2::geom_linerange(
      ggplot2::aes(
        ymin = .data$error_lci,
        ymax = .data$error_uci),
      position = ggplot2::position_dodge(width = 0.5),
      linewidth = 1.1,
      alpha = 0.55,
      show.legend = FALSE) +
    
    ggplot2::geom_point(
      position = ggplot2::position_dodge(width = 0.5),
      size = 6,
      show.legend = TRUE) +
    
    {
      if (length(set_target) > 1)
        ggplot2::facet_wrap(
          . ~ .data$type,
          scales = "free_y",
          labeller = ggplot2::labeller(labels_target))
    } +
    
    ggplot2::labs(
      x = "Population sample size",
      y = "Relative error (%)",
      caption = paste0(
        "Narrow bar: ", label_ci, " confidence interval\n",
        "Wide bar: ", label_ci, " prediction interval")) +
    
    {
      if (!is.null(error_threshold)) {
        ggplot2::scale_fill_manual(
          name = paste0(
            "Within error threshold (\u00B1",
            label_threshold, ")?"),
          breaks = c("TRUE", "FALSE"),
          values = pal,
          drop = FALSE,
          guide = ggplot2::guide_legend(
            override.aes = list(
              color = pal,
              fill = pal,
              size = 3),
            order = 1,
            label.vjust = 0.4))
      } else {
        ggplot2::scale_fill_manual(
          values = pal, drop = FALSE)
      }
    } +
    
    {
      if (length(unique(out$m)) == 2) {
        ggplot2::scale_x_continuous(
          breaks = unique(out$m))
      } else if (!only_one_m) {
        ggplot2::scale_x_continuous(
          breaks = scales::breaks_pretty())
      }
    } +
    
    ggplot2::scale_y_continuous(
      labels = scales::percent,
      breaks = scales::breaks_pretty(),
      expand = ggplot2::expansion(mult = c(0.05, 0.10))) +
    
    ggplot2::scale_color_manual(
      values = c(pal[1], pal[2]), drop = FALSE) +
    
    {
      if (has_groups)
        ggplot2::scale_shape_manual(
          "Groups:", values = c(16, 17))
    } +
    
    ggplot2::scale_alpha_continuous(
      range = c(0.3, 0.3)) +
    
    {
      if (has_groups)
        ggplot2::guides(
          color = ggplot2::guide_legend(
            override.aes = list(
              shape = 22,
              size = 4,
              fill = c(pal[1], pal[2]))))
    } +
    
    .theme_movedesign_report()
  
  if (!has_groups) {
    p <- p + ggplot2::guides(shape = "none", color = "none")
  }
  
  if (is.null(error_threshold)) {
    p <- p + ggplot2::guides(fill = "none", color = "none")
  }
  
  return(list(plot = p,
              dt_plot = out,
              dt_plot_means = out_mean))
  
}


#' @title Prepare optimization setup
#' 
#' @keywords internal
#' @noRd
.md_optimize_setup <- function(obj,
                               n_replicates,
                               error_threshold,
                               plot,
                               verbose,
                               parallel,
                               ncores,
                               trace,
                               ...) {
  
  dots <- list(...)
  .seeds <- dots[[".seeds"]] %||% NULL
  .n_min <- dots[[".n_min"]] %||% 5
  .console_alert <- dots[[".console_alert"]] %||% TRUE
  
  tmp_N_area <- suppressWarnings(
    extract_dof(obj$meanfitList, "area"))[[1]]
  tmp_N_speed <- suppressWarnings(
    extract_dof(obj$meanfitList, "speed"))[[1]]
  
  if ("hr" %in% obj$set_target && tmp_N_area < 30) {
    warning(paste0(
      "Effective sample size (for area) ",
      "in the original dataset is low (N = ",
      round(tmp_N_area, 1), "). Evaluate outputs with caution."))
  }
  
  if ("ctsd" %in% obj$set_target && tmp_N_speed < 30) {
    warning(paste0(
      "Effective sample size (for speed) ",
      "in the original dataset is low (N = ",
      round(tmp_N_speed, 1), "). Evaluate outputs with caution."))
  }
  
  tau_p <- obj$tau_p
  if (obj$add_ind_var) {
    taup <- tau_p[[1]][3, "value"] %#% tau_p[[1]][3, "unit"]
  } else {
    taup <- tau_p[[1]][2, "value"] %#% tau_p[[1]][2, "unit"]
  }
  
  error_label <- paste0(round(error_threshold * 100, 0), "%")
  
  .get_ess <- function(target_error) {
    
    if (abs(target_error) >= 0.6791068) return(1)
    target_error <- target_error * 0.5
    if (abs(target_error) <= 0.0125) return(1000)
    
    target_error <- -abs(target_error)
    a_hat <- -0.01084036
    b_hat <- -0.66826640
    c_hat <-  0.86579770
    
    N1 <- (b_hat / (target_error - a_hat))^(1 / c_hat)
    
    return(N1)
  }
  
  N1 <- .get_ess(error_threshold)
  
  thresholdList <- list(
    "0.01" = c(350, 5000), "0.05" = c(200, 2000),
    "0.10" = c(80, 1000), "0.25" = c(30, 500),
    "0.50" = c(10, 200), "default" = c(5, 100))
  numeric_keys <- setdiff(names(thresholdList), "default")
  idx <- which(error_threshold <= as.numeric(numeric_keys))[1]
  threshold_key <- if (!is.na(idx)) numeric_keys[idx] else "default"
  
  N2 <- thresholdList[[threshold_key]][2]
  
  .warn <- function(total_years, error_threshold_label) {
    if (total_years > 5) {
      
      cat('', msg_warning("!"),
          paste0("Error threshold is set to ",
                 msg_warning(error_threshold_label), ","), "\n",
          ' ', paste0(
            "Meeting it may require very long tracking durations."))
      
      if (!interactive()) {
        warning("Long tracking durations may be required. ",
                "Proceeding without confirmation ",
                "(non-interactive session).", call. = FALSE)
        return(invisible(TRUE))
      }
      
      # Ask user whether to proceed:
      proceed <- readline(
        prompt = "Do you wish to proceed? (y/n): ")
      while (!tolower(proceed) %in% c("y", "n")) {
        proceed <- readline(
          prompt = "Please type 'y' to continue or 'n' to stop: ")
      }
      
      if (tolower(proceed) == "n") stop("Execution stopped by user.")
      
    }
  }
  
  total_years <- "years" %#% (N1 * taup)
  
  proceed <- TRUE
  if ("hr" %in% obj$set_target)
    proceed <- .warn(total_years, error_label)
  
  return(list(proceed = proceed,
              obj = obj,
              n_replicates = n_replicates,
              error_threshold = error_threshold,
              N1 = N1,
              N2 = N2,
              .n_min = .n_min,
              .console_alert = .console_alert,
              .seeds = .seeds,
              ncores = ncores,
              plot = plot,
              verbose = verbose,
              parallel = parallel,
              trace = trace))
}


#' @title Execute optimization
#' 
#' @keywords internal
#' @noRd
.md_optimize_execute <- function(prep, trace) {
  
  if (!prep$proceed) {
    message("Execution stopped by user.")
    return(invisible(NULL))
  }
  
  .configure_sampling <- function(obj,
                                  optimal_dur,
                                  optimal_dti,
                                  tauv = NULL,
                                  max_hr_obs = 2000,
                                  max_sd_obs = 1100,
                                  max_iter = 20) {
    
    set_target <- obj$set_target
    hr_dur <- hr_dti <- NULL
    ctsd_dur <- ctsd_dti <- NULL
    
    count <- 0
    for (target in set_target) {
      
      if (target == "hr") {
        
        dti <- 1 %#% "day"
        dur <- optimal_dur
        if (dur <= dti) dti <- 1 %#% "hour"
        if (floor(dur / dti) < 5) dti <- 15 %#% "minutes"
        
        repeat {
          n_obs <- floor(dur / dti)
          if (n_obs <= max_hr_obs || count > max_iter) break
          dti <- dti * 2
          count <- count + 1
        }
        
        hr_dur <- fix_unit(dur, "seconds", convert = TRUE)
        hr_dti <- fix_unit(dti, "seconds", convert = TRUE)
      }
      
      if (target == "ctsd") {
        
        stopifnot(!is.null(tauv))
        
        dur <- 8 %#% "days"
        r <- 3 * ((1 / (1 - error_threshold) - 1)^(1 / 1.1))
        r <- min(r, 1)
        
        dti <- r * tauv
        step <- c(5, 15, 300, 1800, 86400)[
          findInterval(dti, c(0, 60, 300, 3600, 86400))]
        if (is.finite(dti) && dti >= step) {
          dti <- step * floor(dti / step)
        }
        
        repeat {
          n_obs <- floor(dur / dti)
          if (n_obs <= max_sd_obs || count > max_iter) break
          dur <- dur / 2
          count <- count + 1
          if (dur < 2 %#% "days") break
        }
        
        ctsd_dur <- fix_unit(dur, "seconds", convert = TRUE)
        ctsd_dti <- fix_unit(dti, "seconds", convert = TRUE)
      }
    }
    
    if (all(c("hr", "ctsd") %in% set_target)) {
      obj$dur <- hr_dur
    } else if ("hr" %in% set_target) {
      obj$dur <- hr_dur
    } else if ("ctsd" %in% set_target) {
      obj$dur <- ctsd_dur
    }
    if (all(c("hr", "ctsd") %in% set_target)) {
      obj$dti <- ctsd_dti
    } else if ("hr" %in% set_target) {
      obj$dti <- hr_dti
    } else if ("ctsd" %in% set_target) {
      obj$dti <- ctsd_dti
    }
    
    return(obj)
  }
  
  .worker <- function(r, m, obj, seeds = NULL, trace = FALSE) {
    
    if (trace) writeLines(paste0(
      crayon::yellow("  \u2015\u2015\u2015\u2015\u2015\u2015"),
      " Replicate ", crayon::yellow(r), " out of ",
      crayon::yellow(n_replicates)))
    
    obj$n_individuals <- ifelse(obj$grouped, m * 2, m)
    
    if (isTRUE(parallel)) obj$parallel <- FALSE
    
    if (is.null(seeds))
      return(md_run(obj, trace = FALSE))
    
    n_per_rep <- if (has_groups) m * 2 else m
    idx <- ((r - 1) * n_per_rep + 1):(r * n_per_rep)
    return(md_run(obj, .seeds = seeds[idx], trace = FALSE))
  }
  
  obj <- prep$obj
  add_ind_var <- obj$add_ind_var
  n_replicates <- prep$n_replicates
  error_threshold <- prep$error_threshold
  
  N1 <- prep$N1
  N2 <- prep$N2
  
  .n_min <- prep$.n_min
  .console_alert <- prep$.console_alert
  
  .seeds <- prep$.seeds
  
  ncores <- prep$ncores
  plot <- prep$plot
  verbose <- prep$verbose
  parallel <- prep$parallel
  trace <- prep$trace
  
  if (!is.null(.seeds) &&
      length(.seeds) != obj$n_individuals * n_replicates) {
    stop("Length of .seeds must equal no. of tags * replicates.")
  }
  
  . <- n <- m <- type <- NULL
  group <- groups <- top_facet <- NULL
  hr_dur <- hr_dti <- ctsd_dur <- ctsd_dti <- NULL
  error_mean <- error_sd <- NULL
  tmp_N_area <- tmp_N_speed <- NA
  
  set_target <- obj$set_target
  has_groups <- obj$grouped
  
  seedInit <- obj$seed
  tau_p <- obj$tau_p
  tau_v <- obj$tau_v
  
  .max_m <- m_init <- obj$n_individuals
  if (.max_m <= 8) .iter_step <- 2 else .iter_step <- 4
  
  m_min <- 5
  
  if (obj$add_ind_var) {
    taup <- tau_p[[1]][3, "value"] %#% tau_p[[1]][3, "unit"]
  } else {
    taup <- tau_p[[1]][2, "value"] %#% tau_p[[1]][2, "unit"]
  }
  
  m_seq <- .get_sequence(seq_len(.max_m),
                         .step = .iter_step,
                         .max_m = .max_m,
                         .automate_seq = TRUE,
                         grouped = obj$grouped)
  
  if (length(m_seq) == 0)
    stop("Error generating sequence of sample sizes.")
  
  # Sample sizes the search would refuse to stop at are not worth
  # running: each costs a full set of replicates, and for a speed
  # target a single fractal fit at m = 2 leaves one usable
  # individual, which no meta-analysis can take. Filtered before
  # `seeds_split` below, which divides by `length(m_seq)`.
  
  if (any(m_seq >= m_min)) {
    m_seq <- m_seq[m_seq >= m_min]
  } else {
    warning(sprintf(
      paste("Every candidate sample size is below %d tags,",
            "where the spread across replicates cannot be",
            "estimated.\n  Increase `n_individuals`."),
      m_min), call. = FALSE)
  }
  
  if (!is.null(.seeds)) {
    seeds_split <- split(
      .seeds, ceiling(seq_along(.seeds) /
                        (length(.seeds) / length(m_seq))))
  }
  
  err_prev <- setNames(
    replicate(length(set_target), rep(1, 10), simplify = FALSE),
    set_target)
  
  if (set_target == "hr")
    tmp_N_area <- suppressWarnings(
      extract_dof(obj$meanfitList, "area"))[[1]]
  if (set_target == "ctsd")
    tmp_N_speed <- suppressWarnings(
      extract_dof(obj$meanfitList, "speed"))[[1]]
  
  if ("hr" %in% set_target && tmp_N_area < 30) {
    warning(paste0(
      "Effective sample size (for area) ",
      "in the original dataset is low (N = ",
      round(tmp_N_area, 1), "). Evaluate outputs with caution."))
  }
  
  if ("ctsd" %in% set_target && tmp_N_speed < 30) {
    warning(paste0(
      "Effective sample size (for speed) ",
      "in the original dataset is low (N = ",
      round(tmp_N_speed, 1), "). Evaluate outputs with caution."))
  }
  
  N1_adj <- N1
  N2_adj <- N2
  
  message(crayon::yellow("Selecting"), " initial parameters...")
  
  
  if ("hr" %in% set_target) {
    
    optimal_dur <- round(taup * N1_adj)
    
    obj_updated <- .configure_sampling(
      obj = obj,
      optimal_dur = optimal_dur)
    
  } # end of hr
  
  if ("ctsd" %in% set_target) {
    
    tauv <- tau_v[[1]][2, "value"] %#% tau_v[[1]][2, "unit"]
    optimal_dur <- round(taup * N1_adj)
    optimal_dti <- round(tauv / 3)
    
    obj_updated <- .configure_sampling(
      obj = obj,
      optimal_dur = optimal_dur,
      optimal_dti = optimal_dti,
      tauv = tauv)
    
  } # end of ctsd
  
  message("...Parameters ", crayon::yellow("selected"), ".")
  
  message(paste0(
    "Running ", crayon::yellow("simulations"), " ",
    "for the following ", crayon::cyan("population"), " ",
    "sample sizes:"))
  
  obj <- obj_updated
  obj$add_ind_var <- add_ind_var
  
  msg_seq_txt <- format(m_seq, big.mark = ",", trim = TRUE)
  msg_seq_txt <- paste(crayon::cyan(msg_seq_txt), collapse = ", ")
  msg_seq_txt <- sub(", ([^,]+)$", " and \\1", msg_seq_txt)
  suffix <- ifelse(has_groups, " individuals per group", " individuals")
  
  message(paste0(
    "  ", msg_seq_txt, suffix,
    " (total of ", crayon::yellow(length(m_seq)), " sets)\n"))
  
  broke <- FALSE
  outList <- vector("list", length(m_seq))
  summaryList <- vector("list", length(m_seq))
  
  history <- data.frame(
    m = rep(NA, length(m_seq)),
    err = rep(NA, length(m_seq)),
    is_accurate = rep(NA, length(m_seq)),
    all_error_ok = rep(NA, length(m_seq)),
    is_precise = rep(NA, length(m_seq)),
    is_settled = rep(NA, length(m_seq)),
    has_converged = rep(NA, length(m_seq)),
    lci_within = rep(NA, length(m_seq)),
    uci_within = rep(NA, length(m_seq)),
    overlaps_with_zero = rep(NA, length(m_seq)))
  
  for (i in seq_along(m_seq)) {
    
    start_set <- Sys.time()
    
    m_current <- m_seq[[i]]
    m <- m_current - ifelse(i == 1, 0, m_seq[[i - 1]])
    
    writeLines(paste0(
      crayon::yellow("\u2015\u2015\u2015"),
      " Set ", crayon::yellow(i), " out of ",
      crayon::yellow(length(m_seq))))
    
    if (!has_groups) {
      message(paste(
        crayon::cyan("\u2015\u2015\u2015"),
        "Current sampled population:",
        if (!is.null(groups))
          crayon::cyan(m_current * 2) else crayon::cyan(m_current),
        "individual(s)"))
    } else {
      message(paste(
        crayon::cyan("\u2015\u2015\u2015"),
        "Current sampled population:",
        if (!is.null(groups))
          crayon::cyan(m_current * 2) else crayon::cyan(m_current),
        "individual(s) per group"))
    }
    
    seeds <- NULL
    if (!is.null(.seeds)) seeds <- seeds_split[[i]]
    
    sysname <- Sys.info()[["sysname"]]
    if (sysname != "Windows" && parallel) {
      tmpList <- parallel::mclapply(
        seq_len(n_replicates), function(r)
          .worker(r, m, obj, seeds, trace = TRUE), mc.cores = ncores)
    } else if (sysname == "Windows" && parallel) {
      cl <- parallel::makeCluster(ncores)
      tmpList <- tryCatch(parallel::parLapply(
        cl, seq_len(n_replicates), function(r)
          .worker(r, m, obj, seeds, trace = TRUE)),
        finally = parallel::stopCluster(cl))
    } else {
      tmpList <- lapply(seq_len(n_replicates), function(r)
        .worker(r, m, obj, seeds, trace = TRUE))
    }
    
    if (i == 1) {
      outList[[i]] <- tmpList
      class(outList[[i]]) <- "movedesign_processed"
    }
    
    nms <- list()
    if (i > 1) {
      
      if (has_groups) {
        
        group_keys <- c("A", "B")
        init_names <- tmpList[[1]]$groups[[1]]
        
        for (x in seq_along(tmpList)) {
          ids_tmp <- tmpList[[x]]$groups[[2]]
          ids_out <- outList[[i - 1]][[x]]$groups[[2]]
          
          merged_ids <- setNames(
            lapply(group_keys, function(gr) {
              c(ids_tmp[[gr]], ids_out[[gr]])
            }), group_keys)
          
          nms[[x]] <- list(init_names, merged_ids)
          tmpList[[x]]$groups <- nms[[x]]
          outList[[i - 1]][[x]]$groups <- nms[[x]]
        }
      }
      
      tmpList <- Map(function(prev, curr) {
        merged <- md_merge(prev, curr, .ignore_mismatch = TRUE)
        merged$n_individuals <- m_current
        return(merged)
      }, outList[[i - 1]], tmpList)
      
      outList[[i]] <- tmpList
      class(outList[[i]]) <- "movedesign_processed"
    }
    
    # A set that cannot produce a meta-analysis returns NULL or
    # throws, and the NULL used to travel several functions
    # before failing on a `distinct()` far from the cause.
    # Caught here, the empty-set check below names it instead.
    
    metaList <- lapply(tmpList, function(x) {
      tryCatch(
        run_meta_resamples(x,
                           set_target = obj$set_target,
                           subpop = obj$grouped,
                           .m = m_seq[[i]],
                           .only_max_m = TRUE),
        error = function(e) NULL)
    })
    
    if (length(metaList) > 0) {
      summary <- data.table::rbindlist(
        metaList, fill = TRUE, idcol = "replicate")
    } else {
      summary <- data.table::data.table()
    }
    
    summaryList[[i]] <- summary
    
    if (!nrow(summary)) {
      stop(sprintf(
        paste("No usable estimates at %s tag%s.",
              "\n  The movement model was fractal for enough",
              "individuals that fewer than two remained.",
              "\n  Increase `n_individuals`, or revisit the",
              "sampling interval."),
        m_current, ifelse(m_current == 1, "", "s")),
        call. = FALSE)
    }
    
    if (has_groups) {
      data <- summary[summary$group != "All", ]
    } else {
      data <- summary[summary$group == "All", ]
    }
    
    err_replicates <- setNames(
      lapply(set_target, function(target) {
        data[data$type == target, ]$error
      }), set_target)
    
    err_prev <- setNames(
      lapply(names(err_prev), function(target) {
        if (target %in% set_target) {
          tmp <- data[data$type == target, ]$error
          c(err_prev[[target]], abs(mean(tmp, na.rm = TRUE)))
        } else {
          err_prev[[target]]
        }
      }), names(err_prev))
    
    # Compute convergence diagnostics:
    
    .n_per_target <- min(table(
      interaction(data$type, data$group, drop = TRUE)))
    .spread <- if (.n_per_target >= 50L) "quantile" else "sd"
    
    .precision_width <- 2 * error_threshold
    
    diag <- data %>%
      dplyr::group_by(.data$type, .data$group) %>%
      dplyr::group_modify(
        ~ .md_diagnostics(
          x = .x$error,
          error_threshold = error_threshold,
          precision_width = .precision_width,
          n_min = .n_min,
          spread = .spread,
          m = m_current)) %>%
      dplyr::ungroup() %>%
      dplyr::arrange(dplyr::desc(.data$type))
    
    diag$verdict <- vapply(
      seq_len(nrow(diag)),
      function(j) .md_verdict(diag[j, ]),
      character(1))
    
    diag$n_needed <- vapply(
      seq_len(nrow(diag)),
      function(j) .md_required_n(
        err_mean = diag$err_mean[j],
        err_sd = diag$err_sd[j],
        error_threshold = error_threshold,
        conf = 0.95),
      integer(1))
    
    diag$is_settled <- is.finite(diag$n_needed) &
      diag$n_reps >= diag$n_needed
    
    hist_width <- do.call(rbind, lapply(seq_len(i), function(k) {
      s <- summaryList[[k]]
      s <- if (has_groups) {
        s[s$group != "All", ]
      } else {
        s[s$group == "All", ]
      }
      .md_width_by_m(s, "error", .spread)
    }))
    
    exponents <- hist_width %>%
      dplyr::group_by(.data$type, .data$group) %>%
      dplyr::summarize(
        exponent = .md_fit_exponent(.data$m, .data$err_width),
        .groups = "drop")
    
    diag <- dplyr::left_join(
      diag, exponents, by = c("type", "group"))
    
    diag$exponent_fitted <- is.finite(diag$exponent)
    diag$exponent[!diag$exponent_fitted] <- 0.5
    
    diag$m_needed <- as.integer(ifelse(
      is.finite(diag$err_width) &
        diag$err_width > .precision_width &
        is.finite(m_current),
      ceiling(m_current *
                (diag$err_width /
                   .precision_width)^(1 / diag$exponent)),
      NA_integer_))
    
    # Break conditions:
    
    err_values <- lapply(err_prev, tail, n = 3)
    err_values <- unlist(err_values)
    
    tmp <- .md_plot_meta(summary,
                         error_threshold = error_threshold,
                         set_target = set_target,
                         has_groups = has_groups)
    
    dt_means <- .summarize_error(summary, conf_level = 0.95,
                                 error_threshold = error_threshold)
    
    if (has_groups) {
      dt_means <- dt_means[dt_means$group != "All", ]
    } else {
      dt_means <- dt_means[dt_means$group == "All", ]
    }
    
    all_broke_when <- dt_means %>%
      dplyr::mutate(m = as.numeric(as.character(.data$m))) %>%
      dplyr::inner_join(
        data %>%
          dplyr::mutate(m = as.numeric(as.character(.data$m))) %>%
          dplyr::group_by(.data$type, .data$group, .data$m) %>%
          dplyr::summarize(
            all_within_threshold = all(
              abs(.data$error) <= error_threshold),
            .groups = "drop"),
        by = c("type", "group", "m")) %>%
      dplyr::filter(.data$overlaps == TRUE,
                    .data$all_within_threshold == TRUE) %>%
      # dplyr::group_by(.data$type, .data$group) %>%
      dplyr::filter(.data$type == set_target) %>%
      # dplyr::filter(.data$group == "All") %>%
      dplyr::ungroup()
    
    broke_when <- dt_means %>%
      dplyr::filter(abs(.data$error) <= error_threshold) %>%
      dplyr::arrange(.data$m, .by_group = TRUE) %>%
      # dplyr::group_by(.data$type, .data$group) %>%
      dplyr::filter(.data$type == set_target) %>%
      # dplyr::filter(.data$group == "All") %>%
      dplyr::ungroup()
    
    error <- dt_means %>%
      dplyr::filter(.data$type == set_target) %>%
      # dplyr::filter(.data$group == "All") %>%
      .summarize_error(error_threshold = error_threshold) %>%
      dplyr::slice_max(.data$m, n = 1, with_ties = FALSE) %>%
      dplyr::pull(.data$error)
    
    error_ok <- max(abs(error)) <= error_threshold
    all_error_ok <- !all(is.na(all_broke_when$m))
    if (length(all_error_ok) == 0) all_error_ok <- FALSE
    
    history$m[i] <- m_current
    history$err[i] <- error[which.max(abs(error))]
    history$is_accurate[i] <- error_ok
    history$all_error_ok[i] <- all_error_ok
    history$is_precise[i] <- all(diag$is_precise)
    history$is_settled[i] <- all(diag$is_settled)
    
    history$has_converged[i] <- all(diag$verdict == "sufficient")
    
    if (obj$which_meta == "mean") {
      
      dt_ci <- dt_means %>%
        dplyr::filter(.data$type == set_target) %>%
        dplyr::filter(.data$group == "All") %>%
        dplyr::mutate(
          lci_within = .data$pred_lci >= -error_threshold,
          uci_within = .data$pred_uci <= error_threshold,
          overlaps_zero = .data$pred_lci <= 0 &
            .data$pred_uci >= 0) %>%
        dplyr::select("type", "group", "m",
                      "error", "error_lci", "error_uci",
                      "lci_within",
                      "uci_within",
                      "overlaps_zero")
      
      history$lci_within[i] <- dt_ci$lci_within
      history$uci_within[i] <- dt_ci$uci_within
      history$overlaps_with_zero[i] <- dt_ci$overlaps_zero
      
      if (m_current >= m_min &&
          all(diag$verdict == "sufficient") &&
          dt_ci$lci_within && dt_ci$uci_within) {
        
        writeLines(c(paste0(
          crayon::cyan("\u2015\u2015\u2015"),
          crayon::cyan(
            " Convergence reached. "),
          "Stopping loop early at m = ",
          crayon::cyan(m_current), ".")))
        broke <- TRUE
        break
      }
      
    } # end of if (which_meta == "mean")
    
    if (obj$which_meta == "compare") {
      
      dt_ci <- dt_means %>%
        dplyr::filter(.data$type == set_target) %>%
        dplyr::filter(.data$group != "All") %>%
        dplyr::mutate(
          lci_within = .data$pred_lci >= -error_threshold,
          uci_within = .data$pred_uci <= error_threshold,
          overlaps_zero = .data$pred_lci <= 0 &
            .data$pred_uci >= 0) %>%
        dplyr::select("type", "group", "m",
                      "error", "error_lci", "error_uci",
                      "lci_within",
                      "uci_within",
                      "overlaps_zero")
      
      history$lci_within[i] <- dt_ci$lci_within[
        which.max(abs(dt_ci$lci_within))]
      history$uci_within[i] <- dt_ci$uci_within[
        which.max(abs(dt_ci$uci_within))]
      history$overlaps_with_zero[i] <- all(dt_ci$overlaps_zero)
      
      cov <- Inf
      
      if (m_current >= m_min &&
          all(diag$verdict == "sufficient")) {
        
        input <- .get_groups(obj$fitList,
                             groups = obj$groups[[1]])
        
        out_cov <- list()
        overlaps_with_truth <- list()
        ratios <- list()
        ratios_ci <- list()
        
        for (target in set_target) {
          
          out_meta <- list()
          out_meta_truth <- list()
          if (target == "hr") variable <- "area"
          if (target == "ctsd") variable <- "speed"
          
          out_meta_truth[[target]] <- .capture_meta(
            input,
            variable = variable,
            units = FALSE,
            verbose = TRUE,
            plot = FALSE) %>%
            suppressMessages() %>%
            quiet()
          
          out_cov[[target]] <- c()
          overlaps_with_truth[[target]] <- c()
          ratios[[target]] <- c()
          ratios_ci[[target]] <- data.frame(
            est = numeric(0),
            lci = numeric(0),
            uci = numeric(0))
          
          for (tmp in tmpList) {
            
            if (target == "hr") tmp_input <- tmp$akdeList
            if (target == "ctsd") tmp_input <- tmp$ctsdList
            
            tmp_input <- list(
              tmp_input,
              .get_groups(tmp_input,
                          groups = tmp$groups[[2]]))
            names(tmp_input) <- c("All", "groups")
            
            out_meta[[target]] <- setNames(
              lapply(tmp_input, function(x) {
                return(.capture_meta(x,
                                     variable = variable,
                                     sort = TRUE,
                                     units = FALSE,
                                     verbose = TRUE,
                                     plot = FALSE) %>%
                         suppressMessages())
              }), names(tmp_input))
            
            tmp_data <- dplyr::filter(data, .data$type == target)
            if (!is.na(tmp_data[nrow(tmp_data), ]$est)) {
              cov <- out_meta[[target]][["All"]]$meta[
                grep("CoV", rownames(
                  out_meta[[target]][["All"]]$meta)), 2][[2]]
              out_cov[[target]] <- c(out_cov[[target]], cov)
            } else {
              out_cov[[target]] <- c(out_cov[[target]], 0)
            }
            
            if (!is.null(out_meta[[target]][["groups"]])) {
              
              tmp_ratio <- .get_ratios(out_meta[[target]][["groups"]])
              
              ratios[[target]] <- c(
                ratios[[target]],
                tmp_ratio$est)
              
              ratios_ci[[target]] <- rbind(
                ratios_ci[[target]],
                data.frame(
                  est = tmp_ratio$est,
                  lci = tmp_ratio$lci,
                  uci = tmp_ratio$uci))
              
              overlaps_with_truth[[target]] <- c(
                overlaps_with_truth[[target]],
                dplyr::between(
                  tmp_ratio$est,
                  .get_ratios(out_meta_truth[[target]])$lci,
                  .get_ratios(out_meta_truth[[target]])$uci))
              
            } else {
              ratios[[target]] <- c(ratios[[target]], NA)
              ratios_ci[[target]] <- rbind(
                ratios_ci[[target]],
                data.frame(est = NA, lci = NA, uci = NA))
              overlaps_with_truth[[target]] <- c(
                overlaps_with_truth[[target]], FALSE)
            }
            
          } # end of [tmp] loop (tmList)
          
        } # end of [target] loop
        
        ratio <- tail(ratios[[target]], 1)
        ratio_ci <- tail(ratios_ci[[target]], 1)
        ratio_ci <- with(ratio_ci, (lci <= 1 & uci >= 1))
        
        cov <- lapply(out_cov, tail, n = 1)
        # # if cov -> infinity,
        # # still sensitive to small changes in the mean.
        
        # if (!all(is.infinite(unlist(cov)))) {
        #   broke <- TRUE
        #   break
        # }
        
        if (!ratio_ci &&
            history$lci_within[i] &&
            history$uci_within[i]) {
          writeLines(c(paste0(
            crayon::cyan("\u2015\u2015\u2015"),
            crayon::cyan(
              " Convergence reached. "),
            "Stopping loop early at m = ",
            crayon::cyan(m_current), ".")))
          broke <- TRUE
          break
        }
      }
      
    } # end of if (which_meta == "compare")
    
    .msg_time(start_set, "Run time: ")
    
  } # end of [i] loop
  
  has_converged <- all(diag$verdict == "sufficient")
  needs_reps <- .md_needs_reps(diag)
  
  if (!has_converged && !needs_reps) {
    warning(paste(
      "The design did not meet the criterion at the sample",
      "sizes evaluated.",
      "\n  More replicates will not change this: increase the",
      "number of tags, or revisit the sampling schedule."),
      call. = FALSE)
  }
  
  if (needs_reps) {
    
    need <- suppressWarnings(max(diag$n_band, na.rm = TRUE))
    
    warning(sprintf(
      paste("%s replicates cannot settle the verdict%s.",
            "\n  No conclusion about the design is reported",
            "until they are run."),
      n_replicates,
      if (is.finite(need)) {
        paste0("; ", need, " are needed")
      } else {
        ""
      }), call. = FALSE)
  }
  
  if (obj$grouped) {
    group_keys <- c("A", "B")
    init_names <- tmpList[[1]]$groups[[1]]
    merged_ids <- lapply(tmpList, function(x) x$groups[[2]])
    merged_ids <- Reduce(function(x, y) Map(c, x, y), merged_ids)
    
    for (x in seq_along(tmpList)) {
      tmpList[[x]]$groups <- list(init_names, merged_ids)
    }
  }
  
  merged <- md_merge(tmpList)
  class(merged) <- unique(c("movedesign_output", class(merged)))
  
  names(merged$seedList) <- unlist(merged$seedList)
  merged$n_replicates <- n_replicates
  merged$seedInit <- seedInit
  
  if (!is.null(.seeds)) {
    target_names <- as.character(.seeds)
    
    if (!setequal(target_names, names(merged$seedList))) {
      stop("Seed mismatch detected.\n",
           "Only in merged: ",
           paste(setdiff(names(merged$seedList),
                         target_names), collapse = ", "),
           "\nOnly in target: ",
           paste(setdiff(target_names,
                         names(merged$seedList)), collapse = ", "))
    }
    
    if (anyDuplicated(names(merged$seedList)) ||
        anyDuplicated(target_names)) {
      stop("Duplicate seeds detected")
    }
    
    merged$seedList <- merged$seedList[target_names]
    merged$simList <- merged$simList[target_names]
    merged$simfitList <- merged$simfitList[target_names]
    merged$akdeList <- merged$akdeList[target_names]
    merged$ctsdList <- merged$ctsdList[target_names]
  }
  
  message(" ")
  message(.msg(paste(
    "Running meta-analyses",
    "for the following population sample sizes:"), "success"))
  
  m_seq_current <- m_seq[m_seq <= m_current]
  
  msg_seq_txt <- format(m_seq_current, big.mark = ",", trim = TRUE)
  msg_seq_txt <- paste(msg_seq_txt, collapse = ", ")
  msg_seq_txt <- sub(", ([^,]+)$", " and \\1", msg_seq_txt)
  suffix <- ifelse(has_groups, " individuals per group", " individuals")
  message(.msg(sprintf("  %s%s (total of %d sets)\n",
                       msg_seq_txt, suffix,
                       length(m_seq_current)), "success"))
  
  start_meta_total <- Sys.time()
  message("Execution started: ",
          crayon::cyan(crayon::bold(
            format(start_meta_total, "%Y-%m-%d %H:%M:%S %Z"))))
  
  metaList <- list()
  for (i in seq_along(m_seq_current)) {
    
    message(.msg(
      sprintf("Set %s out of %s...", i, length(m_seq_current)),
      "success"))
    
    tmp <- lapply(
      seq_len(n_replicates), function(x) {
        
        run_meta_resamples(merged,
                           set_target = merged$set_target,
                           subpop = merged$grouped,
                           .m = m_seq_current[[i]],
                           .seed = seedInit + x)
      })
    
    if (length(tmp) > 0) {
      metaList[[i]] <- data.table::rbindlist(
        tmp, fill = TRUE, idcol = "replicate")
    } else {
      metaList[[i]] <- data.table::data.table()
    }
    
    message(.msg("...done.", "success"))
    
    elapsed_meta <- as.numeric(difftime(
      Sys.time(), start_meta_total, units = "secs"))
    elapsed_meta_hms <- sprintf("%02d:%02d:%02d (hh:mm:ss)",
                                elapsed_meta %/% 3600,
                                (elapsed_meta %% 3600) %/% 60,
                                round(elapsed_meta %% 60))
    
    message("  Elapsed time: ",
            .msg(crayon::bold(elapsed_meta_hms), "success"))
  }
  
  summary_full <- data.table::rbindlist(metaList, fill = TRUE)
  out_plot <- .md_plot_meta(summary_full,
                            error_threshold = error_threshold,
                            set_target = set_target,
                            has_groups = has_groups)
  if (plot) print(out_plot$plot)
  
  if (trace) {
    
    .make_header <- function(title, n_dash = 10) {
      header_line <- paste0(strrep("\u2500", n_dash), " ", title, ":")
      return(crayon::bold(header_line))
    }
    
    .make_line <- function(label, value, width = 45L) {
      pad <- width - nchar(crayon::strip_style(label))
      dots <- paste(rep(".", max(pad, 1L)), collapse = "")
      paste0("     ", label, dots, " ", value)
    }
    
    .color <- function(x, ok) {
      if (ok) crayon::yellow(x) else crayon::red(x)
    }
    
    groups <- if (has_groups) c("A", "B") else c("All")
    
    report <- c(
      "", .make_header("Study design performance", 4), "")
    
    for (g in seq_along(groups)) {
      
      all_broke_when <- out_plot$dt_plot_means %>%
        dplyr::inner_join(
          out_plot$dt_plot %>%
            dplyr::mutate(m = as.numeric(as.character(.data$m))) %>%
            dplyr::group_by(.data$type, .data$group, .data$m) %>%
            dplyr::summarize(
              all_within_threshold = all(
                abs(.data$error) <= error_threshold),
              .groups = "drop"),
          by = c("type", "group", "m")) %>%
        dplyr::filter(.data$overlaps == TRUE,
                      .data$all_within_threshold == TRUE) %>%
        dplyr::group_by(.data$type, .data$group) %>%
        dplyr::arrange(.data$m, .by_group = TRUE) %>%
        dplyr::filter(.data$type == set_target) %>%
        dplyr::filter(.data$group == groups[[g]]) %>%
        dplyr::slice_min(.data$m, n = 1, with_ties = FALSE) %>%
        dplyr::ungroup()
      
      broke_when <- out_plot$dt_plot_means %>%
        dplyr::filter(abs(.data$error) <= error_threshold) %>%
        dplyr::group_by(.data$type, .data$group) %>%
        dplyr::arrange(.data$m, .by_group = TRUE) %>%
        dplyr::filter(.data$type == set_target) %>%
        dplyr::filter(.data$group == groups[[g]]) %>%
        dplyr::slice_head(n = 1) %>%
        dplyr::ungroup()
      
      # Population size that achieves mean error below threshold:
      error_ok <- !is.na(broke_when$m)
      if (length(error_ok) == 0) error_ok <- FALSE
      error_ok_m <- if (error_ok) broke_when$m else NA
      
      # Population size that achieves all replicates below threshold:
      all_error_ok <- !is.na(all_broke_when$m)
      if (length(all_error_ok) == 0) all_error_ok <- FALSE
      all_error_ok_m <- if (all_error_ok) all_broke_when$m else NA
      
      if (g == 1) {
        report <- c(
          report,
          .make_line(
            paste("Recommended sampling",
                  .color("duration", error_ok)),
            paste0("at least ",
                   .color(paste0(round(obj$dur$value, 1),
                                 " ", obj$dur$unit), error_ok))),
          .make_line(
            paste("Recommended sampling",
                  .color("interval", error_ok)),
            paste0("no more than ",
                   .color(paste0(round(obj$dti$value, 1),
                                 " ", obj$dti$unit), error_ok))))
      }
      
      if (error_ok && all_error_ok) {
        start_text <- "Recommended sampling"
        if (g == 1) {
          report <- c(
            report,
            .make_line(
              paste("Maximum",
                    .color("population", all_error_ok),
                    "sample size evaluated"),
              .color(m_current, all_error_ok)),
            .make_line(
              paste("Minimum",
                    .color("population", all_error_ok),
                    "sample size needed"),
              .color(all_error_ok_m, all_error_ok)))
        }
      } else if (error_ok && !all_error_ok) {
        start_text <- "Sampling"
        if (g == 1) {
          report <- c(
            report,
            .make_line(
              paste("Minimum",
                    .color("population", error_ok), "sample size"),
              .color(error_ok_m, error_ok)))
        }
      } else {
        start_text <- "Sampling"
        if (g == 1) {
          report <- c(
            report,
            .make_line(
              paste(crayon::red("Population"), "sample size"),
              paste(crayon::red(.max_m),
                    crayon::red("[insufficient]"))))
        }
      }
      
      
      if (length(groups) > 1) {
        report <- c(
          report,
          c("",
            paste0("                               ",
                   "                                ",
                   crayon::yellow("Group", groups[[g]])),
            paste0("     ", crayon::yellow(
              paste(rep("\u2500", 65L), collapse = "")))))
      }
      
      if (error_ok) {
        report <- c(
          report,
          "",
          paste0("     ",
                 crayon::yellow("\u2713 "), "Mean relative error ",
                 crayon::yellow("within threshold"), " (\u00B1",
                 round(error_threshold * 100, 0), "%) achieved at m = ",
                 crayon::yellow(error_ok_m)))
      } else {
        report <- c(
          report,
          if (!has_groups) "" else NULL,
          paste0("     ",
                 crayon::red("\u2717 "), "Mean relative error ",
                 crayon::red("outside threshold"), " (\u00B1",
                 round(error_threshold * 100, 0), "%)"),
          paste0("     ", "Increase ",
                 crayon::red("population"), " sample size!"))
      }
      
      set_m <- out_plot$dt_plot %>%
        dplyr::group_by(.data$type, .data$group, .data$m) %>%
        dplyr::summarise(
          n_outside_threshold = sum(
            abs(.data$error) > error_threshold, na.rm = TRUE),
          .groups = "drop") %>%
        dplyr::filter(n_outside_threshold == 0) %>%
        dplyr::slice_min(.data$m, n = 1, with_ties = FALSE) %>%
        dplyr::pull(.data$m)
      
      if (all_error_ok) {
        
        # extra_words <- ifelse(error_ok, "All", "However, all")
        report <- c(
          report,
          paste0("     ",
                 crayon::yellow("\u2713 "), "All replicates ",
                 crayon::yellow("within threshold"), " (\u00B1",
                 round(error_threshold * 100, 0),
                 "%) achieved at m = ",
                 crayon::yellow(set_m)))
        
      } else {
        
        n_outside_threshold <- out_plot$dt_plot %>%
          dplyr::group_by(.data$type, .data$group) %>%
          dplyr::mutate(m = as.numeric(.data$m)) %>%
          dplyr::filter(.data$m == max(.data$m, na.rm = TRUE)) %>%
          dplyr::summarise(
            n_outside_threshold = sum(
              abs(.data$error) > error_threshold, na.rm = TRUE),
            n_replicates = dplyr::n(),
            .groups = "keep") %>%
          dplyr::pull(n_outside_threshold)
        
        set_m <- if (has_groups) set_m/2 else set_m
        # extra_words <- ifelse(error_ok, "However, with", "With")
        report <- c(
          report,
          paste0("     ",
                 crayon::red("\u2717 "), "With ",
                 crayon::red(.max_m), " individuals, ",
                 crayon::red(n_outside_threshold[[g]]),
                 " of ", crayon::red(n_replicates),
                 " replicates exceeded threshold"))
      }
      
      ci_when <- out_plot$dt_plot_means %>%
        dplyr::filter(.data$type == set_target) %>%
        dplyr::filter(.data$group == groups[[g]]) %>%
        dplyr::mutate(
          lci_within = .data$pred_lci > -error_threshold,
          uci_within = .data$pred_uci < error_threshold,
          overlaps_zero = .data$pred_lci <= 0 &
            .data$pred_uci >= 0) %>%
        dplyr::select("type", "group", "m",
                      "error", "error_lci", "error_uci",
                      "lci_within",
                      "uci_within",
                      "overlaps_zero") %>%
        dplyr::filter(.data$lci_within == TRUE,
                      .data$uci_within == TRUE) %>%
        dplyr::slice_min(.data$m, n = 1, with_ties = FALSE)
      
      ci_ok <- nrow(ci_when) > 0
      
      if (!ci_ok) {
        ci_when <- data.frame(
          type = NA_real_,
          group = groups[[g]],
          m = NA_real_,
          error = NA_real_,
          error_lci = NA_real_,
          error_uci = NA_real_,
          lci_within = FALSE,
          uci_within = FALSE,
          overlaps_zero = FALSE,
          stringsAsFactors = FALSE)
      }
      
      if (ci_when$lci_within && ci_when$uci_within) {
        # extra_words <- ifelse(error_ok, "CIs", "However, CIs")
        report <- c(
          report,
          paste0("     ",
                 crayon::yellow("\u2713 "), "CIs",
                 " fall entirely ",
                 crayon::yellow("within threshold"), " (\u00B1",
                 round(error_threshold * 100, 0), "%) at m = ",
                 crayon::yellow(ci_when$m)))
        
      } else {
        # extra_words <- ifelse(error_ok, "However, with", "With")
        report <- c(
          report,
          paste0("     ", crayon::red("\u2717 "), "With ",
                 crayon::red(m_current), " individuals, CIs",
                 " do not fall ", crayon::red("entirely"),
                 " within threshold"))
      }
    }
    
    report <- c(
      report,
      "",
      .make_header("Study design diagnostics", 4), "")
    
    report <- c(
      report,
      .make_line("Replicates evaluated",
                 .md_reps_txt(diag, n_replicates)),
      .make_line("Accuracy threshold",
                 paste0("\u00b1", .md_pct(error_threshold))),
      .make_line("Status",
                 .md_status(diag, has_groups, color = TRUE,
                            n_min = .n_min)),
      paste0(
        "     \u2015\u2015\u2015\u2015",
        " See further details: ",
        crayon::silver("md_check(output)")))
    
    if (.md_needs_reps(diag)) {
      report <- c(
        report,
        paste0(
          "     \u2015\u2015\u2015\u2015",
          " Add more replicates: ",
          crayon::silver("md_optimize(input, n_replicates = n)")))
    }
    
    writeLines(report)
    
  } # end of trace
  
  if (has_groups) {
    out_summary <- summary_full %>%
      dplyr::select(
        "type", "m", "replicate",
        "error", "error_lci", "error_uci",
        "ratio_est", "ratio_lci", "ratio_uci",
        "is_grouped", "group", "subpop_detected")
  } else {
    out_summary <- summary_full %>%
      dplyr::select(
        "type", "m", "replicate",
        "is_grouped", "group", "error", "error_lci", "error_uci")
  }
  
  set_warning <- NULL
  if (n_replicates < .n_min) {
    set_warning <- paste(
      "Warning: fewer than", .n_min, "replicates \u2014 the",
      "spread across replicates is poorly estimated.")
  }
  
  out <- structure(
    list(data = merged,
         summary = summary_full,
         verbose = verbose,
         diagnostics_table = diag,
         history = history,
         plot_data = out_plot$dt_plot,
         plot = out_plot$plot,
         error_threshold = error_threshold,
         sampling_duration = paste0(
           round(obj$dur$value, 1), " ", obj$dur$unit),
         sampling_interval = paste0(
           round(obj$dti$value, 1), " ", obj$dti$unit),
         has_converged = has_converged,
         sample_size_achieved = broke,
         init_m = m_init / ifelse(has_groups, 2, 1),
         minimum_m = m_current,
         warning = set_warning
    ), class = "movedesign")
  class(out) <- unique(c("movedesign_optimized", class(out)))
  
  return(out)
  
}


#' @title Optimize sampling parameters and population sample size
#' 
#' @description
#' Repeatedly simulates movement datasets across a range of
#' candidate population sample sizes to identify the minimal sample size
#' and associated sampling parameters (i.e., duration, sampling interval)
#' needed to achieve estimates for key movement and space-use metrics
#' (e.g., home range area, speed) within the specified relative error
#' threshold.
#' 
#' The function quantifies estimation error for each metric and sample
#' size, evaluating which population sample size reliably meet target
#' thresholds, and reports final recommendations.
#' 
#' @note
#' Some biologgers inherently involve a trade-off between fix frequency
#' and battery life. Shorter intervals between location fixes offer higher
#' temporal resolution but reduce deployment duration due to increased
#' power consumption. In contrast, longer deployments require less
#' frequent sampling to conserve battery.
#' 
#' This trade-off makes it challenging to estimate multiple metrics with
#' differing data needs: high-resolution data (shorter intervals) improve
#' speed estimation, while extended deployments (longer durations) are
#' vital for accurate home range area estimates. A sampling design that
#' minimizes error for one metric may increase error for another.
#' 
#' Researchers facing these constraints should consider prioritizing a
#' single research target (e.g., either home range area *or* speed), or
#' use stratified designs to balance data needs across individuals.
#' 
#' @details
#' The function iteratively runs movement design simulations for
#' increasing population sample sizes (`m`), evaluating error for
#' each replicate and metric via meta-analyses. Convergence is checked
#' using the error threshold and stability of cumulative mean error.
#' The function stops when a sample size meets all criteria or the
#' maximum population sample size is reached. Results can be visualized
#' using if `plot = TRUE`.
#' 
#' @param obj A movement design input object (see [`md_prepare()`]
#'   or [`md_configure()`]).
#' @param n_replicates Integer. Number of simulation replicates at each
#'   candidate sample size.
#' @param error_threshold Numeric. Upper limit of the relative error
#'   in estimation (e.g., `0.05` for 5%) deemed acceptable by the user.
#'   The function will attempt to find sampling parameters and sample
#'   sizes that keep errors below this threshold.
#' @param verbose Logical. If `TRUE` (default), prints a summary
#'   of the convergence check to the console.
#' @param trace Logical; if `TRUE` (default), prints progress and
#'   timing messages to the console.
#' @param parallel Logical; if `TRUE`, enables parallel processing.
#'   Default is `FALSE`.
#' @param ncores Integer; number of CPU cores to use for parallel
#'   processing. Defaults to all available cores detected by
#'   `parallel::detectCores()`.
#' @param plot Logical. If TRUE, displays a diagnostic plot of
#'   the final results.
#' @param ... Reserved for internal use.
#' 
#' @return A list of class `movedesign_report` containing:
#' \itemize{
#'   \item `summary`: Data frame of summary statistics for each
#'     replicate, sample size, and metric.
#'   \item `error_threshold`: Numeric. The error threshold used.
#'   \item `sampling_duration`: Character string. Final sampling duration.
#'   \item `sampling_interval`: Character string. Final sampling interval.
#'   \item `sample_size_achieved`: Logical. Indicates if convergence was
#'     achieved and the threshold met.
#'   \item `init_m`: Integer. Maximum sample size evaluated.
#'   \item `minimum_m`: Integer. Minimum sample size
#'     achieving the threshold.
#' }
#' 
#' @examples
#' if(interactive()) {
#'   input <- md_configure(data = buffalo,
#'                         models = models)
#' 
#'   out <- md_optimize(input,
#'                      error_threshold = 0.05,
#'                      plot = TRUE)
#' }
#' 
#' @seealso
#' [`md_prepare()`], [`md_configure()`]
#' 
#' @export
md_optimize <- function(obj,
                        n_replicates = 10,
                        error_threshold = 0.05,
                        plot = FALSE,
                        verbose = TRUE,
                        parallel = FALSE,
                        ncores = parallel::detectCores(),
                        trace = TRUE,
                        ...) {
  
  if (!inherits(obj, c("movedesign_input", "movedesign"))) {
    stop("Input must have class 'movedesign_input'.")
  }
  
  if (length(obj$set_target) != 1 ||
      !obj$set_target %in% c("hr", "ctsd")) {
    stop("Invalid `set_target`: expected only one of {'hr', 'ctsd'}",
         call. = FALSE)
  }
  
  .check_numeric(error_threshold, lower = 0.01, upper = 0.99)
  .check_integer(ncores)
  .check_logical(plot)
  .check_logical(verbose)
  .check_logical(parallel)
  .check_logical(trace)
  
  stopifnot(is.numeric(n_replicates) && n_replicates > 0)
  
  if (n_replicates < 10)
    stop("`n_replicates` must be set to at least 10.")
  
  start_total <- Sys.time()
  message("Execution started: ",
          crayon::yellow(crayon::bold(
            format(start_total, "%Y-%m-%d %H:%M:%S %Z"))))
  
  init <- .md_optimize_setup(obj = obj,
                             n_replicates = n_replicates,
                             error_threshold = error_threshold,
                             plot,
                             verbose,
                             parallel,
                             ncores,
                             trace,
                             ...)
  
  if (!init$proceed) {
    message(
      "`md_optimize()` execution halted by user at warning stage.")
    return(invisible(NULL))
  }
  
  out <- .md_optimize_execute(init, trace = trace)
  
  message("\nExecution ended: ",
          crayon::yellow(crayon::bold(
            format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"))))
  
  elapsed <- as.numeric(difftime(
    Sys.time(), start_total, units = "secs"))
  elapsed_hms <- sprintf("%02d:%02d:%02d (hh:mm:ss)",
                         elapsed %/% 3600,
                         (elapsed %% 3600) %/% 60,
                         round(elapsed %% 60))
  
  message("      Total elapsed time: ",
          crayon::yellow(crayon::bold(elapsed_hms)))
  
  return(out)
  
}


#' @title Plot estimation error, replicates and confidence intervals
#' 
#' @description
#' This function produces two complementary visualizations of replicate
#' performance across a range of population sample sizes \eqn{m}, up to
#' the maximum number of individuals requested. It
#' summarizes and plots relative errors regarding the estimation of a
#' set target (*e.g.*, home range or speed estimation), and classified by
#' whether the error falls within a user-defined acceptable threshold.
#' 
#' \describe{
#'   \item{"Estimation error (for a single random replicate)"}{
#'     Error for one randomly-selected replicate, rendered as
#'     point estimates with confidence interval bars. Reflects
#'     the outcome a researcher would observe from a *single*
#'     empirical study.
#'   }
#'   \item{"Mean estimation error across all replicates"}{
#'     Mean error collapsed across **all** replicates (with confidence
#'     intervals as a narrow bar, and prediction intervals as a wide
#'     shaded band), with per-replicate jitter in the background.
#'     Conveys the full distribution of outcomes with the set
#'     sampling parameters and population sample size.
#'   }
#' }
#' 
#' Both panels share a common color palette (within/outside the
#' acceptable error threshold) and, when two groups are present,
#' a common shape scale. By default, the function plots only the
#' second item listed above.
#' 
#' @param obj A movement design output object (returned by
#'   either [`md_replicate()`] or [`md_optimize()`]).
#' @param ci Confidence level for the intervals. Applied to both
#'   the narrow confidence bars and wide prediction bands. Must be
#'   between `0` and `1`. Default: `0.95` (95%).
#' @param view Layout selector. Indicate whether to return the
#'   complete two-panel layout (`"both"`) or only the aggregated
#'   summary plot with all replicates (`"summary_only"`).
#' @param pal Character vector of two valis hex color code for
#'   within and for outside the threshold
#'   (default: `c("#007d80", "#A12C3B"))`.
#' @param ... Reserved for internal use.
#' 
#' @return A `patchwork` / `ggplot` object containing:
#' \itemize{
#'   \item Top plot: A `ggplot` object displaying the results from a
#'     single randomly selected replicate, showing individual error
#'     estimates and their confidence intervals.
#'   \item Bottom plot: A `ggplot` object summarizing mean relative
#'     error across all replicates, with aggregated estimates in the
#'     foreground and individual replicates shown in lighter tones in
#'     the background.
#' }
#' 
#' @examples
#' if(interactive()) {
#' 
#'   obj <- md_replicate(...)
#' 
#'   # Default: both panels
#'   md_plot_replicates(obj)
#' 
#'   # Summary panel, custom palette, 80% CI:
#'   md_plot_replicates(
#'     obj,
#'     ci = 0.90,
#'     view = "summary_only",
#'     pal = c("#1e2a38", "#9e3419"))
#' 
#' }
#' 
#' @seealso
#' [md_plot()] for the density plot for the maximum \eqn{m}. \cr
#' [md_replicate()] to produce a `movedesign_output`. \cr
#' [md_optimize()] to produce a `movedesign_optimized`.
#' 
#' @importFrom dplyr %>%
#' 
#' @export
md_plot_replicates <- function(obj,
                               ci = 0.95,
                               view = "summary_only",
                               pal = c("#007d80", "#A12C3B"),
                               ...) {
  
  dots <- list(...)
  .font <- dots[[".font"]] %||% NULL
  
  view_opts <- c("both", "summary_only")
  if (!view %in% view_opts) {
    stop(sprintf(
      "Invalid 'view'. Must be one of: %s",
      paste(view_opts, collapse = ", ")), call. = FALSE)
  }
  
  if (!is.character(pal) || length(pal) != 2) {
    stop("`pal` must be a character vector of exactly two colors.",
         call. = FALSE)
  }
  if (any(!grepl("^#(?:[0-9A-Fa-f]{6}|[0-9A-Fa-f]{3})$", pal))) {
    stop("`pal` must contain valid hexadecimal color codes.",
         call. = FALSE)
  }
  
  if (!inherits(obj, "movedesign_optimized") &&
      !inherits(obj, "movedesign_output")) {
    
    stop("`obj` must be either a ",
         "'movedesign_output' (from `md_replicate()`) or a ",
         "'movedesign_optimized' object (from `md_optimize()`).",
         call. = FALSE)
  }
  
  top_facet <- NULL
  type <- overlaps <- NULL
  n <- error_mean <- error_sd <- NULL
  
  error_threshold <- obj$error_threshold
  max_replicates <- obj$data$n_replicates
  
  pal <- list("TRUE" = pal[1], "FALSE" = pal[2])
  
  label_ci <- paste0(ci * 100, "%")
  label_threshold <- sprintf("%s%%", error_threshold * 100)
  labels_target <- c("hr" = "Home range area estimation",
                     "ctsd" = "Speed \u0026 distance estimation")
  
  # Prepare data:
  
  out <- obj$summary %>%
    dplyr::mutate(
      overlaps = factor(
        abs(.data$error) <= error_threshold,
        levels = c(TRUE, FALSE)),
      highlight = FALSE)
  
  has_groups <- "group" %in% names(out) &&
    all(c("A", "B") %in% unique(as.character(out$group)))
  
  if (has_groups) {
    out <- out[out$group != "All", ]
    set_shapes <- c(21, 24)
    set_shapes_manual <- c(16, 17)
  } else {
    out <- out[out$group == "All", ]
    set_shapes <- c(21, 21)
    set_shapes_manual <- c(16, 16)
  }
  
  out_mean <- .summarize_error(out, conf_level = ci,
                               error_threshold = error_threshold)
  
  set_target <- unique(out$type)
  max_m <- max(unique(out$m))
  
  out_one <- dplyr::filter(
    out, .data$replicate == sample(max_replicates, 1))
  out_one$facet <- "original"
  out_mean$facet <- "resampled"
  
  if (view == "both") {
    out <- out %>%
      dplyr::mutate(
        highlight = .data$replicate %in% out_one$replicate &
          .data$m %in% out_one$m &
          .data$group %in% out_one$group)
  }
  
  if (!(max_m %% 2)) {
    out_one <- dplyr::filter(out_one, .data$m %% 2 == 0)
    out_mean <- dplyr::filter(out_mean, .data$m %% 2 == 0)
  }
  
  only_one_m <- ifelse(length(unique(out$m)) == 1, TRUE, FALSE)
  if (only_one_m) out$m <- factor(out$m)
  
  m_resampled <- out_mean$m[out_mean$n > 1L]
  
  # Plot with a single replicate:
  
  p <- out_one %>%
    ggplot2::ggplot(
      ggplot2::aes(x = .data$m,
                   y = .data$error,
                   group = .data$group,
                   shape = .data$group,
                   color = .data$overlaps)) +
    
    ggplot2::geom_hline(
      yintercept = 0,
      linewidth = 0.3,
      linetype = "solid") +
    ggplot2::annotate(
      "rect",
      xmin = -Inf, xmax = Inf,
      ymin = -error_threshold,
      ymax = error_threshold,
      alpha = 0.05) +
    ggplot2::geom_hline(
      yintercept = c(-error_threshold, error_threshold),
      linetype = "dashed",
      linewidth = 0.35, alpha = 0.8) +
    ggplot2::annotate(
      "text",
      x = Inf, y = error_threshold,
      label = paste0("+", label_threshold),
      hjust = 1.08, vjust = -0.5,
      size = 3.2) +
    ggplot2::annotate(
      "text",
      x = Inf, y = -error_threshold,
      label = paste0("\u2212", label_threshold),
      hjust = 1.08, vjust = 1.5,
      size = 3.2) +
    
    # Confidence intervals:
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = .data$error_lci,
                   ymax = .data$error_uci),
      position = if (has_groups)
        ggplot2::position_dodge(width = 0.5) else
          ggplot2::position_identity(),
      linewidth = 1.1,
      alpha = 0.55,
      show.legend = FALSE) +
    
    ggplot2::geom_point(
      position = if (has_groups)
        ggplot2::position_dodge(width = 0.5) else
          ggplot2::position_identity(),
      size = 4,
      show.legend = TRUE) +
    
    { if (length(set_target) > 1)
      ggplot2::facet_wrap(
        . ~ .data$type, scales = "free_y",
        labeller = ggplot2::labeller(type = labels_target))
    } +
    
    ggplot2::labs(
      title = expression("Estimation error (for a single " *
                           italic("random") * " replicate)"),
      x = "Population sample size",
      y = "Relative error (%)",
      color = paste0("Within error threshold (\u00B1",
                     error_threshold * 100, "%)?")) +
    # caption = sprintf(
    #   "Narrow bars: %s confidence interval", label_ci)) +
    
    { if (length(unique(out$m)) == 2) {
      ggplot2::scale_x_continuous(
        breaks = unique(out$m),
        expand = ggplot2::expansion(mult = c(0.10, 0.10)))
    } else if (!only_one_m) {
      ggplot2::scale_x_continuous(
        breaks = scales::breaks_pretty(),
        expand = ggplot2::expansion(mult = c(0.10, 0.10)))
    }
    } +
    
    ggplot2::scale_y_continuous(
      labels = scales::percent,
      breaks = scales::breaks_pretty(),
      expand = ggplot2::expansion(mult = c(0.10, 0.10))) +
    ggplot2::scale_color_manual(
      values = c(pal[1], pal[2]),
      drop = FALSE) +
    
    { if (has_groups)
      ggplot2::scale_shape_manual(
        "Groups:", values = c(16, 17),
      ) } +
    
    { if (has_groups)
      ggplot2::guides(
        color = ggplot2::guide_legend(
          override.aes = list(
            shape = 22, size = 4,
            fill = c(pal[1], pal[2])))) } +
    { if (has_groups)
      ggplot2::guides(
        shape = ggplot2::guide_legend(
          override.aes = list(size = 4))) } +
    
    .theme_movedesign_report(font = .font)
  
  if (!has_groups) p <- p + ggplot2::guides(shape = "none")
  
  # Plot with all the replicates:
  
  out_resampled <- dplyr::filter(out, .data$m %in% m_resampled)
  
  if (length(set_target) > 1) {
    ordered_types <- intersect(
      c("hr", "ctsd"), unique(c(out_one$type, out_mean$type)))
    
    out_resampled$type <- factor(
      out_resampled$type, levels = ordered_types)
    out_mean$type <- factor(
      out_mean$type, levels = ordered_types)
  }
  
  p.replicates <- out_mean %>%
    ggplot2::ggplot(
      ggplot2::aes(x = .data$m,
                   y = .data$error,
                   group = .data$group,
                   shape = .data$group,
                   color = .data$overlaps)) +
    
    ggplot2::geom_hline(
      yintercept = 0,
      linewidth = 0.3,
      linetype = "solid") +
    ggplot2::annotate(
      "rect",
      xmin = -Inf, xmax = Inf,
      ymin = -error_threshold,
      ymax = error_threshold,
      alpha = 0.05) +
    ggplot2::geom_hline(
      yintercept = c(-error_threshold, error_threshold),
      linetype = "dashed",
      linewidth = 0.35, alpha = 0.8) +
    ggplot2::annotate(
      "text",
      x = Inf, y = error_threshold,
      label = paste0("+", label_threshold),
      hjust = 1.08, vjust = -0.5,
      size = 3.2) +
    ggplot2::annotate(
      "text",
      x = Inf, y = -error_threshold,
      label = paste0("\u2212", label_threshold),
      hjust = 1.08, vjust = 1.5,
      size = 3.2) +
    
    { if (!only_one_m)
      ggplot2::geom_jitter(
        data = out_resampled,
        mapping = ggplot2::aes(x = .data$m,
                               y = .data$error,
                               group = .data$group,
                               shape = .data$group,
                               color = .data$overlaps,
                               alpha = .data$highlight),
        position = ggplot2::position_jitterdodge(
          dodge.width = 0.8),
        color = "grey50", size = 3) } +
    # color = "grey80",  alpha = 0.9) } +
    
    # Prediction intervals:
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = .data$pred_lci,
                   ymax = .data$pred_uci),
      position = ggplot2::position_dodge(width = 0.5),
      linewidth = 3,
      alpha = 0.18,
      show.legend = FALSE) +
    
    # Confidence intervals:
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = .data$error_lci,
                   ymax = .data$error_uci),
      position = ggplot2::position_dodge(width = 0.5),
      linewidth = 1.1,
      alpha = 0.55,
      show.legend = FALSE) +
    
    ggplot2::geom_point(
      position = ggplot2::position_dodge(width = 0.5),
      size = 4,
      show.legend = TRUE) +
    
    { if (length(set_target) > 1)
      ggplot2::facet_wrap(
        . ~ .data$type, scales = "free_y",
        labeller = ggplot2::labeller(type = labels_target))
    } +
    
    ggplot2::labs(
      title = expression(
        "Mean estimation error across " *
          italic("all") * " replicates"),
      x = "Population sample size",
      y = "Relative error (%)",
      color = sprintf(
        "Within error threshold (\u00B1%g%%)?",
        error_threshold * 100),
      caption = paste0(
        "Narrow bar: ", label_ci, " confidence interval\n",
        "Wide bar: ", label_ci, " prediction interval")) +
    
    { if (length(unique(out$m)) == 2) {
      ggplot2::scale_x_continuous(
        breaks = unique(out$m))
    } else if (!only_one_m) {
      ggplot2::scale_x_continuous(
        breaks = scales::breaks_pretty())
    }
    } +
    
    ggplot2::scale_y_continuous(
      labels = scales::percent,
      breaks = scales::breaks_pretty(),
      expand = ggplot2::expansion(mult = c(0.05, 0.10))) +
    ggplot2::scale_color_manual(
      values = c(pal[1], pal[2]),
      # labels = c("TRUE" = "Yes", "FALSE" = "No"),
      drop = FALSE) +
    
    { if (has_groups)
      ggplot2::scale_shape_manual(
        "Groups:", values = c(16, 17)) } +
    
    { if (view == "both") {
      ggplot2::scale_alpha_continuous(
        range = c(0.2, 0.9))
    } else {
      ggplot2::scale_alpha_continuous(
        range = c(0.3, 0.3))
    }} +
    
    { if (has_groups)
      ggplot2::guides(
        color = ggplot2::guide_legend(
          override.aes = list(
            shape = 22, size = 4,
            fill = c(pal[1], pal[2])))) } +
    
    .theme_movedesign_report(font = .font)
  
  p.replicates <- p.replicates + ggplot2::guides(alpha = "none")
  
  if (!has_groups) {
    p.replicates <- p.replicates + ggplot2::guides(shape = "none")
  } else {
    p <- p + ggplot2::guides(shape = "none")
  }
  
  if (length(obj$data$set_target) == 2)
    p <- p + ggplot2::guides(color = "none")
  
  if (view == "both") {
    
    p.replicates <- p.replicates +
      ggplot2::theme(legend.position = "none")
    
    plots <- list(p, p.replicates)
    
    return(suppressWarnings(print(
      patchwork::wrap_plots(
        plots,
        nrow = length(plots),
        guides = "collect") +
        patchwork::plot_annotation(
          theme = ggplot2::theme(legend.position = "bottom")))))
    
  } else {
    return(suppressWarnings(print(p.replicates)))
  }
  
}


#' @title Compare estimation error across designs (single replicate)
#' 
#' @description
#' Plots estimation error of the chosen targets for two or more
#' study designs, each represented by a single [md_run()] output.
#' Use this function to quickly compare how design choices
#' affect estimation performance before committing to a full
#' replication with [md_replicate()].
#' 
#' Because each design is represented by a single stochastic run,
#' results are preliminary. For robust, publication-ready
#' comparisons, run [md_replicate()] for each design and compare
#' with [md_compare()].
#' 
#' @param ... One or more `movedesign_processed` objects, each
#'   returned by [md_run()], or a single list containing such objects.
#'   Each element represents one study design to compare. Designs
#'   typically differ in sampling parameters such as `dur`, `dti`,
#'   or `n_individuals`, but any valid inputs can be compared.
#' 
#' @param n_resamples A single positive integer. The number of
#'   random combinations of individuals generated at each population
#'   sample size per design. Each combination produces one
#'   population-level estimate. Set to `NULL` to plot
#'   raw estimates without resampling.
#' 
#' @param error_threshold Numeric. Relative error threshold shown
#'   as a horizontal reference line in the plot (e.g. `0.05` for 5%).
#' 
#' @param pal A character vector of two colors, used for estimates
#'   within and outside the error threshold respectively.
#'   Defaults to `c("#007d80", "#A12C3B")`.
#' 
#' @return
#' A `ggplot` object. Displays relative error as a function of
#' population sample size, with one panel (or two if two target)
#' per design. Point estimates, confidence intervals, and a horizontal
#' reference line at `error_threshold`.
#' 
#' @details
#' If `n_resamples` is not `NULL`, the function draws `n_resamples`
#' random combinations of individuals at each population sample size
#' and computes a population-level estimate for each, so the spread
#' shown reflects which individuals were drawn.
#' 
#' Each design is represented by a single stochastic run. Apparent
#' differences between designs may reflect random variation rather
#' than genuine performance differences. Use [md_replicate()] to
#' generate robust, replicated results for each design, and
#' [md_compare()] to compare multiple designs.
#' 
#' @examples
#' if (interactive()) {
#' 
#'   data(buffalo)
#'   inputA <- md_prepare(
#'     data = buffalo,
#'     models = models,
#'     species = "buffalo",
#'     n_individuals = 5,
#'     dur = list(value = 1, unit = "month"),
#'     dti = list(value = 1, unit = "day"),
#'     add_individual_variation = FALSE,
#'     grouped = TRUE,
#'     set_target = "hr",
#'     which_meta = "mean")
#' 
#'   inputB <- md_prepare(
#'     data = buffalo,
#'     models = models,
#'     species = "buffalo",
#'     n_individuals = 5,
#'     dur = list(value = 10, unit = "days"),
#'     dti = list(value = 1, unit = "day"),
#'     add_individual_variation = TRUE,
#'     grouped = TRUE,
#'     set_target = "hr",
#'     which_meta = "mean")
#' 
#'   outputA <- md_run(inputA)
#'   outputB <- md_run(inputB)
#'   md_compare_preview(list(outputA,
#'                           outputB), error_threshold = 0.05)
#' }
#' 
#' @seealso
#'   [md_run()] to generate each input object.
#'   [md_plot_preview()] for a single-design equivalent.
#'   [md_replicate()] for robust multi-replicate outputs per design.
#'   [md_check()] to assess convergence across replicates.
#' 
#' @export
md_compare_preview <- function(...,
                               n_resamples = NULL,
                               error_threshold = 0.05,
                               pal = c("#007d80", "#A12C3B")) {
  
  n <- group <- error <- error_sd <- NULL
  
  dots <- list(...)
  .seed <- dots[[".seed"]] %||% NULL
  
  if (!is.null(.seed)) dots[[".seed"]] <- NULL
  
  if (length(dots) == 1 && is.list(dots[[1]]) &&
      !inherits(dots[[1]], "movedesign_processed")) {
    x <- dots[[1]]
  } else {
    x <- dots
  }
  
  ok <- vapply(x, function(obj)
    inherits(obj, "movedesign_processed") &&
      inherits(obj, "movedesign"),
    logical(1))
  
  if (!all(ok)) {
    stop("All inputs must be 'movedesign_processed' ",
         "and 'movedesign' objects.")
  }
  
  single_obj <- length(x) == 1
  
  if (!is.null(n_resamples)) {
    stopifnot(is.numeric(n_resamples) && n_resamples > 0)
    if (n_resamples < 5)
      stop("`n_resamples` must be set to at least 5.")
  }
  
  # Check that all objects have the same target:
  
  set_targets <- vapply(x, function(obj) {
    paste(sort(unique(obj$set_target)), collapse = ",")
  }, character(1))
  
  if (length(unique(set_targets)) > 1) {
    stop("All input objects must have identical",
         " `set_target` values.\n ",
         " Found differing values across objects: ",
         paste(unique(set_targets), collapse = " | "))
  }
  
  resampled <- !is.null(n_resamples)
  
  plots <- list()
  set_titles <- set_subtitles <- c()
  global_y_range <- c(Inf, -Inf)
  
  .worker <- function(obj, name) {
    
    iter_step <- ifelse(length(obj$simList) <= 10, 2, 4)
    
    # Run meta-analyses:
    if (resampled) {
      out <- run_meta_resamples(obj,
                                set_target = obj$set_target,
                                subpop = obj$grouped, randomize = TRUE,
                                max_draws = n_resamples, trace = TRUE,
                                .automate_seq = TRUE, .seed = .seed)
    } else {
      out <- run_meta(obj,
                      set_target = obj$set_target,
                      subpop = obj$grouped, iter_step = iter_step,
                      trace = TRUE, .seed = .seed)
    }
    
    out <- out %>%
      dplyr::mutate(
        type = factor(.data$type, levels = c("hr", "ctsd")),
        overlaps = factor(
          abs(.data$error) <= error_threshold,
          levels = c(TRUE, FALSE)))
    
    if (resampled) {
      out_mean <- .summarize_error(
        out, error_threshold = error_threshold)
      global_y_range <<- c(
        min(global_y_range[1], min(out_mean$pred_lci, na.rm = TRUE)),
        max(global_y_range[2], max(out_mean$pred_uci, na.rm = TRUE)))
    } else {
      global_y_range <<- c(
        min(global_y_range[1], min(out$error_lci, na.rm = TRUE)),
        max(global_y_range[2], max(out$error_uci, na.rm = TRUE)))
    }
    
    return(out)
  }
  
  processed_outs <- lapply(seq_along(x), function(i) {
    
    writeLines(paste0(
      crayon::cyan("  \u2015\u2015\u2015"),
      " Design ", crayon::cyan(i)))
    
    .worker(x[[i]], paste0("Obj", i))
  })
  
  id <- 0
  outList <- vector("list", length(x))
  
  for (i in seq_along(processed_outs)) {
    
    id <- id + 1
    out <- processed_outs[[i]]
    
    only_one_m <- length(unique(out$m)) == 1
    if (only_one_m) {
      out$m <- factor(out$m)
      max_m <- unique(out$m)
    } else {
      max_m <- max(unique(out$m))
    }
    
    set_titles <- c(set_titles, paste("Design", id))
    
    dti <- fix_unit(x[[id]]$dti$value, x[[id]]$dti$unit)
    txt_tdi <- ifelse(dti$value == 1,
                      dti$unit, paste(dti$value, dti$unit))
    
    set_subtitles <- c(
      set_subtitles, paste0(
        max_m, " tags, tracked for ",
        paste(x[[id]]$dur$value, x[[id]]$dur$unit),
        " every ", txt_tdi))
    
    grouped <- unique(out$is_grouped)
    set_target <- unique(out$type)
    
    label_threshold <- sprintf("%s%%", error_threshold * 100)
    labels_target <- c(
      "hr" = "Home range area estimation",
      "ctsd" = "Speed & distance estimation")
    
    if (resampled) {
      
      max_draws <- max(unique(out$sample))
      if (grouped) out <- dplyr::filter(out, group != "All")
      
      out_mean <- .summarize_error(
        out, error_threshold = error_threshold)
      outList[[i]] <- out_mean
      
      label_ci <- sprintf("%g%%", unique(out_mean$ci) * 100)
      
      only_one_m <- ifelse(length(unique(out$m)) == 1, TRUE, FALSE)
      if (only_one_m) {
        out$m <- factor(out$m)
        warning(paste0(
          "Only ", .msg("one", "danger"),
          " unique value of `m` detected per group.\n",
          "No resampling possible for design ", id, ".\n"),
          call. = FALSE)
      }
      
      m_resampled <- out_mean$m[out_mean$n > 1L]
      
      p <- out_mean %>%
        ggplot2::ggplot(
          ggplot2::aes(x = .data$m,
                       y = .data$error,
                       group = .data$group,
                       shape = .data$group,
                       color = .data$overlaps)) +
        
        ggplot2::geom_hline(
          yintercept = 0,
          linewidth = 0.3,
          linetype = "solid") +
        ggplot2::annotate(
          "rect",
          xmin = -Inf, xmax = Inf,
          ymin = -error_threshold,
          ymax = error_threshold,
          alpha = 0.05) +
        ggplot2::geom_hline(
          yintercept = c(-error_threshold, error_threshold),
          linetype = "dashed",
          linewidth = 0.35, alpha = 0.8) +
        ggplot2::annotate(
          "text",
          x = Inf, y = error_threshold,
          label = paste0("+", label_threshold),
          hjust = 1.08, vjust = -0.5,
          size = 3.2) +
        ggplot2::annotate(
          "text",
          x = Inf, y = -error_threshold,
          label = paste0("\u2212", label_threshold),
          hjust = 1.08, vjust = 1.5,
          size = 3.2) +
        
        { if (!only_one_m)
          ggplot2::geom_jitter(
            data = dplyr::filter(out, .data$m %in% m_resampled),
            mapping = ggplot2::aes(x = .data$m,
                                   y = .data$error,
                                   group = .data$group,
                                   shape = .data$group,
                                   color = .data$overlaps),
            position = ggplot2::position_jitterdodge(
              dodge.width = 0.4),
            color = "grey80", size = 3, alpha = 0.9) } +
        
        # Prediction intervals:
        { if (!all(is.na(out_mean$pred_lci)) &&
              !all(is.na(out_mean$pred_uci)))
          ggplot2::geom_linerange(
            ggplot2::aes(ymin = .data$pred_lci,
                         ymax = .data$pred_uci),
            position = ggplot2::position_dodge(width = 0.5),
            linewidth = 3,
            alpha = 0.18,
            show.legend = FALSE) } +
        
        # Confidence intervals:
        { if (!all(is.na(out_mean$error_lci)) &&
              !all(is.na(out_mean$error_uci)))
          ggplot2::geom_linerange(
            ggplot2::aes(ymin = .data$error_lci,
                         ymax = .data$error_uci),
            position = ggplot2::position_dodge(width = 0.5),
            linewidth = 1.1,
            alpha = 0.55,
            show.legend = FALSE) } +
        
        ggplot2::geom_point(
          position = ggplot2::position_dodge(width = 0.5),
          size = 4,
          show.legend = TRUE) +
        
        { if (length(set_target) > 1)
          ggplot2::facet_wrap(
            . ~ .data$type, scales = "free_y",
            labeller = ggplot2::labeller(type = labels_target))
        } +
        
        ggplot2::labs(
          x = "Population sample size",
          y = "Relative error (%)",
          color = sprintf(
            "Within error threshold (\u00B1%g%%)?",
            error_threshold * 100),
          caption = sprintf(
            paste0(
              "Wide bars: %s prediction interval  \u2022  ",
              "Narrow bars: %s confidence interval\n",
              "Based on %d resamples"),
            label_ci, label_ci, max_draws)) +
        
        { if (length(unique(out$m)) == 2) {
          ggplot2::scale_x_continuous(
            breaks = unique(out$m))
        } else if (!only_one_m) {
          ggplot2::scale_x_continuous(
            breaks = scales::breaks_pretty())
        }
        } +
        
        ggplot2::scale_y_continuous(
          labels = scales::percent,
          breaks = scales::breaks_pretty(),
          expand = ggplot2::expansion(mult = c(0.05, 0.10))) +
        ggplot2::scale_color_manual(
          values = c("TRUE" = pal[1], "FALSE" = pal[2]),
          drop = FALSE) +
        
        { if (grouped)
          ggplot2::scale_shape_manual(
            "Groups:", values = c(16, 17)) } +
        
        { if (grouped)
          ggplot2::guides(
            color = ggplot2::guide_legend(
              override.aes = list(
                shape = 22, size = 4,
                fill = c(pal[1], pal[2])))) } +
        
        { if (!single_obj && !only_one_m)
          ggplot2::coord_cartesian(ylim = global_y_range) } +
        .theme_movedesign_report()
      
      if (!grouped) p <- p + ggplot2::guides(shape = "none")
      
    } else {
      
      if (grouped) out <- dplyr::filter(out, group != "All")
      outList[[i]] <- out
      
      only_one_m <- ifelse(length(unique(out$m)) == 1, TRUE, FALSE)
      if (only_one_m) {
        out$m <- factor(out$m)
        warning(paste0(
          "Only ", .msg("one", "danger"),
          " unique value of `m` detected per group.\n"),
          call. = FALSE)
      }
      
      label_ci <- "95%"
      
      p <- out %>%
        ggplot2::ggplot(
          ggplot2::aes(x = .data$m,
                       y = .data$error,
                       shape = .data$group,
                       group = .data$group,
                       color = .data$overlaps)) +
        
        ggplot2::geom_hline(
          yintercept = 0,
          linewidth = 0.3,
          linetype = "solid") +
        ggplot2::annotate(
          "rect",
          xmin = -Inf, xmax = Inf,
          ymin = -error_threshold,
          ymax = error_threshold,
          alpha = 0.05) +
        ggplot2::geom_hline(
          yintercept = c(-error_threshold, error_threshold),
          linetype = "dashed",
          linewidth = 0.35, alpha = 0.8) +
        ggplot2::annotate(
          "text",
          x = Inf, y = error_threshold,
          label = paste0("+", label_threshold),
          hjust = 1.08, vjust = -0.5,
          size = 3.2) +
        ggplot2::annotate(
          "text",
          x = Inf, y = -error_threshold,
          label = paste0("\u2212", label_threshold),
          hjust = 1.08, vjust = 1.5,
          size = 3.2) +
        
        # Confidence intervals:
        ggplot2::geom_linerange(
          ggplot2::aes(ymin = .data$error_lci,
                       ymax = .data$error_uci),
          position = if (grouped)
            ggplot2::position_dodge(width = 0.5) else
              ggplot2::position_identity(),
          linewidth = 1.1,
          alpha = 0.55,
          show.legend = FALSE) +
        
        ggplot2::geom_point(
          position = if (grouped)
            ggplot2::position_dodge(width = 0.5) else
              ggplot2::position_identity(),
          size = 4,
          show.legend = TRUE) +
        
        { if (length(set_target) > 1)
          ggplot2::facet_wrap(
            . ~ .data$type, scales = "free_y",
            labeller = ggplot2::labeller(type = labels_target))
        } +
        
        ggplot2::labs(
          x = "Population sample size",
          y = "Relative error (%)",
          color = paste0("Within error threshold (\u00B1",
                         error_threshold * 100, "%)?"),
          caption = sprintf(
            "Narrow bars: %s confidence interval", label_ci)) +
        
        { if (length(unique(out$m)) == 2) {
          ggplot2::scale_x_continuous(
            breaks = unique(out$m),
            expand = ggplot2::expansion(mult = c(0.10, 0.10)))
        } else if (!only_one_m) {
          ggplot2::scale_x_continuous(
            breaks = scales::breaks_pretty(),
            expand = ggplot2::expansion(mult = c(0.10, 0.10)))
        }
        } +
        
        ggplot2::scale_y_continuous(
          labels = scales::percent,
          breaks = scales::breaks_pretty(),
          expand = ggplot2::expansion(mult = c(0.10, 0.10))) +
        ggplot2::scale_color_manual(
          values = c("TRUE" = pal[1], "FALSE" = pal[2]),
          drop = FALSE) +
        
        { if (grouped)
          ggplot2::scale_shape_manual(
            "Groups:", values = c(16, 17),
          ) } +
        
        { if (grouped)
          ggplot2::guides(
            color = ggplot2::guide_legend(
              override.aes = list(
                shape = 22, size = 4,
                fill = c(pal[1], pal[2])))) } +
        { if (grouped)
          ggplot2::guides(
            shape = ggplot2::guide_legend(
              override.aes = list(size = 4))) } +
        
        { if (!single_obj)
          ggplot2::coord_cartesian(ylim = global_y_range) } +
        .theme_movedesign_report()
      
      if (!grouped) p <- p + ggplot2::guides(shape = "none")
      
    }
    
    plots[[i]] <- p
  }
  
  if (resampled) {
    warning(
      crayon::bold("! PRELIMINARY RESULTS ONLY\n"),
      " This plot displays outputs from ",
      crayon::yellow(paste0(
        "1 replicate + ",
        length(unique(out$sample)), " resample(s)")),
      ".\n Results may change substantially",
      " with additional replicates or resamples.\n\n",
      crayon::bold("  Run `md_replicate()`"),
      crayon::bold(" for more robust inferences.\n"),
      call. = FALSE)
    
  } else {
    warning(
      crayon::bold("! PRELIMINARY RESULTS ONLY\n"),
      " This plot displays outputs from ",
      crayon::yellow("a single replicate"),
      " and no resampling.\n",
      "  Results may change substantially",
      " with additional replicates or resamples.\n\n",
      crayon::bold("  Run `md_replicate()`"),
      crayon::bold(" for more robust inferences.\n"),
      call. = FALSE)
  }
  
  plots <- lapply(
    seq_along(plots),
    function(i) plots[[i]] +
      ggplot2::labs(title = set_titles[[i]],
                    subtitle = set_subtitles[[i]])
  )
  
  caption <- paste(
    "This plot displays preliminary outputs from a",
    "single replicate.\n",
    "For more robust inferences, run additional replicates",
    "using `md_replicate()`.")
  
  suppressWarnings(print(
    patchwork::wrap_plots(
      plots,
      ncol = length(plots),
      guides = "collect") +
      patchwork::plot_annotation(
        caption = caption,
        theme = ggplot2::theme(legend.position = "bottom"))))
  
  if (is.null(n_resamples)) {
    return(invisible(NULL))
  } else {
    return(invisible(outList))
  }
  
}


#' @title Compare estimation error across study design workflows
#' 
#' @description
#' The final step in the `movedesign` workflow. Takes replicated
#' outputs from two or more study designs, ranks them by estimation
#' performance, identifies the best-performing design, and produces
#' a density plot of relative error across replicates.
#' 
#' Use this function after running [md_replicate()] for each design
#' and confirming convergence with [md_check()]. For a quick visual
#' comparison before full replication, use [md_compare_preview()]
#' instead.
#' 
#' @param x A list of at least two `movedesign_output` objects, each
#'   returned by [md_replicate()]. All designs must share the same
#'   `set_target`. Designs typically differ in sampling parameters
#'   such as `dur`, `dti`, or `n_individuals`.
#' 
#' @param stat Character. Summary statistic used to represent the
#'   centre of the error distribution in the plot and ranking.
#'   Must be `"mean"` (default) or `"median"`.
#' 
#' @param ci Numeric. Coverage probability of the credible interval
#'   computed over the distribution of relative error across
#'   replicates. Must be strictly between 0 and 1. Defaults to
#'   `0.80` (80% CI).
#' 
#' @param method Character. Method used to compute the credible
#'   interval, passed to [bayestestR::ci()]. Defaults to `"HDI"`
#'   (Highest Density Interval), which is generally preferred for
#'   asymmetric or skewed error distributions. See
#'   `?bayestestR::ci` for all available options.
#' 
#' @param pal A character vector of colors for the density curves,
#'   CI shading, and centre line. Defaults to `c("#007d80", "#A12C3B")`.
#' 
#' @param m (Optional) Numeric. If provided, restricts all results
#'   and ranking to a specific *population* sample size. Defaults to
#'   `NULL`, which uses the maximum sample size defined by
#'   `n_individuals`.
#' 
#' @param show_text Logical. Whether to display annotation text in
#'   the plot with the mean (or median) relative errors.
#'   Defaults to `TRUE`.
#' 
#' @return An object of class `movedesign_report`.
#' A density plot of relative error is printed as a side effect;
#' to reproduce it later, call [md_plot()] on any of the input
#' designs.
#' 
#' This object contains:
#' \describe{
#'   \item{ranking}{
#'   Data frame with one row per design per target
#'   (and per group if grouping is used). Columns include
#'   the centre error statistic (`error`), credible
#'   interval bounds (`error_lci`, `error_uci`), CI width,
#'   distance from zero error, and rank. Lower rank
#'   indicates better performance.
#'   }
#' 
#'   \item{winners}{
#'   Data frame identifying designs that rank first across
#'   all groups for each target. A design is a winner when
#'   it has the lowest absolute error and the credible
#'   interval closest to zero across every group.
#'   Returns empty if no single design dominates.
#'   }
#' }
#' 
#' @details
#' 
#' Designs are ranked separately for each target metric (home
#' range, speed) and group (if present). The ranking criterion
#' combines absolute relative error and distance of the credible
#' interval from zero: designs with lower error and tighter
#' intervals closer to zero rank higher. A design is
#' identified as the overall winner only if it ranks first across
#' all groups for a given target.
#' 
#' The function prints a density plot showing the full
#' distribution of relative error across replicates for each
#' design. The centre statistic (`stat`) and credible interval
#' (`ci`) are overlaid. When groups are present, density curves
#' for each group are shown side by side using the colors in
#' `pal`.
#' 
#' ## Recommended workflow
#' 
#' This function is designed to be called at the end of the
#' `movedesign` workflow:
#' 
#' 1. Build each design with [md_prepare()].
#' 2. Run [md_replicate()] for each design.
#' 3. Confirm convergence with [md_check()].
#' 4. Compare and rank designs with [md_compare()].
#' 
#' @seealso
#' [`md_replicate()`],
#' [`md_check()`] for convergence diagnostics,
#' and refer to `bayestestR::ci()` for details on credible interval
#' computation and interpretation.
#' 
#' @examples
#' if (interactive()) {
#' 
#'   data(buffalo)
#'   inputA <- md_prepare(
#'     data = buffalo,
#'     models = models,
#'     species = "buffalo",
#'     n_individuals = 5,
#'     dur = list(value = 1, unit = "month"),
#'     dti = list(value = 1, unit = "day"),
#'     add_individual_variation = TRUE,
#'     grouped = TRUE,
#'     set_target = "hr",
#'     which_meta = "mean")
#' 
#'   inputB <- md_prepare(
#'     data = buffalo,
#'     models = models,
#'     species = "buffalo",
#'     n_individuals = 5,
#'     dur = list(value = 10, unit = "days"),
#'     dti = list(value = 1, unit = "day"),
#'     add_individual_variation = TRUE,
#'     grouped = TRUE,
#'     set_target = "hr",
#'     which_meta = "mean")
#' 
#'   outputA <- md_replicate(inputA, n_replicates = 20)
#'   outputB <- md_replicate(inputB, n_replicates = 20)
#' 
#'   # Plot with 80% credible intervals:
#'   md_compare(list(outputA, outputB), ci = 0.80, method = "HDI")
#' 
#' }
#' 
#' @family workflow_steps
#' @export
md_compare <- function(x,
                       stat = c("mean", "median"),
                       ci = 0.8,
                       method = "HDI",
                       pal = c("#007d80", "#A12C3B"),
                       m = NULL,
                       show_text = TRUE) {
  
  if (inherits(x, "movedesign")) {
    stop("x` is a single `movedesign_output` object.\n",
         "  `md_compare()` requires a list of at least two objects.\n",
         "  To evaluate a single design, use `md_plot()` instead.")
  }
  
  if (!is.list(x) || length(x) < 2L) {
    stop("`x` must be a list of at least ",
         "two `movedesign_output` objects, ",
         "but received ", if (is.list(x))
           length(x) else class(x)[[1L]], ".")
  }
  
  invalid_elements <- which(!vapply(
    x, inherits, logical(1L), "movedesign_output"))
  
  if (length(invalid_elements) > 0) {
    stop(paste("All elements of `x` must be of",
               "class 'movedesign_output'.\n ",
               "Invalid element(s) at position(s): ",
               paste(invalid_elements, collapse = ", ")))
  }
  
  if (!all(stat %in% c("mean", "median")))
    stop("`stat` must be either 'mean' or 'median'.")
  stat <- match.arg(stat)
  
  if (!is.numeric(ci) || length(ci) != 1 || ci <= 0 || ci >= 1)
    stop("`ci` must be a single numeric value strictly between ",
         " 0 and 1 (e.g. `ci = 0.80` for an 80% credible interval).")
  
  # Check that all objects have the same target:
  
  .check_field_consistency <- function(x,
                                       field,
                                       parent = "input",
                                       label  = field) {
    
    values <- vapply(x, function(y)
      paste(y[[parent]][[field]], collapse = ","),
      character(1L))
    
    if (length(unique(values)) > 1L) {
      stop(
        "All designs must share the same `", label, "`, ",
        "but found: ",
        paste(unique(values), collapse = ", "), ".\n",
        "  - Designs at fault: ",
        paste(which(values != values[[1L]]), collapse = ", "), "."
      )
    }
    
    invisible(x[[1L]][[parent]][[field]])
    
  }
  
  set_target <- .check_field_consistency(x, "set_target")
  target_map <- c(hr = "Home range estimation",
                  ctsd = "Movement speed estimation")
  has_groups <- x[[1]]$input$grouped
  
  error_thresholds <- vapply(x, function(obj)
    obj$error_threshold, numeric(1))
  if (length(unique(error_thresholds)) > 1) {
    stop("All designs must have the same error_threshold values: ",
         paste(unique(error_thresholds), collapse = " | "))
  }
  error_threshold <- error_thresholds[1]
  
  # Generate plots and processed outputs:
  
  plot_output <- tryCatch({
    md_plot(x = x,
            stat = stat,
            ci = ci,
            method = method,
            pal = pal,
            show_text = show_text,
            .verbose = TRUE,
            .override = TRUE)
  }, error = function(e) stop("Error in md_plot(): ", e$message))
  
  if (!all(c("plots", "outputs") %in% names(plot_output))) {
    stop("`md_plot()` must return a list with plots and outputs.")
  }
  
  print(plot_output$plots)
  
  out <- plot_output$outputs
  if (!is.list(out) || length(out) == 0) {
    stop("`out` must be a non-empty list of data.frames.")
  }
  
  out_long <- do.call(
    rbind, lapply(seq_along(out), function(i) {
      
      tmp <- out[[i]]
      input_i <- x[[i]]$input
      data_i <- x[[i]]$data
      
      required_input <- c(
        "n_individuals", "grouped",
        "set_target")
      required_data <- c("dur", "dti")
      
      missing_input <- setdiff(required_input, names(input_i))
      missing_data <- setdiff(required_data, names(data_i))
      
      if (length(missing_input) > 0)
        stop("Missing input fields in design ", i, ": ",
             paste(missing_input, collapse = ", "))
      if (length(missing_data) > 0)
        stop("Missing data fields in design ", i, ": ",
             paste(missing_data, collapse = ", "))
      
      tmp$design_id <- i
      tmp$m <- input_i$n_individuals
      tmp$dur <- data_i$dur$value
      tmp$dur_unit  <- data_i$dur$unit
      tmp$dti <- data_i$dti$value
      tmp$dti_unit  <- data_i$dti$unit
      
      return(tmp)
      
    }))
  
  # Compute evaluation metrics:
  
  out_long$abs_estimate <- abs(out_long$est)
  out_long$overlaps_with_zero <- out_long$lci <= 0 & out_long$uci >= 0
  out_long$dist_to_zero <- ifelse(
    out_long$overlaps_with_zero,
    0, pmin(abs(out_long$lci), abs(out_long$uci)))
  out_long$ci_width <- out_long$uci - out_long$lci
  
  # Rank designs:
  
  ranking <- out_long[order(out_long$type,
                            out_long$group,
                            out_long$abs_estimate,
                            -out_long$overlaps_with_zero,
                            out_long$dist_to_zero,
                            out_long$ci_width), ]
  
  # ranking$rank <- stats::ave(
  #   seq_len(nrow(ranking)),
  #   interaction(ranking$type, ranking$group, drop = TRUE),
  #   FUN = function(z) {
  #     rank(ranking$abs_estimate[z] +
  #            ranking$dist_to_zero[z] +
  #            ranking$ci_width[z],
  #          ties.method = "min")
  #   }
  # )
  
  ranking$rank <- stats::ave(
    seq_len(nrow(ranking)),
    interaction(ranking$type, ranking$group, drop = TRUE),
    FUN = function(z) {
      rank(ranking$abs_estimate[z] +
             ranking$dist_to_zero[z],
           ties.method = "min")
    }
  )
  
  rownames(ranking) <- NULL
  
  # Identify preliminary winners:
  
  preliminary_winners <- ranking[ranking$rank == 1L, , drop = FALSE]
  
  if (nrow(preliminary_winners) == 0L) {
    joint_winners <- data.frame()
    
  } else {
    joint_winners <- lapply(unique(ranking$type), function(tp) {
      
      pre_winners_t <- preliminary_winners[
        preliminary_winners$type == tp, , drop = FALSE]
      
      if (nrow(pre_winners_t) == 0L) return(NULL)
      
      unique_groups <- unique(pre_winners_t$group)
      win_counts <- tapply(pre_winners_t$group,
                           pre_winners_t$design_id,
                           function(g) length(unique(g)))
      
      joint_ids <- as.integer(names(win_counts)[
        win_counts == length(unique_groups)])
      
      if (length(joint_ids) == 0) return(NULL)
      
      data.frame(type = tp,
                 design_id = joint_ids,
                 stringsAsFactors = FALSE)
    })
    
    joint_winners <- do.call(rbind, joint_winners)
    
    # If no winners found, return empty:
    if (is.null(joint_winners) || nrow(joint_winners) == 0L) {
      joint_winners <- data.frame()
    }
  }
  
  ranking_out <- ranking[, c(
    "type", "group",
    "est", "ci", "lci" ,"uci",
    "ci_width", "design_id", "m",
    "dur", "dur_unit", "dti", "dti_unit",
    "overlaps_with_zero", "dist_to_zero", "rank")]
  
  colnames(ranking_out)[
    colnames(ranking_out) %in% c("est", "lci", "uci")
  ] <- c("error", "error_lci", "error_uci")
  
  report <- structure(
    list(info = list(grouped = has_groups,
                     set_target = set_target,
                     error_threshold = error_threshold),
         ranking = ranking_out,
         winners = joint_winners),
    class = c("movedesign_report", "movedesign"))
  
  summary(report)
  
  return(invisible(report))
  
}


#' Read a `movedesign` session file
#' 
#' @description
#' Reads a `.rds` file exported from the \pkg{movedesign}
#' Shiny application, validates its structure, and reconstitutes
#' each component to its corresponding `movedesign` class.
#' 
#' The returned list always contains:
#' \describe{
#'   \item{\code{design_input}}{
#'     A \code{movedesign_input} object: sampling design
#'     parameters as specified by the user.
#'   }
#'   \item{\code{design_processed}}{
#'     A \code{movedesign_processed} object: results from a
#'     single simulation replicate.
#'   }
#' }
#' 
#' (Optional) If multiple replicates have been run:
#' \describe{
#'   \item{\code{design_output}}{
#'     A \code{movedesign_output} object: aggregated results
#'     across all simulation replicates.
#'   }
#' }
#' 
#' @param filepath Path to an `.rds` session file.
#' 
#' @return A named list of three \pkg{movedesign} objects.
#' 
#' @examples
#' \dontrun{
#' md_objects <- read_md("path/to/my_file.rds")
#' 
#' md_objects$design_input      # movedesign_input object
#' md_objects$design_processed  # movedesign_processed object
#' md_objects$design_output     # movedesign_output (if available)
#' }
#' 
#' @export
read_md <- function(filepath) {
  
  if (!is.character(filepath) ||
      length(filepath) != 1L  ||
      !nzchar(filepath)) {
    stop(paste0(
      crayon::bold("`filepath`"),
      " must be a single character string.\n",
      "  Received class: ",
      crayon::red(paste(class(filepath), collapse = ", "))))
  }
  
  if (!file.exists(filepath)) {
    stop(paste0(
      crayon::red("\u2716 "),
      "File ", crayon::red("not found.\n"),
      "     Path: ", crayon::red(filepath), "\n",
      "     Check for typos or a missing file extension."))
  }
  
  if (tolower(tools::file_ext(filepath)) != "rds") {
    writeLines(c(
      paste0(
        crayon::red("\u26a0 "), crayon::red(filepath),
        " does not have a ", crayon::red(".rds"), " extension."),
      crayon::silver("  Attempting to read anyway.")))
  }
  
  obj <- tryCatch(
    readRDS(filepath),
    error = function(e) {
      stop(paste0(
        "Failed to read: ",
        crayon::yellow(filepath), "\n",
        "  ", conditionMessage(e)))
    }
  )
  
  if (is.null(obj)) {
    stop(paste0(
      crayon::red("\u2716 File loaded but returned NULL.\n"),
      crayon::silver("  Verify that "),
      crayon::yellow(filepath),
      crayon::silver(" contains a valid object.")
    ))
  }
  
  out <- tryCatch(
    .as_md(obj),
    error = function(e) {
      stop(paste(
        "Could not extract",
        crayon::bold("movedesign"), "objects.\n",
        conditionMessage(e)))
    }
  )
  
  message <- c(
    crayon::cyan("\u2713 File",
                 crayon::bold(basename(filepath)),
                 "read successfully."),
    "",
    paste0(
      "  Objects now available within ",
      crayon::cyan("returned object"), ":\n",
      "    ", crayon::cyan("design_input"),
      " -> an 'movedesign_input' object (initial parameters)\n",
      "    ", crayon::cyan("design_processed"),
      " -> an 'movedesign_processed' object (single replicate)",
      if ("design_output" %in% names(out)) {
        paste0("\n    ", crayon::cyan("design_output"),
               " -> an 'movedesign_output' object ",
               "(multiple replicates)")
      } else ""))
  
  writeLines(message)
  
  if ("design_output" %in% names(out)) {
    return(list(design_input = out$design_input,
                design_processed = out$design_processed,
                design_output = out$design_output))
  } else {
    
    return(list(design_input = out$design_input,
                design_processed = out$design_processed))
  }
}
