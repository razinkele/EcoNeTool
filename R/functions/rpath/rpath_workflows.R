# ==============================================================================
# RPATH COMPLETE WORKFLOWS
# ==============================================================================
# End-to-end pipelines from ECOPATH database import through Ecosim simulation
#
# Features:
#   - Complete workflow: Import → Convert → Balance → MTI → Simulate
#   - Automatic step-by-step execution
#   - Comprehensive results collection
#   - Usage examples and templates
#
# ==============================================================================

# ==============================================================================
# COMPLETE WORKFLOW: ECOPATH DATABASE → ECOSIM SIMULATION
# ==============================================================================

run_complete_rpath_workflow <- function(ecopath_db_file,
                                        years = 50,
                                        run_mti = TRUE,
                                        run_simulation = TRUE) {
  #' Complete Rpath Workflow: Import → Balance → Simulate
  #'
  #' End-to-end pipeline from ECOPATH database to Ecosim simulation
  #'
  #' @param ecopath_db_file Path to .ewemdb file
  #' @param years Ecosim simulation duration
  #' @param run_mti Calculate Mixed Trophic Impacts
  #' @param run_simulation Run Ecosim simulation
  #' @return List with all results
  #' @export

  message("================================================================================")
  message("RPATH COMPLETE WORKFLOW")
  message("================================================================================\n")

  results <- list()

  # Step 1: Import ECOPATH database
  message("STEP 1: Import ECOPATH database")
  message("--------------------------------------------------------------------------------")

  if (!file.exists(ecopath_db_file)) {
    stop("Database file not found: ", ecopath_db_file)
  }

  # Use cross-platform import function
  # Note: parse_ecopath_native_cross_platform() should be sourced from ecopath/ directory
  ecopath_data <- parse_ecopath_native_cross_platform(ecopath_db_file)
  results$ecopath_import <- ecopath_data

  # Step 2: Convert to Rpath format
  message("\nSTEP 2: Convert to Rpath format")
  message("--------------------------------------------------------------------------------")

  rpath_params <- convert_ecopath_to_rpath(ecopath_data)
  results$rpath_params <- rpath_params

  # Step 3: Run Ecopath mass-balance
  message("\nSTEP 3: Run Ecopath mass-balance model")
  message("--------------------------------------------------------------------------------")

  rpath_model <- run_ecopath_balance(rpath_params, balance = TRUE)
  results$ecopath_model <- rpath_model

  # Step 4: Mixed Trophic Impact analysis
  if (run_mti) {
    message("\nSTEP 4: Calculate Mixed Trophic Impacts")
    message("--------------------------------------------------------------------------------")

    mti <- calculate_rpath_mti(rpath_params, rpath_model)
    results$mti <- mti
  }

  # Step 5: Ecosim simulation
  if (run_simulation) {
    message("\nSTEP 5: Run Ecosim dynamic simulation")
    message("--------------------------------------------------------------------------------")

    scenario <- setup_ecosim_scenario(rpath_model, rpath_params, years = years)
    sim_results <- run_ecosim_simulation(scenario)
    results$ecosim <- sim_results
  }

  message("\n================================================================================")
  message("WORKFLOW COMPLETE ✓")
  message("================================================================================\n")

  return(results)
}

# ==============================================================================
# USAGE EXAMPLES
# ==============================================================================

# Example 1: Basic workflow
# --------------------------
# Complete end-to-end workflow from database to simulation
#
# results <- run_complete_rpath_workflow("coast 2011-04-10 10.00.ewemdb", years = 50)
#
# # Access results:
# ecopath_data <- results$ecopath_import
# rpath_params <- results$rpath_params
# rpath_model <- results$ecopath_model
# mti_matrix <- results$mti
# sim_results <- results$ecosim

# Example 2: Import and balance only
# ------------------------------------
# Skip simulation, just get balanced model
#
# # Load ecopath import functions
# source("R/functions/ecopath/load_all.R")
#
# # Import database
# ecopath_data <- parse_ecopath_native_cross_platform("your-file.ewemdb")
#
# # Convert to Rpath format
# rpath_params <- convert_ecopath_to_rpath(ecopath_data)
#
# # Run mass-balance
# model <- run_ecopath_balance(rpath_params)
#
# # Inspect results
# print(model$TL)  # Trophic levels
# print(model$EE)  # Ecotrophic efficiencies

# Example 3: Run Ecosim simulation
# ----------------------------------
# Run simulation with custom parameters
#
# # Setup scenario (50 years)
# scenario <- setup_ecosim_scenario(model, rpath_params, years = 50)
#
# # Run simulation ("RK4" or "AB")
# sim <- run_ecosim_simulation(scenario, method = "RK4")
#
# # Plot results ("biomass", "catch" or "relative")
# plot_ecosim_results(sim, type = "biomass")
#
# # Extract specific group biomass: data.frame(year, group, value)
# cod_biomass <- extract_ecosim_biomass(sim, group_name = "Cod")
# plot(cod_biomass$year, cod_biomass$value, type = "l",
#      xlab = "Year", ylab = "Biomass (tons/km²)",
#      main = "Cod Biomass Over Time")

# Example 4: MTI analysis
# ------------------------
# Analyze trophic impacts
#
# # Calculate MTI matrix
# mti <- calculate_rpath_mti(rpath_params, model)
#
# # Visualize with heatmap
# heatmap(mti,
#         main = "Mixed Trophic Impacts",
#         xlab = "Impacting Group",
#         ylab = "Impacted Group",
#         scale = "none",
#         col = colorRampPalette(c("red", "white", "blue"))(100))
#
# # Find strongest impacts
# max_positive <- which(mti == max(mti, na.rm = TRUE), arr.ind = TRUE)
# max_negative <- which(mti == min(mti, na.rm = TRUE), arr.ind = TRUE)

# Example 5: Fishing scenario evaluation
# ----------------------------------------
# Compare baseline vs. reduced fishing
#
# # Evaluate 50% reduction in fishing effort
# fishing_sim <- evaluate_fishing_scenario(
#   rpath_model = model,
#   rpath_params = rpath_params,
#   fleet_name = "Trawl",
#   effort_multiplier = 0.5,  # 50% of current effort, this fleet only
#   years = 50
# )
#
# # Scenario biomass relative to the baseline run
# plot_ecosim_results(fishing_sim$scenario, type = "relative",
#                     baseline = fishing_sim$baseline, groups = "Cod")

# Example 6: Sensitivity analysis
# ---------------------------------
# Test parameter uncertainty
#
# # Test sensitivity to Q/B ratio
# sensitivity <- run_sensitivity_analysis(
#   rpath_params,
#   group = "Cod",
#   parameter = "QB",  # an entered (not estimated) parameter
#   range_pct = 10,    # ±10%
#   steps = 11
# )
#
# # Total living biomass against the parameter value (balanced steps only)
# ok <- sensitivity$balanced
# plot(sensitivity$param_values[ok], sensitivity$total_biomass[ok], type = "b",
#      xlab = "Cod Q/B", ylab = "Total living biomass (tons/km²)")
# abline(v = sensitivity$baseline_value, lty = 2)

# Example 7: Using imported ECOSIM scenarios
# --------------------------------------------
# Setup simulation with pre-configured ECOSIM parameters
#
# # Import database with ECOSIM scenarios
# ecopath_data <- parse_ecopath_native_cross_platform("model-with-scenarios.ewemdb")
#
# # Convert and balance
# rpath_params <- convert_ecopath_to_rpath(ecopath_data)
# rpath_model <- run_ecopath_balance(rpath_params)
#
# # Get available scenarios
# print(ecopath_data$ecosim_scenarios$scenarios)
#
# # Setup scenario 1
# setup <- setup_ecosim_scenario_with_data(
#   rpath_model = rpath_model,
#   rpath_params = rpath_params,
#   ecosim_data = ecopath_data$ecosim_scenarios,
#   scenario_id = 1,
#   years = 50,
#   group_data = ecopath_data$group_data
# )
# setup$applied      # what was applied (vulnerabilities, FtimeAdj)
# setup$not_applied  # fields with no Rpath equivalent
#
# # Run simulation
# sim_results <- run_ecosim_simulation(setup$scenario, method = "RK4")

# ==============================================================================
# WORKFLOW TEMPLATES
# ==============================================================================

# Template 1: Rapid Assessment
# ------------------------------
# Quick model assessment without simulation
#
# rapid_assessment <- function(db_file) {
#   # Import
#   ecopath_data <- parse_ecopath_native_cross_platform(db_file)
#
#   # Convert
#   rpath_params <- convert_ecopath_to_rpath(ecopath_data)
#
#   # Balance
#   model <- run_ecopath_balance(rpath_params)
#
#   # Quick metrics
#   list(
#     n_groups = length(model$Group),
#     total_biomass = sum(model$Biomass, na.rm = TRUE),
#     mean_tl = mean(model$TL, na.rm = TRUE),
#     max_tl = max(model$TL, na.rm = TRUE),
#     system_throughput = sum(model$Q, na.rm = TRUE)
#   )
# }

# Template 2: Scenario Comparison
# ---------------------------------
# Compare multiple management scenarios
#
# compare_scenarios <- function(model, rpath_params, scenarios, years = 50) {
#   results <- list()
#
#   for (i in seq_along(scenarios)) {
#     scenario_name <- names(scenarios)[i]
#     effort_mult <- scenarios[[i]]
#
#     message("Running scenario: ", scenario_name, " (effort = ", effort_mult, ")")
#
#     # Setup and run
#     scenario <- setup_ecosim_scenario(model, rpath_params, years = years)
#     scenario <- Rpath::adjust.fishing(scenario, "ForcedEffort", group = "Trawl",
#                                       sim.year = seq_len(nrow(scenario$fishing$ForcedFRate)),
#                                       value = effort_mult)
#     sim <- run_ecosim_simulation(scenario)
#
#     results[[scenario_name]] <- sim
#   }
#
#   return(results)
# }
#
# Usage:
# scenarios <- list(
#   "Status Quo" = 1.0,
#   "Reduction 25%" = 0.75,
#   "Reduction 50%" = 0.5,
#   "Closure" = 0.0
# )
# comparison <- compare_scenarios(model, rpath_params, scenarios, years = 50)

# =============================================================================
# BALANCED-MODEL DIAGNOSTICS
# =============================================================================
# Both helpers take the BALANCED model returned by run_ecopath_balance(), not
# the Rpath params object. The params object comes from create.rpath.params()
# and is input-side: it carries uppercase $Type and has no $TL. Trophic level
# only exists after balancing, where the column set is $TL with lowercase
# $type. Reading TL off params$model yields NULL, so mean() returned NA and
# max() returned -Inf.
#
# run_ecopath_balance() returns the class-"Rpath" LIST that Rpath::rpath()
# produces, not a data.frame. .as_balanced_frame() flattens it so both helpers
# accept what the server actually stores in rpath_values$ecopath_model.
# Rpath type codes: 0 consumer, 1 producer, 2 detritus, 3 fleet. "Living"
# means type < 2; detritus is reported separately.

#' Flatten a balanced model into a per-group data frame
#'
#' @param model A class-"Rpath" list from Rpath::rpath() / run_ecopath_balance(),
#'   or an already-flat data frame.
#' @param scope Caller label used in warnings.
#' @return data.frame(Group, type, TL, Biomass, PB, QB, EE) for an Rpath
#'   object, the input unchanged for a data frame, or NULL (with a warning).
#' @keywords internal
.as_balanced_frame <- function(model, scope) {
  if (is.null(model)) {
    warning(sprintf("[%s] no model supplied", scope), call. = FALSE)
    return(NULL)
  }
  if (is.data.frame(model)) {
    return(model)
  }
  if (!inherits(model, "Rpath")) {
    warning(sprintf("[%s] unsupported model object of class '%s'", scope,
                    paste(class(model), collapse = "/")), call. = FALSE)
    return(NULL)
  }

  # Group, not NUM_GROUPS, fixes the length: every per-group vector in an
  # Rpath object (fleets included) has one entry per Group.
  n <- length(model$Group)
  frame <- data.frame(Group = as.character(model$Group), stringsAsFactors = FALSE)
  for (col in c("type", "TL", "Biomass", "PB", "QB", "EE")) {
    v <- model[[col]]
    if (is.null(v)) {
      # type and TL stay absent so .require_balanced_model() names them;
      # the optional rates become NA.
      if (col %in% c("type", "TL")) next
      v <- rep(NA_real_, n)
    }
    if (length(v) != n) {
      warning(sprintf("[%s] Rpath object has %d groups but %d '%s' values",
                      scope, n, length(v), col), call. = FALSE)
      return(NULL)
    }
    frame[[col]] <- as.numeric(unname(v))
  }
  frame
}

#' Require a balanced model that actually carries trophic levels
#'
#' @param model Balanced model: class-"Rpath" list or data frame.
#' @param scope Caller label used in the warning.
#' @return The model as a data frame when usable; NULL (with a warning)
#'   otherwise.
#' @keywords internal
.require_balanced_model <- function(model, scope) {
  model <- .as_balanced_frame(model, scope)
  if (is.null(model)) {
    return(NULL)
  }
  if (nrow(model) == 0) {
    warning(sprintf("[%s] no model supplied", scope), call. = FALSE)
    return(NULL)
  }
  if (!"TL" %in% names(model)) {
    msg <- paste0(
      "[%s] model has no TL column - this looks like the Rpath params ",
      "object rather than the balanced model from run_ecopath_balance()"
    )
    warning(sprintf(msg, scope), call. = FALSE)
    return(NULL)
  }
  if (!"type" %in% names(model)) {
    warning(sprintf("[%s] model has no lowercase 'type' column", scope),
            call. = FALSE)
    return(NULL)
  }
  model
}

#' Summary diagnostics for a balanced Ecopath model
#'
#' @param model Balanced model from run_ecopath_balance() (class "Rpath") or a
#'   data frame with Group, type, TL, Biomass, PB.
#' @return Named list of metrics, or NULL (with a warning) if `model` is not a
#'   balanced model. Living groups are type < 2; detritus (type 2) is counted
#'   in n_detritus only; fleets (type 3) are ignored.
#' @export
calculate_ecopath_diagnostics <- function(model) {
  model <- .require_balanced_model(model, "diagnostics")
  if (is.null(model)) {
    return(NULL)
  }

  living <- which(model$type < 2)
  producers <- which(model$type == 1)

  list(
    total_biomass = sum(model$Biomass[living], na.rm = TRUE),
    mean_trophic_level = mean(model$TL[living], na.rm = TRUE),
    primary_production = sum(model$Biomass[producers] * model$PB[producers],
                             na.rm = TRUE),
    n_groups = length(living),
    n_producers = length(producers),
    n_consumers = sum(model$type == 0, na.rm = TRUE),
    n_detritus = sum(model$type == 2, na.rm = TRUE)
  )
}

#' Biomass aggregated into half-unit trophic level bins
#'
#' @param model Balanced model from run_ecopath_balance() (class "Rpath") or a
#'   data frame with Group, type, TL, Biomass.
#' @return Named numeric vector of biomass per TL bin for the living groups
#'   (type < 2), lowest bin first, or NULL (with a warning) if `model` is not
#'   a balanced model.
#' @export
trophic_pyramid_bins <- function(model) {
  model <- .require_balanced_model(model, "trophic pyramid")
  if (is.null(model)) {
    return(NULL)
  }

  living <- model[which(model$type < 2), , drop = FALSE]
  tl <- living$TL
  if (length(tl) == 0 || all(is.na(tl))) {
    warning("[trophic pyramid] no non-NA trophic levels", call. = FALSE)
    return(NULL)
  }

  # ceiling(max(TL)) can equal the lower bound (every group at TL 1), which
  # makes seq() a single point and cut() unusable. Always leave one full bin.
  upper <- max(ceiling(max(tl, na.rm = TRUE)), 1.5)
  breaks <- seq(1, upper, by = 0.5)

  # include.lowest keeps the primary producers sitting at exactly TL 1.0 -
  # the base of the pyramid - which cut()'s right-closed default discarded.
  bins <- cut(tl, breaks = breaks, include.lowest = TRUE)
  tapply(living$Biomass, bins, sum, na.rm = TRUE)
}
