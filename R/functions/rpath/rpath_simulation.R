# ==============================================================================
# RPATH ECOSIM SIMULATION AND ANALYSIS
# ==============================================================================
# Dynamic ecosystem simulations, MTI analysis, sensitivity testing, and
# management scenario evaluation using Rpath/Ecosim
#
# Features:
#   - Mixed Trophic Impact (MTI) analysis
#   - Ecosim temporal dynamics simulation
#   - Parameter sensitivity analysis
#   - Fishing scenario evaluation
#   - Results extraction and visualization
#   - Ecosim scenario integration with imported data
#
# ==============================================================================

# ==============================================================================
# MIXED TROPHIC IMPACT (MTI) ANALYSIS
# ==============================================================================

calculate_rpath_mti <- function(rpath_params, rpath_model) {
  #' Calculate Mixed Trophic Impacts using Rpath
  #'
  #' Analyzes how changes in one group affect all other groups
  #' through direct and indirect trophic interactions
  #'
  #' @param rpath_params Rpath.params object from convert_ecopath_to_rpath()
  #' @param rpath_model Balanced Rpath model from run_ecopath_balance()
  #' @return MTI matrix (rows: impacted, columns: impacting)
  #' @export

  check_rpath_installed()

  message("Calculating Mixed Trophic Impacts (MTI)...")

  tryCatch({
    # Calculate MTI using Rpath
    # Rpath::MTI requires both params and the balanced model
    mti <- Rpath::MTI(Rpath.params = rpath_params, Rpath = rpath_model)

    message("✓ MTI matrix calculated")
    message("  → Dimensions: ", nrow(mti), " × ", ncol(mti))

    # Find strongest impacts
    mti_values <- as.vector(mti)
    mti_values <- mti_values[!is.na(mti_values) & mti_values != 0]

    message("  → Positive impacts: ", sum(mti_values > 0))
    message("  → Negative impacts: ", sum(mti_values < 0))
    message("  → Max positive: ", round(max(mti_values), 3))
    message("  → Max negative: ", round(min(mti_values), 3))

    return(mti)

  }, error = function(e) {
    stop("Error calculating MTI: ", e$message)
  })
}

# ==============================================================================
# ECOSIM SIMULATION: SETUP AND RUN
# ==============================================================================
# Every dynamic run uses the balanced model AND the params it was balanced
# from (rsim.scenario reads the params for stanzas). Errors propagate: the
# server reports them, so nothing here swallows a failure into NULL (E2).

setup_ecosim_scenario <- function(rpath_model, rpath_params, years = 50) {
  #' Set up an Ecosim scenario
  #'
  #' @param rpath_model Balanced Rpath model (Rpath::rpath()).
  #' @param rpath_params The Rpath.params the model was balanced from.
  #' @param years Number of years to simulate.
  #' @return Rsim.scenario object.
  #' @export
  check_rpath_installed()
  Rpath::rsim.scenario(rpath_model, rpath_params, years = seq_len(years))
}

run_ecosim_simulation <- function(rsim_scenario, method = c("RK4", "AB"), years = NULL) {
  #' Run an Ecosim simulation
  #'
  #' @param rsim_scenario Rsim.scenario from setup_ecosim_scenario().
  #' @param method Integration method, "RK4" or "AB".
  #' @param years Years to run; defaults to every year of the scenario.
  #' @return Rsim.output object.
  #' @export
  check_rpath_installed()
  method <- match.arg(method)
  if (is.null(years)) years <- rownames(rsim_scenario$fishing$ForcedFRate)
  Rpath::rsim.run(rsim_scenario, method = method, years = as.numeric(years))
}

# ==============================================================================
# SENSITIVITY ANALYSIS (one-at-a-time Ecopath re-balance)
# ==============================================================================

run_sensitivity_analysis <- function(rpath_params, group, parameter = c("Biomass", "PB", "QB"),
                                     range_pct = 20, steps = 10) {
  #' One-at-a-time sensitivity of total living biomass to one parameter
  #'
  #' Scales one entered parameter of one group over
  #' seq(-range_pct, range_pct, length.out = steps) percent and re-balances
  #' with Rpath::rpath() at each step. A step whose rpath() call fails is
  #' recorded as NA with balanced = FALSE (and a warning).
  #'
  #' @param rpath_params Rpath.params the model was balanced from.
  #' @param group Group name.
  #' @param parameter "Biomass" (or "B"), "PB" or "QB".
  #' @param range_pct Half-width of the grid, in percent.
  #' @param steps Number of grid points.
  #' @return list(param_values, total_biomass, balanced, baseline_value, group, parameter)
  #' @export
  check_rpath_installed()
  codes <- c(B = "Biomass", Biomass = "Biomass", PB = "PB", QB = "QB")
  param <- unname(codes[parameter[1]])
  if (is.na(param)) stop("Unknown sensitivity parameter: ", parameter[1])
  row <- which(rpath_params$model$Group == group)
  if (length(row) != 1) stop("Group '", group, "' not found in the model")
  baseline <- rpath_params$model[[param]][row]
  if (is.na(baseline)) {
    stop(param, " for ", group, " is estimated by Ecopath; choose an entered parameter")
  }

  grid <- seq(-range_pct, range_pct, length.out = steps) / 100
  values <- baseline * (1 + grid)
  total <- rep(NA_real_, steps)
  balanced <- rep(FALSE, steps)
  for (k in seq_len(steps)) {
    p <- data.table::copy(rpath_params)
    data.table::set(p$model, i = row, j = param, value = values[k])
    m <- tryCatch(
      suppressMessages(Rpath::rpath(p)),
      error = function(e) {
        warning(sprintf("[rpath] sensitivity step %s = %.4g failed: %s",
                        param, values[k], conditionMessage(e)), call. = FALSE)
        NULL
      }
    )
    if (is.null(m)) next
    total[k] <- sum(m$Biomass[m$type < 2], na.rm = TRUE)
    balanced[k] <- TRUE  # rpath() solved; EE > 1 is reported by the diagnostics, not here
  }

  list(param_values = values, total_biomass = total, balanced = balanced,
       baseline_value = baseline, group = group, parameter = param)
}

# ==============================================================================
# MANAGEMENT SCENARIO EVALUATION
# ==============================================================================

evaluate_fishing_scenario <- function(rpath_model, rpath_params, fleet_name,
                                      effort_multiplier = 1, years = 50) {
  #' Compare a run with one fleet's effort scaled against a baseline run
  #'
  #' @param rpath_model Balanced Rpath model.
  #' @param rpath_params Rpath.params it was balanced from.
  #' @param fleet_name Fleet (Type 3 group) whose effort is changed.
  #' @param effort_multiplier Effort relative to the baseline (1 = unchanged).
  #' @param years Simulation length in years.
  #' @return list(baseline, scenario, fleet, effort_multiplier, years)
  #' @export
  check_rpath_installed()
  base <- setup_ecosim_scenario(rpath_model, rpath_params, years = years)
  if (!fleet_name %in% base$params$spname || identical(fleet_name, "DummyFleet")) {
    stop("Unknown fishing fleet '", fleet_name, "'")
  }
  scen <- Rpath::adjust.fishing(base, "ForcedEffort", group = fleet_name,
                                sim.year = seq_len(years), value = effort_multiplier)
  list(
    baseline = run_ecosim_simulation(base),
    scenario = run_ecosim_simulation(scen),
    fleet = fleet_name,
    effort_multiplier = effort_multiplier,
    years = years
  )
}

# ==============================================================================
# RESULTS EXTRACTION AND VISUALIZATION
# ==============================================================================

ecosim_long <- function(rsim_output, type = c("biomass", "catch")) {
  #' Annual Ecosim output as a long data.frame(year, group, value)
  #' @keywords internal
  type <- match.arg(type)
  mat <- if (type == "biomass") rsim_output$annual_Biomass else rsim_output$annual_Catch
  mat <- mat[, colnames(mat) != "Outside", drop = FALSE]
  data.frame(
    year = rep(as.numeric(rownames(mat)), times = ncol(mat)),
    group = rep(colnames(mat), each = nrow(mat)),
    value = as.vector(mat),
    stringsAsFactors = FALSE
  )
}

extract_ecosim_biomass <- function(rsim_results, group_name = NULL) {
  #' Annual biomass (year, group, value), optionally for some groups
  #' @export
  d <- ecosim_long(rsim_results, "biomass")
  if (!is.null(group_name)) d <- d[d$group %in% group_name, ]
  d
}

extract_ecosim_catch <- function(rsim_results, group_name = NULL) {
  #' Annual catch (year, group, value), optionally for some groups
  #' @export
  d <- ecosim_long(rsim_results, "catch")
  if (!is.null(group_name)) d <- d[d$group %in% group_name, ]
  d
}

plot_ecosim_results <- function(rsim_results, groups = NULL, type = c("biomass", "catch", "relative"),
                                baseline = NULL, show_legend = TRUE) {
  #' Plot annual Ecosim biomass, catch or relative biomass
  #'
  #' @param rsim_results Rsim.output.
  #' @param groups Groups to plot (NULL = all).
  #' @param type "biomass", "catch" or "relative". Relative biomass is divided
  #'   by `baseline` when given, otherwise by each group's first year.
  #' @param baseline Optional Rsim.output to compare against.
  #' @param show_legend Show the legend.
  #' @return ggplot object.
  #' @export
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Package 'ggplot2' required for plotting")
  type <- match.arg(type)

  if (type == "relative") {
    d <- ecosim_long(rsim_results, "biomass")
    ref <- if (!is.null(baseline)) {
      ecosim_long(baseline, "biomass")
    } else {
      first <- d[d$year == min(d$year), c("group", "value")]
      merge(d[, c("year", "group")], first, by = "group")
    }
    names(ref)[names(ref) == "value"] <- "ref"
    d <- merge(d, ref[, c("year", "group", "ref")], by = c("year", "group"))
    d$value <- ifelse(d$ref > 0, d$value / d$ref, NA_real_)
    y_lab <- if (is.null(baseline)) "Biomass relative to year 1" else "Biomass relative to baseline"
  } else {
    d <- ecosim_long(rsim_results, type)
    y_lab <- paste(tools::toTitleCase(type), "(t/km²)")
  }
  if (!is.null(groups)) d <- d[d$group %in% groups, ]

  ggplot2::ggplot(d, ggplot2::aes(x = .data$year, y = .data$value, color = .data$group)) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::labs(title = paste("Ecosim", tools::toTitleCase(type), "Dynamics"),
                  x = "Year", y = y_lab, color = "Group") +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = if (isTRUE(show_legend)) "right" else "none")
}

# ==============================================================================
# ECOSIM SCENARIO INTEGRATION
# ==============================================================================

setup_ecosim_scenario_with_data <- function(rpath_model, rpath_params, ecosim_data, scenario_id,
                                            years = 50, group_data = NULL) {
  #' Ecosim scenario with an imported EwE Ecosim scenario applied
  #'
  #' Every imported field is either applied with Rpath::adjust.scenario() or
  #' listed in `not_applied`; nothing is reported as applied unless it was.
  #'
  #' @param rpath_model Balanced Rpath model.
  #' @param rpath_params Rpath.params it was balanced from.
  #' @param ecosim_data Imported Ecosim tables (scenarios, scenario_groups,
  #'   scenario_forcing, scenario_fleets).
  #' @param scenario_id ScenarioID to apply.
  #' @param years Simulation length in years (the user's choice; TotalTime is not used).
  #' @param group_data EcopathGroup (GroupID, GroupName), to map EcopathGroupID to names.
  #' @return list(scenario, applied, not_applied)
  #' @export
  check_rpath_installed()
  if (is.null(ecosim_data) || is.null(ecosim_data$scenarios)) {
    stop("ecosim_data must contain scenario information")
  }
  if (!scenario_id %in% ecosim_data$scenarios$ScenarioID) {
    stop("Scenario ID ", scenario_id, " not found in ecosim_data")
  }

  scenario <- setup_ecosim_scenario(rpath_model, rpath_params, years = years)
  spname <- scenario$params$spname
  applied <- character()
  not_applied <- character()
  present <- function(x) {
    v <- suppressWarnings(as.numeric(x))
    length(v) > 0 && any(!is.na(v) & v > -9000)
  }
  for_scenario <- function(tbl) {
    if (is.null(tbl) || nrow(tbl) == 0) return(NULL)
    tbl[tbl$ScenarioID == scenario_id, , drop = FALSE]
  }

  groups <- for_scenario(ecosim_data$scenario_groups)
  # Scenario GroupID -> EcopathGroupID -> GroupName
  name_of_ecopath_id <- function(id) {
    if (is.null(group_data)) return(rep(NA_character_, length(id)))
    trimws(group_data$GroupName[match(id, group_data$GroupID)])
  }
  name_of_scenario_id <- function(id) {
    if (is.null(groups) || !"GroupID" %in% names(groups)) return(rep(NA_character_, length(id)))
    name_of_ecopath_id(groups$EcopathGroupID[match(id, groups$GroupID)])
  }

  forcing <- for_scenario(ecosim_data$scenario_forcing)
  if (!is.null(forcing) && nrow(forcing) > 0) {
    pred <- name_of_scenario_id(forcing$PredID)
    prey <- name_of_scenario_id(forcing$PreyID)
    n_ok <- 0
    for (i in seq_len(nrow(forcing))) {
      v <- suppressWarnings(as.numeric(forcing$vulnerability[i]))
      if (is.na(pred[i]) || is.na(prey[i]) || !pred[i] %in% spname || !prey[i] %in% spname || is.na(v)) {
        not_applied <- c(not_applied, sprintf("vulnerability %s -> %s: link not found in the model",
                                              forcing$PreyID[i], forcing$PredID[i]))
        next
      }
      scenario <- Rpath::adjust.scenario(scenario, "VV", group = prey[i], groupto = pred[i], value = v)
      n_ok <- n_ok + 1
    }
    if (n_ok > 0) applied <- c(applied, sprintf("vulnerability (%d links)", n_ok))
  }

  if (!is.null(groups) && "FtimeAdjust" %in% names(groups)) {
    fta <- suppressWarnings(as.numeric(groups$FtimeAdjust))
    nm <- name_of_ecopath_id(groups$EcopathGroupID)
    use <- !is.na(fta) & fta > -9000 & !is.na(nm) & nm %in% spname
    for (i in which(use)) {
      scenario <- Rpath::adjust.scenario(scenario, "FtimeAdj", group = nm[i], value = fta[i])
    }
    if (any(use)) applied <- c(applied, sprintf("FtimeAdj (%d groups)", sum(use)))
  }

  info <- for_scenario(ecosim_data$scenarios)
  fleets <- for_scenario(ecosim_data$scenario_fleets)
  unmapped <- list(
    StepSize = info$StepSize, SystemRecovery = info$SystemRecovery,
    Pbmaxs = groups$Pbmaxs, FtimeMax = groups$FtimeMax, RecruitmentCV = groups$RecruitmentCV,
    RStockRatio = groups$RStockRatio,
    MaxEffort = fleets$MaxEffort, QuotaType = fleets$QuotaType, Epower = fleets$Epower
  )
  for (field in names(unmapped)) {
    if (present(unmapped[[field]])) not_applied <- c(not_applied, paste0(field, ": no Rpath equivalent"))
  }

  list(scenario = scenario, applied = applied, not_applied = not_applied)
}
