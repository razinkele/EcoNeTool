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
  #' @return Rsim.scenario object. Rpath needs at least two year labels, so a
  #'   one-year scenario is built with two; attr "econetool_years" holds the
  #'   requested length and run_ecosim_simulation() runs only those years.
  #'   Net migration folded into BioAcc by the converter is applied as
  #'   ForcedMigrate (see apply_net_migration()), and the RK4 step is set for
  #'   stability (see apply_rk4_steps()).
  #' @export
  check_rpath_installed()
  years <- as.integer(years)
  if (length(years) != 1 || is.na(years) || years < 1) stop("years must be a positive whole number")
  scen <- Rpath::rsim.scenario(rpath_model, rpath_params, years = seq_len(max(years, 2L)))
  scen <- apply_net_migration(scen, rpath_model, rpath_params)
  scen <- apply_rk4_steps(scen)
  attr(scen, "econetool_years") <- years
  scen
}

apply_net_migration <- function(scen, rpath_model, rpath_params) {
  #' Net migration as Rsim migration forcing
  #'
  #' The converter folds EwE's net migration (Emigration - Immigration) into
  #' BioAcc so Ecopath's EE matches EwE. BioAcc does not enter Ecosim, so the
  #' flux is added back here as ForcedMigrate = NetMigration / B (per year,
  #' every month), with B from the balanced model (it may be estimated). Rsim
  #' migration is proportional to biomass, unlike EwE's constant-flux
  #' immigration, so the two agree at t0 and differ slightly as biomass moves
  #' (Coastal example, 100 years: within 0.1% of EwE once the RK4 step is
  #' stable, see apply_rk4_steps()).
  #' @keywords internal
  net <- rpath_params$econetool_extras$NetMigration
  if (is.null(net) || !any(net != 0, na.rm = TRUE)) return(scen)
  groups <- rpath_params$econetool_extras$Group
  b <- rpath_model$Biomass[match(groups, rpath_model$Group)]
  moving <- !is.na(net) & net != 0
  use <- moving & !is.na(b) & b > 0 & groups %in% colnames(scen$forcing$ForcedMigrate)
  for (i in which(use)) scen$forcing$ForcedMigrate[, groups[i]] <- net[i] / b[i]
  attr(scen, "econetool_migration") <- groups[use]
  attr(scen, "econetool_migration_skipped") <- groups[moving & !use]  # no balanced biomass
  scen
}

ecosim_stable_steps <- function(scen, safety = 1.5, min_steps = 4L, max_steps = 256L) {
  #' RK4 sub-steps per month that keep an Rsim run numerically stable
  #'
  #' Rpath's RK4 takes params$RK4_STEPS fixed steps per month (default 4,
  #' h = 1/48 yr). RK4 is unstable once |lambda| * h > ~2.78, where lambda is
  #' an eigenvalue of the system's Jacobian, and a stiff model then explodes to
  #' Rpath's biomass clamp while crash_year stays -1. Imported EwE models are
  #' often stiff (Coastal example: spectral radius 339/yr, needs > 10 steps;
  #' LT2022: 2766/yr, needs > 83), and those runs were the "Ecosim drift": with
  #' enough steps Rpath reproduces EwE's own Ecosim (Coastal: within 0.08% over
  #' 100 years; LT2022: median group within 1%).
  #'
  #' The spectral radius is estimated from a finite-difference Jacobian of
  #' Rpath's derivative at the start state (one derivative call per group), and
  #' the step count is the next power of two at or above
  #' safety * radius / (12 * 2.78), within [min_steps, max_steps].
  #'
  #' @param scen Rsim.scenario.
  #' @param safety Margin over the stability limit.
  #' @param min_steps,max_steps Bounds on the result.
  #' @return list(steps, radius, capped); steps = min_steps if the Jacobian
  #'   cannot be computed (radius NA).
  #' @keywords internal
  pr <- scen$params
  st <- scen$start_state
  idx <- seq_len(pr$NUM_LIVING + pr$NUM_DEAD) + 1L  # R index 1 is "Outside"
  deriv <- function(state) {
    Rpath:::deriv_vector(pr, state, scen$forcing, scen$fishing, scen$stanzas, 1L, 0L, 0)$DerivT[idx]
  }
  radius <- tryCatch({
    f0 <- deriv(st)
    jac <- matrix(0, length(idx), length(idx))
    for (j in seq_along(idx)) {
      s <- st
      h <- max(abs(s$Biomass[idx[j]]), 1e-12) * 1e-6
      s$Biomass[idx[j]] <- s$Biomass[idx[j]] + h
      jac[, j] <- (deriv(s) - f0) / h
    }
    if (!all(is.finite(jac))) stop("non-finite Jacobian")
    max(Mod(eigen(jac, only.values = TRUE)$values))
  }, error = function(e) {
    warning(sprintf("[ecosim] RK4 step estimate failed, using %d steps per month: %s", min_steps,
                    conditionMessage(e)), call. = FALSE)
    NA_real_
  })
  if (is.na(radius)) return(list(steps = as.integer(min_steps), radius = NA_real_, capped = FALSE))
  need <- safety * radius / (12 * 2.78)
  steps <- 2L^as.integer(ceiling(log2(max(need, 1))))
  list(steps = as.integer(min(max(steps, min_steps), max_steps)), radius = radius, capped = steps > max_steps)
}

apply_rk4_steps <- function(scen) {
  #' Set params$RK4_STEPS from ecosim_stable_steps()
  #'
  #' Call after every change that alters the dynamics (migration forcing,
  #' vulnerabilities, FtimeAdj). Stores the estimate in attr
  #' "econetool_rk4_steps". AB integration ignores RK4_STEPS.
  #' @keywords internal
  est <- ecosim_stable_steps(scen)
  scen$params$RK4_STEPS <- est$steps
  attr(scen, "econetool_rk4_steps") <- est
  scen
}

ecosim_diverged <- function(out, scen) {
  #' First year in which a group reached Rpath's upper biomass clamp
  #'
  #' Rpath clamps biomass at B_BaseRef * 1e15 instead of stopping, and
  #' crash_year stays -1, so a numerically exploded run looks complete. A
  #' group 1e12 times its base biomass can only be such an explosion.
  #' @return list(year, groups), or NULL when no group diverged.
  #' @keywords internal
  b <- out$out_Biomass
  if (is.null(b) || nrow(b) == 0) return(NULL)
  ref <- scen$params$B_BaseRef[colnames(b)]
  over <- sweep(b, 2, ref * 1e12, ">=")
  over[, is.na(ref) | ref <= 0] <- FALSE  # Outside and gear columns have no base biomass
  over[is.na(over)] <- FALSE
  hit <- which(rowSums(over) > 0)
  if (length(hit) == 0) return(NULL)
  list(year = ceiling(hit[1] / 12), groups = colnames(b)[colSums(over) > 0])
}

run_ecosim_simulation <- function(rsim_scenario, method = c("RK4", "AB"), years = NULL) {
  #' Run an Ecosim simulation
  #'
  #' @param rsim_scenario Rsim.scenario from setup_ecosim_scenario().
  #' @param method Integration method, "RK4" or "AB".
  #' @param years Years to run; defaults to the length the scenario was set up for.
  #' @return Rsim.output object. Stops if the integration stopped early
  #'   (Rpath returns a partial output with crash_year set instead of erroring).
  #' @export
  check_rpath_installed()
  method <- match.arg(method)
  if (is.null(years)) {
    n <- attr(rsim_scenario, "econetool_years")
    years <- if (is.null(n)) rownames(rsim_scenario$fishing$ForcedFRate) else seq_len(n)
  }
  out <- Rpath::rsim.run(rsim_scenario, method = method, years = as.numeric(years))
  if (isTRUE(out$crash_year > 0)) {
    stop(sprintf("Ecosim stopped early: the integration failed in year %s, so the results are incomplete",
                 out$crash_year))
  }
  div <- ecosim_diverged(out, rsim_scenario)
  if (!is.null(div)) {
    hint <- if (method == "AB") " Use RK4 integration, which takes enough steps for this model." else ""
    stop(sprintf(paste("Ecosim diverged: %s exploded to Rpath's biomass limit in year %s, so the integration is",
                       "numerically unstable and the results are meaningless.%s"),
                 paste(head(div$groups, 3), collapse = ", "), div$year, hint))
  }
  out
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
  #' recorded as NA with balanced = FALSE (and a warning). A step that solves
  #' but pushes a living group's EE above 1 when it was not above 1 at the
  #' baseline is flagged in `infeasible`: Rpath returns such a solution without
  #' an error, but it is not mass-balanced. Groups already above 1 at the
  #' baseline (e.g. sustained by immigration) do not flag a step.
  #'
  #' @param rpath_params Rpath.params the model was balanced from.
  #' @param group Group name.
  #' @param parameter "Biomass" (or "B"), "PB" or "QB".
  #' @param range_pct Half-width of the grid, in percent.
  #' @param steps Number of grid points.
  #' @return list(param_values, total_biomass, balanced, infeasible, baseline_value, group, parameter)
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

  living_ee <- function(m) {
    ee <- m$EE[m$type < 2]
    names(ee) <- m$Group[m$type < 2]
    ee
  }
  base_model <- suppressMessages(Rpath::rpath(rpath_params))
  base_over <- names(which(living_ee(base_model) > 1 + 1e-9))

  grid <- seq(-range_pct, range_pct, length.out = steps) / 100
  values <- baseline * (1 + grid)
  total <- rep(NA_real_, steps)
  balanced <- rep(FALSE, steps)
  infeasible <- rep(FALSE, steps)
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
    balanced[k] <- TRUE  # rpath() solved
    over <- names(which(living_ee(m) > 1 + 1e-9))
    infeasible[k] <- length(setdiff(over, base_over)) > 0
  }

  list(param_values = values, total_biomass = total, balanced = balanced, infeasible = infeasible,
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
  #' @return list(baseline, scenario, scenario_setup, fleet, effort_multiplier, years);
  #'   scenario_setup is the Rsim.scenario with the changed effort.
  #' @export
  check_rpath_installed()
  # Real fleets only: not living groups, "Outside" (a ForcedEffort column) or DummyFleet
  if (length(fleet_name) != 1 || !fleet_name %in% rpath_fishing_fleets(rpath_params)) {
    stop("Unknown fishing fleet '", paste(fleet_name, collapse = ", "), "'")
  }
  base <- setup_ecosim_scenario(rpath_model, rpath_params, years = years)
  scen <- Rpath::adjust.fishing(base, "ForcedEffort", group = fleet_name,
                                sim.year = seq_len(nrow(base$fishing$ForcedFRate)), value = effort_multiplier)
  list(
    baseline = run_ecosim_simulation(base),
    scenario = run_ecosim_simulation(scen),
    scenario_setup = scen,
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

  # adjust.scenario() treats the group name "all" as a wildcard, so a group
  # literally named "all" cannot be targeted and is reported instead.
  usable_group <- function(nm) !is.na(nm) & nm %in% spname & nm != "all"
  is_value <- function(v) is.finite(v) & v > -9000  # NA and EwE's -9999 sentinel are "not set"
  link_prey <- spname[scenario$params$PreyFrom + 1]
  link_pred <- spname[scenario$params$PreyTo + 1]

  forcing <- for_scenario(ecosim_data$scenario_forcing)
  if (!is.null(forcing) && nrow(forcing) > 0) {
    pred <- name_of_scenario_id(forcing$PredID)
    prey <- name_of_scenario_id(forcing$PreyID)
    n_ok <- 0
    for (i in seq_len(nrow(forcing))) {
      v <- suppressWarnings(as.numeric(forcing$vulnerability[i]))
      if (!is_value(v)) next
      label <- sprintf("vulnerability %s -> %s", forcing$PreyID[i], forcing$PredID[i])
      if (!usable_group(pred[i]) || !usable_group(prey[i])) {
        not_applied <- c(not_applied, paste0(label, ": group not found in the model"))
        next
      }
      if (!any(link_prey == prey[i] & link_pred == pred[i])) {
        not_applied <- c(not_applied, sprintf("%s: %s does not eat %s in the model", label, pred[i], prey[i]))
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
    set_value <- is_value(fta)
    use <- set_value & usable_group(nm)
    for (i in which(use)) {
      scenario <- Rpath::adjust.scenario(scenario, "FtimeAdj", group = nm[i], value = fta[i])
    }
    if (any(use)) applied <- c(applied, sprintf("FtimeAdj (%d groups)", sum(use)))
    for (i in which(set_value & !use)) {
      not_applied <- c(not_applied, sprintf("FtimeAdjust for EcopathGroupID %s: group not found in the model",
                                            groups$EcopathGroupID[i]))
    }
  }

  # CmCo is EwE's QBmax/QBo (handling time), Rpath's DD (default 1000), set per predator.
  if (!is.null(groups) && "CmCo" %in% names(groups)) {
    dd <- suppressWarnings(as.numeric(groups$CmCo))
    nm <- name_of_ecopath_id(groups$EcopathGroupID)
    use <- is_value(dd) & dd > 1 & usable_group(nm) & nm %in% link_pred
    for (i in which(use)) {
      scenario <- Rpath::adjust.scenario(scenario, "DD", group = "all", groupto = nm[i], value = dd[i])
    }
    if (any(use)) applied <- c(applied, sprintf("handling time QBmax/QBo (%d predators)", sum(use)))
  }

  # Pbmaxs is EwE's maximum relative P/B of a producer: P/B = Pbmax PBo / (1 + (Pbmax - 1) B/Bo).
  # Rpath grows producers on their Outside link with the same factor VV / (VV - 1 + B/Bo),
  # so Pbmaxs is that link's VV (both default to 2).
  if (!is.null(groups) && "Pbmaxs" %in% names(groups)) {
    pbm <- suppressWarnings(as.numeric(groups$Pbmaxs))
    nm <- name_of_ecopath_id(groups$EcopathGroupID)
    n_pp <- 0
    for (i in which(is_value(pbm) & pbm > 1 & usable_group(nm))) {
      link <- which(link_prey == "Outside" & link_pred == nm[i])
      if (length(link) == 0) next  # not a producer
      scenario$params$VV[link] <- pbm[i]  # link_prey/link_pred share the link vectors' indexing
      n_pp <- n_pp + 1
    }
    if (n_pp > 0) applied <- c(applied, sprintf("maximum relative P/B (%d producers)", n_pp))
  }

  # Group settings Rpath fixes at one value: list the groups that differ from it.
  implicit <- list(
    FtimeMax = list(rpath = 2, what = "maximum relative feeding time"),
    SwitchPower = list(rpath = 0, what = "prey switching power"),
    MoPred = list(rpath = 0, what = "share of other mortality that follows feeding time"),
    RiskTime = list(rpath = 0, what = "predator effect on feeding time"),
    QmQo = list(rpath = 1, what = "density-dependent catchability Qmax/Qo")
  )
  for (field in intersect(names(implicit), names(groups))) {
    v <- suppressWarnings(as.numeric(groups[[field]]))
    off <- is_value(v) & abs(v - implicit[[field]]$rpath) > 1e-9
    if (!any(off)) next
    nm <- name_of_ecopath_id(groups$EcopathGroupID[off])
    nm[is.na(nm)] <- paste("EcopathGroupID", groups$EcopathGroupID[off][is.na(nm)])
    shown <- paste(head(sprintf("%s %s", nm, format(v[off], digits = 3, trim = TRUE)), 5), collapse = ", ")
    not_applied <- c(not_applied, sprintf("%s (%s) for %d group(s): %s%s; Rpath always uses %s", field,
                                          implicit[[field]]$what, sum(off), shown,
                                          if (sum(off) > 5) ", ..." else "", implicit[[field]]$rpath))
  }

  info <- for_scenario(ecosim_data$scenarios)
  fleets <- for_scenario(ecosim_data$scenario_fleets)
  unmapped <- list(
    StepSize = info$StepSize, SystemRecovery = info$SystemRecovery,
    RecruitmentCV = groups$RecruitmentCV,
    RStockRatio = groups$RStockRatio,
    MaxEffort = fleets$MaxEffort, QuotaType = fleets$QuotaType, Epower = fleets$Epower
  )
  for (field in names(unmapped)) {
    if (present(unmapped[[field]])) not_applied <- c(not_applied, paste0(field, ": no Rpath equivalent"))
  }

  # Vulnerabilities and FtimeAdj change the dynamics: re-estimate the RK4 step.
  scenario <- apply_rk4_steps(scenario)
  list(scenario = scenario, applied = applied, not_applied = not_applied)
}
