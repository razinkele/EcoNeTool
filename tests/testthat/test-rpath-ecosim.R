# =============================================================================
# E2: Ecosim, sensitivity and fishing call signatures (F43, F45, F46)
# =============================================================================
# Every dynamic call used the wrong Rpath signature: rsim.scenario(model,
# model, years = 50) needs the params second and a year vector; rsim.run
# hard-coded RK4 and no years; sensitivity was called with arguments it did
# not accept; the fishing scenario scaled every fleet and reported success on
# a swallowed error. Imported Ecosim scenarios printed "configured" without
# applying anything. Fixture: Rpath's bundled REco model.

source_app_dependencies()
skip_if_not_installed("Rpath")
skip_if_not_installed("data.table")
skip_if_not_installed("ggplot2")
suppressPackageStartupMessages(library(data.table))

local({
  root <- get_app_root()
  source(file.path(root, "R/functions/rpath/rpath_conversion.R"), local = FALSE)
  source(file.path(root, "R/functions/rpath/rpath_simulation.R"), local = FALSE)
})

reco_params <- function() data.table::copy(Rpath::REco.params)
reco_model <- function() suppressMessages(Rpath::rpath(reco_params()))

test_that("setup_ecosim_scenario + run_ecosim_simulation run with the real signatures", {
  s <- setup_ecosim_scenario(reco_model(), reco_params(), years = 5)
  expect_s3_class(s, "Rsim.scenario")
  expect_equal(nrow(s$fishing$ForcedFRate), 5)
  r <- run_ecosim_simulation(s, "AB")
  expect_equal(nrow(r$annual_Biomass), 5)
  expect_error(run_ecosim_simulation(s, "Euler"))

  # One year (the form allows it): Rpath needs two year labels, only year 1 runs
  r1 <- run_ecosim_simulation(setup_ecosim_scenario(reco_model(), reco_params(), years = 1), "AB")
  expect_equal(nrow(r1$annual_Biomass), 1)
  expect_error(setup_ecosim_scenario(reco_model(), reco_params(), years = 0), "positive")
})

test_that("a run that stops early (crash_year > 0) is an error, not a result", {
  s <- setup_ecosim_scenario(reco_model(), reco_params(), years = 5)
  local_mocked_bindings(rsim.run = function(...) list(crash_year = 2, annual_Biomass = matrix(1)),
                        .package = "Rpath")
  expect_error(run_ecosim_simulation(s, "AB"), "failed in year 2")
})

# E5: Rpath's RK4 takes a fixed RK4_STEPS steps per month (default 4). Stiff
# imported models exploded at that step while crash_year stayed -1 (the
# "Ecosim drift"); the step is now chosen from the Jacobian's spectral radius.

test_that("setup picks a power-of-two RK4 step from the Jacobian and stores it", {
  s <- setup_ecosim_scenario(reco_model(), reco_params(), years = 3)
  e <- attr(s, "econetool_rk4_steps")
  expect_true(is.finite(e$radius) && e$radius > 0)
  expect_identical(s$params$RK4_STEPS, e$steps)
  expect_true(e$steps >= 4L && e$steps <= 256L)
  expect_equal(log2(e$steps) %% 1, 0)
  expect_gte(e$steps, 1.5 * e$radius / (12 * 2.78))
  expect_false(e$capped)
})

test_that("a stiffer scenario gets more RK4 steps, and the cap is reported", {
  s <- setup_ecosim_scenario(reco_model(), reco_params(), years = 3)
  base <- ecosim_stable_steps(s)
  s$forcing$ForcedMigrate[, "Seals"] <- 500  # a 500/yr per-capita loss: an eigenvalue near -500
  stiff <- ecosim_stable_steps(s)
  expect_gt(stiff$radius, 400)
  expect_gt(stiff$steps, base$steps)
  expect_gte(stiff$steps, 1.5 * stiff$radius / (12 * 2.78))
  capped <- ecosim_stable_steps(s, max_steps = 4L)
  expect_identical(capped$steps, 4L)
  expect_true(capped$capped)
})

test_that("an imported scenario re-estimates the RK4 step after vulnerabilities change", {
  m <- reco_model()
  p <- reco_params()
  ecosim_data <- list(
    scenarios = data.frame(ScenarioID = 1, ScenarioName = "S"),
    scenario_forcing = data.frame(ScenarioID = 1, PreyID = 1, PredID = 2, vulnerability = 1000)
  )
  group_data <- data.frame(GroupID = seq_along(m$Group), GroupName = m$Group)
  st <- suppressWarnings(setup_ecosim_scenario_with_data(m, p, ecosim_data, 1, years = 3, group_data = group_data))
  expect_identical(st$scenario$params$RK4_STEPS, attr(st$scenario, "econetool_rk4_steps")$steps)
})

test_that("a run that explodes to Rpath's biomass clamp is an error naming the groups", {
  s <- setup_ecosim_scenario(reco_model(), reco_params(), years = 3)
  ref <- s$params$B_BaseRef
  b <- matrix(rep(ref, each = 36), nrow = 36, dimnames = list(NULL, names(ref)))
  b[14:36, "Seals"] <- ref["Seals"] * 1e15
  local_mocked_bindings(rsim.run = function(...) {
    list(crash_year = -1, out_Biomass = b, annual_Biomass = b[c(12, 24, 36), ])
  }, .package = "Rpath")
  expect_error(run_ecosim_simulation(s, "RK4"), "Seals exploded to Rpath's biomass limit in year 2")
  expect_error(run_ecosim_simulation(s, "AB"), "Use RK4")
  b[14:36, "Seals"] <- ref["Seals"] * 1e-15  # collapse to the floor can be real (extinction): not an error
  expect_no_error(run_ecosim_simulation(s, "RK4"))
})

test_that("ecosim_long reshapes annual output without the Outside column", {
  r <- run_ecosim_simulation(setup_ecosim_scenario(reco_model(), reco_params(), years = 3), "AB")
  b <- ecosim_long(r, "biomass")
  expect_identical(names(b), c("year", "group", "value"))
  expect_false("Outside" %in% b$group)
  expect_setequal(unique(b$year), 1:3)
  expect_true(nrow(ecosim_long(r, "catch")) > 0)
  for (type in c("biomass", "catch", "relative")) {
    expect_s3_class(plot_ecosim_results(r, type = type), "ggplot")
  }
  expect_s3_class(plot_ecosim_results(r, groups = c("Seals", "Whales"), show_legend = FALSE), "ggplot")
})

test_that("relative biomass against a baseline is 1 for an identical run", {
  r <- run_ecosim_simulation(setup_ecosim_scenario(reco_model(), reco_params(), years = 3), "AB")
  p <- plot_ecosim_results(r, type = "relative", baseline = r)
  expect_true(all(abs(p$data$value - 1) < 1e-9))
})

test_that("an imported scenario applies vulnerabilities and FtimeAdjust and lists what it cannot", {
  m <- reco_model()
  prm <- reco_params()
  groups <- data.frame(GroupID = 1:3, GroupName = c("Seals", "Foragefish1", "Zooplankton"),
                       stringsAsFactors = FALSE)
  ecosim_data <- list(
    scenarios = data.frame(ScenarioID = 1, ScenarioName = "S1", StepSize = 100, SystemRecovery = 1),
    scenario_groups = data.frame(ScenarioID = 1, EcopathGroupID = 1:4, GroupID = c(46, 47, 48, 49),
                                 FtimeAdjust = c(0.3, -9999, NA, 0.4)),
    # 5 on Foragefish1 -> Seals, then a -9999 sentinel on the same link (ignored),
    # an unknown prey, and a pair that is not a diet link (Zooplankton eats no Seals)
    scenario_forcing = data.frame(ScenarioID = 1, PredID = c(46, 46, 46, 48), PreyID = c(47, 47, 99, 46),
                                  vulnerability = c(5, -9999, 3, 2)),
    scenario_fleets = data.frame(ScenarioID = 1, EcopathFleetID = 1, MaxEffort = 4, QuotaType = 0)
  )
  out <- setup_ecosim_scenario_with_data(m, prm, ecosim_data, scenario_id = 1, years = 3,
                                         group_data = groups)
  expect_s3_class(out$scenario, "Rsim.scenario")

  base <- setup_ecosim_scenario(m, prm, years = 3)
  sp <- out$scenario$params
  link <- which(sp$spname[sp$PreyFrom + 1] == "Foragefish1" & sp$spname[sp$PreyTo + 1] == "Seals")
  expect_length(link, 1)
  expect_equal(unname(sp$VV[link]), 5)
  expect_equal(unname(sp$FtimeAdj[sp$spname == "Seals"]), 0.3)
  expect_equal(sp$VV[-link], base$params$VV[-link])  # no other link touched

  expect_true("vulnerability (1 links)" %in% out$applied)
  expect_true(any(grepl("Zooplankton does not eat Seals", out$not_applied, fixed = TRUE)))
  expect_false(any(grepl("-9999", out$not_applied, fixed = TRUE)))
  expect_true(any(grepl("FtimeAdjust for EcopathGroupID 4", out$not_applied, fixed = TRUE)))
  expect_true("FtimeAdj (1 groups)" %in% out$applied)
  expect_true(any(grepl("FtimeAdj", out$applied)))
  expect_true("MaxEffort: no Rpath equivalent" %in% out$not_applied)
  expect_true(any(grepl("99", out$not_applied)))  # unmappable link is reported, not dropped
  expect_false(any(grepl("configured", deparse(setup_ecosim_scenario_with_data), fixed = TRUE)))
})

test_that("an imported scenario maps CmCo and Pbmaxs and lists group settings Rpath fixes", {
  m <- reco_model()
  prm <- reco_params()
  groups <- data.frame(GroupID = 1:3, GroupName = c("Seals", "Phytoplankton", "Foragefish1"),
                       stringsAsFactors = FALSE)
  ecosim_data <- list(
    scenarios = data.frame(ScenarioID = 1, ScenarioName = "S1"),
    scenario_groups = data.frame(ScenarioID = 1, EcopathGroupID = 1:3, GroupID = 1:3,
                                 CmCo = c(50, 1000, -9999), Pbmaxs = c(2, 3, 2), SwitchPower = c(2, 0, 0),
                                 FtimeMax = c(2, 1, 2), MoPred = c(0, 0, 0.5), QmQo = 1, RiskTime = 0)
  )
  out <- setup_ecosim_scenario_with_data(m, prm, ecosim_data, scenario_id = 1, years = 3, group_data = groups)
  base <- setup_ecosim_scenario(m, prm, years = 3)
  sp <- out$scenario$params
  pred <- sp$spname[sp$PreyTo + 1]
  prey <- sp$spname[sp$PreyFrom + 1]

  # CmCo (QBmax/QBo) is Rpath's handling-time DD on each of the predator's links
  expect_true(all(sp$DD[pred == "Seals"] == 50))
  expect_equal(sp$DD[pred != "Seals"], base$params$DD[pred != "Seals"])
  expect_true("handling time QBmax/QBo (2 predators)" %in% out$applied)
  # Pbmaxs (max relative P/B) is the VV of a producer's Outside link; non-producers are skipped
  pp <- which(prey == "Outside" & pred == "Phytoplankton")
  expect_equal(unname(sp$VV[pp]), 3)
  expect_equal(sp$VV[-pp], base$params$VV[-pp])
  expect_true("maximum relative P/B (1 producers)" %in% out$applied)

  # Settings Rpath fixes are listed only for the groups that differ from Rpath's value
  na <- out$not_applied
  expect_true(any(grepl("^SwitchPower .* for 1 group\\(s\\): Seals 2; Rpath always uses 0$", na)))
  expect_true(any(grepl("^FtimeMax .* for 1 group\\(s\\): Phytoplankton 1; Rpath always uses 2$", na)))
  expect_true(any(grepl("^MoPred .* for 1 group\\(s\\): Foragefish1 0.5; Rpath always uses 0$", na)))
  expect_false(any(grepl("QmQo|RiskTime|Pbmaxs|CmCo", na)))
})

test_that("sensitivity re-balances one parameter over a grid centred on the baseline", {
  prm <- reco_params()
  g <- prm$model[Type == 0 & !is.na(QB), Group][1]
  s <- run_sensitivity_analysis(prm, g, "QB", 20, 5)
  base <- prm$model[Group == g, QB]
  expect_length(s$param_values, 5)
  expect_equal(s$baseline_value, base)
  expect_equal(s$param_values[3], base)
  expect_equal(range(s$param_values), base * c(0.8, 1.2))
  expect_length(s$total_biomass, 5)
  expect_type(s$balanced, "logical")
  expect_equal(run_sensitivity_analysis(prm, g, "B", 10, 3)$parameter, "Biomass")

  na_group <- prm$model[Type < 2 & is.na(Biomass), Group][1]
  skip_if(is.na(na_group), "REco has no group with an estimated Biomass")
  expect_error(run_sensitivity_analysis(prm, na_group, "Biomass", 20, 5), "estimated by Ecopath")
})

test_that("sensitivity flags steps that solve with EE > 1 as infeasible", {
  prm <- rpath_mini_params()
  data.table::set(prm$model, i = which(prm$model$Group == "Zoo"), j = "PB", value = 1.1)
  # Fish eats 2 units of Zoo; Zoo produces 2 * 1.1 = 2.2 at the baseline, 1.76 at -20%
  s <- run_sensitivity_analysis(prm, "Zoo", "PB", 20, 5)
  expect_true(all(s$balanced))
  expect_identical(s$infeasible, c(TRUE, TRUE, FALSE, FALSE, FALSE))
})

test_that("a fishing scenario changes only the chosen fleet's effort", {
  fs <- evaluate_fishing_scenario(reco_model(), reco_params(), "Trawlers", 0, 3)
  effort <- fs$scenario_setup$fishing$ForcedEffort
  expect_equal(nrow(effort), 3 * 12)  # monthly
  expect_true(all(effort[, "Trawlers"] == 0))
  expect_true(all(effort[, "Midwater"] == 1))
  expect_true(all(effort[, "Dredgers"] == 1))
  expect_false(isTRUE(all.equal(fs$baseline$annual_Catch, fs$scenario$annual_Catch)))
  expect_identical(fs$fleet, "Trawlers")
  for (bad in c("NoSuchFleet", "Outside", "Seals")) {
    expect_error(evaluate_fishing_scenario(reco_model(), reco_params(), bad, 0, 3), "fleet", info = bad)
  }
})

test_that("the simulation functions no longer swallow errors into NULL", {
  for (fn in c("run_sensitivity_analysis", "evaluate_fishing_scenario")) {
    code <- deparse(get(fn))
    expect_false(any(grepl("return(NULL)", code, fixed = TRUE)), info = fn)
  }
})

# --- Through the Rpath server module -----------------------------------------

load_rpath_server <- function() {
  suppressPackageStartupMessages(library(shiny))
  root <- get_app_root()
  for (f in c("rpath_balancing.R", "rpath_workflows.R", "survey_validation.R")) {
    source(file.path(root, "R/functions/rpath", f), local = FALSE)
  }
  source(file.path(root, "R/functions/ecopath/ecopath_group_biomass.R"), local = FALSE)
  source(file.path(root, "R/modules/rpath_server.R"), local = FALSE)
}

test_that("server: Run Simulation succeeds for RK4 and AB and redraws the plot", {
  load_rpath_server()
  with_balanced_rpath_session({
    expect_false(is.null(rpath_values$balanced_params))
    for (m in c("RK4", "AB")) {
      session$setInputs(sim_years = 3, sim_method = m, btn_run_ecosim = which(c("RK4", "AB") == m))
      expect_false(is.null(rpath_values$ecosim), label = m)
      expect_identical(rpath_values$ecosim_meta$method, m)
      expect_equal(nrow(rpath_values$ecosim$annual_Biomass), 3)
      if (m == "RK4") {
        expect_match(as.character(output$ecosim_status$html), "steps per month, chosen for numerical stability",
                     fixed = TRUE)
      }
    }
    session$setInputs(selected_groups = c("Zoo", "Fish"), plot_type = "relative", show_legend = FALSE,
                      btn_update_plot = 1)
    expect_no_error(output$ecosim_biomass_plot)
    expect_match(as.character(output$ecosim_status$html), "3 years, AB integration", fixed = TRUE)
  })
})

test_that("server: sensitivity uses the balanced params; estimated parameters error", {
  load_rpath_server()
  with_balanced_rpath_session({
    session$setInputs(sens_group = "Fish", sens_parameter = "QB", sensitivity_range = 20,
                      sensitivity_steps = 5, btn_run_sensitivity = 1)
    s <- rpath_values$sensitivity
    expect_length(s$param_values, 5)
    expect_equal(s$baseline_value, 4)
    expect_no_error(output$sensitivity_plot)

    # Fish EE is estimated (NA), and EE is not offered; Phyto QB is NA.
    rpath_values$sensitivity <- NULL
    suppressWarnings(session$setInputs(sens_group = "Phyto", sens_parameter = "QB", btn_run_sensitivity = 2))
    expect_null(rpath_values$sensitivity)  # error toast, no false success

    # Every step failed: the plot says so instead of erroring on empty data
    rpath_values$sensitivity <- list(param_values = 1:3, total_biomass = rep(NA_real_, 3),
                                     balanced = rep(FALSE, 3), infeasible = rep(FALSE, 3),
                                     baseline_value = 2, group = "Fish", parameter = "QB")
    expect_no_error(output$sensitivity_plot)
  })
})

test_that("server: a fishing scenario changes only the chosen fleet and plots relative biomass", {
  load_rpath_server()
  with_balanced_rpath_session({
    session$setInputs(selected_fleet = "Fleet", effort_multiplier = 0, scenario_years = 3,
                      btn_run_scenario = 1)
    fs <- rpath_values$fishing_scenario
    expect_identical(fs$fleet, "Fleet")
    effort <- fs$scenario_setup$fishing$ForcedEffort
    expect_equal(nrow(effort), 3 * 12)
    expect_true(all(effort[, "Fleet"] == 0))
    expect_no_error(output$scenario_plot)
    expect_match(as.character(output$scenario_status$html), "Fleet Fleet at 0", fixed = TRUE)
  })
})

test_that("server: an edit after a balance keeps dynamic runs off the edited params", {
  load_rpath_server()
  with_balanced_rpath_session({
    session$setInputs(group_params_table_cell_edit = list(row = 3, col = 2, value = "0.6"))
    expect_null(rpath_values$balanced_params)
    session$setInputs(sim_years = 3, sim_method = "AB", btn_run_ecosim = 1)
    expect_null(rpath_values$ecosim)  # must re-balance first
  })
})

test_that("server: Ecosim warns when the balanced model has living groups with EE > 1", {
  load_rpath_server()
  with_balanced_rpath_session({
    session$setInputs(sim_years = 2, sim_method = "AB", btn_run_ecosim = 1)
    expect_length(rpath_values$ecosim_meta$ee_over_1, 0)
    expect_false(grepl("EE > 1", as.character(output$ecosim_status$html), fixed = TRUE))

    bal <- rpath_values$ecopath_model
    bal$EE[bal$Group == "Zoo"] <- 1.5  # negative other mortality in Ecosim
    rpath_values$ecopath_model <- bal
    session$setInputs(btn_run_ecosim = 2)
    expect_identical(rpath_values$ecosim_meta$ee_over_1, "Zoo")
    expect_match(as.character(output$ecosim_status$html), "1 living group(s) have EE &gt; 1", fixed = TRUE)
  })
})

test_that("server: Ecosim reports migration forcing applied and groups it had to skip", {
  load_rpath_server()
  with_balanced_rpath_session({
    bp <- rpath_values$balanced_params
    bp$econetool_extras <- data.frame(Group = c("Zoo", "Ghost"), NetMigration = c(-0.5, 0.1))
    rpath_values$balanced_params <- bp
    session$setInputs(sim_years = 2, sim_method = "AB", btn_run_ecosim = 1)
    expect_true("migration forcing (1 groups)" %in% rpath_values$ecosim_meta$applied)
    expect_true("migration of Ghost: no balanced biomass" %in% rpath_values$ecosim_meta$not_applied)
  })
})
