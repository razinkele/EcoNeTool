# =============================================================================
# E1: Rpath params schema - fleets, catches, detritus fate (F42)
# =============================================================================
# EwE stores fleets in EcopathFleet (never as Type-3 EcopathGroup rows) and
# catches in EcopathCatch, which was never read: every imported model got a
# DummyFleet and balanced with F = 0. Detritus fate lives in
# EcopathDietComp.DetritusFate, but the converter wrote an ad-hoc DetFate
# column (always 0) that also broke Rpath's column-count rule.

source_app_dependencies()

local({
  root <- get_app_root()
  source(file.path(root, "R/functions/ecopath/ecopath_group_biomass.R"), local = FALSE)
  source(file.path(root, "R/functions/rpath/rpath_conversion.R"), local = FALSE)
  source(file.path(root, "R/functions/rpath/rpath_balancing.R"), local = FALSE)
  source(file.path(root, "R/functions/rpath/rpath_simulation.R"), local = FALSE)
})

# Rsim derivative at the first month, per unit biomass, by group
t0_rate <- function(params) {
  m <- suppressMessages(Rpath::rpath(params))
  s <- setup_ecosim_scenario(m, params, years = 2)
  d <- Rpath::rsim.deriv(s, sim.year = 1, sim.month = 1)
  setNames(d$DerivT, d$Species)[m$Group] / setNames(m$Biomass, m$Group)
}

# Detritus first by GroupID, as in real EwE databases.
schema_groups <- function() {
  data.frame(
    GroupID = 1:4, GroupName = c("Detritus", "Phyto", "Zoo", "Fish"), Type = c(2, 1, 0, 0),
    Sequence = c(4, 1, 2, 3),
    Biomass = c(5, 10, 2, 0.5), ProdBiom = c(NA, 100, 20, 1),
    ConsBiom = c(NA, NA, 60, 4), EcoEfficiency = c(NA, NA, NA, NA),
    Unassim = c(0, 0, 0.2, 0.2),
    stringsAsFactors = FALSE
  )
}
schema_fleets <- function() {
  data.frame(FleetID = c(1, 2), FleetName = c("Trawl", "Gillnet"), Sequence = c(1, 2),
             stringsAsFactors = FALSE)
}
schema_catch <- function() {
  data.frame(GroupID = c(4, 3, 4), FleetID = c(1, 2, 2),
             Landing = c(0.05, -9999, 0.01), Discards = c(0.01, 0, 0))
}
schema_diet <- function() {
  data.frame(
    PredID = c(3, 4, 1, 2, 3, 4), PreyID = c(2, 3, 1, 1, 1, 1),
    Diet = c(1, 1, 0, 0, 0, 0), DetritusFate = c(0, 0, 0, 1, 1, 1)
  )
}
schema_discard_fate <- function() {
  data.frame(GroupID = 1, FleetID = 1, DiscardFate = 1)
}
schema_import <- function(fleets = TRUE) {
  x <- list(group_data = schema_groups(), diet_data = schema_diet())
  if (fleets) {
    x$fleet_data <- schema_fleets()
    x$catch_data <- schema_catch()
    x$discard_fate <- schema_discard_fate()
  }
  x
}

# --- Pure helpers (no Rpath) -------------------------------------------------

test_that("build_fleet_table maps IDs to names and turns -9999 into 0", {
  ft <- build_fleet_table(schema_groups(), schema_fleets(), schema_catch())
  expect_identical(ft$fleets, c("Trawl", "Gillnet"))
  expect_equal(ft$landings["Fish", "Trawl"], 0.05)
  expect_equal(ft$landings["Fish", "Gillnet"], 0.01)
  expect_equal(ft$landings["Zoo", "Gillnet"], 0)  # -9999
  expect_equal(ft$discards["Fish", "Trawl"], 0.01)
  expect_equal(sum(ft$landings["Phyto", ]), 0)
})

test_that("build_fleet_table drops catch rows with unknown IDs, with a warning", {
  bad <- rbind(schema_catch(), data.frame(GroupID = c(99, 4), FleetID = c(1, 7),
                                          Landing = c(1, 1), Discards = c(0, 0)))
  expect_warning(ft <- build_fleet_table(schema_groups(), schema_fleets(), bad), "unknown")
  expect_equal(sum(ft$landings), 0.05 + 0.01)
})

test_that("build_fleet_table returns no fleets when there is no fleet data", {
  ft <- build_fleet_table(schema_groups(), NULL, NULL)
  expect_length(ft$fleets, 0)
})

# The helpers take groups in model order: living, then detritus.
model_order <- function(g) g[order(g$Type == 2, g$Sequence), ]

test_that("build_detfate_table pivots DetritusFate and fills fleet rows from discard fate", {
  g <- model_order(schema_groups())
  ft <- build_fleet_table(g, schema_fleets(), schema_catch())
  fates <- data.frame(GroupID = c(1, 1), FleetID = c(1, 2), DiscardFate = c(1, 1))
  df <- build_detfate_table(g, schema_diet(), fates, ft)
  expect_identical(colnames(df), "Detritus")
  expect_identical(rownames(df), c("Phyto", "Zoo", "Fish", "Detritus", "Trawl", "Gillnet"))
  expect_equal(unname(df[c("Phyto", "Zoo", "Fish"), "Detritus"]), c(1, 1, 1))
  expect_equal(unname(df["Detritus", "Detritus"]), 0)
  expect_equal(unname(df["Trawl", "Detritus"]), 1)
})

test_that("build_detfate_table falls back to the first detritus pool, with a warning", {
  diet <- schema_diet()
  diet$DetritusFate[diet$PredID == 4] <- 0  # Fish has no fate
  g <- model_order(schema_groups())
  ft <- build_fleet_table(g, schema_fleets(), schema_catch())
  w <- character()
  df <- withCallingHandlers(build_detfate_table(g, diet, NULL, ft), warning = function(cond) {
    w <<- c(w, conditionMessage(cond))
    invokeRestart("muffleWarning")
  })
  expect_true(any(grepl("Fish", w)))
  expect_true(any(grepl("Gillnet", w)))
  expect_equal(unname(df["Fish", "Detritus"]), 1)
  expect_equal(unname(df["Gillnet", "Detritus"]), 1)  # no discard fate either
})

test_that("the converter no longer writes ad-hoc DetFate/Catch/Immigration/Emigration columns", {
  code <- deparse(convert_ecopath_to_rpath)
  for (col in c("DetFate", "Catch", "Immigration", "Emigration")) {
    expect_false(any(grepl(sprintf("params$model$%s", col), code, fixed = TRUE)), info = col)
  }
})

# --- Rpath-backed conversion -------------------------------------------------

test_that("a fished import converts to Rpath's schema with real fleets", {
  skip_if_not_installed("Rpath")
  w <- character()
  params <- withCallingHandlers(
    suppressMessages(convert_ecopath_to_rpath(schema_import())),
    warning = function(cond) {
      w <<- c(w, conditionMessage(cond))
      invokeRestart("muffleWarning")
    }
  )
  m <- params$model
  expect_identical(m$Group, c("Phyto", "Zoo", "Fish", "Detritus", "Trawl", "Gillnet"))
  expect_equal(ncol(m), 10 + 1 + 2 * 2)
  expect_false(any(grepl("column", attr(params, "check_warnings") %||% character(), ignore.case = TRUE)))
  expect_false("DummyFleet" %in% m$Group)
  expect_null(attr(params, "econetool_dummy_fleet"))
  expect_equal(m$Trawl[m$Group == "Fish"], 0.05)
  expect_equal(m$Gillnet[m$Group == "Fish"], 0.01)
  expect_equal(m$Trawl.disc[m$Group == "Fish"], 0.01)
  expect_true(is.na(m$Trawl[m$Group == "Trawl"]))
  expect_equal(m$Detritus[m$Group == "Fish"], 1)
})

test_that("a model without fleet data gets DummyFleet, flagged", {
  skip_if_not_installed("Rpath")
  params <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(schema_import(fleets = FALSE))))
  expect_true("DummyFleet" %in% params$model$Group)
  expect_true(isTRUE(attr(params, "econetool_dummy_fleet")))
  expect_equal(sum(params$model$DummyFleet, na.rm = TRUE), 0)
})

test_that("a balanced fished model carries the landings", {
  skip_if_not_installed("Rpath")
  params <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(schema_import())))
  model <- suppressWarnings(suppressMessages(run_ecopath_balance(params)))
  landed <- setNames(rowSums(model$Landings), model$Group)
  expect_equal(unname(landed["Fish"]), 0.06)
  expect_equal(unname(landed["Zoo"]), 0)
})

# --- E4: net migration and diet import --------------------------------------

test_that("net migration is folded into BioAcc so EE matches EwE", {
  skip_if_not_installed("Rpath")
  x <- schema_import()
  x$group_data$Immigration <- c(0, 0, 1, 0)    # Zoo: +1 t/km2/yr in
  x$group_data$Emigration <- c(0, 0, 0.2, 0)   # Zoo: 0.2 out -> net migration -0.8
  params <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(x)))
  ex <- params$econetool_extras
  expect_equal(ex$NetMigration[ex$Group == "Zoo"], -0.8)
  expect_equal(params$model$BioAcc[params$model$Group == "Zoo"], -0.8)
  # EE = (predation 0.5 * 4 + net migration -0.8) / (2 * 20); 0.05 without the fold
  m <- suppressWarnings(suppressMessages(run_ecopath_balance(params)))
  expect_equal(unname(m$EE[m$Group == "Zoo"]), (2 - 0.8) / 40)
  expect_equal(attr(params, "migration_summary")$n_migration, 1)
  expect_identical(data.table::copy(params)$econetool_extras$NetMigration, ex$NetMigration)

  x$group_data$Emigration <- NULL               # EmigRate only: rate x biomass
  x$group_data$EmigRate <- c(0, 0, 0.1, 0)
  ex2 <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(x)))$econetool_extras
  expect_equal(ex2$NetMigration[ex2$Group == "Zoo"], 0.1 * 2 - 1)

  x$group_data$Immigration <- NULL               # EmigRate is the only migration column
  ex3 <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(x)))$econetool_extras
  expect_equal(ex3$NetMigration[ex3$Group == "Zoo"], 0.1 * 2)
})

test_that("Ecosim gets the migration back as ForcedMigrate and starts at equilibrium", {
  skip_if_not_installed("Rpath")
  x <- schema_import()
  x$group_data$Immigration <- c(0, 0, 1, 0)
  params <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(x)))
  m <- suppressMessages(Rpath::rpath(params))
  s <- setup_ecosim_scenario(m, params, years = 1)
  expect_true(all(s$forcing$ForcedMigrate[, "Zoo"] == -1 / 2))  # NetMigration / B, every month
  expect_true(all(s$forcing$ForcedMigrate[, "Fish"] == 0))
  expect_identical(attr(s, "econetool_migration"), "Zoo")
  expect_length(attr(s, "econetool_migration_skipped"), 0)

  ghost <- data.table::copy(params)               # a group with no balanced biomass is reported
  ghost$econetool_extras <- rbind(ghost$econetool_extras,
                                  transform(ghost$econetool_extras[1, ], Group = "Ghost", NetMigration = 0.1))
  sg <- setup_ecosim_scenario(m, ghost, years = 1)
  expect_identical(attr(sg, "econetool_migration_skipped"), "Ghost")
  rate <- t0_rate(params)
  expect_lt(max(abs(rate[c("Phyto", "Zoo", "Fish")])), 1e-6)  # derivative = real BioAcc = 0
})

test_that("a consumer's diet import share (EcopathGroup.ImpVar) reaches the Import row", {
  skip_if_not_installed("Rpath")
  x <- schema_import()
  x$diet_data$Diet[x$diet_data$PredID == 4 & x$diet_data$PreyID == 3] <- 0.75
  x$group_data$ImpVar <- c(0, 0.5, 0, 0.25)    # Phyto's value is ignored: producers have no diet
  params <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(x)))
  d <- params$diet
  expect_equal(d$Fish[d$Group == "Import"], 0.25)
  expect_equal(sum(d$Fish), 1)
  expect_equal(sum(d$Phyto), 0)
  expect_equal(attr(params, "migration_summary")$n_import, 1)
  expect_lt(abs(t0_rate(params)[["Fish"]]), 1e-6)  # fed in full at t0

  x$group_data$ImpVar <- NULL                   # without it Fish is under-fed from year 1
  short <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(x)))
  expect_lt(t0_rate(short)[["Fish"]], -0.01)
})

# --- Real EwE database (Windows, local only) ---------------------------------

test_that("Coastal model EE 1: EcopathCatch reaches the Rpath fleet", {
  skip_on_ci()
  skip_if_not(.Platform$OS.type == "windows", "RODBC import is Windows-only")
  skip_if_not_installed("RODBC")
  skip_if_not_installed("Rpath")
  db <- app_path("examples/Coastal model EE 1.ewemdb")
  skip_if_not(file.exists(db), "example database missing")
  source(app_path("R/functions/ecopath/ecopath_windows.R"), local = FALSE)
  imp <- suppressWarnings(suppressMessages(parse_ecopath_native_windows(db)))
  expect_equal(nrow(imp$catch_data), 41)
  params <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(imp)))
  expect_false("DummyFleet" %in% params$model$Group)
  landing <- imp$catch_data$Landing
  expect_equal(sum(params$model$Fishery, na.rm = TRUE), sum(landing[landing > -9000]))
  fate <- params$model[params$model$Type < 2, "Detritus", with = FALSE][[1]]
  expect_true(all(abs(fate - 1) < 1e-9))

  # E4: consumer diets (with the import share) sum to 1, the 17 immigration
  # groups balance at EE <= 1 (up to 363 without the fold), and Ecosim starts
  # at equilibrium (the cormorant lost 0.15 B/yr when its import was dropped)
  consumers <- params$model$Group[params$model$Type == 0]
  sums <- vapply(consumers, function(k) sum(params$diet[[k]]), numeric(1))
  expect_true(all(abs(sums - 1) < 0.001))
  migr <- params$econetool_extras$Group[params$econetool_extras$NetMigration != 0]
  expect_length(migr, 17)
  m <- suppressWarnings(suppressMessages(run_ecopath_balance(params)))
  expect_true(all(m$EE[match(migr, m$Group)] <= 1 + 1e-6))
  expect_lt(max(abs(t0_rate(params)[m$Group[m$type < 2]])), 0.001)
  # Habitat Area is not applied to Biomass: every living group, including the
  # five Area < 1 benthos groups (EE up to 3.3 when x Area), balances at EE <= 1
  expect_equal(unname(params$model$Biomass[params$model$Group == "Polychaetes"]), 4.85, tolerance = 1e-6)
  expect_true(all(m$EE[m$type < 2] <= 1 + 1e-6))
})

test_that("Coastal model EE 1 reproduces EwE's own Ecopath and Ecosim (fixtures/ewe)", {
  # Reference: scripts/ewe/ewe_reference.ps1 run through EwE 6.7's EwECore on this model.
  skip_on_ci()
  skip_if_not(.Platform$OS.type == "windows", "RODBC import is Windows-only")
  skip_if_not_installed("RODBC")
  skip_if_not_installed("Rpath")
  db <- app_path("examples/Coastal model EE 1.ewemdb")
  skip_if_not(file.exists(db), "example database missing")
  ref <- utils::read.csv(app_path("tests/testthat/fixtures/ewe/coastal_model_ee1.csv"), comment.char = "#",
                         stringsAsFactors = FALSE)
  source(app_path("R/functions/ecopath/ecopath_windows.R"), local = FALSE)
  imp <- suppressWarnings(suppressMessages(parse_ecopath_native_windows(db)))
  params <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(imp)))
  m <- suppressWarnings(suppressMessages(run_ecopath_balance(params)))
  i <- match(ref$group, trimws(m$Group))
  expect_false(anyNA(i))

  # Ecopath: EwE reads the stored Biomass as model-area biomass (Polychaetes 4.85,
  # 48.5 in its 0.1 habitat), so B and EE match for all 40 living groups
  expect_equal(ref$biomass[ref$group == "Polychaetes"], 4.85)
  expect_equal(ref$biomass_habitat[ref$group == "Polychaetes"], 48.5)
  expect_equal(unname(m$Biomass[i]), ref$biomass, tolerance = 1e-5)
  expect_equal(unname(m$EE[i]), ref$ee, tolerance = 1e-4)

  # Ecosim, 100 years of scenario 1: with the stability-chosen RK4 step Rpath ends
  # within 0.5% of EwE for every group (at Rpath's default 4 steps it explodes)
  es <- imp$ecosim_scenarios
  st <- suppressWarnings(setup_ecosim_scenario_with_data(m, params, es, es$scenarios$ScenarioID[1], years = 100,
                                                         group_data = imp$group_data))
  expect_gte(st$scenario$params$RK4_STEPS, 16L)
  out <- run_ecosim_simulation(st$scenario, method = "RK4")
  b <- out$out_Biomass
  rp <- b[nrow(b), ref$group] / b[1, ref$group]
  expect_lt(max(abs(log(rp / (ref$sim_end / ref$sim_start)))), 0.005)
})

test_that("rpath_fishing_fleets lists real fleets and hides DummyFleet", {
  skip_if_not_installed("Rpath")
  fished <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(schema_import())))
  expect_identical(rpath_fishing_fleets(fished), c("Trawl", "Gillnet"))
  unfished <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(schema_import(fleets = FALSE))))
  expect_length(rpath_fishing_fleets(unfished), 0)
  expect_length(rpath_fishing_fleets(NULL), 0)
})

test_that("the Rpath tab reports imported fleets, or that there is no fishing", {
  skip_if_not_installed("Rpath")
  suppressPackageStartupMessages(library(shiny))
  source(app_path("R/modules/rpath_server.R"), local = FALSE)
  run_status <- function(import) {
    html <- NULL
    testServer(rpathModuleServer, args = list(ecopath_import_reactive = reactive(import)), {
      suppressWarnings(session$setInputs(model_name = "m", btn_convert = 1))
      html <<- list(status = as.character(output$conversion_status$html),
                    selector = as.character(output$fleet_selector$html))
    })
    html
  }
  fished <- run_status(schema_import())
  expect_match(fished$status, "Fleets: Trawl, Gillnet (2 landings / 1 discards imported)", fixed = TRUE)
  expect_match(fished$selector, "Gillnet", fixed = TRUE)
  expect_false(grepl("DummyFleet", fished$selector, fixed = TRUE))

  unfished <- run_status(schema_import(fleets = FALSE))
  expect_match(unfished$status, "No fleet data", fixed = TRUE)
  expect_match(unfished$selector, "No fishing fleets", fixed = TRUE)
  expect_false(grepl("migration", unfished$status, fixed = TRUE))

  migrating <- schema_import()
  migrating$group_data$Immigration <- c(0, 0, 1, 0)
  migrating$group_data$ImpVar <- c(0, 0, 0, 0.25)
  st <- run_status(migrating)$status
  expect_match(st, "Net migration of 1 group(s) is included in BioAcc", fixed = TRUE)
  expect_match(st, "Diet import shares imported for 1 consumer(s)", fixed = TRUE)
})

test_that("BioAcc is EwE's absolute BiomAcc, not BiomAccRate", {
  skip_if_not_installed("Rpath")
  x <- schema_import()
  x$group_data$BiomAcc <- c(0, 0, 0, -0.05)       # Fish: -0.05 t/km2/yr
  x$group_data$BiomAccRate <- c(0, 0, 0, -0.1)    # = BiomAcc / Biomass (0.5)
  m <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(x)))$model
  expect_equal(m$BioAcc[m$Group == "Fish"], -0.05)

  x$group_data$BiomAcc <- NULL                     # rate only: rate x biomass
  m <- suppressWarnings(suppressMessages(convert_ecopath_to_rpath(x)))$model
  expect_equal(m$BioAcc[m$Group == "Fish"], -0.05)
})
