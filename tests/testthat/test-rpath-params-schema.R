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
})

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

test_that("Immigration/Emigration are kept for display only, with a warning", {
  skip_if_not_installed("Rpath")
  x <- schema_import()
  x$group_data$Immigration <- c(0, 0, 0.1, 0)
  expect_warning(params <- suppressMessages(convert_ecopath_to_rpath(x)), "Immigration")
  expect_equal(params$econetool_extras$Immigration[params$econetool_extras$Group == "Zoo"], 0.1)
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
