# =============================================================================
# E3: Rpath edit and re-balance loop (F47)
# =============================================================================
# - "Reset groups" stored a data.frame into params$model; Rpath::rpath() runs
#   data.table syntax on it, so the next balance failed.
# - The group editor was gated on status == "converted"; balancing sets
#   "balanced", so the editor went blank after a balance.
# - Edits and resets never cleared the balanced model or anything downstream,
#   so stale results stayed on screen after an edit.

source_app_dependencies()
skip_if_not_installed("Rpath")
skip_if_not_installed("data.table")
suppressPackageStartupMessages({
  library(shiny)
  library(Rpath)
})

local({
  root <- get_app_root()
  for (f in c("rpath_conversion.R", "rpath_balancing.R", "rpath_simulation.R", "rpath_workflows.R",
              "survey_validation.R")) {
    source(file.path(root, "R/functions/rpath", f), local = FALSE)
  }
  source(file.path(root, "R/functions/ecopath/ecopath_group_biomass.R"), local = FALSE)
  source(file.path(root, "R/modules/rpath_server.R"), local = FALSE)
})

# A minimal valid Rpath model (Phyto -> Zoo -> Fish, one detritus pool, one
# fleet) that passes check.rpath.params() and balances. The EwE converter is
# stubbed to return it: today's converter writes no detritus fate (F42, fixed
# by E1), so a converted toy model is singular and cannot balance yet.
mini_params <- function() {
  p <- Rpath::create.rpath.params(group = c("Phyto", "Zoo", "Fish", "Detritus", "Fleet"),
                                  type = c(1, 0, 0, 2, 3))
  m <- p$model
  data.table::set(m, j = "Biomass", value = c(10, 2, 0.5, 5, NA))
  data.table::set(m, j = "PB", value = c(100, 20, 1, NA, NA))
  data.table::set(m, j = "QB", value = c(NA, 60, 4, NA, NA))
  data.table::set(m, j = "BioAcc", value = c(0, 0, 0, 0, NA))
  data.table::set(m, j = "Unassim", value = c(0, 0.2, 0.2, 0, NA))
  data.table::set(m, j = "Detritus", value = c(1, 1, 1, 0, 1))
  data.table::set(m, j = "Fleet", value = c(0, 0, 0.05, 0, NA))
  data.table::set(m, j = "Fleet.disc", value = c(0, 0, 0, 0, NA))
  d <- p$diet
  data.table::set(d, i = which(d$Group == "Phyto"), j = "Zoo", value = 1)
  data.table::set(d, i = which(d$Group == "Zoo"), j = "Fish", value = 1)
  p
}

# Convert and balance inside a testServer session, then run `code`.
with_balanced_session <- function(code) {
  code <- substitute(code)
  real_convert <- get("convert_ecopath_to_rpath", envir = globalenv())
  assign("convert_ecopath_to_rpath", function(ecopath_data, model_name = "") mini_params(), envir = globalenv())
  on.exit(assign("convert_ecopath_to_rpath", real_convert, envir = globalenv()), add = TRUE)
  testServer(rpathModuleServer, args = list(ecopath_import_reactive = reactive(list(stub = TRUE))), {
    suppressWarnings(session$setInputs(model_name = "edit loop", btn_convert = 1))
    suppressWarnings(session$setInputs(balance_model = TRUE, btn_run_ecopath = 1))
    expect_false(is.null(rpath_values$ecopath_model))  # precondition: balanced
    eval(code)
  })
}

test_that("the group editor still renders after a balance", {
  with_balanced_session({
    expect_identical(rpath_values$status, "balanced")
    expect_no_error(output$group_params_table)
  })
})

test_that("Reset groups keeps a data.table and a second balance succeeds", {
  with_balanced_session({
    session$setInputs(btn_reset_groups = 1)
    expect_true(data.table::is.data.table(rpath_values$params$model))
    expect_null(rpath_values$ecopath_model)  # reset invalidates the old balance

    suppressWarnings(session$setInputs(btn_run_ecopath = 2))
    expect_false(is.null(rpath_values$ecopath_model))
  })
})

test_that("a group cell edit after a balance clears every downstream result", {
  with_balanced_session({
    rpath_values$ecosim <- "stale"
    rpath_values$fishing_scenario <- "stale"
    rpath_values$mti <- "stale"
    rpath_values$sensitivity <- "stale"
    rpath_values$diagnostics <- "stale"
    rpath_values$survey_trends <- "stale"

    # Row 3 (Fish), column 2 (Biomass; 0-indexed Group, Type, Biomass)
    session$setInputs(group_params_table_cell_edit = list(row = 3, col = 2, value = "0.6"))

    expect_equal(rpath_values$params$model$Biomass[3], 0.6)
    for (slot in c("ecopath_model", "ecosim", "fishing_scenario", "mti", "sensitivity",
                   "diagnostics", "survey_trends")) {
      expect_null(rpath_values[[slot]], label = slot)
    }
    expect_identical(rpath_values$status, "converted")
  })
})

test_that("a rejected cell edit keeps the balanced model", {
  with_balanced_session({
    # EE = 7 is out of range, so the edit is rejected before any write.
    session$setInputs(group_params_table_cell_edit = list(row = 3, col = 5, value = "7"))
    expect_false(is.null(rpath_values$ecopath_model))
  })
})

test_that("a diet edit and a diet reset clear the balanced model", {
  with_balanced_session({
    diet <- as.data.frame(rpath_values$params$diet)
    fish_col <- which(names(diet) == "Fish") - 1  # DT columns are 0-indexed
    zoo_row <- which(diet$Group == "Zoo")
    session$setInputs(diet_matrix_table_cell_edit = list(row = zoo_row, col = fish_col, value = "1"))
    expect_null(rpath_values$ecopath_model)

    suppressWarnings(session$setInputs(btn_run_ecopath = 2))
    expect_false(is.null(rpath_values$ecopath_model))
    session$setInputs(btn_reset_diet = 1)
    expect_null(rpath_values$ecopath_model)
    expect_true(data.table::is.data.table(rpath_values$params$diet))
  })
})
