# Shared Rpath test fixtures.

# A minimal valid Rpath model (Phyto -> Zoo -> Fish, one detritus pool, one
# fleet "Fleet") that passes check.rpath.params() and balances. Used by the
# Rpath server tests; needs Rpath at call time only.
rpath_mini_params <- function() {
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

# Convert (converter stubbed to rpath_mini_params()) and balance inside a
# testServer(rpathModuleServer) session, then run `code` in that session.
with_balanced_rpath_session <- function(code) {
  code <- substitute(code)
  real_convert <- get("convert_ecopath_to_rpath", envir = globalenv())
  assign("convert_ecopath_to_rpath", function(ecopath_data, model_name = "") rpath_mini_params(), envir = globalenv())
  on.exit(assign("convert_ecopath_to_rpath", real_convert, envir = globalenv()), add = TRUE)
  testServer(rpathModuleServer, args = list(ecopath_import_reactive = reactive(list(stub = TRUE))), {
    suppressWarnings(session$setInputs(model_name = "edit loop", btn_convert = 1))
    suppressWarnings(session$setInputs(balance_model = TRUE, btn_run_ecopath = 1))
    expect_false(is.null(rpath_values$ecopath_model))  # precondition: balanced
    eval(code)
  })
}
