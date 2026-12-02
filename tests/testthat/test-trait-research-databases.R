# F73 (D2c): the Trait Research "Databases" checkboxes are passed to the
# lookup. A subset selection bypasses both trait caches, so a subset result is
# never served to, or stored for, a full-set lookup.

source_app_dependencies()
app_root <- get_app_root()
skip_if_not_installed("bs4Dash")
skip_if_not_installed("shinyBS")
skip_if_not_installed("withr")
suppressPackageStartupMessages({
  library(shiny)
  library(bs4Dash)
  library(shinyBS)
})
source(file.path(app_root, "R/functions/offline_db_rebuild.R"), local = FALSE)
source(file.path(app_root, "R/ui/trait_research_ui.R"), local = FALSE)
source(file.path(app_root, "R/modules/trait_research_server.R"), local = FALSE)

tr_module <- function(id, shared_data) {
  moduleServer(id, function(input, output, session) {
    trait_research_server(input, output, session, shared_data)
  })
}

# Run one lookup through the real server with the per-species lookup stubbed,
# returning the arguments of every lookup_species_traits_safely() call.
run_server_lookup <- function(databases, species = "Gadus morhua") {
  withr::local_dir(withr::local_tempdir())  # the server creates cache/taxonomy
  calls <- list()
  old <- get("lookup_species_traits_safely", envir = globalenv())
  assign("lookup_species_traits_safely", function(species_name, ...) {
    calls[[length(calls) + 1]] <<- c(list(species_name = species_name), list(...))
    data.frame(species = species_name, MS = "MS6", FS = "FS1", MB = "MB5", EP = "EP2",
               PR = "PR0", source = "stub", stringsAsFactors = FALSE)
  }, envir = globalenv())
  on.exit(assign("lookup_species_traits_safely", old, envir = globalenv()), add = TRUE)

  shared <- reactiveValues(trait_data = NULL, transfer_id = 0L)
  testServer(tr_module, args = list(shared_data = shared), {
    session$setInputs(trait_research_input_method = "manual",
                      trait_research_databases = databases,
                      trait_research_species_list = species)
    suppressWarnings(session$setInputs(trait_research_run_lookup = 1))
  })
  calls
}

test_that("a subset selection is forwarded and bypasses the orchestrator cache", {
  calls <- run_server_lookup(c("worms"))
  expect_length(calls, 1)
  expect_identical(calls[[1]]$databases, "worms")
  expect_true("cache_dir" %in% names(calls[[1]]))
  expect_null(calls[[1]]$cache_dir)
})

test_that("a subset selection ignores a cached full-set row", {
  withr::local_dir(withr::local_tempdir())
  # A cached row for the species would normally be served without a lookup.
  dir.create(file.path("cache", "taxonomy"), recursive = TRUE)
  saveRDS(build_trait_cache_envelope(
    data.frame(species = "Gadus morhua", MS = "MS6", source = "cached", stringsAsFactors = FALSE),
    list(), config_hash = harm_config_hash()
  ), file.path("cache", "taxonomy", "Gadus_morhua.rds"))
  calls <- list()
  old <- get("lookup_species_traits_safely", envir = globalenv())
  assign("lookup_species_traits_safely", function(species_name, ...) {
    calls[[length(calls) + 1]] <<- list(...)
    data.frame(species = species_name, MS = "MS6", source = "stub", stringsAsFactors = FALSE)
  }, envir = globalenv())
  on.exit(assign("lookup_species_traits_safely", old, envir = globalenv()), add = TRUE)

  shared <- reactiveValues(trait_data = NULL, transfer_id = 0L)
  testServer(tr_module, args = list(shared_data = shared), {
    session$setInputs(trait_research_input_method = "manual",
                      trait_research_databases = c("worms"),
                      trait_research_species_list = "Gadus morhua")
    suppressWarnings(session$setInputs(trait_research_run_lookup = 1))
  })
  expect_length(calls, 1)  # looked up, not served from the full-set cache
})

test_that("nothing ticked is a subset (WoRMS taxonomy only), not 'no filter'", {
  calls <- run_server_lookup(NULL)
  expect_length(calls, 1)
  expect_identical(calls[[1]]$databases, character(0))
  expect_null(calls[[1]]$cache_dir)
})

test_that("the full set keeps the cache", {
  calls <- run_server_lookup(TRAIT_RESEARCH_DATABASES)
  expect_length(calls, 1)
  expect_setequal(calls[[1]]$databases, TRAIT_RESEARCH_DATABASES)
  expect_false(is.null(calls[[1]]$cache_dir))
})

test_that("the UI offers exactly the wired databases, all selected by default", {
  html <- as.character(trait_research_ui())
  expect_false(grepl("value=\"shark\"", html, fixed = TRUE))
  for (key in TRAIT_RESEARCH_DATABASES) {
    expect_match(html, sprintf("value=\"%s\" checked=\"checked\"", key), fixed = TRUE, info = key)
  }
  expect_match(html, "WoRMS (taxonomy, always used)", fixed = TRUE)
})
