# Trait Research -> Food Web Construction handoff.
#
# Food Web Construction seeds itself with the 5-species "simple" example at
# startup and its data-source radio defaulted to "Example Dataset", so data
# transferred with "Use in Food Web" was silently ignored unless the user also
# pressed "Use This Data" (and "Load Data" with the default radio reloaded the
# example over it). A transfer must now be adopted automatically.

app_root <- normalizePath(file.path("..", ".."), mustWork = FALSE)
skip_if_not(file.exists(file.path(app_root, "app.R")), "app root not found")

suppressPackageStartupMessages(library(shiny))
source(file.path(app_root, "R", "config", "harmonization_config.R"), local = TRUE)
source(file.path(app_root, "R", "functions", "trait_foodweb.R"), local = TRUE)
source(file.path(app_root, "R", "modules", "foodweb_construction_server.R"), local = TRUE)

# foodweb_construction_server() is a legacy (input, output, session, ...)
# server, so wrap it in moduleServer() for testServer(). State is read back
# through the quick-stats output ("Species: N").
fw_module <- function(id, shared_data) {
  moduleServer(id, function(input, output, session) {
    foodweb_construction_server(input, output, session, shared_data)
  })
}
n_loaded <- function(html) {
  txt <- as.character(html$html)
  m <- regmatches(txt, regexec("Species:</strong> ([0-9]+)", txt))[[1]]
  if (length(m) < 2) NA_integer_ else as.integer(m[2])
}

research_df <- data.frame(
  species = c("Gadus morhua", "Mytilus edulis", "Clupea harengus"),
  MS = c("MS6", "MS4", "MS5"), FS = c("FS1", "FS6", "FS6"),
  MB = c("MB5", "MB1", "MB5"), EP = c("EP2", "EP3", "EP1"),
  PR = c("PR0", "PR6", "PR0"),
  stringsAsFactors = FALSE
)

test_that("transferred Trait Research data replaces the startup example", {
  shared <- reactiveValues(trait_data = NULL)
  testServer(fw_module, args = list(shared_data = shared), {
    session$flushReact()
    expect_equal(n_loaded(output$foodweb_data_quick_stats), 5)  # startup example

    shared$trait_data <- research_df
    session$flushReact()

    expect_equal(n_loaded(output$foodweb_data_quick_stats), 3)
  })
})

test_that("Load Data after a transfer keeps the research data", {
  shared <- reactiveValues(trait_data = NULL)
  testServer(fw_module, args = list(shared_data = shared), {
    shared$trait_data <- research_df
    session$flushReact()
    # The radio is switched to "research" client-side; simulate that echo.
    session$setInputs(foodweb_input_method = "research", foodweb_load_data = 1)
    expect_equal(n_loaded(output$foodweb_data_quick_stats), 3)
  })
})

test_that("data present at module start is adopted instead of the example", {
  shared <- reactiveValues(trait_data = research_df)
  testServer(fw_module, args = list(shared_data = shared), {
    session$flushReact()
    expect_equal(n_loaded(output$foodweb_data_quick_stats), 3)
  })
})

test_that("a repeated transfer of unchanged data still replaces table edits", {
  shared <- reactiveValues(trait_data = NULL, transfer_id = 0L)
  testServer(fw_module, args = list(shared_data = shared), {
    shared$trait_data <- research_df
    shared$transfer_id <- 1L
    session$flushReact()
    # User edits the Food Web Construction table: drop to 2 species via an
    # unrelated load path (example data), standing in for local edits.
    session$setInputs(foodweb_input_method = "example",
                      foodweb_example_dataset = "simple", foodweb_load_data = 1)
    expect_equal(n_loaded(output$foodweb_data_quick_stats), 5)

    # Same data frame again - identical value, so only the counter changes.
    shared$trait_data <- research_df
    shared$transfer_id <- 2L
    session$flushReact()
    expect_equal(n_loaded(output$foodweb_data_quick_stats), 3)
  })
})

test_that("a transfer clears a network built from the previous data", {
  shared <- reactiveValues(trait_data = NULL, transfer_id = 0L)
  testServer(fw_module, args = list(shared_data = shared), {
    session$setInputs(foodweb_threshold = 0.05, foodweb_construct_network = 1)
    expect_false(is.null(output$foodweb_network_stats))

    shared$trait_data <- research_df
    shared$transfer_id <- 1L
    session$flushReact()
    expect_error(output$foodweb_network_stats)  # req(network) fails silently
  })
})
