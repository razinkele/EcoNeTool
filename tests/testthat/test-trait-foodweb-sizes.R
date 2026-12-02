# EcoNeTool #49 (MS1, MS2 and MS7 consumers) and #50 (example EP codes in
# trait vocabulary v2).

source_app_dependencies()

pair <- function(c_ms, r_ms, extended) {
  calc_interaction_probability(
    c(MS = c_ms, FS = "FS3", MB = "MB3", EP = "EP3"),
    c(MS = r_ms, MB = "MB2", EP = "EP3", PR = "PR0"),
    extended_sizes = extended
  )
}

test_that("extended sizes let MS1, MS2 and MS7 eat; the original rule does not (#49)", {
  expect_gt(pair("MS2", "MS1", TRUE), 0.05)
  expect_gt(pair("MS7", "MS5", TRUE), 0.05)
  expect_equal(pair("MS2", "MS1", FALSE), 0)
  expect_equal(pair("MS7", "MS5", FALSE), 0)
  expect_equal(pair("MS1", "MS1", FALSE), 0)
})

test_that("MS7 is never prey, with or without extended sizes (#49)", {
  expect_equal(pair("MS6", "MS7", TRUE), 0)
  expect_equal(pair("MS6", "MS7", FALSE), 0)
})

test_that("the extended table keeps MS3-MS6 exactly as MS_MS (#49)", {
  expect_identical(MS_MS_EXTENDED[c("MS3", "MS4", "MS5", "MS6"), ], MS_MS)
  expect_identical(rownames(MS_MS_EXTENDED), paste0("MS", 1:7))
  expect_identical(colnames(MS_MS_EXTENDED), colnames(MS_MS))
})

test_that("extended sizes are the default, and the option turns them off (#49)", {
  expect_identical(size_matrix(), MS_MS_EXTENDED)
  withr::with_options(list(econetool.foodweb.extended_sizes = FALSE), {
    expect_identical(size_matrix(), MS_MS)
  })
})

test_that("construct_trait_foodweb passes extended_sizes through (#49)", {
  d <- data.frame(species = c("zoo", "phyto"), MS = c("MS2", "MS1"), FS = c("FS6", "FS0"),
                  MB = c("MB4", "MB2"), EP = c("EP1", "EP1"), PR = c("PR0", "PR0"),
                  stringsAsFactors = FALSE)
  expect_equal(construct_trait_foodweb(d, extended_sizes = TRUE)["zoo", "phyto"], 1)
  expect_equal(construct_trait_foodweb(d, extended_sizes = FALSE)["zoo", "phyto"], 0)
})

read_example <- function(name) {
  read.csv(app_path(file.path("examples", name)), stringsAsFactors = FALSE)
}

test_that("the bundled examples use vocabulary v2 EP codes (#50)", {
  simple <- read_example("trait_foodweb_simple.csv")
  expect_true(all(simple$EP[simple$species %in% c("Phytoplankton", "Zooplankton")] == "EP1"))
  coastal <- read_example("trait_foodweb_coastal_ecosystem.csv")
  plankton <- c("Phytoplankton_diatom", "Phytoplankton_flagellate", "Protozoa",
                "Copepod_small", "Copepod_large", "Cladoceran")
  expect_true(all(coastal$EP[coastal$species %in% plankton] == "EP1"))
  expect_true(all(coastal$EP[coastal$species %in% c("Bivalve_small", "Bivalve_large")] == "EP4"))
})

has_prey <- function(d, adj, who) rowSums(adj[who, , drop = FALSE]) > 0

test_that("the consumers #49 and #50 named as prey-less now have prey", {
  simple <- read_example("trait_foodweb_simple.csv")
  expect_true(has_prey(simple, construct_trait_foodweb(simple), "Zooplankton"))

  marine <- read_example("trait_foodweb_marine_invertebrates.csv")
  expect_true(all(has_prey(marine, construct_trait_foodweb(marine),
                           c("Copepod", "Amphipod", "Barnacle"))))

  coastal <- read_example("trait_foodweb_coastal_ecosystem.csv")
  named <- c("Protozoa", "Copepod_small", "Cladoceran", "Seal_grey")
  expect_true(all(has_prey(coastal, construct_trait_foodweb(coastal), named)))
  # The original size rule still leaves them without prey.
  expect_false(any(has_prey(coastal, construct_trait_foodweb(coastal, extended_sizes = FALSE),
                            c("Copepod_small", "Seal_grey"))))
})

test_that("burrowing filter and deposit feeders reach small prey (EP4 row)", {
  expect_equal(unname(EP_MS["EP4", ]), c(0.80, 0.80, 0.50, 0.20, 0.05, 0.05))
  coastal <- read_example("trait_foodweb_coastal_ecosystem.csv")
  adj <- construct_trait_foodweb(coastal)
  expect_true(all(has_prey(coastal, adj, c("Bacteria", "Bivalve_small"))))
  rownames(adj) <- colnames(adj) <- coastal$species
  expect_equal(adj["Bivalve_small", "Phytoplankton_diatom"], 1)
  consumers <- coastal$species[coastal$FS != "FS0"]
  expect_true(all(has_prey(coastal, adj, consumers)))
})
