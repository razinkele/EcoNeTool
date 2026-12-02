# EcoNeTool #21: two source-vocabulary problems fixed with text-overriding
# taxon rules (harmonization-v6).

source_app_dependencies()

tax <- function(phylum, class) list(phylum = phylum, class = class)

test_that("Btrait 'Exoskeleton' on a bivalve or gastropod is a hard shell (PR6), not PR4 (#21)", {
  expect_identical(harmonize_protection("Exoskeleton", tax("Mollusca", "Bivalvia")), "PR6")
  expect_identical(harmonize_protection("Exoskeleton", tax("Mollusca", "Gastropoda")), "PR6")
})

test_that("the mollusc shell rule needs the 'exoskeleton' text (#21)", {
  # Other mollusc text is unchanged: soft-bodied still wins.
  expect_identical(harmonize_protection("soft bodied", tax("Mollusca", "Gastropoda")), "PR0")
  # Cephalopods are excluded.
  expect_false(identical(harmonize_protection("Exoskeleton", tax("Mollusca", "Cephalopoda")), "PR6"))
})

test_that("arthropod 'Exoskeleton' stays PR4 (#21)", {
  expect_identical(harmonize_protection("Exoskeleton", tax("Arthropoda", "Copepoda")), "PR4")
})

test_that("scyphozoan and cubozoan medusae drift (MB2) whatever the text says (#21)", {
  expect_identical(harmonize_mobility("swimmer", NULL, tax("Cnidaria", "Scyphozoa")), "MB2")
  expect_identical(harmonize_mobility("swimmer", NULL, tax("Cnidaria", "Cubozoa")), "MB2")
  detail <- harmonize_mobility_detail("swimmer", NULL, tax("Cnidaria", "Scyphozoa"))
  expect_identical(detail$basis, "taxon")
})

test_that("other taxa keep their mobility text (#21)", {
  expect_identical(harmonize_mobility("swimmer", NULL, tax("Cnidaria", "Hydrozoa")), "MB5")
  expect_identical(harmonize_mobility("swimmer", NULL, tax("Chordata", "Teleostei")), "MB5")
})

test_that("only mobility and protection rules carry override_text (#21)", {
  rules <- get_trait_vocab()$taxon_rules
  with_override <- names(Filter(function(rs) any(vapply(rs, function(r) isTRUE(r$override_text), logical(1))), rules))
  expect_setequal(with_override, c("mobility", "protection"))
})
