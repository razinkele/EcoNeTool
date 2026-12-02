# Unit tests for route_trait_databases() - taxonomy routing must never crash
# on NULL/NA/empty WoRMS taxonomy (deep-analysis #8/#10).

source_app_dependencies()

test_that("fish route queries FishBase and skips invert DBs", {
  f <- route_trait_databases("chordata", "actinopterygii", TRUE, TRUE)
  expect_true(f$fishbase)
  expect_false(f$sealifebase)
  expect_false(f$maredat)
})

test_that("empty phylum (WoRMS timeout with NULL taxonomy) uses fallback, does not error", {
  # This is the #8 crash: success=TRUE but phylum is empty.
  expect_error(route_trait_databases("", "", NA, TRUE), NA)  # NA = expect no error
  f <- route_trait_databases("", "", NA, TRUE)
  expect_true(f$fishbase && f$sealifebase && f$biotic)  # fallback = try everything
})

test_that("NULL phylum does not error and routes to fallback", {
  expect_error(route_trait_databases(NULL, NULL, NULL, TRUE), NA)
  f <- route_trait_databases(NULL, NULL, NULL, TRUE)
  expect_true(f$fishbase && f$sealifebase)
})

test_that("NA isMarine on a phyto route does not error and does not force freshwater", {
  # This is the #10 crash: is_marine == FALSE with is_marine = NA -> if(NA).
  expect_error(route_trait_databases("bacillariophyta", "bacillariophyceae", NA, TRUE), NA)
  f <- route_trait_databases("bacillariophyta", "bacillariophyceae", NA, TRUE)
  expect_false(f$freshwater)   # NA marine != FALSE, so not freshwater
  expect_true(f$ptdb)
})

test_that("freshwater phyto (isMarine FALSE) adds freshwater source", {
  f <- route_trait_databases("chlorophyta", "chlorophyceae", FALSE, TRUE)
  expect_true(f$freshwater)
})

test_that("worms_ok FALSE uses fallback regardless of taxonomy", {
  f <- route_trait_databases("chordata", "actinopterygii", TRUE, FALSE)
  expect_true(f$fishbase && f$sealifebase && f$maredat && f$ptdb)
})

test_that("anthozoa invertebrate also flags coral", {
  f <- route_trait_databases("cnidaria", "anthozoa", TRUE, TRUE)
  expect_true(f$sealifebase && f$coral)
})

test_that("polychaeta invertebrate also flags polytraits", {
  f <- route_trait_databases("annelida", "polychaeta", TRUE, TRUE)
  expect_true(f$sealifebase && f$polytraits)
})

test_that("zooplankton route (non-invert phylum) queries MAREDAT and SeaLifeBase", {
  # Chaetognatha phylum is NOT in the invertebrate-phyla list, so it reaches the
  # zooplankton class branch. (Copepods are arthropoda: they route as inverts
  # and get MAREDAT added there - see the copepod test below.)
  f <- route_trait_databases("chaetognatha", "chaetognatha", TRUE, TRUE)
  expect_true(f$maredat && f$sealifebase)
})

test_that("copepods and ostracods (arthropoda) also query MAREDAT, keeping invert sources", {
  # WoRMS classes copepods/ostracods under phylum Arthropoda, so the invertebrate
  # branch matched first and MAREDAT (the zooplankton database) was never asked.
  for (cls in c("copepoda", "ostracoda")) {
    f <- route_trait_databases("arthropoda", cls, TRUE, TRUE)
    expect_true(f$maredat, info = cls)
    expect_true(f$sealifebase && f$biotic, info = cls)  # benthic species keep their sources
  }
  # Benthic arthropods are unchanged.
  expect_false(route_trait_databases("arthropoda", "malacostraca", TRUE, TRUE)$maredat)
})

test_that("order-level zooplankton (water fleas, mysids, krill) also query MAREDAT", {
  # WoRMS ranks these as orders, not classes: water fleas are Anomopoda / Ctenopoda /
  # Onychopoda / Haplopoda (WoRMS has no "Cladocera" rank), mysids are Mysida and krill
  # Euphausiacea, all inside Branchiopoda / Malacostraca. Classes alone cannot see them.
  cases <- list(c("branchiopoda", "anomopoda"),   # Daphnia, Bosmina
                c("branchiopoda", "ctenopoda"),   # Penilia
                c("branchiopoda", "onychopoda"),  # Podon, Evadne, Cercopagis
                c("branchiopoda", "haplopoda"),   # Leptodora
                c("malacostraca", "mysida"),      # Neomysis
                c("malacostraca", "euphausiacea"))  # Euphausia, Thysanoessa
  for (cs in cases) {
    f <- route_trait_databases("arthropoda", cs[1], TRUE, TRUE, order = cs[2])
    expect_true(f$maredat, info = cs[2])
    expect_true(f$sealifebase && f$biotic, info = cs[2])
  }
  # Order matching is case-insensitive (WoRMS returns "Mysida").
  expect_true(route_trait_databases("Arthropoda", "Malacostraca", TRUE, TRUE, order = "Mysida")$maredat)
  # Benthic orders in the same classes stay off MAREDAT; clam shrimps share the
  # Diplostraca superorder with water fleas but are not plankton.
  for (o in c("amphipoda", "decapoda", "isopoda", "spinicaudata")) {
    expect_false(route_trait_databases("arthropoda", "malacostraca", TRUE, TRUE, order = o)$maredat, info = o)
  }
  # order is optional: existing callers and NA/NULL order are unaffected.
  expect_false(route_trait_databases("arthropoda", "malacostraca", TRUE, TRUE)$maredat)
  expect_false(route_trait_databases("arthropoda", "malacostraca", TRUE, TRUE, order = NA)$maredat)
  expect_false(route_trait_databases("arthropoda", "malacostraca", TRUE, TRUE, order = NULL)$maredat)
})

test_that("lookup_species_traits passes the WoRMS order to the router", {
  src <- readLines(app_path("R/functions/trait_lookup/orchestrator.R"), warn = FALSE)
  call_at <- grep("route_trait_databases(", src, fixed = TRUE)
  call_at <- call_at[!grepl("<- function", src[call_at], fixed = TRUE)]
  expect_length(call_at, 1)
  call_src <- paste(src[call_at:(call_at + 6)], collapse = "\n")
  expect_true(grepl("order = raw_traits$worms$order", call_src, fixed = TRUE))
})

# ---------------------------------------------------------------------------
# F73 (D2c): the Trait Research "Databases" checkboxes select databases.
# ---------------------------------------------------------------------------

all_flags_true <- function() {
  f <- route_trait_databases(NULL, NULL, NULL, FALSE)  # fallback = try everything
  f[] <- lapply(f, function(x) TRUE)
  f
}

test_that("is_database_subset is FALSE for NULL or the full wired set", {
  expect_false(is_database_subset(NULL))
  expect_false(is_database_subset(TRAIT_RESEARCH_DATABASES))
  expect_false(is_database_subset(rev(TRAIT_RESEARCH_DATABASES)))
  expect_true(is_database_subset(c("worms", "fishbase")))
  expect_true(is_database_subset(character(0)))  # nothing ticked
})

test_that("apply_database_selection gates mapped flags and leaves unmapped ones alone", {
  f <- apply_database_selection(all_flags_true(), c("worms"))
  expect_true(f$worms_attrs)
  for (key in c("fishbase", "sealifebase", "biotic", "freshwater", "maredat", "ptdb", "algaebase")) {
    expect_false(f[[key]], info = key)
  }
  expect_true(f$bvol)        # unmapped: routing-only
  expect_true(f$polytraits)

  none <- apply_database_selection(all_flags_true(), character(0))
  expect_false(none$worms_attrs)
  expect_false(none$fishbase)

  expect_identical(apply_database_selection(all_flags_true(), NULL), all_flags_true())
})

# A stubbed pipeline (same pattern as test-trait-provenance.R): every lookup
# reports "not found" unless a test overrides it, so this runs offline.
with_stubbed_globals <- function(fns, code) {
  old <- mget(names(fns), envir = globalenv(), ifnotfound = list(NULL))
  on.exit({
    for (nm in names(fns)) {
      if (is.null(old[[nm]])) {
        if (exists(nm, envir = globalenv(), inherits = FALSE)) rm(list = nm, envir = globalenv())
      } else {
        assign(nm, old[[nm]], envir = globalenv())
      }
    }
  }, add = TRUE)
  for (nm in names(fns)) assign(nm, fns[[nm]], envir = globalenv())
  force(code)
}

routing_stubs <- function(calls) {
  not_found <- function(...) list(success = FALSE, traits = list())
  lookups <- c("lookup_ontology_traits", "lookup_sealifebase_traits", "lookup_biotic_traits",
               "lookup_maredat_traits", "lookup_ptdb_traits", "lookup_algaebase_traits",
               "lookup_freshwaterecology_traits", "lookup_blacksea_traits", "lookup_arctic_traits",
               "lookup_cefas_traits", "lookup_coral_traits", "lookup_pelagic_traits",
               "lookup_worms_traits_api", "lookup_polytraits", "lookup_emodnet_traits",
               "lookup_obis_traits", "lookup_traitbank")
  stubs <- stats::setNames(rep(list(not_found), length(lookups)), lookups)
  c(stubs, list(
    lookup_worms_traits = function(...) {
      list(success = TRUE, traits = list(
        phylum = "Chordata", class = "Actinopteri", order = "Gadiformes", family = "Gadidae",
        genus = "Gadus", aphia_id = 126436L, isMarine = TRUE
      ))
    },
    lookup_fishbase_traits = function(...) {
      calls$fishbase <- calls$fishbase + 1L
      list(success = TRUE, traits = list(max_length = 150))
    },
    # A complete offline row sourced from FishBase.
    lookup_offline_traits = function(...) {
      calls$offline <- calls$offline + 1L
      data.frame(species = "Gadus morhua", MS = "MS6", FS = "FS1", MB = "MB5", EP = "EP2",
                 PR = "PR0", primary_source = "fishbase", stringsAsFactors = FALSE)
    },
    lookup_bvol_traits = function(...) NULL,
    lookup_species_enriched_traits = function(...) NULL,
    apply_ml_fallback = function(harmonized_traits, raw_traits, verbose = FALSE) harmonized_traits,
    apply_phylogenetic_imputation = function(species_name, current_traits, ...) current_traits
  ))
}

run_routed <- function(databases, cache_dir = NULL) {
  calls <- new.env()
  calls$fishbase <- 0L
  calls$offline <- 0L
  res <- with_stubbed_globals(
    routing_stubs(calls),
    suppressWarnings(suppressMessages(
      lookup_species_traits("Gadus morhua", cache_dir = cache_dir, databases = databases)
    ))
  )
  list(res = res, fishbase = calls$fishbase, offline = calls$offline)
}

test_that("only WoRMS ticked: no FishBase lookup and no FishBase-sourced offline row (F73)", {
  out <- run_routed(databases = c("worms"))
  expect_identical(out$fishbase, 0L)
  expect_identical(out$offline, 0L)  # the offline DB aggregates every source
  expect_false(grepl("fishbase", out$res$source, ignore.case = TRUE))
  src_cols <- grep("_source$", names(out$res), value = TRUE)
  expect_false(any(grepl("FishBase", unlist(out$res[src_cols]), fixed = TRUE)))
})

test_that("the full set (or NULL) keeps today's routing and the offline DB", {
  full <- run_routed(databases = TRAIT_RESEARCH_DATABASES)
  expect_identical(full$offline, 1L)
  expect_match(full$res$source, "offline:fishbase")

  legacy <- run_routed(databases = NULL)
  expect_identical(legacy$offline, 1L)
})

test_that("a subset lookup never writes the shared trait cache", {
  cache_dir <- tempfile("taxonomy_")
  dir.create(cache_dir)
  on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)
  run_routed(databases = c("worms", "fishbase"), cache_dir = cache_dir)
  expect_length(list.files(cache_dir), 0)
})
