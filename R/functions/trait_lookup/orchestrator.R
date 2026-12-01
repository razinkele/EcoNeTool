# =============================================================================
# TRAIT LOOKUP - Main Orchestrator
# =============================================================================
# Main workflow: lookup_species_traits() queries databases and harmonizes results.
# Part of the trait_lookup module (split from trait_lookup.R)
# =============================================================================

# Automated Trait Lookup System
# Implements best-practice workflow for trait-based food web construction
# Database hierarchy: WoRMS -> FishBase -> BIOTIC -> MAREDAT -> PTDB -> TraitBank

# Required packages: httr, jsonlite, rfishbase, worrms
# Note: Some functions require existing taxonomic_api_utils.R

# =============================================================================
# DEPENDENCIES (loaded by app.R before this file)
# =============================================================================
# - validation_utils.R: %||%, with_timeout(), is_valid_value(), safe_get()
# - harmonization_config.R: HARMONIZATION_CONFIG
#
# DO NOT source these here - they are loaded in app.R to prevent circular deps
# If running standalone, source them first:
#   source("R/functions/validation_utils.R")
#   source("R/config/harmonization_config.R")
# =============================================================================

# Verify HARMONIZATION_CONFIG exists (loaded by app.R)
if (!exists("HARMONIZATION_CONFIG")) {
  warning("HARMONIZATION_CONFIG not found. Loading from config file...")
  cfg_file <- app_path("R/config/harmonization_config.R")
  if (file.exists(cfg_file)) {
    source(cfg_file)
  } else {
    stop(sprintf("Cannot find harmonization_config.R (looked in %s)", cfg_file))
  }
}

# ============================================================================
# HIERARCHICAL WORKFLOW ORCHESTRATOR
# ============================================================================

# Vocab gate state: warn once per process, not once per species.
.offline_vocab_gate <- new.env(parent = emptyenv())
.offline_vocab_gate$warned <- FALSE

#' Reset the once-per-process offline vocab warning (tests)
reset_offline_vocab_gate <- function() {
  .offline_vocab_gate$warned <- FALSE
  invisible(TRUE)
}

#' Trait-vocabulary status of an offline trait DB (for the DB status panel)
#'
#' Reads metadata.trait_vocab_version defensively: no metadata table, or no
#' stamp row, counts as "none". The status panel shows `message`, so an admin
#' sees that the mandatory rebuild is pending even though the gate's warning
#' in lookup_offline_traits() never reaches production logs.
#'
#' @param db_path Path to the offline SQLite DB (must exist).
#' @return list(ok, version, message): ok is TRUE when the DB's vocabulary is
#'   current_trait_vocab_version(); version is the stamp as character or
#'   "none"; message is "Available" or
#'   "Rebuild required (trait vocabulary v<X>, app uses v<Y>)".
offline_db_vocab_status <- function(db_path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  version <- "none"
  if (DBI::dbExistsTable(con, "metadata")) {
    row <- DBI::dbGetQuery(con, "SELECT value FROM metadata WHERE key = 'trait_vocab_version'")
    if (nrow(row) > 0 && !is.na(row$value[1]) && nzchar(row$value[1])) {
      version <- as.character(row$value[1])
    }
  }
  app_version <- as.character(current_trait_vocab_version())
  ok <- identical(version, app_version)
  message <- if (ok) {
    "Available"
  } else {
    sprintf("Rebuild required (trait vocabulary %s, app uses v%s)",
            if (identical(version, "none")) "none" else paste0("v", version), app_version)
  }
  list(ok = ok, version = version, message = message)
}

#' Quick lookup from offline pre-computed trait database
#'
#' A DB whose metadata.trait_vocab_version is missing or differs from
#' current_trait_vocab_version() holds codes in another vocabulary (e.g. a
#' pre-v2 build: MB2 = burrower) and is skipped - with one warning per
#' process - until it is rebuilt; lookups then fall back to the live APIs.
#'
#' @param species_name Scientific name
#' @param db_path Path to the offline SQLite database. The default resolves
#'   through app_path(), so it is found from any working directory (F24).
#' @return Data frame row with trait codes, or NULL if not found
lookup_offline_traits <- function(species_name, db_path = app_path("cache/offline_traits.db")) {
  if (!file.exists(db_path)) return(NULL)

  if (!requireNamespace("RSQLite", quietly = TRUE)) {
    message("  [OFFLINE] RSQLite not installed - offline database unavailable. Install: install.packages('RSQLite')")
    return(NULL)
  }

  tryCatch({
    con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
    on.exit(DBI::dbDisconnect(con))

    # Migrate schema if needed (adds new columns without losing data)
    if (exists("migrate_offline_schema", mode = "function")) {
      migrate_offline_schema(con)
    }

    # Vocab gate: never serve codes written in another trait vocabulary.
    vocab_row <- DBI::dbGetQuery(con, "SELECT value FROM metadata WHERE key = 'trait_vocab_version'")
    db_vocab <- if (nrow(vocab_row) > 0) vocab_row$value[1] else "none"
    if (!identical(db_vocab, as.character(current_trait_vocab_version()))) {
      if (!isTRUE(.offline_vocab_gate$warned)) {
        .offline_vocab_gate$warned <- TRUE
        warning(sprintf("[offline] DB vocab v%s != config v%s; rebuild required, offline DB skipped",
                        db_vocab, current_trait_vocab_version()), call. = FALSE)
      }
      return(NULL)
    }

    # Check staleness
    meta <- DBI::dbGetQuery(con, "SELECT value FROM metadata WHERE key = 'build_timestamp'")
    if (nrow(meta) > 0) {
      build_time <- as.POSIXct(meta$value[1])
      age_days <- as.numeric(difftime(Sys.time(), build_time, units = "days"))
      if (age_days > 90) {
        message("  [OFFLINE] Warning: trait database is ", round(age_days),
                " days old. Re-run build_offline_trait_db.R to update.")
      }
    }

    # Defensive SELECT: build the column list from what the DB actually
    # has, so old offline_traits.db files (pre-PR8b schema, no RS/TT/ST
    # columns) and new ones (with the extended modality columns) both
    # work. Pre-PR8b a wider SELECT errored at runtime ("no such column:
    # RS") and silently fell through to API lookups.
    core_cols <- c("species", "aphia_id", "functional_group",
                   "MS", "FS", "MB", "EP", "PR",
                   "MS_confidence", "FS_confidence", "MB_confidence",
                   "EP_confidence", "PR_confidence",
                   "primary_source", "region", "notes")
    extended_cols <- c("RS", "TT", "ST",
                       "RS_confidence", "TT_confidence", "ST_confidence")
    db_cols <- DBI::dbListFields(con, "species_traits")
    sel_cols <- c(core_cols, intersect(extended_cols, db_cols))
    result <- DBI::dbGetQuery(con, paste0(
      "SELECT ", paste(sel_cols, collapse = ", "),
      " FROM species_traits WHERE species = ?"),
      params = list(species_name))

    if (nrow(result) == 0) return(NULL)
    return(result[1, ])
  }, error = function(e) {
    warning("Offline trait database error: ", e$message,
            " - falling back to API lookups. Re-run build_offline_trait_db.R to rebuild.")
    return(NULL)
  })
}

#' Assign a harmonized trait only when the harmoniser actually resolved it
#'
#' RS/TT/ST are written by several sources in a fixed order (BlackSea ->
#' ArcticTraits -> Cefas -> CoralTraits -> WoRMS_Traits -> PolyTraits). Guarding
#' only on "the raw field was non-NULL" meant a later source carrying free text
#' the harmoniser cannot map wrote NA over a code an earlier source had already
#' resolved, and rewrote <trait>_source to itself - so the row advertised a
#' provenance for a value that source never produced.
#'
#' Last-writer-wins still holds between sources that DO resolve; only
#' unresolved writes are suppressed. Every trait code in the pipeline is
#' assigned through here, so `<trait>_source` and `<trait>_method` are set at
#' assignment time (spec C3.1), never inferred afterwards.
#'
#' @param result The one-row result frame being assembled.
#' @param trait Trait column name, e.g. "RS".
#' @param value The harmonised value; NULL, NA, "" or length != 1 count as
#'   unresolved.
#' @param source Provenance label to record alongside a resolved value.
#' @param method How the value was decided: "observed", "rule", "default",
#'   "ml" or "phylo" (see R/functions/trait_lookup/provenance.R).
#' @return `result`, modified only when `value` resolved.
#' @export
assign_trait_if_resolved <- function(result, trait, value, source, method = "observed") {
  if (length(value) != 1L || is.na(value) || !nzchar(as.character(value))) {
    return(result)
  }
  result[[trait]] <- as.character(value)
  result[[paste0(trait, "_source")]] <- source
  result[[paste0(trait, "_method")]] <- method
  result
}

#' Decide which trait databases to query for a taxon
#'
#' Pure routing helper extracted from lookup_species_traits(). Inputs are
#' normalized scalars so the taxonomy comparisons cannot crash: a WoRMS timeout
#' that returns success=TRUE with NULL phylum (#8) or NA isMarine (#10) used to
#' hit `phylum == "chordata" && ...` / `if (is_marine == FALSE)` and error on
#' R >= 4.3. Empty phylum or worms_ok = FALSE -> fallback (query everything).
#'
#' @param phylum lowercase phylum string, or NULL/NA ("" treated as unknown)
#' @param class lowercase class string, or NULL/NA
#' @param is_marine logical / NA / NULL from WoRMS
#' @param worms_ok TRUE if the WoRMS classification lookup succeeded
#' @param order lowercase order string, or NULL/NA (optional; lets order-ranked
#'   zooplankton such as mysids, krill and water fleas reach MAREDAT)
#' @return named list of logical query_* flags
#' @export
route_trait_databases <- function(phylum, class, is_marine, worms_ok, order = NULL) {
  flags <- list(
    fishbase = FALSE, sealifebase = FALSE, biotic = FALSE, freshwater = FALSE,
    maredat = FALSE, ptdb = FALSE, algaebase = FALSE, species_enriched = FALSE,
    bvol = FALSE, coral = FALSE, blacksea = FALSE, arctic = FALSE, cefas = FALSE,
    pelagic = FALSE, polytraits = FALSE, emodnet = FALSE, obis = FALSE,
    traitbank = FALSE, worms_attrs = FALSE
  )

  phylum <- if (length(phylum) == 1 && !is.na(phylum)) tolower(phylum) else ""
  class <- if (length(class) == 1 && !is.na(class)) tolower(class) else ""
  order <- if (length(order) == 1 && !is.na(order)) tolower(order) else ""

  fallback <- function() {
    for (k in c("fishbase", "sealifebase", "biotic", "freshwater", "maredat",
                "ptdb", "algaebase", "blacksea", "arctic", "cefas", "coral",
                "pelagic", "worms_attrs", "obis", "traitbank")) {
      flags[[k]] <<- TRUE
    }
    flags
  }

  if (!isTRUE(worms_ok) || !nzchar(phylum)) {
    return(fallback())
  }

  flags$worms_attrs <- TRUE
  fish_classes <- c("actinopterygii", "actinopteri", "elasmobranchii", "holocephali",
                    "myxini", "petromyzonti", "teleostei", "chondrichthyes", "osteichthyes")
  invert_phyla <- c("mollusca", "arthropoda", "annelida", "echinodermata", "cnidaria",
                    "porifera", "platyhelminthes", "nematoda", "bryozoa", "brachiopoda",
                    "nemertea", "sipuncula")
  zoo_classes <- c("copepoda", "cladocera", "ostracoda", "mysida", "euphausiacea",
                   "chaetognatha", "appendicularia", "thaliacea")
  # WoRMS ranks these as orders inside Branchiopoda / Malacostraca. It has no
  # "Cladocera" rank: water fleas are the four orders below (superorder
  # Diplostraca, which also holds the non-planktonic clam shrimps).
  zoo_orders <- c("anomopoda", "ctenopoda", "onychopoda", "haplopoda",
                  "mysida", "euphausiacea")
  phyto_phyla <- c("chlorophyta", "ochrophyta", "rhodophyta", "cyanobacteria",
                   "bacillariophyta", "dinoflagellata", "haptophyta", "cryptophyta",
                   "euglenozoa", "charophyta", "myzozoa", "miozoa")

  if (phylum == "chordata" && class %in% fish_classes) {
    flags$fishbase <- TRUE
    flags$pelagic <- TRUE
  } else if (phylum == "chordata" && class %in% c("mammalia", "ascidiacea")) {
    flags$sealifebase <- TRUE
  } else if (phylum == "chordata" && class == "aves") {
    # limited data; taxonomy known but no source flagged
  } else if (phylum %in% invert_phyla) {
    flags$sealifebase <- TRUE
    flags$species_enriched <- TRUE
    flags$biotic <- TRUE
    flags$cefas <- TRUE
    flags$blacksea <- TRUE
    flags$arctic <- TRUE
    flags$emodnet <- TRUE
    if (class == "anthozoa") flags$coral <- TRUE
    if (class == "polychaeta") flags$polytraits <- TRUE
    # Copepods and ostracods are arthropods in WoRMS, so they land here before
    # the zooplankton branch below; ask MAREDAT too (benthic sources stay on).
    if (class %in% zoo_classes || order %in% zoo_orders) flags$maredat <- TRUE
  } else if (class %in% zoo_classes) {
    flags$maredat <- TRUE
    flags$sealifebase <- TRUE
  } else if (phylum %in% phyto_phyla || grepl("phyceae", class)) {
    flags$bvol <- TRUE
    flags$ptdb <- TRUE
    flags$algaebase <- TRUE
    if (phylum %in% c("rhodophyta", "ochrophyta", "chlorophyta") &&
          class %in% c("phaeophyceae", "florideophyceae", "ulvophyceae")) {
      flags$bvol <- FALSE
      flags$ptdb <- FALSE
    }
    if (isTRUE(is_marine == FALSE)) flags$freshwater <- TRUE
  } else if (class %in% c("oligochaeta", "hirudinea", "gastropoda") &&
               isTRUE(is_marine == FALSE)) {
    flags$freshwater <- TRUE
    flags$biotic <- TRUE
  } else {
    flags$sealifebase <- TRUE
    flags$biotic <- TRUE
    flags$freshwater <- TRUE
  }

  flags
}

# Databases the Trait Research "Databases" checkboxes can select (F73), mapped
# to the routing flag each one gates. WoRMS taxonomy is always
# used; the "worms" key gates only the WoRMS attribute lookup. Route flags not
# listed here (bvol, polytraits, obis, ...) stay routing-only.
TRAIT_RESEARCH_DATABASE_FLAGS <- c(
  worms = "worms_attrs", fishbase = "fishbase", sealifebase = "sealifebase",
  biotic = "biotic", freshwater = "freshwater", maredat = "maredat",
  ptdb = "ptdb", algaebase = "algaebase"
)
TRAIT_RESEARCH_DATABASES <- names(TRAIT_RESEARCH_DATABASE_FLAGS)

#' Is a database selection narrower than the full wired set?
#'
#' NULL means "no selection made" (every caller outside the Trait Research
#' tab) and is not a subset. `character(0)` (nothing ticked) is a subset.
#'
#' @param databases Character vector of selected keys, or NULL.
#' @return Logical scalar.
#' @keywords internal
is_database_subset <- function(databases) {
  !is.null(databases) && !all(TRAIT_RESEARCH_DATABASES %in% databases)
}

#' Turn off the route flags of databases that are not selected
#'
#' @param flags Named list of routing flags (route_trait_databases).
#' @param databases Character vector of selected keys, or NULL (no change).
#' @return `flags` with each unselected mapped flag set to FALSE.
#' @keywords internal
apply_database_selection <- function(flags, databases) {
  if (is.null(databases)) return(flags)
  for (key in TRAIT_RESEARCH_DATABASES) {
    flag <- TRAIT_RESEARCH_DATABASE_FLAGS[[key]]
    if (!key %in% databases) flags[[flag]] <- FALSE
  }
  flags
}

#' Automated trait lookup using hierarchical database workflow
#'
#' @param species_name Scientific name
#' @param biotic_file Path to BIOTIC CSV (optional)
#' @param maredat_file Path to MAREDAT CSV (optional)
#' @param ptdb_file Path to PTDB CSV (optional)
#' @param cache_dir Directory for caching results (optional)
#' @param databases Keys from TRAIT_RESEARCH_DATABASES to query, or NULL for
#'   all (F73). A narrower selection skips the offline DB (it aggregates every
#'   source) and the trait cache (a subset result must never be served to, or
#'   stored for, a full lookup). Without a cache, phylogenetic imputation is
#'   skipped too.
#' @return Data frame with harmonized trait codes
#' @export
lookup_species_traits <- function(species_name,
                                  biotic_file = NULL,
                                  maredat_file = NULL,
                                  ptdb_file = NULL,
                                  cache_dir = NULL,
                                  databases = NULL) {

  db_subset <- is_database_subset(databases)
  if (db_subset) cache_dir <- NULL

  # Check cache first. read_cache_field validates envelope shape + freshness, so
  # a classify_species_api {data,...} file colliding on the same name is treated
  # as a miss instead of returning NULL traits (deep-analysis #4). The config
  # hash makes a row harmonized under another session's settings a miss (F72).
  if (!is.null(cache_dir) && dir.exists(cache_dir)) {
    cache_file <- file.path(cache_dir, paste0(gsub(" ", "_", species_name), ".rds"))
    cached_traits <- read_cache_field(cache_file, "traits", config_hash = harm_config_hash(),
                                      vocab_version = current_trait_vocab_version())
    if (!is.null(cached_traits)) {
      message("Using cached traits for ", species_name)
      return(cached_traits)
    }
  }

  message("\n\u2554\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2557")
  message("\u2551 TRAIT LOOKUP: ", species_name, paste(rep(" ", max(0, 47 - nchar(species_name))), collapse = ""), "\u2551")
  message("\u2560\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2563")
  message("\u2551 Target Traits:                                                 \u2551")
  message("\u2551   MS (Max Size) - Size class (MS1-MS7)                        \u2551")
  message("\u2551   FS (Foraging Strategy) - Feeding mode (FS0-FS7)             \u2551")
  message("\u2551   MB (Mobility) - Movement capability (MB1-MB5)               \u2551")
  message("\u2551   EP (Environmental Position) - EP1=Pelagic to EP4=Endobenthic\u2551")
  message("\u2551   PR (Predator Resistance) - Protection (PR0-PR8)             \u2551")
  message("\u255a\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u255d")

  # Initialize result with expanded trait columns
  result <- data.frame(
    species = species_name,
    MS = NA_character_, FS = NA_character_, MB = NA_character_,
    EP = NA_character_, PR = NA_character_,
    RS = NA_character_, TT = NA_character_, ST = NA_character_,
    trophic_level = NA_real_, depth_min = NA_real_, depth_max = NA_real_,
    is_hab = NA, longevity_years = NA_real_, growth_rate = NA_character_,
    body_shape = NA_character_, phyto_motility = NA_character_,
    phyto_growth_form = NA_character_,
    source = NA_character_, confidence = NA_character_,
    MS_confidence = NA_real_, FS_confidence = NA_real_,
    MB_confidence = NA_real_, EP_confidence = NA_real_,
    PR_confidence = NA_real_, RS_confidence = NA_real_,
    TT_confidence = NA_real_, ST_confidence = NA_real_,
    MS_source = NA_character_, FS_source = NA_character_,
    MB_source = NA_character_, EP_source = NA_character_,
    PR_source = NA_character_, RS_source = NA_character_,
    TT_source = NA_character_, ST_source = NA_character_,
    MS_method = NA_character_, FS_method = NA_character_,
    MB_method = NA_character_, EP_method = NA_character_,
    PR_method = NA_character_, RS_method = NA_character_,
    TT_method = NA_character_, ST_method = NA_character_,
    imputation_method = "observed",
    stringsAsFactors = FALSE
  )

  # Collect raw traits from all sources
  raw_traits <- list()
  sources_used <- character()

  # Helper function to check if we have all needed raw data
  check_completeness <- function() {
    has_size <- !is.null(size_cm)
    has_feeding <- length(feeding_mode) > 0 || !is.null(trophic_level)
    has_mobility <- length(mobility_info) > 0 || !is.null(body_shape)
    has_habitat <- length(habitat_info) > 0 || !is.null(depth_min)
    has_protection <- length(protection_info) > 0

    list(
      complete = has_size && has_feeding && has_mobility && has_habitat,
      has_size = has_size,
      has_feeding = has_feeding,
      has_mobility = has_mobility,
      has_habitat = has_habitat,
      has_protection = has_protection
    )
  }

  # Start timing
  total_start <- Sys.time()

  # 1. WoRMS (taxonomy + basic habitat)
  message("\n[1/12] \U0001f30a WoRMS - Taxonomic classification...")
  db_start <- Sys.time()
  worms_data <- lookup_worms_traits(species_name)
  db_time <- round(as.numeric(difftime(Sys.time(), db_start, units = "secs")), 2)
  worms_ok <- !is.null(worms_data) && isTRUE(worms_data$success)
  # WoRMS can succeed (isMarine / AphiaID) without a classification when the
  # classification call timed out; such a row is degraded too.
  worms_classified <- worms_ok && !is.na(.scalar_chr(worms_data$traits$phylum))

  # Network lookups that failed with an error (not "not found"). A lookup
  # with any, or without a WoRMS classification, is degraded: it is cached
  # for 1 day instead of 30 and flagged in the results (spec C3.7). The
  # local files and the ontology also set `error` for "not found", so they
  # are not tracked.
  lookup_errors <- character()
  note_lookup <- function(label, res) {
    if (!is.null(res$error)) lookup_errors <<- c(lookup_errors, label)
    res
  }

  if (!is.null(worms_data) && isTRUE(worms_data$success)) {
    raw_traits$worms <- worms_data$traits
    sources_used <- c(sources_used, "WoRMS")
    message("  \u2713 SUCCESS (", db_time, "s)")
    message("    \u2192 Phylum: ", raw_traits$worms$phylum)
    message("    \u2192 Class: ", raw_traits$worms$class)
    message("    \u2192 Order: ", raw_traits$worms$order)

    # Check if body size was extracted from WoRMS Traits Portal
    if (!is.null(raw_traits$worms$max_length_cm) && !is.na(raw_traits$worms$max_length_cm)) {
      message("    \u2192 Max Length: ", raw_traits$worms$max_length_cm, " cm (from WoRMS Traits Portal) [\u2192 MS]")
    } else {
      message("    \u2192 Provides: Taxonomic context for inference rules")
    }
  } else {
    message("  \u2717 FAILED (", db_time, "s) - Species not found in WoRMS")
  }

  # 2. Ontology Traits (fuzzy-scored semantic traits)
  message("\n[2/12] \U0001f3f7\ufe0f  Ontology - Fuzzy trait profiles...")
  db_start <- Sys.time()

  # Try to lookup by AphiaID if available, otherwise by name
  aphia_id_for_lookup <- if (!is.null(worms_data) && isTRUE(worms_data$success) && !is.null(raw_traits$worms$aphia_id)) {
    raw_traits$worms$aphia_id
  } else {
    NULL
  }

  ontology_data <- lookup_ontology_traits(
    species_name = species_name,
    aphia_id = aphia_id_for_lookup
  )
  db_time <- round(as.numeric(difftime(Sys.time(), db_start, units = "secs")), 2)

  if (isTRUE(ontology_data$success)) {
    raw_traits$ontology <- ontology_data$traits
    sources_used <- c(sources_used, "Ontology")
    message("  \u2713 SUCCESS (", db_time, "s)")
    message("    \u2192 Trait records: ", ontology_data$n_traits)

    # Summarize trait categories
    if (length(ontology_data$trait_summary) > 0) {
      for (cat_name in names(ontology_data$trait_summary)) {
        message("    \u2192 ", cat_name, ": ", ontology_data$trait_summary[[cat_name]], " modalities")
      }
    }

    # Extract primary feeding mode if available
    primary_feeding <- extract_primary_feeding(ontology_data$traits)
    if (!is.na(primary_feeding$modality)) {
      message("    \u2192 Primary feeding: ", primary_feeding$modality,
              " (score=", primary_feeding$score, ") [\u2192 FS]")
    }
  } else {
    message("  \u2717 SKIPPED (", db_time, "s) - Species not in ontology database")
  }

  # Initialize variables for trait merging
  # Start with WoRMS Traits Portal data if available. Every size a database
  # reports is also recorded in size_candidates; before harmonisation one is
  # picked by database precedence (F28), whatever order the lookups ran in.
  size_cm <- NULL
  size_candidates <- list()
  if (!is.null(worms_data) && isTRUE(worms_data$success) && !is.null(raw_traits$worms$max_length_cm)) {
    size_cm <- raw_traits$worms$max_length_cm
    size_candidates$WoRMS <- size_cm
  }
  trophic_level <- NULL
  feeding_mode <- character()
  mobility_info <- character()
  habitat_info <- character()
  if (!is.null(worms_data) && isTRUE(worms_data$success) && !is.null(raw_traits$worms$habitat)) {
    habitat_info <- c(habitat_info, raw_traits$worms$habitat)
  }
  if (!is.null(worms_data) && isTRUE(worms_data$success) && !is.null(raw_traits$worms$functional_group)) {
    habitat_info <- c(habitat_info, raw_traits$worms$functional_group)
  }
  protection_info <- character()
  body_shape <- NULL
  depth_min <- NULL
  depth_max <- NULL

  # ═══════════════════════════════════════════════════════════════════════
  # STEP 0: Offline pre-computed trait database (instant lookup)
  # ═══════════════════════════════════════════════════════════════════════
  message("\n[0/12] Offline trait database check...")
  # The offline codes were harmonised at build time with the default
  # settings. A session with its own thresholds or patterns must not be
  # served them, so it skips the offline DB and harmonises live.
  # The offline DB also aggregates every source, so a narrowed database
  # selection skips it too (F73).
  offline <- if (db_subset) {
    message("  Skipped: only some databases are selected")
    NULL
  } else if (identical(harm_config_hash(), harm_default_config_hash())) {
    lookup_offline_traits(species_name)
  } else {
    message("  Skipped: this session's harmonization settings differ from the offline DB's defaults")
    NULL
  }
  offline_prefilled <- character()  # Track which traits came from offline

  # Live RS / TT / ST assignments must not replace an offline-prefilled trait:
  # the scoring step blanks every prefilled trait's confidence, so a live code
  # would otherwise carry the offline row's stored confidence.
  assign_live_trait <- function(result, trait, value, source, method = "observed") {
    if (trait %in% offline_prefilled) return(result)
    assign_trait_if_resolved(result, trait, value, source, method)
  }

  if (!is.null(offline)) {
    # Every code the row holds, with the row's database as its source, the
    # stored confidence (0.0 = unknown -> the source's weight) and its method
    # (F20). RS / TT / ST are read too (F22).
    offline_label <- offline_source_label(offline$primary_source)
    offline_method <- offline_trait_method(offline$primary_source)
    for (trait in TRAIT_COLUMNS) {
      if (!trait %in% names(offline) || is.na(offline[[trait]][1])) next
      result <- assign_trait_if_resolved(result, trait, offline[[trait]][1], offline_label, offline_method)
      result[[paste0(trait, "_confidence")]] <- offline_trait_confidence(offline, trait)
      offline_prefilled <- c(offline_prefilled, trait)
    }

    if (all(CORE_TRAIT_COLUMNS %in% offline_prefilled)) {
      message("  Complete traits found offline (source: ", offline$primary_source, ")")
      result$source <- paste0("offline:", offline$primary_source)
      overall <- overall_trait_confidence(result)
      result$overall_confidence <- overall$value
      result$confidence <- overall$label
      result$imputation_method <- aggregate_imputation_method(result)
      degraded <- !worms_classified
      result$degraded <- degraded

      # Cache result
      if (!is.null(cache_dir)) {
        dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
        cache_file <- file.path(cache_dir, paste0(gsub(" ", "_", species_name), ".rds"))
        # Offline-DB codes were harmonized at build time with the defaults.
        saveRDS(build_trait_cache_envelope(
          result, build_harmonized_block(result, raw_traits$worms, degraded),
          config_hash = harm_default_config_hash(), degraded = degraded
        ), cache_file)
      }

      total_time <- round(as.numeric(difftime(Sys.time(), total_start, units = "secs")), 2)
      message("\nTotal lookup time: ", total_time, " seconds (offline)")
      return(result)
    } else {
      message("  Partial traits found offline - will fill gaps via API lookups")
      message("  Pre-filled: ", paste(offline_prefilled, collapse = ", "))
    }
  } else {
    message("  No offline data available")
  }

  # ═══════════════════════════════════════════════════════════════════════
  # TAXONOMIC PRE-FILTERING - Smart database routing
  # ═══════════════════════════════════════════════════════════════════════

  # Determine which databases to query based on taxonomy
  query_fishbase <- FALSE
  query_sealifebase <- FALSE
  query_biotic <- FALSE
  query_bvol <- FALSE
  query_species_enriched <- FALSE
  query_freshwater <- FALSE
  query_maredat <- FALSE
  query_ptdb <- FALSE
  query_algaebase <- FALSE
  # query_shark removed (SHARK database not used)
  query_blacksea <- FALSE
  query_arctic <- FALSE
  query_cefas <- FALSE
  query_coral <- FALSE
  query_pelagic <- FALSE
  query_worms_attrs <- FALSE
  query_polytraits <- FALSE
  query_emodnet <- FALSE
  query_obis <- FALSE
  query_traitbank <- FALSE

  route_flags <- route_trait_databases(
    phylum = raw_traits$worms$phylum,
    class = raw_traits$worms$class,
    is_marine = raw_traits$worms$isMarine,
    worms_ok = worms_ok,
    order = raw_traits$worms$order
  )
  route_flags <- apply_database_selection(route_flags, databases)
  query_fishbase <- route_flags$fishbase
  query_sealifebase <- route_flags$sealifebase
  query_biotic <- route_flags$biotic
  query_freshwater <- route_flags$freshwater
  query_maredat <- route_flags$maredat
  query_ptdb <- route_flags$ptdb
  query_algaebase <- route_flags$algaebase
  query_species_enriched <- route_flags$species_enriched
  query_bvol <- route_flags$bvol
  query_coral <- route_flags$coral
  query_blacksea <- route_flags$blacksea
  query_arctic <- route_flags$arctic
  query_cefas <- route_flags$cefas
  query_pelagic <- route_flags$pelagic
  query_polytraits <- route_flags$polytraits
  query_emodnet <- route_flags$emodnet
  query_obis <- route_flags$obis
  query_traitbank <- route_flags$traitbank
  query_worms_attrs <- route_flags$worms_attrs
  if (worms_ok) {
    message("\n\U0001f3af SMART ROUTING based on taxonomy (",
            tolower(raw_traits$worms$phylum %||% "?"), "/",
            tolower(raw_traits$worms$class %||% "?"), ")")
  } else {
    warning("[routing] WoRMS classification failed - fallback mode (querying all sources)",
            call. = FALSE)
  }

  message("")  # Blank line

  # 2. FishBase (for fish) - ONLY IF TAXONOMICALLY APPROPRIATE
  if (query_fishbase) {
    message("\n[3/12] \U0001f41f FishBase - Fish morphology & ecology...")
    db_start <- Sys.time()
    fishbase_data <- note_lookup("FishBase", lookup_fishbase_traits(species_name))
    db_time <- round(as.numeric(difftime(Sys.time(), db_start, units = "secs")), 2)

    if (!is.null(fishbase_data) && isTRUE(fishbase_data$success)) {
      raw_traits$fishbase <- fishbase_data$traits
      sources_used <- c(sources_used, "FishBase")
      message("  \u2713 SUCCESS (", db_time, "s)")

      if (!is.null(fishbase_data$traits$max_length_cm)) {
        size_cm <- fishbase_data$traits$max_length_cm
        size_candidates$FishBase <- size_cm
        message("    \u2192 Max Length: ", size_cm, " cm [\u2192 MS]")
      }
      if (!is.null(fishbase_data$traits$trophic_level)) {
        trophic_level <- fishbase_data$traits$trophic_level
        message("    \u2192 Trophic Level: ", trophic_level, " [\u2192 FS]")
      }
      if (!is.null(fishbase_data$traits$feeding_type)) {
        feeding_mode <- c(feeding_mode, fishbase_data$traits$feeding_type)
        message("    \u2192 Feeding Type: ", fishbase_data$traits$feeding_type, " [\u2192 FS]")
      }
      if (!is.null(fishbase_data$traits$body_shape)) {
        body_shape <- fishbase_data$traits$body_shape
        message("    \u2192 Body Shape: ", body_shape, " [\u2192 MB]")
      }
      if (!is.null(fishbase_data$traits$depth_min)) {
        depth_min <- fishbase_data$traits$depth_min
        depth_max <- fishbase_data$traits$depth_max
        message("    \u2192 Depth Range: ", depth_min, "-", depth_max, " m [\u2192 EP]")
      }
      message("    \u2192 Provides: HIGH-PRIORITY data for MS, FS, MB, EP")
    } else {
      message("  \u2717 FAILED (", db_time, "s) - Not found in FishBase")
    }
  } else {
    message("\n[3/12] \U0001f41f FishBase - SKIPPED (not a fish based on taxonomy)")
  }

  # Check if we already have everything we need
  completeness <- check_completeness()
  if (completeness$complete) {
    message("\n\u26a1 EARLY EXIT: All required raw data collected!")
    message("   Skipping remaining databases to save time...")
    # Skip to harmonization
  } else {

  # 3. SeaLifeBase (for marine invertebrates)
  if (query_sealifebase) {
    message("\n[4/12] \U0001f41a SeaLifeBase - Marine invertebrate traits...")
    db_start <- Sys.time()
    sealifebase_data <- note_lookup("SeaLifeBase", lookup_sealifebase_traits(species_name))
    db_time <- round(as.numeric(difftime(Sys.time(), db_start, units = "secs")), 2)

    if (isTRUE(sealifebase_data$success)) {
      raw_traits$sealifebase <- sealifebase_data$traits
      sources_used <- c(sources_used, "SeaLifeBase")
      message("  \u2713 SUCCESS (", db_time, "s)")

      if (!is.null(sealifebase_data$traits$max_length_cm)) {
        size_candidates$SeaLifeBase <- sealifebase_data$traits$max_length_cm
        if (is.null(size_cm)) size_cm <- sealifebase_data$traits$max_length_cm
        message("    \u2192 Max Length: ", sealifebase_data$traits$max_length_cm, " cm [\u2192 MS]")
      }
      if (is.null(trophic_level) && !is.null(sealifebase_data$traits$trophic_level)) {
        trophic_level <- sealifebase_data$traits$trophic_level
        message("    \u2192 Trophic Level: ", trophic_level, " [\u2192 FS]")
      }
      message("    \u2192 Provides: MEDIUM-PRIORITY data for MS, FS, MB")
    } else {
      message("  \u2717 FAILED (", db_time, "s) - Not found in SeaLifeBase")
    }
  } else {
    message("\n[4/12] \U0001f41a SeaLifeBase - SKIPPED (not a marine invertebrate based on taxonomy)")
  }

  # 4. BIOTIC (for invertebrates)
  if (query_biotic) {
    message("\n[5/12] \U0001f980 BIOTIC - Benthic invertebrate biological traits...")
    db_start <- Sys.time()
    biotic_data <- lookup_biotic_traits(species_name, biotic_file)
    db_time <- round(as.numeric(difftime(Sys.time(), db_start, units = "secs")), 2)

    if (isTRUE(biotic_data$success)) {
      raw_traits$biotic <- biotic_data$traits
      sources_used <- c(sources_used, "BIOTIC")
      message("  \u2713 SUCCESS (", db_time, "s)")

      if (!is.null(biotic_data$traits$max_length_cm)) {
        size_candidates$BIOTIC <- biotic_data$traits$max_length_cm
        if (is.null(size_cm)) size_cm <- biotic_data$traits$max_length_cm
        message("    \u2192 Max Length: ", biotic_data$traits$max_length_cm, " cm [\u2192 MS]")
      }
      if (!is.null(biotic_data$traits$mobility)) {
        mobility_info <- c(mobility_info, biotic_data$traits$mobility)
        message("    \u2192 Mobility: ", biotic_data$traits$mobility, " [\u2192 MB]")
      }
      if (!is.null(biotic_data$traits$feeding_mode)) {
        feeding_mode <- c(feeding_mode, biotic_data$traits$feeding_mode)
        message("    \u2192 Feeding Mode: ", biotic_data$traits$feeding_mode, " [\u2192 FS]")
      }
      if (!is.null(biotic_data$traits$living_habit)) {
        habitat_info <- c(habitat_info, biotic_data$traits$living_habit)
        message("    \u2192 Living Habit: ", biotic_data$traits$living_habit, " [\u2192 EP]")
      }
      message("    \u2192 Provides: Categorical traits for MB, FS, EP, PR")
    } else {
      message("  \u2717 FAILED (", db_time, "s) - Not in local BIOTIC database")
    }
  } else {
    message("\n[5/12] \U0001f980 BIOTIC - SKIPPED (not applicable based on taxonomy)")
  }

  # 5. BVOL (for phytoplankton)
  if (query_bvol) {
    message("\n[6/12] \U0001f33f BVOL - Phytoplankton biovolume traits...")
    db_start <- Sys.time()

    # Source local databases if not already loaded
    if (!exists("lookup_bvol_traits")) {
      source(app_path("R/functions/local_trait_databases.R"))
    }

    # Lookup by AphiaID (preferred) with species name as fallback
    bvol_traits <- lookup_bvol_traits(
      aphia_id = aphia_id_for_lookup,
      species_name = species_name
    )

    db_time <- round(as.numeric(difftime(Sys.time(), db_start, units = "secs")), 2)

    if (!is.null(bvol_traits)) {
      # Harmonize traits
      harmonized_bvol <- harmonize_bvol_traits(bvol_traits)

      # Merge into raw_traits
      raw_traits$bvol <- c(bvol_traits, harmonized_bvol)
      sources_used <- c(sources_used, "BVOL")
      message("  \u2713 SUCCESS (", db_time, "s)")

      if (!is.null(bvol_traits$size_cm)) {
        size_candidates$BVOL <- bvol_traits$size_cm
        if (is.null(size_cm)) {
          size_cm <- bvol_traits$size_cm
        }
        message("    \u2192 Size: ", sprintf("%.6f", bvol_traits$size_cm), " cm (from biovolume) [\u2192 MS]")
      }
      if (!is.null(bvol_traits$trophy)) {
        message("    \u2192 Trophy: ", bvol_traits$trophy, " [\u2192 FS]")
      }
      message("    \u2192 Harmonized: MS=", harmonized_bvol$MS, ", FS=", harmonized_bvol$FS,
              ", MB=", harmonized_bvol$MB, ", EP=", harmonized_bvol$EP, ", PR=", harmonized_bvol$PR)
      message("    \u2192 Confidence: ", sprintf("%.2f", harmonized_bvol$overall_confidence))
    } else {
      message("  \u2717 FAILED (", db_time, "s) - Not in local BVOL database")
    }
  } else {
    message("\n[6/12] \U0001f33f BVOL - SKIPPED (not phytoplankton based on taxonomy)")
  }

  # 6. SpeciesEnriched (for marine invertebrates)
  if (query_species_enriched) {
    message("\n[7/12] \U0001f991 SpeciesEnriched - Marine invertebrate traits...")
    db_start <- Sys.time()

    # Source local databases if not already loaded
    if (!exists("lookup_species_enriched_traits")) {
      source(app_path("R/functions/local_trait_databases.R"))
    }

    # Lookup by AphiaID (preferred) with species name as fallback
    enriched_traits <- lookup_species_enriched_traits(
      aphia_id = aphia_id_for_lookup,
      species_name = species_name
    )

    db_time <- round(as.numeric(difftime(Sys.time(), db_start, units = "secs")), 2)

    if (!is.null(enriched_traits)) {
      # Harmonize traits
      harmonized_enriched <- harmonize_species_enriched_traits(enriched_traits)

      # Merge into raw_traits
      raw_traits$species_enriched <- c(enriched_traits, harmonized_enriched)
      sources_used <- c(sources_used, "SpeciesEnriched")
      message("  \u2713 SUCCESS (", db_time, "s)")

      if (!is.null(enriched_traits$size_cm)) {
        size_candidates$SpeciesEnriched <- enriched_traits$size_cm
        if (is.null(size_cm)) {
          size_cm <- enriched_traits$size_cm
        }
        message("    \u2192 Size: ", sprintf("%.2f", enriched_traits$size_cm), " cm [\u2192 MS]")
      }
      if (!is.null(enriched_traits$mobility)) {
        mobility_info <- c(mobility_info, enriched_traits$mobility)
        message("    \u2192 Mobility: ", enriched_traits$mobility, " [\u2192 MB]")
      }
      if (!is.null(enriched_traits$feeding_method)) {
        feeding_mode <- c(feeding_mode, enriched_traits$feeding_method)
        message("    \u2192 Feeding: ", enriched_traits$feeding_method, " [\u2192 FS]")
      }
      message("    \u2192 Harmonized: MS=", harmonized_enriched$MS, ", FS=", harmonized_enriched$FS,
              ", MB=", harmonized_enriched$MB, ", EP=", harmonized_enriched$EP, ", PR=", harmonized_enriched$PR)
      message("    \u2192 Confidence: ", sprintf("%.2f", harmonized_enriched$overall_confidence))
    } else {
      message("  \u2717 FAILED (", db_time, "s) - Not in local SpeciesEnriched database")
    }
  } else {
    message("\n[7/12] \U0001f991 SpeciesEnriched - SKIPPED (not marine invertebrate based on taxonomy)")
  }

  # 7. freshwaterecology.info (for freshwater species)
  if (query_freshwater) {
    message("\n[8/12] \U0001f30a freshwaterecology.info - Freshwater species...")
    db_start <- Sys.time()
    freshwater_data <- note_lookup("freshwaterecology.info", lookup_freshwaterecology_traits(species_name))
    db_time <- round(as.numeric(difftime(Sys.time(), db_start, units = "secs")), 2)

    if (isTRUE(freshwater_data$success)) {
      raw_traits$freshwater <- freshwater_data$traits
      sources_used <- c(sources_used, "freshwaterecology.info")
      message("  \u2713 SUCCESS (", db_time, "s)")

      if (!is.null(freshwater_data$traits$max_length_mm)) {
        size_candidates[["freshwaterecology.info"]] <- freshwater_data$traits$max_length_mm / 10
        if (is.null(size_cm)) size_cm <- freshwater_data$traits$max_length_mm / 10
        message("    \u2192 Max Length: ", freshwater_data$traits$max_length_mm, " mm [\u2192 MS]")
      }
      if (!is.null(freshwater_data$traits$locomotion)) {
        mobility_info <- c(mobility_info, freshwater_data$traits$locomotion)
        message("    \u2192 Locomotion: ", freshwater_data$traits$locomotion, " [\u2192 MB]")
      }
      message("    \u2192 Provides: Data for MS, FS, MB, EP")
    } else {
      message("  \u2717 FAILED (", db_time, "s) - Not a freshwater species or API issue")
    }
  } else {
    message("\n[8/12] \U0001f30a freshwaterecology.info - SKIPPED (not freshwater based on taxonomy)")
  }

  # 8. MAREDAT (for zooplankton)
  if (query_maredat) {
    message("\n[9/12] \U0001f990 MAREDAT - Zooplankton traits...")
    db_start <- Sys.time()
    maredat_data <- lookup_maredat_traits(species_name, maredat_file)
    db_time <- round(as.numeric(difftime(Sys.time(), db_start, units = "secs")), 2)

    if (isTRUE(maredat_data$success)) {
      raw_traits$maredat <- maredat_data$traits
      sources_used <- c(sources_used, "MAREDAT")
      message("  \u2713 SUCCESS (", db_time, "s)")
      if (!is.null(maredat_data$traits$max_length_cm)) {
        size_candidates$MAREDAT <- maredat_data$traits$max_length_cm
        if (is.null(size_cm)) size_cm <- maredat_data$traits$max_length_cm
        message("    \u2192 Size (ESD): ", maredat_data$traits$max_length_cm, " cm [\u2192 MS]")
      }
      message("    \u2192 Provides: Zooplankton size and feeding data [\u2192 MS, FS]")
    } else {
      message("  \u2717 FAILED (", db_time, "s) - Not in local MAREDAT database")
    }
  } else {
    message("\n[9/12] \U0001f990 MAREDAT - SKIPPED (not zooplankton based on taxonomy)")
  }

  # 9. PTDB (for phytoplankton)
  if (query_ptdb) {
    message("\n[10/12] \U0001f33f PTDB - Phytoplankton traits...")
    db_start <- Sys.time()
    ptdb_data <- lookup_ptdb_traits(species_name, ptdb_file)
    db_time <- round(as.numeric(difftime(Sys.time(), db_start, units = "secs")), 2)

    if (isTRUE(ptdb_data$success)) {
      raw_traits$ptdb <- ptdb_data$traits
      sources_used <- c(sources_used, "PTDB")
      message("  \u2713 SUCCESS (", db_time, "s)")
      if (!is.null(ptdb_data$traits$max_length_cm)) {
        size_candidates$PTDB <- ptdb_data$traits$max_length_cm
        if (is.null(size_cm)) size_cm <- ptdb_data$traits$max_length_cm
        message("    \u2192 Cell size: ", ptdb_data$traits$max_length_cm, " cm [\u2192 MS]")
      }
      message("    \u2192 Provides: Phytoplankton cell size [\u2192 MS, FS=FS0]")
    } else {
      message("  \u2717 FAILED (", db_time, "s) - Not in local PTDB database")
    }
  } else {
    message("\n[10/12] \U0001f33f PTDB - SKIPPED (not phytoplankton based on taxonomy)")
  }

  # 10. AlgaeBase (for algae/phytoplankton)
  if (query_algaebase) {
    message("\n[11/12] \U0001f331 AlgaeBase - Algae taxonomy...")
    db_start <- Sys.time()
    algaebase_data <- note_lookup("AlgaeBase", lookup_algaebase_traits(species_name))
    db_time <- round(as.numeric(difftime(Sys.time(), db_start, units = "secs")), 2)

    if (isTRUE(algaebase_data$success)) {
      raw_traits$algaebase <- algaebase_data$traits
      sources_used <- c(sources_used, "AlgaeBase")
      message("  \u2713 SUCCESS (", db_time, "s)")
      message("    \u2192 Provides: Algae identification [\u2192 FS=FS0, EP]")
    } else {
      message("  \u2717 FAILED (", db_time, "s) - Not an algae or not in AlgaeBase")
    }
  } else {
    message("\n[11/12] \U0001f331 AlgaeBase - SKIPPED (not algae based on taxonomy)")
  }

  # 11. SHARK (removed - not used in routing)
  # if (query_shark) {
  #   message("\n[12/12] SHARK - Swedish Ocean Archives...")
  #   shark_data <- lookup_shark_traits(species_name)
  #   ...
  # }

  } # End of else block for early exit

  # If no data found (offline-prefilled codes still go through the pipeline)
  if (length(raw_traits) == 0 && length(offline_prefilled) == 0) {
    message("\n\u274c NO DATA FOUND - No databases contained information for this species")
    result$confidence <- "none"
    total_time <- round(as.numeric(difftime(Sys.time(), total_start, units = "secs")), 2)
    message("\n\u23f1\ufe0f  Total lookup time: ", total_time, "s")
    return(result)
  }

  # Collect additional traits that weren't already collected during database queries
  # These are collected from raw_traits to handle the early exit case

  # Update feeding_mode if not collected yet
  if (length(feeding_mode) == 0) {
    feeding_mode <- c(
      raw_traits$fishbase$feeding_type,
      raw_traits$sealifebase$feeding_type,
      raw_traits$biotic$feeding_mode,
      raw_traits$freshwater$feeding_type,
      raw_traits$ptdb$feeding_mode
    )
  }

  # Update mobility_info if not collected yet
  if (length(mobility_info) == 0) {
    mobility_info <- c(
      raw_traits$biotic$mobility,
      raw_traits$biotic$living_habit,
      raw_traits$freshwater$locomotion
    )
  }

  # Update habitat_info if not collected yet
  if (length(habitat_info) == 0) {
    habitat_info <- c(
      raw_traits$fishbase$habitat,
      raw_traits$sealifebase$habitat,
      raw_traits$biotic$living_habit,
      raw_traits$biotic$substratum,
      raw_traits$freshwater$habitat,
      raw_traits$shark$habitat,
      raw_traits$algaebase$habitat
    )
  } else if (length(raw_traits$fishbase$habitat) > 0) {
    # WoRMS text got here first, but FishBase's habitat is the specific one.
    habitat_info <- c(raw_traits$fishbase$habitat, habitat_info)
  }

  # Update protection_info if not collected yet
  if (length(protection_info) == 0) {
    protection_info <- c(
      raw_traits$biotic$skeleton
    )
  }

  # Wire extracted traits to result columns
  if (!is.null(trophic_level)) result$trophic_level <- trophic_level
  if (!is.null(depth_min)) result$depth_min <- depth_min
  if (!is.null(depth_max)) result$depth_max <- depth_max
  if (!is.null(body_shape)) result$body_shape <- body_shape
  if (!is.null(raw_traits$biotic$longevity_years)) result$longevity_years <- raw_traits$biotic$longevity_years
  if (!is.null(raw_traits$ptdb$growth_form)) result$phyto_growth_form <- raw_traits$ptdb$growth_form
  if (!is.null(raw_traits$ptdb$motility)) result$phyto_motility <- raw_traits$ptdb$motility
  if (!is.null(raw_traits$ptdb$is_hab)) result$is_hab <- raw_traits$ptdb$is_hab

  # ═══════════════════════════════════════════════════════════════════════
  # BUNDLED CSV DATABASES
  # ═══════════════════════════════════════════════════════════════════════

  # CSV: Black Sea Traits
  if (query_blacksea) {
    message("\n[CSV] Black Sea Traits DB...")
    db_start <- Sys.time()
    blacksea_data <- lookup_blacksea_traits(species_name)
    if (isTRUE(blacksea_data$success)) {
      raw_traits$blacksea <- blacksea_data$traits
      sources_used <- c(sources_used, "BlackSea")
      if (!is.null(blacksea_data$traits$feeding_mode)) feeding_mode <- c(feeding_mode, blacksea_data$traits$feeding_mode)
      if (!is.null(blacksea_data$traits$mobility_info)) mobility_info <- c(mobility_info, blacksea_data$traits$mobility_info)
      if (!is.null(blacksea_data$traits$reproductive_mode)) {
        result <- assign_live_trait(
          result, "RS", harmonize_reproductive_strategy(blacksea_data$traits$reproductive_mode),
          "BlackSea")
      }
      if (!is.null(blacksea_data$traits$temperature_affinity)) {
        result <- assign_live_trait(
          result, "TT", harmonize_temperature_tolerance(blacksea_data$traits$temperature_affinity),
          "BlackSea")
      }
      if (!is.null(blacksea_data$traits$salinity_affinity)) {
        result <- assign_live_trait(
          result, "ST", harmonize_salinity_tolerance(blacksea_data$traits$salinity_affinity),
          "BlackSea")
      }
      message("    Found: ", paste(names(blacksea_data$traits), collapse = ", "))
    }
    message("    Time: ", round(difftime(Sys.time(), db_start, units = "secs"), 2), "s")
  }

  # CSV: Arctic Traits DB
  if (query_arctic) {
    message("\n[CSV] Arctic Traits DB...")
    db_start <- Sys.time()
    arctic_data <- lookup_arctic_traits(species_name)
    if (isTRUE(arctic_data$success)) {
      raw_traits$arctic <- arctic_data$traits
      sources_used <- c(sources_used, "ArcticTraits")
      if (!is.null(arctic_data$traits$feeding_mode)) feeding_mode <- c(feeding_mode, arctic_data$traits$feeding_mode)
      if (!is.null(arctic_data$traits$mobility_info)) mobility_info <- c(mobility_info, arctic_data$traits$mobility_info)
      if (!is.null(arctic_data$traits$reproductive_mode)) {
        result <- assign_live_trait(
          result, "RS", harmonize_reproductive_strategy(arctic_data$traits$reproductive_mode),
          "ArcticTraits")
      }
      if (!is.null(arctic_data$traits$temperature_preference)) {
        result <- assign_live_trait(
          result, "TT", harmonize_temperature_tolerance(arctic_data$traits$temperature_preference),
          "ArcticTraits")
      }
      message("    Found: ", paste(names(arctic_data$traits), collapse = ", "))
    }
    message("    Time: ", round(difftime(Sys.time(), db_start, units = "secs"), 2), "s")
  }

  # CSV: Cefas NW Europe Benthic
  if (query_cefas) {
    message("\n[CSV] Cefas NW Europe Benthic Traits...")
    db_start <- Sys.time()
    cefas_data <- lookup_cefas_traits(species_name)
    if (isTRUE(cefas_data$success)) {
      raw_traits$cefas <- cefas_data$traits
      sources_used <- c(sources_used, "Cefas")
      if (!is.null(cefas_data$traits$feeding_mode)) feeding_mode <- c(feeding_mode, cefas_data$traits$feeding_mode)
      if (!is.null(cefas_data$traits$mobility_info)) mobility_info <- c(mobility_info, cefas_data$traits$mobility_info)
      if (!is.null(cefas_data$traits$longevity_years)) result$longevity_years <- cefas_data$traits$longevity_years
      if (!is.null(cefas_data$traits$reproductive_mode)) {
        result <- assign_live_trait(
          result, "RS", harmonize_reproductive_strategy(cefas_data$traits$reproductive_mode),
          "Cefas")
      }
      message("    Found: ", paste(names(cefas_data$traits), collapse = ", "))
    }
    message("    Time: ", round(difftime(Sys.time(), db_start, units = "secs"), 2), "s")
  }

  # CSV: Coral Trait DB
  if (query_coral) {
    message("\n[CSV] Coral Trait DB...")
    db_start <- Sys.time()
    coral_data <- lookup_coral_traits(species_name)
    if (isTRUE(coral_data$success)) {
      raw_traits$coral <- coral_data$traits
      sources_used <- c(sources_used, "CoralTraits")
      if (!is.null(coral_data$traits$reproductive_mode)) {
        result <- assign_live_trait(
          result, "RS", harmonize_reproductive_strategy(coral_data$traits$reproductive_mode),
          "CoralTraits")
      }
      result <- assign_live_trait(
        result, "TT", coral_thermal_to_tt(coral_data$traits$thermal_tolerance), "CoralTraits")
      if (!is.null(coral_data$traits$depth_min)) result$depth_min <- coral_data$traits$depth_min
      if (!is.null(coral_data$traits$depth_max)) result$depth_max <- coral_data$traits$depth_max
      message("    Found: ", paste(names(coral_data$traits), collapse = ", "))
    }
    message("    Time: ", round(difftime(Sys.time(), db_start, units = "secs"), 2), "s")
  }

  # CSV: Pelagic Trait DB
  if (query_pelagic) {
    message("\n[CSV] Pelagic Trait DB...")
    db_start <- Sys.time()
    pelagic_data <- lookup_pelagic_traits(species_name)
    if (isTRUE(pelagic_data$success)) {
      raw_traits$pelagic <- pelagic_data$traits
      sources_used <- c(sources_used, "PelagicTraits")
      if (!is.null(pelagic_data$traits$feeding_mode)) feeding_mode <- c(feeding_mode, pelagic_data$traits$feeding_mode)
      if (!is.null(pelagic_data$traits$body_length_cm)) {
        size_candidates$PelagicTraits <- pelagic_data$traits$body_length_cm
        if (is.null(size_cm)) size_cm <- pelagic_data$traits$body_length_cm
      }
      message("    Found: ", paste(names(pelagic_data$traits), collapse = ", "))
    }
    message("    Time: ", round(difftime(Sys.time(), db_start, units = "secs"), 2), "s")
  }

  # \u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550
  # API-BASED TRAIT DATABASES
  # \u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550

  # API: WoRMS Traits (uses AphiaID from WoRMS taxonomy lookup)
  if (query_worms_attrs && !is.null(raw_traits$worms$aphia_id)) {
    completeness <- check_completeness()
    if (!completeness$complete) {
      message("\n[API] WoRMS Traits API...")
      db_start <- Sys.time()
      worms_attr_data <- note_lookup("WoRMS_Traits", lookup_worms_traits_api(
        species_name = species_name,
        aphia_id = raw_traits$worms$aphia_id
      ))
      if (isTRUE(worms_attr_data$success)) {
        raw_traits$worms_attrs <- worms_attr_data$traits
        sources_used <- c(sources_used, "WoRMS_Traits")
        if (!is.null(worms_attr_data$traits$feeding_type)) feeding_mode <- c(feeding_mode, worms_attr_data$traits$feeding_type)
        if (!is.null(worms_attr_data$traits$zone)) habitat_info <- c(habitat_info, worms_attr_data$traits$zone)
        if (!is.null(worms_attr_data$traits$salinity)) {
          result <- assign_live_trait(
            result, "ST", harmonize_salinity_tolerance(worms_attr_data$traits$salinity),
            "WoRMS_Traits")
        }
        message("    Found: ", paste(names(worms_attr_data$traits), collapse = ", "))
      }
      message("    Time: ", round(difftime(Sys.time(), db_start, units = "secs"), 2), "s")
    } else {
      message("\n[API] WoRMS Traits API: Skipped (all traits already collected)")
    }
  }

  # API: PolyTraits (polychaete specialist)
  if (query_polytraits) {
    message("\n[API] PolyTraits...")
    db_start <- Sys.time()
    poly_data <- note_lookup("PolyTraits", lookup_polytraits(species_name))
    if (isTRUE(poly_data$success)) {
      raw_traits$polytraits <- poly_data$traits
      sources_used <- c(sources_used, "PolyTraits")
      if (!is.null(poly_data$traits$feeding_mode)) feeding_mode <- c(feeding_mode, poly_data$traits$feeding_mode)
      if (!is.null(poly_data$traits$mobility_info)) mobility_info <- c(mobility_info, poly_data$traits$mobility_info)
      if (!is.null(poly_data$traits$reproductive_mode)) {
        result <- assign_live_trait(
          result, "RS", harmonize_reproductive_strategy(poly_data$traits$reproductive_mode),
          "PolyTraits")
      }
      message("    Found: ", paste(names(poly_data$traits), collapse = ", "))
    }
    message("    Time: ", round(difftime(Sys.time(), db_start, units = "secs"), 2), "s")
  }

  # API: EMODnet Btrait (optional \u2014 package may not be installed)
  if (query_emodnet) {
    message("\n[API] EMODnet Btrait...")
    db_start <- Sys.time()
    emodnet_data <- note_lookup("EMODnet", lookup_emodnet_traits(species_name))
    if (isTRUE(emodnet_data$success)) {
      raw_traits$emodnet <- emodnet_data$traits
      sources_used <- c(sources_used, "EMODnet")
      if (!is.null(emodnet_data$traits$feeding_mode)) feeding_mode <- c(feeding_mode, emodnet_data$traits$feeding_mode)
      if (!is.null(emodnet_data$traits$mobility_info)) mobility_info <- c(mobility_info, emodnet_data$traits$mobility_info)
      message("    Found: ", paste(names(emodnet_data$traits), collapse = ", "))
    }
    message("    Time: ", round(difftime(Sys.time(), db_start, units = "secs"), 2), "s")
  }

  # API: OBIS MoF (body size, biomass, depth from occurrences)
  if (query_obis) {
    message("\n[API] OBIS MoF...")
    db_start <- Sys.time()
    obis_data <- note_lookup("OBIS", lookup_obis_traits(species_name))
    if (isTRUE(obis_data$success)) {
      raw_traits$obis <- obis_data$traits
      sources_used <- c(sources_used, "OBIS")
      if (!is.null(obis_data$traits$depth_min) && is.null(depth_min)) {
        depth_min <- obis_data$traits$depth_min
      }
      if (!is.null(obis_data$traits$depth_max) && is.null(depth_max)) {
        depth_max <- obis_data$traits$depth_max
      }
      message("    Found: ", paste(names(obis_data$traits), collapse = ", "))
    }
    message("    Time: ", round(difftime(Sys.time(), db_start, units = "secs"), 2), "s")
  }

  # API: TraitBank/EOL (broad coverage fallback)
  if (query_traitbank) {
    message("\n[API] TraitBank/EOL...")
    db_start <- Sys.time()
    tb_data <- note_lookup("TraitBank", lookup_traitbank(species_name))
    if (isTRUE(tb_data$success)) {
      raw_traits$traitbank <- tb_data$traits
      sources_used <- c(sources_used, "TraitBank")
      if (!is.null(tb_data$traits$diet)) feeding_mode <- c(feeding_mode, tb_data$traits$diet)
      if (!is.null(tb_data$traits$trophic_level) && is.null(trophic_level)) {
        trophic_level <- as.numeric(tb_data$traits$trophic_level)
      }
      message("    Found: ", paste(names(tb_data$traits), collapse = ", "))
    }
    message("    Time: ", round(difftime(Sys.time(), db_start, units = "secs"), 2), "s")
  }

  # HARMONIZATION PHASE
  message("\n\u2554\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2557")
  message("\u2551 HARMONIZATION - Converting raw data to categorical traits     \u2551")
  message("\u255a\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u255d")

  # One body size, by database precedence (F28): FishBase > SeaLifeBase >
  # WoRMS > BIOTIC > MAREDAT > PTDB > BVOL > SpeciesEnriched / freshwater /
  # pelagic. Its source is MS_source; no more inferring it from field presence.
  size_pick <- select_size_by_precedence(size_candidates)
  size_cm <- size_pick$size_cm
  size_source <- size_pick$source
  ms_from_size <- FALSE  # TRUE when MS below was harmonised from size_cm

  # 1. MS - Max Size Class
  message("\n[MS] Max Size Class:")
  if (!is.null(size_cm)) {
    message("  \U0001f4cf Input: ", size_cm, " cm (", size_source, ")")
    if (!"MS" %in% offline_prefilled) {
      result <- assign_trait_if_resolved(result, "MS", harmonize_size_class(size_cm), size_source, "observed")
      ms_from_size <- !is.na(result$MS)
    } else {
      message("  Kept offline value: ", result$MS)
    }
    message("  \u2713 Output: ", result$MS)
    if (size_cm < 0.1) message("     (< 0.1 cm = Tiny - MS1)")
    else if (size_cm < 1.0) message("     (0.1-1 cm = Very Small - MS2)")
    else if (size_cm < 5.0) message("     (1-5 cm = Small - MS3)")
    else if (size_cm < 20.0) message("     (5-20 cm = Medium - MS4)")
    else if (size_cm < 50.0) message("     (20-50 cm = Large - MS5)")
    else if (size_cm < 150.0) message("     (50-150 cm = Very Large - MS6)")
    else message("     (> 150 cm = Giant - MS7)")
  } else if ("MS" %in% offline_prefilled) {
    message("  Kept offline value: ", result$MS)
  } else {
    message("  \u274c No size data available")
  }

  # 2. FS - Foraging Strategy. The source is the database of the input that
  # decided it (trophic level or feeding text), recorded here (F28). The
  # ontology fallback only runs when the offline DB did not prefill FS (F27).
  message("\n[FS] Foraging Strategy:")
  if (length(feeding_mode) > 0 || !is.null(trophic_level)) {
    if (!is.null(trophic_level)) message("  \U0001f374 Trophic Level: ", trophic_level)
    if (length(feeding_mode) > 0) message("  \U0001f374 Feeding Modes: ", paste(feeding_mode, collapse = ", "))
    if (!"FS" %in% offline_prefilled) {
      fs <- harmonize_foraging_detail(feeding_mode, trophic_level)
      fs_source <- switch(fs$basis,
                          trophic_level = text_input_source(raw_traits, "trophic_level"),
                          text = text_input_source(raw_traits, "feeding"),
                          "Default")
      result <- assign_trait_if_resolved(result, "FS", fs$code, fs_source, fs$method)
    } else {
      message("  Kept offline value: ", result$FS)
    }
    message("  \u2713 Output: ", result$FS)
    fs_label <- if (!is.na(result$FS)) trait_code_label(result$FS) else NA_character_
    if (!is.na(fs_label)) {
      message("     (", fs_label, ")")
    }
  } else if ("FS" %in% offline_prefilled) {
    message("  Kept offline value: ", result$FS)
  } else if (!is.null(raw_traits$ontology)) {
    message("  \U0001f50d Trying fuzzy harmonization from ontology...")
    fuzzy_fs <- harmonize_fuzzy_foraging(raw_traits$ontology)
    if (!is.na(fuzzy_fs$class)) {
      result <- assign_trait_if_resolved(result, "FS", fuzzy_fs$class, "Ontology", "rule")
      sources_used <- c(sources_used, "Fuzzy")
      message("  \u2713 Output: ", result$FS, " (from fuzzy ontology, confidence=", fuzzy_fs$confidence, ")")
      fs_label <- if (!is.na(result$FS)) trait_code_label(result$FS) else NA_character_
      if (!is.na(fs_label)) {
        message("     (", fs_label, ")")
      }
      message("     Modalities: ", paste(fuzzy_fs$modalities, collapse = ", "))
    } else {
      message("  \u274c No feeding/trophic data available (including ontology)")
    }
  } else {
    message("  \u274c No feeding/trophic data available")
  }

  # 3. MB - Mobility
  message("\n[MB] Mobility:")
  if (length(mobility_info) > 0 || !is.null(body_shape)) {
    if (!is.null(body_shape)) message("  \U0001f3ca Body Shape: ", body_shape)
    if (length(mobility_info) > 0) message("  \U0001f3ca Mobility Info: ", paste(mobility_info, collapse = ", "))
    if (!"MB" %in% offline_prefilled) {
      mb <- harmonize_mobility_detail(mobility_info, body_shape, raw_traits$worms)
      mb_source <- switch(mb$basis,
                          text = text_input_source(raw_traits, "mobility"),
                          taxon = "Taxonomy",
                          "Default")
      result <- assign_trait_if_resolved(result, "MB", mb$code, mb_source, mb$method)
    } else {
      message("  Kept offline value: ", result$MB)
    }
    message("  \u2713 Output: ", result$MB)
    if (!is.na(trait_code_label(result$MB))) message("     (", trait_code_label(result$MB), ")")
  } else if ("MB" %in% offline_prefilled) {
    message("  Kept offline value: ", result$MB)
  } else if (!is.null(raw_traits$ontology)) {
    message("  \U0001f50d Trying fuzzy harmonization from ontology...")
    fuzzy_mb <- harmonize_fuzzy_mobility(raw_traits$ontology)
    if (!is.na(fuzzy_mb$class)) {
      result <- assign_trait_if_resolved(result, "MB", fuzzy_mb$class, "Ontology", "rule")
      sources_used <- c(sources_used, "Fuzzy")
      message("  \u2713 Output: ", result$MB, " (from fuzzy ontology, confidence=", fuzzy_mb$confidence, ")")
      if (!is.na(trait_code_label(result$MB))) message("     (", trait_code_label(result$MB), ")")
      message("     Modalities: ", paste(fuzzy_mb$modalities, collapse = ", "))
    } else {
      message("  \u274c No mobility data available (including ontology)")
    }
  } else {
    message("  \u274c No mobility data available")
  }

  # 4. EP - Environmental Position
  message("\n[EP] Environmental Position:")
  if (!is.null(depth_min) || length(habitat_info) > 0) {
    if (!is.null(depth_min)) message("  \U0001f30a Depth Range: ", depth_min, "-", depth_max, " m")
    if (length(habitat_info) > 0) message("  \U0001f30a Habitat Info: ", paste(habitat_info, collapse = ", "))
    if (!"EP" %in% offline_prefilled) {
      ep <- harmonize_environmental_detail(depth_min, depth_max, habitat_info, raw_traits$worms)
      ep_source <- switch(ep$basis,
                          text = text_input_source(raw_traits, "habitat"),
                          taxon = "Taxonomy",
                          depth = "Depth-based",
                          "Default")
      result <- assign_trait_if_resolved(result, "EP", ep$code, ep_source, ep$method)
    } else {
      message("  Kept offline value: ", result$EP)
    }
    message("  \u2713 Output: ", result$EP)
    if (!is.na(trait_code_label(result$EP))) message("     (", trait_code_label(result$EP), ")")
  } else if ("EP" %in% offline_prefilled) {
    message("  Kept offline value: ", result$EP)
  } else if (!is.null(raw_traits$ontology)) {
    message("  \U0001f50d Trying fuzzy harmonization from ontology...")
    fuzzy_ep <- harmonize_fuzzy_habitat(raw_traits$ontology)
    if (!is.na(fuzzy_ep$class)) {
      result <- assign_trait_if_resolved(result, "EP", fuzzy_ep$class, "Ontology", "rule")
      sources_used <- c(sources_used, "Fuzzy")
      message("  \u2713 Output: ", result$EP, " (from fuzzy ontology, confidence=", fuzzy_ep$confidence, ")")
      if (!is.na(trait_code_label(result$EP))) message("     (", trait_code_label(result$EP), ")")
      message("     Modalities: ", paste(fuzzy_ep$modalities, collapse = ", "))
    } else {
      message("  \u274c No depth/habitat data available (including ontology)")
    }
  } else {
    message("  \u274c No depth/habitat data available")
  }

  # 5. PR - Predator Resistance. No protection text and no taxon rule leaves
  # PR NA (F26), so ML and phylogenetic imputation can fill it below.
  message("\n[PR] Predator Resistance:")
  if (length(protection_info) > 0) {
    message("  \U0001f6e1\ufe0f  Protection Info: ", paste(protection_info, collapse = ", "))
  } else {
    message("  \U0001f6e1\ufe0f  Using taxonomic inference from WoRMS")
  }
  if (!"PR" %in% offline_prefilled) {
    pr <- harmonize_protection_detail(protection_info, raw_traits$worms)
    pr_source <- switch(pr$basis,
                        text = text_input_source(raw_traits, "protection"),
                        taxon = "Taxonomy",
                        NA_character_)
    result <- assign_trait_if_resolved(result, "PR", pr$code, pr_source, pr$method)
  } else {
    message("  Kept offline value: ", result$PR)
  }
  message("  \u2713 Output: ", result$PR)
  if (!is.na(trait_code_label(result$PR))) message("     (", trait_code_label(result$PR), ")")

  # ═══════════════════════════════════════════════════════════════════════
  # ML FALLBACK - Predict missing traits using Random Forest models
  # ═══════════════════════════════════════════════════════════════════════

  # Check if there are missing traits and we have taxonomic data
  missing_traits <- c(
    if (is.na(result$MS)) "MS",
    if (is.na(result$FS)) "FS",
    if (is.na(result$MB)) "MB",
    if (is.na(result$EP)) "EP",
    if (is.na(result$PR)) "PR",
    if (is.na(result$RS)) "RS",
    if (is.na(result$TT)) "TT",
    if (is.na(result$ST)) "ST"
  )

  if (length(missing_traits) > 0 && is.null(raw_traits$worms)) {
    # Surface the silent skip: ML and phylogenetic imputation tiers both
    # require WoRMS taxonomy, so a NULL worms result silently bypasses
    # the entire fallback hierarchy. warning() routes through R's normal
    # condition system (visible in console, tests, Shiny error reporter).
    warning(sprintf(
      "Trait lookup for '%s': skipping ML/phylogenetic imputation - WoRMS taxonomy unavailable. Missing traits: %s",
      species_name, paste(missing_traits, collapse = ", ")
    ), call. = FALSE)
    result$imputation_skipped <- "no_taxonomy"
  }

  if (length(missing_traits) > 0 && !is.null(raw_traits$worms)) {
    message("\n\u2554\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2557")
    message("\u2551 ML FALLBACK - Predicting missing traits                       \u2551")
    message("\u255a\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u255d")
    message("\n\U0001f916 Attempting ML prediction for: ", paste(missing_traits, collapse = ", "))

    # apply_ml_fallback is sourced at app.R startup. If we somehow reach
    # here without it, warn loudly \u2014 lazy-sourcing inside the reactive
    # path raced under concurrent sessions.
    if (!exists("apply_ml_fallback")) {
      warning("apply_ml_fallback() not available - is R/functions/ml_trait_prediction.R sourced at startup? ML imputation skipped.", call. = FALSE)
    }

    # Apply ML predictions if function is available
    if (exists("apply_ml_fallback")) {
      tryCatch({
        # Prepare harmonized traits for ML prediction
        harmonized_for_ml <- list(
          MS = result$MS, FS = result$FS, MB = result$MB,
          EP = result$EP, PR = result$PR,
          RS = result$RS, TT = result$TT, ST = result$ST
        )

        # Apply ML fallback (function defined in ml_trait_prediction.R)
        result_with_ml <- apply_ml_fallback(harmonized_for_ml, raw_traits, verbose = TRUE)

        # Fill each missing code from its ML prediction, as method "ml"
        # (C3.1). The ML metadata is kept only for the traits ML filled, so
        # a probability never scales a code another database supplied.
        for (trait in TRAIT_COLUMNS) {
          predicted <- result_with_ml[[trait]]
          if (is.na(result[[trait]]) && length(predicted) == 1L && !is.na(predicted)) {
            result <- assign_trait_if_resolved(result, trait, predicted, "ML", "ml")
            sources_used <- c(sources_used, "ML")
            for (field in paste0(trait, c("_ml_confidence", "_ml_probability"))) {
              if (!is.null(result_with_ml[[field]])) result[[field]] <- result_with_ml[[field]]
            }
          }
        }

      }, error = function(e) {
        warning(sprintf("[orchestrator] ML prediction failed for '%s': %s",
                        species_name, conditionMessage(e)), call. = FALSE)
      })
    }
  }

  # =================================================================
  # PHYLOGENETIC IMPUTATION - Use sister species as final fallback
  # =================================================================

  # Check if we still have missing traits after ML
  missing_after_ml <- c(
    if (is.na(result$MS)) "MS",
    if (is.na(result$FS)) "FS",
    if (is.na(result$MB)) "MB",
    if (is.na(result$EP)) "EP",
    if (is.na(result$PR)) "PR"
  )

  # Surface the silent skip when phylogenetic imputation can't run because
  # taxonomy is missing. Already covered for the ML tier above; emit a
  # single combined warning here so callers get one observable signal per
  # species rather than two separate ones for the same root cause.
  if (length(missing_after_ml) > 0 && (is.null(raw_traits$worms) || is.null(cache_dir))) {
    skip_reason <- if (is.null(raw_traits$worms)) {
      "no_taxonomy"
    } else if (db_subset) {
      "database_subset"  # the user narrowed the selection; not an error
    } else {
      "no_cache_dir"
    }
    if (is.null(result$imputation_skipped)) {
      result$imputation_skipped <- skip_reason
      if (skip_reason == "database_subset") {
        message("  Phylogenetic imputation skipped: only some databases are selected")
      } else if (skip_reason == "no_cache_dir") {
        warning(sprintf(
          "Trait lookup for '%s': skipping phylogenetic imputation - cache_dir not provided. Missing traits: %s",
          species_name, paste(missing_after_ml, collapse = ", ")
        ), call. = FALSE)
      }
    }
  }

  if (length(missing_after_ml) > 0 && !is.null(raw_traits$worms) && !is.null(cache_dir)) {
    # apply_phylogenetic_imputation is sourced at app.R startup; warn if
    # missing rather than racing on lazy-source as the previous code did.
    if (!exists("apply_phylogenetic_imputation")) {
      warning("apply_phylogenetic_imputation() not available - is R/functions/phylogenetic_imputation.R sourced at startup? Phylo imputation skipped.", call. = FALSE)
    }

    # Apply phylogenetic imputation
    if (exists("apply_phylogenetic_imputation")) {
      result <- apply_phylogenetic_imputation(
        species_name = species_name,
        current_traits = result,
        taxonomy = raw_traits$worms,
        cache_dir = cache_dir,
        max_distance = 3,  # Within order
        min_relatives = 3,
        min_agreement = 0.6,
        verbose = TRUE,
        # Relatives harmonized under another session's settings must not vote
        # here (F72); a missing hash (pre-B1 envelope) is also excluded.
        config_hash = harm_config_hash()
      )

      # Update sources if phylogenetic imputation was used.
      # Use isTRUE() so an NA source (set when phylo finds no close relatives,
      # which is common for bird/mammal species) doesn't propagate into the
      # `if (...)` and trigger "missing value where TRUE/FALSE needed".
      phylo_sources <- c(
        if (isTRUE(result$MS_source == "Phylogenetic")) "Phylogenetic",
        if (isTRUE(result$FS_source == "Phylogenetic")) "Phylogenetic",
        if (isTRUE(result$MB_source == "Phylogenetic")) "Phylogenetic",
        if (isTRUE(result$EP_source == "Phylogenetic")) "Phylogenetic",
        if (isTRUE(result$PR_source == "Phylogenetic")) "Phylogenetic"
      )

      if (length(phylo_sources) > 0) {
        sources_used <- c(sources_used, "Phylogenetic")
      }
    }
  }

  # ML- and phylo-filled codes carry their method (C3.1).
  result <- mark_imputed_methods(result)

  # A PR that neither the text, a taxon rule, ML nor phylogenetic imputation
  # decided falls back to PR0, labelled for what it is: a default without
  # evidence (method "default", source "Default"), never a taxonomic finding.
  # It is not offered to relatives or ML training. (C-8 user decision 1.)
  if (is.na(result$PR)) {
    result <- assign_trait_if_resolved(result, "PR", "PR0", "Default", "default")
  }

  # =================================================================
  # UNCERTAINTY QUANTIFICATION - score every code, imputed ones included
  # =================================================================
  # Runs after ML and phylogenetic imputation (C3.2), so imputed codes are
  # scored too (C3.3).

  # Source uncertainty quantification functions (app.R sources it at startup)
  if (!exists("calculate_all_trait_confidence")) {
    tryCatch({
      source(app_path("R/functions/uncertainty_quantification.R"))
    }, error = function(e) {
      warning(sprintf("[orchestrator] uncertainty_quantification.R source failed: %s",
                      conditionMessage(e)), call. = FALSE)
    })
  }

  if (exists("calculate_all_trait_confidence")) {
    message("\n\u2554\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2557")
    message("\u2551 UNCERTAINTY QUANTIFICATION                                     \u2551")
    message("\u255a\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u255d")

    trait_record <- as.list(result)
    # Codes read from the offline DB keep the confidence the DB stored (F20).
    for (trait in offline_prefilled) trait_record[[trait]] <- NA_character_
    # The boundary distance applies only to an MS harmonised from that size.
    trait_record$size_cm <- if (isTRUE(ms_from_size)) size_cm else NULL

    confidence_data <- tryCatch(
      calculate_all_trait_confidence(trait_record),
      error = function(e) {
        warning(sprintf("[orchestrator] confidence calc failed for '%s': %s",
                        species_name, conditionMessage(e)), call. = FALSE)
        list()
      }
    )
    for (field in names(confidence_data)) {
      result[[field]] <- confidence_data[[field]]
    }
    for (trait in TRAIT_COLUMNS) {
      conf <- result[[paste0(trait, "_confidence")]]
      if (length(conf) == 1L && !is.na(conf)) {
        message("  ", trait, " confidence: ", round(conf * 100, 1), "% (", confidence_to_label(conf), ")")
      }
    }
  }

  # Overall confidence: the geometric mean of the MS..PR confidences, with
  # the canonical 0.34 / 0.67 bands; "none" when there is nothing to average.
  overall <- overall_trait_confidence(result)
  result$overall_confidence <- overall$value
  result$confidence <- overall$label
  result$imputation_method <- aggregate_imputation_method(result)
  message("\n  Overall confidence: ",
          if (is.na(overall$value)) "none" else paste0(round(overall$value * 100, 1), "%"),
          " (", overall$label, ")")

  # Set source
  result$source <- paste(unique(sources_used), collapse = "+")

  n_traits_found <- sum(!is.na(c(result$MS, result$FS, result$MB, result$EP, result$PR)))

  # FINAL SUMMARY
  message("\n\u2554\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2557")
  message("\u2551 RESULT SUMMARY                                                 \u2551")
  message("\u2560\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2563")
  message("\u2551 Traits Found: ", n_traits_found, "/5                                           ", paste(rep(" ", max(0, 18-nchar(as.character(n_traits_found)))), collapse=""), "\u2551")
  message("\u2551 Data Sources: ", result$source, paste(rep(" ", max(0, 46-nchar(result$source))), collapse=""), "\u2551")
  message("\u2551 Confidence:   ", toupper(result$confidence), paste(rep(" ", max(0, 46-nchar(result$confidence))), collapse=""), "\u2551")
  message("\u2551                                                                \u2551")

  # Show which traits were found
  trait_status <- c(
    paste0("MS=", ifelse(is.na(result$MS), "\u274c", paste0("\u2713 ", result$MS))),
    paste0("FS=", ifelse(is.na(result$FS), "\u274c", paste0("\u2713 ", result$FS))),
    paste0("MB=", ifelse(is.na(result$MB), "\u274c", paste0("\u2713 ", result$MB))),
    paste0("EP=", ifelse(is.na(result$EP), "\u274c", paste0("\u2713 ", result$EP))),
    paste0("PR=", ifelse(is.na(result$PR), "\u274c", paste0("\u2713 ", result$PR)))
  )
  message("\u2551 ", paste(trait_status, collapse=" | "), paste(rep(" ", max(0, 48-sum(nchar(trait_status))-12)), collapse=""), "\u2551")
  message("\u255a\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u2550\u255d")

  total_time <- round(as.numeric(difftime(Sys.time(), total_start, units = "secs")), 2)
  message("\n\u23f1\ufe0f  Total lookup time: ", total_time, "s")

  if (n_traits_found == 5) {
    message("\u2705 SUCCESS: All 5 categorical traits assigned!")
  } else if (n_traits_found >= 3) {
    message("\u26a0\ufe0f  PARTIAL: ", n_traits_found, "/5 traits assigned (missing: ",
           paste(c(if(is.na(result$MS)) "MS", if(is.na(result$FS)) "FS",
                  if(is.na(result$MB)) "MB", if(is.na(result$EP)) "EP",
                  if(is.na(result$PR)) "PR"), collapse=", "), ")")
  } else {
    message("\u274c INCOMPLETE: Only ", n_traits_found, "/5 traits assigned (insufficient data)")
  }

  # A degraded lookup (no WoRMS classification, or a database failed with an
  # error) is flagged in the results and cached for 1 day only (spec C3.7).
  degraded <- !worms_classified || length(lookup_errors) > 0
  result$degraded <- degraded
  if (length(lookup_errors) > 0) {
    message("  Degraded lookup: ", paste(unique(lookup_errors), collapse = ", "), " failed")
  }

  # Cache result
  if (!is.null(cache_dir)) {
    if (!dir.exists(cache_dir)) {
      dir.create(cache_dir, recursive = TRUE)
    }
    cache_file <- file.path(cache_dir, paste0(gsub(" ", "_", species_name), ".rds"))

    # The harmonized block carries T, T_source, T_method and T_confidence for
    # every trait (phylogenetic imputation and ML training read it), plus the
    # taxonomy, the vocabulary version and the degraded flag.
    extra <- list()
    if (!is.null(raw_traits$ontology)) extra$ontology_traits <- raw_traits$ontology
    if (!is.null(raw_traits$worms)) extra$worms_taxonomy <- raw_traits$worms
    cache_data <- build_trait_cache_envelope(
      result, build_harmonized_block(result, raw_traits$worms, degraded),
      config_hash = harm_config_hash(), degraded = degraded, extra = extra
    )

    saveRDS(cache_data, cache_file)
  }

  return(result)
}


#' Combine per-species trait results into one data frame
#'
#' lookup_species_traits() returns a path-dependent column set (an
#' offline-complete or no-data species returns a narrow frame; a full-pipeline
#' species appends *_confidence / interval / imputation columns). `rbind` errors
#' the moment two rows disagree on columns, which discarded an entire multi-species
#' run. bind_rows() unions the columns and NA-fills the gaps instead. NULL entries
#' (failed lookups) are dropped.
#'
#' @param results_list List of per-species trait data frames (may contain NULL)
#' @return Single data frame with the union of all columns, or an empty
#'   data frame if every entry was NULL
#' @export
combine_trait_results <- function(results_list) {
  results_list <- Filter(Negate(is.null), results_list)
  if (length(results_list) == 0) return(data.frame())

  results_df <- dplyr::bind_rows(results_list)
  rownames(results_df) <- NULL
  results_df
}

#' Look up one species without letting its failure abort a batch (F33)
#'
#' Runs lookup_species_traits(). An error (one taxon with an unexpected
#' database response used to abort a whole Trait Research run) becomes a
#' warning and a row with every trait code NA and the message in `error`.
#'
#' @param species_name Scientific name.
#' @param ... Passed to lookup_species_traits().
#' @return The lookup's data frame, or the one-row error frame.
#' @export
lookup_species_traits_safely <- function(species_name, ...) {
  tryCatch(
    lookup_species_traits(species_name, ...),
    error = function(e) {
      msg <- conditionMessage(e)
      warning(sprintf("[trait_research] lookup failed for '%s': %s", species_name, msg), call. = FALSE)
      data.frame(
        species = species_name,
        MS = NA_character_, FS = NA_character_, MB = NA_character_,
        EP = NA_character_, PR = NA_character_,
        RS = NA_character_, TT = NA_character_, ST = NA_character_,
        source = NA_character_, confidence = "none",
        error = msg,
        stringsAsFactors = FALSE
      )
    }
  )
}

#' Batch lookup traits for multiple species
#'
#' @param species_list Character vector of species names
#' @param ... Additional arguments passed to lookup_species_traits
#' @return Data frame with all species traits (a failed species is a row with
#'   NA codes and its `error`)
#' @export
batch_lookup_traits <- function(species_list, ...) {

  results_list <- list()

  for (i in seq_along(species_list)) {
    message("\n[", i, "/", length(species_list), "] Processing ", species_list[i])

    result <- lookup_species_traits_safely(species_list[i], ...)
    results_list[[i]] <- result

    # Rate limiting handled by api_rate_limiter.R
  }

  combine_trait_results(results_list)
}
