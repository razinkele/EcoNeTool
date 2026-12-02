# ==============================================================================
# RPATH DATA CONVERSION
# ==============================================================================
# Convert ECOPATH database imports to Rpath format for mass-balance modeling
#
# Features:
#   - Check Rpath package installation
#   - Convert ECOPATH group and diet data to Rpath.params
#   - Validate parameter completeness
#   - Handle missing values and edge cases
#
# Installation:
#   remotes::install_github("noaa-edab/Rpath", build_vignettes=TRUE)
#
# References:
#   - Lucey et al. (2020) Ecological Modelling 427: 109057
#   - Whitehouse & Aydin (2020) Ecological Modelling 429: 109074
#   - https://noaa-edab.github.io/Rpath/
#
# ==============================================================================

#' Diet-column sum tolerance shared by the converter and the UI diet panel
#'
#' EwE exports round-trip diet fractions with small residues above 1 (e.g.
#' 1.000500). 1e-3 clears those rounding residues (up to 5e-4 seen in
#' examples/LT2022_0.5ST_final7.eweaccdb) while still catching real
#' over-full diets.
RPATH_DIET_SUM_TOL <- 1e-3

# ==============================================================================
# DIET-MATRIX CELL EDITING
# ==============================================================================

#' Apply a single diet-matrix cell edit
#'
#' Pure helper behind the diet_matrix_table cell-edit observer. DT's
#' `_cell_edit` event reports `row` as a 1-based R index already; only `col`
#' is 0-based (and only because the table renders with rownames = FALSE). The
#' observer previously added 1 to BOTH, so every edit landed on the next prey
#' row - silently balancing Ecopath on a diet matrix the user never entered,
#' and growing the column to nrow+1 (a ragged data.table) when the last row
#' was edited. Keeping this as a pure function makes the index contract
#' testable without a Shiny session.
#'
#' @param diet data.table diet matrix: first column is the prey/Group name,
#'   remaining columns are predators; rows are prey.
#' @param edit_info The `input$..._cell_edit` list with `row`, `col`, `value`.
#' @return list(diet = <updated or unchanged>, status = "ok"|"skip"|"invalid").
#'   "skip" = edit targeted the non-editable Group column; "invalid" = value
#'   outside [0, 1]; in both cases `diet` is returned unchanged.
#' @export
apply_diet_cell_edit <- function(diet, edit_info) {
  row <- edit_info$row          # DT _cell_edit row is already 1-based
  col <- edit_info$col + 1      # DT col is 0-based (rownames = FALSE)

  if (col == 1) return(list(diet = diet, status = "skip"))  # Group column

  new_value <- as.numeric(edit_info$value)
  if (!is.na(new_value) && (new_value < 0 || new_value > 1)) {
    return(list(diet = diet, status = "invalid"))
  }

  col_name <- names(diet)[col]
  diet[[col_name]][row] <- new_value
  list(diet = diet, status = "ok")
}

# ==============================================================================
# DIET-MATRIX CONSTRUCTION (pure: no Rpath needed)
# ==============================================================================

#' Build the Rpath diet data frame from EwE group and diet tables
#'
#' Rows are prey groups (Type < 3) plus "Import"; columns are "Group" followed
#' by one column per predator (Type < 2). Cell [prey, predator] is the diet
#' proportion; absent links are 0. Cannibalism (a group eating itself) is
#' KEPT as entered: Rpath solves trophic levels as a linear system, so a
#' self-loop is well defined, and zeroing it without renormalising left the
#' predator's diet summing to less than 1.
#'
#' @param living_groups EwE group table (GroupName, Type, GroupID), fleets and
#'   any dummy fleet already appended.
#' @param diet EwE diet table with PredID, PreyID, Diet (may be NULL/empty).
#' @return data.frame with a "Group" column plus one numeric column per
#'   predator.
#' @export
build_rpath_diet_frame <- function(living_groups, diet) {
  # Get predator groups (Type < 2: consumers and producers)
  predator_groups <- living_groups[!is.na(living_groups$Type) & living_groups$Type < 2, ]

  # Get prey groups (Type < 3: all except fleets)
  prey_groups <- living_groups[!is.na(living_groups$Type) & living_groups$Type < 3, ]

  if (nrow(predator_groups) == 0) {
    stop("No predator groups found (Type < 2). Check that Type column is correctly set.")
  }
  if (nrow(prey_groups) == 0) {
    stop("No prey groups found (Type < 3). Check that Type column is correctly set.")
  }

  # Rows: prey + Import, Columns: Group + predators
  diet_df <- data.frame(Group = c(prey_groups$GroupName, "Import"), stringsAsFactors = FALSE)
  for (pred_name in predator_groups$GroupName) {
    diet_df[[pred_name]] <- NA_real_
  }

  if (!is.null(diet) && nrow(diet) > 0) {
    required_diet_cols <- c("PredID", "PreyID", "Diet")
    missing_diet_cols <- setdiff(required_diet_cols, names(diet))
    if (length(missing_diet_cols) > 0) {
      stop("diet_data missing required columns: ", paste(missing_diet_cols, collapse = ", "),
           "\nAvailable columns: ", paste(names(diet), collapse = ", "))
    }

    for (i in seq_len(nrow(diet))) {
      pred_id <- diet$PredID[i]
      prey_id <- diet$PreyID[i]
      diet_val <- diet$Diet[i]
      if (is.na(pred_id) || is.na(prey_id) || is.na(diet_val)) next

      pred_match <- predator_groups[predator_groups$GroupID == pred_id, ]
      prey_match <- prey_groups[prey_groups$GroupID == prey_id, ]
      if (nrow(pred_match) == 0 || nrow(prey_match) == 0) next

      pred_name <- pred_match$GroupName[1]
      prey_name <- prey_match$GroupName[1]
      prey_row <- which(diet_df$Group == prey_name)

      if (length(prey_row) == 1 && pred_name %in% colnames(diet_df)) {
        diet_df[prey_row, pred_name] <- diet_val
      } else if (length(prey_row) > 1) {
        warning("Multiple matches found for prey: ", prey_name, ". Using first match.",
                call. = FALSE)
        diet_df[prey_row[1], pred_name] <- diet_val
      }
    }
  }

  # EwE keeps a consumer's imported share of its diet in EcopathGroup.ImpVar,
  # not in EcopathDietComp (diet + ImpVar = 1). Dropping it left those diets
  # summing to < 1, so the predator was under-fed in Ecosim from year 1.
  if ("ImpVar" %in% names(predator_groups)) {
    imp_share <- .ewe_zero_missing(predator_groups$ImpVar)
    imp_share[predator_groups$Type >= 1] <- 0  # producers have no diet
    import_row <- which(diet_df$Group == "Import")
    for (k in which(imp_share > 0)) diet_df[import_row, predator_groups$GroupName[k]] <- imp_share[k]
  }

  # Rpath can't handle NA values in the diet matrix: no link = 0.
  for (col in setdiff(colnames(diet_df), "Group")) {
    diet_df[[col]][is.na(diet_df[[col]])] <- 0.0
  }

  check_rpath_diet_sums(diet_df)
  diet_df
}

#' Warn about predator diet columns summing to more than 1
#'
#' The data are not changed: an over-full diet is a data-entry problem the
#' user must fix, and silently rescaling it would hide that.
#'
#' @param diet_df Diet data frame from build_rpath_diet_frame().
#' @param tol Tolerance above 1 before warning (default RPATH_DIET_SUM_TOL).
#' @return Invisibly, the names of the offending predator columns.
#' @export
check_rpath_diet_sums <- function(diet_df, tol = RPATH_DIET_SUM_TOL) {
  cols <- setdiff(names(diet_df), "Group")
  sums <- vapply(cols, function(col) sum(diet_df[[col]], na.rm = TRUE), numeric(1))
  over <- cols[sums > 1 + tol]
  for (col in over) {
    warning(sprintf("[rpath conversion] diet of '%s' sums to %.6f (> 1); data left unchanged",
                    col, sums[[col]]), call. = FALSE)
  }

  # A group whose diet is (almost) entirely itself makes Rpath's TL/balance
  # system singular (an opaque Lapack error). Warn so the cause is visible.
  for (col in cols) {
    self_row <- diet_df$Group == col
    self_val <- diet_df[[col]][self_row]
    if (length(self_val) == 1 && !is.na(self_val) && self_val >= 1 - tol) {
      warning(sprintf(
        "[rpath conversion] '%s' is a pure-cannibal group (self-diet = %.6f); Rpath balance may fail",
        col, self_val), call. = FALSE)
    }
  }

  invisible(over)
}

# ==============================================================================
# PACKAGE CHECK AND INSTALLATION
# ==============================================================================

check_rpath_installed <- function() {
  #' Check if Rpath Package is Installed
  #'
  #' Checks for Rpath package and provides installation instructions if missing
  #'
  #' @return TRUE if installed, stops with instructions if not
  #' @export

  if (!requireNamespace("Rpath", quietly = TRUE)) {
    stop(
      "Package 'Rpath' required for ECOPATH/ECOSIM functionality.\n",
      "\n",
      "Installation instructions:\n",
      "1. Install remotes package: install.packages('remotes')\n",
      "2. Install Rpath from GitHub:\n",
      "   remotes::install_github('noaa-edab/Rpath', build_vignettes=TRUE)\n",
      "\n",
      "Alternative (if issues):\n",
      "   install.packages('pak')\n",
      "   pak::pak('noaa-edab/Rpath')\n",
      "\n",
      "Documentation: https://noaa-edab.github.io/Rpath/\n"
    )
  }

  return(TRUE)
}

# ==============================================================================
# FLEETS, CATCHES AND DETRITUS FATE (E1 / F42)
# ==============================================================================

# EwE codes a missing value as -9999; a catch or fate cell like that is 0.
.ewe_zero_missing <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x[is.na(x) | x <= -9000] <- 0
  x
}

#' Fleet names and landing / discard matrices from EwE fleet and catch tables
#'
#' @param groups Non-fleet groups (GroupID, GroupName, Type), in model order.
#' @param fleet_data EcopathFleet (FleetID, FleetName, optional Sequence), or NULL.
#' @param catch_data EcopathCatch (GroupID, FleetID, Landing, Discards), or NULL.
#' @return `list(fleets, fleet_ids, landings, discards)`. `landings` and
#'   `discards` are group x fleet matrices; `fleet_ids` names each fleet by its
#'   FleetID. Catch rows whose GroupID or FleetID is unknown are dropped with a
#'   warning.
#' @keywords internal
build_fleet_table <- function(groups, fleet_data, catch_data) {
  groups <- groups[groups$Type < 3, , drop = FALSE]
  fleets <- character(0)
  fleet_ids <- character(0)
  if (!is.null(fleet_data) && nrow(fleet_data) > 0) {
    if ("Sequence" %in% names(fleet_data)) {
      fleet_data <- fleet_data[order(fleet_data$Sequence), , drop = FALSE]
    }
    fleets <- make.unique(trimws(as.character(fleet_data$FleetName)))
    fleet_ids <- stats::setNames(as.character(fleet_data$FleetID), fleets)
  }

  dims <- list(groups$GroupName, fleets)
  landings <- matrix(0, nrow(groups), length(fleets), dimnames = dims)
  discards <- matrix(0, nrow(groups), length(fleets), dimnames = dims)

  if (length(fleets) > 0 && !is.null(catch_data) && nrow(catch_data) > 0) {
    g <- groups$GroupName[match(catch_data$GroupID, groups$GroupID)]
    f <- fleets[match(as.character(catch_data$FleetID), fleet_ids)]
    unknown <- is.na(g) | is.na(f)
    if (any(unknown)) {
      warning(sprintf(
        "[rpath] dropped %d EcopathCatch row(s) with unknown GroupID/FleetID: %s",
        sum(unknown),
        paste(sprintf("(%s, %s)", catch_data$GroupID[unknown], catch_data$FleetID[unknown]), collapse = ", ")
      ), call. = FALSE)
    }
    land <- .ewe_zero_missing(catch_data$Landing)
    disc <- if ("Discards" %in% names(catch_data)) .ewe_zero_missing(catch_data$Discards) else 0 * land
    for (i in which(!unknown)) {
      landings[g[i], f[i]] <- landings[g[i], f[i]] + land[i]
      discards[g[i], f[i]] <- discards[g[i], f[i]] + disc[i]
    }
  }

  list(fleets = fleets, fleet_ids = fleet_ids, landings = landings, discards = discards)
}

#' Detritus-fate matrix (groups and fleets x detritus pools)
#'
#' The fate of a group's losses is EcopathDietComp.DetritusFate on the rows
#' whose PreyID is a detritus group. A fleet's discard fate comes from
#' EcopathDiscardFate. Living groups and fleets with no fate send everything to
#' the first detritus pool, with one warning per kind.
#'
#' @param groups Non-fleet groups (GroupID, GroupName, Type), in model order.
#' @param diet_data EcopathDietComp, optionally with DetritusFate.
#' @param discard_fate EcopathDiscardFate (GroupID, FleetID, DiscardFate), or NULL.
#' @param fleet_table Result of build_fleet_table().
#' @return Numeric matrix, rows = groups then fleets, columns = detritus names.
#' @keywords internal
build_detfate_table <- function(groups, diet_data, discard_fate, fleet_table) {
  groups <- groups[groups$Type < 3, , drop = FALSE]
  det <- groups[groups$Type == 2, , drop = FALSE]
  if (nrow(det) == 0) stop("The model has no detritus group (Type 2); Rpath needs at least one")
  fleets <- fleet_table$fleets
  fate <- matrix(0, nrow(groups) + length(fleets), nrow(det),
                 dimnames = list(c(groups$GroupName, fleets), det$GroupName))

  if (!is.null(diet_data) && "DetritusFate" %in% names(diet_data)) {
    rows <- diet_data[diet_data$PreyID %in% det$GroupID, , drop = FALSE]
    pred <- groups$GroupName[match(rows$PredID, groups$GroupID)]
    pool <- det$GroupName[match(rows$PreyID, det$GroupID)]
    val <- .ewe_zero_missing(rows$DetritusFate)
    ok <- !is.na(pred) & !is.na(pool)
    for (i in which(ok)) fate[pred[i], pool[i]] <- val[i]
  }

  if (length(fleets) > 0 && !is.null(discard_fate) && nrow(discard_fate) > 0) {
    f <- fleets[match(as.character(discard_fate$FleetID), fleet_table$fleet_ids)]
    pool <- det$GroupName[match(discard_fate$GroupID, det$GroupID)]
    val <- .ewe_zero_missing(discard_fate$DiscardFate)
    for (i in which(!is.na(f) & !is.na(pool))) fate[f[i], pool[i]] <- val[i]
  }

  # Type < 2 is "living", including mixotrophs (0 < Type < 1).
  living <- groups$GroupName[groups$Type < 2]
  no_fate <- living[rowSums(fate[living, , drop = FALSE]) == 0]
  if (length(no_fate) > 0) {
    fate[no_fate, 1] <- 1
    warning(sprintf("[rpath] no detritus fate for %d group(s); sent to '%s': %s",
                    length(no_fate), det$GroupName[1], paste(no_fate, collapse = ", ")), call. = FALSE)
  }
  no_disc <- fleets[rowSums(fate[fleets, , drop = FALSE]) == 0]
  if (length(no_disc) > 0) {
    fate[no_disc, 1] <- 1
    warning(sprintf("[rpath] no discard fate for fleet(s) %s; sent to '%s'",
                    paste(no_disc, collapse = ", "), det$GroupName[1]), call. = FALSE)
  }
  fate
}

#' Real fishing fleets of a converted model (Type 3, excluding DummyFleet)
#'
#' @param params Rpath params from convert_ecopath_to_rpath(), or NULL.
#' @return Character vector of fleet names.
#' @keywords internal
rpath_fishing_fleets <- function(params) {
  if (is.null(params) || is.null(params$model)) return(character(0))
  fleets <- params$model$Group[params$model$Type == 3]
  setdiff(fleets, "DummyFleet")
}

# ==============================================================================
# DATA CONVERSION: ECOPATH DATABASE → RPATH FORMAT
# ==============================================================================

convert_ecopath_to_rpath <- function(ecopath_data, model_name = "EcoNeTool Model") {
  #' Convert ECOPATH Database Import to Rpath Format
  #'
  #' Transforms ECOPATH group and diet data into Rpath parameter format
  #' for mass-balance modeling and dynamic simulations
  #'
  #' @param ecopath_data List with group_data and diet_data from parse_ecopath_native()
  #' @param model_name Character string for model identification
  #' @return Rpath.params object ready for model balancing
  #' @export

  check_rpath_installed()

  message("Converting ECOPATH data to Rpath format...")
  message("Model: ", model_name)

  # Validate input structure
  if (!is.list(ecopath_data)) {
    stop("ecopath_data must be a list")
  }
  if (is.null(ecopath_data$group_data)) {
    stop("ecopath_data must contain 'group_data' element")
  }
  if (is.null(ecopath_data$diet_data)) {
    stop("ecopath_data must contain 'diet_data' element")
  }

  # Extract data
  groups <- ecopath_data$group_data
  diet <- ecopath_data$diet_data

  # Validate groups data
  required_cols <- c("GroupName", "Type", "GroupID")
  missing_cols <- setdiff(required_cols, names(groups))
  if (length(missing_cols) > 0) {
    stop("group_data missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  message("  Groups: ", nrow(groups), " rows")
  message("  Diet entries: ", nrow(diet), " rows")

  # Clean group names (trim whitespace) for consistency
  groups$GroupName <- trimws(groups$GroupName)

  # Validate Type column (critical for Rpath)
  if (any(is.na(groups$Type))) {
    na_groups <- groups$GroupName[is.na(groups$Type)]
    stop("Groups have missing Type values: ", paste(na_groups, collapse = ", "),
         "\nType must be: 0 (consumer), 1 (producer), 2 (detritus), or 3 (fleet)")
  }

  # Filter out groups with Type < 0 (usually invalid entries). EwE never stores
  # fleets as Type-3 EcopathGroup rows; any that a CSV import carries are
  # treated as fleets with no catch data.
  groups <- groups[!is.na(groups$Type) & groups$Type >= 0, ]
  csv_fleets <- trimws(groups$GroupName[groups$Type == 3])

  # Rpath reads its columns positionally and expects living groups, then
  # detritus, then fleets. EwE databases list detritus by GroupID, often first.
  living_groups <- groups[groups$Type < 3, ]
  seq_key <- if ("Sequence" %in% names(living_groups)) living_groups$Sequence else seq_len(nrow(living_groups))
  living_groups <- living_groups[order(living_groups$Type == 2, seq_key), ]

  # Fleets, landings and discards (EcopathFleet / EcopathCatch, F42)
  fleet_table <- build_fleet_table(living_groups, ecopath_data$fleet_data, ecopath_data$catch_data)
  if (length(fleet_table$fleets) == 0 && length(csv_fleets) > 0) {
    fleet_table <- build_fleet_table(
      living_groups,
      data.frame(FleetID = seq_along(csv_fleets), FleetName = csv_fleets, stringsAsFactors = FALSE),
      NULL
    )
  }
  dummy_fleet <- length(fleet_table$fleets) == 0
  if (dummy_fleet) {
    # Rpath's 1:length(fleet.group) loops break with zero fleets.
    message("  → No fleet data: adding DummyFleet (the model has no fishing)")
    fleet_table <- build_fleet_table(
      living_groups,
      data.frame(FleetID = -1, FleetName = "DummyFleet", stringsAsFactors = FALSE),
      NULL
    )
  }
  fleets <- fleet_table$fleets

  n_living <- sum(living_groups$Type < 2)
  n_detritus <- sum(living_groups$Type == 2)
  message("  → Living groups: ", n_living)
  message("  → Detritus pools: ", n_detritus)
  message("  → Fleets: ", paste(fleets, collapse = ", "))

  params <- Rpath::create.rpath.params(
    group = c(living_groups$GroupName, fleets),
    type = c(living_groups$Type, rep(3, length(fleets)))
  )
  model <- params$model
  n_fleet_rows <- length(fleets)
  pad <- function(x) c(x, rep(NA_real_, n_fleet_rows))

  # ===========================================================================
  # BASIC PARAMETERS (from EcopathGroup table)
  # ===========================================================================

  # Helper function to clean ECOPATH missing value indicators
  clean_ecopath_missing <- function(x) {
    # ECOPATH uses -9999 as missing value indicator
    # Replace with NA for Rpath
    x[x < -9000] <- NA
    return(x)
  }

  # Biomass (B) - tons/km²
  # Total-area biomass (Biomass in habitat area x Area); see ewe_group_biomass().
  data.table::set(model, j = "Biomass", value = pad(ewe_group_biomass(living_groups)))
  data.table::set(model, j = "PB", value = pad(clean_ecopath_missing(living_groups$ProdBiom)))
  data.table::set(model, j = "QB", value = pad(clean_ecopath_missing(living_groups$ConsBiom)))
  if ("EcoEfficiency" %in% names(living_groups)) {
    ee <- clean_ecopath_missing(living_groups$EcoEfficiency)
    ee[living_groups$Type == 2] <- NA  # EwE stores an EE for detritus; Rpath rejects it
    data.table::set(model, j = "EE", value = pad(ee))
  }
  # Rpath's BioAcc is absolute (t/km2/yr), i.e. EwE's BiomAcc. EwE's
  # BiomAccRate is BiomAcc / Biomass; feeding the rate in as an absolute value
  # gave e.g. EE = -77 for a 0.006 t/km2 seabird with rate -0.1.
  if ("BiomAcc" %in% names(living_groups)) {
    data.table::set(model, j = "BioAcc", value = pad(clean_ecopath_missing(living_groups$BiomAcc)))
  } else if ("BiomAccRate" %in% names(living_groups)) {
    ba <- clean_ecopath_missing(living_groups$BiomAccRate) * ewe_group_biomass(living_groups)
    data.table::set(model, j = "BioAcc", value = pad(ba))
  }
  # rpath() solves with Ex = catch + BioAcc and only fills a missing BioAcc
  # with 0 afterwards, so an NA silently gives EE = 0 for every group.
  no_ba <- which(model$Type < 3 & is.na(model$BioAcc))
  if (length(no_ba) > 0) data.table::set(model, i = no_ba, j = "BioAcc", value = 0)
  if ("Unassim" %in% names(living_groups)) {
    data.table::set(model, j = "Unassim", value = pad(clean_ecopath_missing(living_groups$Unassim)))
  }

  # ===========================================================================
  # DETRITUS FATE, LANDINGS AND DISCARDS (Rpath's own columns, F42)
  # ===========================================================================

  fate <- build_detfate_table(living_groups, diet, ecopath_data$discard_fate, fleet_table)
  for (pool in colnames(fate)) {
    data.table::set(model, j = pool, value = unname(fate[model$Group, pool]))
  }
  for (f in fleets) {
    data.table::set(model, j = f, value = pad(unname(fleet_table$landings[, f])))
    data.table::set(model, j = paste0(f, ".disc"), value = pad(unname(fleet_table$discards[, f])))
  }
  params$model <- model
  if (dummy_fleet) attr(params, "econetool_dummy_fleet") <- TRUE
  attr(params, "fleet_summary") <- list(
    fleets = if (dummy_fleet) character(0) else fleets,
    n_landings = sum(fleet_table$landings > 0),
    n_discards = sum(fleet_table$discards > 0)
  )

  # Catch / Immigration / Emigration have no Rpath column; extra list
  # elements are ignored by rpath() and survive data.table::copy().
  #
  # Net migration (Emigration - Immigration, t/km2/yr) enters EwE's Ecopath
  # equation exactly where Rpath's BioAcc does (B*PB*EE = M2 + Y + E + BA), so
  # it is folded into BioAcc: EE then matches EwE (Coastal immigration groups
  # had EE up to 363 without it). BioAcc does not enter Ecosim, so
  # setup_ecosim_scenario() adds the same flux back as ForcedMigrate =
  # NetMigration / B, which keeps the t0 derivative equal to the real BioAcc.
  # Rsim migration is proportional to B, EwE immigration is a constant flux,
  # so the two diverge once biomass moves.
  extra_cols <- intersect(c("Catch", "Immigration", "Emigration"), names(living_groups))
  if (length(extra_cols) > 0 || "EmigRate" %in% names(living_groups)) {
    extras <- data.frame(Group = living_groups$GroupName, stringsAsFactors = FALSE)
    for (col in extra_cols) extras[[col]] <- .ewe_zero_missing(living_groups[[col]])
    emig <- if ("Emigration" %in% extra_cols) extras$Emigration else rep(0, nrow(extras))
    if ("EmigRate" %in% names(living_groups)) {
      # EmigRate is Emigration / B (like BiomAccRate); use it where only the rate is set
      rate_only <- emig == 0 & .ewe_zero_missing(living_groups$EmigRate) != 0
      emig[rate_only] <- (.ewe_zero_missing(living_groups$EmigRate) *
                            ewe_group_biomass(living_groups))[rate_only]
    }
    immig <- if ("Immigration" %in% extra_cols) extras$Immigration else rep(0, nrow(extras))
    net <- emig - immig
    net[!is.finite(net) | living_groups$Type >= 2] <- 0  # detritus has no migration
    extras$NetMigration <- net
    params$econetool_extras <- extras
    if (any(net != 0)) {
      idx <- match(extras$Group[net != 0], model$Group)
      ba <- model$BioAcc[idx]
      ba[is.na(ba)] <- 0
      data.table::set(model, i = idx, j = "BioAcc", value = ba + net[net != 0])
      params$model <- model
    }
  }

  # ===========================================================================
  # DIET COMPOSITION MATRIX
  # ===========================================================================

  message("  → Diet links: ", nrow(diet))

  diet_df <- build_rpath_diet_frame(living_groups, diet)

  # Convert to data.table (Rpath requires data.table, not data.frame)
  params$diet <- data.table::as.data.table(diet_df)

  # ===========================================================================
  # STANZA GROUPS (multi-stanza species)
  # ===========================================================================

  # Check if stanza data available
  if ("StanzaID" %in% names(living_groups)) {
    # Create stanza structure for age-structured groups
    stanza_groups <- unique(living_groups$StanzaID[living_groups$StanzaID > 0])

    if (length(stanza_groups) > 0) {
      message("  → Stanza groups: ", length(stanza_groups))

      # Initialize stanza parameters
      params$stanzas <- list()

      for (stanza_id in stanza_groups) {
        stanza_members <- living_groups[living_groups$StanzaID == stanza_id, ]

        params$stanzas[[stanza_id]] <- list(
          StanzaName = stanza_members$GroupName[1],
          nstanzas = nrow(stanza_members),
          VBGF_Ksp = mean(stanza_members$vbK, na.rm = TRUE),
          Wmat = mean(stanza_members$Winf, na.rm = TRUE)
        )
      }
    }
  }

  # ===========================================================================
  # PEDIGREE (uncertainty/quality indicators)
  # ===========================================================================

  # If pedigree data available, add confidence levels
  if ("BiomassCV" %in% names(living_groups)) {
    params$pedigree <- data.frame(
      Group = living_groups$GroupName,
      B = living_groups$BiomassCV,
      PB = living_groups$ProdBiomCV,
      QB = living_groups$ConsBiomCV
    )
  }

  # ===========================================================================
  # VALIDATION: Check for critical missing values
  # ===========================================================================

  message("\nValidating Rpath parameters...")

  # For each living group (not fleets), check we have enough data
  for (i in 1:nrow(params$model)) {
    group_name <- params$model$Group[i]
    group_type <- params$model$Type[i]

    # Skip fleets (Type == 3)
    if (group_type == 3) next

    # Get parameter values
    b <- params$model$Biomass[i]
    pb <- params$model$PB[i]
    qb <- params$model$QB[i]
    ee <- params$model$EE[i]

    # Count how many parameters are NOT NA
    n_params <- sum(!is.na(c(b, pb, qb, ee)))

    # Ecopath requires at least 3 out of 4 parameters
    if (n_params < 3) {
      warning("Group '", group_name, "' has only ", n_params, " parameters (needs at least 3):",
              "\n  Biomass: ", ifelse(is.na(b), "MISSING", b),
              "\n  P/B: ", ifelse(is.na(pb), "MISSING", pb),
              "\n  Q/B: ", ifelse(is.na(qb), "MISSING", qb),
              "\n  EE: ", ifelse(is.na(ee), "MISSING", ee))
    }

    # Check for invalid values (negative or zero where not allowed)
    if (!is.na(pb) && pb <= 0) {
      warning("Group '", group_name, "' has invalid P/B: ", pb, " (must be > 0)")
    }
    if (!is.na(qb) && qb <= 0) {
      warning("Group '", group_name, "' has invalid Q/B: ", qb, " (must be > 0)")
    }
    if (!is.na(ee) && (ee < 0 || ee > 1)) {
      warning("Group '", group_name, "' has invalid EE: ", ee, " (must be 0-1)")
    }
  }

  net_mig <- params$econetool_extras$NetMigration
  attr(params, "migration_summary") <- list(
    n_migration = if (is.null(net_mig)) 0L else sum(net_mig != 0),
    n_import = sum(unlist(params$diet[params$diet$Group == "Import", -1, with = FALSE]) > 0, na.rm = TRUE)
  )

  # Rpath's own schema check. Its warnings are kept on the object and
  # re-raised; hard failures are reported by the balance step.
  check_warnings <- character()
  withCallingHandlers(
    Rpath::check.rpath.params(params),
    warning = function(w) {
      check_warnings <<- c(check_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  attr(params, "check_warnings") <- check_warnings
  for (msg in check_warnings) warning(paste("[rpath] check.rpath.params:", msg), call. = FALSE)

  message("✓ Validation complete")
  message("✓ Conversion complete")
  message("  → Ready for mass-balance with rpath()")

  return(params)
}
