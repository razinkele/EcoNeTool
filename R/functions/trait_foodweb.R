# Trait-Based Food Web Construction
# Constructs food webs using trait-matching probabilities
# Based on size class, foraging strategy, mobility, environmental position, and protection

# ============================================================================
# PROBABILITY MATRICES
# ============================================================================

#' Size class × Size class interaction probabilities
#' Consumer size (rows) × Resource size (columns)
#' Only MS3-MS6 are predators; MS7 (XL) excluded as prey
MS_MS <- matrix(
  c(
    0.95, 0.80, 0.50, 0.05, 0.05, 0.05,  # MS3 (SM consumer)
    0.80, 0.95, 0.80, 0.50, 0.05, 0.05,  # MS4 (M consumer)
    0.50, 0.80, 0.95, 0.80, 0.50, 0.05,  # MS5 (ML consumer)
    0.20, 0.50, 0.80, 0.95, 0.80, 0.50   # MS6 (L consumer)
  ),
  nrow = 4, byrow = TRUE,
  dimnames = list(
    Consumer_MS = c("MS3", "MS4", "MS5", "MS6"),
    Resource_MS = c("MS1", "MS2", "MS3", "MS4", "MS5", "MS6")
  )
)

#' Extended size table (EcoNeTool #49): MS1, MS2 and MS7 can also be
#' consumers. MS_MS's four consumer rows follow one diagonal band; extending it
#' gives tiny consumers (zooplankton, protozoa) small prey and lets MS7 (seals,
#' large predators) eat. MS7 is still never prey. Used when `extended_sizes` is
#' TRUE (the default, option `econetool.foodweb.extended_sizes`); FALSE gives
#' the original MS3-MS6-only output.
MS_MS_EXTENDED <- matrix(
  c(
    0.50, 0.05, 0.05, 0.05, 0.05, 0.05,  # MS1 (XS consumer)
    0.80, 0.50, 0.05, 0.05, 0.05, 0.05,  # MS2 (S consumer)
    0.95, 0.80, 0.50, 0.05, 0.05, 0.05,  # MS3 (SM consumer)
    0.80, 0.95, 0.80, 0.50, 0.05, 0.05,  # MS4 (M consumer)
    0.50, 0.80, 0.95, 0.80, 0.50, 0.05,  # MS5 (ML consumer)
    0.20, 0.50, 0.80, 0.95, 0.80, 0.50,  # MS6 (L consumer)
    0.20, 0.20, 0.50, 0.80, 0.95, 0.80   # MS7 (XL consumer)
  ),
  nrow = 7, byrow = TRUE,
  dimnames = list(
    Consumer_MS = paste0("MS", 1:7),
    Resource_MS = c("MS1", "MS2", "MS3", "MS4", "MS5", "MS6")
  )
)

#' The size table in use: MS_MS_EXTENDED when `extended_sizes`, else MS_MS.
#' @param extended_sizes Logical; defaults to option
#'   `econetool.foodweb.extended_sizes` (TRUE when unset).
size_matrix <- function(extended_sizes = getOption("econetool.foodweb.extended_sizes", TRUE)) {
  if (isTRUE(extended_sizes)) MS_MS_EXTENDED else MS_MS
}

#' Foraging strategy × Prey size interaction probabilities
#' Consumer foraging strategy (rows) × Resource size (columns)
#' FS0 (Primary producer) excluded from consumers
FS_MS <- matrix(
  c(
    0.20, 0.50, 0.95, 0.80, 0.50, 0.20,  # FS1 Predator
    0.05, 0.20, 0.50, 0.95, 0.80, 0.50,  # FS2 Scavenger
    0.50, 0.50, 0.50, 0.50, 0.50, 0.50,  # FS3 Omnivore (generalist)
    0.95, 0.80, 0.05, 0.05, 0.05, 0.05,  # FS4 Grazer
    0.80, 0.80, 0.50, 0.05, 0.05, 0.05,  # FS5 Deposit feeder
    0.95, 0.95, 0.20, 0.05, 0.05, 0.05,  # FS6 Filter feeder
    0.05, 0.20, 0.50, 0.80, 0.20, 0.05   # FS7 Xylophagous (wood borer)
  ),
  nrow = 7, byrow = TRUE,
  dimnames = list(
    Consumer_FS = c("FS1", "FS2", "FS3", "FS4", "FS5", "FS6", "FS7"),
    Resource_MS = c("MS1", "MS2", "MS3", "MS4", "MS5", "MS6")
  )
)

#' Mobility × Mobility interaction probabilities
#' Consumer mobility (rows) × Resource mobility (columns)
#' MB1 (sessile consumer) × MB2-MB5 (mobile prey) is 0.10, a calibration
#' placeholder (user-approved, C-5): at 0.05 it sat on the "implausible"
#' floor, and the strict p > threshold test then cut every sessile suspension
#' feeder off from drifting plankton.
MB_MB <- matrix(
  c(
    0.95, 0.10, 0.10, 0.10, 0.10,  # MB1 Sessile
    0.80, 0.95, 0.20, 0.20, 0.20,  # MB2 Passive floater
    0.80, 0.95, 0.95, 0.20, 0.20,  # MB3 Crawler-burrower
    0.80, 0.80, 0.80, 0.80, 0.80,  # MB4 Facultative swimmer
    0.20, 0.50, 0.95, 0.95, 0.95   # MB5 Obligate swimmer
  ),
  nrow = 5, byrow = TRUE,
  dimnames = list(
    Consumer_MB = c("MB1", "MB2", "MB3", "MB4", "MB5"),
    Resource_MB = c("MB1", "MB2", "MB3", "MB4", "MB5")
  )
)

#' Environmental position × Prey size interaction probabilities
#' Consumer environmental position (rows) × Resource size (columns)
#' MS1 copies MS2 and MS6 copies MS5 (nearest-neighbour placeholders until
#' calibrated, F70); before, both fell to a hard-coded 0.05 floor.
#' EP4 (burrowers) feed mainly on small particles and small prey: MS1-MS2 at
#' 0.80, falling with size. Before, MS1-MS2 sat at the 0.05 floor, so no
#' burrowing filter or deposit feeder could eat plankton or detritus-sized prey
#' (coastal example: Bacteria and Bivalve_small had no prey).
EP_MS <- matrix(
  c(
    0.95, 0.95, 0.80, 0.50, 0.05, 0.05,  # EP1 Pelagic (high access to pelagic prey)
    0.80, 0.80, 0.95, 0.80, 0.50, 0.50,  # EP2 Benthopelagic
    0.50, 0.50, 0.80, 0.95, 0.80, 0.80,  # EP3 Epibenthic
    0.80, 0.80, 0.50, 0.20, 0.05, 0.05   # EP4 Endobenthic/Infaunal (small particles)
  ),
  nrow = 4, byrow = TRUE,
  dimnames = list(
    Consumer_EP = c("EP1", "EP2", "EP3", "EP4"),
    Resource_MS = c("MS1", "MS2", "MS3", "MS4", "MS5", "MS6")
  )
)

#' Protection × Prey size interaction probabilities
#' Resource protection (rows) × Resource size (columns)
#' Note: This affects resource vulnerability. PR1 (mucus / cuticle) copies
#' PR0: it gives negligible size-structured protection against gape-limited
#' predators (F71). MS1 copies MS2 and MS6 copies MS5 (F70 placeholders).
PR_MS <- matrix(
  c(
    0.95, 0.95, 0.95, 0.80, 0.50, 0.50,  # PR0 None
    0.95, 0.95, 0.95, 0.80, 0.50, 0.50,  # PR1 Mucus / cuticle
    0.80, 0.80, 0.80, 0.50, 0.05, 0.05,  # PR2 Tube
    0.80, 0.80, 0.80, 0.50, 0.05, 0.05,  # PR3 Burrow
    0.50, 0.50, 0.50, 0.80, 0.50, 0.50,  # PR4 Exoskeleton (thin carapace)
    0.80, 0.80, 0.50, 0.50, 0.20, 0.20,  # PR5 Soft shell
    0.50, 0.50, 0.50, 0.80, 0.50, 0.50,  # PR6 Hard shell
    0.20, 0.20, 0.20, 0.50, 0.20, 0.20,  # PR7 Spines / ossicle plates
    0.20, 0.20, 0.20, 0.50, 0.20, 0.20   # PR8 Armoured
  ),
  nrow = 9, byrow = TRUE,
  dimnames = list(
    Resource_PR = c("PR0", "PR1", "PR2", "PR3", "PR4", "PR5", "PR6", "PR7", "PR8"),
    Resource_MS = c("MS1", "MS2", "MS3", "MS4", "MS5", "MS6")
  )
)

# ============================================================================
# TRAIT DEFINITIONS
# ============================================================================

#' Trait value definitions for reference: derived from the vocabulary labels
#' (TRAIT_VOCAB in R/config/harmonization_config.R, which must be sourced
#' first), so the model, validation, the UI legends and the harmonizers share
#' one set of codes.
TRAIT_DEFINITIONS <- trait_definitions()

# ============================================================================
# CORE FUNCTIONS
# ============================================================================

#' Calculate interaction probability between two species
#'
#' @param consumer_traits Named vector of consumer traits (MS, FS, MB, EP)
#' @param resource_traits Named vector of resource traits (MS, MB, EP, PR)
#' @param extended_sizes If TRUE (default), MS1, MS2 and MS7 can be consumers
#'   (MS_MS_EXTENDED, EcoNeTool #49); FALSE keeps the original MS3-MS6 rule.
#' @return Numeric probability [0, 1] or NA if interaction impossible
#' @examples
#' consumer <- c(MS = "MS4", FS = "FS1", MB = "MB5", EP = "EP4")
#' resource <- c(MS = "MS2", MB = "MB2", EP = "EP4", PR = "PR0")
#' calc_interaction_probability(consumer, resource)
calc_interaction_probability <- function(consumer_traits, resource_traits,
                                         extended_sizes = getOption("econetool.foodweb.extended_sizes", TRUE)) {
  ms_ms <- size_matrix(extended_sizes)

  # Validate required traits
  required_consumer <- c("MS", "FS", "MB", "EP")
  required_resource <- c("MS", "MB", "EP", "PR")

  if (!all(required_consumer %in% names(consumer_traits))) {
    stop("Consumer must have traits: MS, FS, MB, EP")
  }
  if (!all(required_resource %in% names(resource_traits))) {
    stop("Resource must have traits: MS, MB, EP, PR")
  }

  # Extract traits
  c_MS <- consumer_traits["MS"]
  c_FS <- consumer_traits["FS"]
  c_MB <- consumer_traits["MB"]
  c_EP <- consumer_traits["EP"]

  r_MS <- resource_traits["MS"]
  r_MB <- resource_traits["MB"]
  r_EP <- resource_traits["EP"]
  r_PR <- resource_traits["PR"]

  # Exclusion rules
  # 1. MS7 (XL) excluded as prey
  if (r_MS == "MS7") return(0)

  # 2. Only sizes with a row in the size table can be predators: MS3-MS6, or
  #    MS1-MS7 with extended_sizes (EcoNeTool #49).
  if (!c_MS %in% rownames(ms_ms)) return(0)

  # 3. Only FS0 (Primary producer) excluded as consumer
  if (c_FS == "FS0") return(0)  # Only primary producers excluded (FS0)

  # 4. Resource cannot be larger than consumer for most strategies
  # (This is implicit in the MS_MS matrix structure)

  # Initialize probability vector
  probs <- numeric()

  # 1. Size-based predation (MS × MS)
  if (c_MS %in% rownames(ms_ms) && r_MS %in% colnames(ms_ms)) {
    probs <- c(probs, ms_ms[c_MS, r_MS])
  } else {
    return(0)  # Invalid size combination
  }

  # 2. Foraging strategy × prey size (FS × MS)
  if (c_FS %in% rownames(FS_MS) && r_MS %in% colnames(FS_MS)) {
    probs <- c(probs, FS_MS[c_FS, r_MS])
  } else {
    return(0)  # Invalid foraging strategy
  }

  # 3. Mobility matching (MB × MB)
  if (c_MB %in% rownames(MB_MB) && r_MB %in% colnames(MB_MB)) {
    probs <- c(probs, MB_MB[c_MB, r_MB])
  } else {
    return(0)  # Invalid mobility combination
  }

  # 4. Environmental position × prey size (EP × MS). EP_MS covers MS1-MS6;
  # an unknown code is rejected by validate_trait_data() before construction.
  if (c_EP %in% rownames(EP_MS) && r_MS %in% colnames(EP_MS)) {
    probs <- c(probs, EP_MS[c_EP, r_MS])
  } else {
    return(0)
  }

  # 5. Protection × prey size (PR × MS). PR_MS covers PR0-PR8 × MS1-MS6.
  if (r_PR %in% rownames(PR_MS) && r_MS %in% colnames(PR_MS)) {
    probs <- c(probs, PR_MS[r_PR, r_MS])
  } else {
    return(0)
  }

  # Aggregation rule: minimum of all probabilities
  return(min(probs))
}


#' Construct food web from species trait data
#'
#' @param species_data Data frame with columns: species, MS, FS, MB, EP, PR
#' @param threshold A link needs a probability strictly above this (default
#'   0.05, the matrices' "implausible" floor, so floor-valued pairs are not
#'   linked).
#' @param return_probs If TRUE, return probability matrix instead of binary adjacency
#' @param extended_sizes Passed to calc_interaction_probability() (EcoNeTool #49).
#' @return Adjacency matrix (rows = consumers, columns = resources)
#' @export
construct_trait_foodweb <- function(species_data, threshold = 0.05, return_probs = FALSE,
                                    extended_sizes = getOption("econetool.foodweb.extended_sizes", TRUE)) {

  # Validate input
  required_cols <- c("species", "MS", "FS", "MB", "EP", "PR")
  if (!all(required_cols %in% colnames(species_data))) {
    stop(paste("species_data must contain columns:", paste(required_cols, collapse = ", ")))
  }
  # An unknown code used to fall to a silent floor value; now it is an error.
  validation <- validate_trait_data(species_data)
  if (!validation$valid) {
    stop(paste("Invalid trait data:", paste(validation$messages, collapse = "; ")), call. = FALSE)
  }

  n_species <- nrow(species_data)
  species_names <- species_data$species

  # Initialize probability matrix
  prob_matrix <- matrix(0, nrow = n_species, ncol = n_species,
                        dimnames = list(Consumer = species_names, Resource = species_names))

  # validate_trait_data() lets NA codes through. Missing codes are
  # role-aware: calc_interaction_probability() reads MS/FS/MB/EP of the
  # consumer and MS/MB/EP/PR of the resource, so a species without PR still
  # eats and one without FS is still eaten. Report the lost roles once
  # instead of silently yielding 0 (it used to be swallowed by the pair loop).
  sd <- as.data.frame(species_data)
  consumer_traits_used <- c("MS", "FS", "MB", "EP")
  resource_traits_used <- c("MS", "MB", "EP", "PR")
  cannot_eat <- rowSums(is.na(sd[, consumer_traits_used, drop = FALSE])) > 0
  cannot_be_eaten <- rowSums(is.na(sd[, resource_traits_used, drop = FALSE])) > 0
  # One clause per lost role; each species is listed with only the traits it
  # actually lacks for that role, e.g. "pred (missing PR)".
  role_clause <- function(lost, what, traits) {
    if (!any(lost)) return(NULL)
    idx <- which(lost)
    entries <- vapply(head(idx, 10), function(k) {
      miss <- traits[is.na(unlist(sd[k, traits, drop = TRUE]))]
      sprintf("%s (missing %s)", species_names[k], paste(miss, collapse = ", "))
    }, character(1))
    more <- if (length(idx) > 10) sprintf(", ... and %d more", length(idx) - 10) else ""
    sprintf("%d species %s: %s%s", length(idx), what, paste(entries, collapse = ", "), more)
  }
  clauses <- c(role_clause(cannot_be_eaten, "cannot be eaten", resource_traits_used),
               role_clause(cannot_eat, "cannot eat", consumer_traits_used))
  if (length(clauses) > 0) {
    warning(paste0("[trait foodweb] ", paste(clauses, collapse = "; ")), call. = FALSE)
  }
  n_errors <- 0L
  first_error <- NULL

  # Calculate all pairwise probabilities
  for (i in 1:n_species) {
    if (cannot_eat[i]) next
    consumer_traits <- c(
      MS = species_data$MS[i],
      FS = species_data$FS[i],
      MB = species_data$MB[i],
      EP = species_data$EP[i]
    )

    for (j in 1:n_species) {
      # Skip self-loops and resources already reported as uneatable
      if (i == j || cannot_be_eaten[j]) next

      resource_traits <- c(
        MS = species_data$MS[j],
        MB = species_data$MB[j],
        EP = species_data$EP[j],
        PR = species_data$PR[j]
      )

      # Calculate probability
      prob <- tryCatch(
        calc_interaction_probability(consumer_traits, resource_traits,
                                     extended_sizes = extended_sizes),
        error = function(e) {
          # swallow-ok: counted; one aggregate warning() is emitted after the loop
          n_errors <<- n_errors + 1L
          if (is.null(first_error)) first_error <<- conditionMessage(e)
          0
        }
      )

      prob_matrix[i, j] <- prob
    }
  }
  if (n_errors > 0L) {
    warning(sprintf("[trait foodweb] %d species pairs failed and got no link (first error: %s)",
                    n_errors, first_error), call. = FALSE)
  }

  # Return probabilities or binary adjacency matrix
  if (return_probs) {
    return(prob_matrix)
  } else {
    # Apply threshold (strict: a pair AT the threshold is not linked)
    adjacency <- ifelse(prob_matrix > threshold, 1, 0)
    return(adjacency)
  }
}


#' Orient a trait adjacency matrix for CSV export
#'
#' `construct_trait_foodweb()` returns `[consumer, resource]`. The documented
#' network CSV import format (and the app-wide edge contract) is rows = prey,
#' columns = predators, so the matrix is transposed before it is written.
#'
#' @param adj Matrix from `construct_trait_foodweb()` (rows = consumers)
#' @return Matrix `[resource (prey), consumer (predator)]`
#' @export
trait_adjacency_for_export <- function(adj) {
  out <- t(adj)
  names(dimnames(out)) <- NULL
  out
}


#' Convert trait-based food web to igraph object
#'
#' @param species_data Data frame with trait information
#' @param threshold Minimum probability threshold (default 0.05)
#' @param include_probs Include edge weights as probabilities
#' @param extended_sizes Passed to construct_trait_foodweb() (EcoNeTool #49).
#' @return igraph object
#' @export
trait_foodweb_to_igraph <- function(species_data, threshold = 0.05, include_probs = TRUE,
                                    extended_sizes = getOption("econetool.foodweb.extended_sizes", TRUE)) {

  if (!requireNamespace("igraph", quietly = TRUE)) {
    stop("Package 'igraph' is required for this function")
  }

  # Get probability matrix
  prob_matrix <- construct_trait_foodweb(species_data, threshold = 0, return_probs = TRUE,
                                         extended_sizes = extended_sizes)

  # Create edge list from probabilities above threshold.
  # prob_matrix is [consumer, resource]; the graph follows the app-wide edge
  # contract resource (prey) -> consumer (predator), so the columns swap here.
  edges <- which(prob_matrix > threshold, arr.ind = TRUE)
  edge_list <- data.frame(
    from = colnames(prob_matrix)[edges[, 2]],
    to = rownames(prob_matrix)[edges[, 1]],
    probability = prob_matrix[edges]
  )

  # graph_from_data_frame() keys vertices on the FIRST column, so put
  # `species` first whatever the uploaded column order was.
  vertices <- species_data[, c("species", setdiff(names(species_data), "species")), drop = FALSE]

  # Create igraph
  if (include_probs) {
    g <- igraph::graph_from_data_frame(edge_list, directed = TRUE, vertices = vertices)
  } else {
    g <- igraph::graph_from_data_frame(edge_list[, 1:2], directed = TRUE, vertices = vertices)
  }

  return(g)
}


#' Validate trait codes in species data
#'
#' @param species_data Data frame with trait columns
#' @return List with valid (TRUE/FALSE) and messages (character vector)
#' @export
validate_trait_data <- function(species_data) {

  messages <- character()
  valid <- TRUE

  # Check required columns
  required_cols <- c("species", "MS", "FS", "MB", "EP", "PR")
  missing_cols <- setdiff(required_cols, colnames(species_data))
  if (length(missing_cols) > 0) {
    messages <- c(messages, paste("Missing required columns:", paste(missing_cols, collapse = ", ")))
    valid <- FALSE
    return(list(valid = valid, messages = messages))
  }

  # Check for duplicated species names
  if (any(duplicated(species_data$species))) {
    dup_species <- species_data$species[duplicated(species_data$species)]
    messages <- c(messages, paste("Duplicated species:", paste(unique(dup_species), collapse = ", ")))
    valid <- FALSE
  }

  # Validate trait codes against the vocabulary (PR1 and PR4 were missing
  # from the old literal list, F71)
  valid_MS <- trait_codes("MS")
  valid_FS <- trait_codes("FS")
  valid_MB <- trait_codes("MB")
  valid_EP <- trait_codes("EP")
  valid_PR <- trait_codes("PR")

  # Check MS
  invalid_MS <- !species_data$MS %in% valid_MS & !is.na(species_data$MS)
  if (any(invalid_MS, na.rm = TRUE)) {
    messages <- c(messages, sprintf("Invalid MS codes in rows: %s",
                                   paste(which(invalid_MS), collapse = ", ")))
    valid <- FALSE
  }

  # Check FS
  invalid_FS <- !species_data$FS %in% valid_FS & !is.na(species_data$FS)
  if (any(invalid_FS, na.rm = TRUE)) {
    messages <- c(messages, sprintf("Invalid FS codes in rows: %s",
                                   paste(which(invalid_FS), collapse = ", ")))
    valid <- FALSE
  }

  # Check MB
  invalid_MB <- !species_data$MB %in% valid_MB & !is.na(species_data$MB)
  if (any(invalid_MB, na.rm = TRUE)) {
    messages <- c(messages, sprintf("Invalid MB codes in rows: %s",
                                   paste(which(invalid_MB), collapse = ", ")))
    valid <- FALSE
  }

  # Check EP
  invalid_EP <- !species_data$EP %in% valid_EP & !is.na(species_data$EP)
  if (any(invalid_EP, na.rm = TRUE)) {
    messages <- c(messages, sprintf("Invalid EP codes in rows: %s",
                                   paste(which(invalid_EP), collapse = ", ")))
    valid <- FALSE
  }

  # Check PR
  invalid_PR <- !species_data$PR %in% valid_PR & !is.na(species_data$PR)
  if (any(invalid_PR, na.rm = TRUE)) {
    messages <- c(messages, sprintf("Invalid PR codes in rows: %s",
                                   paste(which(invalid_PR), collapse = ", ")))
    valid <- FALSE
  }

  # Warnings for excluded categories
  if (any(species_data$MS == "MS7", na.rm = TRUE)) {
    messages <- c(messages, "Warning: MS7 (XL) species will not appear as prey")
  }
  if (any(species_data$FS == "FS0", na.rm = TRUE)) {
    messages <- c(messages, "Warning: FS0 (Primary producer / none) species will not appear as consumers")
  }

  # Success message
  if (valid && length(messages) == 0) {
    messages <- "All trait codes are valid"
  }

  return(list(valid = valid, messages = messages))
}


#' Create a template data frame for trait-based food web
#'
#' @param n_species Number of species to include in template
#' @return Data frame with example trait data
#' @export
create_trait_template <- function(n_species = 5) {

  example_species <- data.frame(
    species = paste0("Species_", 1:n_species),
    MS = sample(setdiff(trait_codes("MS"), "MS7"), n_species, replace = TRUE),
    FS = sample(setdiff(trait_codes("FS"), c("FS0", "FS3", "FS7")), n_species, replace = TRUE),
    MB = sample(trait_codes("MB"), n_species, replace = TRUE),
    EP = sample(trait_codes("EP"), n_species, replace = TRUE),
    PR = sample(trait_codes("PR"), n_species, replace = TRUE),
    stringsAsFactors = FALSE
  )

  return(example_species)
}


#' Get trait descriptions
#'
#' @param trait_type Type of trait: "MS", "FS", "MB", "EP", or "PR"
#' @return Named character vector of trait descriptions
#' @export
get_trait_descriptions <- function(trait_type = NULL) {
  if (is.null(trait_type)) {
    return(TRAIT_DEFINITIONS)
  } else {
    if (trait_type %in% names(TRAIT_DEFINITIONS)) {
      return(TRAIT_DEFINITIONS[[trait_type]])
    } else {
      stop("trait_type must be one of: MS, FS, MB, EP, PR")
    }
  }
}
