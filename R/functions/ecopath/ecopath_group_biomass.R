# ==============================================================================
# ECOPATH GROUP BIOMASS
# ==============================================================================
# One definition of "group biomass" shared by the network import
# (ecopath_import_server.R) and the Rpath conversion (rpath_conversion.R), so
# the two paths agree by construction.
#
# EwE field semantics:
#   - EcopathGroup carries `Biomass` and `Area` (habitat-area fraction, 0-1);
#     there is no second biomass column, and the derived columns
#     (`Production`, `Consumption`) are stored as 0.
#   - `Biomass` is taken as the model-area biomass, used as is. Area is NOT
#     applied. 1.5.0 (#7) multiplied by Area, reading `Biomass` as EwE's
#     "Biomass in habitat area" input; nothing compared that against EwE's own
#     numbers, and EwE's numbers disagree with it:
#       * the Respiration EwE saved for every habitat group (Area < 1) in
#         examples/Coastal model EE 1.ewemdb equals the unscaled Biomass x
#         (QB x (1 - Unassim) - PB), e.g. Polychaetes from B = 4.85, not 0.485;
#       * x Area leaves 3 living groups with EE > 1 in the Coastal model and 38
#         in the published MarMenor model; unscaled, both balance (0 groups).
#   - Not yet confirmed in EwE itself: if EwE's Basic estimates show
#     Polychaetes in the Coastal model at B = 0.485 (EE about 3.3), Area must
#     be applied again.
# ==============================================================================

#' Model-area biomass of each EwE group
#'
#' @param group_table EwE group table (e.g. `group_data` from
#'   parse_ecopath_native_cross_platform()).
#' @param biomass_col Name of the biomass column.
#' @return Numeric vector, one value per row: the stored Biomass (habitat Area
#'   is not applied; see the file header). Missing biomass (NA, the EwE -9999
#'   sentinel, or negative) stays NA_real_ so Ecopath can estimate it; callers
#'   apply their own defaults.
#' @export
ewe_group_biomass <- function(group_table, biomass_col = "Biomass") {
  if (is.null(group_table) || !biomass_col %in% names(group_table)) {
    stop(sprintf("ewe_group_biomass(): group table has no '%s' column", biomass_col),
         call. = FALSE)
  }
  biomass <- suppressWarnings(as.numeric(group_table[[biomass_col]]))
  biomass[is.na(biomass) | biomass < 0] <- NA_real_
  biomass
}
