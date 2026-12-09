#' Package params definitions
#' 
#' @param grid a sf object corresponding to the cell grid used for the analyses
#' @param area a sf object corresponding to the delimitation of the global study area
#' @param thres a numerical value between 0 and 1 defining the proportion of the minimal part of a grid cell within the area to be included in analyses
#' @param file_export character. Path to the (csv) export to be imported
#' @param geom_name character. Name of the column with the textual WKT description of the entry geometry
#' @param crs_import numerical. CRS code of the projection system used in imported data
#' @param obs_id character. Name of the column containing the unique ID of each observation
#' @param thres numerical. Number between 0 and 1 corresponding to the minimal part of the observation objects (length for LINESTRING objects, area for POLYGON objects) that must fell within a single grid cell to keep the observation
#' @param status data frame. Table with the taxa status
#' @param obs data frame. observations data imported with `import_geonat`
#' @param cd_sp character. name of the column corresponding to the unique taxa ID
#' @param species_name character. name of the column corresponding to the species name
#' @param cell_id character. name of the column corresponding to the unique cell grid ID
#' @param date character. name of the column corresponding to observation date
#' @param obs_name character. name of the column with observer names
#' @param separate_observers logical. If several observers are given, separated by ',', should they be considered separately
#' @param eff data frame. survey effort as calculated by `calc_surv_eff_cell`
#' @param richness_p numerical value between 0 and 1. Target percentile of the richness distribution corresponding to a minimal survey effort
#' @param eff_types character vector. Types of effort to be considered among 'observers', 'days', 'obs_days' i.e. combination of observer x day, 'years'.
#' @param surv_eff_cell_min Minimal survey effort as calculated with `calc_surv_eff_cell_min`
#' @param species_label character. Text to be displayed on the graph corresponding to the target richness
#' @param cd_status character. Name of the column corresponding to species status
#' @param normalize_resp_cell logical. Should the responsibility value be normalized by the maximum number of species in the area
#' @param cell_resp Grid cell responsibilities as calculated by `calc_cell_resp`
#' @param top_cells numeric. Number of cells with the highest global responsibility to consider
#' @param top_species numeric. Number of species with the highest contribution to responsibility to consider
#'
#' @name list_params
#'
list_params <- function() {
  
}