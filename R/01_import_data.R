#' Import data from a geonature export
#'
#' @param file_export character. Path to the (csv) export to be imported
#' @param geom_name character. Name of the column with the textual WKT description of the entry geometry
#' @param crs_import numerical. CRS code of the projection system used in imported data
#' @param obs_id character. Name of the column containing the unique ID of each observation
#' @inheritParams select_cells_included
#' @param thres numerical. Number between 0 and 1 corresponding to the minimal part of the observation objects (length for LINESTRING objects, area for POLYGON objects) that must fell within a single grid cell to keep the observation
#' @param status data frame. Table with the taxa status
#'
#' @export
import_geonat <- function(file_export, geom_name = "geometrie_wkt_4326", crs_import = 4326, obs_id = "id_synthese", cd_sp = "cd_ref", grid, thres = .75, status) {
  obs <- vroom::vroom(file_export) |>
    dplyr::rename(geom = !!geom_name) |>
    sf::st_as_sf(wkt = "geom", crs = crs_import) |>
    sf::st_transform(crs = sf::st_crs(grid)) |>
    sf::st_make_valid() |>
    dplyr::mutate(geom_type = sf::st_geometry_type(geom))

  excluded <- obs |>
    dplyr::filter(!sf::st_is_valid(geom) | geom_type == "GEOMETRYCOLLECTION") |>
    sf::st_drop_geometry()
  excluded |>
    vroom::vroom_write(
      file = "obs_excluded.csv", delim = ";"
    )
  message("\n\n", nrow(excluded), " observations were discarded du to geometry issues (invalid or too complex): see obs_excluded.csv file\n")

  obs <- obs |>
    dplyr::filter(sf::st_is_valid(geom)) |>
    dplyr::filter(geom_type != "GEOMETRYCOLLECTION")


  obs_pt <- obs |>
    dplyr::filter(geom_type == "POINT") |>
    sf::st_intersection(grid)

  obs_l <- obs |>
    dplyr::filter(stringr::str_detect(geom_type, pattern = "LINESTRING")) |>
    dplyr::mutate(total = sf::st_length(geom)) |>
    sf::st_intersection(grid) |>
    dplyr::mutate(
      part = as.numeric(sf::st_length(geom) / total)
    ) |>
    dplyr::group_by(.data[[obs_id]]) |>
    dplyr::filter(max(part) > thres)

  obs_pg <- obs |>
    dplyr::filter(stringr::str_detect(geom_type, pattern = "POLYGON")) |>
    dplyr::mutate(total = sf::st_area(geom)) |>
    sf::st_intersection(grid) |>
    dplyr::mutate(
      part = as.numeric(sf::st_area(geom) / total)
    ) |>
    dplyr::group_by(.data[[obs_id]]) |>
    dplyr::filter(max(part) > thres)

  dplyr::bind_rows(
    obs_pt,
    dplyr::select(obs_l, colnames(obs_pt)),
    dplyr::select(obs_pg, colnames(obs_pt))
  ) |>
    dplyr::filter(all_included) |>
    dplyr::left_join(statuts, by = cd_sp)
}
