#' Selection of studied grid cells within an area
#'
#' @param grid a sf object corresponding to the cell grid used for the analyses
#' @param area a sf object corresponding to the delimitation of the global study area
#' @param thres a numerical value between 0 and 1 defining the proportion of the minimal part of a grid cell within the area to be included in analyses
#'
#' @export
select_cells_included <- function(grid, area, thres = .9) {
  if (!inherits(grid, "sf"))
    stop("grid must be a sf object")
  if (!inherits(area, "sf"))
    stop("area must be a sf object")
  if (!"geometry" %in% names(grid))
    stop("grid object must contain a field named 'geometry'")

  grid |>
    rmapshaper::ms_clip(sf::st_transform(area, crs = sf::st_crs(grid))) |>
    dplyr::mutate(surf = sf::st_area(geometry)) |>
    dplyr::mutate(all_included = surf >= thres * max(surf)) |>
    dplyr::select(-surf)
}

#' Plot the map of selected grid cells
#'
#' @inheritParams select_cells_included
#'
#' @export
plot_cells_included <- function(grid) {
  grid |>
    ggplot2::ggplot() +
    ggplot2::geom_sf(
      mapping = ggplot2::aes(fill = all_included)
    ) +
    ggplot2::theme_void() +
    ggplot2::scale_fill_manual(
      values = c(`TRUE` = "white", `FALSE` = "grey")
    )
}
