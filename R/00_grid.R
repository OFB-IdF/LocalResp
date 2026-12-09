#' Selection of studied grid cells within an area
#'
#' @inheritParams list_params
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
