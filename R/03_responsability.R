#' Calculate grid cell responsibility
#'
#' @inheritParams plot_surv_eff_cell_min
#' @inheritParams calc_surv_eff_sp
#' @inheritParams select_cells_included
#' @param cd_status character. Name of the column corresponding to species status
#' @param normalize_resp_cell logical. Should the responsibility value be normalized by the maximum number of species in the area
#'
#' @export
#'
calc_cell_resp <- function(surv_eff_cell_min, cell_id = "cd_sig", grid, obs, cd_sp = "cd_ref", species_name = "nom_valide", cd_status = "code_statut", normalize_resp_cell = TRUE) {
  species_ok <- calc_surv_eff_sp(obs = obs)

  cells_ok <- surv_eff_cell_min |>
    dplyr::group_by(.data[[cell_id]]) |>
    dplyr::summarise(eff_ok = all(eff_ok)) |>
    dplyr::filter(eff_ok)

  grid |>
    dplyr::left_join(
      cells_ok |>
        sf::st_drop_geometry() |>
        dplyr::left_join(
          obs |>
            sf::st_drop_geometry() |>
              dplyr::inner_join(
                species_ok |>
                  dplyr::select(.data[[cd_sp]]),
                by = cd_sp
              ),
          by = cell_id
        ) |>
        dplyr::group_by(
          .data[[cd_sp]], .data[[species_name]], .data[[cd_status]]
        ) |>
        dplyr::mutate(cell_tot = dplyr::n_distinct(.data[[cell_id]])) |>
        dplyr::distinct(.data[[cell_id]], .data[[cd_sp]], .data[[species_name]], .data[[cd_status]], cell_tot) |>
        dplyr::mutate(
          resp = 100 / cell_tot
        ),
      by = cell_id
    ) |>
    dplyr::mutate(S_area = dplyr::n_distinct(.data[[cd_sp]][!is.na(.data[[cd_sp]])])) |>
    dplyr::group_by(.data[[cell_id]]) |>
    dplyr::mutate(
      resp_cell = sum(resp) / ifelse(normalize_resp_cell, unique(S_area), 1)
    )

}

#' Plot the map with global grid cells responsibility
#'
#' @param cell_resp Grid cell responsibilities as calculated by `calc_cell_resp`
#' @inheritParams calc_surv_eff_sp
#' @inheritParams select_cells_included
#'
#' @export
#'
plot_cell_resp <- function(cell_resp, cell_id = "cd_sig", area) {
  cell_resp |>
    dplyr::group_by(.data[[cell_id]]) |>
    dplyr::summarise(resp_cell = unique(resp_cell)) |>
    ggplot2::ggplot() +
    ggplot2::geom_sf(data = area) +
    ggplot2::geom_sf(
      mapping = ggplot2::aes(fill = resp_cell)
    ) +
    ggplot2::scale_fill_viridis_b() +
    ggplot2::theme_void()
}

#' Plot grid cell richness
#'
#' @inheritParams calc_surv_eff_sp
#' @inheritParams select_cells_included
#'
#' @export
#'
plot_cell_rich <- function(obs, grid, cell_id = "cd_sig", cd_sp = "cd_ref", area) {
  grid |>
    dplyr::left_join(
      obs |>
        sf::st_drop_geometry() |>
        dplyr::group_by(.data[[cell_id]]) |>
        dplyr::summarise(richness = dplyr::n_distinct(.data[[cd_sp]])),
      by = cell_id
    ) |>
    ggplot2::ggplot() +
    ggplot2::geom_sf(data = area) +
    ggplot2::geom_sf(
      mapping = ggplot2::aes(fill = richness)
    ) +
    ggplot2::scale_fill_viridis_b() +
    ggplot2::theme_void()
}
