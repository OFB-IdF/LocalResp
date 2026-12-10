#' Calculate grid cell responsibility
#'
#' @inheritParams list_params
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
    ) |>
    dplyr::ungroup()

}

#' Plot the map with global grid cells responsibility
#'
#' @inheritParams list_params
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
#' @inheritParams list_params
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

#' plot species distribution over richness or responsibility maps
#'
#' @inheritParams list_params
#'
#' @export
#'
plot_species_map <- function(obs, taxa, species_name = "nom_valide", grid, cell_resp, cell_id = "cd_sig", cd_sp = "cd_ref", area, symb_size = 1.5, background = "responsibility") {
  if (background == "richness") {
    bg <- plot_cell_rich(obs, grid, cell_id, cd_sp, area)
  } else {
    bg <- plot_cell_resp(cell_resp, cell_id = "cd_sig", area)
  }

  bg +
    ggplot2::geom_sf(
      data = obs |>
        dplyr::filter(
          stringr::str_detect(
            .data[[species_name]],
            pattern = taxa
          )
        ) |>
        sf::st_centroid(),
      size = symb_size
    ) +
    ggplot2::labs(title = taxa)
}

#' Plot heatmap of the species contributions to cells with highest responsibility
#'
#' @inheritParams list_params
#'
#' @export
#'
plot_resp_contrib_sp <- function(cell_resp, cell_id = "cd_sig", species_name = "nom_valide", cd_status = "code_statut", top_cells = 10, top_species = 20) {
  cell_resp |>
    sf::st_drop_geometry() |>
    dplyr::group_by(.data[[cell_id]]) |>
    dplyr::mutate(
      resp_tot = sum(resp)
    ) |>
    dplyr::group_by(
      .data[[species_name]], .data[[cd_status]], .data[[cell_id]]
      ) |>
    dplyr::mutate(
      resp_rel_sp = 100 * resp / resp_tot
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(!is.na(resp_tot)) |>
    dplyr::mutate(
      cell_seq = .data[[cell_id]] |>
        forcats::fct_reorder(resp_tot, .desc = TRUE) |>
        as.numeric()
    ) |>
    dplyr::filter(cell_seq <= top_cells) |>
    dplyr::mutate(
      sp_seq = .data[[species_name]] |>
        forcats::fct_reorder(resp_rel_sp, .desc = TRUE) |>
        as.numeric()
    ) |>
    dplyr::filter(sp_seq <= top_species) |>
    dplyr::mutate(
      x = .data[[cell_id]],
      species_label = .data[[species_name]] |>
        paste0(" (", .data[[cd_status]], ")") |>
        forcats::fct_reorder(resp_rel_sp)
    ) |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = x,
        y = species_label,
        fill = resp_rel_sp
        )
    ) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_viridis_b() +
    templatesOFB::theme_ofb()  +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(hjust = 0),
      axis.ticks = ggplot2::element_blank(),
      axis.line = ggplot2::element_blank()
    )
}

#' Plot species contribution to responsibility according to their status
#'
#' @inheritParams list_params
#'
#' @export
#'
plot_resp_contrib_status <- function(cell_resp, cd_status = "code_statut", cell_id = "cd_sig", species_name = "nom_valide") {
  cell_resp |>
    sf::st_drop_geometry() |>
    dplyr::group_by(.data[[cell_id]]) |>
    dplyr::mutate(
      resp_tot = sum(resp)
    ) |>
    dplyr::group_by(
      .data[[species_name]], .data[[cd_status]], .data[[cell_id]]
    ) |>
    dplyr::mutate(
      status = .data[[cd_status]],
      resp_rel_sp = 100 * resp / resp_tot
    ) |>
    dplyr::ungroup() |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = resp_rel_sp,
        y = status
      )
    ) +
    ggplot2::geom_jitter(color = "darkgrey", height = .25, width = 0) +
    ggplot2::geom_boxplot(alpha = 0, outliers = FALSE) +
    templatesOFB::theme_ofb()
}

#' Plot species rarity
#'
#' @inheritParams list_params
#'
#' @export
#'
plot_resp_sp <- function(cell_resp, cd_sp = "cd_ref", species_name = "nom_valide", cd_status = "code_statut") {
  cell_resp |>
    sf::st_drop_geometry() |>
    dplyr::distinct(
      .data[[cd_sp]], .data[[species_name]],
      .data[[cd_status]], resp
      ) |>
    tidyr::drop_na() |>
    dplyr::mutate(
      nom_valide = .data[[species_name]] |>
        forcats::fct_reorder(resp),
      code_statut = .data[[cd_status]]
    ) |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = resp,
        y = nom_valide,
        fill = code_statut
      )
    ) +
    ggplot2::geom_col() +
    templatesOFB::theme_ofb() +
    ggplot2::scale_fill_manual(
      values = c(
        LC = "#75BA4B",
        NT = "#FBF2CC",
        VU = "#FFEE00",
        EN = "#FCBE00",
        CR = "#D40104"
      )
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(reverse = TRUE)
      ) +
    ggplot2::labs(
      x = "species rarity",
      y = ""
    ) +
    ggplot2::theme(axis.text.y = ggplot2::element_text(hjust = 0))
}

