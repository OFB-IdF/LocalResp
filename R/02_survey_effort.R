#' Calculate species survey effort
#'
#' @param obs data frame. observations data imported with `import_geonat`
#' @param cd_sp character. name of the column corresponding to the unique taxa ID
#' @param species_name character. name of the column corresponding to the species name
#' @param cell_id character. name of the column corresponding to the unique cell grid ID
#' @param date character. name of the column corresponding to observation date
#'
#' @export
#'
calc_surv_eff_sp <- function(obs, cd_sp = "cd_ref", species_name = "nom_valide", cell_id = "cd_sig", date = "date_debut") {
  obs |>
    sf::st_drop_geometry() |>
    dplyr::group_by(.data[[cd_sp]], .data[[species_name]]) |>
    dplyr::summarise(
      nb_obs = dplyr::n(),
      nb_cells = dplyr::n_distinct(.data[[cell_id]]),
      last_date = max(.data[[date]]),
      .groups = "drop"
    )
}

#' Calculate cell survey effort
#'
#' @param obs_name character. name of the column with observer names
#' @param separate_observers logical. If several observers are given, separated by ',', should they be considered separately
#' @inheritParams calc_surv_eff_sp
#' @inheritParams select_cells_included
#'
#' @export
#'
calc_surv_eff_cell <- function(grid, obs, cell_id = "cd_sig",
                               obs_name = "observateurs", date = "date_debut",
                               species_name = "nom_valide",
                               separate_observers = TRUE) {
  grid |>
    dplyr::select(dplyr::all_of(c(cell_id)), all_included) |>
    dplyr::left_join(
      {
        eff <- obs |>
          sf::st_drop_geometry() |>
          dplyr::distinct(
            .data[[cell_id]], .data[[obs_name]],
            .data[[date]], .data[[species_name]]
            )

        if (separate_observers)
          eff <- eff |>
            tidyr::separate_longer_delim(
              cols = !!obs_name,
              delim = ", "
            ) |>
            dplyr::mutate(
              observer = .data[[obs_name]] |>
                stringr::str_split(pattern = " ") |>
                lapply(sort) |>
                sapply(paste, collapse = " ") |>
                stringr::str_to_lower()
            )

        eff |>
          dplyr::group_by(.data[[cell_id]]) |>
          dplyr::summarise(
            observers = dplyr::n_distinct(observer),
            days = dplyr::n_distinct(.data[[date]]),
            years = dplyr::n_distinct(lubridate::year(.data[[date]])),
            obs_days = dplyr::n_distinct(observer, .data[[date]]),
            richness = dplyr::n_distinct(.data[[species_name]])
          )
      },
      by = cell_id
    ) |>
    tidyr::pivot_longer(
      cols = c(observers, days, years, obs_days),
      names_to = "eff_type",
      values_to = "effort"
    )
}

#' Calculate minimal survey effort
#'
#' @param eff data frame. survey effort as calculated by `calc_surv_eff_cell`
#' @param richness_p numerical value between 0 and 1. Target percentile of the richness distribution corresponding to a minimal survey effort
#' @param eff_types character vector. Types of effort to be considered among 'observers', 'days', 'obs_days' i.e. combination of observer x day, 'years'.
#'
#' @export
#'
calc_surv_eff_cell_min <- function(eff, richness_p = .25, eff_types = c("observers", "days", "obs_days", "years")) {
  eff |>
    dplyr::mutate(
      richness_max = max(richness, na.rm = TRUE),
      richness_thres = quantile(richness, probs = richness_p, na.rm = TRUE),
      cell_ok = richness >= richness_thres
    ) |>
    dplyr::filter(!is.na(cell_ok), eff_type %in% eff_types) |>
    dplyr::group_by(cell_ok, eff_type) |>
    dplyr::mutate(
      p25 = quantile(effort, probs = .25),
      p75 = quantile(effort, probs = .75)
    ) |>
    dplyr::group_by(eff_type) |>
    dplyr::mutate(
      eff_min = mean(c(unique(p25[cell_ok]), unique(p75[!cell_ok])))
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      eff_ok = effort >= eff_min
    )
}

#' Plot minimal survey effort
#'
#' @param surv_eff_cell_min Minimal survey effort as calculated with `calc_surv_eff_cell_min`
#' @param species_label character. Text to be displayed on the graph corresponding to the target richness
#'
#' @export
#'
plot_surv_eff_cell_min <- function(surv_eff_cell_min, species_label = "espèces") {
  surv_eff_cell_min |>
    ggplot2::ggplot() +
    ggplot2::geom_boxplot(
      mapping = ggplot2::aes(
        x = effort > eff_min,
        y = richness
      )
    ) +
    ggplot2::geom_hline(
      mapping = ggplot2::aes(yintercept = richness_thres), linetype = "dashed"
    ) +
    ggplot2::geom_label(
      x = 2, y = .5,
      mapping = ggplot2::aes(
        label = paste0("> ",  eff_min, " ", eff_type)
      ),
      hjust = .5,
      vjust = .25
    ) +
    ggplot2::geom_text(
      x = 2.5,
      mapping = ggplot2::aes(
        y = richness_thres,
        label = paste0(richness_thres, " ", species_label)
      ),
      hjust = 1,
      vjust = -.25
    ) +
    templatesOFB::theme_ofb() +
    ggplot2::facet_wrap(ggplot2::vars(eff_type), scales = "free_y")
}

#' Plot the Map of grid cells with sufficient survey effort
#'
#' @inheritParams plot_surv_eff_cell_min
#' @inheritParams calc_surv_eff_sp
#' @inheritParams select_cells_included
#'
#' @export
#'
plot_surv_eff_cell_map <- function(surv_eff_cell_min, cell_id = "cd_sig", area) {
  surv_eff_cell_min |>
    dplyr::group_by(.data[[cell_id]]) |>
    dplyr::summarise(eff_ok = all(eff_ok)) |>
    ggplot2::ggplot() +
    ggplot2::geom_sf(data = area, fill = "grey25") +
    ggplot2::geom_sf(
      mapping = ggplot2::aes(fill = eff_ok)
    ) +
    ggplot2::theme_void() +
    ggplot2::scale_fill_manual(
      values = c(`TRUE` = "white", `FALSE` = "grey50")
    )
}
