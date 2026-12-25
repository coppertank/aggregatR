assegna_contenitori <- function(
  df_forniture,
  df_associazione_contenitori
) {
  contenitori_wide <- df_associazione_contenitori |>
    dplyr::semi_join(
      df_forniture,
      by = c("id_servizio" = "codice_fornitura")
    ) |>
    dplyr::filter(
      !stato_contenitore %in% "RITIRATO",
      !is.na(descrizione_contenitore)
    ) |>
    dplyr::distinct(id_servizio, descrizione_contenitore) |>
    dplyr::mutate(presente = "✅") |>
    tidyr::pivot_wider(
      names_from = descrizione_contenitore,
      values_from = presente
    )

  colonne_contenitori <- setdiff(names(contenitori_wide), "id_servizio")

  df_forniture |>
    dplyr::left_join(
      contenitori_wide,
      by = c("codice_fornitura" = "id_servizio")
    ) |>
    dplyr::mutate(
      ha_contenitori = dplyr::if_any(
        dplyr::all_of(colonne_contenitori),
        \(x) !is.na(x)
      )
    )
}
