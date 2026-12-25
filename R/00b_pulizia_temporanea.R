elimina_servizi_fittizi <- function(df_condomini) {
  df_condomini |>
    dplyr::filter(
      !codice_fornitura %in% c('90176820', '91978794', '83559', '149805887')
    )
}
