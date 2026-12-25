leggi_csv_origine <- function(path) {
  readr::read_delim(
    path,
    escape_double = FALSE,
    trim_ws = TRUE,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE
  )
}

prepara_anagrafiche_ia <- function(
  forniture_servizi,
  usi_merceologici,
  anagrafiche,
  servizi_ubicazione,
  comuni = NULL
) {
  forniture_ia <- forniture_servizi |>
    dplyr::filter(
      codice_tipo_servizio == "IA",
      codice_stato_fornitura == "ATT"
    ) |>
    dplyr::left_join(
      dplyr::select(
        usi_merceologici,
        codice_uso_merceologico,
        codice_categoria_h2o
      ),
      by = "codice_uso_merceologico"
    ) |>
    dplyr::select(
      codice_anagrafico,
      codice_fornitura,
      codice_uso_merceologico,
      codice_categoria_h2o,
      uso_merceologico
    )

  anagrafiche_pulite <- anagrafiche |>
    dplyr::select(
      codice_anagrafico,
      nome,
      cognome,
      codice_fiscale,
      ragione_sociale
    )

  ubicazioni_pulite <- servizi_ubicazione |>
    dplyr::select(
      codice_fornitura,
      codice_via_ubicazione,
      codice_localita_ubicazione,
      codice_comune_ubicazione,
      toponimo_ubicazione,
      indirizzo_ubicazione,
      civico_ubicazione,
      barrato_ubicazione,
      descrizione_civico_ubicazione,
      interno_ubicazione,
      piano_ubicazione,
      scala_ubicazione,
      codice_fabbricato,
      codice_unita_immobiliare,
      provincia_ubicazione,
      comune_ubicazione
    )

  risultato <- forniture_ia |>
    dplyr::left_join(anagrafiche_pulite, by = "codice_anagrafico") |>
    dplyr::left_join(ubicazioni_pulite, by = "codice_fornitura")

  # Filtro opzionale: se comuni è NULL o vuoto, mantiene tutti i comuni
  if (!is.null(comuni) && length(comuni) > 0) {
    comuni_norm <- stringr::str_to_upper(stringr::str_trim(comuni))
    risultato <- risultato |>
      dplyr::filter(stringr::str_to_upper(comune_ubicazione) %in% comuni_norm)
  }

  risultato
}

prepara_anagrafiche_servizi <- function(
  forniture_servizi,
  usi_merceologici,
  anagrafiche,
  servizi_ubicazione,
  comuni = NULL
) {
  forniture_attive <- forniture_servizi |>
    dplyr::filter(
      codice_stato_fornitura == "ATT"
    ) |>
    dplyr::left_join(
      dplyr::select(
        usi_merceologici,
        codice_uso_merceologico,
        codice_categoria_h2o
      ),
      by = "codice_uso_merceologico"
    ) |>
    dplyr::select(
      codice_tipo_servizio,
      codice_anagrafico,
      codice_fornitura,
      codice_uso_merceologico,
      codice_categoria_h2o,
      uso_merceologico
    )

  anagrafiche_pulite <- anagrafiche |>
    dplyr::select(
      codice_anagrafico,
      nome,
      cognome,
      codice_fiscale,
      ragione_sociale
    )

  ubicazioni_pulite <- servizi_ubicazione |>
    dplyr::select(
      codice_fornitura,
      codice_via_ubicazione,
      codice_localita_ubicazione,
      codice_comune_ubicazione,
      toponimo_ubicazione,
      indirizzo_ubicazione,
      civico_ubicazione,
      barrato_ubicazione,
      descrizione_civico_ubicazione,
      interno_ubicazione,
      piano_ubicazione,
      scala_ubicazione,
      codice_fabbricato,
      codice_unita_immobiliare,
      provincia_ubicazione,
      comune_ubicazione
    )

  risultato <- forniture_attive |>
    dplyr::left_join(anagrafiche_pulite, by = "codice_anagrafico") |>
    dplyr::left_join(ubicazioni_pulite, by = "codice_fornitura")

  # Filtro opzionale: se comuni è NULL o vuoto, mantiene tutti i comuni
  if (!is.null(comuni) && length(comuni) > 0) {
    comuni_norm <- stringr::str_to_upper(stringr::str_trim(comuni))
    risultato <- risultato |>
      dplyr::filter(stringr::str_to_upper(comune_ubicazione) %in% comuni_norm)
  }

  list(
    forniture_ia = risultato |>
      dplyr::filter(codice_tipo_servizio == "IA"),
    forniture_h2o = risultato |>
      dplyr::filter(codice_tipo_servizio == "H2O")
  )
}
