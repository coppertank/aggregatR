# PREPARAZIONE ----------------------------------------------------------------

prepara_condomini <- function(dati_ia) {
  dati_ia |>
    dplyr::filter(codice_categoria_h2o == "34") |>
    dplyr::mutate(
      ragione_sociale = dplyr::if_else(
        is.na(ragione_sociale),
        paste(nome, cognome, sep = " "),
        ragione_sociale
      )
    )
}

prepara_utenti <- function(
  dati_ia,
  codici_da_rimuovere = c("IA_30_16", "IA_30_29", "IA_30_33", "INTERMEDIAZIONE")
) {
  dati_ia |>
    dplyr::filter(
      codice_categoria_h2o != "34",
      !codice_uso_merceologico %in% codici_da_rimuovere,
      !stringr::str_detect(descrizione_civico_ubicazione, "SNC")
    ) |>
    dplyr::mutate(
      `Nome Completo` = dplyr::if_else(
        is.na(ragione_sociale),
        paste(nome, cognome, sep = " "),
        ragione_sociale
      )
    ) |>
    dplyr::select(-ragione_sociale)
}

# BONIFICA --------------------------------------------------------------------

# Possibili servizi da bonificare: più servizi di igiene ambientale
# nella stessa via e civico (possibili più servizi nello stesso condominio)
bonifica_servizi_ia_condomini <- function(condomini_esplosi) {
  condomini_esplosi |>
    dplyr::group_by(
      codice_comune_ubicazione,
      codice_via_ubicazione,
      descrizione_civico_ubicazione
    ) |>
    dplyr::filter(dplyr::n() > 1) |>
    dplyr::ungroup() |>
    dplyr::arrange(
      codice_comune_ubicazione,
      codice_via_ubicazione,
      ragione_sociale
    )
}

verifica_bonifica_completata <- function(
  condomini,
  servizi_ia_da_bonificare,
  path_export = "output/servizi_ia_da_bonificare.xlsx"
) {
  n_righe <- nrow(servizi_ia_da_bonificare)

  if (n_righe > 0) {
    dir.create(dirname(path_export), recursive = TRUE, showWarnings = FALSE)
    writexl::write_xlsx(servizi_ia_da_bonificare, path = path_export)

    stop(
      sprintf(
        "Bonifica richiesta: trovati %d record in 'servizi_ia_da_bonificare'. Esportati in '%s' (oppure esegui `tar_read(servizi_ia_da_bonificare)`).",
        n_righe,
        path_export
      ),
      call. = FALSE
    )
  }

  condomini
}

# ESPLOSIONE CONDOMINI --------------------------------------------------------

esplodi_condomini <- function(condomini_puliti) {
  condomini_puliti |>
    dplyr::mutate(
      civico_join_key = purrr::map(
        descrizione_civico_ubicazione,
        processa_civico_condominio
      )
    ) |>
    tidyr::unnest(civico_join_key)
}

abbina_utenti_condomini <- function(utenti_puliti, condomini_esplosi) {
  chiavi <- c(
    "codice_comune_ubicazione",
    "codice_via_ubicazione",
    "civico_join_key"
  )

  # 1. Utenti abbinati ai condomini
  abbinati <- utenti_puliti |>
    dplyr::inner_join(
      condomini_esplosi,
      by = chiavi,
      suffix = c("_utente", "_condominio")
    ) |>
    dplyr::arrange(
      comune_ubicazione_utente,
      ragione_sociale,
      indirizzo_ubicazione_utente,
      descrizione_civico_ubicazione_utente
    )

  # 2. Utenti senza condominio (mantiene solo le colonne originali di utenti_puliti)
  utenti_senza_condomini <- utenti_puliti |>
    dplyr::anti_join(condomini_esplosi, by = chiavi) |>
    dplyr::arrange(
      comune_ubicazione,
      indirizzo_ubicazione,
      descrizione_civico_ubicazione
    )

  # 3. Condomini che non hanno trovato NESSUN utente su alcun civico
  condomini_senza_utenti <- condomini_esplosi |>
    dplyr::filter(
      !(codice_anagrafico %in% abbinati$codice_anagrafico_condominio)
    ) |>
    dplyr::distinct(codice_anagrafico, .keep_all = TRUE) |>
    dplyr::arrange(
      comune_ubicazione,
      ragione_sociale,
      indirizzo_ubicazione,
      descrizione_civico_ubicazione
    )

  list(
    abbinati = abbinati,
    utenti_senza_condomini = utenti_senza_condomini,
    condomini_senza_utenti = condomini_senza_utenti
  )
}
