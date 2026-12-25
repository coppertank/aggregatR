processa_civico_condominio <- function(civico_str) {
  civ <- stringr::str_trim(as.character(civico_str))

  # CASO 0: Mancanti e SNC
  if (is.na(civ) || stringr::str_to_upper(civ) %in% c("SNC", "", "NULL")) {
    return("SNC")
  }

  # CASO A: Range numerico (es. "10/16", "1/-40", "5/ - 7", "10/10", "20/10")
  if (stringr::str_detect(civ, "^\\d+\\s*\\/\\s*-?\\s*\\d+$")) {
    numeri <- as.integer(stringr::str_extract_all(civ, "\\d+")[[1]])
    s <- numeri[1]
    e <- numeri[2]

    if (is.na(s) || is.na(e) || s > e) {
      return(character(0))
    }

    seq_base <- seq(s, e)
    if ((s %% 2) == (e %% 2)) {
      return(as.character(seq_base[seq_base %% 2 == (s %% 2)]))
    }
    return(as.character(seq_base))
  }

  # CASO B: Ripetizione base + lettera (es. "15/15B", "15/15/B")
  match_rip <- stringr::str_match(civ, "^(\\d+)\\/\\1\\/?([A-Z])$")
  if (!is.na(match_rip[1, 1])) {
    return(paste0(match_rip[1, 2], "/", match_rip[1, 3]))
  }

  # CASO C: Base + lettere multiple (es. "2/ABC", "25/B/D", "9/A-B-C", "2/A/BC")
  if (stringr::str_detect(civ, "^\\d+\\/[A-Z](?:[\\/-]?[A-Z])+$")) {
    base <- stringr::str_extract(civ, "^\\d+")
    lettere <- stringr::str_extract_all(
      stringr::str_remove(civ, "^\\d+\\/"),
      "[A-Z]"
    )[[1]]
    return(paste0(base, "/", lettere))
  }

  # CASO FINALE: Civico semplice ("10", "10/A")
  return(civ)
}

# Nei condomìni il numero dopo la barra chiude un intervallo di civici, quindi
# deve essere maggiore del primo. Gli altri casi vanno bonificati a sistema.
segnala_civici_condomini_anomali <- function(condomini) {
  parti <- stringr::str_match(
    stringr::str_trim(condomini$descrizione_civico_ubicazione),
    "^(\\d+)\\s*\\/\\s*-?\\s*(\\d+)$"
  )
  inizio <- as.integer(parti[, 2])
  fine <- as.integer(parti[, 3])

  condomini |>
    dplyr::mutate(
      problema = dplyr::case_when(
        inizio > fine ~ "Intervallo invertito: escluso dall'abbinamento",
        inizio == fine ~ "Inizio e fine uguali: trattato come civico singolo"
      )
    ) |>
    dplyr::filter(!is.na(problema)) |>
    dplyr::select(
      problema,
      dplyr::any_of(c(
        "codice_fornitura",
        "ragione_sociale",
        "codice_comune_ubicazione",
        "codice_via_ubicazione",
        "indirizzo_ubicazione",
        "descrizione_civico_ubicazione"
      ))
    )
}

# Negli utenti il numero dopo la barra è l'interno ("20/1" = civico 20 interno 1),
# quindi si toglie. Le lettere sono il barrato e restano.
pulisci_civico_utenti <- function(df) {
  df |>
    dplyr::mutate(
      descrizione_civico_ubicazione = stringr::str_trim(as.character(
        descrizione_civico_ubicazione
      )),
      civico_join_key = stringr::str_remove(
        descrizione_civico_ubicazione,
        "\\s*\\/\\s*-?\\d+$"
      )
    )
}
