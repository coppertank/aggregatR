# ABBINAMENTO AVANZATO --------------------------------------------------------
# Secondo passaggio, dopo l'abbinamento esatto. Nessuna funzione modifica i
# civici: produce solo proposte da controllare sul campo e bonificare a sistema.

CHIAVE_VIA <- c("codice_comune_ubicazione", "codice_via_ubicazione")

# Scompone un civico in numero base e barrato, uniformando il formato
# ("010 a", "10-A", "10 / A" -> "10/A"). Se non interpretabile, base è NA.
normalizza_civico <- function(civico) {
  x <- stringr::str_to_upper(stringr::str_squish(as.character(civico)))
  x <- stringr::str_replace_all(x, " ?([/\\\\-]) ?", "\\1")
  parti <- stringr::str_match(
    x,
    "^0*(\\d+)(?:[/\\\\ -]?([A-Z][A-Z0-9]*(?:[/\\\\ -][A-Z0-9]+)*))?$"
  )
  base <- parti[, 2]
  suffisso <- dplyr::coalesce(parti[, 3], "")
  suffisso[is.na(base)] <- NA

  dplyr::tibble(
    civico_norm = dplyr::case_when(
      is.na(base) ~ x,
      suffisso == "" ~ base,
      TRUE ~ paste0(base, "/", suffisso)
    ),
    base = base,
    suffisso = suffisso
  )
}

aggiungi_civico_normalizzato <- function(df) {
  dplyr::bind_cols(df, normalizza_civico(df$civico_join_key))
}

# Regole, in ordine di applicazione (solo su utenti senza abbinamento esatto):
#  1. solo_formato: civico uguale a quello del condominio a meno della scrittura
#  2. gruppo_barrato: condominio al N senza residenti; un solo barrato N/x
#     raccoglie almeno `min_utenti` residenti domestici
#  3. condominio_con_barrato: condominio al N/x senza residenti; almeno
#     `min_utenti` residenti domestici al N
#  4. attivita_stesso_civico: utenze non domestiche con lo stesso numero base di
#     un condominio con residenti (abbinati o proposti)
# Se più condomìni o più gruppi sono possibili, il caso va in `da_verificare`.
proponi_abbinamenti <- function(
  utenti_puliti,
  condomini_esplosi,
  min_utenti = 4,
  categorie_domestiche = "31"
) {
  condomini <- condomini_esplosi |>
    dplyr::transmute(
      codice_comune_ubicazione,
      codice_via_ubicazione,
      id_condominio = codice_fornitura,
      condominio = ragione_sociale,
      civico_condominio = descrizione_civico_ubicazione,
      civico_join_key
    ) |>
    aggiungi_civico_normalizzato() |>
    dplyr::group_by(id_condominio) |>
    dplyr::mutate(piu_civici = dplyr::n_distinct(civico_norm) > 1) |>
    dplyr::ungroup()

  utenti <- utenti_puliti |>
    dplyr::transmute(
      codice_comune_ubicazione,
      codice_via_ubicazione,
      via = indirizzo_ubicazione,
      id_utente = codice_fornitura,
      persona = dplyr::coalesce(codice_anagrafico, codice_fornitura),
      utente = `Nome Completo`,
      domestico = codice_categoria_h2o %in% categorie_domestiche,
      civico_utente = descrizione_civico_ubicazione,
      civico_join_key
    ) |>
    aggiungi_civico_normalizzato()

  info_condomini <- condomini |>
    dplyr::distinct(id_condominio, .keep_all = TRUE) |>
    dplyr::select(id_condominio, condominio, civico_condominio, piu_civici)

  condomini <- condomini |> dplyr::filter(!is.na(base))

  chiave_esatta <- c(CHIAVE_VIA, "civico_join_key")
  chiave_civico <- c(CHIAVE_VIA, "civico_norm")
  chiave_base <- c(CHIAVE_VIA, "base")

  esatti <- utenti |>
    dplyr::inner_join(
      dplyr::select(condomini, dplyr::all_of(chiave_esatta), id_condominio),
      by = chiave_esatta,
      relationship = "many-to-many"
    )

  non_abbinati <- utenti |>
    dplyr::anti_join(condomini, by = chiave_esatta)

  # Regola 1 ------------------------------------------------------------------
  formato <- non_abbinati |>
    dplyr::inner_join(
      dplyr::distinct(
        condomini,
        dplyr::across(dplyr::all_of(chiave_civico)),
        id_condominio
      ),
      by = chiave_civico,
      relationship = "many-to-many"
    ) |>
    dplyr::group_by(id_utente, civico_norm) |>
    dplyr::mutate(n_scelte = dplyr::n_distinct(id_condominio)) |>
    dplyr::ungroup()

  formato_unici <- formato |>
    dplyr::filter(n_scelte == 1) |>
    dplyr::mutate(regola = "solo_formato")

  # Utenti il cui civico non appartiene a nessun condominio
  liberi <- non_abbinati |>
    dplyr::anti_join(condomini, by = chiave_civico) |>
    dplyr::filter(!is.na(base))

  gruppi <- liberi |>
    dplyr::filter(domestico) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(
      c(CHIAVE_VIA, "base", "suffisso", "civico_norm")
    ))) |>
    dplyr::summarise(
      via = dplyr::first(via),
      n_utenti = dplyr::n_distinct(persona),
      .groups = "drop"
    ) |>
    dplyr::filter(n_utenti >= min_utenti)

  # Regole 2 e 3 --------------------------------------------------------------
  con_residenti <- dplyr::bind_rows(esatti, formato_unici) |>
    dplyr::filter(domestico, !is.na(base)) |>
    dplyr::distinct(dplyr::across(dplyr::all_of(chiave_base)), id_condominio)

  candidati <- condomini |>
    dplyr::anti_join(con_residenti, by = c(chiave_base, "id_condominio")) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(
      c(chiave_base, "id_condominio")
    ))) |>
    dplyr::summarise(con_barrato = any(suffisso != ""), .groups = "drop") |>
    dplyr::inner_join(gruppi, by = chiave_base, relationship = "many-to-many") |>
    # si passa solo da N a N/x o da N/x a N, mai da un barrato a un altro
    dplyr::filter(con_barrato != (suffisso != "")) |>
    dplyr::group_by(id_condominio, base) |>
    dplyr::mutate(n_gruppi = dplyr::n_distinct(civico_norm)) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(chiave_civico))) |>
    dplyr::mutate(n_condomini = dplyr::n_distinct(id_condominio)) |>
    dplyr::ungroup()

  nuovi <- candidati |> dplyr::filter(n_gruppi == 1, n_condomini == 1)
  incerti <- candidati |> dplyr::filter(n_gruppi > 1 | n_condomini > 1)

  residenti_nuovi <- liberi |>
    dplyr::filter(domestico) |>
    dplyr::inner_join(
      dplyr::select(
        nuovi,
        dplyr::all_of(chiave_civico),
        id_condominio,
        con_barrato
      ),
      by = chiave_civico
    ) |>
    dplyr::mutate(
      regola = dplyr::if_else(
        con_barrato,
        "condominio_con_barrato",
        "gruppo_barrato"
      )
    )

  # Regola 4 ------------------------------------------------------------------
  condomini_per_base <- condomini |>
    dplyr::distinct(
      dplyr::across(dplyr::all_of(chiave_base)),
      id_condominio
    ) |>
    dplyr::count(
      dplyr::across(dplyr::all_of(chiave_base)),
      name = "n_scelte"
    )

  attivita <- liberi |>
    dplyr::filter(!domestico) |>
    dplyr::inner_join(
      dplyr::bind_rows(
        con_residenti,
        dplyr::select(nuovi, dplyr::all_of(chiave_base), id_condominio)
      ) |>
        dplyr::distinct(),
      by = chiave_base,
      relationship = "many-to-many"
    ) |>
    dplyr::left_join(condomini_per_base, by = chiave_base) |>
    dplyr::mutate(regola = "attivita_stesso_civico")

  # Risultati -----------------------------------------------------------------
  colonne_esito <- function(df) {
    df |>
      dplyr::left_join(info_condomini, by = "id_condominio") |>
      dplyr::select(
        dplyr::all_of(CHIAVE_VIA),
        via,
        codice_fornitura_utente = id_utente,
        utente,
        domestico,
        civico_utente,
        codice_fornitura_condominio = id_condominio,
        condominio,
        civico_condominio,
        dplyr::any_of(c("regola", "motivo"))
      )
  }

  proposte <- dplyr::bind_rows(
    formato_unici,
    residenti_nuovi,
    dplyr::filter(attivita, n_scelte == 1)
  ) |>
    colonne_esito() |>
    dplyr::distinct() |>
    dplyr::mutate(
      confidenza = dplyr::case_when(
        regola == "solo_formato" ~ "alta",
        regola == "attivita_stesso_civico" ~ "bassa",
        TRUE ~ "media"
      ),
      azione_suggerita = dplyr::case_when(
        regola == "solo_formato" ~ "Uniformare la scrittura del civico",
        regola == "attivita_stesso_civico" ~
          "Verificare che l'attività faccia parte dello stabile",
        TRUE ~ "Verificare sul campo, poi correggere il civico"
      )
    ) |>
    dplyr::arrange(
      codice_comune_ubicazione,
      via,
      codice_fornitura_condominio,
      civico_utente
    )

  da_verificare <- dplyr::bind_rows(
    formato |>
      dplyr::filter(n_scelte > 1) |>
      dplyr::mutate(motivo = "Più condomìni allo stesso civico"),
    liberi |>
      dplyr::filter(domestico) |>
      dplyr::inner_join(
        dplyr::select(
          incerti,
          dplyr::all_of(chiave_civico),
          id_condominio,
          n_gruppi
        ),
        by = chiave_civico,
        relationship = "many-to-many"
      ) |>
      dplyr::mutate(
        motivo = dplyr::if_else(
          n_gruppi > 1,
          "Più barrati con molti residenti",
          "Gruppo compatibile con più condomìni"
        )
      ),
    attivita |>
      dplyr::filter(n_scelte > 1) |>
      dplyr::mutate(motivo = "Più condomìni sullo stesso numero civico")
  ) |>
    colonne_esito() |>
    dplyr::distinct()

  bonifiche_condomini <- nuovi |>
    dplyr::left_join(info_condomini, by = "id_condominio") |>
    dplyr::transmute(
      dplyr::across(dplyr::all_of(CHIAVE_VIA)),
      via,
      codice_fornitura_condominio = id_condominio,
      condominio,
      civico_attuale = civico_condominio,
      civico_suggerito = dplyr::if_else(piu_civici, NA_character_, civico_norm),
      civico_residenti = civico_norm,
      n_residenti = n_utenti,
      nota = dplyr::if_else(
        piu_civici,
        "Condominio con più civici: decidere a mano come correggere",
        "Correggere solo dopo verifica sul campo"
      )
    )

  civici_condomini <- condomini |>
    dplyr::group_by(dplyr::across(dplyr::all_of(chiave_base))) |>
    dplyr::summarise(
      condomini_stesso_numero = paste(
        unique(civico_condominio),
        collapse = "; "
      ),
      .groups = "drop"
    )

  possibili_condomini <- gruppi |>
    dplyr::left_join(civici_condomini, by = chiave_base) |>
    dplyr::left_join(
      dplyr::select(
        nuovi,
        dplyr::all_of(chiave_civico),
        codice_fornitura_condominio = id_condominio
      ),
      by = chiave_civico
    ) |>
    dplyr::select(
      dplyr::all_of(CHIAVE_VIA),
      via,
      civico = civico_norm,
      n_residenti = n_utenti,
      condomini_stesso_numero,
      codice_fornitura_condominio
    ) |>
    dplyr::arrange(dplyr::desc(n_residenti), via)

  list(
    proposte = proposte,
    bonifiche_condomini = bonifiche_condomini,
    da_verificare = da_verificare,
    possibili_condomini = possibili_condomini
  )
}

# SEGNALAZIONI ----------------------------------------------------------------

# Utenze con contenitori personali che risultano (o potrebbero risultare) in un
# condominio. Le attività sono incluse e distinte da `utenza_domestica`, perché
# possono avere contenitori propri legittimamente.
segnala_contenitori_personali <- function(
  utenti_puliti,
  condomini_esplosi,
  proposte,
  categorie_domestiche = "31"
) {
  chiave_esatta <- c(CHIAVE_VIA, "civico_join_key")

  abbinati <- utenti_puliti |>
    dplyr::inner_join(
      dplyr::select(
        condomini_esplosi,
        dplyr::all_of(chiave_esatta),
        codice_fornitura_condominio = codice_fornitura,
        condominio_ha_contenitori = ha_contenitori
      ),
      by = chiave_esatta,
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(stato_abbinamento = "abbinato")

  proposti <- utenti_puliti |>
    dplyr::inner_join(
      dplyr::select(
        proposte,
        codice_fornitura = codice_fornitura_utente,
        codice_fornitura_condominio
      ),
      by = "codice_fornitura",
      relationship = "many-to-many"
    ) |>
    dplyr::left_join(
      condomini_esplosi |>
        dplyr::distinct(
          codice_fornitura_condominio = codice_fornitura,
          condominio_ha_contenitori = ha_contenitori
        ),
      by = "codice_fornitura_condominio"
    ) |>
    dplyr::mutate(stato_abbinamento = "proposto, da verificare")

  dplyr::bind_rows(abbinati, proposti) |>
    dplyr::filter(ha_contenitori) |>
    dplyr::distinct() |>
    dplyr::mutate(
      utenza_domestica = codice_categoria_h2o %in% categorie_domestiche
    ) |>
    dplyr::relocate(
      stato_abbinamento,
      utenza_domestica,
      codice_fornitura,
      codice_fornitura_condominio,
      condominio_ha_contenitori
    )
}

esporta_segnalazioni <- function(
  avanzato,
  contenitori_personali,
  civici_anomali,
  path = "output/segnalazioni.xlsx"
) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writexl::write_xlsx(
    c(
      list(contenitori_personali = contenitori_personali),
      avanzato,
      list(civici_condomini_anomali = civici_anomali)
    ),
    path = path
  )
  path
}
