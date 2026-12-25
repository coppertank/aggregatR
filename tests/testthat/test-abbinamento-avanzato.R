# Un blocco per ogni caso reale segnalato. Aggiungere i nuovi casi in fondo.

# Dati sintetici: `n` utenti allo stesso civico
utenti <- function(civico, n = 1, categoria = "31", tag = civico) {
  id <- paste0("U-", tag, "-", categoria, "-", seq_len(n))
  dplyr::tibble(
    codice_fornitura = id,
    codice_anagrafico = id,
    codice_categoria_h2o = categoria,
    codice_comune_ubicazione = "C1",
    codice_via_ubicazione = "V1",
    indirizzo_ubicazione = "VIA DI PROVA",
    descrizione_civico_ubicazione = civico,
    `Nome Completo` = id,
    ha_contenitori = FALSE
  )
}

condominio <- function(civico, id = paste0("C-", civico)) {
  dplyr::tibble(
    codice_fornitura = id,
    codice_anagrafico = id,
    codice_comune_ubicazione = "C1",
    codice_via_ubicazione = "V1",
    descrizione_civico_ubicazione = civico,
    ragione_sociale = paste("COND", id),
    ha_contenitori = TRUE
  )
}

abbina <- function(u, cond) {
  proponi_abbinamenti(pulisci_civico_utenti(u), esplodi_condomini(cond))
}

civici_proposti <- function(esito) sort(esito$proposte$civico_utente)

test_that("normalizza_civico uniforma solo la scrittura", {
  esito <- normalizza_civico(c("10/a", "10 / A", "010A", "10-A", "80/B2", "SNC"))
  expect_equal(
    esito$civico_norm,
    c("10/A", "10/A", "10/A", "10/A", "80/B2", "SNC")
  )
  expect_equal(esito$base, c("10", "10", "10", "10", "80", NA))
})

test_that("Esempio 1: condominio al 17, residenti al 17/D", {
  esito <- abbina(
    dplyr::bind_rows(
      utenti("17/A"),
      utenti("17/B"),
      utenti("17/C"),
      utenti("17/D", 8)
    ),
    condominio("17")
  )

  expect_equal(civici_proposti(esito), rep("17/D", 8))
  expect_equal(esito$bonifiche_condomini$civico_suggerito, "17/D")
  expect_equal(esito$possibili_condomini$civico, "17/D")
})

test_that("Esempio 2: condominio al 10/C, residenti al 10", {
  esito <- abbina(utenti("10", 8), condominio("10/C"))

  expect_equal(nrow(esito$proposte), 8)
  expect_equal(unique(esito$proposte$regola), "condominio_con_barrato")
  expect_equal(esito$bonifiche_condomini$civico_attuale, "10/C")
  expect_equal(esito$bonifiche_condomini$civico_suggerito, "10")
  expect_equal(esito$possibili_condomini$civico, "10")
})

test_that("Esempio 3: residenti al 80/B e attività con altri barrati", {
  esito <- abbina(
    dplyr::bind_rows(
      utenti("80/B", 11),
      utenti("80/A", categoria = "13"),
      utenti("80/B2", categoria = "11"),
      utenti("80/C", categoria = "11"),
      utenti("80/C", categoria = "31")
    ),
    condominio("80")
  )

  expect_equal(nrow(esito$proposte), 14)
  # il residente domestico al 80/C resta fuori, l'ufficio al 80/C entra
  al_c <- dplyr::filter(esito$proposte, civico_utente == "80/C")
  expect_equal(al_c$domestico, FALSE)
  expect_equal(esito$bonifiche_condomini$civico_suggerito, "80/B")
})

test_that("Sotto la soglia non si propone nulla", {
  esito <- abbina(utenti("17/D", 3), condominio("17"))
  expect_equal(nrow(esito$proposte), 0)
})

test_that("Un'attività da sola non basta a proporre un abbinamento", {
  esito <- abbina(utenti("80/A", categoria = "13"), condominio("80"))
  expect_equal(nrow(esito$proposte), 0)
})

test_that("Due barrati con molti residenti vanno verificati a mano", {
  esito <- abbina(
    dplyr::bind_rows(utenti("17/A", 4), utenti("17/D", 8)),
    condominio("17")
  )
  expect_equal(nrow(esito$proposte), 0)
  expect_equal(nrow(esito$da_verificare), 12)
})

test_that("Due condomìni compatibili con lo stesso gruppo: nessuna scelta", {
  esito <- abbina(
    utenti("10", 8),
    dplyr::bind_rows(condominio("10/A"), condominio("10/C"))
  )
  expect_equal(nrow(esito$proposte), 0)
  expect_equal(nrow(esito$da_verificare), 16)
})

test_that("Un barrato con un proprio condominio non viene assorbito", {
  esito <- abbina(
    utenti("17/D", 8),
    dplyr::bind_rows(condominio("17"), condominio("17/D"))
  )
  # abbinamento già esatto con il 17/D
  expect_equal(nrow(esito$proposte), 0)
  expect_equal(nrow(esito$bonifiche_condomini), 0)
})

test_that("Condominio con residenti esatti: il gruppo al barrato non si sposta", {
  esito <- abbina(
    dplyr::bind_rows(utenti("17", 5), utenti("17/D", 8)),
    condominio("17")
  )
  expect_equal(nrow(esito$proposte), 0)
  expect_equal(esito$possibili_condomini$civico, "17/D")
})

test_that("Non si passa da un barrato a un altro barrato", {
  esito <- abbina(utenti("10/D", 8), condominio("10/C"))
  expect_equal(nrow(esito$proposte), 0)
})

test_that("Differenze di sola scrittura: confidenza alta", {
  esito <- abbina(utenti("10 a"), condominio("10/A"))
  expect_equal(esito$proposte$regola, "solo_formato")
  expect_equal(esito$proposte$confidenza, "alta")
})

test_that("Intervallo di civici: nessun civico suggerito in automatico", {
  esito <- abbina(utenti("19/D", 8), condominio("17/21"))
  expect_equal(nrow(esito$proposte), 8)
  expect_equal(esito$bonifiche_condomini$civico_suggerito, NA_character_)
})

test_that("Segnalazione contenitori: abbinati e proposti con contenitori", {
  u <- dplyr::bind_rows(utenti("17", 1), utenti("19/D", 4)) |>
    dplyr::mutate(ha_contenitori = TRUE) |>
    pulisci_civico_utenti()
  cond <- esplodi_condomini(condominio("17/19"))
  proposte <- proponi_abbinamenti(u, cond)$proposte

  esito <- segnala_contenitori_personali(u, cond, proposte)

  expect_equal(
    sort(esito$stato_abbinamento),
    c("abbinato", rep("proposto, da verificare", 4))
  )
})
