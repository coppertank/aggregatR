test_that("Verifica espansione civici condomini su tutti i casi limite", {
  # CASO 0: Mancanti e SNC
  expect_equal(processa_civico_condominio(NA), "SNC")
  expect_equal(processa_civico_condominio(""), "SNC")
  expect_equal(processa_civico_condominio("snc"), "SNC")
  expect_equal(processa_civico_condominio("NULL"), "SNC")
  expect_equal(processa_civico_condominio(" null "), "SNC")

  # CASO A: Range numerici (stessa parità vs parità mista, spazi e trattini)
  expect_equal(processa_civico_condominio("10/16"), c("10", "12", "14", "16"))
  expect_equal(processa_civico_condominio("5/ - 7"), c("5", "7"))
  expect_equal(processa_civico_condominio("1/-40"), as.character(1:40))
  expect_equal(processa_civico_condominio("10/10"), "10")
  expect_equal(processa_civico_condominio("20/10"), character(0)) # Intervallo invertito -> vuoto

  # CASO B: Ripetizioni base + lettera
  expect_equal(processa_civico_condominio("15/15B"), "15/B")
  expect_equal(processa_civico_condominio("15/15/B"), "15/B")

  # CASO C: Lettere multiple (attaccate, con barra, con trattino, miste)
  expect_equal(processa_civico_condominio("2/ABC"), c("2/A", "2/B", "2/C"))
  expect_equal(processa_civico_condominio("25/B/D"), c("25/B", "25/D"))
  expect_equal(processa_civico_condominio("9/A-B-C"), c("9/A", "9/B", "9/C"))
  expect_equal(processa_civico_condominio("2/A/BC"), c("2/A", "2/B", "2/C"))

  # CASO FINALE: Civici semplici invariati
  expect_equal(processa_civico_condominio("10"), "10")
  expect_equal(processa_civico_condominio("10/A"), "10/A")
  expect_equal(processa_civico_condominio(" 10/A "), "10/A")
})

test_that("Condomìni con fine intervallo non maggiore dell'inizio: segnalati", {
  condomini <- dplyr::tibble(
    codice_fornitura = c("A", "B", "C", "D", "E"),
    descrizione_civico_ubicazione = c("20/1", "17/2", "10/10", "17/21", "17/A")
  )
  esito <- segnala_civici_condomini_anomali(condomini)

  expect_equal(esito$codice_fornitura, c("A", "B", "C"))
})

test_that("Utenti: il numero dopo la barra è l'interno, le lettere restano", {
  esito <- pulisci_civico_utenti(dplyr::tibble(
    descrizione_civico_ubicazione = c("20/1", "17 / 2", "17/A", "17/A/3")
  ))

  expect_equal(esito$civico_join_key, c("20", "17", "17/A", "17/A"))
})
