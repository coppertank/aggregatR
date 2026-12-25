library(targets)

tar_option_set(
  packages = c("dplyr", "readr", "stringr", "purrr", "tidyr", "writexl")
)

tar_source() # Carica le funzioni in R/

list(
  # Imposta NULL per tutti i comuni, oppure c("VIGODARZERE", "MESTRINO")
  tar_target(
    comuni_filtro,
    c(
      # CLARA ----------------------------------------------------------------
      # "BORGORICCO",
      # "CADONEGHE",
      # "CAMPO SAN MARTINO",
      # "CAMPODARSEGO",
      # "CAMPODORO",
      # "CAMPOSAMPIERO",
      # "CARMIGNANO DI BRENTA",
      # "VIGODARZERE",
      # "CERVARESE SANTA CROCE",
      # "CITTADELLA",
      # "CURTAROLO",
      # "FONTANIVA",
      # "GALLIERA VENETA",
      # "GALZIGNANO TERME",
      # "GAZZO",
      # "GRANTORTO",
      # "LIMENA",
      # "LOREGGIA",
      # "MASSANZAGO",
      # "MESTRINO",
      # "MONTEGROTTO TERME",
      # "PIAZZOLA SUL BRENTA",
      # "PIOMBINO DESE",
      # "ROVOLON",
      # "RUBANO",
      # "SACCOLONGO",
      # "SANTA GIUSTINA IN COLLE",
      # "SAN GIORGIO DELLE PERTICHE",
      # "SAN GIORGIO IN BOSCO",
      # "SAN MARTINO DI LUPARI",
      # "SAN PIETRO IN GU",
      # "SAONARA",
      # "SELVAZZANO DENTRO",
      # "TEOLO",
      # "TOMBOLO",
      # "TORREGLIA",
      # "TREBASELEGHE",
      # "VEGGIANO",
      "VIGODARZERE"
      # "VIGONZA",
      # "VILLA DEL CONTE",
      # "VILLAFRANCA PADOVANA",
      # "VILLANOVA DI CAMPOSAMPIERO"
      # PARO -----------------------------------------------------------------
      # "BASSANO DEL GRAPPA",
      # "CARTIGLIANO",
      # "CASSOLA",
      # "COLCERESA",
      # "MAROSTICA",
      # "MUSSOLENTE",
      # "NOVE",
      # "PIANEZZE",
      # "POVE DEL GRAPPA",
      # "POZZOLEONE",
      # "ROMANO D'EZZELINO",
      # "ROSÁ",
      # "ROSSANO VENETO",
      # "SCHIAVON",
      # "SOLAGNA",
      # "TEZZE SUL BRENTA",
      # "VALBRENTA"
    )
  ),

  # File di origine tracciati da {targets}
  tar_target(
    path_ubicazione,
    "data-raw/origine/dv_pweb_forniture_servizi_ubicazione.csv",
    format = "file"
  ),
  tar_target(
    path_servizi,
    "data-raw/origine/dv_pweb_forniture_servizi.csv",
    format = "file"
  ),
  tar_target(
    path_usi,
    "data-raw/origine/dv_pweb_codici_usi_merceologici.csv",
    format = "file"
  ),
  tar_target(
    path_anagrafiche,
    "data-raw/origine/dv_pweb_forniture_anagrafiche.csv",
    format = "file"
  ),
  tar_target(
    path_associazione_contenitori,
    "data-raw/origine/dv_cnt_associazione_contenitori.csv",
    format = "file"
  ),

  # Lettura
  tar_target(servizi_ubicazione, leggi_csv_origine(path_ubicazione)),
  tar_target(forniture_servizi, leggi_csv_origine(path_servizi)),
  tar_target(usi_merceologici, leggi_csv_origine(path_usi)),
  tar_target(anagrafiche, leggi_csv_origine(path_anagrafiche)),
  tar_target(
    associazione_contenitori,
    leggi_csv_origine(path_associazione_contenitori)
  ),

  # Pulizia e filtro opzionale sui comuni
  tar_target(
    anagrafiche_servizi,
    prepara_anagrafiche_servizi(
      forniture_servizi,
      usi_merceologici,
      anagrafiche,
      servizi_ubicazione,
      comuni = comuni_filtro
    )
  ),
  tar_target(forniture_ia, anagrafiche_servizi$forniture_ia),
  tar_target(forniture_h2o, anagrafiche_servizi$forniture_h2o),

  # divisione utenti e condomini
  tar_target(condomini_raw, prepara_condomini(forniture_ia)),
  tar_target(utenti_raw, prepara_utenti(forniture_ia)),

  # Passaggi temporanei
  tar_target(
    condomini_raw_2,
    elimina_servizi_fittizi(condomini_raw)
  ),

  # bonifica servizi IA condomini
  tar_target(
    servizi_ia_da_bonificare,
    bonifica_servizi_ia_condomini(condomini_raw_2) # condomini_raw
  ),

  # Check eseguito: se passa, restituisce i condomini pronti per avere il civico pulito
  tar_target(
    condomini_puliti,
    verifica_bonifica_completata(condomini_raw_2, servizi_ia_da_bonificare) # condomini_raw
  ),

  tar_target(
    condomini_associati,
    assegna_contenitori(condomini_puliti, associazione_contenitori)
  ),

  tar_target(
    utenti_associati,
    assegna_contenitori(utenti_raw, associazione_contenitori)
  ),

  tar_target(
    condomini_esplosi,
    esplodi_condomini(condomini_associati)
  ),
  tar_target(
    utenti_puliti,
    pulisci_civico_utenti(utenti_associati)
  ),

  tar_target(
    risultati_abbinamento,
    abbina_utenti_condomini(utenti_puliti, condomini_esplosi)
  ),
  tar_target(utenti_abbinati, risultati_abbinamento$abbinati),
  tar_target(
    utenti_senza_condomini,
    risultati_abbinamento$utenti_senza_condomini
  ),
  tar_target(
    condomini_senza_utenti,
    risultati_abbinamento$condomini_senza_utenti
  ),

  # Secondo passaggio: proposte, bonifiche e segnalazioni
  tar_target(
    abbinamento_avanzato,
    proponi_abbinamenti(utenti_puliti, condomini_esplosi, min_utenti = 4)
  ),
  tar_target(
    contenitori_personali,
    segnala_contenitori_personali(
      utenti_puliti,
      condomini_esplosi,
      abbinamento_avanzato$proposte
    )
  ),
  tar_target(
    civici_condomini_anomali,
    segnala_civici_condomini_anomali(condomini_puliti)
  ),
  tar_target(
    file_segnalazioni,
    esporta_segnalazioni(
      abbinamento_avanzato,
      contenitori_personali,
      civici_condomini_anomali
    ),
    format = "file"
  )
)
