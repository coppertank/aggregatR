library(odbc)
library(DBI)
library(tidyverse)

con <- dbConnect(
  odbc::odbc(),
  dsn = "DB_letture"
)

tabelle <- c(
  "dv_pweb_forniture_servizi_ubicazione",
  "dv_pweb_forniture_servizi",
  "dv_pweb_codici_usi_merceologici",
  "dv_pweb_forniture_anagrafiche",
  "dv_cnt_associazione_contenitori"
)

for (tabella in tabelle) {
  query_sql <- sprintf('SELECT * FROM "%s"', tabella)
  df_temp <- dbGetQuery(con, query_sql)
  output_path <- paste0("data-raw/origine/", tabella, ".csv")
  write.csv(df_temp, file = output_path, row.names = FALSE)
  assign(tabella, df_temp, envir = .GlobalEnv)
  rm(df_temp)
}

dbDisconnect(con)
