# Kleine SQLite-database met dagtarieven per persoon.
# Tabel personen(naam TEXT PRIMARY KEY, dagtarief REAL)  -- dagtarief mag leeg zijn.

STANDAARD_PERSONEN <- c("Jan", "Bita", "Edwin")

db_open <- function(pad = file.path("data", "tarieven.sqlite")) {
  dir.create(dirname(pad), showWarnings = FALSE, recursive = TRUE)
  con <- DBI::dbConnect(RSQLite::SQLite(), pad)
  if (!DBI::dbExistsTable(con, "personen")) {
    DBI::dbExecute(con, "CREATE TABLE personen (naam TEXT PRIMARY KEY, dagtarief REAL)")
    for (naam in STANDAARD_PERSONEN)
      DBI::dbExecute(con, "INSERT INTO personen (naam, dagtarief) VALUES (?, NULL)",
                     params = list(naam))
  }
  con
}

db_personen <- function(con) {
  DBI::dbGetQuery(con, "SELECT naam, dagtarief FROM personen ORDER BY naam")
}

# Voegt een persoon toe of werkt het tarief van een bestaande persoon bij.
db_bewaar_persoon <- function(con, naam, dagtarief) {
  naam <- trimws(naam)
  if (!nzchar(naam)) stop("Vul een naam in.", call. = FALSE)
  if (identical(naam, HANDMATIG))
    stop("\"", HANDMATIG, "\" is gereserveerd en kan geen naam zijn.", call. = FALSE)
  if (is.null(dagtarief) || is.na(dagtarief)) dagtarief <- NA_real_
  else if (dagtarief < 0) stop("Een dagtarief kan niet negatief zijn.", call. = FALSE)
  DBI::dbExecute(con,
    "INSERT INTO personen (naam, dagtarief) VALUES (?, ?)
     ON CONFLICT(naam) DO UPDATE SET dagtarief = excluded.dagtarief",
    params = list(naam, dagtarief))
  invisible(TRUE)
}

db_verwijder_persoon <- function(con, naam) {
  DBI::dbExecute(con, "DELETE FROM personen WHERE naam = ?", params = list(naam))
  invisible(TRUE)
}
