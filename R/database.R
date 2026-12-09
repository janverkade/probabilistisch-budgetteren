# Kleine SQLite-database met dagtarieven per persoon.
# Tabel personen(naam TEXT PRIMARY KEY, dagtarief REAL)  -- dagtarief mag leeg zijn.
#
# Standaard staat de database in het geheugen: elke sessie begint met een eigen, lege
# tarieventabel die verdwijnt als de sessie stopt (geschikt voor hosting zoals Posit
# Connect Cloud, waar bezoekers geen gegevens mogen delen). Zet de omgevingsvariabele
# TARIEVEN_DB op een bestandspad (bijv. in .Renviron) om de tarieven lokaal te bewaren.

STANDAARD_PERSONEN <- c("Jan", "Bita", "Edwin")

db_open <- function(pad = Sys.getenv("TARIEVEN_DB", ":memory:")) {
  if (!identical(pad, ":memory:")) dir.create(dirname(pad), showWarnings = FALSE, recursive = TRUE)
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

# ---- tarieven als CSV ----------------------------------------------------------------

schrijf_tarieven <- function(con, pad) {
  utils::write.csv(db_personen(con), pad, row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

# Leest een tarievenbestand en voegt de personen toe of werkt hun tarief bij.
# Personen die niet in het bestand staan blijven staan. Bij een fout wordt niets gewijzigd.
laad_tarieven <- function(con, pad) {
  d <- utils::read.csv(pad, stringsAsFactors = FALSE, na.strings = c("", "NA"),
                       fileEncoding = "UTF-8", check.names = FALSE, colClasses = "character")
  ontbreekt <- setdiff(c("naam", "dagtarief"), names(d))
  if (length(ontbreekt))
    stop("Dit is geen tarievenbestand; ontbrekende kolommen: ",
         paste(ontbreekt, collapse = ", "), call. = FALSE)
  tarief <- suppressWarnings(as.numeric(d$dagtarief))
  fout <- which(!is.na(d$dagtarief) & is.na(tarief))
  if (length(fout))
    stop("Ongeldig dagtarief in regel ", paste(fout + 1, collapse = ", "), " van het bestand.",
         call. = FALSE)
  DBI::dbWithTransaction(con, for (i in seq_len(nrow(d)))
    db_bewaar_persoon(con, if (is.na(d$naam[i])) "" else d$naam[i], tarief[i]))
  invisible(nrow(d))
}
