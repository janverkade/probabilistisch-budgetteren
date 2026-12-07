# Begrotingsmodel: regels, validatie, Monte Carlo-simulatie en opslag als CSV.
# Een begroting is een data.frame met één rij per regel (zie lege_regel()).

HANDMATIG <- "Handmatig"

INVOERTYPES <- c("Driepunts (min / meest waarschijnlijk / max)" = "pert",
                 "Kwantielen (P10 / P50 / P90)"                 = "kwantielen",
                 "Gemiddelde en standaardafwijking"             = "gemsd",
                 "Vast"                                         = "vast")

# Soort regel: inspanning (dagen, onzeker) x dagtarief van een persoon, of
# een vast aantal x een onzeker bedrag per stuk (bijv. vliegtickets).
SOORTEN <- c("Inspanning (dagen) \u00d7 dagtarief" = "inspanning",
             "Aantal \u00d7 onzeker bedrag per stuk" = "bedrag")

PARAMETER_KOLOMMEN <- c("waarde", "min", "modus", "max", "p10", "p50", "p90",
                        "bovengrens", "gemiddelde", "sd")

lege_regel <- function(id, activiteit = "Nieuwe activiteit", persoon = HANDMATIG) {
  r <- data.frame(id = as.integer(id), activiteit = activiteit, soort = "inspanning",
                  persoon = persoon, tarief_handmatig = NA_real_, aantal = 1,
                  type = "pert",
                  stringsAsFactors = FALSE)
  for (k in PARAMETER_KOLOMMEN) r[[k]] <- NA_real_
  r
}

lege_begroting <- function() lege_regel(1L)[0, ]

# ---- per regel ----------------------------------------------------------------

regel_verdeling <- function(r) {
  switch(r$type,
    vast       = maak_vast(r$waarde),
    pert       = maak_pert(r$min, r$modus, r$max),
    kwantielen = maak_kwantielen(r$p10, r$p50, r$p90, bovengrens = r$bovengrens),
    gemsd      = maak_gemsd(r$gemiddelde, r$sd),
    stop("Onbekend invoertype.", call. = FALSE))
}

# Dagtarief van een regel: handmatig, of live opgezocht in de tarieventabel.
regel_tarief <- function(r, personen) {
  if (identical(r$persoon, HANDMATIG)) {
    t <- r$tarief_handmatig
    if (is.na(t)) stop("Vul een dagtarief in.", call. = FALSE)
  } else {
    i <- match(r$persoon, personen$naam)
    if (is.na(i)) stop(r$persoon, " staat niet in de tarieventabel.", call. = FALSE)
    t <- personen$dagtarief[i]
    if (is.na(t)) stop("Dagtarief van ", r$persoon, " ontbreekt (tab Tarieven).", call. = FALSE)
  }
  if (t < 0) stop("Een dagtarief kan niet negatief zijn.", call. = FALSE)
  t
}

is_bedrag <- function(r) identical(r$soort, "bedrag")

regel_aantal <- function(r) {
  a <- r$aantal
  if (is.null(a) || is.na(a)) stop("Vul een aantal in.", call. = FALSE)
  if (a < 0) stop("Een aantal kan niet negatief zijn.", call. = FALSE)
  a
}

# Waarmee de getrokken waarde wordt vermenigvuldigd: het dagtarief (inspanning)
# of het aantal (bedrag per stuk).
regel_factor <- function(r, personen) {
  if (is_bedrag(r)) regel_aantal(r) else regel_tarief(r, personen)
}

# Alles wat de app per regel nodig heeft; fouten worden opgevangen.
# kosten = trekking uit 'verdeling' x 'factor'.
regel_status <- function(r, personen) {
  fout <- NULL
  v <- tryCatch(regel_verdeling(r), error = function(e) { fout <<- conditionMessage(e); NULL })
  factor <- tryCatch(regel_factor(r, personen),
                     error = function(e) { fout <<- c(fout, conditionMessage(e)); NA_real_ })
  list(verdeling = v, factor = factor, fout = fout,
       waarschuwingen = if (is.null(v)) character() else v$waarschuwingen)
}

# De getallen die je in een klassieke begroting zou invullen.
puntschatting <- function(r) {
  switch(r$type, vast = r$waarde, pert = r$modus, kwantielen = r$p50,
         gemsd = r$gemiddelde, NA_real_)
}

invoer_tekst <- function(r) {
  f <- function(x) if (is.na(x)) "?" else format(x, decimal.mark = ",", big.mark = ".", trim = TRUE)
  eenheid <- if (is_bedrag(r)) "per stuk" else "d"
  tekst <- switch(r$type,
    vast       = f(r$waarde),
    pert       = sprintf("%s / %s / %s", f(r$min), f(r$modus), f(r$max)),
    kwantielen = paste0(sprintf("P10 %s, P50 %s, P90 %s", f(r$p10), f(r$p50), f(r$p90)),
                        if (!is.na(r$bovengrens)) paste0(", max ", f(r$bovengrens)) else ""),
    gemsd      = sprintf("gem %s, sd %s", f(r$gemiddelde), f(r$sd)),
    "")
  paste0(if (is_bedrag(r)) "\u20ac " else "", tekst, " ", eenheid)
}

# Korte omschrijving van de vermenigvuldiger, voor tabellen.
factor_tekst <- function(r, factor) {
  if (is_bedrag(r)) {
    paste0(if (is.na(r$aantal)) "?" else format(r$aantal, decimal.mark = ",", trim = TRUE), " \u00d7")
  } else {
    r$persoon
  }
}

# Punten voor een dichtheidsplot van de inspanning (NULL voor vast).
dichtheid_punten <- function(v) {
  if (v$type == "vast" || (v$type %in% c("pert", "gemsd") && v$q(0.1) == v$q(0.9)))
    return(NULL)
  u <- seq(0.002, 0.998, length.out = 600)
  x <- v$q(u)
  ok <- diff(x) > 0
  data.frame(x = ((x[-1] + x[-length(x)]) / 2)[ok], dichtheid = (diff(u) / diff(x))[ok])
}

# ---- simulatie -------------------------------------------------------------------

# Trekt n keer de kosten van elke geldige regel (onafhankelijk) en telt op.
simuleer <- function(begroting, personen, n = 10000, seed = 1) {
  statussen <- lapply(seq_len(nrow(begroting)), function(i) regel_status(begroting[i, ], personen))
  geldig <- vapply(statussen, function(s) is.null(s$fout), logical(1))

  set.seed(seed)
  kosten <- matrix(0, nrow = n, ncol = sum(geldig))
  for (j in seq_len(sum(geldig))) {
    s <- statussen[[which(geldig)[j]]]
    kosten[, j] <- trek(s$verdeling, n) * s$factor
  }
  colnames(kosten) <- begroting$id[geldig]

  klassiek <- sum(vapply(which(geldig), function(i)
    puntschatting(begroting[i, ]) * statussen[[i]]$factor, numeric(1)))

  list(totaal = rowSums(kosten), kosten = kosten, geldig = geldig, begroting = begroting,
       statussen = statussen, klassiek = klassiek, n = n)
}

totaal_samenvatting <- function(sim) {
  t <- sim$totaal
  c(P10 = unname(stats::quantile(t, 0.1)), P50 = unname(stats::quantile(t, 0.5)),
    P80 = unname(stats::quantile(t, 0.8)), P90 = unname(stats::quantile(t, 0.9)),
    gemiddelde = mean(t), klassiek = sim$klassiek,
    kans_binnen_klassiek = mean(t <= sim$klassiek))
}

# Aandeel van elke regel in de variantie van het totaal (bij onafhankelijkheid tellen
# varianties op).
bijdrage_spreiding <- function(sim) {
  if (ncol(sim$kosten) == 0) return(numeric())
  v <- apply(sim$kosten, 2, stats::var)
  if (sum(v) == 0) return(v * 0)
  v / sum(v)
}

# ---- opslag als CSV ----------------------------------------------------------------

schrijf_begroting <- function(begroting, pad) {
  utils::write.csv(begroting[, setdiff(names(begroting), "id")], pad,
                   row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

lees_begroting <- function(pad) {
  d <- utils::read.csv(pad, stringsAsFactors = FALSE, na.strings = c("", "NA"),
                       fileEncoding = "UTF-8", check.names = FALSE)
  verplicht <- c("activiteit", "persoon", "type")
  ontbreekt <- setdiff(verplicht, names(d))
  if (length(ontbreekt))
    stop("Dit is geen begrotingsbestand; ontbrekende kolommen: ",
         paste(ontbreekt, collapse = ", "), call. = FALSE)
  onbekend <- setdiff(unique(d$type), INVOERTYPES)
  if (length(onbekend))
    stop("Onbekend invoertype in bestand: ", paste(onbekend, collapse = ", "), call. = FALSE)

  uit <- do.call(rbind, lapply(seq_len(nrow(d)), function(i) lege_regel(i)))
  if (is.null(uit)) return(lege_begroting())
  uit$activiteit <- as.character(d$activiteit)
  uit$persoon <- ifelse(is.na(d$persoon), HANDMATIG, as.character(d$persoon))
  uit$type <- as.character(d$type)
  if ("soort" %in% names(d))               # oudere bestanden hebben geen soort: inspanning
    uit$soort <- ifelse(is.na(d$soort), "inspanning", as.character(d$soort))
  onbekend <- setdiff(unique(uit$soort), SOORTEN)
  if (length(onbekend))
    stop("Onbekende soort regel in bestand: ", paste(onbekend, collapse = ", "), call. = FALSE)
  for (k in c("tarief_handmatig", "aantal", PARAMETER_KOLOMMEN))
    if (k %in% names(d)) uit[[k]] <- suppressWarnings(as.numeric(d[[k]]))
  uit
}
