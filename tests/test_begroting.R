# Uitvoeren vanuit de projectmap:  Rscript tests/test_begroting.R
source("R/verdelingen.R")
source("R/begroting.R")
source("R/database.R")

geeft_fout <- function(expr) inherits(try(expr, silent = TRUE), "try-error")

# ---- database (tijdelijk bestand) ----
pad <- tempfile(fileext = ".sqlite")
con <- db_open(pad)
p <- db_personen(con)
stopifnot(setequal(p$naam, c("Jan", "Bita", "Edwin")), all(is.na(p$dagtarief)))
db_bewaar_persoon(con, "Jan", 900)
db_bewaar_persoon(con, " Bita ", 850)          # spaties worden weggehaald
db_bewaar_persoon(con, "Extern", 1200)
db_verwijder_persoon(con, "Extern")
p <- db_personen(con)
stopifnot(p$dagtarief[p$naam == "Jan"] == 900, p$dagtarief[p$naam == "Bita"] == 850,
          !"Extern" %in% p$naam, nrow(p) == 3)
stopifnot(geeft_fout(db_bewaar_persoon(con, "", 100)), geeft_fout(db_bewaar_persoon(con, "X", -1)),
          geeft_fout(db_bewaar_persoon(con, HANDMATIG, 100)))
DBI::dbDisconnect(con)
con <- db_open(pad)                              # blijft bewaard na heropenen
stopifnot(db_personen(con)$dagtarief[db_personen(con)$naam == "Jan"] == 900)

# tarieven als CSV heen en terug, in een geheugendatabase
tcsv <- tempfile(fileext = ".csv")
schrijf_tarieven(con, tcsv)
DBI::dbDisconnect(con)
m <- db_open(":memory:")
stopifnot(all(is.na(db_personen(m)$dagtarief)))
stopifnot(laad_tarieven(m, tcsv) == 3, identical(db_personen(m), db_personen(db_open(pad))))
writeLines("naam,dagtarief\nNieuw,1000\nFout,abc", tcsv)
stopifnot(geeft_fout(laad_tarieven(m, tcsv)), !"Nieuw" %in% db_personen(m)$naam)  # niets gewijzigd
writeLines("naam,dagtarief\nNieuw,1000\nNegatief,-5", tcsv)
stopifnot(geeft_fout(laad_tarieven(m, tcsv)), !"Nieuw" %in% db_personen(m)$naam)  # transactie teruggedraaid
writeLines("a,b\n1,2", tcsv)
stopifnot(geeft_fout(laad_tarieven(m, tcsv)))
DBI::dbDisconnect(m)
m2 <- db_open(":memory:")                        # elke sessie begint opnieuw
stopifnot(all(is.na(db_personen(m2)$dagtarief)))
DBI::dbDisconnect(m2)

# ---- begroting ----
r1 <- lege_regel(1, "Analyse", "Jan");   r1$min <- 2; r1$modus <- 4; r1$max <- 10
r2 <- lege_regel(2, "Bouw", "Bita");     r2$type <- "kwantielen"; r2$p10 <- 5; r2$p50 <- 8; r2$p90 <- 15
r3 <- lege_regel(3, "Licentie");          r3$type <- "vast"; r3$waarde <- 1; r3$tarief_handmatig <- 2000
r4 <- lege_regel(4, "Onaf", "Edwin")      # geen invoer, Edwin heeft geen tarief
b <- rbind(r1, r2, r3, r4)

st <- regel_status(r4, p)
stopifnot(!is.null(st$fout), length(st$fout) == 2)       # invoer én tarief ontbreken
stopifnot(regel_tarief(r1, p) == 900, regel_tarief(r3, p) == 2000)

sim <- simuleer(b, p, n = 20000)
stopifnot(identical(sim$geldig, c(TRUE, TRUE, TRUE, FALSE)), ncol(sim$kosten) == 3)
stopifnot(sim$klassiek == 4 * 900 + 8 * 850 + 1 * 2000)
s <- totaal_samenvatting(sim)
verwacht <- (2 + 16 + 10) / 6 * 900 + samenvatting(maak_kwantielen(5, 8, 15))[["gemiddelde"]] * 850 + 2000
stopifnot(abs(s[["gemiddelde"]] - verwacht) / verwacht < 0.01)
stopifnot(s[["P10"]] < s[["P50"]], s[["P50"]] < s[["P80"]], s[["P80"]] < s[["P90"]])
a <- bijdrage_spreiding(sim)
stopifnot(abs(sum(a) - 1) < 1e-9, a[["3"]] == 0)

# reproduceerbaar met dezelfde seed
stopifnot(identical(simuleer(b, p, n = 1000)$totaal, simuleer(b, p, n = 1000)$totaal))

# ---- CSV heen en terug ----
csv <- tempfile(fileext = ".csv")
schrijf_begroting(b, csv)
b2 <- lees_begroting(csv)
stopifnot(nrow(b2) == 4, identical(b2$activiteit, b$activiteit), identical(b2$persoon, b$persoon),
          identical(b2$type, b$type), isTRUE(all.equal(b2[PARAMETER_KOLOMMEN], b[PARAMETER_KOLOMMEN],
                                                     check.attributes = FALSE)))
writeLines("a,b\n1,2", csv)
stopifnot(geeft_fout(lees_begroting(csv)))

# ---- soort "bedrag": vast aantal x onzeker bedrag per stuk ----
r5 <- lege_regel(5, "Vliegtickets"); r5$soort <- "bedrag"; r5$aantal <- 4
r5$min <- 300; r5$modus <- 400; r5$max <- 700
st <- regel_status(r5, p)
stopifnot(is.null(st$fout), st$factor == 4)           # persoon/tarief speelt geen rol
r5b <- r5; r5b$aantal <- NA
stopifnot(!is.null(regel_status(r5b, p)$fout))
sim2 <- simuleer(rbind(b, r5), p, n = 20000)
stopifnot(sim2$klassiek == sim$klassiek + 4 * 400)
gem5 <- mean(sim2$kosten[, "5"])
stopifnot(abs(gem5 - 4 * (300 + 1600 + 700) / 6) / gem5 < 0.01)
stopifnot(invoer_tekst(r5) == "€ 300 / 400 / 700 per stuk", factor_tekst(r5) == "4 ×")

# CSV met bedragregel heen en terug; oud bestand zonder soort/aantal wordt inspanning
schrijf_begroting(rbind(b, r5), csv)
b3 <- lees_begroting(csv)
stopifnot(identical(b3$soort, c(rep("inspanning", 4), "bedrag")), b3$aantal[5] == 4)
oud <- utils::read.csv(csv); oud$soort <- NULL; oud$aantal <- NULL
utils::write.csv(oud, csv, row.names = FALSE, na = "")
b4 <- lees_begroting(csv)
stopifnot(all(b4$soort == "inspanning"), all(b4$aantal == 1))

cat("Alle tests geslaagd.\n")
print(round(s))
