# Uitvoeren vanuit de projectmap:  Rscript tests/test_verdelingen.R
source("R/verdelingen.R")

dicht_bij <- function(a, b, tol = 1e-6) all(abs(a - b) <= tol * pmax(1, abs(b)))
geeft_fout <- function(expr) inherits(try(expr, silent = TRUE), "try-error")

# Vast
v <- maak_vast(5)
stopifnot(all(trek(v, 10) == 5), dicht_bij(samenvatting(v)[["gemiddelde"]], 5))

# PERT: gemiddelde = (min + 4 modus + max) / 6, grenzen gerespecteerd
v <- maak_pert(2, 5, 14)
stopifnot(dicht_bij(samenvatting(v)[["gemiddelde"]], (2 + 20 + 14) / 6, 1e-4))
x <- trek(v, 1e5)
stopifnot(min(x) >= 2, max(x) <= 14)
stopifnot(all(trek(maak_pert(3, 3, 3), 5) == 3))
stopifnot(geeft_fout(maak_pert(5, 2, 10)), geeft_fout(maak_pert(-1, 2, 3)))

# Kwantielen: gaat exact door P10/P50/P90, nooit negatief
v <- maak_kwantielen(5, 8, 15)
stopifnot(dicht_bij(v$q(c(0.1, 0.5, 0.9)), c(5, 8, 15)))
stopifnot(all(trek(v, 1e5) > 0), length(v$waarschuwingen) == 0)
stopifnot(all(diff(v$q(seq(1e-6, 1 - 1e-6, length.out = 1e5))) > 0))
stopifnot(geeft_fout(maak_kwantielen(5, 4, 10)))
stopifnot(geeft_fout(maak_kwantielen(1, 1.01, 100)))      # te scheef
stopifnot(length(maak_kwantielen(2, 10, 100)$waarschuwingen) == 1)  # zware staart

# Kwantielen met bovengrens: exact door P10/P50/P90, binnen [0, B], eindig gemiddelde
v <- maak_kwantielen(2, 10, 100, bovengrens = 200)
stopifnot(dicht_bij(v$q(c(0.1, 0.5, 0.9)), c(2, 10, 100)))
x <- trek(v, 1e5)
stopifnot(all(x > 0), all(x <= 200), length(v$waarschuwingen) == 0)
stopifnot(is.finite(samenvatting(v)[["gemiddelde"]]))
stopifnot(all(diff(v$q(seq(1e-6, 1 - 1e-6, length.out = 1e5))) >= 0))
stopifnot(geeft_fout(maak_kwantielen(2, 10, 100, bovengrens = 100)))
stopifnot(is.na(maak_kwantielen(5, 8, 15, bovengrens = NA)$invoer$bovengrens))
stopifnot(maak_verdeling("kwantielen", p10 = 5, p50 = 8, p90 = 15, bovengrens = 30)$invoer$bovengrens == 30)

# Gemiddelde/sd: lognormaal reproduceert gemiddelde en sd
set.seed(1)
v <- maak_gemsd(10, 3)
x <- trek(v, 1e6)
stopifnot(abs(mean(x) - 10) < 0.02, abs(sd(x) - 3) < 0.02, all(x > 0))
stopifnot(all(trek(maak_gemsd(4, 0), 3) == 4))

# Eén ingang
stopifnot(maak_verdeling("pert", min = 1, modus = 2, max = 4)$type == "pert")
stopifnot(geeft_fout(maak_verdeling("onzin", 1)))

cat("Alle tests geslaagd.\n\n")
print(maak_pert(2, 5, 14))
print(maak_kwantielen(5, 8, 15))
print(maak_kwantielen(2, 10, 100))
print(maak_kwantielen(2, 10, 100, bovengrens = 200))
print(maak_kwantielen(2, 10, 100, bovengrens = 120))
print(maak_gemsd(10, 3))
