# Kansverdelingen voor inspanning (in dagen).
#
# Elk invoertype levert hetzelfde object op: een lijst met
#   type    : "vast" | "pert" | "kwantielen" | "gemsd"
#   invoer  : de door de gebruiker opgegeven getallen
#   q       : kwantielfunctie Q(u), u in (0, 1), gevectoriseerd
#   waarschuwingen : character-vector (leeg als alles in orde is)
#
# Ongeldige invoer geeft een fout (stop) met een Nederlandse melding.
# Alleen base R; geen extra pakketten nodig.

# ---- hulpfuncties -----------------------------------------------------------

controleer_getallen <- function(...) {
  x <- c(...)
  if (any(!is.finite(x))) stop("Vul alle velden in met een getal.", call. = FALSE)
  if (any(x < 0)) stop("Inspanning kan niet negatief zijn.", call. = FALSE)
  invisible(TRUE)
}

nieuwe_verdeling <- function(type, invoer, q, waarschuwingen = character()) {
  structure(
    list(type = type, invoer = invoer, q = q, waarschuwingen = waarschuwingen),
    class = "inspanningsverdeling"
  )
}

# ---- 1. Vast -----------------------------------------------------------------

maak_vast <- function(waarde) {
  controleer_getallen(waarde)
  nieuwe_verdeling("vast", list(waarde = waarde),
                   q = function(u) rep(waarde, length(u)))
}

# ---- 2. Driepunts: PERT ------------------------------------------------------
# Geschaalde beta op [min, max] met alpha = 1 + 4 (modus - min) / (max - min),
# beta = 1 + 4 (max - modus) / (max - min).

maak_pert <- function(min, modus, max) {
  controleer_getallen(min, modus, max)
  if (!(min <= modus && modus <= max))
    stop("Er moet gelden: min ≤ meest waarschijnlijk ≤ max.", call. = FALSE)
  invoer <- list(min = min, modus = modus, max = max)
  if (max == min) {
    v <- maak_vast(min)
    v$type <- "pert"; v$invoer <- invoer
    return(v)
  }
  breedte <- max - min
  a <- 1 + 4 * (modus - min) / breedte
  b <- 1 + 4 * (max - modus) / breedte
  nieuwe_verdeling("pert", invoer,
                   q = function(u) min + breedte * stats::qbeta(u, a, b))
}

# ---- 3. Kwantielen: metalog (3 termen, ondergrens 0, optionele bovengrens) --
# M(y) = a1 + a2 L + a3 (y - 0.5) L,  L = ln(y / (1 - y)).
# Met P10/P50/P90 is de oplossing exact en gesloten:
#   a1 = z50,  a2 = (z90 - z10) / (2 ln 9),  a3 = (z90 + z10 - 2 z50) / (0.8 ln 9)
# Transformatie z van een kwantiel P:
#   zonder bovengrens (log-metalog):          z = ln(P),            Q = exp(M)
#   met bovengrens B (begrensde metalog):     z = ln(P / (B - P)),  Q = B e^M / (1 + e^M)

maak_kwantielen <- function(p10, p50, p90, bovengrens = NA) {
  controleer_getallen(p10, p50, p90)
  if (!(0 < p10 && p10 < p50 && p50 < p90))
    stop("Er moet gelden: 0 < P10 < P50 < P90.", call. = FALSE)
  begrensd <- !is.null(bovengrens) && !is.na(bovengrens)
  if (begrensd && !(is.finite(bovengrens) && bovengrens > p90))
    stop("De bovengrens moet groter zijn dan P90.", call. = FALSE)

  transformeer <- if (begrensd) function(p) log(p / (bovengrens - p)) else log
  z10 <- transformeer(p10); z50 <- transformeer(p50); z90 <- transformeer(p90)
  ln9 <- log(9)
  a1 <- z50
  a2 <- (z90 - z10) / (2 * ln9)
  a3 <- (z90 + z10 - 2 * z50) / (0.8 * ln9)

  # Haalbaarheid: M moet strikt stijgend zijn op (0, 1).
  # Voor de 3-term metalog geldt dat precies als a2 > 0 en |a3| / a2 < 1.66711
  # (Keelin 2016).
  if (!(a2 > 0 && abs(a3) / a2 < 1.66711))
    stop(paste("Deze kwantielen zijn te scheef voor een geldige verdeling.",
               if (begrensd) "Probeer P50 verder van P10 of P90 te leggen of de bovengrens aan te passen."
               else "Probeer P50 verder van P10 of P90 te leggen."), call. = FALSE)

  # Staartgedrag: voor y -> 1 gedraagt Q zich als (y / (1 - y))^k met
  # k = a2 + a3 / 2.  Bij k >= 1 bestaat het gemiddelde niet (oneindig).
  # Met een bovengrens is de verdeling begrensd en speelt dit niet.
  k <- a2 + a3 / 2
  waarsch <- character()
  if (!begrensd && k >= 1) {
    waarsch <- paste("Zeer zware rechterstaart: het gemiddelde is oneindig.",
                     "Geef een bovengrens op of kies een kleinere P90.")
  } else if (!begrensd && k >= 0.5) {
    waarsch <- paste("Zware rechterstaart: simulatieresultaten kunnen instabiel zijn.",
                     "Overweeg een bovengrens.")
  }

  M <- function(u) {
    L <- log(u / (1 - u))
    a1 + a2 * L + a3 * (u - 0.5) * L
  }
  q <- if (begrensd) {
    function(u) bovengrens * stats::plogis(M(u))   # = B e^M / (1 + e^M), numeriek stabiel
  } else {
    function(u) exp(M(u))
  }
  invoer <- list(p10 = p10, p50 = p50, p90 = p90,
                 bovengrens = if (begrensd) bovengrens else NA)
  v <- nieuwe_verdeling("kwantielen", invoer, q, waarsch)
  v$coef <- c(a1 = a1, a2 = a2, a3 = a3)
  v
}

# ---- 4. Gemiddelde + standaardafwijking: lognormaal -------------------------
# sigma^2 = ln(1 + (s/m)^2),  mu = ln(m) - sigma^2 / 2

maak_gemsd <- function(gemiddelde, sd) {
  controleer_getallen(gemiddelde, sd)
  invoer <- list(gemiddelde = gemiddelde, sd = sd)
  if (sd == 0) {
    v <- maak_vast(gemiddelde)
    v$type <- "gemsd"; v$invoer <- invoer
    return(v)
  }
  if (gemiddelde <= 0)
    stop("Het gemiddelde moet groter dan 0 zijn als de sd groter dan 0 is.", call. = FALSE)
  sigma2 <- log(1 + (sd / gemiddelde)^2)
  mu <- log(gemiddelde) - sigma2 / 2
  nieuwe_verdeling("gemsd", invoer,
                   q = function(u) stats::qlnorm(u, mu, sqrt(sigma2)))
}

# ---- algemeen -----------------------------------------------------------------

# Eén ingang voor de app: type + benoemde invoer.
maak_verdeling <- function(type, ...) {
  switch(type,
    vast       = maak_vast(...),
    pert       = maak_pert(...),
    kwantielen = maak_kwantielen(...),
    gemsd      = maak_gemsd(...),
    stop("Onbekend invoertype: ", type, call. = FALSE)
  )
}

# Trekkingen. Geef zelf u mee (bijv. uit een copula) of laat ze uniform trekken.
trek <- function(v, n = NULL, u = NULL) {
  if (is.null(u)) u <- stats::runif(n)
  v$q(u)
}

# De "gemeenschappelijke taal": afgeleide P10/P50/P90 en gemiddelde.
samenvatting <- function(v) {
  kw <- v$q(c(0.1, 0.5, 0.9))
  gem <- tryCatch(
    stats::integrate(v$q, 0, 1, subdivisions = 1000L)$value,
    error = function(e) Inf
  )
  c(P10 = kw[1], P50 = kw[2], P90 = kw[3], gemiddelde = gem)
}

print.inspanningsverdeling <- function(x, ...) {
  cat("Inspanningsverdeling (", x$type, ")\n", sep = "")
  print(round(samenvatting(x), 2))
  for (w in x$waarschuwingen) cat("Let op:", w, "\n")
  invisible(x)
}
