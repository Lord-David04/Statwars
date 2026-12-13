# ==============================================================================
# 01_leiro_statisztika_es_csoportok.R
# Cél: Átfogó leíró statisztika (N, NA, átlag, szórás, CV%, min, P10, Q1,
#      medián, Q3, P90, max, ferdeség) teljes mintára vagy csoportonként,
#      opcionálisan súlyozott számítással (KSH felmérési súlyokhoz).
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
adat <- NULL                         # Versenyen: adat <- tisztitott_adat
valtozok <- c("jovedelem_ft", "eletkor") # NULL = minden numerikus oszlop
csoport_valtozo <- "regio"           # NULL = nincs csoportosítás
suly_valtozo <- NULL                 # Pl. "suly", vagy NULL ha súlyozatlan
mentes_fajlba <- TRUE
kimeneti_fajlnev <- "leiro_statisztika"

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(42)
  adat <- tibble::tibble(
    regio = rep(c("Budapest", "Dunántúl", "Alföld"), each = 40),
    jovedelem_ft = round(c(
      rlnorm(40, log(580000), 0.35),
      rlnorm(40, log(460000), 0.30),
      rlnorm(40, log(410000), 0.32)
    )),
    eletkor = sample(20:65, 120, replace = TRUE),
    suly = runif(120, 0.5, 2.0)
  )
  adat$jovedelem_ft[c(5, 52)] <- NA
}

if (is.null(valtozok)) {
  valtozok <- names(adat)[purrr::map_lgl(adat, is.numeric)]
  if (!is.null(suly_valtozo)) valtozok <- setdiff(valtozok, suly_valtozo)
}
valtozok <- intersect(valtozok, names(adat))

# === 3. STATISZTIKA SZÁMÍTÓ FÜGGVÉNYEK ===
sulyozott_kvantilis <- function(x, w, probs) {
  if (requireNamespace("Hmisc", quietly = TRUE)) {
    return(Hmisc::wtd.quantile(x, weights = w, probs = probs, normwt = TRUE))
  }
  ord <- order(x)
  x <- x[ord]; w <- w[ord]
  cw <- cumsum(w) / sum(w)
  sapply(probs, function(p) x[which(cw >= p)[1]])
}

szamit_egy_blokk <- function(df, v, suly_col = NULL) {
  x <- df[[v]]
  na_db <- sum(is.na(x))
  n_osszes <- length(x)
  ervenyes <- !is.na(x)

  if (!is.null(suly_col) && suly_col %in% names(df)) {
    w <- df[[suly_col]]
    ervenyes <- ervenyes & !is.na(w) & (w > 0)
    xv <- x[ervenyes]; wv <- w[ervenyes]
    if (length(xv) == 0) return(tibble::tibble(valtozo = v, n = 0L, na_db = na_db))
    atlag <- stats::weighted.mean(xv, wv)
    var_w <- sum(wv * (xv - atlag)^2) / sum(wv)
    szoras <- sqrt(var_w)
    kv <- sulyozott_kvantilis(xv, wv, c(0.10, 0.25, 0.50, 0.75, 0.90))
    ferd <- if (szoras > 0) sum(wv * ((xv - atlag) / szoras)^3) / sum(wv) else NA_real_
  } else {
    xv <- x[ervenyes]
    if (length(xv) == 0) return(tibble::tibble(valtozo = v, n = 0L, na_db = na_db))
    atlag <- mean(xv)
    szoras <- if (length(xv) > 1) stats::sd(xv) else NA_real_
    kv <- stats::quantile(xv, probs = c(0.10, 0.25, 0.50, 0.75, 0.90), names = FALSE)
    ferd <- if (!is.na(szoras) && szoras > 0 && length(xv) >= 3) mean(((xv - atlag) / szoras)^3) else NA_real_
  }

  tibble::tibble(
    valtozo = v,
    n = length(xv),
    na_db = na_db,
    na_pct = round(100 * na_db / max(n_osszes, 1), 1),
    atlag = round(atlag, 2),
    szoras = round(szoras, 2),
    cv_pct = if (!is.na(atlag) && atlag != 0) round(100 * szoras / abs(atlag), 1) else NA_real_,
    min = round(min(xv), 2),
    p10 = round(kv[1], 2),
    q1 = round(kv[2], 2),
    median = round(kv[3], 2),
    q3 = round(kv[4], 2),
    p90 = round(kv[5], 2),
    max = round(max(xv), 2),
    ferdeseg = round(ferd, 2)
  )
}

# === 4. FUTTATÁS ===
if (!is.null(csoport_valtozo) && csoport_valtozo %in% names(adat)) {
  csoportok <- unique(adat[[csoport_valtozo]])
  leiro_tabla <- purrr::map_dfr(csoportok, function(cs) {
    al_df <- adat |> dplyr::filter(.data[[csoport_valtozo]] == cs | (is.na(.data[[csoport_valtozo]]) & is.na(cs)))
    purrr::map_dfr(valtozok, ~ szamit_egy_blokk(al_df, .x, suly_valtozo)) |>
      dplyr::mutate("{csoport_valtozo}" := as.character(cs), .before = 1)
  })
} else {
  leiro_tabla <- purrr::map_dfr(valtozok, ~ szamit_egy_blokk(adat, .x, suly_valtozo))
}

cat("\n================ LEÍRÓ STATISZTIKA ================\n")
if (!is.null(suly_valtozo)) cat("Súlyváltozó:", suly_valtozo, "\n")
print(leiro_tabla, n = Inf, width = Inf)

if (mentes_fajlba && exists("mentes_tabla")) {
  mentes_tabla(leiro_tabla, kimeneti_fajlnev)
}
