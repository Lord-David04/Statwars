# ==============================================================================
# 02_gyors_adatprofil_eda.R
# Cél: Azonnali állapotfelmérés bármilyen tábláról: méretek, duplikátumok,
#      hiányzó adatok, numerikus eloszlások, kategorikus gyakoriságok és Excel export.
# Mikor használd: Közvetlenül az adatbeolvasás után, hogy lásd, milyen hibák vannak.
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
adat <- NULL                         # Versenyen pl.: adat <- nyers_adat
mentes_excelbe <- TRUE
kimeneti_fajlnev <- "output/tablak/adatprofil.xlsx"
top_kategoriak_szama <- 5

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(42)
  adat <- tibble::tibble(
    varmegye = rep(c("Budapest", "Pest", "Borsod", "Győr-Moson-Sopron", "Csongrád-Csanád"), each = 10),
    regio = rep(c("Budapest", "Pest", "Észak-Magyarország", "Nyugat-Dunántúl", "Dél-Alföld"), each = 10),
    ev = rep(2015:2024, times = 5),
    ber_ft = round(rnorm(50, mean = 480000, sd = 95000)),
    munkanélk_pct = round(runif(50, 2.0, 9.5), 1),
    konstans_oszlop = "HU"
  )
  adat$ber_ft[c(3, 17, 42)] <- NA
  adat$munkanélk_pct[c(8, 25)] <- NA
  adat <- dplyr::bind_rows(adat, adat[1, ]) # szándékos duplikátum
}

# === 3. ALAPMETRIKÁK ÉS PROFILOZÁS ===
n_sor <- nrow(adat)
n_oszlop <- ncol(adat)
n_duplikalt <- sum(duplicated(adat))

oszlop_profil <- purrr::map_dfr(names(adat), function(col) {
  x <- adat[[col]]
  na_db <- sum(is.na(x))
  tibble::tibble(
    oszlop = col,
    tipus = paste(class(x), collapse = "/"),
    nem_na_db = n_sor - na_db,
    na_db = na_db,
    na_pct = round(100 * na_db / max(n_sor, 1), 2),
    egyedi_db = dplyr::n_distinct(x, na.rm = TRUE),
    konstans_e = dplyr::n_distinct(x, na.rm = TRUE) <= 1
  )
})

ferdeseg_calc <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 3 || sd(x) == 0) return(NA_real_)
  mean(((x - mean(x)) / sd(x))^3)
}

num_oszlopok <- names(adat)[purrr::map_lgl(adat, is.numeric)]
numerikus_osszegzo <- if (length(num_oszlopok) > 0) {
  purrr::map_dfr(num_oszlopok, function(col) {
    x <- adat[[col]]
    x_nem_na <- x[!is.na(x)]
    tibble::tibble(
      oszlop = col,
      n = length(x_nem_na),
      na_pct = round(100 * mean(is.na(x)), 2),
      atlag = if (length(x_nem_na) > 0) mean(x_nem_na) else NA_real_,
      szoras = if (length(x_nem_na) > 1) sd(x_nem_na) else NA_real_,
      min = if (length(x_nem_na) > 0) min(x_nem_na) else NA_real_,
      q1 = if (length(x_nem_na) > 0) unname(quantile(x_nem_na, 0.25)) else NA_real_,
      median = if (length(x_nem_na) > 0) median(x_nem_na) else NA_real_,
      q3 = if (length(x_nem_na) > 0) unname(quantile(x_nem_na, 0.75)) else NA_real_,
      max = if (length(x_nem_na) > 0) max(x_nem_na) else NA_real_,
      ferdeseg = round(ferdeseg_calc(x), 2),
      nulla_db = sum(x_nem_na == 0),
      negativ_db = sum(x_nem_na < 0)
    )
  })
} else {
  tibble::tibble()
}

kat_oszlopok <- names(adat)[purrr::map_lgl(adat, ~ is.character(.x) || is.factor(.x) || is.logical(.x))]
kategorikus_osszegzo <- if (length(kat_oszlopok) > 0) {
  purrr::map_dfr(kat_oszlopok, function(col) {
    tab <- adat |>
      dplyr::filter(!is.na(.data[[col]])) |>
      dplyr::count(.data[[col]], sort = TRUE, name = "db") |>
      dplyr::mutate(arany_pct = round(100 * db / sum(db), 1)) |>
      dplyr::slice_head(n = top_kategoriak_szama)
    tibble::tibble(
      oszlop = col,
      egyedi_ertekek = dplyr::n_distinct(adat[[col]], na.rm = TRUE),
      top_ertekek = paste0(tab[[1]], " (", tab$db, "; ", tab$arany_pct, "%)", collapse = " | ")
    )
  })
} else {
  tibble::tibble()
}

# === 4. KONZOL RIPORT ===
cat("\n==================== GYORS ADATPROFIL ====================\n")
cat("Sorok:", n_sor, "| Oszlopok:", n_oszlop, "| Teljes sor-duplikátumok:", n_duplikalt, "\n")
konstansak <- oszlop_profil$oszlop[oszlop_profil$konstans_e]
if (length(konstansak) > 0) {
  cat("FIGYELEM - Konstans / üres oszlopok:", paste(konstansak, collapse = ", "), "\n")
}
cat("\n--- Oszlopáttekintés ---\n")
print(oszlop_profil, n = Inf)

if (nrow(numerikus_osszegzo) > 0) {
  cat("\n--- Numerikus változók ---\n")
  print(numerikus_osszegzo, n = Inf, width = Inf)
}

if (nrow(kategorikus_osszegzo) > 0) {
  cat("\n--- Kategorikus változók (Top ", top_kategoriak_szama, ") ---\n", sep = "")
  print(kategorikus_osszegzo, n = Inf, width = Inf)
}
cat("==========================================================\n")

# === 5. EXCEL EXPORT ===
if (mentes_excelbe && requireNamespace("writexl", quietly = TRUE)) {
  mappa <- dirname(kimeneti_fajlnev)
  if (!dir.exists(mappa)) dir.create(mappa, recursive = TRUE, showWarnings = FALSE)
  alap_info <- tibble::tibble(
    metrika = c("Sorok száma", "Oszlopok száma", "Teljes duplikált sorok", "Numerikus oszlopok", "Kategorikus oszlopok"),
    ertek = c(n_sor, n_oszlop, n_duplikalt, nrow(numerikus_osszegzo), nrow(kategorikus_osszegzo))
  )
  lapok <- list(
    Attekintes = alap_info,
    Oszlop_profil = oszlop_profil,
    Numerikus = numerikus_osszegzo,
    Kategorikus = kategorikus_osszegzo
  )
  writexl::write_xlsx(lapok, path = kimeneti_fajlnev)
  message("Adatprofil Excel fájl elmentve: ", kimeneti_fajlnev)
}
