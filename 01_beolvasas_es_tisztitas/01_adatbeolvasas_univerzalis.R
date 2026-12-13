# ==============================================================================
# 01_adatbeolvasas_univerzalis.R
# Cél: CSV, TSV, TXT, Excel (.xlsx/.xls), SPSS (.sav), Stata (.dta) vagy RDS
#      fájlok gyors, egységes beolvasása KSH-barát NA-kezeléssel és névtisztítással.
# Mikor használd: Bármilyen új nyers adatfájl beolvasásakor a projekt elején.
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
  library(janitor)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE        # Versenyen állítsd FALSE-ra!
fajl_utvonal <- "adatok/minta_adat.xlsx"
munkalap <- 1                        # Munkalap neve, sorszáma, vagy "MIND" (összefűzéshez)
skip_sorok <- 0                      # KSH Excel fejlécek kihagyásához pl. 2 vagy 3
kodolas <- "UTF-8"                   # "UTF-8" vagy "Windows-1250" (magyar ékezetes CSV-nél)
csv_elvalaszto <- "auto"             # "auto", ";", ",", "\t"
tizedesjel <- ","                    # Magyar fájloknál gyakran ",", angolnál "."
hianyzo_jelolesek <- c("", "NA", "N/A", "n.a.", "..", "...", "-", "–", "x", "X", "NULL", "null")
oszlopnevek_tisztitasa <- TRUE       # TRUE -> kisbetűs, ékezetmentes, alulvonásos oszlopnevek
ures_sor_oszlop_torles <- TRUE
kimeneti_valtozo_nev <- "nyers_adat" # Ebbe az R objektumba menti a beolvasott táblát

# === 2. MINTA ADAT GENERÁLÁS (HA BE VAN KAPCSOLVA) ===
if (hasznalj_minta_adatot) {
  message("Minta KSH Excel/CSV szimuláció futtatása (hasznalj_minta_adatot = TRUE)...")
  df_beolvasott <- tibble::tibble(
    `Vármegye neve` = c("Budapest", "Pest", "Győr-Moson-Sopron", "Borsod-Abaúj-Zemplén", "Csongrád-Csanád"),
    `Év` = c(2023, 2023, 2023, 2023, 2023),
    `Átlagkereset (Ft)` = c(685400, 560200, 582100, 442300, 478900),
    `Munkanélküliség (%)` = c(2.8, 3.1, 2.4, 7.2, 4.1)
  )
} else {
  if (!file.exists(fajl_utvonal)) {
    stop("A megadott fájl nem található: ", fajl_utvonal)
  }

  kiterjesztes <- tolower(tools::file_ext(fajl_utvonal))

  beolvas_csv_auto <- function(ut, skip_n, enc, sep, dec, na_str) {
    if (sep == "auto") {
      elso_sorok <- readLines(ut, n = min(5 + skip_n, 10), warn = FALSE, encoding = enc)
      minta_szoveg <- paste(tail(elso_sorok, 3), collapse = "\n")
      n_pontos <- stringr::str_count(minta_szoveg, ";")
      n_vesszo <- stringr::str_count(minta_szoveg, ",")
      n_tab    <- stringr::str_count(minta_szoveg, "\t")
      sep <- c(";", ",", "\t")[which.max(c(n_pontos, n_vesszo, n_tab))]
      message("Automatikusan felismert elválasztó: '", sep, "'")
    }
    readr::read_delim(
      file = ut,
      delim = sep,
      skip = skip_n,
      na = na_str,
      locale = readr::locale(encoding = enc, decimal_mark = dec, grouping_mark = " "),
      show_col_types = FALSE,
      trim_ws = TRUE
    )
  }

  df_beolvasott <- switch(
    kiterjesztes,
    "csv" = beolvas_csv_auto(fajl_utvonal, skip_sorok, kodolas, csv_elvalaszto, tizedesjel, hianyzo_jelolesek),
    "txt" = beolvas_csv_auto(fajl_utvonal, skip_sorok, kodolas, csv_elvalaszto, tizedesjel, hianyzo_jelolesek),
    "tsv" = beolvas_csv_auto(fajl_utvonal, skip_sorok, kodolas, "\t", tizedesjel, hianyzo_jelolesek),
    "xlsx" = {
      if (identical(munkalap, "MIND")) {
        lapok <- readxl::excel_sheets(fajl_utvonal)
        purrr::map_dfr(lapok, function(lap) {
          readxl::read_excel(fajl_utvonal, sheet = lap, skip = skip_sorok, na = hianyzo_jelolesek) |>
            dplyr::mutate(forras_munkalap = lap, .before = 1)
        })
      } else {
        readxl::read_excel(fajl_utvonal, sheet = munkalap, skip = skip_sorok, na = hianyzo_jelolesek)
      }
    },
    "xls" = {
      if (identical(munkalap, "MIND")) {
        lapok <- readxl::excel_sheets(fajl_utvonal)
        purrr::map_dfr(lapok, function(lap) {
          readxl::read_excel(fajl_utvonal, sheet = lap, skip = skip_sorok, na = hianyzo_jelolesek) |>
            dplyr::mutate(forras_munkalap = lap, .before = 1)
        })
      } else {
        readxl::read_excel(fajl_utvonal, sheet = munkalap, skip = skip_sorok, na = hianyzo_jelolesek)
      }
    },
    "sav" = {
      if (!requireNamespace("haven", quietly = TRUE)) stop("A .sav fájlhoz telepítsd a 'haven' csomagot!")
      haven::read_sav(fajl_utvonal) |> haven::as_factor(only_labelled = TRUE)
    },
    "dta" = {
      if (!requireNamespace("haven", quietly = TRUE)) stop("A .dta fájlhoz telepítsd a 'haven' csomagot!")
      haven::read_dta(fajl_utvonal) |> haven::as_factor(only_labelled = TRUE)
    },
    "rds" = readRDS(fajl_utvonal),
    stop("Nem támogatott fájlkiterjesztés: .", kiterjesztes)
  )
}

# === 3. TISZTÍTÁS ÉS ELLENŐRZÉS ===
if (ures_sor_oszlop_torles) {
  df_beolvasott <- janitor::remove_empty(df_beolvasott, which = c("rows", "cols"))
}

if (oszlopnevek_tisztitasa) {
  df_beolvasott <- janitor::clean_names(df_beolvasott, ascii = TRUE)
}

assign(kimeneti_valtozo_nev, df_beolvasott, envir = .GlobalEnv)

cat("\n================ BEOLVASÁSI ÖSSZEFOGLALÓ ================\n")
cat("Mentett R objektum:", kimeneti_valtozo_nev, "\n")
cat("Sorok száma:", nrow(df_beolvasott), "| Oszlopok száma:", ncol(df_beolvasott), "\n")
cat("Oszlopnevek:\n")
print(names(df_beolvasott))
cat("\nGyors betekintés:\n")
dplyr::glimpse(df_beolvasott)
cat("=========================================================\n")
