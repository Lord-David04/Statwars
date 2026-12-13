# ==============================================================================
# 07_korfa_demografia.R
# Cél: Publikációs minőségű demográfiai korfa (férfiak balra, nők jobbra),
#      szimmetrikus pozitív tengelyfeliratokkal, darabszám vagy %-os megoszlás
#      módban, opcionális összehasonlító év körvonallal!
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(scales)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
adat <- NULL

korcsoport_oszlop <- "korcsoport"
nem_oszlop <- "nem"
ferfi_ertek <- "Férfi"
no_ertek <- "Nő"
ertek_oszlop <- "letszam_ezer"
ev_oszlop <- "ev"                    # NULL, ha nincs több év az adatban
fo_ev <- 2024                        # Kitöltött oszlopok éve
osszehasonlito_ev <- 2004            # NULL, ha nem akarsz múltbeli körvonalat

mutass_szazalekot <- FALSE           # TRUE = teljes népesség %-a; FALSE = abszolút létszám

abra_cim <- "Magyarország népességének korfája (2024 vs. 2004)"
abra_alcim <- "Kitöltött sávok: 2024 | Fekete körvonal: 2004"
forras_felirat <- "Forrás: KSH"

mentes_fajlba <- TRUE
kimeneti_nev <- "demografiai_korfa"

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  korcs <- c("0-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39",
             "40-44", "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80+")
  f_2024 <- c(220, 235, 240, 250, 260, 285, 310, 330, 355, 390, 350, 310, 280, 275, 230, 155, 110)
  n_2024 <- c(210, 223, 228, 238, 248, 272, 298, 318, 345, 385, 355, 325, 310, 325, 295, 230, 220)
  f_2004 <- c(245, 260, 310, 335, 370, 410, 380, 340, 325, 355, 360, 305, 255, 210, 165, 110, 70)
  n_2004 <- c(233, 248, 295, 320, 355, 395, 368, 335, 328, 368, 385, 345, 305, 275, 240, 185, 155)

  adat <- dplyr::bind_rows(
    tibble::tibble(ev = 2024, korcsoport = factor(korcs, levels = korcs), nem = "Férfi", letszam_ezer = f_2024),
    tibble::tibble(ev = 2024, korcsoport = factor(korcs, levels = korcs), nem = "Nő",    letszam_ezer = n_2024),
    tibble::tibble(ev = 2004, korcsoport = factor(korcs, levels = korcs), nem = "Férfi", letszam_ezer = f_2004),
    tibble::tibble(ev = 2004, korcsoport = factor(korcs, levels = korcs), nem = "Nő",    letszam_ezer = n_2004)
  )
}

# === 3. ELŐKÉSZÍTÉS ===
elokeszit_korfa <- function(df_be) {
  df_be |>
    dplyr::mutate(
      .kor = if (is.factor(.data[[korcsoport_oszlop]])) .data[[korcsoport_oszlop]] else factor(.data[[korcsoport_oszlop]], levels = unique(.data[[korcsoport_oszlop]])),
      .ertek_nyers = .data[[ertek_oszlop]]
    ) |>
    dplyr::mutate(
      .ertek_skala = if (mutass_szazalekot) 100 * .ertek_nyers / sum(.ertek_nyers, na.rm = TRUE) else .ertek_nyers,
      .ertek_irany = ifelse(.data[[nem_oszlop]] == ferfi_ertek, -.ertek_skala, .ertek_skala)
    )
}

if (!is.null(ev_oszlop) && ev_oszlop %in% names(adat)) {
  df_fo <- adat |> dplyr::filter(.data[[ev_oszlop]] == fo_ev) |> elokeszit_korfa()
  df_ref <- if (!is.null(osszehasonlito_ev)) {
    adat |> dplyr::filter(.data[[ev_oszlop]] == osszehasonlito_ev) |> elokeszit_korfa()
  } else NULL
} else {
  df_fo <- elokeszit_korfa(adat)
  df_ref <- NULL
}

max_abs <- max(abs(c(df_fo$.ertek_irany, if (!is.null(df_ref)) df_ref$.ertek_irany)), na.rm = TRUE) * 1.08

# === 4. KORFA RAJZOLÁSA ===
p <- ggplot2::ggplot(df_fo, ggplot2::aes(x = .kor, y = .ertek_irany, fill = .data[[nem_oszlop]])) +
  ggplot2::geom_col(width = 0.82, alpha = 0.88) +
  (if (!is.null(df_ref)) {
    ggplot2::geom_errorbar(
      data = df_ref,
      ggplot2::aes(ymin = .ertek_irany, ymax = .ertek_irany),
      color = "#111827", linewidth = 0.85, width = 0.86
    )
  }) +
  ggplot2::geom_hline(yintercept = 0, color = "white", linewidth = 0.8) +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_manual(values = stats::setNames(c("#003366", "#D95F02"), c(ferfi_ertek, no_ertek))) +
  ggplot2::scale_y_continuous(
    limits = c(-max_abs, max_abs),
    labels = function(x) {
      if (mutass_szazalekot) paste0(abs(round(x, 1)), "%")
      else scales::number(abs(x), big.mark = " ", decimal.mark = ",")
    }
  ) +
  ggplot2::labs(
    title = abra_cim,
    subtitle = abra_alcim,
    x = "Korcsoport",
    y = ifelse(mutass_szazalekot, "Népesség aránya (%)", "Létszám"),
    fill = NULL,
    caption = forras_felirat
  ) +
  (if (exists("theme_statwars")) theme_statwars(racs = "x") else ggplot2::theme_minimal())

print(p)
if (mentes_fajlba && exists("mentes_abra")) {
  mentes_abra(p, kimeneti_nev, meret = "teljes_dia")
}
