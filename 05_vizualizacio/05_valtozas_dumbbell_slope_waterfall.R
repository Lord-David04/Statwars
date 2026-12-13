# ==============================================================================
# 05_valtozas_dumbbell_slope_waterfall.R
# Cél: Változások és összetevők látványos üzleti/közgazdasági ábrái:
#      - "dumbbell": Előtte-utána vízszintes súlyzódiagram (+ / - változással)
#      - "slopegraph": Két időpont közötti lejtődiagram (érték + rangsorváltás)
#      - "waterfall": Vízesésdiagram (kezdőérték + pozitív/negatív tételek = végeredmény)
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
adat <- NULL

# "dumbbell" | "slopegraph" | "waterfall"
abra_tipus <- "dumbbell"

# --- Dumbbell / Slopegraph oszlopok ---
kategoria_oszlop <- "regio"
elotte_oszlop <- "ev_2019"
utana_oszlop  <- "ev_2024"
elotte_cimke  <- "2019"
utana_cimke   <- "2024"

# --- Waterfall oszlopok ---
wf_tetel_oszlop <- "tetel"
wf_ertek_oszlop <- "valtozas"
wf_tipus_oszlop <- "tipus"           # "kezdo", "valtozas", "vegso"

abra_cim <- "Foglalkoztatottsági ráta változása (2019 vs. 2024)"
abra_alcim <- "Minden régióban javulás látható, a felzárkózás üteme eltérő"
forras_felirat <- "Forrás: KSH"

mentes_fajlba <- TRUE
kimeneti_nev <- "valtozas_abra"

# === 2. MINTA ADATOK ===
if (hasznalj_minta_adatot || is.null(adat)) {
  if (abra_tipus %in% c("dumbbell", "slopegraph")) {
    adat <- tibble::tibble(
      regio = c("Budapest", "Nyugat-Dunántúl", "Közép-Dunántúl", "Dél-Alföld", "Észak-Alföld", "Észak-Magyarország"),
      ev_2019 = c(74.1, 73.5, 71.8, 67.2, 66.0, 64.5),
      ev_2024 = c(77.8, 76.9, 75.4, 71.9, 70.8, 68.2)
    )
  } else {
    adat <- tibble::tibble(
      tetel = c("2019-es induló létszám", "Természetes fogyás", "Belső vándorlás", "Nemzetközi vándorlás", "2024-es záró létszám"),
      valtozas = c(9770, -210, -15, 65, 9610),
      tipus = c("kezdo", "valtozas", "valtozas", "valtozas", "vegso")
    )
  }
}

tema <- if (exists("theme_statwars")) theme_statwars() else ggplot2::theme_minimal()

# === 3. ÁBRÁK ===
if (abra_tipus == "dumbbell") {
  df_d <- adat |>
    dplyr::mutate(
      .elotte = .data[[elotte_oszlop]],
      .utana  = .data[[utana_oszlop]],
      .delta  = .utana - .elotte,
      .irany  = ifelse(.delta >= 0, "Növekedés", "Csökkenés"),
      .kat    = stats::reorder(.data[[kategoria_oszlop]], .utana)
    )

  p <- ggplot2::ggplot(df_d, ggplot2::aes(y = .kat)) +
    ggplot2::geom_segment(ggplot2::aes(x = .elotte, xend = .utana, yend = .kat, color = .irany), linewidth = 2.0) +
    ggplot2::geom_point(ggplot2::aes(x = .elotte), color = "#9CA3AF", size = 4.2) +
    ggplot2::geom_point(ggplot2::aes(x = .utana, color = .irany), size = 4.5) +
    ggplot2::geom_text(
      ggplot2::aes(x = pmax(.elotte, .utana), label = sprintf("%+.1f", .delta), color = .irany),
      hjust = -0.35, fontface = "bold", size = 3.5, show.legend = FALSE
    ) +
    ggplot2::scale_color_manual(values = c("Növekedés" = "#003366", "Csökkenés" = "#D95F02")) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.06, 0.14))) +
    ggplot2::labs(
      title = abra_cim,
      subtitle = paste0("Szürke pont: ", elotte_cimke, " | Színes pont: ", utana_cimke, " | Szám: változás"),
      x = NULL, y = NULL, color = NULL, caption = forras_felirat
    ) +
    (if (exists("theme_statwars")) theme_statwars(racs = "x") else tema)

} else if (abra_tipus == "slopegraph") {
  df_s <- adat |>
    dplyr::select(dplyr::all_of(c(kategoria_oszlop, elotte_oszlop, utana_oszlop))) |>
    tidyr::pivot_longer(-dplyr::all_of(kategoria_oszlop), names_to = ".idoszak", values_to = ".ertek") |>
    dplyr::mutate(
      .idoszak = factor(ifelse(.idoszak == elotte_oszlop, elotte_cimke, utana_cimke),
                        levels = c(elotte_cimke, utana_cimke))
    )

  p <- ggplot2::ggplot(df_s, ggplot2::aes(x = .idoszak, y = .ertek, group = .data[[kategoria_oszlop]], color = .data[[kategoria_oszlop]])) +
    ggplot2::geom_line(linewidth = 1.2) +
    ggplot2::geom_point(size = 3.5) +
    ggplot2::geom_text(
      data = dplyr::filter(df_s, .idoszak == elotte_cimke),
      ggplot2::aes(label = paste0(.data[[kategoria_oszlop]], ": ", round(.ertek, 1))),
      hjust = 1.15, size = 3.4, fontface = "bold", show.legend = FALSE
    ) +
    ggplot2::geom_text(
      data = dplyr::filter(df_s, .idoszak == utana_cimke),
      ggplot2::aes(label = paste0(.data[[kategoria_oszlop]], ": ", round(.ertek, 1))),
      hjust = -0.15, size = 3.4, fontface = "bold", show.legend = FALSE
    ) +
    (if (exists("scale_color_statwars")) scale_color_statwars(guide = "none") else ggplot2::scale_color_brewer(palette = "Dark2", guide = "none")) +
    ggplot2::scale_x_discrete(expand = ggplot2::expansion(mult = c(0.35, 0.35))) +
    ggplot2::labs(title = abra_cim, subtitle = abra_alcim, x = NULL, y = NULL, caption = forras_felirat) +
    (if (exists("theme_statwars")) theme_statwars(racs = "none") else tema)

} else if (abra_tipus == "waterfall") {
  df_w <- adat |>
    dplyr::mutate(
      .id = dplyr::row_number(),
      .tetel = factor(.data[[wf_tetel_oszlop]], levels = .data[[wf_tetel_oszlop]]),
      .ert = .data[[wf_ertek_oszlop]],
      .tip = .data[[wf_tipus_oszlop]]
    )

  # Lépcsős alsó és felső koordináták számítása
  df_w$.veg <- NA_real_
  df_w$.kezd <- NA_real_
  fut <- 0
  for (i in seq_len(nrow(df_w))) {
    if (df_w$.tip[i] == "kezdo") {
      df_w$.kezd[i] <- 0
      df_w$.veg[i]  <- df_w$.ert[i]
      fut <- df_w$.ert[i]
    } else if (df_w$.tip[i] == "vegso") {
      df_w$.kezd[i] <- 0
      df_w$.veg[i]  <- df_w$.ert[i]
    } else {
      df_w$.kezd[i] <- fut
      df_w$.veg[i]  <- fut + df_w$.ert[i]
      fut <- df_w$.veg[i]
    }
  }

  df_w <- df_w |>
    dplyr::mutate(
      .szin = dplyr::case_when(
        .tip %in% c("kezdo", "vegso") ~ "Összesen / Bázis",
        .ert >= 0 ~ "Pozitív hatás",
        TRUE ~ "Negatív hatás"
      ),
      .cimke_y = pmax(.kezd, .veg)
    )

  p <- ggplot2::ggplot(df_w, ggplot2::aes(x = .tetel)) +
    ggplot2::geom_rect(ggplot2::aes(xmin = .id - 0.35, xmax = .id + 0.35, ymin = pmin(.kezd, .veg), ymax = pmax(.kezd, .veg), fill = .szin)) +
    ggplot2::geom_text(
      ggplot2::aes(y = .cimke_y, label = ifelse(.tip == "valtozas", sprintf("%+.0f", .ert), sprintf("%.0f", .ert))),
      vjust = -0.5, fontface = "bold", size = 3.5
    ) +
    ggplot2::scale_fill_manual(values = c("Összesen / Bázis" = "#003366", "Pozitív hatás" = "#1B9E77", "Negatív hatás" = "#D95F02")) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.14))) +
    ggplot2::labs(title = abra_cim, subtitle = abra_alcim, x = NULL, y = NULL, fill = NULL, caption = forras_felirat) +
    tema +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 15, hjust = 1))
} else {
  stop("Ismeretlen `abra_tipus`: ", abra_tipus)
}

print(p)
if (mentes_fajlba && exists("mentes_abra")) {
  mentes_abra(p, kimeneti_nev, meret = "teljes_dia")
}
