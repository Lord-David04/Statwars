# ==============================================================================
# 01_oszlop_es_rangsor_abrak.R
# Cél: Zsűri-kész oszlop- és rangsordiagramok egy helyen:
#      - "rangsor_vizszintes": Rendezett vízszintes oszlopok, kiemelt kategóriák,
#        referencia átlagvonal, közvetlen értékfeliratok
#      - "lollipop": Letisztult nyalóka-diagram (sok kategóriánál szellősebb!)
#      - "csoportositott": Csoportosított oszlopdiagram (pl. régió × év)
#      - "halmozott_100": 100%-os halmozott oszlopdiagram belső százalékokkal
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

# "rangsor_vizszintes" | "lollipop" | "csoportositott" | "halmozott_100"
abra_tipus <- "rangsor_vizszintes"

kategoria_oszlop <- "regio"
ertek_oszlop <- "atlagber_ezer_ft"
csoport_oszlop <- "szektor"          # Csak "csoportositott" és "halmozott_100" esetén
kiemelt_kategoriak <- c("Budapest", "Győr-Moson-Sopron") # Ezek kapnak narancs/sötétkék kiemelést
mutass_atlag_vonalat <- TRUE
top_n <- NULL                        # Pl. 10 = csak top 10, NULL = összes

abra_cim <- "Bruttó átlagkereset régiónként (2024)"
abra_alcim <- "A kiemelt területek jelentősen meghaladják az országos átlagot"
x_felirat <- ""
y_felirat <- "Bruttó átlagkereset (ezer Ft)"
forras_felirat <- "Forrás: KSH"

mentes_fajlba <- TRUE
kimeneti_nev <- "oszlop_rangsor_abra"

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  if (abra_tipus %in% c("rangsor_vizszintes", "lollipop")) {
    adat <- tibble::tibble(
      regio = c("Budapest", "Győr-Moson-Sopron", "Pest", "Fejér", "Komárom-Esztergom",
                "Vas", "Veszprém", "Csongrád-Csanád", "Hajdú-Bihar", "Baranya", "Borsod-Abaúj-Zemplén", "Nógrád"),
      atlagber_ezer_ft = c(742, 635, 610, 595, 588, 560, 542, 535, 520, 505, 488, 458)
    )
  } else {
    adat <- tidyr::expand_grid(
      regio = c("Budapest", "Nyugat-Dunántúl", "Közép-Dunántúl", "Dél-Alföld", "Észak-Magyarország"),
      szektor = c("Versenyszféra", "Közszféra", "Nonprofit")
    ) |>
      dplyr::mutate(
        atlagber_ezer_ft = c(
          780, 620, 490,
          645, 540, 440,
          620, 530, 430,
          540, 510, 415,
          515, 505, 405
        )
      )
  }
}

# === 3. ÁBRA KÉSZÍTÉSE ===
tema <- if (exists("theme_statwars")) theme_statwars() else ggplot2::theme_minimal()
fmt_fv <- if (exists("fmt_szam")) function(x) fmt_szam(x, 0) else scales::label_number(big.mark = " ")

if (abra_tipus == "rangsor_vizszintes") {
  df_p <- adat |>
    dplyr::arrange(dplyr::desc(.data[[ertek_oszlop]]))
  if (!is.null(top_n)) df_p <- dplyr::slice_head(df_p, n = top_n)

  atlag_v <- mean(df_p[[ertek_oszlop]], na.rm = TRUE)
  df_p <- df_p |>
    dplyr::mutate(
      .kat = stats::reorder(.data[[kategoria_oszlop]], .data[[ertek_oszlop]]),
      .kiemelt = .data[[kategoria_oszlop]] %in% kiemelt_kategoriak
    )

  p <- ggplot2::ggplot(df_p, ggplot2::aes(x = .kat, y = .data[[ertek_oszlop]], fill = .kiemelt)) +
    ggplot2::geom_col(width = 0.68, show.legend = FALSE) +
    ggplot2::geom_text(
      ggplot2::aes(label = fmt_fv(.data[[ertek_oszlop]])),
      hjust = -0.15, size = 3.6, fontface = "bold", color = "#1F2937"
    ) +
    (if (mutass_atlag_vonalat) {
      list(
        ggplot2::geom_hline(yintercept = atlag_v, linetype = "dashed", color = "#D95F02", linewidth = 0.9),
        ggplot2::annotate("text", x = 1.2, y = atlag_v, label = paste0("Átlag: ", fmt_fv(atlag_v)),
                          vjust = -0.6, hjust = -0.05, color = "#D95F02", fontface = "bold", size = 3.5)
      )
    }) +
    ggplot2::scale_fill_manual(values = c("FALSE" = "#9CA3AF", "TRUE" = "#003366")) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.14)), labels = fmt_fv) +
    ggplot2::coord_flip() +
    ggplot2::labs(title = abra_cim, subtitle = abra_alcim, x = x_felirat, y = y_felirat, caption = forras_felirat) +
    (if (exists("theme_statwars")) theme_statwars(racs = "x") else tema)

} else if (abra_tipus == "lollipop") {
  df_p <- adat |> dplyr::arrange(dplyr::desc(.data[[ertek_oszlop]]))
  if (!is.null(top_n)) df_p <- dplyr::slice_head(df_p, n = top_n)
  df_p <- df_p |>
    dplyr::mutate(
      .kat = stats::reorder(.data[[kategoria_oszlop]], .data[[ertek_oszlop]]),
      .kiemelt = .data[[kategoria_oszlop]] %in% kiemelt_kategoriak
    )

  p <- ggplot2::ggplot(df_p, ggplot2::aes(x = .kat, y = .data[[ertek_oszlop]], color = .kiemelt)) +
    ggplot2::geom_segment(ggplot2::aes(xend = .kat, y = 0, yend = .data[[ertek_oszlop]]), linewidth = 1.1, show.legend = FALSE) +
    ggplot2::geom_point(size = 4.2, show.legend = FALSE) +
    ggplot2::geom_text(
      ggplot2::aes(label = fmt_fv(.data[[ertek_oszlop]])),
      hjust = -0.35, size = 3.5, fontface = "bold", color = "#1F2937"
    ) +
    ggplot2::scale_color_manual(values = c("FALSE" = "#4E79A7", "TRUE" = "#D95F02")) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.16)), labels = fmt_fv) +
    ggplot2::coord_flip() +
    ggplot2::labs(title = abra_cim, subtitle = abra_alcim, x = x_felirat, y = y_felirat, caption = forras_felirat) +
    (if (exists("theme_statwars")) theme_statwars(racs = "x") else tema)

} else if (abra_tipus == "csoportositott") {
  p <- ggplot2::ggplot(adat, ggplot2::aes(x = .data[[kategoria_oszlop]], y = .data[[ertek_oszlop]], fill = .data[[csoport_oszlop]])) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.78), width = 0.70) +
    ggplot2::geom_text(
      ggplot2::aes(label = fmt_fv(.data[[ertek_oszlop]])),
      position = ggplot2::position_dodge(width = 0.78),
      vjust = -0.4, size = 3.1, fontface = "bold"
    ) +
    (if (exists("scale_fill_statwars")) scale_fill_statwars() else ggplot2::scale_fill_brewer(palette = "Set2")) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12)), labels = fmt_fv) +
    ggplot2::labs(title = abra_cim, subtitle = abra_alcim, x = x_felirat, y = y_felirat, fill = NULL, caption = forras_felirat) +
    tema

} else if (abra_tipus == "halmozott_100") {
  df_100 <- adat |>
    dplyr::group_by(.data[[kategoria_oszlop]]) |>
    dplyr::mutate(.arany = .data[[ertek_oszlop]] / sum(.data[[ertek_oszlop]], na.rm = TRUE)) |>
    dplyr::ungroup()

  p <- ggplot2::ggplot(df_100, ggplot2::aes(x = .data[[kategoria_oszlop]], y = .arany, fill = .data[[csoport_oszlop]])) +
    ggplot2::geom_col(width = 0.65) +
    ggplot2::geom_text(
      ggplot2::aes(label = ifelse(.arany >= 0.06, paste0(round(100 * .arany, 1), "%"), "")),
      position = ggplot2::position_stack(vjust = 0.5),
      color = "white", fontface = "bold", size = 3.3
    ) +
    (if (exists("scale_fill_statwars")) scale_fill_statwars() else ggplot2::scale_fill_brewer(palette = "Set2")) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::coord_flip() +
    ggplot2::labs(title = abra_cim, subtitle = abra_alcim, x = x_felirat, y = "Megoszlás (%)", fill = NULL, caption = forras_felirat) +
    (if (exists("theme_statwars")) theme_statwars(racs = "x") else tema)
} else {
  stop("Ismeretlen `abra_tipus`: ", abra_tipus)
}

print(p)
if (mentes_fajlba && exists("mentes_abra")) {
  mentes_abra(p, kimeneti_nev, meret = "teljes_dia")
}
