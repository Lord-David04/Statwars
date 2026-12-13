# ==============================================================================
# 02_vonal_es_idosor_abrak.R
# Cél: Tiszta, "spagettimentes" idősor-ábrák:
#      - "tobbvonalas": Közvetlen vonalvégi címkékkel (ggrepel), nincs szemkövetelős legenda!
#        Opcionális függőleges eseményjelző vonalakkal (pl. COVID, válság)
#      - "bazis_index": Minden sorozatot automatikusan 100-ra indexál a `bazis_ido`-ben
#      - "small_multiples": Kis panelek háttérben szürke "szellemvonalakkal"
#      - "terulet": Halmozott területdiagram (összetétel alakulása időben)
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

# "tobbvonalas" | "bazis_index" | "small_multiples" | "terulet"
abra_tipus <- "tobbvonalas"

ido_oszlop <- "ev"
ertek_oszlop <- "index_ertek"
csoport_oszlop <- "regio"            # NULL, ha csak egyetlen vonal van
bazis_ido <- 2018                    # Csak "bazis_index" típushoz (bázis = 100)

# Opcionális eseményjelző függőleges vonalak (üres list() ha nem kell):
esemeny_ev <- 2020
esemeny_szoveg <- "COVID-19 sokk"

abra_cim <- "Regionális fejlettségi pálya (2016–2024)"
abra_alcim <- "Közvetlen vonalvégi feliratok a gyors leolvashatóságért"
y_felirat <- "Érték"
forras_felirat <- "Forrás: KSH"

mentes_fajlba <- TRUE
kimeneti_nev <- "idosor_vonal_abra"

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(24)
  evek <- 2016:2024
  adat <- tidyr::expand_grid(
    regio = c("Budapest", "Nyugat-Dunántúl", "Dél-Alföld", "Észak-Magyarország"),
    ev = evek
  ) |>
    dplyr::mutate(
      alap = dplyr::case_when(
        regio == "Budapest" ~ 125,
        regio == "Nyugat-Dunántúl" ~ 105,
        regio == "Dél-Alföld" ~ 82,
        TRUE ~ 75
      ),
      novekedes = dplyr::case_when(
        regio == "Budapest" ~ 4.5,
        regio == "Nyugat-Dunántúl" ~ 3.2,
        regio == "Dél-Alföld" ~ 2.6,
        TRUE ~ 2.1
      ),
      sokk = ifelse(ev == 2020, -6, 0),
      index_ertek = round(alap + novekedes * (ev - 2016) + sokk + rnorm(dplyr::n(), 0, 1.5), 1)
    )
}

# === 3. ELŐKÉSZÍTÉS ÉS ÁBRA ===
df_p <- adat |> dplyr::arrange(.data[[ido_oszlop]])
tema <- if (exists("theme_statwars")) theme_statwars() else ggplot2::theme_minimal()

if (abra_tipus == "bazis_index" && !is.null(csoport_oszlop)) {
  df_p <- df_p |>
    dplyr::group_by(.data[[csoport_oszlop]]) |>
    dplyr::mutate(
      .bazis = .data[[ertek_oszlop]][which(.data[[ido_oszlop]] == bazis_ido)[1]],
      .plot_y = 100 * .data[[ertek_oszlop]] / .bazis
    ) |>
    dplyr::ungroup()
  y_nev <- ".plot_y"
  y_felirat <- paste0("Bázisindex (", bazis_ido, " = 100)")
} else {
  df_p$.plot_y <- df_p[[ertek_oszlop]]
  y_nev <- ".plot_y"
}

if (abra_tipus %in% c("tobbvonalas", "bazis_index")) {
  veg_pontok <- df_p |>
    dplyr::group_by(.data[[csoport_oszlop]]) |>
    dplyr::slice_max(.data[[ido_oszlop]], n = 1, with_ties = FALSE) |>
    dplyr::ungroup()

  x_max <- max(df_p[[ido_oszlop]], na.rm = TRUE)
  x_min <- min(df_p[[ido_oszlop]], na.rm = TRUE)
  x_kiterjesztes <- if (is.numeric(x_max)) (x_max - x_min) * 0.18 else 0

  p <- ggplot2::ggplot(df_p, ggplot2::aes(x = .data[[ido_oszlop]], y = .data[[y_nev]], color = .data[[csoport_oszlop]])) +
    (if (abra_tipus == "bazis_index") ggplot2::geom_hline(yintercept = 100, linetype = "dotted", color = "#636363")) +
    (if (!is.null(esemeny_ev)) {
      list(
        ggplot2::geom_vline(xintercept = esemeny_ev, linetype = "dashed", color = "#9CA3AF", linewidth = 0.8),
        ggplot2::annotate("text", x = esemeny_ev, y = Inf, label = esemeny_szoveg,
                          vjust = 1.4, hjust = -0.05, size = 3.3, color = "#4B5563", fontface = "italic")
      )
    }) +
    ggplot2::geom_line(linewidth = 1.2) +
    ggplot2::geom_point(size = 2.4) +
    (if (requireNamespace("ggrepel", quietly = TRUE)) {
      ggrepel::geom_text_repel(
        data = veg_pontok,
        ggplot2::aes(label = paste0(.data[[csoport_oszlop]], " (", round(.data[[y_nev]], 1), ")")),
        nudge_x = if (is.numeric(x_max)) (x_max - x_min) * 0.05 else 0,
        hjust = 0, direction = "y", segment.color = "#D1D5DB",
        fontface = "bold", size = 3.5, show.legend = FALSE
      )
    }) +
    (if (is.numeric(x_max)) ggplot2::expand_limits(x = x_max + x_kiterjesztes)) +
    (if (exists("scale_color_statwars")) scale_color_statwars(guide = "none") else ggplot2::scale_color_brewer(palette = "Dark2", guide = "none")) +
    ggplot2::labs(title = abra_cim, subtitle = abra_alcim, x = NULL, y = y_felirat, caption = forras_felirat) +
    tema

} else if (abra_tipus == "small_multiples") {
  hatter_df <- df_p |> dplyr::rename(.hatter_csoport = dplyr::all_of(csoport_oszlop))

  p <- ggplot2::ggplot(df_p, ggplot2::aes(x = .data[[ido_oszlop]], y = .data[[y_nev]])) +
    ggplot2::geom_line(data = hatter_df, ggplot2::aes(group = .hatter_csoport), color = "#D1D5DB", linewidth = 0.7) +
    ggplot2::geom_line(color = "#003366", linewidth = 1.2) +
    ggplot2::geom_point(color = "#003366", size = 2.0) +
    ggplot2::facet_wrap(stats::as.formula(paste("~", paste0("`", csoport_oszlop, "`")))) +
    ggplot2::labs(title = abra_cim, subtitle = "A szürke vonalak a többi csoport pályáját mutatják háttérként",
                  x = NULL, y = y_felirat, caption = forras_felirat) +
    tema

} else if (abra_tipus == "terulet") {
  p <- ggplot2::ggplot(df_p, ggplot2::aes(x = .data[[ido_oszlop]], y = .data[[y_nev]], fill = .data[[csoport_oszlop]])) +
    ggplot2::geom_area(alpha = 0.85, color = "white", linewidth = 0.4) +
    (if (exists("scale_fill_statwars")) scale_fill_statwars() else ggplot2::scale_fill_brewer(palette = "Set2")) +
    ggplot2::labs(title = abra_cim, subtitle = abra_alcim, x = NULL, y = y_felirat, fill = NULL, caption = forras_felirat) +
    tema
} else {
  stop("Ismeretlen `abra_tipus`: ", abra_tipus)
}

print(p)
if (mentes_fajlba && exists("mentes_abra")) {
  mentes_abra(p, kimeneti_nev, meret = "teljes_dia")
}
