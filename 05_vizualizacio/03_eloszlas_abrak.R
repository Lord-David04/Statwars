# ==============================================================================
# 03_eloszlas_abrak.R
# Cél: Eloszlások látványos és informatív ábrázolása:
#      - "hisztogram_suruseg": Hisztogram + sűrűséggörbe + átlag (szaggatott) és medián (teli)
#      - "boxplot_violin": Violin + vékony boxplot + pontok + átlag rombusz
#      - "ridgeline": Átfedő sűrűséggörbék csoportonként (ggridges)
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

# "hisztogram_suruseg" | "boxplot_violin" | "ridgeline"
abra_tipus <- "boxplot_violin"

ertek_oszlop <- "jovedelem_ezer_ft"
csoport_oszlop <- "regio"            # "boxplot_violin" és "ridgeline" esetén kötelező
hisztogram_oszlopok <- 25

abra_cim <- "Jövedelemeloszlás régiónként"
abra_alcim <- "A fehér rombusz a csoportátlagot, a belső vonal a mediánt mutatja"
x_felirat <- ""
y_felirat <- "Havi bruttó jövedelem (ezer Ft)"
forras_felirat <- "Forrás: KSH"

mentes_fajlba <- TRUE
kimeneti_nev <- "eloszlas_abra"

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(33)
  adat <- tibble::tibble(
    regio = factor(rep(c("Budapest", "Dunántúl", "Alföld", "Észak-Magyarország"), each = 80),
                   levels = c("Budapest", "Dunántúl", "Alföld", "Észak-Magyarország")),
    jovedelem_ezer_ft = round(c(
      rlnorm(80, log(640), 0.35),
      rlnorm(80, log(510), 0.30),
      rlnorm(80, log(440), 0.32),
      rlnorm(80, log(415), 0.34)
    ))
  )
}

df_p <- adat |> dplyr::filter(!is.na(.data[[ertek_oszlop]]))
tema <- if (exists("theme_statwars")) theme_statwars() else ggplot2::theme_minimal()

# === 3. ÁBRÁK ===
if (abra_tipus == "hisztogram_suruseg") {
  atlag_v <- mean(df_p[[ertek_oszlop]])
  med_v   <- median(df_p[[ertek_oszlop]])

  p <- ggplot2::ggplot(df_p, ggplot2::aes(x = .data[[ertek_oszlop]])) +
    ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(density)),
                            bins = hisztogram_oszlopok, fill = "#003366", color = "white", alpha = 0.72) +
    ggplot2::geom_density(color = "#008080", linewidth = 1.1) +
    ggplot2::geom_vline(xintercept = atlag_v, linetype = "dashed", color = "#D95F02", linewidth = 1.0) +
    ggplot2::geom_vline(xintercept = med_v, linetype = "solid", color = "#111827", linewidth = 1.0) +
    ggplot2::annotate("text", x = atlag_v, y = Inf, label = paste0("Átlag: ", round(atlag_v, 1)),
                      vjust = 1.6, hjust = -0.1, color = "#D95F02", fontface = "bold", size = 3.6) +
    ggplot2::annotate("text", x = med_v, y = Inf, label = paste0("Medián: ", round(med_v, 1)),
                      vjust = 3.2, hjust = 1.1, color = "#111827", fontface = "bold", size = 3.6) +
    ggplot2::labs(title = abra_cim, subtitle = abra_alcim, x = y_felirat, y = "Sűrűség", caption = forras_felirat) +
    tema

} else if (abra_tipus == "boxplot_violin") {
  p <- ggplot2::ggplot(df_p, ggplot2::aes(x = .data[[csoport_oszlop]], y = .data[[ertek_oszlop]], fill = .data[[csoport_oszlop]])) +
    ggplot2::geom_violin(alpha = 0.35, color = NA, trim = FALSE) +
    ggplot2::geom_boxplot(width = 0.18, outlier.shape = NA, alpha = 0.85, color = "#1F2937") +
    ggplot2::geom_jitter(width = 0.08, alpha = 0.25, size = 1.3, color = "#1F2937") +
    ggplot2::stat_summary(fun = mean, geom = "point", shape = 18, size = 3.8, color = "white") +
    (if (exists("scale_fill_statwars")) scale_fill_statwars(guide = "none") else ggplot2::scale_fill_brewer(palette = "Set2", guide = "none")) +
    ggplot2::labs(title = abra_cim, subtitle = abra_alcim, x = x_felirat, y = y_felirat, caption = forras_felirat) +
    tema

} else if (abra_tipus == "ridgeline") {
  if (requireNamespace("ggridges", quietly = TRUE)) {
    p <- ggplot2::ggplot(df_p, ggplot2::aes(x = .data[[ertek_oszlop]], y = .data[[csoport_oszlop]], fill = .data[[csoport_oszlop]])) +
      ggridges::geom_density_ridges(alpha = 0.78, scale = 1.4, rel_min_height = 0.01, color = "white", quantile_lines = TRUE, quantiles = 2) +
      (if (exists("scale_fill_statwars")) scale_fill_statwars(guide = "none") else ggplot2::scale_fill_brewer(palette = "Set2", guide = "none")) +
      ggplot2::labs(title = abra_cim, subtitle = "A függőleges vonalak a mediánokat jelölik",
                    x = y_felirat, y = NULL, caption = forras_felirat) +
      (if (exists("theme_statwars")) theme_statwars(racs = "x") else tema)
  } else {
    warning("A `ggridges` nincs telepítve, így facetelt sűrűségábra készül helyette.")
    p <- ggplot2::ggplot(df_p, ggplot2::aes(x = .data[[ertek_oszlop]], fill = .data[[csoport_oszlop]])) +
      ggplot2::geom_density(alpha = 0.7, show.legend = FALSE) +
      ggplot2::facet_wrap(stats::as.formula(paste("~", paste0("`", csoport_oszlop, "`"))), ncol = 1) +
      ggplot2::labs(title = abra_cim, x = y_felirat, y = "Sűrűség", caption = forras_felirat) +
      tema
  }
} else {
  stop("Ismeretlen `abra_tipus`: ", abra_tipus)
}

print(p)
if (mentes_fajlba && exists("mentes_abra")) {
  mentes_abra(p, kimeneti_nev, meret = "teljes_dia")
}
