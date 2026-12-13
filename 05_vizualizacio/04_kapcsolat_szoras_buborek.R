# ==============================================================================
# 04_kapcsolat_szoras_buborek.R
# Cél: Két vagy több folytonos változó kapcsolatának profi ábrázolása:
#      - "szoras": Szórásdiagram + lineáris/LOESS trendvonal + 95% CI +
#        automatikus r, R², p-érték kiírás + átfedésmentes pontfeliratok
#      - "buborek": Buborékdiagram (X, Y, méret, szín) + X/Y átlagvonalakkal
#        kialakított 4 stratégiai kvadráns!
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

# "szoras" vagy "buborek"
abra_tipus <- "buborek"

x_oszlop <- "diplomas_pct"
y_oszlop <- "ber_ezer_ft"
cimke_oszlop <- "varmegye"           # NULL, ha nem kellenek pontfeliratok
szin_oszlop <- "orszagresz"          # NULL, ha egyszínű
meret_oszlop <- "lakossag_ezer"      # Csak "buborek" típushoz
trend_modszer <- "lm"                # "lm" (lineáris) vagy "loess" (görbe)

abra_cim <- "Felsőfokú végzettség és átlagkereset vármegyénként"
abra_alcim <- "A buborék mérete a lakosságszámot, a szaggatott vonalak az átlagot jelölik"
x_felirat <- "Felsőfokú végzettségűek aránya (%)"
y_felirat <- "Bruttó átlagkereset (ezer Ft)"
forras_felirat <- "Forrás: KSH"

mentes_fajlba <- TRUE
kimeneti_nev <- "kapcsolat_szoras_buborek"

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  adat <- tibble::tibble(
    varmegye = c("Budapest", "Pest", "Győr-Moson-Sopron", "Fejér", "Csongrád-Csanád",
                 "Hajdú-Bihar", "Baranya", "Veszprém", "Bács-Kiskun", "Borsod-Abaúj-Zemplén", "Szabolcs-Szatmár-Bereg", "Nógrád"),
    orszagresz = c("Közép-Mo.", "Közép-Mo.", "Dunántúl", "Dunántúl", "Alföld és Észak",
                   "Alföld és Észak", "Dunántúl", "Dunántúl", "Alföld és Észak", "Alföld és Észak", "Alföld és Észak", "Alföld és Észak"),
    diplomas_pct = c(42.0, 29.5, 25.2, 23.0, 26.5, 25.0, 24.5, 22.8, 20.1, 19.2, 17.5, 16.5),
    ber_ezer_ft = c(742, 610, 635, 595, 535, 520, 505, 542, 515, 488, 465, 458),
    lakossag_ezer = c(1686, 1344, 468, 420, 392, 520, 355, 336, 495, 622, 535, 182)
  )
}

df_p <- adat |> dplyr::filter(!is.na(.data[[x_oszlop]]), !is.na(.data[[y_oszlop]]))
tema <- if (exists("theme_statwars")) theme_statwars(racs = "both") else ggplot2::theme_minimal()

# Korrelációs és R² statisztika
ct <- stats::cor.test(df_p[[x_oszlop]], df_p[[y_oszlop]])
stat_szoveg <- sprintf("r = %.2f | R² = %.2f | p = %s",
                       ct$estimate, ct$estimate^2, format.pval(ct$p.value, digits = 2, eps = 0.001))

# === 3. ÁBRA ===
if (abra_tipus == "szoras") {
  p <- ggplot2::ggplot(df_p, ggplot2::aes(x = .data[[x_oszlop]], y = .data[[y_oszlop]])) +
    ggplot2::geom_smooth(method = trend_modszer, formula = y ~ x, color = "#003366", fill = "#93C5FD", alpha = 0.25, linewidth = 1.1) +
    (if (!is.null(szin_oszlop) && szin_oszlop %in% names(df_p)) {
      ggplot2::geom_point(ggplot2::aes(color = .data[[szin_oszlop]]), size = 3.5, alpha = 0.9)
    } else {
      ggplot2::geom_point(color = "#003366", size = 3.5, alpha = 0.9)
    }) +
    (if (!is.null(cimke_oszlop) && cimke_oszlop %in% names(df_p) && requireNamespace("ggrepel", quietly = TRUE)) {
      ggrepel::geom_text_repel(ggplot2::aes(label = .data[[cimke_oszlop]]), size = 3.3, max.overlaps = 18)
    }) +
    ggplot2::annotate("label", x = -Inf, y = Inf, label = stat_szoveg,
                      hjust = -0.08, vjust = 1.3, size = 3.6, fontface = "bold",
                      fill = "white", color = "#003366") +
    (if (exists("scale_color_statwars")) scale_color_statwars() else ggplot2::scale_color_brewer(palette = "Dark2")) +
    ggplot2::labs(title = abra_cim, subtitle = abra_alcim, x = x_felirat, y = y_felirat, color = NULL, caption = forras_felirat) +
    tema

} else if (abra_tipus == "buborek") {
  x_atlag <- mean(df_p[[x_oszlop]], na.rm = TRUE)
  y_atlag <- mean(df_p[[y_oszlop]], na.rm = TRUE)

  p <- ggplot2::ggplot(df_p, ggplot2::aes(x = .data[[x_oszlop]], y = .data[[y_oszlop]])) +
    ggplot2::geom_vline(xintercept = x_atlag, linetype = "dashed", color = "#9CA3AF", linewidth = 0.8) +
    ggplot2::geom_hline(yintercept = y_atlag, linetype = "dashed", color = "#9CA3AF", linewidth = 0.8) +
    (if (!is.null(szin_oszlop) && szin_oszlop %in% names(df_p)) {
      ggplot2::geom_point(ggplot2::aes(size = .data[[meret_oszlop]], fill = .data[[szin_oszlop]]),
                          shape = 21, color = "white", stroke = 0.8, alpha = 0.85)
    } else {
      ggplot2::geom_point(ggplot2::aes(size = .data[[meret_oszlop]]),
                          shape = 21, fill = "#003366", color = "white", stroke = 0.8, alpha = 0.85)
    }) +
    ggplot2::scale_size_continuous(range = c(4, 18), guide = "none") +
    (if (!is.null(cimke_oszlop) && cimke_oszlop %in% names(df_p) && requireNamespace("ggrepel", quietly = TRUE)) {
      ggrepel::geom_text_repel(ggplot2::aes(label = .data[[cimke_oszlop]]), size = 3.3, fontface = "bold", max.overlaps = 20)
    }) +
    ggplot2::annotate("text", x = x_atlag, y = Inf, label = paste0("X átlag: ", round(x_atlag, 1)),
                      vjust = 1.4, hjust = -0.05, size = 3.2, color = "#6B7280") +
    (if (exists("scale_fill_statwars")) scale_fill_statwars() else ggplot2::scale_fill_brewer(palette = "Set2")) +
    ggplot2::labs(title = abra_cim, subtitle = paste0(abra_alcim, " (", stat_szoveg, ")"),
                  x = x_felirat, y = y_felirat, fill = NULL, caption = forras_felirat) +
    tema
} else {
  stop("Ismeretlen `abra_tipus`: ", abra_tipus)
}

print(p)
if (mentes_fajlba && exists("mentes_abra")) {
  mentes_abra(p, kimeneti_nev, meret = "teljes_dia")
}
