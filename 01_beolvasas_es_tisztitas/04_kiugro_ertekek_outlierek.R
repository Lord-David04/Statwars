# ==============================================================================
# 04_kiugro_ertekek_outlierek.R
# Cél: Kiugró értékek (outlierek) párhuzamos észlelése 3 módszerrel
#      (IQR, Z-score, robusztus MAD Modified Z-score), diagnosztikai ábra,
#      majd választható kezelés (jelölés, winsorizálás, NA, törlés, log).
# Mikor használd: Ha torzító extrém értékekre gyanakszol regresszió vagy ábra előtt.
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
adat <- NULL                         # Versenyen: adat <- nyers_adat
vizsgalt_valtozok <- c("ber_ft", "arbevetel_mft")
azonosito_oszlop <- "telepules"      # Címkézéshez a listában / ábrán (vagy NULL)

eszleles_modszer <- "iqr"            # "iqr", "zscore", "mad"
iqr_szorzo <- 1.5                    # 1.5 = klasszikus outlier, 3.0 = extrém outlier
z_kuszob <- 3.0                      # |Z| > 3
mad_kuszob <- 3.5                    # Robusztus módosított Z-score küszöb

# Kezelési mód:
# "csak_jeloles" | "winsorizalas" | "na_ra_allitas" | "torles" | "log_transzformacio"
kezeles_modszer <- "winsorizalas"
winsor_kvantilisek <- c(0.01, 0.99)  # Winsorizálás alsó és felső percentilise

mentes_abra_fajlba <- TRUE
abra_fajlnev <- "outlier_diagnosztika"

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(7)
  adat <- tibble::tibble(
    telepules = paste0("Település_", 1:40),
    ber_ft = c(rnorm(38, 450000, 45000), 1250000, 145000),
    arbevetel_mft = c(rlnorm(38, meanlog = 4.5, sdlog = 0.4), 950, 1200)
  )
}

vizsgalt_valtozok <- intersect(vizsgalt_valtozok, names(adat))
if (length(vizsgalt_valtozok) == 0) stop("Egyetlen megadott változó sem található az adatban!")

# === 3. ÉSZLELŐ FÜGGVÉNYEK ===
szamit_outlier_zaszlok <- function(x) {
  q <- quantile(x, probs = c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  iqr_flag <- !is.na(x) & (x < (q[1] - iqr_szorzo * iqr) | x > (q[2] + iqr_szorzo * iqr))

  sd_x <- sd(x, na.rm = TRUE)
  z_flag <- if (!is.na(sd_x) && sd_x > 0) {
    !is.na(x) & (abs((x - mean(x, na.rm = TRUE)) / sd_x) > z_kuszob)
  } else rep(FALSE, length(x))

  med_x <- median(x, na.rm = TRUE)
  mad_x <- mad(x, constant = 1, na.rm = TRUE)
  mad_flag <- if (!is.na(mad_x) && mad_x > 0) {
    !is.na(x) & (abs(0.6745 * (x - med_x) / mad_x) > mad_kuszob)
  } else rep(FALSE, length(x))

  list(iqr = iqr_flag, zscore = z_flag, mad = mad_flag)
}

# === 4. ÖSSZESÍTÉS ÉS LISTÁZÁS ===
osszesito <- purrr::map_dfr(vizsgalt_valtozok, function(v) {
  z <- szamit_outlier_zaszlok(adat[[v]])
  tibble::tibble(
    valtozo = v,
    n = sum(!is.na(adat[[v]])),
    iqr_db = sum(z$iqr),
    zscore_db = sum(z$zscore),
    mad_db = sum(z$mad)
  )
})

cat("\n================ OUTLIER ÖSSZEFOGLALÓ ================\n")
print(osszesito)

# Részletes lista az első vizsgált változóra
fo_v <- vizsgalt_valtozok[1]
zaszlok_fo <- szamit_outlier_zaszlok(adat[[fo_v]])
aktiv_fo <- zaszlok_fo[[eszleles_modszer]]

if (sum(aktiv_fo) > 0) {
  cat("\nKiugró megfigyelések (", fo_v, " | módszer: ", eszleles_modszer, "):\n", sep = "")
  kiugro_sorok <- adat[aktiv_fo, , drop = FALSE]
  print(kiugro_sorok)
} else {
  cat("\nNem található kiugró érték a(z) '", fo_v, "' változóban a választott módszerrel.\n", sep = "")
}

# === 5. DIAGNOSZTIKAI ÁBRA ===
plot_df <- adat |>
  dplyr::mutate(
    .sor_id = if (!is.null(azonosito_oszlop) && azonosito_oszlop %in% names(adat)) {
      as.character(.data[[azonosito_oszlop]])
    } else {
      as.character(dplyr::row_number())
    },
    .outlier = aktiv_fo,
    .csoport = fo_v
  ) |>
  dplyr::filter(!is.na(.data[[fo_v]]))

p_out <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .csoport, y = .data[[fo_v]])) +
  ggplot2::geom_boxplot(width = 0.35, outlier.shape = NA, fill = "#E5E7EB", color = "#374151") +
  ggplot2::geom_jitter(
    ggplot2::aes(color = .outlier),
    width = 0.14, size = 2.6, alpha = 0.85
  ) +
  ggplot2::scale_color_manual(
    values = c("FALSE" = "#003366", "TRUE" = "#D95F02"),
    labels = c("FALSE" = "Normál", "TRUE" = "Kiugró (outlier)")
  ) +
  (if (requireNamespace("ggrepel", quietly = TRUE) && sum(plot_df$.outlier) > 0) {
    ggrepel::geom_text_repel(
      data = dplyr::filter(plot_df, .outlier),
      ggplot2::aes(label = .sor_id),
      color = "#D95F02", fontface = "bold", size = 3.5, max.overlaps = 15
    )
  }) +
  ggplot2::coord_flip() +
  ggplot2::labs(
    title = paste0("Kiugró értékek diagnosztikája: ", fo_v),
    subtitle = paste0("Észlelési módszer: ", toupper(eszleles_modszer), " | Talált outlierek: ", sum(aktiv_fo), " db"),
    x = NULL, y = fo_v, color = NULL,
    caption = "Forrás: Saját elemzés"
  ) +
  (if (exists("theme_statwars")) theme_statwars(racs = "x") else ggplot2::theme_minimal())

print(p_out)
if (mentes_abra_fajlba && exists("mentes_abra")) {
  mentes_abra(p_out, abra_fajlnev, meret = "szeles")
}

# === 6. KEZELÉS VÉGREHAJTÁSA ===
adat_outlier_kezelt <- adat
torles_maszk <- rep(FALSE, nrow(adat_outlier_kezelt))

for (v in vizsgalt_valtozok) {
  z <- szamit_outlier_zaszlok(adat_outlier_kezelt[[v]])[[eszleles_modszer]]
  adat_outlier_kezelt[[paste0(v, "_outlier")]] <- z

  if (kezeles_modszer == "winsorizalas") {
    hatarok <- quantile(adat_outlier_kezelt[[v]], probs = winsor_kvantilisek, na.rm = TRUE)
    adat_outlier_kezelt[[v]] <- pmin(pmax(adat_outlier_kezelt[[v]], hatarok[1]), hatarok[2])
  } else if (kezeles_modszer == "na_ra_allitas") {
    adat_outlier_kezelt[[v]][z] <- NA
  } else if (kezeles_modszer == "torles") {
    torles_maszk <- torles_maszk | z
  } else if (kezeles_modszer == "log_transzformacio") {
    min_x <- min(adat_outlier_kezelt[[v]], na.rm = TRUE)
    adat_outlier_kezelt[[paste0(v, "_log1p")]] <- if (min_x >= 0) log1p(adat_outlier_kezelt[[v]]) else NA_real_
  }
}

if (kezeles_modszer == "torles") {
  adat_outlier_kezelt <- adat_outlier_kezelt[!torles_maszk, , drop = FALSE]
}

cat("Kezelés kész (", kezeles_modszer, "). Eredmény objektum: `adat_outlier_kezelt` (",
    nrow(adat_outlier_kezelt), " sor).\n", sep = "")
