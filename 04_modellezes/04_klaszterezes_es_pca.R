# ==============================================================================
# 04_klaszterezes_es_pca.R
# Cél: Területek, vállalatok vagy megfigyelések szegmentálása és dimenziócsökkentése:
#      - Automatikus standardizálás (scale)
#      - PCA (főkomponens-analízis): Scree plot, változó-töltések, 2D Biplot
#      - K-means és Hierarchikus (Ward) klaszterezés: Könyök + Sziluett görbe
#      - Klaszter-profil tábla (eredeti skálán) és profil-összehasonlító ábra
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(cluster)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
adat <- NULL

azonosito_oszlop <- "varmegye"       # Címkézéshez (pl. vármegye, cég, járás)
jellemzo_valtozok <- c("ber_ft", "foglalkoztatottsag_pct", "gdp_fo_mft", "diplomas_pct", "munkanélk_pct")
k_klaszter <- 3                      # Végső klaszterszám (nézd meg a Könyök/Sziluett ábrát!)
k_tartomany <- 2:7                   # Vizsgált klaszterszámok tartománya
veletlen_mag <- 42
mentes_fajlba <- TRUE

# === 2. MINTA ADAT (20 KSH vármegye + Budapest jellegű adatok) ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(42)
  adat <- tibble::tibble(
    varmegye = c(
      "Budapest", "Pest", "Győr-Moson-Sopron", "Fejér", "Komárom-Esztergom",
      "Vas", "Veszprém", "Zala", "Csongrád-Csanád", "Hajdú-Bihar",
      "Baranya", "Bács-Kiskun", "Tolna", "Somogy", "Heves",
      "Jász-Nagykun-Szolnok", "Békés", "Borsod-Abaúj-Zemplén", "Nógrád", "Szabolcs-Szatmár-Bereg"
    ),
    ber_ft = c(685, 560, 582, 548, 540, 515, 495, 470, 485, 475, 465, 468, 460, 445, 478, 452, 430, 442, 420, 415) * 1000,
    foglalkoztatottsag_pct = c(77.5, 76.2, 76.8, 75.5, 75.1, 74.8, 73.5, 72.1, 72.0, 70.5, 69.2, 71.4, 70.1, 68.5, 70.8, 69.5, 67.8, 67.2, 66.5, 66.0),
    gdp_fo_mft = c(14.5, 6.2, 8.9, 7.8, 7.6, 7.1, 5.9, 5.6, 5.8, 5.5, 5.2, 5.7, 5.4, 4.9, 5.6, 4.8, 4.3, 4.7, 3.6, 3.9),
    diplomas_pct = c(42.0, 29.5, 25.2, 23.0, 21.5, 22.0, 22.8, 21.0, 26.5, 25.0, 24.5, 20.1, 19.5, 19.0, 20.8, 18.5, 17.8, 19.2, 16.5, 17.5),
    munkanélk_pct = c(2.6, 2.9, 2.1, 2.5, 2.7, 2.4, 3.1, 3.5, 4.0, 5.2, 5.5, 4.3, 4.8, 6.1, 4.9, 5.8, 6.4, 7.2, 7.8, 8.1)
  )
}

# === 3. ELŐKÉSZÍTÉS ÉS STANDARDIZÁLÁS ===
df_tiszta <- adat |>
  dplyr::select(dplyr::all_of(c(azonosito_oszlop, jellemzo_valtozok))) |>
  tidyr::drop_na()

if (nrow(df_tiszta) < nrow(adat)) {
  warning("NA miatt ", nrow(adat) - nrow(df_tiszta), " sor kimaradt. (Futtasd előtte a 03_hianyzo_adatok_kezelese.R-t, ha meg akarod tartani őket!)")
}

X_scaled <- scale(df_tiszta[, jellemzo_valtozok, drop = FALSE])
rownames(X_scaled) <- df_tiszta[[azonosito_oszlop]]

# === 4. PCA (FŐKOMPONENS-ANALÍZIS) ===
pca_mod <- stats::prcomp(X_scaled, center = FALSE, scale. = FALSE)
var_arany <- (pca_mod$sdev^2) / sum(pca_mod$sdev^2)
pca_osszegzo <- tibble::tibble(
  komponens = paste0("PC", seq_along(var_arany)),
  szoras = round(pca_mod$sdev, 3),
  magyarazott_var_pct = round(100 * var_arany, 1),
  kumulalt_var_pct = round(100 * cumsum(var_arany), 1)
)
cat("\n================ PCA ÖSSZEFOGLALÓ ================\n")
print(pca_osszegzo)

# === 5. OPTIMÁLIS KLASZTERSZÁM (KÖNYÖK + SZILUETT) ===
k_tartomany <- k_tartomany[k_tartomany < nrow(X_scaled)]
k_metrikak <- purrr::map_dfr(k_tartomany, function(k) {
  set.seed(veletlen_mag)
  km <- stats::kmeans(X_scaled, centers = k, nstart = 25)
  sil <- cluster::silhouette(km$cluster, stats::dist(X_scaled))
  tibble::tibble(
    k = k,
    wss = km$tot.withinss,
    atlag_sziluett = mean(sil[, "sil_width"])
  )
})
cat("\n--- Optimális klaszterszám metrikák ---\n")
print(k_metrikak)

p_k <- k_metrikak |>
  tidyr::pivot_longer(-k, names_to = "metrika", values_to = "ertek") |>
  dplyr::mutate(metrika = dplyr::recode(metrika, wss = "Összesített belső szórásnégyzet (WSS - Könyök)", atlag_sziluett = "Átlagos Sziluett (magasabb = jobb)")) |>
  ggplot2::ggplot(ggplot2::aes(x = k, y = ertek)) +
  ggplot2::geom_line(color = "#003366", linewidth = 1.1) +
  ggplot2::geom_point(color = "#D95F02", size = 3) +
  ggplot2::facet_wrap(~ metrika, scales = "free_y") +
  ggplot2::scale_x_continuous(breaks = k_tartomany) +
  ggplot2::labs(title = "Optimális klaszterszám keresése", x = "Klaszterszám (k)", y = NULL) +
  (if (exists("theme_statwars")) theme_statwars() else ggplot2::theme_minimal())

print(p_k)

# === 6. K-MEANS ÉS HIERARCHIKUS KLASZTEREZÉS ===
set.seed(veletlen_mag)
km_vegso <- stats::kmeans(X_scaled, centers = k_klaszter, nstart = 25)
hc_vegso <- stats::hclust(stats::dist(X_scaled), method = "ward.D2")
hc_csoport <- stats::cutree(hc_vegso, k = k_klaszter)

eredmeny_df <- df_tiszta |>
  dplyr::mutate(
    klaszter_kmeans = factor(paste0("Klaszter ", km_vegso$cluster)),
    klaszter_ward   = factor(paste0("Ward ", hc_csoport)),
    PC1 = pca_mod$x[, 1],
    PC2 = pca_mod$x[, 2]
  )

# PCA + Klaszter Biplot
toltesek <- as.data.frame(pca_mod$rotation[, 1:2]) |>
  tibble::rownames_to_column("valtozo")
skala <- 0.8 * max(abs(eredmeny_df$PC1), abs(eredmeny_df$PC2)) / max(abs(toltesek$PC1), abs(toltesek$PC2))
toltesek <- toltesek |> dplyr::mutate(x_veg = PC1 * skala, y_veg = PC2 * skala)

p_pca <- ggplot2::ggplot(eredmeny_df, ggplot2::aes(x = PC1, y = PC2, color = klaszter_kmeans)) +
  ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#D1D5DB") +
  ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#D1D5DB") +
  ggplot2::stat_ellipse(level = 0.8, linewidth = 0.8, alpha = 0.6) +
  ggplot2::geom_point(size = 3.2) +
  ggplot2::geom_segment(
    data = toltesek,
    ggplot2::aes(x = 0, y = 0, xend = x_veg, yend = y_veg),
    inherit.aes = FALSE,
    arrow = ggplot2::arrow(length = ggplot2::unit(0.2, "cm")),
    color = "#636363", alpha = 0.75
  ) +
  ggplot2::geom_text(
    data = toltesek,
    ggplot2::aes(x = x_veg * 1.12, y = y_veg * 1.12, label = valtozo),
    inherit.aes = FALSE, size = 3.2, fontface = "italic", color = "#374151"
  ) +
  (if (requireNamespace("ggrepel", quietly = TRUE)) {
    ggrepel::geom_text_repel(ggplot2::aes(label = .data[[azonosito_oszlop]]), size = 3.3, show.legend = FALSE, max.overlaps = 20)
  }) +
  (if (exists("scale_color_statwars")) scale_color_statwars() else ggplot2::scale_color_brewer(palette = "Dark2")) +
  ggplot2::labs(
    title = paste0("PCA Biplot és K-means klaszterek (k = ", k_klaszter, ")"),
    subtitle = sprintf("PC1: %.1f%% | PC2: %.1f%% magyarázott variancia", 100 * var_arany[1], 100 * var_arany[2]),
    x = sprintf("PC1 (%.1f%%)", 100 * var_arany[1]),
    y = sprintf("PC2 (%.1f%%)", 100 * var_arany[2]),
    color = NULL,
    caption = "Forrás: Saját többváltozós elemzés"
  ) +
  (if (exists("theme_statwars")) theme_statwars(racs = "both") else ggplot2::theme_minimal())

print(p_pca)

# === 7. KLASZTER-PROFIL TÁBLA ÉS PROFIL-ÁBRA ===
klaszter_profil <- eredmeny_df |>
  dplyr::group_by(klaszter_kmeans) |>
  dplyr::summarise(
    elemszam = dplyr::n(),
    dplyr::across(dplyr::all_of(jellemzo_valtozok), ~ round(mean(.x, na.rm = TRUE), 2)),
    tagok = paste(.data[[azonosito_oszlop]], collapse = ", "),
    .groups = "drop"
  )

cat("\n================ KLASZTER PROFILOK (ÁTLAGOK) ================\n")
print(klaszter_profil, width = Inf)

profil_z <- as_tibble(X_scaled) |>
  dplyr::mutate(klaszter_kmeans = eredmeny_df$klaszter_kmeans) |>
  dplyr::group_by(klaszter_kmeans) |>
  dplyr::summarise(dplyr::across(dplyr::everything(), mean), .groups = "drop") |>
  tidyr::pivot_longer(-klaszter_kmeans, names_to = "valtozo", values_to = "z_atlag")

p_profil <- ggplot2::ggplot(profil_z, ggplot2::aes(x = valtozo, y = z_atlag, group = klaszter_kmeans, color = klaszter_kmeans)) +
  ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#636363") +
  ggplot2::geom_line(linewidth = 1.1) +
  ggplot2::geom_point(size = 3) +
  (if (exists("scale_color_statwars")) scale_color_statwars() else ggplot2::scale_color_brewer(palette = "Dark2")) +
  ggplot2::labs(
    title = "Klaszterek standardizált profilja (Z-score átlagok)",
    subtitle = "0 = országos / minta átlag; +1 = 1 szórással átlag felett",
    x = NULL, y = "Standardizált átlag (Z)", color = NULL
  ) +
  (if (exists("theme_statwars")) theme_statwars() else ggplot2::theme_minimal()) +
  ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 20, hjust = 1))

print(p_profil)

if (mentes_fajlba && exists("mentes_abra")) {
  mentes_abra(p_k, "klaszter_k_valasztas", meret = "szeles")
  mentes_abra(p_pca, "pca_klaszter_biplot", meret = "teljes_dia")
  mentes_abra(p_profil, "klaszter_profil", meret = "teljes_dia")
}
if (mentes_fajlba && exists("mentes_tabla")) {
  mentes_tabla(klaszter_profil, "klaszter_profilok")
  mentes_tabla(eredmeny_df, "klaszter_besorolas")
}
