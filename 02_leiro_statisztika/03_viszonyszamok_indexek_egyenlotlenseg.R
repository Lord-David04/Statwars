# ==============================================================================
# 03_viszonyszamok_indexek_egyenlotlenseg.R
# Cél: KSH-típusú viszonyszámok és egyenlőtlenségi mutatók kiszámítása:
#      - Láncindex (%), Bázisindex (bázis = 100), CAGR (évesített növekedés)
#      - Inflációval korrigált reálérték számítás (CPI bázissal)
#      - Gini-együttható, P90/P10, S80/S20 arány, HHI koncentrációs index
#      - Lorenz-görbe ábra Gini annotációval
#      - Kompozit index / Min-Max (0-100) normalizálás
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

# --- A) Idősor / Bázisindex / Reálérték ---
ido_oszlop <- "ev"
csoport_oszlop <- "regio"            # NULL, ha nincs csoport
ertek_oszlop <- "nominal_ber_ft"
bazis_idoszak <- 2018                # Melyik évhez képest legyen 100 a bázisindex
cpi_oszlop <- "arindex_bazis2018"    # NULL, ha nem kell reálérték-számítás

# --- B) Egyenlőtlenség / Koncentráció (Lorenz + Gini) ---
egyenlotlenseg_oszlop <- "nominal_ber_ft"
szures_lorenz_ev <- 2024             # NULL = minden soron számolja

mentes_fajlba <- TRUE

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(12)
  evek <- 2018:2024
  cpi <- c(100, 103.4, 106.8, 112.3, 128.6, 151.2, 156.8)
  adat <- tidyr::expand_grid(
    regio = c("Budapest", "Nyugat-Dunántúl", "Észak-Magyarország", "Észak-Alföld", "Dél-Alföld"),
    ev = evek
  ) |>
    dplyr::mutate(
      arindex_bazis2018 = cpi[match(ev, evek)],
      alap_szint = dplyr::case_when(
        regio == "Budapest" ~ 410000,
        regio == "Nyugat-Dunántúl" ~ 335000,
        regio == "Dél-Alföld" ~ 295000,
        regio == "Észak-Alföld" ~ 285000,
        TRUE ~ 275000
      ),
      nominal_ber_ft = round(alap_szint * (1 + 0.11)^(ev - 2018) * runif(dplyr::n(), 0.98, 1.03))
    )
}

# === 3. LÁNCINDEX, BÁZISINDEX, CAGR ÉS REÁLÉRTÉK ===
adat_indexelt <- adat
if (!is.null(csoport_oszlop) && csoport_oszlop %in% names(adat_indexelt)) {
  adat_indexelt <- adat_indexelt |> dplyr::group_by(.data[[csoport_oszlop]])
}

adat_indexelt <- adat_indexelt |>
  dplyr::arrange(.data[[ido_oszlop]], .by_group = TRUE) |>
  dplyr::mutate(
    lanc_valtozas_pct = round(100 * (.data[[ertek_oszlop]] / dplyr::lag(.data[[ertek_oszlop]]) - 1), 2),
    bazis_ertek = .data[[ertek_oszlop]][which(.data[[ido_oszlop]] == bazis_idoszak)[1]],
    bazis_index = round(100 * .data[[ertek_oszlop]] / bazis_ertek, 2),
    minmax_0_100 = round(100 * (.data[[ertek_oszlop]] - min(.data[[ertek_oszlop]], na.rm = TRUE)) /
                           (max(.data[[ertek_oszlop]], na.rm = TRUE) - min(.data[[ertek_oszlop]], na.rm = TRUE)), 1)
  )

if (!is.null(cpi_oszlop) && cpi_oszlop %in% names(adat_indexelt)) {
  adat_indexelt <- adat_indexelt |>
    dplyr::mutate(
      real_ertek = round(.data[[ertek_oszlop]] / (.data[[cpi_oszlop]] / 100), 1),
      real_bazis_index = round(100 * real_ertek / real_ertek[which(.data[[ido_oszlop]] == bazis_idoszak)[1]], 2)
    )
}

cagr_tabla <- adat_indexelt |>
  dplyr::summarise(
    kezdo_ido = dplyr::first(.data[[ido_oszlop]]),
    vegso_ido = dplyr::last(.data[[ido_oszlop]]),
    kezdo_ertek = dplyr::first(.data[[ertek_oszlop]]),
    vegso_ertek = dplyr::last(.data[[ertek_oszlop]]),
    teljes_novekedes_pct = round(100 * (vegso_ertek / kezdo_ertek - 1), 2),
    cagr_pct = {
      n_ev <- as.numeric(vegso_ido - kezdo_ido)
      if (!is.na(n_ev) && n_ev > 0) round(100 * ((vegso_ertek / kezdo_ertek)^(1 / n_ev) - 1), 2) else NA_real_
    },
    .groups = "drop"
  )

adat_indexelt <- dplyr::ungroup(adat_indexelt)

cat("\n================ INDEXEK ÉS CAGR ================\n")
print(cagr_tabla)

# === 4. EGYENLŐTLENSÉG, KONCENTRÁCIÓ ÉS LORENZ-GÖRBE ===
df_lor <- adat_indexelt
if (!is.null(szures_lorenz_ev) && ido_oszlop %in% names(df_lor)) {
  df_lor <- df_lor |> dplyr::filter(.data[[ido_oszlop]] == szures_lorenz_ev)
}
x_lor <- sort(df_lor[[egyenlotlenseg_oszlop]][!is.na(df_lor[[egyenlotlenseg_oszlop]]) & df_lor[[egyenlotlenseg_oszlop]] >= 0])

n_lor <- length(x_lor)
if (n_lor >= 2 && sum(x_lor) > 0) {
  gini_szam <- sum((2 * seq_len(n_lor) - n_lor - 1) * x_lor) / (n_lor * sum(x_lor))
  reszaranyok <- x_lor / sum(x_lor)
  hhi <- sum(reszaranyok^2)
  p90_p10 <- unname(quantile(x_lor, 0.90) / quantile(x_lor, 0.10))
  also_20 <- sum(x_lor[seq_len(max(1, floor(0.2 * n_lor)))])
  felso_20 <- sum(x_lor[seq(to = n_lor, length.out = max(1, floor(0.2 * n_lor)))])
  s80_s20 <- felso_20 / max(also_20, 1e-9)

  cat("\n--- Egyenlőtlenségi / Koncentrációs mutatók ---\n")
  cat(sprintf("Gini-együttható: %.4f\n", gini_szam))
  cat(sprintf("HHI (Herfindahl-index, 0-1): %.4f (10 000-es skálán: %.0f)\n", hhi, hhi * 10000))
  cat(sprintf("P90 / P10 arány: %.2f | S80 / S20 kvintilis arány: %.2f\n", p90_p10, s80_s20))

  lorenz_df <- tibble::tibble(
    kum_lakossag = c(0, seq_len(n_lor) / n_lor),
    kum_ertek = c(0, cumsum(x_lor) / sum(x_lor))
  )

  p_lorenz <- ggplot2::ggplot(lorenz_df, ggplot2::aes(x = kum_lakossag, y = kum_ertek)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#636363", linewidth = 0.8) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = kum_ertek, ymax = kum_lakossag), fill = "#003366", alpha = 0.15) +
    ggplot2::geom_line(color = "#003366", linewidth = 1.3) +
    ggplot2::annotate(
      "text", x = 0.25, y = 0.78,
      label = paste0("Gini = ", sprintf("%.3f", gini_szam), "\nS80/S20 = ", sprintf("%.2f", s80_s20)),
      fontface = "bold", size = 4.2, color = "#003366"
    ) +
    ggplot2::scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::labs(
      title = paste0("Lorenz-görbe: ", egyenlotlenseg_oszlop),
      subtitle = ifelse(is.null(szures_lorenz_ev), "Teljes minta", paste0("Időszak: ", szures_lorenz_ev)),
      x = "Megfigyelések kumulált aránya (%)",
      y = "Érték kumulált részesedése (%)",
      caption = "Forrás: KSH / Saját számítás"
    ) +
    (if (exists("theme_statwars")) theme_statwars(racs = "both") else ggplot2::theme_minimal())

  print(p_lorenz)
  if (mentes_fajlba && exists("mentes_abra")) mentes_abra(p_lorenz, "lorenz_gorbe", meret = "negyzet")
}

if (mentes_fajlba && exists("mentes_tabla")) {
  mentes_tabla(adat_indexelt, "indexelt_idosor")
  mentes_tabla(cagr_tabla, "cagr_osszefoglalo")
}
