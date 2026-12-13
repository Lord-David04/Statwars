# ==============================================================================
# 02_kereszttabla_es_megoszlas.R
# Cél: 2-változós kereszttábla (darabszám, sor %, oszlop %, teljes %),
#      Khi-négyzet próba + Cramér-V, valamint publikációs "Table 1"
#      csoport-összehasonlító táblázat készítése.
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
sor_valtozo <- "vegzettseg"          # Kereszttábla sorai
oszlop_valtozo <- "regio"            # Kereszttábla oszlopai / Table 1 csoportosító változó
suly_valtozo <- NULL                 # Opcionális súly oszlop (pl. "suly")

# Table 1 (összesített csoportösszehasonlító tábla) változói:
table1_valtozok <- c("eletkor", "jovedelem_ft", "vegzettseg")
mentes_fajlba <- TRUE

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(99)
  adat <- tibble::tibble(
    regio = sample(c("Budapest", "Dunántúl", "Alföld"), 180, replace = TRUE, prob = c(0.3, 0.35, 0.35)),
    vegzettseg = sample(c("Alapfokú", "Középfokú", "Felsőfokú"), 180, replace = TRUE, prob = c(0.2, 0.5, 0.3)),
    eletkor = round(rnorm(180, 42, 12)),
    jovedelem_ft = round(rlnorm(180, log(450000), 0.35))
  )
}

# === 3. KERESZTTÁBLA ÉS SZÁZALÉKOS MEGOSZLÁSOK ===
df_kt <- adat |>
  dplyr::filter(!is.na(.data[[sor_valtozo]]), !is.na(.data[[oszlop_valtozo]]))

if (!is.null(suly_valtozo) && suly_valtozo %in% names(df_kt)) {
  gyak_hosszu <- df_kt |>
    dplyr::group_by(.data[[sor_valtozo]], .data[[oszlop_valtozo]]) |>
    dplyr::summarise(n = sum(.data[[suly_valtozo]], na.rm = TRUE), .groups = "drop")
} else {
  gyak_hosszu <- df_kt |>
    dplyr::count(.data[[sor_valtozo]], .data[[oszlop_valtozo]], name = "n")
}

gyak_hosszu <- gyak_hosszu |>
  dplyr::group_by(.data[[sor_valtozo]]) |>
  dplyr::mutate(sor_pct = round(100 * n / sum(n), 1)) |>
  dplyr::group_by(.data[[oszlop_valtozo]]) |>
  dplyr::mutate(oszlop_pct = round(100 * n / sum(n), 1)) |>
  dplyr::ungroup() |>
  dplyr::mutate(teljes_pct = round(100 * n / sum(n), 1))

kereszttabla_db <- gyak_hosszu |>
  dplyr::select(dplyr::all_of(c(sor_valtozo, oszlop_valtozo, "n"))) |>
  tidyr::pivot_wider(names_from = dplyr::all_of(oszlop_valtozo), values_from = n, values_fill = 0)

kereszttabla_oszlop_pct <- gyak_hosszu |>
  dplyr::select(dplyr::all_of(c(sor_valtozo, oszlop_valtozo, "oszlop_pct"))) |>
  tidyr::pivot_wider(names_from = dplyr::all_of(oszlop_valtozo), values_from = oszlop_pct, values_fill = 0)

mat <- xtabs(
  stats::as.formula(paste0("n ~ `", sor_valtozo, "` + `", oszlop_valtozo, "`")),
  data = gyak_hosszu
)
chi_res <- suppressWarnings(stats::chisq.test(mat))
min_df <- min(nrow(mat) - 1, ncol(mat) - 1)
cramer_v <- sqrt(unname(chi_res$statistic) / (sum(mat) * max(min_df, 1)))

cat("\n================ KERESZTTÁBLA ================\n")
cat("Darabszámok:\n")
print(kereszttabla_db)
cat("\nOszlop százalékok (%):\n")
print(kereszttabla_oszlop_pct)
cat(sprintf("\nKhi-négyzet = %.2f, df = %d, p = %.4g | Cramér-V = %.3f\n",
            chi_res$statistic, chi_res$parameter, chi_res$p.value, cramer_v))

# === 4. PUBLIKÁCIÓS "TABLE 1" CSOPORT ÖSSZEHASONLÍTÓ TÁBLA ===
val_elok <- intersect(table1_valtozok, names(adat))
if (length(val_elok) > 0 && oszlop_valtozo %in% names(adat)) {
  if (requireNamespace("gtsummary", quietly = TRUE)) {
    table1 <- adat |>
      dplyr::select(dplyr::all_of(c(oszlop_valtozo, val_elok))) |>
      gtsummary::tbl_summary(
        by = dplyr::all_of(oszlop_valtozo),
        missing_text = "Hiányzó"
      ) |>
      gtsummary::add_p() |>
      gtsummary::add_overall(col_label = "**Összesen**")
    cat("\nTable 1 elkészült (`table1` objektum, RStudio Viewerben megtekinthető).\n")
  } else {
    message("Tipp: Telepítsd a `gtsummary` csomagot a még szebb Table 1 táblához.")
  }
}

if (mentes_fajlba && exists("mentes_tabla")) {
  mentes_tabla(kereszttabla_db, "kereszttabla_darabszam")
  mentes_tabla(kereszttabla_oszlop_pct, "kereszttabla_oszlop_szazalek")
}
