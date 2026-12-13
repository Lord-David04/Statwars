# ==============================================================================
# 01_linearis_regresszio_es_diagnosztika.R
# Cél: Többváltozós lineáris regresszió (OLS) teljes csomagja:
#      - Több beágyazott modell összehasonlítása
#      - Robusztus (HC3) standard hibák (sandwich + lmtest)
#      - Standardizált béta együtthatók, VIF (multikollinearitás), Breusch-Pagan
#      - 4-paneles diagnosztikai ábra + Együttható Forest Plot + Excel/Word tábla
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
  library(patchwork)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
adat <- NULL

y_valtozo <- "ber_ft"
# Beágyazott modellek magyarázó változói (akár több modellt is megadhatsz):
modell_specifikaciok <- list(
  "Modell 1 (Alap)"   = c("tapasztalat_ev", "vegzettseg_ev"),
  "Modell 2 (Bővített)" = c("tapasztalat_ev", "vegzettseg_ev", "regio", "vallalat_meret")
)

robusztus_se_hasznalata <- TRUE      # TRUE = HC3 heteroszkedaszticitás-robusztus SE
mentes_fajlba <- TRUE

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(2026)
  n <- 160
  adat <- tibble::tibble(
    tapasztalat_ev = round(runif(n, 1, 25), 1),
    vegzettseg_ev = round(rnorm(n, 13.5, 2.2), 1),
    regio = factor(sample(c("Budapest", "Dunántúl", "Alföld"), n, replace = TRUE)),
    vallalat_meret = factor(sample(c("KKV", "Nagyvállalat"), n, replace = TRUE, prob = c(0.65, 0.35)))
  ) |>
    dplyr::mutate(
      ber_ft = round(
        180000 + 8500 * tapasztalat_ev + 24000 * vegzettseg_ev +
          ifelse(regio == "Budapest", 95000, ifelse(regio == "Dunántúl", 25000, 0)) +
          ifelse(vallalat_meret == "Nagyvállalat", 65000, 0) +
          rnorm(n, 0, 55000)
      )
    )
}

# === 3. MODELLEK ILLESZTÉSE ===
bt_fn <- function(x) paste0("`", gsub("`", "", x), "`")

illesztett_modellek <- purrr::imap(modell_specifikaciok, function(x_vars, nev) {
  kell_vars <- unique(c(y_valtozo, x_vars))
  df_mod <- adat |>
    dplyr::select(dplyr::all_of(kell_vars)) |>
    tidyr::drop_na()
  fml <- stats::as.formula(paste(bt_fn(y_valtozo), "~", paste(bt_fn(x_vars), collapse = " + ")))
  stats::lm(fml, data = df_mod)
})

fo_nev <- tail(names(illesztett_modellek), 1)
fo_modell <- illesztett_modellek[[fo_nev]]
fo_adat <- fo_modell$model

# === 4. ROBUSZTUS SE, VIF ÉS DIAGNOSZTIKAI TESZTEK ===
cat("\n================ LINEÁRIS REGRESSZIÓ (", fo_nev, ") ================\n", sep = "")
print(summary(fo_modell))

if (robusztus_se_hasznalata &&
    requireNamespace("sandwich", quietly = TRUE) &&
    requireNamespace("lmtest", quietly = TRUE)) {
  hc3_vcov <- sandwich::vcovHC(fo_modell, type = "HC3")
  rob_teszt <- lmtest::coeftest(fo_modell, vcov. = hc3_vcov)
  cat("\n--- HC3 Robusztus standard hibák ---\n")
  print(rob_teszt)
  egyutthato_tabla <- broom::tidy(rob_teszt, conf.int = TRUE)
} else {
  egyutthato_tabla <- broom::tidy(fo_modell, conf.int = TRUE)
}

# Standardizált béták numerikus változókra (tájékoztató jelleggel)
if (requireNamespace("car", quietly = TRUE) && length(modell_specifikaciok[[fo_nev]]) >= 2) {
  cat("\n--- VIF (Multikollinearitás ellenőrzés; > 5 problémás) ---\n")
  vif_res <- tryCatch(car::vif(fo_modell), error = function(e) NULL)
  if (!is.null(vif_res)) print(vif_res)
}

if (requireNamespace("lmtest", quietly = TRUE)) {
  bp <- lmtest::bptest(fo_modell)
  cat(sprintf("\nBreusch-Pagan heteroszkedaszticitás teszt: BP = %.2f, p = %.4g %s\n",
              bp$statistic, bp$p.value,
              ifelse(bp$p.value < 0.05, "(Heteroszkedaszticitás van -> HC3 ajánlott!)", "(Homoszkedasztikus)")))
}

rez <- stats::residuals(fo_modell)
if (length(rez) >= 3 && length(rez) <= 5000) {
  sw <- stats::shapiro.test(rez)
  cat(sprintf("Reziduum normalitás (Shapiro-Wilk): W = %.3f, p = %.4g\n", sw$statistic, sw$p.value))
}

# === 5. DIAGNOSZTIKAI 4-PANELES ÁBRA ===
diag_df <- broom::augment(fo_modell) |>
  dplyr::mutate(.sor = dplyr::row_number(), .sqrt_abs_std_res = sqrt(abs(.std.resid)))

tema_alap <- if (exists("theme_statwars")) theme_statwars(alap_betumeret = 10, racs = "both") else ggplot2::theme_minimal()

p1 <- ggplot2::ggplot(diag_df, ggplot2::aes(x = .fitted, y = .resid)) +
  ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#D95F02") +
  ggplot2::geom_point(alpha = 0.65, color = "#003366") +
  ggplot2::geom_smooth(se = FALSE, color = "#008080", linewidth = 0.8, method = "loess", formula = y ~ x) +
  ggplot2::labs(title = "Reziduumok vs. Becslés", x = "Becsült érték", y = "Reziduum") + tema_alap

p2 <- ggplot2::ggplot(diag_df, ggplot2::aes(sample = .std.resid)) +
  ggplot2::stat_qq(alpha = 0.65, color = "#003366") +
  ggplot2::stat_qq_line(color = "#D95F02", linewidth = 0.8) +
  ggplot2::labs(title = "Normál Q-Q ábra", x = "Elméleti kvantilis", y = "Std. reziduum") + tema_alap

p3 <- ggplot2::ggplot(diag_df, ggplot2::aes(x = .fitted, y = .sqrt_abs_std_res)) +
  ggplot2::geom_point(alpha = 0.65, color = "#003366") +
  ggplot2::geom_smooth(se = FALSE, color = "#008080", linewidth = 0.8, method = "loess", formula = y ~ x) +
  ggplot2::labs(title = "Scale-Location", x = "Becsült érték", y = "sqrt(|Std. rez.|)") + tema_alap

p4 <- ggplot2::ggplot(diag_df, ggplot2::aes(x = .sor, y = .cooksd)) +
  ggplot2::geom_col(fill = "#003366", width = 0.6) +
  ggplot2::geom_hline(yintercept = 4 / nrow(diag_df), linetype = "dashed", color = "#D95F02") +
  ggplot2::labs(title = "Cook-távolság (Befolyásos pontok)", x = "Megfigyelés", y = "Cook-D") + tema_alap

p_diag <- (p1 + p2) / (p3 + p4) +
  patchwork::plot_annotation(title = paste0("Regresszió diagnosztika: ", fo_nev))

print(p_diag)

# === 6. EGYÜTTHATÓ FOREST PLOT ===
forest_df <- egyutthato_tabla |>
  dplyr::filter(term != "(Intercept)") |>
  dplyr::mutate(
    szign = p.value < 0.05,
    irany = dplyr::case_when(
      !szign ~ "Nem szignifikáns",
      estimate > 0 ~ "Pozitív (p < 0,05)",
      TRUE ~ "Negatív (p < 0,05)"
    ),
    term = stats::reorder(term, estimate)
  )

p_forest <- ggplot2::ggplot(forest_df, ggplot2::aes(x = estimate, y = term, color = irany)) +
  ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#636363", linewidth = 0.8) +
  ggplot2::geom_errorbar(ggplot2::aes(xmin = conf.low, xmax = conf.high), width = 0.2, linewidth = 0.9, orientation = "y") +
  ggplot2::geom_point(size = 3.2) +
  ggplot2::scale_color_manual(values = c(
    "Pozitív (p < 0,05)" = "#003366",
    "Negatív (p < 0,05)" = "#D95F02",
    "Nem szignifikáns" = "#9CA3AF"
  )) +
  ggplot2::labs(
    title = paste0("Regressziós együtthatók (95%-os konfidencia-intervallum)"),
    subtitle = paste0("Célváltozó: ", y_valtozo, " | Modell: ", fo_nev),
    x = "Becsült hatás", y = NULL, color = NULL,
    caption = "Forrás: Saját OLS becslés"
  ) +
  (if (exists("theme_statwars")) theme_statwars(racs = "x") else ggplot2::theme_minimal())

print(p_forest)

# === 7. MENTÉS ===
if (mentes_fajlba && exists("mentes_abra")) {
  mentes_abra(p_diag, "regresszio_diagnosztika", meret = "teljes_dia")
  mentes_abra(p_forest, "regresszio_forest_plot", meret = "teljes_dia")
}
if (mentes_fajlba && exists("mentes_tabla")) {
  mentes_tabla(egyutthato_tabla, "regresszio_egyutthatok")
}
if (mentes_fajlba && requireNamespace("modelsummary", quietly = TRUE)) {
  if (!dir.exists("output/tablak")) dir.create("output/tablak", recursive = TRUE, showWarnings = FALSE)
  vcov_arg <- if (robusztus_se_hasznalata) "HC3" else "classical"
  tryCatch({
    modelsummary::modelsummary(
      illesztett_modellek,
      vcov = vcov_arg,
      stars = TRUE,
      gof_omit = "IC|Log|F",
      output = "output/tablak/regresszio_osszehasonlitas.docx"
    )
    message("Regressziós összehasonlító Word tábla mentve: output/tablak/regresszio_osszehasonlitas.docx")
  }, error = function(e) message("Word tábla mentés kihagyva: ", conditionMessage(e)))
}
