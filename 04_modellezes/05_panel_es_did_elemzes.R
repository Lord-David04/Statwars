# ==============================================================================
# 05_panel_es_did_elemzes.R
# Cél: Területi vagy vállalati paneladatok (több év × több egység) elemzése:
#      A) Panelregresszió (plm): Pooled OLS, Fix hatású (FE), Véletlen hatású (RE),
#         F-teszt, Hausman-teszt, és egység-szinten klaszterezett robusztus SE!
#      B) Difference-in-Differences (DiD): beavatkozás / sokk hatásvizsgálat +
#         párhuzamos trendek ábrája.
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
adat <- NULL

egyseg_oszlop <- "varmegye"          # Panel egység (pl. vármegye, cég_id)
ido_oszlop <- "ev"                   # Idődimenzió (pl. év)
y_valtozo <- "ber_ezer_ft"
x_valtozok <- c("beruhazas_mrd", "diplomas_pct")

# Panel modell opciók:
fix_hatas_tipus <- "individual"      # "individual" (csak egység FE) vagy "twoways" (egység + év FE)

# DiD (Difference-in-Differences) opciók (állítsd FALSE-ra ha nem kell):
futtass_did_et <- TRUE
kezelt_oszlop <- "kezelt_regio"      # 0/1: kapott-e támogatást / beavatkozást
utana_oszlop <- "utana_idoszak"      # 0/1: a beavatkozás utáni időszak-e
beavatkozas_ev <- 2021               # Függőleges vonalhoz a DiD ábrán

mentes_fajlba <- TRUE

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(101)
  egys <- paste0("Megye_", sprintf("%02d", 1:16))
  evek <- 2018:2024
  megye_fe <- rnorm(16, 0, 45)
  kezelt_vec <- rep(c(1, 0), each = 8)

  adat <- tidyr::expand_grid(varmegye = egys, ev = evek) |>
    dplyr::mutate(
      idx = match(varmegye, egys),
      kezelt_regio = kezelt_vec[idx],
      utana_idoszak = as.integer(ev >= beavatkozas_ev),
      beruhazas_mrd = round(runif(dplyr::n(), 15, 80) + 10 * kezelt_regio, 1),
      diplomas_pct = round(18 + 0.6 * (ev - 2018) + rnorm(dplyr::n(), 0, 1.2), 1),
      ber_ezer_ft = round(
        320 + megye_fe[idx] + 18 * (ev - 2018) + 1.4 * beruhazas_mrd + 3.5 * diplomas_pct +
          38 * (kezelt_regio * utana_idoszak) + rnorm(dplyr::n(), 0, 12),
        1
      )
    ) |>
    dplyr::select(-idx)
}

bt_fn <- function(x) paste0("`", gsub("`", "", x), "`")
fml_panel <- stats::as.formula(paste(bt_fn(y_valtozo), "~", paste(bt_fn(x_valtozok), collapse = " + ")))

# === 3A. PANELREGRESSZIÓ (PLM) ===
if (requireNamespace("plm", quietly = TRUE)) {
  pdata <- plm::pdata.frame(adat, index = c(egyseg_oszlop, ido_oszlop))

  mod_pool <- plm::plm(fml_panel, data = pdata, model = "pooling")
  mod_fe   <- plm::plm(fml_panel, data = pdata, model = "within", effect = fix_hatas_tipus)
  mod_re   <- tryCatch(plm::plm(fml_panel, data = pdata, model = "random"), error = function(e) NULL)

  cat("\n================ PANELREGRESSZIÓ ================\n")
  f_teszt <- plm::pFtest(mod_fe, mod_pool)
  cat(sprintf("F-teszt (FE vs. Pooled OLS): F = %.2f, p = %.4g %s\n",
              f_teszt$statistic, f_teszt$p.value,
              ifelse(f_teszt$p.value < 0.05, "-> Van szignifikáns egyedi fix hatás (FE jobb, mint Pooled)!", "")))

  if (!is.null(mod_re)) {
    hausman <- tryCatch(plm::phtest(mod_fe, mod_re), error = function(e) NULL)
    if (!is.null(hausman)) {
      cat(sprintf("Hausman-teszt (FE vs. RE): chi2 = %.2f, p = %.4g %s\n",
                  hausman$statistic, hausman$p.value,
                  ifelse(hausman$p.value < 0.05, "-> p < 0,05: Fix hatású (FE) modell ajánlott!", "-> p >= 0,05: Véletlen hatású (RE) konzisztens.")))
    }
  }

  cat("\n--- Fix hatású (FE) modell klaszterezett robusztus SE-vel ---\n")
  if (requireNamespace("lmtest", quietly = TRUE)) {
    fe_rob <- lmtest::coeftest(mod_fe, vcov. = plm::vcovHC(mod_fe, type = "HC1", cluster = "group"))
    print(fe_rob)
    fe_tabla <- broom::tidy(fe_rob)
  } else {
    print(summary(mod_fe))
    fe_tabla <- broom::tidy(mod_fe)
  }

  if (mentes_fajlba && exists("mentes_tabla")) mentes_tabla(fe_tabla, "panel_fe_eredmenyek")
} else {
  message("A panelregresszióhoz telepítsd a `plm` csomagot!")
}

# === 3B. DIFFERENCE-IN-DIFFERENCES (DiD) ===
if (futtass_did_et && all(c(kezelt_oszlop, utana_oszlop) %in% names(adat))) {
  did_fml <- stats::as.formula(paste(
    bt_fn(y_valtozo), "~", bt_fn(kezelt_oszlop), "*", bt_fn(utana_oszlop),
    if (length(x_valtozok) > 0) paste("+", paste(bt_fn(x_valtozok), collapse = " + ")) else ""
  ))
  mod_did <- stats::lm(did_fml, data = adat)

  cat("\n================ DIFFERENCE-IN-DIFFERENCES (DiD) ================\n")
  if (requireNamespace("sandwich", quietly = TRUE) && requireNamespace("lmtest", quietly = TRUE)) {
    vcov_cl <- sandwich::vcovCL(mod_did, cluster = adat[[egyseg_oszlop]])
    did_res <- lmtest::coeftest(mod_did, vcov. = vcov_cl)
    print(did_res)
    did_tabla <- broom::tidy(did_res, conf.int = TRUE)
  } else {
    print(summary(mod_did))
    did_tabla <- broom::tidy(mod_did, conf.int = TRUE)
  }

  # Párhuzamos trendek ábrája
  trend_df <- adat |>
    dplyr::group_by(.data[[ido_oszlop]], .data[[kezelt_oszlop]]) |>
    dplyr::summarise(atlag = mean(.data[[y_valtozo]], na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(csoport = ifelse(.data[[kezelt_oszlop]] == 1, "Kezelt csoport", "Kontroll csoport"))

  p_did <- ggplot2::ggplot(trend_df, ggplot2::aes(x = .data[[ido_oszlop]], y = atlag, color = csoport)) +
    ggplot2::geom_vline(xintercept = beavatkozas_ev - 0.5, linetype = "dashed", color = "#636363", linewidth = 0.9) +
    ggplot2::geom_line(linewidth = 1.2) +
    ggplot2::geom_point(size = 3) +
    ggplot2::scale_color_manual(values = c("Kezelt csoport" = "#D95F02", "Kontroll csoport" = "#003366")) +
    ggplot2::labs(
      title = paste0("Difference-in-Differences: Párhuzamos trendek (", y_valtozo, ")"),
      subtitle = paste0("Szaggatott vonal: beavatkozás kezdete (", beavatkozas_ev, ")"),
      x = ido_oszlop, y = paste0("Átlagos ", y_valtozo), color = NULL,
      caption = "Forrás: Saját hatásvizsgálat"
    ) +
    (if (exists("theme_statwars")) theme_statwars() else ggplot2::theme_minimal())

  print(p_did)
  if (mentes_fajlba && exists("mentes_abra")) mentes_abra(p_did, "did_parhuzamos_trendek", meret = "teljes_dia")
  if (mentes_fajlba && exists("mentes_tabla")) mentes_tabla(did_tabla, "did_eredmenyek")
}
