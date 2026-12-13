# ==============================================================================
# 01_ket_es_tobbcsoport_tesztek.R
# Cél: 2 vagy 3+ csoport összehasonlításának teljes automatizálása:
#      - Normalitás (Shapiro-Wilk) és szórás-homogenitás (Levene) ellenőrzése
#      - 2 csoportnál: Welch t-próba, Student t-próba, Wilcoxon/Mann-Whitney + hatásméret
#      - 3+ csoportnál: ANOVA + Tukey HSD, Welch ANOVA, Kruskal-Wallis + poszt-hoc + eta²
#      - Publikációs boxplot p-értékkel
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
y_valtozo <- "jovedelem_ft"          # Numerikus célváltozó
csoport_valtozo <- "regio"           # Kategorikus csoportváltozó (2 vagy több szint)
paros_e <- FALSE                     # TRUE csak pontosan 2 párosított csoportnál (pl. előtte-utána)
mentes_fajlba <- TRUE

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(2026)
  adat <- tibble::tibble(
    regio = factor(rep(c("Budapest", "Dunántúl", "Alföld"), each = 35)),
    jovedelem_ft = c(
      rnorm(35, 590000, 85000),
      rnorm(35, 475000, 70000),
      rnorm(35, 420000, 65000)
    )
  )
}

df <- adat |>
  dplyr::select(dplyr::all_of(c(y_valtozo, csoport_valtozo))) |>
  tidyr::drop_na() |>
  dplyr::mutate("{csoport_valtozo}" := as.factor(.data[[csoport_valtozo]]))

csoportok <- levels(df[[csoport_valtozo]])
k <- length(csoportok)
if (k < 2) stop("Legalább 2 nem üres csoport szükséges az összehasonlításhoz!")

bt_y <- paste0("`", y_valtozo, "`")
bt_g <- paste0("`", csoport_valtozo, "`")
fml <- stats::as.formula(paste(bt_y, "~", bt_g))

# === 3. FELTÉTELEK ELLENŐRZÉSE ===
cat("\n================ CSOPORT-ÖSSZEHASONLÍTÓ TESZTEK ================\n")
cat("Változó:", y_valtozo, "| Csoport:", csoport_valtozo, "(", k, "szint )\n\n")

normalitas_tabla <- df |>
  dplyr::group_by(.data[[csoport_valtozo]]) |>
  dplyr::summarise(
    n = dplyr::n(),
    atlag = round(mean(.data[[y_valtozo]]), 2),
    sd = round(sd(.data[[y_valtozo]]), 2),
    median = round(median(.data[[y_valtozo]]), 2),
    iqr = round(IQR(.data[[y_valtozo]]), 2),
    shapiro_p = if (dplyr::n() >= 3 && dplyr::n() <= 5000) {
      tryCatch(stats::shapiro.test(.data[[y_valtozo]])$p.value, error = function(e) NA_real_)
    } else NA_real_,
    .groups = "drop"
  )
print(normalitas_tabla)

levene_p <- if (requireNamespace("car", quietly = TRUE)) {
  tryCatch(car::leveneTest(fml, data = df)[1, "Pr(>F)"], error = function(e) NA_real_)
} else NA_real_

minden_normalis <- all(normalitas_tabla$shapiro_p > 0.05, na.rm = TRUE)
homogen_szoras <- is.na(levene_p) || levene_p > 0.05

cat("\n--- Feltétel-diagnosztika ---\n")
cat("Levene-féle szóráshomogenitás p-érték:", ifelse(is.na(levene_p), "N/A", sprintf("%.4f", levene_p)), "\n")
if (minden_normalis && homogen_szoras) {
  cat("AJÁNLÁS: A normalitás és szóráshomogenitás teljesül -> Parametrikus próba (t-próba / ANOVA).\n")
} else if (minden_normalis && !homogen_szoras) {
  cat("AJÁNLÁS: Normalitás teljesül, de a szórások eltérnek -> Welch t-próba / Welch ANOVA.\n")
} else {
  cat("AJÁNLÁS: Legalább egy csoport nem normális eloszlású (p < 0,05) -> Nem-parametrikus próba (Wilcoxon / Kruskal-Wallis) ajánlott!\n")
}

# === 4. PRÓBÁK FUTTATÁSA ===
fo_p_ertek <- NA_real_
fo_felirat <- ""
poszt_hoc <- NULL

if (k == 2) {
  g1 <- df[[y_valtozo]][df[[csoport_valtozo]] == csoportok[1]]
  g2 <- df[[y_valtozo]][df[[csoport_valtozo]] == csoportok[2]]

  welch_t <- stats::t.test(g1, g2, paired = paros_e, var.equal = FALSE)
  stud_t  <- stats::t.test(g1, g2, paired = paros_e, var.equal = TRUE)
  wilc    <- stats::wilcox.test(g1, g2, paired = paros_e, exact = FALSE)

  sd_pooled <- sqrt(((length(g1) - 1) * var(g1) + (length(g2) - 1) * var(g2)) / (length(g1) + length(g2) - 2))
  cohen_d <- (mean(g1) - mean(g2)) / sd_pooled

  teszt_osszegzo <- tibble::tibble(
    proba = c("Welch t-próba", "Student t-próba", "Wilcoxon / Mann-Whitney"),
    statisztika = round(c(welch_t$statistic, stud_t$statistic, wilc$statistic), 3),
    p_ertek = c(welch_t$p.value, stud_t$p.value, wilc$p.value),
    hatasmeret = c(paste0("Cohen d = ", round(cohen_d, 3)), paste0("Cohen d = ", round(cohen_d, 3)), "-")
  )
  print(teszt_osszegzo)

  fo_p_ertek <- if (minden_normalis) welch_t$p.value else wilc$p.value
  fo_felirat <- paste0(
    ifelse(minden_normalis, "Welch t-próba", "Mann-Whitney U"),
    " p = ", format.pval(fo_p_ertek, digits = 3, eps = 0.001),
    " | Cohen d = ", round(cohen_d, 2)
  )
} else {
  aov_mod <- stats::aov(fml, data = df)
  aov_sum <- summary(aov_mod)[[1]]
  welch_aov <- stats::oneway.test(fml, data = df, var.equal = FALSE)
  krusk <- stats::kruskal.test(fml, data = df)

  ss_between <- aov_sum[1, "Sum Sq"]
  ss_total <- sum(aov_sum[, "Sum Sq"])
  eta_sq <- ss_between / ss_total
  eps_sq <- (unname(krusk$statistic) - k + 1) / (nrow(df) - k)

  teszt_osszegzo <- tibble::tibble(
    proba = c("Klasszikus ANOVA", "Welch ANOVA", "Kruskal-Wallis"),
    statisztika = round(c(aov_sum[1, "F value"], welch_aov$statistic, krusk$statistic), 3),
    p_ertek = c(aov_sum[1, "Pr(>F)"], welch_aov$p.value, krusk$p.value),
    hatasmeret = c(paste0("Eta² = ", round(eta_sq, 3)), "-", paste0("Epsilon² = ", round(eps_sq, 3)))
  )
  print(teszt_osszegzo)

  cat("\n--- Poszt-hoc páronkénti összehasonlítás ---\n")
  if (minden_normalis && homogen_szoras) {
    poszt_hoc <- broom::tidy(stats::TukeyHSD(aov_mod))
  } else {
    pw <- stats::pairwise.wilcox.test(df[[y_valtozo]], df[[csoport_valtozo]], p.adjust.method = "BH")
    poszt_hoc <- as.data.frame(as.table(pw$p.value)) |>
      tidyr::drop_na() |>
      dplyr::rename(csoport_1 = Var1, csoport_2 = Var2, korrigalt_p = Freq)
  }
  print(poszt_hoc)

  fo_p_ertek <- if (minden_normalis) welch_aov$p.value else krusk$p.value
  fo_felirat <- paste0(
    ifelse(minden_normalis, "Welch ANOVA", "Kruskal-Wallis"),
    " p = ", format.pval(fo_p_ertek, digits = 3, eps = 0.001)
  )
}

# === 5. ÖSSZEHASONLÍTÓ ÁBRA ===
p_csop <- ggplot2::ggplot(df, ggplot2::aes(x = .data[[csoport_valtozo]], y = .data[[y_valtozo]], fill = .data[[csoport_valtozo]])) +
  ggplot2::geom_boxplot(alpha = 0.78, outlier.alpha = 0.5, width = 0.55) +
  ggplot2::stat_summary(fun = mean, geom = "point", shape = 18, size = 3.5, color = "white") +
  (if (exists("scale_fill_statwars")) scale_fill_statwars(guide = "none") else ggplot2::scale_fill_brewer(palette = "Set2", guide = "none")) +
  ggplot2::labs(
    title = paste0(y_valtozo, " összehasonlítása (", csoport_valtozo, ")"),
    subtitle = fo_felirat,
    x = csoport_valtozo,
    y = y_valtozo,
    caption = "Megjegyzés: A fehér rombusz a csoportátlagot jelöli."
  ) +
  (if (exists("theme_statwars")) theme_statwars() else ggplot2::theme_minimal())

print(p_csop)
if (mentes_fajlba && exists("mentes_abra")) mentes_abra(p_csop, "csoport_osszehasonlitas", meret = "teljes_dia")
if (mentes_fajlba && exists("mentes_tabla")) {
  mentes_tabla(teszt_osszegzo, "hipotezisvizsgalat_eredmeny")
  if (!is.null(poszt_hoc)) mentes_tabla(poszt_hoc, "poszt_hoc_eredmeny")
}
