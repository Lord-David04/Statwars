# ==============================================================================
# 02_logisztikus_regresszio_es_roc.R
# Cél: Bináris célváltozó (0/1 vagy Igen/Nem) modellezése logisztikus regresszióval:
#      - Train/Test felosztás
#      - Odds Ratio (esélyhányados) + 95% CI + Forest Plot
#      - McFadden pszeudo-R²
#      - ROC-görbe, AUC, Youden-féle optimális küszöb, Konfúziós mátrix, F1-score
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

y_valtozo <- "foglalkoztatott"       # 0/1, TRUE/FALSE vagy 2 szintű faktor/szöveg
pozitiv_osztaly <- "1"               # Melyik érték jelenti a pozitív eseményt ("1", "Igen", stb.)
x_valtozok <- c("eletkor", "iskolazottsag_ev", "regio")
train_arany <- 0.75                  # 75% tanító, 25% teszt
veletlen_mag <- 42
mentes_fajlba <- TRUE

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(42)
  n <- 300
  eletkor <- sample(20:62, n, replace = TRUE)
  isk <- round(rnorm(n, 13, 2.5), 1)
  reg <- sample(c("Budapest", "Dunántúl", "Alföld"), n, replace = TRUE)
  lin_pred <- -4.2 + 0.04 * eletkor + 0.32 * isk + ifelse(reg == "Budapest", 0.7, ifelse(reg == "Dunántúl", 0.2, 0))
  p <- 1 / (1 + exp(-lin_pred))
  adat <- tibble::tibble(
    eletkor = eletkor,
    iskolazottsag_ev = isk,
    regio = factor(reg),
    foglalkoztatott = rbinom(n, 1, p)
  )
}

# === 3. ELŐKÉSZÍTÉS ÉS TRAIN / TEST FELOSZTÁS ===
df <- adat |>
  dplyr::select(dplyr::all_of(c(y_valtozo, x_valtozok))) |>
  tidyr::drop_na() |>
  dplyr::mutate(.cel_bin = as.integer(as.character(.data[[y_valtozo]]) == as.character(pozitiv_osztaly)))

set.seed(veletlen_mag)
train_idx <- sample(seq_len(nrow(df)), size = floor(train_arany * nrow(df)))
train_df <- df[train_idx, , drop = FALSE]
test_df  <- df[-train_idx, , drop = FALSE]

bt_fn <- function(x) paste0("`", gsub("`", "", x), "`")
fml <- stats::as.formula(paste(".cel_bin ~", paste(bt_fn(x_valtozok), collapse = " + ")))

logit_mod <- stats::glm(fml, data = train_df, family = stats::binomial(link = "logit"))
null_mod  <- stats::glm(.cel_bin ~ 1, data = train_df, family = stats::binomial(link = "logit"))
mcfadden_r2 <- 1 - as.numeric(stats::logLik(logit_mod) / stats::logLik(null_mod))

# === 4. ODDS RATIO ÉS FOREST PLOT ===
or_tabla <- broom::tidy(logit_mod, conf.int = TRUE, exponentiate = TRUE) |>
  dplyr::rename(odds_ratio = estimate, ci_also = conf.low, ci_felso = conf.high)

cat("\n================ LOGISZTIKUS REGRESSZIÓ ================\n")
cat(sprintf("Tanító minta: %d sor | Teszt minta: %d sor | McFadden pszeudo-R²: %.3f\n\n",
            nrow(train_df), nrow(test_df), mcfadden_r2))
print(or_tabla)

p_or <- or_tabla |>
  dplyr::filter(term != "(Intercept)") |>
  dplyr::mutate(
    szign = p.value < 0.05,
    term = stats::reorder(term, odds_ratio)
  ) |>
  ggplot2::ggplot(ggplot2::aes(x = odds_ratio, y = term, color = szign)) +
  ggplot2::geom_vline(xintercept = 1, linetype = "dashed", color = "#636363", linewidth = 0.8) +
  ggplot2::geom_errorbar(ggplot2::aes(xmin = ci_also, xmax = ci_felso), width = 0.2, linewidth = 0.9, orientation = "y") +
  ggplot2::geom_point(size = 3.2) +
  ggplot2::scale_x_log10() +
  ggplot2::scale_color_manual(
    values = c("TRUE" = "#003366", "FALSE" = "#9CA3AF"),
    labels = c("TRUE" = "Szignifikáns (p < 0,05)", "FALSE" = "Nem szignifikáns")
  ) +
  ggplot2::labs(
    title = paste0("Esélyhányadosok (Odds Ratio): ", y_valtozo, " = ", pozitiv_osztaly),
    subtitle = sprintf("McFadden pszeudo-R² = %.3f | Logaritmikus skála (1 = nincs hatás)", mcfadden_r2),
    x = "Odds Ratio (95% CI)", y = NULL, color = NULL,
    caption = "Forrás: Saját logisztikus regresszió"
  ) +
  (if (exists("theme_statwars")) theme_statwars(racs = "x") else ggplot2::theme_minimal())

print(p_or)

# === 5. TESZT ÉRTÉKELÉS: ROC, AUC ÉS KONFÚZIÓS MÁTRIX ===
test_prob <- stats::predict(logit_mod, newdata = test_df, type = "response")

kuszob <- 0.5
auc_ertek <- NA_real_

if (requireNamespace("pROC", quietly = TRUE)) {
  roc_obj <- pROC::roc(test_df$.cel_bin, test_prob, quiet = TRUE)
  auc_ertek <- as.numeric(pROC::auc(roc_obj))
  legjobb <- pROC::coords(roc_obj, "best", best.method = "youden", ret = c("threshold", "sensitivity", "specificity"))
  kuszob <- legjobb$threshold[1]

  roc_df <- tibble::tibble(
    fpr = 1 - roc_obj$specificities,
    tpr = roc_obj$sensitivities
  ) |> dplyr::arrange(fpr, tpr)

  p_roc <- ggplot2::ggplot(roc_df, ggplot2::aes(x = fpr, y = tpr)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#9CA3AF") +
    ggplot2::geom_line(color = "#003366", linewidth = 1.3) +
    ggplot2::annotate("text", x = 0.65, y = 0.25,
                      label = sprintf("AUC = %.3f\nOpt. küszöb = %.2f", auc_ertek, kuszob),
                      fontface = "bold", size = 4.5, color = "#003366") +
    ggplot2::labs(
      title = paste0("ROC-görbe a tesztmintán (", y_valtozo, ")"),
      subtitle = "Youden-index alapján optimalizált döntési küszöb",
      x = "Hamis pozitív ráta (1 - Specificitás)",
      y = "Valódi pozitív ráta (Szenzitivitás)",
      caption = "Forrás: Saját modellértékelés"
    ) +
    (if (exists("theme_statwars")) theme_statwars(racs = "both") else ggplot2::theme_minimal())

  print(p_roc)
  if (mentes_fajlba && exists("mentes_abra")) mentes_abra(p_roc, "logisztikus_roc_gorbe", meret = "negyzet")
}

pred_osztaly <- as.integer(test_prob >= kuszob)
tp <- sum(pred_osztaly == 1 & test_df$.cel_bin == 1)
tn <- sum(pred_osztaly == 0 & test_df$.cel_bin == 0)
fp <- sum(pred_osztaly == 1 & test_df$.cel_bin == 0)
fn <- sum(pred_osztaly == 0 & test_df$.cel_bin == 1)

acc  <- (tp + tn) / max(tp + tn + fp + fn, 1)
sens <- tp / max(tp + fn, 1)
spec <- tn / max(tn + fp, 1)
prec <- tp / max(tp + fp, 1)
f1   <- if ((prec + sens) > 0) 2 * prec * sens / (prec + sens) else 0

metrikak <- tibble::tibble(
  metrika = c("AUC", "Optimális küszöb", "Pontosság (Accuracy)", "Szenzitivitás (Recall)", "Specificitás", "Precizitás", "F1-score"),
  ertek = round(c(auc_ertek, kuszob, acc, sens, spec, prec, f1), 3)
)

cat("\n--- Konfúziós mátrix (teszt minta) ---\n")
print(table(Valodi = test_df$.cel_bin, Becsult = pred_osztaly))
cat("\n--- Teszt metrikák ---\n")
print(metrikak)

if (mentes_fajlba && exists("mentes_abra")) mentes_abra(p_or, "logisztikus_odds_ratio", meret = "teljes_dia")
if (mentes_fajlba && exists("mentes_tabla")) {
  mentes_tabla(or_tabla, "logisztikus_odds_ratio")
  mentes_tabla(metrikak, "logisztikus_metrikak")
}
