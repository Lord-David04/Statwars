# ==============================================================================
# 02_korrelacio_es_kategorikus_tesztek.R
# Cél: A) Numerikus változók korrelációs mátrixa (Pearson / Spearman),
#         szignifikancia-csillagokkal ellátott alsó háromszög hőtérkép,
#         top-N legerősebb korrelációs pár listázása.
#      B) Kategorikus kapcsolat: Khi-négyzet / Fisher-teszt, Cramér-V,
#         és standardizált reziduum hőtérkép.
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

# --- A) Korreláció beállítások ---
korr_valtozok <- c("jovedelem_ft", "iskolazottsag_ev", "munkanélk_pct", "eletkor", "megtakaritas_ft") # NULL = minden numerikus
korr_modszer <- "pearson"            # "pearson" vagy "spearman"
top_n_par <- 10

# --- B) Kategorikus kapcsolat beállítások ---
kat_1 <- "regio"
kat_2 <- "vegzettseg"

mentes_fajlba <- TRUE

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(77)
  n <- 120
  isk <- rnorm(n, 13, 2.5)
  adat <- tibble::tibble(
    jovedelem_ft = round(180000 + 28000 * isk + rnorm(n, 0, 60000)),
    iskolazottsag_ev = round(isk, 1),
    munkanélk_pct = round(pmax(1, 11 - 0.55 * isk + rnorm(n, 0, 1.8)), 1),
    eletkor = sample(22:64, n, replace = TRUE),
    megtakaritas_ft = round(pmax(0, 0.4 * (180000 + 28000 * isk) + rnorm(n, 0, 90000))),
    regio = sample(c("Budapest", "Dunántúl", "Alföld"), n, replace = TRUE),
    vegzettseg = dplyr::case_when(
      isk >= 15 ~ "Felsőfokú",
      isk >= 11.5 ~ "Középfokú",
      TRUE ~ "Alapfokú"
    )
  )
}

# === 3A. KORRELÁCIÓS ELEMZÉS ÉS HŐTÉRKÉP ===
if (is.null(korr_valtozok)) {
  korr_valtozok <- names(adat)[purrr::map_lgl(adat, is.numeric)]
}
korr_valtozok <- intersect(korr_valtozok, names(adat))

if (length(korr_valtozok) >= 2) {
  df_k <- adat[, korr_valtozok, drop = FALSE]
  m <- length(korr_valtozok)
  r_mat <- stats::cor(df_k, use = "pairwise.complete.obs", method = korr_modszer)
  p_mat <- matrix(NA_real_, nrow = m, ncol = m, dimnames = list(korr_valtozok, korr_valtozok))

  for (i in seq_len(m)) {
    for (j in seq_len(m)) {
      if (i != j) {
        tst <- suppressWarnings(stats::cor.test(df_k[[i]], df_k[[j]], method = korr_modszer))
        p_mat[i, j] <- tst$p.value
      }
    }
  }

  # Páronkénti lista (felső háromszög nélkül duplikáció)
  parok <- tidyr::expand_grid(i = seq_len(m), j = seq_len(m)) |>
    dplyr::filter(i < j) |>
    dplyr::mutate(
      valtozo_1 = korr_valtozok[i],
      valtozo_2 = korr_valtozok[j],
      r = purrr::map2_dbl(i, j, ~ r_mat[.x, .y]),
      p_ertek = purrr::map2_dbl(i, j, ~ p_mat[.x, .y]),
      csillag = dplyr::case_when(
        p_ertek < 0.001 ~ "***",
        p_ertek < 0.01  ~ "**",
        p_ertek < 0.05  ~ "*",
        TRUE ~ ""
      )
    ) |>
    dplyr::select(valtozo_1, valtozo_2, r, p_ertek, csillag) |>
    dplyr::arrange(dplyr::desc(abs(r)))

  cat("\n================ TOP KORRELÁCIÓS PÁROK (", toupper(korr_modszer), ") ================\n", sep = "")
  print(head(parok, top_n_par))

  # Alsó háromszög előkészítése hőtérképhez
  korr_long <- tidyr::expand_grid(i = seq_len(m), j = seq_len(m)) |>
    dplyr::filter(i >= j) |>
    dplyr::mutate(
      v1 = factor(korr_valtozok[i], levels = korr_valtozok),
      v2 = factor(korr_valtozok[j], levels = rev(korr_valtozok)),
      r = purrr::map2_dbl(i, j, ~ r_mat[.x, .y]),
      p = purrr::map2_dbl(i, j, ~ p_mat[.x, .y]),
      csillag = dplyr::case_when(
        i == j ~ "",
        p < 0.001 ~ "***",
        p < 0.01  ~ "**",
        p < 0.05  ~ "*",
        TRUE ~ ""
      ),
      cimke = paste0(sprintf("%.2f", r), csillag)
    )

  p_korr <- ggplot2::ggplot(korr_long, ggplot2::aes(x = v1, y = v2, fill = r)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.8) +
    ggplot2::geom_text(ggplot2::aes(label = cimke), size = 3.8, fontface = "bold", color = "#111827") +
    ggplot2::scale_fill_gradient2(
      low = "#B2182B", mid = "#F7F7F7", high = "#003366",
      midpoint = 0, limits = c(-1, 1), name = "Korreláció"
    ) +
    ggplot2::labs(
      title = paste0("Korrelációs hőtérkép (", stringr::str_to_title(korr_modszer), ")"),
      subtitle = "Szignifikancia: * p < 0,05 | ** p < 0,01 | *** p < 0,001",
      x = NULL, y = NULL,
      caption = "Forrás: Saját számítás"
    ) +
    (if (exists("theme_statwars")) theme_statwars(racs = "none") else ggplot2::theme_minimal()) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))

  print(p_korr)
  if (mentes_fajlba && exists("mentes_abra")) mentes_abra(p_korr, "korrelacio_hoterkep", meret = "negyzet")
  if (mentes_fajlba && exists("mentes_tabla")) mentes_tabla(parok, "korrelacio_parok")
}

# === 3B. KATEGORIKUS KAPCSOLAT ÉS STANDARDIZÁLT REZIDUUMOK ===
if (!is.null(kat_1) && !is.null(kat_2) && all(c(kat_1, kat_2) %in% names(adat))) {
  tab <- table(adat[[kat_1]], adat[[kat_2]])
  chi <- suppressWarnings(stats::chisq.test(tab))
  alacsony_vart <- sum(chi$expected < 5)
  fisher_p <- if (alacsony_vart > 0) {
    stats::fisher.test(tab, simulate.p.value = TRUE, B = 5000)$p.value
  } else NA_real_

  min_dim <- min(nrow(tab) - 1, ncol(tab) - 1)
  cramer_v <- sqrt(unname(chi$statistic) / (sum(tab) * max(min_dim, 1)))
  jelzes <- dplyr::case_when(cramer_v < 0.1 ~ "elhanyagolható", cramer_v < 0.3 ~ "gyenge/közepes", TRUE ~ "erős")

  cat("\n================ KATEGORIKUS KAPCSOLAT ================\n")
  cat(sprintf("Khi-négyzet = %.2f (df = %d), p = %.4g | Cramér-V = %.3f (%s)\n",
              chi$statistic, chi$parameter, chi$p.value, cramer_v, jelzes))
  if (alacsony_vart > 0) {
    cat("FIGYELEM:", alacsony_vart, "cellában a várt gyakoriság < 5. Fisher szimulált p =", sprintf("%.4g", fisher_p), "\n")
  }

  rez_df <- as.data.frame(as.table(chi$stdres)) |>
    dplyr::rename(sor = Var1, oszlop = Var2, std_reziduum = Freq) |>
    dplyr::mutate(db = as.numeric(as.table(tab)))

  p_kat <- ggplot2::ggplot(rez_df, ggplot2::aes(x = oszlop, y = sor, fill = std_reziduum)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.8) +
    ggplot2::geom_text(
      ggplot2::aes(label = paste0(db, "\n(z=", sprintf("%+.1f", std_reziduum), ")")),
      size = 3.5, fontface = "bold"
    ) +
    ggplot2::scale_fill_gradient2(
      low = "#B2182B", mid = "#F7F7F7", high = "#003366",
      midpoint = 0, name = "Std. reziduum (z)"
    ) +
    ggplot2::labs(
      title = paste0("Kategóriák összefüggése: ", kat_1, " × ", kat_2),
      subtitle = sprintf("Cramér-V = %.3f (%s) | |z| > 2 szignifikáns eltérést jelez", cramer_v, jelzes),
      x = kat_2, y = kat_1,
      caption = "Kék = vártnál gyakoribb, Piros = vártnál ritkább"
    ) +
    (if (exists("theme_statwars")) theme_statwars(racs = "none") else ggplot2::theme_minimal())

  print(p_kat)
  if (mentes_fajlba && exists("mentes_abra")) mentes_abra(p_kat, "kategorikus_reziduumok", meret = "negyzet")
}
