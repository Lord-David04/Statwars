# ==============================================================================
# 03_hianyzo_adatok_kezelese.R
# Cél: Hiányzó adatok (NA) diagnosztikája, MCAR teszt, vizualizáció, és
#      többféle tisztítás/imputálás (törlés, átlag/medián/csoport, LOCF,
#      interpoláció, kNN, MICE) előtte-utána eloszlás-ellenőrzéssel.
# Mikor használd: Ha az adatprofilban NA értékeket látsz és el kell döntened,
#                 mit kezdesz velük.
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
cel_valtozok <- c("ber_ft", "foglalkoztatottsag_pct", "kategoria") # NULL = minden oszlop
csoport_valtozo <- "regio"           # Csoportos imputáláshoz / idősorhoz (vagy NULL)
ido_valtozo <- "ev"                  # LOCF / interpoláció sorrendjéhez (vagy NULL)

# Küszöbök: ennél több NA esetén kidobja a sort / oszlopot (100 = ne dobjon ki semmit)
max_oszlop_na_pct <- 60
max_sor_na_pct <- 50

# Választható imputálási módszerek:
# "torles" | "atlag" | "median" | "modusz" | "atlag_csoport" |
# "median_csoport" | "locf" | "interpolacio" | "knn" | "mice"
imputalas_modszer <- "mice"
mice_m <- 5                          # MICE imputált adathalmazok száma
mice_modszer <- "pmm"                # "pmm" (ajánlott), "rf" (random forest)
knn_k <- 5                           # kNN szomszédok száma

mentes_abra_fajlba <- TRUE
abra_fajlnev <- "hianyzo_adatok_ellenorzes"

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(123)
  adat <- tibble::tibble(
    varmegye = rep(c("Budapest", "Pest", "Fejér", "Borsod", "Hajdú-Bihar", "Csongrád"), each = 8),
    regio = rep(c("Közép", "Közép", "Dunántúl", "Észak", "Alföld", "Alföld"), each = 8),
    ev = rep(2017:2024, times = 6),
    ber_ft = round(rnorm(48, 490000, 80000)),
    foglalkoztatottsag_pct = round(rnorm(48, 72, 5.5), 1),
    kategoria = sample(c("Ipari", "Szolgáltató", "Vegyes"), 48, replace = TRUE)
  )
  adat$ber_ft[c(2, 10, 19, 27, 35, 44)] <- NA
  adat$foglalkoztatottsag_pct[c(4, 15, 22, 33, 40)] <- NA
  adat$kategoria[c(6, 29)] <- NA
}

if (is.null(cel_valtozok)) cel_valtozok <- names(adat)
cel_valtozok <- intersect(cel_valtozok, names(adat))

# === 3. HIÁNYZÓ ADAT DIAGNOSZTIKA ===
na_oszlop_riport <- tibble::tibble(
  oszlop = names(adat),
  na_db = purrr::map_int(adat, ~ sum(is.na(.x))),
  na_pct = round(100 * na_db / nrow(adat), 2)
) |>
  dplyr::arrange(dplyr::desc(na_pct))

cat("\n================ HIÁNYZÓ ADAT DIAGNOSZTIKA ================\n")
print(na_oszlop_riport, n = Inf)

# Little's MCAR teszt (csak ha van legalább 2 numerikus oszlop NA-val)
if (requireNamespace("naniar", quietly = TRUE)) {
  num_na <- adat |>
    dplyr::select(dplyr::all_of(cel_valtozok)) |>
    dplyr::select(dplyr::where(is.numeric))
  if (ncol(num_na) >= 2 && any(is.na(num_na))) {
    mcar_eredmeny <- tryCatch(naniar::mcar_test(num_na), error = function(e) NULL)
    if (!is.null(mcar_eredmeny)) {
      cat("\nLittle's MCAR teszt (H0: a hiányzás teljesen véletlenszerű / MCAR):\n")
      print(mcar_eredmeny)
      if (!is.na(mcar_eredmeny$p.value)) {
        if (mcar_eredmeny$p.value < 0.05) {
          cat("-> p < 0.05: A hiányzás NEM teljesen véletlenszerű (MAR/MNAR gyanús). A törlés torzíthat, használj MICE-t vagy kNN-t!\n")
        } else {
          cat("-> p >= 0.05: Nem cáfolható az MCAR feltétel.\n")
        }
      }
    }
  }
}

# === 4. KÜSZÖBÖK ALAPJÁN SZŰRÉS ===
kidobando_oszlopok <- na_oszlop_riport |>
  dplyr::filter(oszlop %in% cel_valtozok, na_pct > max_oszlop_na_pct) |>
  dplyr::pull(oszlop)

adat_szurt <- adat
if (length(kidobando_oszlopok) > 0) {
  message("Túl sok NA miatt eltávolított oszlopok (>", max_oszlop_na_pct, "%): ", paste(kidobando_oszlopok, collapse = ", "))
  adat_szurt <- adat_szurt |> dplyr::select(-dplyr::all_of(kidobando_oszlopok))
  cel_valtozok <- setdiff(cel_valtozok, kidobando_oszlopok)
}

sor_na_pct <- 100 * rowMeans(is.na(adat_szurt[, cel_valtozok, drop = FALSE]))
megtartando_sorok <- sor_na_pct <= max_sor_na_pct
if (sum(!megtartando_sorok) > 0) {
  message("Túl sok NA miatt eltávolított sorok (>", max_sor_na_pct, "%): ", sum(!megtartando_sorok), " db")
  adat_szurt <- adat_szurt[megtartando_sorok, , drop = FALSE]
}

# === 5. IMPUTÁLÁS SEGÉDFÜGGVÉNYEK ÉS VÉGREHAJTÁS ===
modusz_ertek <- function(x) {
  x_ok <- x[!is.na(x)]
  if (length(x_ok) == 0) return(NA)
  ux <- unique(x_ok)
  ux[which.max(tabulate(match(x_ok, ux)))]
}

num_celok <- cel_valtozok[purrr::map_lgl(adat_szurt[cel_valtozok], is.numeric)]
kat_celok <- cel_valtozok[purrr::map_lgl(adat_szurt[cel_valtozok], ~ is.character(.x) || is.factor(.x))]

adat_imputalt <- adat_szurt

if (imputalas_modszer == "torles") {
  adat_imputalt <- adat_szurt |>
    tidyr::drop_na(dplyr::all_of(cel_valtozok))

} else if (imputalas_modszer %in% c("atlag", "median", "modusz")) {
  for (v in num_celok) {
    potlas <- if (imputalas_modszer == "atlag") mean(adat_imputalt[[v]], na.rm = TRUE)
              else if (imputalas_modszer == "median") median(adat_imputalt[[v]], na.rm = TRUE)
              else modusz_ertek(adat_imputalt[[v]])
    adat_imputalt[[v]][is.na(adat_imputalt[[v]])] <- potlas
  }
  for (v in kat_celok) {
    adat_imputalt[[v]][is.na(adat_imputalt[[v]])] <- modusz_ertek(adat_imputalt[[v]])
  }

} else if (imputalas_modszer %in% c("atlag_csoport", "median_csoport")) {
  if (is.null(csoport_valtozo) || !(csoport_valtozo %in% names(adat_imputalt))) {
    stop("Csoportos imputáláshoz adj meg érvényes `csoport_valtozo` nevet!")
  }
  fn <- if (imputalas_modszer == "atlag_csoport") mean else median
  adat_imputalt <- adat_imputalt |>
    dplyr::group_by(.data[[csoport_valtozo]]) |>
    dplyr::mutate(dplyr::across(dplyr::all_of(num_celok), ~ {
      cs_ert <- fn(.x, na.rm = TRUE)
      ifelse(is.na(.x), cs_ert, .x)
    })) |>
    dplyr::ungroup()
  # Tartalék globális pótlás, ha egy teljes csoport NA volt
  for (v in num_celok) {
    glob <- fn(adat_imputalt[[v]], na.rm = TRUE)
    adat_imputalt[[v]][is.na(adat_imputalt[[v]])] <- glob
  }
  for (v in kat_celok) {
    adat_imputalt[[v]][is.na(adat_imputalt[[v]])] <- modusz_ertek(adat_imputalt[[v]])
  }

} else if (imputalas_modszer %in% c("locf", "interpolacio")) {
  if (!is.null(ido_valtozo) && ido_valtozo %in% names(adat_imputalt)) {
    adat_imputalt <- adat_imputalt |> dplyr::arrange(.data[[ido_valtozo]])
  }
  if (!is.null(csoport_valtozo) && csoport_valtozo %in% names(adat_imputalt)) {
    adat_imputalt <- adat_imputalt |> dplyr::group_by(.data[[csoport_valtozo]])
  }
  if (imputalas_modszer == "locf") {
    adat_imputalt <- adat_imputalt |>
      tidyr::fill(dplyr::all_of(cel_valtozok), .direction = "downup")
  } else {
    if (!requireNamespace("zoo", quietly = TRUE)) stop("Az interpolációhoz telepítsd a 'zoo' csomagot!")
    adat_imputalt <- adat_imputalt |>
      dplyr::mutate(dplyr::across(dplyr::all_of(num_celok), ~ {
        if (sum(!is.na(.x)) >= 2) zoo::na.approx(.x, na.rm = FALSE, rule = 2) else .x
      }))
  }
  adat_imputalt <- dplyr::ungroup(adat_imputalt)

} else if (imputalas_modszer == "knn") {
  if (!requireNamespace("VIM", quietly = TRUE)) stop("A kNN-hez telepítsd a 'VIM' csomagot!")
  adat_imputalt <- VIM::kNN(adat_szurt, variable = cel_valtozok, k = knn_k, imp_var = TRUE)

} else if (imputalas_modszer == "mice") {
  if (!requireNamespace("mice", quietly = TRUE)) stop("A MICE-hoz telepítsd a 'mice' csomagot!")
  # Karakter oszlopok faktorrá alakítása a MICE számára
  kar_oszlopok <- names(adat_szurt)[purrr::map_lgl(adat_szurt, is.character)]
  adat_mice_be <- adat_szurt |>
    dplyr::mutate(dplyr::across(dplyr::all_of(kar_oszlopok), as.factor))

  mice_obj <- mice::mice(
    adat_mice_be,
    m = mice_m,
    method = mice_modszer,
    maxit = 10,
    seed = 42,
    printFlag = FALSE
  )
  adat_imputalt <- tibble::as_tibble(mice::complete(mice_obj, action = 1)) |>
    dplyr::mutate(dplyr::across(dplyr::all_of(kar_oszlopok), as.character))
  message("MICE objektum mentve `mice_obj` néven (regresszióknál `with(mice_obj, lm(...)) |> mice::pool()` is használható!).")
} else {
  stop("Ismeretlen `imputalas_modszer`: ", imputalas_modszer)
}

# === 6. ELŐTTE-UTÁNA ELLENŐRZÉS ÉS ÁBRA ===
if (length(num_celok) > 0) {
  osszehasonlitas <- purrr::map_dfr(num_celok, function(v) {
    x0 <- adat_szurt[[v]]
    x1 <- adat_imputalt[[v]]
    tibble::tibble(
      valtozo = v,
      elotte_na = sum(is.na(x0)),
      utana_na = sum(is.na(x1)),
      elotte_atlag = round(mean(x0, na.rm = TRUE), 2),
      utana_atlag = round(mean(x1, na.rm = TRUE), 2),
      elotte_median = round(median(x0, na.rm = TRUE), 2),
      utana_median = round(median(x1, na.rm = TRUE), 2),
      elotte_sd = round(sd(x0, na.rm = TRUE), 2),
      utana_sd = round(sd(x1, na.rm = TRUE), 2)
    )
  })
  cat("\n--- Előtte-utána eloszlás összehasonlítás ---\n")
  print(osszehasonlitas, n = Inf, width = Inf)

  fo_num <- num_celok[1]
  elotte_df <- tibble::tibble(ertek = adat_szurt[[fo_num]], allapot = "Eredeti (NA nélkül)") |> tidyr::drop_na()
  utana_df  <- tibble::tibble(ertek = adat_imputalt[[fo_num]], allapot = paste0("Imputált (", imputalas_modszer, ")"))
  plot_df <- dplyr::bind_rows(elotte_df, utana_df)

  p_imp <- ggplot2::ggplot(plot_df, ggplot2::aes(x = ertek, fill = allapot, color = allapot)) +
    ggplot2::geom_density(alpha = 0.30, linewidth = 1) +
    ggplot2::scale_fill_manual(values = c("#636363", "#003366")) +
    ggplot2::scale_color_manual(values = c("#636363", "#003366")) +
    ggplot2::labs(
      title = paste0("Imputálás előtte vs. utána: ", fo_num),
      subtitle = paste0("Módszer: ", imputalas_modszer, " | Pótolt értékek száma: ", sum(is.na(adat_szurt[[fo_num]]))),
      x = fo_num,
      y = "Sűrűség",
      fill = NULL, color = NULL,
      caption = "Forrás: Saját számítás"
    ) +
    (if (exists("theme_statwars")) theme_statwars() else ggplot2::theme_minimal())

  print(p_imp)
  if (mentes_abra_fajlba && exists("mentes_abra")) {
    mentes_abra(p_imp, abra_fajlnev, meret = "teljes_dia")
  }
}

cat("\nKész! A tisztított tábla neve: `adat_imputalt` (", nrow(adat_imputalt), " sor).\n", sep = "")
