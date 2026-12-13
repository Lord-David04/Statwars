# ==============================================================================
# 03_idosor_elemzes_es_elorejelzes.R
# Cél: Idősoros adatok teljes feldolgozása:
#      - STL szezonális dekompozíció
#      - ADF stacionaritás teszt
#      - Backtest (tanító / teszt szétválasztás): auto.arima vs. ETS összehasonlítás
#      - Előrejelzés (Fan chart 80%-os és 95%-os konfidenciasávval) + Excel export
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
adat <- NULL

datum_oszlop <- "datum"              # Date vagy YYYY-MM-DD / évszám oszlop
ertek_oszlop <- "vendeg_ejszaka"
frekvencia <- 12                     # 12 = havi, 4 = negyedéves, 1 = éves
teszt_hossz <- 12                    # Ennyi utolsó időszakot tart vissza modell-összehasonlításra
elorejelzes_horizont <- 12           # Ennyi időszakot jelez előre a jövőbe
valasztott_modell <- "auto"          # "auto" (legjobb MAPE alapján), "arima", vagy "ets"
mentes_fajlba <- TRUE

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  set.seed(55)
  datumok <- seq.Date(from = as.Date("2018-01-01"), to = as.Date("2024-12-01"), by = "month")
  t_idx <- seq_along(datumok)
  szezonalitas <- 1 + 0.35 * sin(2 * pi * (lubridate::month(datumok) - 4) / 12)
  adat <- tibble::tibble(
    datum = datumok,
    vendeg_ejszaka = round((1800 + 18 * t_idx) * szezonalitas + rnorm(length(t_idx), 0, 120))
  )
}

if (!requireNamespace("forecast", quietly = TRUE)) {
  stop("Ehhez a scripthez telepítsd a 'forecast' csomagot (00_setup/00_csomag_telepito.R)!")
}

# === 3. IDŐSOR OBJEKTUM ÉS DEKOMPOZÍCIÓ ===
df_ts <- adat |>
  dplyr::select(dplyr::all_of(c(datum_oszlop, ertek_oszlop))) |>
  tidyr::drop_na() |>
  dplyr::arrange(.data[[datum_oszlop]])

if (is.numeric(df_ts[[datum_oszlop]]) && frekvencia == 1) {
  kezdo_ev <- min(df_ts[[datum_oszlop]])
  kezdo_per <- 1
  df_ts$.datum_plot <- as.Date(paste0(df_ts[[datum_oszlop]], "-01-01"))
} else {
  df_ts$.datum_plot <- as.Date(df_ts[[datum_oszlop]])
  kezdo_ev <- lubridate::year(min(df_ts$.datum_plot))
  kezdo_per <- if (frekvencia == 12) lubridate::month(min(df_ts$.datum_plot))
               else if (frekvencia == 4) lubridate::quarter(min(df_ts$.datum_plot))
               else 1
}

y_ts <- stats::ts(df_ts[[ertek_oszlop]], start = c(kezdo_ev, kezdo_per), frequency = frekvencia)

if (frekvencia > 1 && length(y_ts) >= 2 * frekvencia) {
  stl_res <- stats::stl(y_ts, s.window = "periodic")
  stl_df <- tibble::tibble(
    datum = df_ts$.datum_plot,
    Eredeti = as.numeric(y_ts),
    Trend = as.numeric(stl_res$time.series[, "trend"]),
    Szezonalis = as.numeric(stl_res$time.series[, "seasonal"]),
    Maradek = as.numeric(stl_res$time.series[, "remainder"])
  ) |>
    tidyr::pivot_longer(-datum, names_to = "komponens", values_to = "ertek") |>
    dplyr::mutate(komponens = factor(komponens, levels = c("Eredeti", "Trend", "Szezonalis", "Maradek")))

  p_stl <- ggplot2::ggplot(stl_df, ggplot2::aes(x = datum, y = ertek)) +
    ggplot2::geom_line(color = "#003366", linewidth = 0.85) +
    ggplot2::facet_wrap(~ komponens, ncol = 1, scales = "free_y") +
    ggplot2::labs(
      title = paste0("Idősor STL dekompozíció: ", ertek_oszlop),
      x = NULL, y = NULL, caption = "Forrás: Saját elemzés"
    ) +
    (if (exists("theme_statwars")) theme_statwars(alap_betumeret = 10) else ggplot2::theme_minimal())

  print(p_stl)
  if (mentes_fajlba && exists("mentes_abra")) mentes_abra(p_stl, "idosor_stl_dekompozicio", meret = "teljes_dia")
}

if (requireNamespace("tseries", quietly = TRUE)) {
  adf <- suppressWarnings(tseries::adf.test(y_ts))
  cat(sprintf("\nADF stacionaritás teszt: statisztika = %.3f, p = %.4f %s\n",
              adf$statistic, adf$p.value,
              ifelse(adf$p.value < 0.05, "(Stacionárius)", "(Nem stacionárius -> differenciálás kell)")))
}

# === 4. BACKTESTING: ARIMA vs. ETS ===
n_teljes <- length(y_ts)
h_bt <- min(teszt_hossz, floor(n_teljes / 3))

train_ts <- stats::window(y_ts, end = stats::time(y_ts)[n_teljes - h_bt])
test_ts  <- stats::window(y_ts, start = stats::time(y_ts)[n_teljes - h_bt + 1])

mod_arima_bt <- forecast::auto.arima(train_ts)
mod_ets_bt   <- forecast::ets(train_ts)

fc_arima_bt <- forecast::forecast(mod_arima_bt, h = h_bt)
fc_ets_bt   <- forecast::forecast(mod_ets_bt, h = h_bt)

acc_arima <- forecast::accuracy(fc_arima_bt, test_ts)["Test set", c("RMSE", "MAE", "MAPE")]
acc_ets   <- forecast::accuracy(fc_ets_bt, test_ts)["Test set", c("RMSE", "MAE", "MAPE")]

osszehas_bt <- tibble::tibble(
  modell = c("ARIMA", "ETS"),
  RMSE = round(c(acc_arima["RMSE"], acc_ets["RMSE"]), 2),
  MAE  = round(c(acc_arima["MAE"], acc_ets["MAE"]), 2),
  MAPE_pct = round(c(acc_arima["MAPE"], acc_ets["MAPE"]), 2)
)

cat("\n================ BACKTEST ÖSSZEHASONLÍTÁS (", h_bt, " időszak) ================\n", sep = "")
print(osszehas_bt)

nyertes <- if (valasztott_modell == "auto") {
  ifelse(acc_arima["RMSE"] <= acc_ets["RMSE"], "arima", "ets")
} else {
  valasztott_modell
}
cat("Kiválasztott végső modell a teljes adatsorra:", toupper(nyertes), "\n")

# === 5. VÉGSŐ ELŐREJELZÉS ÉS FAN CHART ===
vegso_modell <- if (nyertes == "arima") forecast::auto.arima(y_ts) else forecast::ets(y_ts)
fc_vegso <- forecast::forecast(vegso_modell, h = elorejelzes_horizont, level = c(80, 95))

lepes <- if (frekvencia == 12) "month" else if (frekvencia == 4) "quarter" else "year"
jovo_datumok <- seq.Date(from = max(df_ts$.datum_plot), by = lepes, length.out = elorejelzes_horizont + 1)[-1]

fc_df <- tibble::tibble(
  datum = jovo_datumok,
  elorejelzes = as.numeric(fc_vegso$mean),
  lo_80 = as.numeric(fc_vegso$lower[, 1]),
  hi_80 = as.numeric(fc_vegso$upper[, 1]),
  lo_95 = as.numeric(fc_vegso$lower[, 2]),
  hi_95 = as.numeric(fc_vegso$upper[, 2])
)

p_fc <- ggplot2::ggplot() +
  ggplot2::geom_ribbon(data = fc_df, ggplot2::aes(x = datum, ymin = lo_95, ymax = hi_95), fill = "#003366", alpha = 0.14) +
  ggplot2::geom_ribbon(data = fc_df, ggplot2::aes(x = datum, ymin = lo_80, ymax = hi_80), fill = "#003366", alpha = 0.28) +
  ggplot2::geom_line(data = df_ts, ggplot2::aes(x = .datum_plot, y = .data[[ertek_oszlop]]), color = "#1F2937", linewidth = 1.0) +
  ggplot2::geom_line(data = fc_df, ggplot2::aes(x = datum, y = elorejelzes), color = "#D95F02", linewidth = 1.2) +
  ggplot2::geom_vline(xintercept = max(df_ts$.datum_plot), linetype = "dashed", color = "#636363") +
  ggplot2::labs(
    title = paste0(ertek_oszlop, " előrejelzés (", toupper(nyertes), ", ", elorejelzes_horizont, " időszak)"),
    subtitle = "Sávok: 80%-os és 95%-os előrejelzési intervallum",
    x = NULL, y = ertek_oszlop,
    caption = "Forrás: KSH / Saját idősor-előrejelzés"
  ) +
  (if (exists("theme_statwars")) theme_statwars() else ggplot2::theme_minimal())

print(p_fc)

if (mentes_fajlba && exists("mentes_abra")) mentes_abra(p_fc, "idosor_elorejelzes", meret = "teljes_dia")
if (mentes_fajlba && exists("mentes_tabla")) {
  mentes_tabla(fc_df, "idosor_elorejelzes_tabla")
  mentes_tabla(osszehas_bt, "idosor_backtest_osszehasonlitas")
}
