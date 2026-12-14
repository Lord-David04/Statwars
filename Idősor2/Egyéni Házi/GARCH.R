# ==============================================================================
# AZ AI-ELLÁTÁSI LÁNC VOLATILITÁSÁNAK ÉS ASZIMMETRIKUS KORRELÁCIÓJÁNAK
# VIZSGÁLATA ADCC–GJR-GARCH MODELLEKKEL (NVDA, MSFT, PLTR)
# ==============================================================================

setwd("C:/Users/stein/Desktop/Egyetem/V. félév/Idősor II/garch_hazi")

# ------------------------------------------------------------------------------
# 0. SZÜKSÉGES CSOMAGOK ÉS GLOBÁLIS BEÁLLÍTÁSOK
# ------------------------------------------------------------------------------

library(quantmod)
library(zoo)
library(xts)
library(tseries)
library(FinTS)
library(psych)
library(lmtest)
library(rugarch)
library(rmgarch)
library(MTS)
library(sandwich)
library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(stargazer)

tickers    <- c("NVDA", "MSFT", "PLTR")
start_date <- "2020-11-20"
end_date   <- "2026-11-20"

# Egységes színpaletta az ábrákhoz
szinek     <- c("NVDA" = "#76B900", "MSFT" = "#00A4EF", "PLTR" = "#101113")
kor_szinek <- c("steelblue", "darkorange", "purple")

# Közös ggplot2-téma a dolgozat ábráihoz
tema_dolgozat <- theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 12, hjust = 0),
    plot.subtitle    = element_text(color = "grey35", size = 9.5),
    legend.position  = "bottom",
    legend.title     = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title       = element_text(size = 10)
  )

# ==============================================================================
# I. ADATGYŰJTÉS, ELŐKÉSZÍTÉS ÉS LEÍRÓ ÁBRÁK
# ==============================================================================

# 1. Tőzsdei adatok letöltése (Yahoo Finance)
getSymbols(tickers, src = "yahoo", from = start_date, to = end_date, auto.assign = TRUE)

# 2. Záróárfolyamok és napi százalékos loghozamok előállítása
arak <- na.omit(merge(quantmod::Cl(NVDA), quantmod::Cl(MSFT), quantmod::Cl(PLTR), join = "inner"))
colnames(arak) <- tickers

r_nvda <- 100 * dailyReturn(quantmod::Cl(NVDA), type = "log", leading = FALSE)
r_msft <- 100 * dailyReturn(quantmod::Cl(MSFT), type = "log", leading = FALSE)
r_pltr <- 100 * dailyReturn(quantmod::Cl(PLTR), type = "log", leading = FALSE)

ret <- na.omit(merge(r_nvda, r_msft, r_pltr, join = "inner"))
colnames(ret) <- tickers

# 3. Long formátumú adattáblák a ggplot2 ábrákhoz
arak_df <- data.frame(Datum = zoo::index(arak), zoo::coredata(arak)) %>%
  pivot_longer(-Datum, names_to = "Reszveny", values_to = "Ar") %>%
  mutate(Reszveny = factor(Reszveny, levels = tickers)) %>%
  group_by(Reszveny) %>%
  arrange(Datum) %>%
  mutate(Bazis = (Ar / dplyr::first(Ar)) * 100) %>%  # Bázis: 2020.11.20. = 100%
  ungroup()

ret_df <- data.frame(Datum = zoo::index(ret), zoo::coredata(ret)) %>%
  pivot_longer(-Datum, names_to = "Reszveny", values_to = "Hozam") %>%
  mutate(Reszveny = factor(Reszveny, levels = tickers))

# 1. ábra: Napi záróárfolyamok alakulása (USD)
p_arak <- ggplot(arak_df, aes(x = Datum, y = Ar, color = Reszveny)) +
  geom_line(linewidth = 0.8) +
  scale_color_manual(values = szinek) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = dollar_format(prefix = "$")) +
  labs(
    title    = "Napi záróárfolyamok alakulása (USD)",
    subtitle = "2020.11.20. – 2026.11.19.",
    x        = NULL,
    y        = "Záróárfolyam (USD)"
  ) +
  tema_dolgozat

ggsave("reszvenyarak.png", p_arak, width = 8, height = 4.5, dpi = 300, bg = "white")

# 2. ábra: Árfolyamok bázisviszonyszáma
vegpontok <- arak_df %>%
  group_by(Reszveny) %>%
  slice_tail(n = 1) %>%
  mutate(Felirat = paste0(round(Bazis, 0), "% (", round(Bazis / 100, 1), "x)"))

p_bazis <- ggplot(arak_df, aes(x = Datum, y = Bazis, color = Reszveny)) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "grey60", linewidth = 0.5) +
  geom_line(linewidth = 0.85) +
  geom_text(
    data = vegpontok,
    aes(label = Felirat),
    hjust = -0.08, size = 3, fontface = "bold", show.legend = FALSE
  ) +
  scale_color_manual(values = szinek) +
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y",
    expand      = expansion(mult = c(0.02, 0.22))
  ) +
  scale_y_continuous(labels = label_number(suffix = "%")) +
  labs(
    title    = "Árfolyamok bázisviszonyszáma",
    subtitle = "Bázis: 2020.11.20. = 100%",
    x        = NULL,
    y        = "Bázisviszonyszám (%)"
  ) +
  tema_dolgozat

ggsave("bazisviszonyszamok_kicsi.png", p_bazis, width = 6, height = 3.6, dpi = 300, bg = "white")

# 3. ábra: Napi százalékos loghozamok (azonos Y-skálán)
p_hozamok <- ggplot(ret_df, aes(x = Datum, y = Hozam, color = Reszveny)) +
  geom_hline(yintercept = 0, color = "grey55", linewidth = 0.35) +
  geom_line(linewidth = 0.4) +
  facet_wrap(~ Reszveny, ncol = 1, scales = "fixed") +
  scale_color_manual(values = szinek) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Napi százalékos loghozamok (azonos Y-skálán)",
    subtitle = "2020.11.23. – 2026.11.19.",
    x        = NULL,
    y        = "Napi loghozam (%)"
  ) +
  tema_dolgozat +
  theme(
    legend.position = "none",
    strip.text      = element_text(face = "bold", size = 10.5, hjust = 0)
  )

ggsave("napi_loghozamok_azonos_skala.png", p_hozamok, width = 8, height = 6.5, dpi = 300, bg = "white")

# 4. Leíró statisztikák összefoglaló táblázata (CSV és Stargazer HTML export)
bazis_tabla <- arak_df %>%
  group_by(Reszveny) %>%
  summarise(
    Kezdo_ar_USD   = round(dplyr::first(Ar), 2),
    Zaro_ar_USD    = round(dplyr::last(Ar), 2),
    Bazis_szazalek = round(dplyr::last(Bazis), 1),
    Szorzo         = round(dplyr::last(Ar) / dplyr::first(Ar), 2),
    .groups        = "drop"
  )

leiro_raw <- psych::describe(ret)
leiro_tabla <- data.frame(
  Reszveny   = rownames(leiro_raw),
  N          = leiro_raw$n,
  Atlag_pct  = round(leiro_raw$mean, 4),
  Szoras_pct = round(leiro_raw$sd, 4),
  Min_pct    = round(leiro_raw$min, 2),
  Max_pct    = round(leiro_raw$max, 2),
  Ferdeseg   = round(leiro_raw$skew, 3),
  Csucsossag = round(leiro_raw$kurtosis, 3)  # többletcsúcsosság (excess kurtosis)
)

osszesito_tabla <- left_join(bazis_tabla, leiro_tabla, by = "Reszveny")
print(osszesito_tabla)
write.csv2(osszesito_tabla, "adatok_osszefoglalo_tabla.csv", row.names = FALSE)

tabla_stargazer <- osszesito_tabla %>%
  transmute(
    `Részvény`           = Reszveny,
    `Kezdőár (USD)`      = formatC(Kezdo_ar_USD, format = "f", digits = 2, decimal.mark = ","),
    `Záróár (USD)`       = formatC(Zaro_ar_USD,  format = "f", digits = 2, decimal.mark = ","),
    `Átlag (%)`          = formatC(Atlag_pct,    format = "f", digits = 4, decimal.mark = ","),
    `Szórás (%)`         = formatC(Szoras_pct,   format = "f", digits = 4, decimal.mark = ","),
    `Minimum (%)`        = formatC(Min_pct,      format = "f", digits = 2, decimal.mark = ","),
    `Maximum (%)`        = formatC(Max_pct,      format = "f", digits = 2, decimal.mark = ","),
    `Ferdeség`           = formatC(Ferdeseg,     format = "f", digits = 3, decimal.mark = ","),
    `Többlet-csúcsosság` = formatC(Csucsossag,   format = "f", digits = 3, decimal.mark = ",")
  )

html_tabla <- capture.output(
  stargazer(
    tabla_stargazer,
    type        = "html",
    summary     = FALSE,
    rownames    = FALSE,
    title       = "A vizsgált részvények záróárfolyamai és napi loghozamainak leíró statisztikái",
    notes       = "Megjegyzés: N = 1505 kereskedési nap (2020.11.23. – 2026.11.19.). A hozamstatisztikák napi százalékos loghozamokra vonatkoznak. Forrás: Yahoo Finance adatok alapján saját számítás.",
    notes.align = "l"
  )
)
writeLines(c('<meta charset="UTF-8">', html_tabla), "leiro_statisztikak.html")

# ==============================================================================
# II. ELŐZETES STATISZTIKAI TESZTEK
# ==============================================================================

ret_list <- setNames(lapply(tickers, function(tk) as.numeric(ret[, tk])), tickers)

# 1. Normalitásvizsgálat (Jarque–Bera; H0: normalitás -> mindenhol elutasítva)
lapply(ret_list, jarque.bera.test)

# QQ-ábrák a normális eloszláshoz viszonyítva (vastag eloszlásszélek ellenőrzése)
png("qq_abrak.png", width = 2700, height = 1050, res = 300)
par(mfrow = c(1, 3))
for (tk in tickers) {
  qqnorm(ret_list[[tk]], main = paste(tk, "QQ-ábra"),
         xlab = "Elméleti kvantilisek", ylab = "Mintakvantilisek", col = szinek[tk])
  qqline(ret_list[[tk]], col = "black", lwd = 1.5)
}
par(mfrow = c(1, 1))
dev.off()

# 2. Stacionaritásvizsgálat (ADF: H0 = egységgyök; KPSS: H0 = stacionaritás)
lapply(ret_list, adf.test)
lapply(ret_list, kpss.test)

# 3. Autokorreláció vizsgálata (Breusch–Godfrey és Ljung–Box, 10 késleltetésig)
lapply(ret_list, function(x) bgtest(x ~ 1, order = 10))
lapply(ret_list, function(x) Box.test(x, lag = 10, type = "Ljung-Box"))

# ACF és PACF korrelogramok (loghozamok és négyzetes loghozamok)
png("acf_pacf_abrak.png", width = 2700, height = 1900, res = 300)
par(mfrow = c(2, 3), mar = c(4.5, 4, 3.5, 1), oma = c(0, 0, 0.5, 0), mgp = c(2.4, 0.8, 0))
for (tk in tickers) acf(ret_list[[tk]],  lag.max = 20, main = paste(tk, "– ACF"),  xlab = "Késleltetés", ylab = "ACF")
for (tk in tickers) pacf(ret_list[[tk]], lag.max = 20, ylim = c(-0.12, 0.08), main = paste(tk, "– PACF"), xlab = "Késleltetés", ylab = "PACF")
par(mfrow = c(1, 1))
dev.off()

png("acf_pacf_negyzet_abrak.png", width = 2700, height = 1900, res = 300)
par(mfrow = c(2, 3), mar = c(4.5, 4, 3.5, 1), oma = c(0, 0, 0.5, 0), mgp = c(2.4, 0.8, 0))
for (tk in tickers) acf(ret_list[[tk]]^2,  lag.max = 20, main = paste0(tk, "² – ACF"),  xlab = "Késleltetés", ylab = "ACF")
for (tk in tickers) pacf(ret_list[[tk]]^2, lag.max = 20, main = paste0(tk, "² – PACF"), xlab = "Késleltetés", ylab = "PACF")
par(mfrow = c(1, 1))
dev.off()

# 4. Egyváltozós és többváltozós feltételes heteroszkedaszticitás (ARCH-LM, MarchTest)
for (lag_k in c(1, 5, 10)) {
  cat("\n--- Egyváltozós ARCH-LM teszt (lag =", lag_k, ") ---\n")
  print(lapply(ret_list, function(x) ArchTest(x, lags = lag_k)))
}

MarchTest(as.matrix(ret), lag = 10)  # Szignifikáns többváltozós ARCH-hatás

# 5. Dinamikus korreláció előtesztje (Engle–Sheppard DCC-teszt; H0: konstans korreláció)
for (lag_k in c(1, 5, 10)) {
  cat("\n--- Engle–Sheppard DCC-teszt (lag =", lag_k, ") ---\n")
  print(DCCtest(ret, garchOrder = c(1, 1), n.lags = lag_k, solver = "solnp"))
}

# ==============================================================================
# III. A DCC- ÉS ADCC–GJR-GARCH MODELLEK BECSLÉSE
# ==============================================================================

# 1. Mintaátlag nullától való eltérésének vizsgálata (Tsay 1. lépés)
lapply(ret_list, t.test)
# NVDA: szignifikáns pozitív átlag -> konstans az átlagegyenletben
# MSFT: átlag = 0 és fehérzaj      -> konstans nélkül
# PLTR: átlag = 0, de AR(1) hatás  -> AR(1) konstans nélkül

# Előzetes átlagegyenletek reziduumai és ARCH-LM tesztjük (Tsay 2. lépés)
res_list <- list(
  NVDA = residuals(lm(ret_list$NVDA ~ 1)),
  MSFT = ret_list$MSFT,
  PLTR = as.numeric(residuals(arima(ret_list$PLTR, order = c(1, 0, 0), include.mean = FALSE)))
)

for (lag_k in c(5, 10)) {
  cat("\n--- Szűrt reziduumok ARCH-LM tesztje (lag =", lag_k, ") ---\n")
  print(lapply(res_list, function(r) ArchTest(r, lags = lag_k)))
}

# 2. Egyváltozós GJR-GARCH(1,1) peremmodellek specifikálása (Student-t eloszlással)
spec_nvda <- ugarchspec(
  variance.model     = list(model = "gjrGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std"
)

spec_msft <- ugarchspec(
  variance.model     = list(model = "gjrGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "std"
)

spec_pltr <- ugarchspec(
  variance.model     = list(model = "gjrGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(1, 0), include.mean = FALSE),
  distribution.model = "std"
)

uspec <- multispec(list(spec_nvda, spec_msft, spec_pltr))

# 3. Szimmetrikus DCC és aszimmetrikus ADCC specifikálása és becslése (2. lépcső)
spec_dcc  <- dccspec(uspec = uspec, dccOrder = c(1, 1), model = "DCC",  distribution = "mvt")
spec_adcc <- dccspec(uspec = uspec, dccOrder = c(1, 1), model = "aDCC", distribution = "mvt")

fit_dcc  <- dccfit(spec_dcc,  data = ret, solver = "solnp")
fit_adcc <- dccfit(spec_adcc, data = ret, solver = "solnp")

# 4. Modell-összehasonlítás (AIC, BIC, Log-likelihood és dccg1 szignifikancia alapján: ADCC)
print(fit_dcc)
print(fit_adcc)
print(infocriteria(fit_dcc))
print(infocriteria(fit_adcc))

best_fit  <- fit_adcc
best_spec <- spec_adcc

# 5. Feltételes szórások és dinamikus korrelációk kinyerése és ábrázolása
cond_sigma <- sigma(best_fit)
colnames(cond_sigma) <- tickers

rcor_arr  <- rcor(best_fit)
dates_fit <- as.Date(dimnames(rcor_arr)[[3]])

dyn_cor <- xts::xts(
  cbind(
    NVDA_MSFT = rcor_arr[1, 2, ],
    NVDA_PLTR = rcor_arr[1, 3, ],
    MSFT_PLTR = rcor_arr[2, 3, ]
  ),
  order.by = dates_fit
)

# 4. ábra: Becsült napi feltételes szórások (volatilitás, %)
png("felteteles_volatilitas.png", width = 2400, height = 1650, res = 300)
print(
  plot(cond_sigma,
       multi.panel   = TRUE,
       yaxis.same    = TRUE,
       major.ticks   = "years",
       minor.ticks   = FALSE,
       grid.ticks.on = "years",
       format.labels = "%Y",
       col           = unname(szinek),
       lwd           = 1.5,
       main          = "Becsült napi feltételes szórások (volatilitás, %)")
)
dev.off()

# 5. ábra: Dinamikus feltételes korrelációk (teljes minta)
png("dinamikus_korrelaciok.png", width = 2400, height = 1650, res = 300)
print(
  plot(dyn_cor,
       multi.panel   = TRUE,
       yaxis.same    = TRUE,
       major.ticks   = "years",
       minor.ticks   = FALSE,
       grid.ticks.on = "years",
       format.labels = "%Y",
       col           = kor_szinek,
       lwd           = 1.5,
       main          = "Dinamikus feltételes korrelációk (teljes minta)")
)
dev.off()

# ==============================================================================
# IV. MODELLDIAGNOSZTIKA
# ==============================================================================

# 1. Egyváltozós standardizált reziduumok: z_t = e_t / sigma_t
std_res <- as.matrix(residuals(best_fit)) / as.matrix(sigma(best_fit))
colnames(std_res) <- tickers

# Átlag- és varianciaegyenletek ellenőrzése (Ljung–Box és ARCH-LM, 5 és 10 késleltetés)
for (lag_k in c(5, 10)) {
  cat("\n--- Standardizált reziduumok Ljung–Box tesztje (lag =", lag_k, ") ---\n")
  print(apply(std_res, 2, function(z) Box.test(z, lag = lag_k, type = "Ljung-Box")))
  
  cat("\n--- Standardizált reziduumok ARCH-LM tesztje (lag =", lag_k, ") ---\n")
  print(apply(std_res, 2, function(z) ArchTest(z, lags = lag_k)))
}

# 2. Többváltozós standardizálás (Cholesky-felbontás: u_t = R_t^(-1/2) * z_t)
u_res <- matrix(NA_real_, nrow = nrow(std_res), ncol = 3)
colnames(u_res) <- tickers

for (t in seq_len(nrow(std_res))) {
  u_res[t, ] <- backsolve(chol(rcor_arr[, , t]), std_res[t, ], transpose = TRUE)
}

# Kereszttermékek autokorrelációja (5%-os szinten egyik párnál sem maradt autokorreláció)
cross_prod <- list(
  NVDA_MSFT = u_res[, "NVDA"] * u_res[, "MSFT"],
  NVDA_PLTR = u_res[, "NVDA"] * u_res[, "PLTR"],
  MSFT_PLTR = u_res[, "MSFT"] * u_res[, "PLTR"]
)

for (lag_k in c(5, 10)) {
  cat("\n--- Kereszttermékek Ljung–Box tesztje (lag =", lag_k, ") ---\n")
  print(lapply(cross_prod, function(cp) Box.test(cp, lag = lag_k, type = "Ljung-Box")))
}

# Többváltozós maradék ARCH-hatás (a robusztus 5%-os MarchTest elfogadja H0-t)
MarchTest(u_res, lag = 10)

# ==============================================================================
# V. GÖRDÜLŐ ABLAKOS ROBUSZTUSSÁGVIZSGÁLAT (ROLLING WINDOW)
# ==============================================================================

# 1. 1000 napos mozgó ablakos becslés 25 kereskedési naponkénti újrabecsléssel
roll_fit <- dccroll(
  spec         = best_spec,
  data         = ret,
  n.ahead      = 1,
  n.start      = 1000,
  refit.every  = 25,
  refit.window = "moving",
  solver       = "solnp"
)

# 2. Gördülő feltételes szórások kinyerése és összevetése a teljes mintával
roll_sigma <- sigma(roll_fit)
colnames(roll_sigma) <- tickers
dates_roll <- as.Date(zoo::index(roll_sigma))

cond_sigma_sub <- cond_sigma[dates_roll]
print(summary(cond_sigma_sub))
print(summary(roll_sigma))

vol_stab_cor <- sapply(tickers, function(tk) cor(cond_sigma_sub[, tk], roll_sigma[, tk]))
print(vol_stab_cor)

# 6. ábra: Gördülő ablakos napi feltételes szórások
png("gordulo_volatilitas.png", width = 2400, height = 1650, res = 300)
print(
  plot(roll_sigma,
       multi.panel   = TRUE,
       yaxis.same    = TRUE,
       major.ticks   = "years",
       minor.ticks   = FALSE,
       grid.ticks.on = "years",
       format.labels = "%Y",
       col           = unname(szinek),
       lwd           = 1.5,
       main          = "Gördülő ablakos napi feltételes szórások (volatilitás, %)")
)
dev.off()

# 3. Gördülő dinamikus korrelációk kinyerése és összevetése a teljes mintával
rcor_roll <- rcor(roll_fit)
roll_cor <- xts::xts(
  cbind(
    NVDA_MSFT = rcor_roll[1, 2, ],
    NVDA_PLTR = rcor_roll[1, 3, ],
    MSFT_PLTR = rcor_roll[2, 3, ]
  ),
  order.by = as.Date(dimnames(rcor_roll)[[3]])
)

dyn_cor_sub <- dyn_cor[zoo::index(roll_cor)]
print(summary(dyn_cor_sub))
print(summary(roll_cor))

cor_stab_cor <- sapply(colnames(roll_cor), function(p) cor(dyn_cor_sub[, p], roll_cor[, p]))
print(cor_stab_cor)

# 7. ábra: Gördülő ablakos dinamikus korrelációk
png("gordulo_korrelaciok.png", width = 2400, height = 1650, res = 300)
print(
  plot(roll_cor,
       multi.panel   = TRUE,
       yaxis.same    = TRUE,
       ylim          = c(0.2, 0.8),
       major.ticks   = "years",
       minor.ticks   = FALSE,
       grid.ticks.on = "years",
       format.labels = "%Y",
       col           = kor_szinek,
       lwd           = 1.2,
       main          = "Gördülő ablakos dinamikus korrelációk (1000 napos ablak)")
)
dev.off()

# ==============================================================================
# VI. MAKROPÉNZÜGYI TÉNYEZŐK HATÁSA (VIX ÉS TNX – NEWEY–WEST HAC REGRESSZIÓK)
# ==============================================================================

# 1. VIX és 10 éves amerikai államkötvény-hozam (TNX) letöltése
getSymbols(c("^VIX", "^TNX"), src = "yahoo", from = start_date, to = end_date, auto.assign = TRUE)

vix <- quantmod::Cl(VIX)
tnx <- quantmod::Cl(TNX)
colnames(vix) <- "VIX"
colnames(tnx) <- "TNX"

# Idősorok összefésülése (kötvénypiaci szünnapok pótlása az előző napi záróértékkel)
macro_df <- na.omit(zoo::na.locf(merge(cond_sigma, dyn_cor, vix, tnx)))

# 2. Feltételes volatilitások és dinamikus korrelációk regressziója (Newey–West HAC)
dep_vars <- c("NVDA", "MSFT", "PLTR", "NVDA_MSFT", "NVDA_PLTR", "MSFT_PLTR")

macro_regs <- setNames(lapply(dep_vars, function(y) {
  fit <- lm(as.formula(paste(y, "~ VIX + TNX")), data = macro_df)
  list(
    r_squared = summary(fit)$r.squared,
    hac_test  = coeftest(fit, vcov = NeweyWest(fit))
  )
}), dep_vars)

# Regressziós eredmények kiíratása
for (y in dep_vars) {
  cat("\n================ Függő változó:", y, "================\n")
  cat("R^2 =", round(macro_regs[[y]]$r_squared, 4), "\n")
  print(macro_regs[[y]]$hac_test)
}