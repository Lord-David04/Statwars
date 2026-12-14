#setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2/Panel projekt")
setwd("C:/Users/stein/Desktop/Egyetem/V. félév/Idősor II/csoport_hazi")

# ==============================================================================
# 0. CSOMAGOK ÉS SEGÉDFÜGGVÉNYEK
# ==============================================================================
library(tidyverse)
library(lubridate)
library(eurostat)
library(plm)
library(lmtest)
library(tidysynth)
library(quadprog)

# Csak akkor vedd ki a #-t, ha hibás Eurostat gyorsítótárat kell üríteni:
# clean_eurostat_cache()

# EU-27 országkód-szótár
eu27_map <- tibble::tribble(
  ~geo, ~iso_code, ~country_name,
  "AT", "AUT", "Austria",      "BE", "BEL", "Belgium",
  "BG", "BGR", "Bulgaria",     "CY", "CYP", "Cyprus",
  "CZ", "CZE", "Czechia",      "DE", "DEU", "Germany",
  "DK", "DNK", "Denmark",      "EE", "EST", "Estonia",
  "EL", "GRC", "Greece",       "ES", "ESP", "Spain",
  "FI", "FIN", "Finland",      "FR", "FRA", "France",
  "HR", "HRV", "Croatia",      "HU", "HUN", "Hungary",
  "IE", "IRL", "Ireland",      "IT", "ITA", "Italy",
  "LT", "LTU", "Lithuania",    "LU", "LUX", "Luxembourg",
  "LV", "LVA", "Latvia",       "MT", "MLT", "Malta",
  "NL", "NLD", "Netherlands",  "PL", "POL", "Poland",
  "PT", "PRT", "Portugal",     "RO", "ROU", "Romania",
  "SE", "SWE", "Sweden",       "SI", "SVN", "Slovenia",
  "SK", "SVK", "Slovakia"
)

eu27 <- eu27_map$geo

# Eurostat-adatok letöltése
leker <- function(kod) {
  get_eurostat(kod, time_format = "raw", cache = TRUE) %>%
    rename_with(~ "time", any_of(c("TIME_PERIOD", "time"))) %>%
    filter(geo %in% eu27)
}

# 2019-es strukturális változók
eurostat_2019 <- function(kod, uj_nev, ...) {
  leker(kod) %>%
    filter(substr(time, 1, 4) == "2019", ...) %>%
    group_by(geo) %>%
    summarise(!!uj_nev := mean(values, na.rm = TRUE),
              .groups = "drop")
}


# Naptári hét közepének meghatározása
iso_het_kozepe <- function(ev, het) {
  jan4 <- as.Date(sprintf("%04d-01-04", ev))
  jan4 + (4L - wday(jan4, week_start = 1)) + (het - 1L) * 7L
}
# ==============================================================================
# 1. EUROSTAT ADATOK BETÖLTÉSE
# ==============================================================================

# 1.1 Országos heti halálozások (2016–2022) és többlethalálozás
deaths_clean <- leker("demo_r_mwk_ts") %>%
  filter(sex == "T") %>%
  mutate(
    year = as.integer(substr(time, 1, 4)),
    week = as.integer(gsub(".*W", "", time))
  ) %>%
  filter(year %in% 2016:2022, week <= 52) %>%
  select(geo, year, week, deaths = values)

baseline <- deaths_clean %>%
  filter(year %in% 2016:2019) %>%
  group_by(geo, week) %>%
  summarise(base_deaths = mean(deaths, na.rm = TRUE), .groups = "drop")

excess_weekly <- deaths_clean %>%
  filter(year >= 2020) %>%
  left_join(baseline, by = c("geo", "week")) %>%
  mutate(
    excess_deaths = deaths - base_deaths,
    het_datum     = iso_het_kozepe(year, week),
    month         = month(het_datum),
    ym_date       = as.Date(sprintf("%04d-%02d-01", year, month)),
    ym_index      = (year - 2020L) * 12L + month,
    wave = case_when(
      ym_index %in% 1:5   ~ "1_2020_tavasz",
      ym_index %in% 6:9   ~ "2_2020_nyar",
      ym_index %in% 10:13 ~ "3_2020_osz_tel",
      ym_index %in% 14:17 ~ "4_2021_tavasz",
      ym_index %in% 18:21 ~ "5_2021_nyar",
      ym_index %in% 22:28 ~ "6_2021_osz_22_tav",
      ym_index %in% 29:36 ~ "7_2022_maj_dec",
    )
  )

# 1.2 Éves népesség (2019–2022)
pop_clean <- leker("demo_r_pjangrp3") %>%
  filter(sex == "T", age == "TOTAL") %>%
  mutate(year = as.integer(substr(time, 1, 4))) %>%
  filter(year %in% 2019:2022) %>%
  select(geo, year, pop = values)

# 1.3. 2019-es egészségügyi és strukturális mutatók

# Ápolók száma – OECD
oecd_url <- paste0(
  "https://sdmx.oecd.org/public/rest/data/",
  "OECD.ELS.HD,DSD_HEALTH_REAC_EMP@DF_NURSE,1.1/",
  "..10P3HB...MINU..P.",
  "?startPeriod=2019&endPeriod=2019&format=csvfile"
)

nurses_oecd <- read_csv(oecd_url, show_col_types = FALSE) %>%
  inner_join(eu27_map, by = c("REF_AREA" = "iso_code")) %>%
  select(geo, nurses_2019 = OBS_VALUE) %>%
  mutate(nurses_2019 = nurses_2019 * 100)

nurses_extra <- read_csv(
  sub("\\.P\\.", ".PA.", oecd_url),
  show_col_types = FALSE
) %>%
  inner_join(eu27_map, by = c("REF_AREA" = "iso_code")) %>%
  filter(geo %in% c("IE", "PT", "SK")) %>%
  select(geo, nurses_2019 = OBS_VALUE) %>%
  mutate(nurses_2019 = nurses_2019 * 100)

nurses_oecd_final <- bind_rows(nurses_oecd, nurses_extra)

# Strukturális adatbázis összeállítása
strukturalis_2019 <- list(
  pop_clean %>%
    filter(year == 2019) %>%
    select(geo, pop_2019 = pop),
  
  eurostat_2019("hlth_rs_bds1", "beds_2019",
                unit == "P_HTHAB",
                facility == "HBEDT",
                hlthcare == "TOTAL"),
  
  eurostat_2019("hlth_rs_physreg", "doctors_old",
                unit == "P_HTHAB"),
  
  eurostat_2019("hlth_rs_prs2", "doctors_new",
                unit == "P_HTHAB",
                wstatus == "PRACT",
                med_spec == "PHYS"),
  
  nurses_oecd_final,
  
  eurostat_2019("hlth_cd_apr", "mort_2019_TRT",
                sex == "T", unit == "RT",
                icd10 == "TOTAL", mortalit == "TRT"),
  
  eurostat_2019("hlth_sha11_hf", "health_exp_2019",
                unit == "PC_GDP",
                icha11_hf == "TOT_HF")
) %>%
  reduce(left_join, by = "geo") %>%
  mutate(doctors_2019 = coalesce(doctors_new, doctors_old)) %>%
  select(geo, pop_2019, beds_2019, doctors_2019,
         nurses_2019, mort_2019_TRT, health_exp_2019)

# Végső ellenőrzés
dim(strukturalis_2019)
colSums(is.na(strukturalis_2019))
anyDuplicated(strukturalis_2019$geo)
summary(strukturalis_2019)
# ==============================================================================
# 2. OWID, ECDC ÉS MAGYAR KÓRHÁZI ADATOK HAVI ÖSSZESÍTÉSE
# ==============================================================================

# 2.1. OWID-adatok letöltése és havi aggregálása (kiegészítve: hosp_patients_per_million)

owid_url <- "https://raw.githubusercontent.com/owid/covid-19-data/master/public/data/owid-covid-data.csv"

owid_raw <- read_csv(
  owid_url,
  col_select = c(
    iso_code, date, new_cases_per_million,
    new_deaths_per_million, hosp_patients_per_million,
    stringency_index, aged_65_older
  ),
  show_col_types = FALSE
) %>%
  inner_join(eu27_map, by = "iso_code") %>%
  filter(year(date) %in% 2020:2022) %>%
  arrange(geo, date)

owid_monthly <- owid_raw %>%
  mutate(year = year(date), month = month(date)) %>%
  group_by(geo, country_name, year, month) %>%
  summarise(
    # Heti átlagos fertőzések és COVID-halálozások 100 000 főre
    cases_pc = sum(new_cases_per_million, na.rm = TRUE) /
      days_in_month(first(date)) * 7 / 10,
    
    covid_mort_pc = sum(new_deaths_per_million, na.rm = TRUE) /
      days_in_month(first(date)) * 7 / 10,
    
    # Havi átlagos kórházban ápolt COVID-betegek száma 100 000 főre (OWID)
    hosp_pc = if (all(is.na(hosp_patients_per_million))) {
      NA_real_
    } else {
      mean(hosp_patients_per_million, na.rm = TRUE) / 10
    },
    
    stringency = mean(stringency_index, na.rm = TRUE),
    aged_65_older = first(na.omit(aged_65_older)),
    .groups = "drop"
  )

# 2.2. Átoltottsági adatok – ECDC

ecdc_url <- "https://opendata.ecdc.europa.eu/covid19/vaccine_tracker/csv/data.csv"

ecdc_vax <- read_csv(ecdc_url, show_col_types = FALSE)

# Heti kumulált teljes átoltottság
ecdc_weekly <- ecdc_vax %>%
  filter(
    ReportingCountry %in% eu27,
    Region == ReportingCountry,
    TargetGroup == "ALL"
  ) %>%
  mutate(
    year = as.integer(substr(YearWeekISO, 1, 4)),
    week = as.integer(sub(".*W", "", YearWeekISO)),
    
    # Egydózisú Janssen és kétdózisú vakcinák
    completed = if_else(Vaccine == "JANSS", FirstDose, SecondDose)
  ) %>%
  filter(year %in% 2020:2022) %>%
  group_by(ReportingCountry, year, week) %>%
  summarise(
    completed = sum(completed, na.rm = TRUE),
    population = first(Population),
    .groups = "drop"
  ) %>%
  arrange(ReportingCountry, year, week) %>%
  group_by(ReportingCountry) %>%
  mutate(
    vax_full = cumsum(completed) / population * 100,
    date = iso_het_kozepe(year, week)
  ) %>%
  ungroup()

# Havi utolsó rendelkezésre álló átoltottság
ecdc_monthly <- ecdc_weekly %>%
  mutate(year = year(date), month = month(date)) %>%
  group_by(ReportingCountry, year, month) %>%
  summarise(
    vax_full = last(vax_full),
    .groups = "drop"
  ) %>%
  rename(geo = ReportingCountry)


# 2.3. OWID és ECDC adatok összekapcsolása

owid_monthly <- owid_monthly %>%
  left_join(ecdc_monthly, by = c("geo", "year", "month")) %>%
  mutate(
    # Oltási programok előtti átoltottság: 0%
    vax_full = if_else(year == 2020 & is.na(vax_full),
                       0, vax_full)
  )

# 2.4. Magyar kórházi állományi adatok (COVID-19 Data Hub -> napi interpoláció -> havi átlag)
hu_hosp_monthly <- read_csv(
  "https://storage.covid19datahub.io/country/HUN.csv",
  col_select = any_of(c("date", "hosp", "administrative_area_level")),
  show_col_types = FALSE
) %>%
  filter(administrative_area_level == 1) %>%
  transmute(datum = as.Date(date), korhazban = as.numeric(hosp)) %>%
  filter(!is.na(datum), !is.na(korhazban), year(datum) %in% 2020:2022) %>%
  group_by(datum) %>%
  summarise(korhazban = mean(korhazban), .groups = "drop") %>%
  complete(datum = seq(min(datum), max(datum), by = "day")) %>%
  mutate(
    eredeti = !is.na(korhazban),
    korhazban_interp = approx(
      x = which(eredeti),
      y = korhazban[eredeti],
      xout = row_number(),
      rule = 1
    )$y,
    year  = year(datum),
    month = month(datum)
  ) %>%
  group_by(year, month) %>%
  summarise(
    hu_hosp_avg = mean(korhazban_interp, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(geo = "HU")

# 2.5. Magyar kórházi adatok beillesztése az OWID-panelbe (100 000 lakosra vetítve)
owid_monthly <- owid_monthly %>%
  left_join(pop_clean, by = c("geo", "year")) %>%
  left_join(hu_hosp_monthly, by = c("geo", "year", "month")) %>%
  mutate(
    hosp_pc = if_else(
      geo == "HU" & is.na(hosp_pc) & !is.na(hu_hosp_avg),
      hu_hosp_avg / pop * 100000,
      hosp_pc
    )
  ) %>%
  select(-pop, -hu_hosp_avg)

# ==============================================================================
# 3. AZ ELEMZÉSI PANEL FELÉPÍTÉSE (df_eu27)
# ==============================================================================
#3.1
df_eu27 <- excess_weekly %>%
  group_by(geo, year, month, ym_date, ym_index, wave) %>%
  summarise(
    deaths_w_avg = mean(deaths, na.rm = TRUE),
    excess_deaths_w_avg = mean(excess_deaths, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_clean, by = c("geo", "year")) %>%
  left_join(strukturalis_2019, by = "geo") %>%
  left_join(owid_monthly, by = c("geo", "year", "month")) %>%
  mutate(
    pop_akt = pop,
    
    # Heti átlagos többlethalálozás 100 000 lakosra
    excess_mort_rate = excess_deaths_w_avg / pop_akt * 100000,
    
    hu_dummy = if_else(geo == "HU", 1L, 0L),
    wave = factor(wave)
  ) %>%
  arrange(geo, ym_index) %>%
  group_by(geo) %>%
  mutate(
    vax_lag1 = dplyr::lag(vax_full, 1, default = 0),
    stringency_lag1 = dplyr::lag(stringency, 1),
    mean_stringency = mean(stringency, na.rm = TRUE),
    mean_cases = mean(cases_pc, na.rm = TRUE),
    mean_vax_lag1 = mean(vax_lag1, na.rm=TRUE)
  ) %>%
  ungroup()
write_csv(df_eu27, "df_eu27.csv")

##########

#Formális panel-ellenőrzés
p_df <- pdata.frame(df_eu27, index = c("geo", "ym_index"))
pdim(p_df)
cat("Kiegyensúlyozott panel?:", is.pbalanced(p_df), "\n\n")

#3.2 Multikollinearitás vizsgálata
library(car)

#2019-es strukturális változók korrelációja (CSAK 27 soron, 1 sor / ország)
korr_strukt <- df_eu27 %>%
  distinct(geo, beds_2019, doctors_2019, nurses_2019,
           mort_2019_TRT, health_exp_2019, aged_65_older) %>%
  select(-geo) %>%
  cor() %>%
  round(2)

print(korr_strukt)

#Időben változó mutatók korrelációja (teljes panelen)
korr_ido <- df_eu27 %>%
  select(excess_mort_rate, covid_mort_pc, cases_pc, vax_lag1, stringency_lag1) %>%
  cor(use = "pairwise.complete.obs") %>%
  round(2)

print(korr_ido)

#VIF-ellenőrzés az összes jelölt magyarázóváltozóra egyszerre
#(Itt látszik meg egyből, melyik változók fedik egymást a legjobban; VIF > 5 már bajos)
vif_teszt <- lm(
  excess_mort_rate ~ cases_pc + vax_lag1 + stringency_lag1 +
    beds_2019 + doctors_2019 + nurses_2019 +
    mort_2019_TRT + health_exp_2019 + aged_65_older,
  data = df_eu27
)
print(round(vif(vif_teszt), 2))

#3.3 WITHIN VS. BETWEEN VARIANCIA (mi mozog időben, mi állandó)
pvar(p_df[, c("excess_mort_rate", "cases_pc", "vax_lag1", "stringency_lag1",
              "beds_2019", "doctors_2019", "nurses_2019",
              "mort_2019_TRT", "health_exp_2019", "aged_65_older")])

#3.4 ELOSZLÁSOK ÉS EXTRÉM ÉRTÉKEK (Omikron-kiugrás és ferdeség ellenőrzése)
print(summary(df_eu27[, c("excess_mort_rate", "covid_mort_pc",
                          "cases_pc", "vax_lag1", "stringency_lag1")]))

df_eu27 %>%
  distinct(geo, beds_2019, doctors_2019, nurses_2019,
           mort_2019_TRT, health_exp_2019, aged_65_older) %>%
  select(-geo) %>%
  summary() %>%
  print()

#3.5 KERESZTMETSZETI FÜGGŐSÉG (Pesaran CD-teszt)
#(Ha p < 0.05, a 27 ország együtt mozog időben -> indokolja az idő-fixhatást / hullám-dummykat)
m_alap_fe <- plm(
  excess_mort_rate ~ cases_pc + vax_lag1 + stringency_lag1,
  data = df_eu27, index = c("geo", "ym_index"),
  model = "within", effect = "individual"
)
print(pcdtest(m_alap_fe, test = "cd"))

# ==============================================================================
# 4. ÖKONOMETRIAI BECSLÉSEK
# ==============================================================================

# ==============================================================================
# 4.1 H1: A JELENSÉG IGAZOLÁSA – MAGYAR TÖBBLETHALÁLOZÁSI ELTÉRÉS (OK-VÁLTOZÓK NÉLKÜL)
# ==============================================================================

# --- A) H1/a: Nyers magyar többlet a 3 év átlagában (csak hullám-kontrollal) ---
# Mivel a hu_dummy időben állandó, within (fixhatású) modellben kiesne,
# ezért itt Pooled OLS és Random Effects (RE) modellek között választunk


# Pooled OLS modell
h1_re_pool <- plm(
  excess_mort_rate ~ hu_dummy + relevel(factor(wave), ref="2_2020_nyar"),
  data = df_eu27, index = c("geo", "ym_index"), model = "pooling"
)
coeftest(h1_re_pool, vcov. = vcovHC(h1_re_pool, method = "arellano"))

# Fixhatású becslés (within)
h1_sima_within <- plm(
  excess_mort_rate ~ hu_dummy + relevel(factor(wave), ref = "2_2020_nyar"),
  data = df_eu27, index = c("geo", "ym_index"), model = "within"
)

#Pooled OLS és within modell összehasonlítása
pFtest(h1_sima_within, h1_re_pool)
#p-érték szinte 0, tehát a within modell a jobb

# Random hatású becslés (RE)
h1_egyszeru_re <- plm(
  excess_mort_rate ~ hu_dummy + relevel(factor(wave), ref="2_2020_nyar"),
  data = df_eu27, index = c("geo", "ym_index"), model = "random"
)

# Random Effects és Within modell összehasonlítása (Hausman teszt)
phtest(h1_sima_within, h1_egyszeru_re)
#p-érték 1, tehát a random hatású becslés konzisztens és hatásosabb,
#mint a within

# heteroszkedaszticitás vizsgálata
bptest(h1_egyszeru_re)
# p-érték szinte 0 (p = 6.44e-09), tehát heteroszkedasztikus a modell hibatagja

# autokorreláció vizsgálata
pbgtest(h1_egyszeru_re, order = 1)
pbgtest(h1_egyszeru_re, order = 2)
# p-értékek szinte 0 (p < 2.2e-16), első- és másodrendű autokorreláció is van
# dinamikus panelmodellt itt sem építünk (T > N, és eltorzítaná a kutatási kérdést)

# keresztmetszeti függőség vizsgálata (Pesaran CD)
pcdtest(h1_egyszeru_re, test = "cd")
# z = 21.528, p < 2,2e-16 -> erős keresztmetszeti függőség van!
# oka: a 7 durva hullám-dummy nem szűri ki teljesen a havi szintű közös mozgást
# ezért Arellano SE mellett a keresztmetszeti függőségre is robusztus Driscoll–Kraay SE (vcovSCC) szükséges

# végső H1/a modell: Random Effects becslés Arellano-féle robusztus és Driscoll–Kraay SE-vel
summary(h1_egyszeru_re)
coeftest(h1_egyszeru_re, vcov. = vcovHC(h1_egyszeru_re, method = "arellano"))
coeftest(h1_egyszeru_re, vcov. = vcovSCC(h1_egyszeru_re))
# a 36 hónap együttes átlagában a hu_dummy pozitív (+0,356), de egyik SE-vel sem szignifikáns
# (Arellano p = 0,140; a CD miatt mérvadó Driscoll–Kraay p = 0,799)
# oka: a kedvező (2020 tavasz) és a súlyos csúcsidőszakok átlagban kioltják egymást
# DK hibával EU-szinten is pontosan a 3 nagy hullám (3., 4., 6.) erősen szignifikáns (p < 0,01),
# míg a 5. és 7. időszak csak 10%-on határeset (p = 0,050 és 0,056)
# ezért nem elég a 3 éves átlag, hullámokra bontva (H1/b) kell megvizsgálni a magyar eltérést

# --- B) H1/b: Tiszta hullámonkénti magyar eltérés (TWFE, ok-változók nélkül) ---

# Pooled OLS modell
h1_pooled <- plm(
  excess_mort_rate ~ hu_dummy * relevel(factor(wave), ref = "2_2020_nyar"),
  data = df_eu27, index = c("geo", "ym_index"), model = "pooling"
)

# Fixhatású becslés (within)
h1_within <- plm(
  excess_mort_rate ~ hu_dummy * relevel(factor(wave), ref = "2_2020_nyar"),
  data = df_eu27, index = c("geo", "ym_index"), model = "within"
)

# Pooled OLS és within modell összehasonlítása
pFtest(h1_within, h1_pooled)
# p-érték szinte 0 (p = 1.06e-13), tehát nem elég a Pooled OLS, within modell jobb

# Random hatású becslés
h1_random <- plm(
  excess_mort_rate ~ hu_dummy * relevel(factor(wave), ref = "2_2020_nyar"),
  data = df_eu27, index = c("geo", "ym_index"), model = "random"
)

# Hausman-teszt: Fix hatás vagy random hatás
phtest(h1_within, h1_random)
# p = 1 (chisq ~ 0): kiegyensúlyozott panelben kizárólag determinisztikus dummyknál
#Random hatású becslést mondja a teszt
# a FE és a RE együtthatók matematikailag azonosak; a TWFE-t az idő-fix hatások tesztje indokolja

# Kétirányú fixhatású becslés (TWFE)
h1_egyszeru_twfe <- plm(
  excess_mort_rate ~ hu_dummy * relevel(factor(wave), ref = "2_2020_nyar"),
  data = df_eu27, index = c("geo", "ym_index"), model = "within", effect = "twoways"
)

# TWFE és Pooled OLS modell összehasonlítása
pFtest(h1_egyszeru_twfe, h1_pooled)
# p-érték szinte 0 (p < 2.2e-16), léteznek szignifikáns egyedi és/vagy idő-fix hatások
# a TWFE modell jobb, mint a Pooled OLS

# TWFE és within modell összehasonlítása
pFtest(h1_egyszeru_twfe, h1_within)
# p-érték szinte 0 (p < 2.2e-16), a hullám-dummyk mellett is szignifikánsak a havi idő-fix hatások
# a TWFE modell jobban illeszkedik

# heteroszkedaszticitás vizsgálata
bptest(h1_egyszeru_twfe)
# p-érték szinte 0 (p = 1.62e-06), tehát heteroszkedasztikus a modell hibatagja

# autokorreláció vizsgálata
pbgtest(h1_egyszeru_twfe, order = 1)
pbgtest(h1_egyszeru_twfe, order = 2)
# p-értékek szinte 0 (p < 2.2e-16), első- és másodrendű autokorreláció van a hibákban

# keresztmetszeti függőség vizsgálata (Pesaran CD)
pcdtest(h1_egyszeru_twfe, test = "cd")
# p = 0,673 > 0,05, tehát nincs keresztmetszeti függőség
# a havi idő-fix hatások teljesen kiszűrték az országok közös járványdinamikáját

# végső H1/b modell: kétirányú fixhatású becslés Arellano-féle robusztus standard hibákkal
summary(h1_egyszeru_twfe)
coeftest(h1_egyszeru_twfe, vcov. = vcovHC(h1_egyszeru_twfe, method = "arellano"))
# referenciaidőszak: a nyugodt 2020-as nyár (2_2020_nyar)
# 2020 tavasz (1. hullám): -0,67 (p = 0,049) -> Magyarország szignifikánsan jobban teljesített az EU-nál
# 2020 ősz–tél (3. hullám): +3,71 (p < 0,001) -> súlyos magyar többlethalálozási kiugrás
# 2021 tavasz, Alfa (4. hullám): +5,31 (p < 0,001) -> a legnagyobb magyar eltérés (még alap SE-vel is szignifikáns)
# 2021 nyár (5. hullám): -0,28 (p = 0,343) -> nincs szignifikáns eltérés
# 2021 ősz – 2022 tavasz (6. hullám): +1,51 (p = 0,009) -> ismét szignifikáns magyar többlet
# 2022 máj.–dec. (7. hullám): +0,26 (p = 0,239) -> nincs szignifikáns eltérés
# H1 igazolva (hullámspecifikusan): a 3 nagy járványhullámban drasztikus magyar többlet volt,
# ezért indokolt továbbmenni az okok vizsgálatára (H2: vakcinák, H3: egészségügyi kapacitások)
# (megjegyzés: mivel egyetlen kezelt klaszter van, az Arellano SE alulbecsülhet -> H2-ben SCM placebo-teszt!)

# ==============================================================================
# 4.2 H2: VAKCINAHATÁS (2020–2022)
# ==============================================================================

#logaritmizált esetszám
df_eu27 <- df_eu27 %>%
  mutate(log_cases = log(cases_pc + 1))

#Pooled OLS modell
h2_pooled <- plm(excess_mort_rate ~ vax_lag1 + vax_lag1:hu_dummy+
                   log_cases + stringency_lag1, data = df_eu27,
                 index = c("geo", "ym_index"),
                 model = "pooling")

#Fixhatású becslés
h2_within <- plm(excess_mort_rate ~ vax_lag1 + vax_lag1:hu_dummy+
                   log_cases + stringency_lag1, data = df_eu27,
                 index = c("geo", "ym_index"),
                 model = "within")

#Pooled OLS és within modell összehasonlítása
pFtest(h2_within, h2_pooled)
#p-érték szinte 0, tehát nem elég a pooled OLS, within modell jobb

#Random hatású becslés
h2_random <- plm(excess_mort_rate ~ vax_lag1 + vax_lag1:hu_dummy+
                   log_cases + stringency_lag1, data = df_eu27,
                 index = c("geo", "ym_index"),
                 model = "random")

#Hausman teszt: Fix hatás vagy random hatás
phtest(h2_within, h2_random)
#fix a jobb

#Kétirányú fixhatású becslés
h2_twfe <- plm(excess_mort_rate ~ vax_lag1 + vax_lag1:hu_dummy+
                 log_cases + stringency_lag1, data = df_eu27,
               index = c("geo", "ym_index"),
               model = "within",
               effect = "twoways")

#TWFE és Pooled OLS modell összehasonlítása
pFtest(h2_twfe, h2_pooled)
#p-érték 0, tehát léteznek szignifikáns egyed és/vagy idő fixhatások
#TWFE modell a jobb

#TWFE és within modell összehasonlítása
pFtest(h2_twfe, h2_within)
#p-érték 0, tehát van szignifikáns idő fixhatás az egyedi ország
#fixhatások mellett is
#TWFE modell jobban illeszkedik

#heteroszkedaszticitás vizsgálata
bptest(h2_twfe)
#p-érték szinte 0, tehát heteroszkedasztikus a modell hibatagja

#autokorreláció vizsgálata
pbgtest(h2_twfe, order = 1)
pbgtest(h2_twfe, order = 2)
#az idioszinkratikus hibatagban van első- és másodrendű autokorreláció
#de nem építünk dinamikus panelmodelleket
#mert nem igaz, hogy N sokkal nagyobb, mint T
#továbbá eltorzítaná a kutatási kérdést

#keresztmetszeti függőség vizsgálata (Pesaran CD)
pcdtest(h2_twfe, test = "cd")
#p = 0,1494 > 0,05, tehát nem maradt szignifikáns keresztmetszeti függőség a hibákban
#elég az Arellano-féle korrigált standard hiba

#végső modell: kétirányú fixhatású becslés
#Arellano-féle robusztus standard hibákat használunk
#mert ez korrigál a heteroszkedaszticitásra és autokorrelációra
summary(h2_twfe)
coeftest(h2_twfe, vcov. = vcovHC(h2_twfe, method = "arellano"))
#vakcinák halálozáscsökkentő hatása szignifikáns
#esetszám logaritmusa is szignifikáns
#korlátozások rövid távú havi szigorításának nincs szignifikáns többlethatása
#interakció 10%-on szignifikáns NEGATÍV előjellel
#TWFE modell alapján nem mutatható ki magyar vakcinahátrány
#ezt a Szintetikus kontroll módszerrel is megvizsgáljuk

# ==============================================================================
# 4.3 H2: SZINTETIKUS KONTROLL (SCM) + PLACEBO-TESZT + BLOKK-BOOTSTRAP 95% CI
# ==============================================================================

#időablak beállítása
eleje       <- 1   #2020. január
vege        <- 36  #2022. december
beavatkozas <- 13  #2021. január

T_hossz        <- length(eleje:vege)
tanitas_ablak  <- eleje:beavatkozas
tanitas_kozepe <- round((beavatkozas + eleje) / 2) #7: 2020. július

#SCM adatbázis előkészítése
#kiegyensúlyozott panel kell
#medián imputálásra nincs sükség, mert az adatbázis hiánymentes
szuk_adat <- df_eu27 %>%
  filter(
    ym_index >= eleje & ym_index <= vege,
    !is.na(excess_mort_rate),
    !is.na(country_name)
  ) %>%
  group_by(country_name) %>%
  filter(n() == T_hossz) %>%
  ungroup()

#beavatkozás dátum
beavatkozas_datum <- szuk_adat %>%
  filter(ym_index == beavatkozas) %>%
  pull(ym_date) %>%
  first()
beavatkozas_datum <- as.Date(beavatkozas_datum)

#szintetikus kontroll modell becslése
szintetikus_kontroll <- szuk_adat %>%
  synthetic_control(outcome = excess_mort_rate,
                    unit = country_name,
                    time = ym_index,
                    i_unit = "Hungary",
                    i_time = beavatkozas,
                    generate_placebos = TRUE) %>%
  #strukturális és járványügyi prediktorok a tanítási ablak átlagában
  generate_predictor(time_window = tanitas_ablak,
                     avg_stringency = mean(stringency, na.rm = TRUE),
                     avg_log_cases = mean(log_cases, na.rm = TRUE),
                     share_65plus = mean(aged_65_older, na.rm = TRUE),
                     mort_trt = mean(mort_2019_TRT, na.rm = TRUE),
                     hosp_beds = mean(beds_2019, na.rm = TRUE),
                     nurses = mean(nurses_2019, na.rm = TRUE),
                     doctors = mean(doctors_2019, na.rm = TRUE)) %>%
  #az eredményváltozó pályapontjai (eleje, közepe, 2020. őszi-téli csúcs, vége)
  generate_predictor(time_window = eleje,
                     mort_eleje = mean(excess_mort_rate, na.rm = TRUE)) %>%
  generate_predictor(time_window = tanitas_kozepe,
                     mort_kozep = mean(excess_mort_rate, na.rm = TRUE)) %>%
  generate_predictor(time_window = 11,
                     mort_2020_nov = mean(excess_mort_rate, na.rm = TRUE)) %>%
  generate_predictor(time_window = 12,
                     mort_2020_dec = mean(excess_mort_rate, na.rm = TRUE)) %>%
  generate_predictor(time_window = beavatkozas,
                     mort_vege = mean(excess_mort_rate, na.rm = TRUE)) %>%
  generate_weights(optimization_window = tanitas_ablak,
                   margin_ipop = 0.02,
                   bound_ipop = 6,
                   sigf_ipop = 7) %>%
  generate_control()

#mennyik lettek a v_m prediktorsúlyok?
grab_predictor_weights(szintetikus_kontroll) %>%
  arrange(desc(weight))
#a prediktorsúlyok nagy része a 2020 végi-2021 eleji halálozási dinamika

#mennyik lettek a w_j országsúlyok? (donor országok)
sulyok <- grab_unit_weights(szintetikus_kontroll)
sulyok %>% filter(weight > 0.01) %>% arrange(desc(weight))
#a szintetikus Magyarország az alábbi országok konvex kombinációja:
#Bulgária, Finnország, Franciaország, Lettország, Lengyelország

#prediktor-illeszkedési tábla (Valós vs. Szintetikus vs. EU-átlag)
grab_balance_table(szintetikus_kontroll)
#szintetikus Magyarország egyedül nyáron tér el egy kicsit a valóditól

#valós és szintetikus pálya táblázata
szintetikus_palya <- grab_synthetic_control(szintetikus_kontroll)
szintetikus_palya

#alap trendábra
ggplot(szintetikus_palya, aes(x = time_unit)) +
  geom_line(aes(y = real_y,  linetype = "Valós Magyarország")) +
  geom_line(aes(y = synth_y, linetype = "Szintetikus Magyarország")) +
  scale_linetype_manual(values = c("Valós Magyarország" = "solid", "Szintetikus Magyarország" = "dashed")) +
  geom_vline(xintercept = beavatkozas, linetype = "dotted") +
  labs(x = "Hónap indexe (1 = 2020. jan.)", y = "Heti átlagos többlethalálozás / 100 ezer fő", linetype = NULL) +
  theme_minimal()

#diagnosztika: placebo-teszt és post/pre rmse arány
placebok <- grab_synthetic_control(szintetikus_kontroll, placebo = TRUE) %>%
  group_by(.id, .placebo) %>%
  summarise(rmse_pre = sqrt(mean((real_y - synth_y)[time_unit <= beavatkozas]^2)),
            rmse_post = sqrt(mean((real_y - synth_y)[time_unit > beavatkozas]^2)),
            .groups = "drop") %>%
  mutate(arany = rmse_post / rmse_pre) %>%
  arrange(desc(arany))
print(placebok, n = 10)
#Magyarország beavatkozás előtti hibája nagyon alacsony, a töréspont után
#jelentősen megnőtt
#csak 3. helyen végzett a 27 EU-tagállamból
#ez azt jelenti, hogy az eltérés a teljes időszakon
#statisztikailag nem szignifikáns 5%-on
#tartós negatív vakcinahatás nem igazolható

#beépített tidysynth szignifikancia-tábla (MSPE-arány és Fisher p-érték)
grab_significance(szintetikus_kontroll)

#blokkosított bootstrap
#random módon a donor országokat megkeverjük visszatevéssel,
#újrageneráljuk a szintetikus pályát B = 1000-szer, és ebből szerkesztünk 95%-os CI-t.
pred_df <- szuk_adat %>%
  group_by(country_name) %>%
  summarise(avg_stringency = mean(stringency[ym_index %in% tanitas_ablak], na.rm = TRUE),
            avg_log_cases = mean(log_cases[ym_index %in% tanitas_ablak], na.rm = TRUE),
            share_65plus = mean(aged_65_older[ym_index %in% tanitas_ablak], na.rm = TRUE),
            mort_trt = mean(mort_2019_TRT[ym_index %in% tanitas_ablak], na.rm = TRUE),
            hosp_beds = mean(beds_2019[ym_index %in% tanitas_ablak], na.rm = TRUE),
            nurses = mean(nurses_2019[ym_index %in% tanitas_ablak], na.rm = TRUE),
            doctors = mean(doctors_2019[ym_index %in% tanitas_ablak], na.rm = TRUE),
            mort_eleje = mean(excess_mort_rate[ym_index == eleje], na.rm = TRUE),
            mort_kozep = mean(excess_mort_rate[ym_index == tanitas_kozepe], na.rm = TRUE),
            mort_2020_nov = mean(excess_mort_rate[ym_index == 11], na.rm = TRUE),
            mort_2020_dec = mean(excess_mort_rate[ym_index == 12], na.rm = TRUE),
            mort_vege = mean(excess_mort_rate[ym_index == beavatkozas], na.rm = TRUE),
            .groups = "drop")

X_all <- scale(as.matrix(pred_df[, -1]))
rownames(X_all) <- pred_df$country_name

#a tidysynth által becsült v_m súlyok (V diagonális mátrix)
v_df <- grab_predictor_weights(szintetikus_kontroll)
v_weights <- v_df$weight[match(colnames(X_all), v_df$variable)]
v_weights[is.na(v_weights)] <- 1 / ncol(X_all)
V_mat <- diag(v_weights)

Y_wide <- szuk_adat %>%
  select(ym_index, country_name, excess_mort_rate) %>%
  pivot_wider(names_from = country_name, values_from = excess_mort_rate) %>%
  arrange(ym_index)

y_hu <- Y_wide$Hungary
donor_nevek <- setdiff(colnames(Y_wide), c("ym_index", "Hungary"))
Y0_full <- as.matrix(Y_wide[, donor_nevek])
X1 <- X_all["Hungary", ]
X0_full <- t(X_all[donor_nevek, ])

set.seed(2026)
B_boot <- 1000
J <- length(donor_nevek)
boot_synth <- matrix(NA_real_, nrow = T_hossz, ncol = B_boot)
boot_gap <- matrix(NA_real_, nrow = T_hossz, ncol = B_boot)

#konvex kombinációs korlátok: sum(w_j) = 1 és minden w_j >= 0
Amat <- cbind(rep(1, J), diag(J))
bvec <- c(1, rep(0, J))

for (b in 1:B_boot) {
  idx <- sample.int(J, size = J, replace = TRUE)
  X0_b <- X0_full[, idx, drop = FALSE]
  Y0_b <- Y0_full[, idx, drop = FALSE]
  
  Dmat <- t(X0_b) %*% V_mat %*% X0_b + diag(1e-6, J)
  dvec <- as.vector(t(X0_b) %*% V_mat %*% X1)
  
  qp <- solve.QP(Dmat, dvec, Amat, bvec, meq = 1)
  w_b <- pmax(qp$solution, 0)
  w_b <- w_b / sum(w_b)
  
  boot_synth[, b] <- as.vector(Y0_b %*% w_b)
  boot_gap[, b] <- y_hu - boot_synth[, b]
}

scm_ci_df <- szintetikus_palya %>%
  arrange(time_unit) %>%
  left_join(szuk_adat %>% filter(country_name == "Hungary") %>%
              select(ym_index, ym_date),by = c("time_unit" = "ym_index")) %>%
  mutate(gap = real_y - synth_y,
         synth_ci_low = apply(boot_synth, 1, quantile, probs = 0.025, na.rm = TRUE),
         synth_ci_high = apply(boot_synth, 1, quantile, probs = 0.975, na.rm = TRUE),
         gap_ci_low = apply(boot_gap, 1, quantile, probs = 0.025, na.rm = TRUE),
         gap_ci_high = apply(boot_gap, 1, quantile, probs = 0.975, na.rm = TRUE))

scm_ci_df$ym_date <- as.Date(
  scm_ci_df$ym_date,
  format = "%Y-%m-%d"
)

#egységes téma a két ábrához
tema_prezentacio <- theme_minimal(base_size = 14)+
  theme(plot.title.position = "plot",
        plot.title = element_text(face = "bold", size = 18, color = "#0F172A", margin = margin(b = 4)),
        plot.subtitle = element_text(size = 12.5, color = "#475569", margin = margin(b = 14)),
        plot.caption = element_text(size = 10, color = "#64748B", hjust = 0, margin = margin(t = 12)),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 12.5, face = "bold", color = "#1E293B", margin = margin(r = 10)),
        axis.text = element_text(size = 11.5, color = "#334155"),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(color = "#E2E8F0", linewidth = 0.5),
        legend.position = "top",
        legend.justification = "left",
        legend.title = element_blank(),
        legend.text = element_text(size = 12, color = "#1E293B"),
        legend.key.width = unit(1.6, "cm"),
        legend.margin = margin(b = 6),
        plot.margin = margin(16, 18, 12, 14))

#magyar, rendszerfüggetlen féléves tengelyfeliratok
datum_tores <- seq(as.Date("2020-01-01"), as.Date("2023-01-01"), by = "6 months")
datum_cimke <- c("2020\njan.", "2020\njúl.", "2021\njan.", "2021\njúl.",
                 "2022\njan.", "2022\njúl.", "2023\njan.")

#1. ÁBRA: Valós vs. Szintetikus Magyarország + 95% Blokk-Bootstrap CI
p_scm_palya <- ggplot(scm_ci_df, aes(x = ym_date))+
  #halvány háttérsáv a tanítási ablaknak (2020. jan. – 2021. jan.)
  annotate("rect",
           xmin = min(scm_ci_df$ym_date), xmax = beavatkozas_datum,
           ymin = -Inf, ymax = Inf,
           fill = "#F1F5F9", alpha = 0.75)+
  #0-vonal és a beavatkozás függőleges törésvonala
  geom_hline(yintercept = 0, color = "#94A3B8", linewidth = 0.5)+
  geom_vline(xintercept = beavatkozas_datum, linetype = "dashed", color = "#334155", linewidth = 0.8)+
  #95%-os blokk-bootstrap konfidencia-sáv
  geom_ribbon(aes(ymin = synth_ci_low, ymax = synth_ci_high,
                  fill = "95% blokk-bootstrap CI"), alpha = 0.20)+
  #Szintetikus és Valós Magyarország görbéi
  geom_line(aes(y = synth_y, color = "Szintetikus Magyarország",
                linetype = "Szintetikus Magyarország"), linewidth = 1.15)+
  geom_line(aes(y = real_y, color = "Valós Magyarország",
                linetype = "Valós Magyarország"), linewidth = 1.35)+
  #felső szakaszfeliratok
  annotate("text",
           x = min(scm_ci_df$ym_date) + as.numeric(beavatkozas_datum - min(scm_ci_df$ym_date)) / 2,
           y = Inf, label = "Tanítási ablak",
           vjust = 1.6, size = 4.2, fontface = "bold", color = "#475569")+
  annotate("text",
           x = beavatkozas_datum + 18, y = Inf,
           label = "Keleti vakcinák bevezetése (2021. febr.-tól) →",
           hjust = 0, vjust = 1.6, size = 4.2, fontface = "bold", color = "#1E293B")+
  scale_color_manual(name = NULL,
                     breaks = c("Valós Magyarország", "Szintetikus Magyarország"),
                     values = c("Valós Magyarország" = "#0F2942",
                                "Szintetikus Magyarország" = "#D95F02"))+
  scale_linetype_manual(name = NULL,
                        breaks = c("Valós Magyarország", "Szintetikus Magyarország"),
                        values = c("Valós Magyarország" = "solid",
                                   "Szintetikus Magyarország" = "longdash"))+
  scale_fill_manual(values = c("95% blokk-bootstrap CI" = "#D95F02"))+
  scale_x_date(breaks = datum_tores, labels = datum_cimke, expand = expansion(mult = c(0.01, 0.02)))+
  scale_y_continuous(expand = expansion(mult = c(0.06, 0.14)))+
  labs(title = "Magyarország és a Szintetikus Kontroll többlethalálozása",
       subtitle = "Heti átlagos többlethalálozás 100 000 lakosra vetítve | 1000 replikációs donor-blokk bootstrap 95% CI",
       y = "Többlethalálozás (fő / hét / 100 000 fő)",
       caption = "Forrás: saját szerkesztés")+
  tema_prezentacio
print(p_scm_palya)

#2. ÁBRA: Különbségpálya (Valós − Szintetikus) + szignifikáns hónapok kiemelése
scm_gap_df <- scm_ci_df %>%
  mutate(szign_statusz = case_when(
    ym_date > beavatkozas_datum & gap_ci_low  > 0 ~ "Szignifikánsan magasabb (p < 0,05)",
    ym_date > beavatkozas_datum & gap_ci_high < 0 ~ "Szignifikánsan alacsonyabb (p < 0,05)",
    TRUE ~ NA_character_))

p_scm_gap <- ggplot(scm_gap_df, aes(x = ym_date))+
  #halvány háttérsáv a tanítási ablaknak
  annotate("rect",
           xmin = min(scm_gap_df$ym_date), xmax = beavatkozas_datum,
           ymin = -Inf, ymax = Inf,
           fill = "#F1F5F9", alpha = 0.75)+
  #kiemelt 0-vonal és beavatkozási törésvonal
  geom_hline(yintercept = 0, color = "#334155", linewidth = 0.7)+
  geom_vline(xintercept = beavatkozas_datum, linetype = "dashed", color = "#334155", linewidth = 0.8)+
  #95%-os konfidencia-sáv és a különbségpálya
  geom_ribbon(aes(ymin = gap_ci_low, ymax = gap_ci_high,
                  fill = "95% blokk-bootstrap CI"), alpha = 0.22)+
  geom_line(aes(y = gap), color = "#0F2942", linewidth = 1.25)+
  #szignifikáns poszt-időszaki hónapok kiemelése színes pontokkal
  geom_point(data = scm_gap_df %>% filter(!is.na(szign_statusz)),
             aes(y = gap, color = szign_statusz), size = 3.6)+
  #felső szakaszfeliratok
  annotate("text",
           x = min(scm_gap_df$ym_date) + as.numeric(beavatkozas_datum - min(scm_gap_df$ym_date)) / 2,
           y = Inf, label = "Tanítási ablak",
           vjust = 1.6, size = 4.2, fontface = "bold", color = "#475569")+
  annotate("text",
           x = beavatkozas_datum + 18, y = Inf,
           label = "Beavatkozás utáni eltérés (2021. febr.-tól) →",
           hjust = 0, vjust = 1.6, size = 4.2, fontface = "bold", color = "#1E293B")+
  scale_fill_manual(values = c("95% blokk-bootstrap CI" = "#3B82F6"))+
  scale_color_manual(values = c("Szignifikánsan magasabb (p < 0,05)"    = "#C92A2A",
                                "Szignifikánsan alacsonyabb (p < 0,05)" = "#0D9488"))+
  scale_x_date(breaks = datum_tores, labels = datum_cimke, expand = expansion(mult = c(0.01, 0.02)))+
  scale_y_continuous(expand = expansion(mult = c(0.08, 0.16)))+
  labs(title    = "Magyar többlethalálozási eltérés a Szintetikus Kontrolltól",
       subtitle = "Valós − Szintetikus különbségpálya | A színes pontok az 5%-on szignifikáns poszt-időszaki hónapokat jelölik",
       y        = "Eltérés (fő / hét / 100 000 fő)",
       caption  = "Forrás: saját szerkesztés")+
  tema_prezentacio
print(p_scm_gap)

#ábrák mentése
ggsave("scm_1_palya.png", p_scm_palya, width = 11, height = 6, dpi = 300, bg = "white")
ggsave("scm_2_gap.png", p_scm_gap, width = 11, height = 6, dpi = 300, bg = "white")

#ábrák értelmezése:
#a tanítási ablakban a két görbe szorosan együtt mozog
#2021 tavaszán van egy szignifikáns pozitív többlet, az alfa hullám csúcsán
#Magyarországon sokkal meredekebben ugrott meg a halálozás
#(oltási program eleje, védettség még nem alakult ki)
#2021 őszén és 2022 elején szignifikáns negatív eltérés
#a magasabb magyar átoltottság miatt jóval enyhébb hullámok,
#mint a nagyrészt Bulgáriából álló szintetikus kontrollban
#2022 nyár-ősz: két görbe összezár, különbség visszatér 0-ra

# ==============================================================================
# 4.4 H3: EGÉSZSÉGÜGYI RENDSZER SZERKEZETE ÉS KÓRHÁZI TERHELÉS
# ==============================================================================

# --- A) H3/a: Strukturális kapacitások (Mundlak CRE – Pooled -> RE -> Alap CRE -> Teljes CRE) ---
# Mivel a 2019-es strukturális változók (ápolók, ágyak, kezelhető halálozás) időben állandóak,
# a hagyományos within FE modellből kiesnének -> Mundlak-féle Correlated Random Effects (CRE) kell,
# amely az országátlagok (mean_*) bevonásával kezeli a nem megfigyelt országhatások korrelációját

# Pooled OLS modell
h3_pooled_sima <- plm(
  excess_mort_rate ~ hu_dummy + stringency_lag1 + cases_pc + vax_lag1 +
    mort_2019_TRT + nurses_2019 + beds_2019 + wave,
  data = df_eu27, index = c("geo", "ym_index"), model = "pooling"
)

# Sima within modell (Mundlak-átlagok nélkül)
h3_within_sima <- plm(
  excess_mort_rate ~ hu_dummy + stringency_lag1 + cases_pc + vax_lag1 +
    mort_2019_TRT + nurses_2019 + beds_2019 + wave,
  data = df_eu27, index = c("geo", "ym_index"), model = "within"
)

#Pooled OLS és within modell összehasonlítása
pFtest(h3_within_sima, h3_pooled_sima)
#Pooled OLS elég, nem kell within modell

# Mundlak CRE modellek (1. lépcső: kapacitások nélkül, 2. lépcső: ápolókkal és ágyakkal)
h3_cre_alap <- plm(
  excess_mort_rate ~ hu_dummy + stringency_lag1 + cases_pc + vax_lag1 +
    mort_2019_TRT + mean_stringency + mean_cases + mean_vax_lag1 + wave,
  data = df_eu27, index = c("geo", "ym_index"), model = "random"
)

h3_cre <- plm(
  excess_mort_rate ~ hu_dummy + stringency_lag1 + cases_pc + vax_lag1 +
    mort_2019_TRT + nurses_2019 + beds_2019 + mean_stringency + mean_cases + mean_vax_lag1 + wave,
  data = df_eu27, index = c("geo", "ym_index"), model = "random"
)

# Teljes Mundlak CRE vs. Pooled OLS (a Mundlak-csoportátlagok együttes szignifikanciája)
waldtest(h3_cre, h3_pooled_sima, vcov = function(x) vcovHC(x, method = "arellano"))
# p = 0.004 (1%-on szignifikáns): a csoportátlagok bevonása javít a Pooled OLS-en
# (kiszűri az országok eltérő tesztelési intenzitását)

# Teljes CRE és alap CRE összehasonlítása (kapacitások együttes szignifikanciája)
waldtest(h3_cre, h3_cre_alap, vcov = function(x) vcovHC(x, method = "arellano"))
# az ápolók és a kórházi ágyak együttesen erősen szignifikánsan javítják a modellt
# (alap Wald-teszt: Chisq = 28,69, p = szinte 0)

# heteroszkedaszticitás vizsgálata
bptest(h3_cre)
# p-érték szinte 0 (p < 2.2e-16), tehát heteroszkedasztikus a modell hibatagja

# autokorreláció vizsgálata
pbgtest(h3_cre, order = 1)
pbgtest(h3_cre, order = 2)
# p-értékek szinte 0 (p < 2.2e-16), első- és másodrendű autokorreláció is van a hibákban

# keresztmetszeti függőség vizsgálata (Pesaran CD)
pcdtest(h3_cre, test = "cd")
# z = 22,09, p < 2,2e-16 -> erős keresztmetszeti függőség a 7 hullám-dummy mellett is
# emiatt a Driscoll–Kraay SE (vcovSCC) a legszigorúbb és legmegbízhatóbb inferencia

# végső H3/a CRE becslések Arellano-féle robusztus és Driscoll–Kraay standard hibákkal
summary(h3_cre_alap)
coeftest(h3_cre_alap, vcov. = vcovHC(h3_cre_alap, method = "arellano"))
coeftest(h3_cre_alap, vcov. = vcovSCC(h3_cre_alap))
# kapacitások nélkül a járvány előtti kezelhető halálozás (mort_2019_TRT = +0,0135)
# Arellano SE-vel 0,1%-on (p < 0,001), a konzervatívabb DK SE-vel 10%-on (p = 0,071) szignifikáns

summary(h3_cre)
coeftest(h3_cre, vcov. = vcovHC(h3_cre, method = "arellano"))
coeftest(h3_cre, vcov. = vcovSCC(h3_cre))
# megjegyzés: a teljes modellben theta = 0 (egyedi véletlen variancia = 0,000),
# vagyis a 2019-es strukturális mutatók és a Mundlak-átlagok teljes egészében megfogták az ország-heterogenitást
# a két strukturális főhatás a szigorú Driscoll–Kraay SE-vel is teljesen robusztus marad:
# - nurses_2019 = -0,00196 (Arellano p < 0,001***; DK p = 0,00027***) -> a több ápoló erősen csökkenti a halálozást
# - beds_2019   = +0,00287 (Arellano p = 0,0008***; DK p = 0,034*)    -> az ágynehéz szerkezet magasabb halálozással jár
# - mort_2019_TRT elveszíti szignifikanciáját (Arellano p = 0,185; DK p = 0,484) -> a kapacitásszerkezet magyarázza meg
# - hu_dummy kondicionálisan negatív (-1,38; Arellano p < 0,001***; DK p = 0,0013**)
# - mean_cases negatív (Arellano p = 0,029*; DK p = 0,073.) -> kiszűri az országok közötti tesztelési különbségeket
# - az időben változó kontrollok (vax_lag1, cases_pc) DK SE mellett elveszítik szignifikanciájukat,
#   mivel a 7 hullám-dummy nem pótolja a havi fix hatásokat (ezeket ezért a H2 TWFE azonosítja tisztán)

# --- B) H3/b: Kórházi terhelés, fizikai eszközök vs. humán tőke (TWFE, 23 ország: OWID + HU) ---

# Pooled OLS modell
h3_pooled <- plm(
  excess_mort_rate ~ hosp_pc + hosp_pc:nurses_2019 + hosp_pc:beds_2019 +
    vax_lag1 + stringency_lag1,
  data = df_eu27, index = c("geo", "ym_index"), model = "pooling"
)

# Fixhatású becslés (within)
h3_within <- plm(
  excess_mort_rate ~ hosp_pc + hosp_pc:nurses_2019 + hosp_pc:beds_2019 +
    vax_lag1 + stringency_lag1,
  data = df_eu27, index = c("geo", "ym_index"), model = "within"
)

# Pooled OLS és within modell összehasonlítása
pFtest(h3_within, h3_pooled)
# p-érték szinte 0 (p = 1.59e-13), tehát nem elég a Pooled OLS, within modell jobb

# Random hatású becslés
h3_random <- plm(
  excess_mort_rate ~ hosp_pc + hosp_pc:nurses_2019 + hosp_pc:beds_2019 +
    vax_lag1 + stringency_lag1,
  data = df_eu27, index = c("geo", "ym_index"), model = "random"
)

# Hausman-teszt: Fix hatás vagy random hatás
phtest(h3_within, h3_random)
# p-érték szinte 0 (p = 1.12e-14), tehát a random hatású becslés nem konzisztens
# fix hatást mondja a teszt

# Kétirányú fixhatású becslés (TWFE)
h3_twfe <- plm(
  excess_mort_rate ~ hosp_pc + hosp_pc:nurses_2019 + hosp_pc:beds_2019 +
    vax_lag1 + stringency_lag1,
  data = df_eu27, index = c("geo", "ym_index"), model = "within", effect = "twoways"
)

# TWFE és Pooled OLS modell összehasonlítása
pFtest(h3_twfe, h3_pooled)
# p-érték szinte 0 (p < 2.2e-16), léteznek szignifikáns egyedi és/vagy idő-fix hatások
# a TWFE modell a jobb

# TWFE és within modell összehasonlítása
pFtest(h3_twfe, h3_within)
# p-érték szinte 0 (p < 2.2e-16), van szignifikáns idő-fix hatás az ország-fix hatások mellett is
# a TWFE modell jobban illeszkedik

# heteroszkedaszticitás vizsgálata
bptest(h3_twfe)
# p-érték szinte 0 (p < 2.2e-16), tehát heteroszkedasztikus a modell hibatagja

# autokorreláció vizsgálata
pbgtest(h3_twfe, order = 1)
pbgtest(h3_twfe, order = 2)
# p-értékek szinte 0 (p < 2.2e-16), első- és másodrendű autokorreláció is van a hibákban

# keresztmetszeti függőség vizsgálata (Pesaran CD)
pcdtest(h3_twfe, test = "cd")
# p = 0,011 < 0,05, tehát maradt szignifikáns keresztmetszeti függőség a hibákban
# emiatt az Arellano SE mellett a keresztmetszeti függőségre is robusztus Driscoll–Kraay SE (vcovSCC) a mérvadó

# végső H3/b modell (23 ország: 22 OWID + HU, N = 729) Arellano és Driscoll–Kraay SE-vel
summary(h3_twfe)
coeftest(h3_twfe, vcov. = vcovHC(h3_twfe, method = "arellano"))
coeftest(h3_twfe, vcov. = vcovSCC(h3_twfe))
# nagyon erős magyarázóerő (within R² = 0,726)
# a kórházi terhelés (hosp_pc) erősen szignifikáns (+0,187, Arellano p < 0,001, DK p < 0,001):
# 10 további kórházi beteg / 100 ezer fő hetente átlagosan +1,87 többlethalálozással jár
# a vax_lag1 (p = 0,95) és a stringency_lag1 (p = 0,45) elveszíti közvetlen szignifikanciáját
# -> mediációs mechanizmus: az oltás elsősorban a kórházba kerülés megelőzésén keresztül véd
# az ápoló-interakció (hosp_pc:nurses_2019) várt negatív előjelű, de nem szignifikáns (DK p = 0,567)
# az ágyszám-interakció (hosp_pc:beds_2019) pozitív, DK hibával 10%-on határesetben szignifikáns (p = 0,095)
# -> akut túlterhelésnél a sok fizikai ágy önmagában nem véd a halálozástól (összhangban a H3/a CRE-vel)

# ==============================================================================
# 5. PREZENTÁCIÓS ÁBRÁK (H1 ÉS H3) ÉS WORD-TÁBLÁZAT EXPORT
# ==============================================================================

# --- 5.1 H1 ÁBRA: Magyarország vs. EU-26 átlag (3., 4. és 6. kiugró hullám kiemelve) ---
h1_abra_df <- df_eu27 %>%
  mutate(
    ym_date = as.Date(ym_date),
    csoport = if_else(geo == "HU", "Magyarország", "EU-26 átlag (HU nélkül)")
  ) %>%
  group_by(ym_date, csoport) %>%
  summarise(ertek = mean(excess_mort_rate, na.rm = TRUE), .groups = "drop")

hullam_savok <- tibble::tribble(
  ~xmin,                  ~xmax,                  ~cimke,
  as.Date("2020-09-20"),  as.Date("2021-01-12"),  "3. hullám\n(+3,71***)",
  as.Date("2021-01-18"),  as.Date("2021-05-15"),  "4. hullám\n(+5,31***)",
  as.Date("2021-09-20"),  as.Date("2022-04-15"),  "6. hullám\n(+1,51**)"
) %>%
  mutate(x_kozep = xmin + (xmax - xmin) / 2)

p_h1_trend <- ggplot(h1_abra_df, aes(x = ym_date, y = ertek)) +
  geom_rect(
    data = hullam_savok,
    aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE, fill = "#FEE2E2", alpha = 0.55
  ) +
  geom_hline(yintercept = 0, color = "#94A3B8", linewidth = 0.5) +
  geom_line(aes(color = csoport, linetype = csoport), linewidth = 1.25) +
  geom_text(
    data = hullam_savok,
    aes(x = x_kozep, y = Inf, label = cimke),
    inherit.aes = FALSE, vjust = 1.35, size = 3.8, fontface = "bold", color = "#991B1B"
  ) +
  scale_color_manual(
    breaks = c("Magyarország", "EU-26 átlag (HU nélkül)"),
    values = c("Magyarország" = "#0F2942", "EU-26 átlag (HU nélkül)" = "#D95F02")
  ) +
  scale_linetype_manual(
    breaks = c("Magyarország", "EU-26 átlag (HU nélkül)"),
    values = c("Magyarország" = "solid", "EU-26 átlag (HU nélkül)" = "longdash")
  ) +
  scale_x_date(breaks = datum_tores, labels = datum_cimke, expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(expand = expansion(mult = c(0.06, 0.18))) +
  labs(
    title    = "Magyarország és az EU-26 heti átlagos többlethalálozása (2020–2022)",
    subtitle = "A halvány piros sávok a H1/b TWFE modellben szignifikánsan kiugró magyar járványhullámokat jelölik",
    y        = "Többlethalálozás (fő / hét / 100 000 fő)",
    caption  = "Forrás: Eurostat (demo_r_mwk_ts, demo_r_pjangrp3) alapján saját számítás. Zárójelben a H1/b TWFE eltérések (ref.: 2020 nyár)."
  ) +
  tema_prezentacio

print(p_h1_trend)
ggsave("h1_mo_vs_eu.png", p_h1_trend, width = 11, height = 6, dpi = 300, bg = "white")

# --- 5.2 H3 ÁBRA: 2019-es ágyszám–ápolószám térkép (átlagos többlethalálozással színezve) ---
h3_abra_df <- df_eu27 %>%
  group_by(geo) %>%
  summarise(
    beds_2019        = first(beds_2019),
    nurses_2019      = first(nurses_2019),
    atlag_tobblethal = mean(excess_mort_rate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(is_hu = geo == "HU")

med_beds   <- median(h3_abra_df$beds_2019, na.rm = TRUE)
med_nurses <- median(h3_abra_df$nurses_2019, na.rm = TRUE)

p_h3_kapacitas <- ggplot(h3_abra_df, aes(x = beds_2019, y = nurses_2019)) +
  # Alsó-jobb negyed halvány kiemelése (ágynehéz, ápolóhiányos struktúra)
  annotate("rect", xmin = med_beds, xmax = Inf, ymin = -Inf, ymax = med_nurses,
           fill = "#FEF2F2", alpha = 0.7) +
  geom_vline(xintercept = med_beds,   linetype = "dashed", color = "#64748B", linewidth = 0.6) +
  geom_hline(yintercept = med_nurses, linetype = "dashed", color = "#64748B", linewidth = 0.6) +
  geom_point(
    aes(fill = atlag_tobblethal, size = is_hu),
    shape = 21, color = "#0F172A", stroke = 0.9
  ) +
  # Magyarország külön hangsúlyozása külső gyűrűvel
  geom_point(
    data = h3_abra_df %>% filter(is_hu),
    shape = 21, size = 7.5, fill = NA, color = "#C92A2A", stroke = 1.6
  ) +
  {
    if (requireNamespace("ggrepel", quietly = TRUE)) {
      ggrepel::geom_text_repel(
        aes(label = geo, fontface = if_else(is_hu, "bold", "plain"),
            color = if_else(is_hu, "#C92A2A", "#1E293B")),
        size = 3.8, box.padding = 0.35, max.overlaps = 30, show.legend = FALSE
      )
    } else {
      geom_text(
        aes(label = geo, fontface = if_else(is_hu, "bold", "plain"),
            color = if_else(is_hu, "#C92A2A", "#1E293B")),
        nudge_y = 35, size = 3.6, show.legend = FALSE
      )
    }
  } +
  annotate("text", x = max(h3_abra_df$beds_2019), y = min(h3_abra_df$nurses_2019) - 20,
           label = "Ágynehéz, ápolóhiányos struktúra\n(magasabb sérülékenység)",
           hjust = 1, vjust = 0, size = 3.9, fontface = "bold", color = "#991B1B") +
  annotate("text", x = min(h3_abra_df$beds_2019), y = max(h3_abra_df$nurses_2019),
           label = "Korszerű, humánintenzív struktúra\n(több ápoló, kevesebb ágy)",
           hjust = 0, vjust = 1, size = 3.9, fontface = "bold", color = "#0F766E") +
  scale_fill_gradient(
    low = "#CCFBF1", high = "#991B1B",
    name = "2020–2022 átlagos\ntöbblethalálozás (/100 ezer fő)"
  ) +
  scale_size_manual(values = c("FALSE" = 4.2, "TRUE" = 5.5), guide = "none") +
  scale_color_identity() +
  labs(
    title    = "Az EU-27 egészségügyi kapacitásszerkezete (2019) és a pandémiás többlethalálozás",
    subtitle = "Szaggatott vonalak: EU-27 mediánok | Kiemelve: Magyarország (696 ágy, 537 ápoló / 100 000 fő)",
    x        = "Kórházi ágyak száma (2019, db / 100 000 fő)",
    y        = "Gyakorló ápolók száma (2019, fő / 100 000 fő)",
    caption  = "Forrás: Eurostat (hlth_rs_bds1, demo_r_mwk_ts) és OECD (DF_NURSE) adatai alapján saját számítás."
  ) +
  tema_prezentacio +
  theme(
    axis.title.x = element_text(size = 12.5, face = "bold", color = "#1E293B", margin = margin(t = 10)),
    panel.grid.major.x = element_line(color = "#E2E8F0", linewidth = 0.4),
    legend.position = "right",
    legend.title = element_text(size = 10.5, face = "bold", color = "#1E293B")
  )

print(p_h3_kapacitas)
ggsave("h3_kapacitas_terkep.png", p_h3_kapacitas, width = 11, height = 6.5, dpi = 300, bg = "white")

install.packages(c("modelsummary", "flextable", "officer"))


# --- 5.3 AUTOMATIKUS WORD-EXPORT: REGRESSZIÓS ÉS DIAGNOSZTIKAI TÁBLÁZATOK ---
library(modelsummary)
library(flextable)
library(officer)

# 1. táblázat: Összes végleges regressziós modell (H1–H3)
modellek_lista <- list(
  "H1/a\n(RE)"          = h1_egyszeru_re,
  "H1/b\n(TWFE)"        = h1_egyszeru_twfe,
  "H2\n(TWFE)"          = h2_twfe,
  "H3/a\n(CRE teljes)"  = h3_cre,
  "H3/b\n(TWFE, 23 o.)" = h3_twfe)

# Modellhez illeszkedő robusztus kovarianciamátrixok (H3/b-nél Driscoll–Kraay a CD miatt!)
vcov_lista <- list(
  vcovSCC(h1_egyszeru_re),
  vcovHC(h1_egyszeru_twfe, method = "arellano"),
  vcovHC(h2_twfe, method = "arellano"),
  vcovSCC(h3_cre),
  vcovSCC(h3_twfe))

# Magyar változónevek
atnevez_hu <- function(x) {
  x <- gsub("hu_dummy:relevel\\(.*?\\)1_2020_tavasz",     "HU × 1. hullám (2020 tavasz)", x)
  x <- gsub("hu_dummy:relevel\\(.*?\\)3_2020_osz_tel",    "HU × 3. hullám (2020 ősz–tél)", x)
  x <- gsub("hu_dummy:relevel\\(.*?\\)4_2021_tavasz",     "HU × 4. hullám (2021 tavasz, Alfa)", x)
  x <- gsub("hu_dummy:relevel\\(.*?\\)5_2021_nyar",       "HU × 5. hullám (2021 nyár)", x)
  x <- gsub("hu_dummy:relevel\\(.*?\\)6_2021_osz_22_tav", "HU × 6. hullám (2021 ősz–22 tavasz)", x)
  x <- gsub("hu_dummy:relevel\\(.*?\\)7_2022_maj_dec",    "HU × 7. hullám (2022 máj.–dec.)", x)
  
  csere <- c(
    "(Intercept)"         = "Konstans",
    "hu_dummy"            = "Magyarország (dummy)",
    "vax_lag1"            = "Teljes átoltottság (t−1, %)",
    "vax_lag1:hu_dummy"   = "Átoltottság (t−1) × HU",
    "cases_pc"            = "Fertőzések (/100 ezer fő)",
    "log_cases"           = "ln(Fertőzések + 1)",
    "stringency_lag1"     = "Szigorúsági index (t−1)",
    "mort_2019_TRT"       = "Kezelhető halálozás (2019)",
    "nurses_2019"         = "Ápolók száma (2019, /100 ezer)",
    "beds_2019"           = "Kórházi ágyak (2019, /100 ezer)",
    "mean_stringency"     = "Országátlag: szigorúság (Mundlak)",
    "mean_cases"          = "Országátlag: fertőzések (Mundlak)",
    "hosp_pc"             = "Kórházi terhelés (/100 ezer fő)",
    "hosp_pc:nurses_2019" = "Kórházi terhelés × Ápolók (2019)",
    "hosp_pc:beds_2019"   = "Kórházi terhelés × Ágyak (2019)"
  )
  ifelse(x %in% names(csere), unname(csere[x]), x)
}

# Alsó meta-sorok (fix hatások, hullám-dummyk, SE típusa)
extra_sorok <- tibble::tribble(
  ~term,             ~m1,        ~m2,        ~m3,        ~m4,        ~m5,        ~m6,        ~m7,
  "Országok (n)",    "27",       "27",       "27",       "27",       "27",       "23",       "22",
  "Ország-FE",       "Nem (RE)", "Igen",     "Igen",     "Nem (CRE)","Nem (CRE)","Igen",     "Igen",
  "Hónap-FE",        "Nem",      "Igen",     "Igen",     "Nem",      "Nem",      "Igen",     "Igen",
  "Hullám-dummyk",   "Igen",     "Interakc.","Nem",      "Igen",     "Igen",     "Nem",      "Nem",
  "Standard hiba",   "Arellano", "Arellano", "Arellano", "Arellano", "Arellano", "Driscoll–K.","Arellano"
)

gof_beallitas <- list(
  list(raw = "nobs",          clean = "Megfigyelések (N)", fmt = 0),
  list(raw = "r.squared",     clean = "R²",                fmt = 3),
  list(raw = "adj.r.squared", clean = "Korrigált R²",      fmt = 3)
)

ft_reg <- modelsummary(
  modellek_lista,
  vcov        = vcov_lista,
  coef_omit   = "^wave",
  coef_rename = atnevez_hu,
  stars       = c("." = 0.1, "*" = 0.05, "**" = 0.01, "***" = 0.001),
  gof_map     = gof_beallitas,
  add_rows    = extra_sorok,
  fmt         = 4,
  notes       = "Zárójelben a robusztus standard hibák. Szignifikancia: . p < 0,10; * p < 0,05; ** p < 0,01; *** p < 0,001.",
  output      = "flextable"
) %>%
  fontsize(size = 8.5, part = "all") %>%
  font(fontname = "Calibri", part = "all") %>%
  bold(part = "header") %>%
  autofit()

# 2. táblázat: Modellválasztási és diagnosztikai tesztek (p-értékek)
p_formaz <- function(teszt) {
  p <- tryCatch(teszt$p.value, error = function(e) NA_real_)
  if (is.null(p) || is.na(p)) return("—")
  if (p < 0.001) "< 0,001" else sprintf("%.4f", p)
}

wald_p <- function(w) {
  p <- tryCatch(w$`Pr(>Chisq)`[2], error = function(e) NA_real_)
  if (is.null(p) || is.na(p)) return("—")
  if (p < 0.001) "< 0,001" else sprintf("%.4f", p)
}

diag_export_df <- tibble::tibble(
  Modell = c("H1/a (RE)", "H1/b (TWFE)", "H2 (TWFE)", "H3/a (CRE teljes)", "H3/b (TWFE, 23 orsz.)"),
  `Panel vs. Pooled` = c(
    p_formaz(plmtest(h1_re_pool, type = "bp")),
    p_formaz(pFtest(h1_within, h1_pooled)),
    p_formaz(pFtest(h2_within, h2_pooled)),
    p_formaz(pFtest(h3_within, h3_pooled))
  ),
  `Időhatás (pF)` = c(
    "— (wave)",
    p_formaz(pFtest(h1_egyszeru_twfe, h1_within)),
    p_formaz(pFtest(h2_twfe, h2_within)),
    "— (wave)",
    p_formaz(pFtest(h3_twfe, h3_within))
  ),
  `Hausman / Mundlak` = c(
    "—",
    p_formaz(phtest(h1_within, h1_random)),
    p_formaz(phtest(h2_within, h2_random)),
    wald_p(waldtest(h3_cre, h3_re_sima, vcov = function(x) vcovHC(x, method = "arellano"))),
    p_formaz(phtest(h3_within, h3_random))
  ),
  `Heteroszk. (BP)` = c(
    p_formaz(bptest(h1_egyszeru_re)),
    p_formaz(bptest(h1_egyszeru_twfe)),
    p_formaz(bptest(h2_twfe)),
    p_formaz(bptest(h3_cre)),
    p_formaz(bptest(h3_twfe))
  ),
  `Autokorr. AR(1)` = c(
    p_formaz(pbgtest(h1_egyszeru_re, order = 1)),
    p_formaz(pbgtest(h1_egyszeru_twfe, order = 1)),
    p_formaz(pbgtest(h2_twfe, order = 1)),
    p_formaz(pbgtest(h3_cre, order = 1)),
    p_formaz(pbgtest(h3_twfe, order = 1))
  ),
  `Autokorr. AR(2)` = c(
    p_formaz(pbgtest(h1_egyszeru_re, order = 2)),
    p_formaz(pbgtest(h1_egyszeru_twfe, order = 2)),
    p_formaz(pbgtest(h2_twfe, order = 2)),
    p_formaz(pbgtest(h3_cre, order = 2)),
    p_formaz(pbgtest(h3_twfe, order = 2))
  ),
  `Keresztm. függ. (CD)` = c(
    p_formaz(pcdtest(h1_egyszeru_re, test = "cd")),
    p_formaz(pcdtest(h1_egyszeru_twfe, test = "cd")),
    p_formaz(pcdtest(h2_twfe, test = "cd")),
    p_formaz(pcdtest(h3_cre, test = "cd")),
    p_formaz(pcdtest(h3_twfe, test = "cd"))
  )
)

ft_diag <- flextable(diag_export_df) %>%
  fontsize(size = 9, part = "all") %>%
  font(fontname = "Calibri", part = "all") %>%
  bold(part = "header") %>%
  align(j = 2:8, align = "center", part = "all") %>%
  autofit()

# Mentés fekvő A4-es Word dokumentumba
save_as_docx(
  "1. táblázat: Panelregressziós becslések (H1–H3)" = ft_reg,
  "2. táblázat: Modellválasztási és diagnosztikai tesztek (p-értékek)" = ft_diag,
  path = "eredmenyek_tablazatok.docx",
  pr_section = prop_section(page_size = page_size(orient = "landscape"))
)

message("Kész! Elmentve: h1_mo_vs_eu.png, h3_kapacitas_terkep.png és eredmenyek_tablazatok.docx")