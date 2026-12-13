# ==============================================================================
# 05_adattisztitas_szoveg_datum_ksh_kodok.R
# Cél: Tipikus KSH / magyar adattisztítási pepecselések automatizálása:
#      - Szöveges számok ("12 345,6 Ft", "42,1%") számmá alakítása
#      - Magyar dátumok ("2023. január", "2023. II. negyedév", Excel sorszám)
#      - KSH Vármegye -> NUTS3 -> NUTS2 Régió -> NUTS1 Országrész párosítás
#      - Duplikátumok eltávolítása
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(stringi)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
adat <- NULL                         # Versenyen: adat <- nyers_adat

szam_oszlopok <- c("ber_szoveg", "arany_szoveg")     # Vagy c() ha nincs ilyen
szoveg_oszlopok <- c("varmegye")                     # Trimmelés, dupla szóköz törlése
datum_oszlop <- "idoszak"                            # NULL, ha nincs dátum oszlop
varmegye_oszlop <- "varmegye"                        # NULL, ha nem kell KSH régió/NUTS párosítás
duplikatum_kulcs_oszlopok <- NULL                    # NULL = teljes sor, vagy pl. c("varmegye", "idoszak")

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  adat <- tibble::tibble(
    varmegye = c("Budapest főváros", "Pest vármegye ", "Csongrád megye", "Győr-Moson-Sopron", "Borsod-Abaúj-Zemplén vármegye"),
    idoszak = c("2023. január", "2023. február", "2023. március", "2023. április", "2023. május"),
    ber_szoveg = c("685 400 Ft", "560 200,5 Ft", "478 900 Ft", "582 100 Ft", "442 300 Ft"),
    arany_szoveg = c("2,8%", "3,1 %", "4,1%", "2,4%", "7,2%")
  )
}

# === 3. ÚJRAFELHASZNÁLHATÓ TISZTÍTÓ FÜGGVÉNYEK ===
tisztit_szam <- function(x) {
  if (is.numeric(x)) return(x)
  s <- as.character(x)
  s <- stringr::str_replace_all(s, "\\u00A0", " ")       # nem törő szóköz
  s <- stringr::str_remove_all(s, "(?i)ft|huf|eur|%|db|fő|millió|ezer")
  s <- stringr::str_remove_all(s, "\\s+")
  # Ha van vessző és pont is, a pont valószínűleg ezres elválasztó
  mindketto <- stringr::str_detect(s, "\\.") & stringr::str_detect(s, ",")
  s[mindketto] <- stringr::str_remove_all(s[mindketto], "\\.")
  s <- stringr::str_replace_all(s, ",", ".")
  s <- stringr::str_extract(s, "-?[0-9]+\\.?[0-9]*")
  suppressWarnings(as.numeric(s))
}

tisztit_szoveg <- function(x, ekezet_mentes = FALSE) {
  s <- stringr::str_squish(as.character(x))
  if (ekezet_mentes) {
    s <- stringi::stri_trans_general(s, "Latin-ASCII")
  }
  s
}

parse_magyar_datum <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (is.numeric(x)) return(as.Date(x, origin = "1899-12-30")) # Excel dátum sorszám

  s <- tolower(stringr::str_squish(as.character(x)))
  # Negyedévek: "2023. i. negyedév", "2023 q1", "2023q2"
  s <- stringr::str_replace(s, "^(\\d{4})\\.?\\s*(i|1)\\.?\\s*negyed[eé]v$", "\\1-01-01")
  s <- stringr::str_replace(s, "^(\\d{4})\\.?\\s*(ii|2)\\.?\\s*negyed[eé]v$", "\\1-04-01")
  s <- stringr::str_replace(s, "^(\\d{4})\\.?\\s*(iii|3)\\.?\\s*negyed[eé]v$", "\\1-07-01")
  s <- stringr::str_replace(s, "^(\\d{4})\\.?\\s*(iv|4)\\.?\\s*negyed[eé]v$", "\\1-10-01")
  s <- stringr::str_replace(s, "^(\\d{4})[-\\s]?q1$", "\\1-01-01")
  s <- stringr::str_replace(s, "^(\\d{4})[-\\s]?q2$", "\\1-04-01")
  s <- stringr::str_replace(s, "^(\\d{4})[-\\s]?q3$", "\\1-07-01")
  s <- stringr::str_replace(s, "^(\\d{4})[-\\s]?q4$", "\\1-10-01")

  honapok <- c(
    "január" = "01", "januar" = "01", "jan" = "01",
    "február" = "02", "februar" = "02", "feb" = "02",
    "március" = "03", "marcius" = "03", "már" = "03",
    "április" = "04", "aprilis" = "04", "ápr" = "04",
    "május" = "05", "majus" = "05", "máj" = "05",
    "június" = "06", "junius" = "06", "jún" = "06",
    "július" = "07", "julius" = "07", "júl" = "07",
    "augusztus" = "08", "aug" = "08",
    "szeptember" = "09", "szept" = "09",
    "október" = "10", "oktober" = "10", "okt" = "10",
    "november" = "11", "nov" = "11",
    "december" = "12", "dec" = "12"
  )
  for (h in names(honapok)) {
    minta <- paste0("^(\\d{4})\\.?\\s*", h, "\\.?$")
    s <- stringr::str_replace(s, minta, paste0("\\1-", honapok[[h]], "-01"))
  }

  # Csak év: "2023"
  s <- stringr::str_replace(s, "^(\\d{4})$", "\\1-01-01")
  # Magyar pontozott dátum: "2023.05.14." -> "2023-05-14"
  s <- stringr::str_replace(s, "^(\\d{4})\\.(\\d{1,2})\\.(\\d{1,2})\\.?$", "\\1-\\2-\\3")

  suppressWarnings(lubridate::parse_date_time(s, orders = c("ymd", "dmy", "ym"))) |>
    as.Date()
}

# === 4. KSH VÁRMEGYE -> NUTS3 / NUTS2 / NUTS1 TÖRZSADAT ===
ksh_teruleti_torzs <- tibble::tribble(
  ~ksh_varmegye,               ~nuts3_kod, ~nuts2_regio,         ~nuts1_orszagresz,
  "Budapest",                  "HU110",    "Budapest",           "Közép-Magyarország",
  "Pest",                      "HU120",    "Pest",               "Közép-Magyarország",
  "Fejér",                     "HU211",    "Közép-Dunántúl",     "Dunántúl",
  "Komárom-Esztergom",         "HU212",    "Közép-Dunántúl",     "Dunántúl",
  "Veszprém",                  "HU213",    "Közép-Dunántúl",     "Dunántúl",
  "Győr-Moson-Sopron",         "HU221",    "Nyugat-Dunántúl",    "Dunántúl",
  "Vas",                       "HU222",    "Nyugat-Dunántúl",    "Dunántúl",
  "Zala",                      "HU223",    "Nyugat-Dunántúl",    "Dunántúl",
  "Baranya",                   "HU231",    "Dél-Dunántúl",       "Dunántúl",
  "Somogy",                    "HU232",    "Dél-Dunántúl",       "Dunántúl",
  "Tolna",                     "HU233",    "Dél-Dunántúl",       "Dunántúl",
  "Borsod-Abaúj-Zemplén",      "HU311",    "Észak-Magyarország", "Alföld és Észak",
  "Heves",                     "HU312",    "Észak-Magyarország", "Alföld és Észak",
  "Nógrád",                    "HU313",    "Észak-Magyarország", "Alföld és Észak",
  "Hajdú-Bihar",               "HU321",    "Észak-Alföld",       "Alföld és Észak",
  "Jász-Nagykun-Szolnok",      "HU322",    "Észak-Alföld",       "Alföld és Észak",
  "Szabolcs-Szatmár-Bereg",    "HU323",    "Észak-Alföld",       "Alföld és Észak",
  "Bács-Kiskun",               "HU331",    "Dél-Alföld",         "Alföld és Észak",
  "Békés",                     "HU332",    "Dél-Alföld",         "Alföld és Észak",
  "Csongrád-Csanád",           "HU333",    "Dél-Alföld",         "Alföld és Észak"
)

normalizal_varmegye_nev <- function(x) {
  s <- tolower(stringi::stri_trans_general(stringr::str_squish(as.character(x)), "Latin-ASCII"))
  s <- stringr::str_remove_all(s, "\\b(varmegye|megye|fovaros)\\b")
  s <- stringr::str_squish(s)
  s <- dplyr::case_when(
    s %in% c("csongrad", "csongrad-csanad") ~ "csongrad-csanad",
    s %in% c("borsod", "baz", "borsod-abauj-zemplen") ~ "borsod-abauj-zemplen",
    s %in% c("gyor", "gyor-moson-sopron") ~ "gyor-moson-sopron",
    s %in% c("hajdu", "hajdu-bihar") ~ "hajdu-bihar",
    s %in% c("jasz", "jnsz", "jasz-nagykun-szolnok") ~ "jasz-nagykun-szolnok",
    s %in% c("szabolcs", "szszb", "szabolcs-szatmar-bereg") ~ "szabolcs-szatmar-bereg",
    s %in% c("komarom", "komarom-esztergom") ~ "komarom-esztergom",
    s %in% c("bacs", "bacs-kiskun") ~ "bacs-kiskun",
    TRUE ~ s
  )
  s
}

# === 5. VÉGREHAJTÁS ===
adat_tisztitott <- adat

for (v in intersect(szoveg_oszlopok, names(adat_tisztitott))) {
  adat_tisztitott[[v]] <- tisztit_szoveg(adat_tisztitott[[v]])
}

for (v in intersect(szam_oszlopok, names(adat_tisztitott))) {
  adat_tisztitott[[v]] <- tisztit_szam(adat_tisztitott[[v]])
}

if (!is.null(datum_oszlop) && datum_oszlop %in% names(adat_tisztitott)) {
  adat_tisztitott[[paste0(datum_oszlop, "_datum")]] <- parse_magyar_datum(adat_tisztitott[[datum_oszlop]])
}

if (!is.null(varmegye_oszlop) && varmegye_oszlop %in% names(adat_tisztitott)) {
  torzs_kulcs <- ksh_teruleti_torzs |>
    dplyr::mutate(.kulcs = normalizal_varmegye_nev(ksh_varmegye))

  adat_tisztitott <- adat_tisztitott |>
    dplyr::mutate(.kulcs = normalizal_varmegye_nev(.data[[varmegye_oszlop]])) |>
    dplyr::left_join(torzs_kulcs, by = ".kulcs") |>
    dplyr::select(-.kulcs)

  nem_illeszkedo <- adat_tisztitott |>
    dplyr::filter(is.na(nuts3_kod)) |>
    dplyr::pull(.data[[varmegye_oszlop]]) |>
    unique()
  if (length(nem_illeszkedo) > 0) {
    warning("Nem párosított vármegye nevek: ", paste(nem_illeszkedo, collapse = ", "))
  }
}

# Duplikátumok eltávolítása
sor_elotte <- nrow(adat_tisztitott)
if (is.null(duplikatum_kulcs_oszlopok)) {
  adat_tisztitott <- dplyr::distinct(adat_tisztitott)
} else {
  adat_tisztitott <- dplyr::distinct(
    adat_tisztitott,
    dplyr::across(dplyr::all_of(duplikatum_kulcs_oszlopok)),
    .keep_all = TRUE
  )
}
sor_utana <- nrow(adat_tisztitott)

cat("\n================ ADATTISZTÍTÁS KÉSZ ================\n")
cat("Eltávolított duplikált sorok:", sor_elotte - sor_utana, "\n")
print(adat_tisztitott)
cat("Eredmény objektum: `adat_tisztitott`\n")
cat("====================================================\n")
