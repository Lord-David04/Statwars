# ==============================================================================
# 06_magyarorszag_terkep.R
# Cél: Magyarország vármegyei (NUTS3) vagy régiós (NUTS2) koroplet térképe!
#      OFFLINE MÓD: Az első futtatáskor letölti és elmenti az `adatok/hu_nuts3.rds`
#      és `adatok/hu_nuts2.rds` fájlokat (giscoR), így a döntőn INTERNET NÉLKÜL
#      is azonnal működik! Egyedi saját .shp / .geojson fájl is megadható.
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(stringi)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
adat <- NULL

teruleti_szint <- "NUTS3"            # "NUTS3" (20 vármegye + Bp) vagy "NUTS2" (8 régió)
sajat_shp_utvonal <- NULL            # Opcionális saját .shp/.geojson fájl (pl. járásokhoz)
terkep_kulcs_oszlop <- "NUTS_ID"     # A shape fájl azonosító oszlopa

adat_kulcs_oszlop <- "varmegye"      # A te adatodban a terület neve vagy NUTS kódja
ertek_oszlop <- "ber_ezer_ft"        # A színezendő mutató
diszkret_kategoriak <- FALSE         # TRUE = 4 vagy 5 kvantilis kategória; FALSE = folytonos színskála
mutass_cimkeket <- TRUE              # Vármegye/régió nevek + értékek ráírása

abra_cim <- "Bruttó átlagkereset Magyarország vármegyéiben"
abra_alcim <- "Közép- és Északnyugat-Magyarország bérelőnye markáns"
legenda_cim <- "Ezer Ft"
forras_felirat <- "Forrás: KSH, EuroGeographics"

mentes_fajlba <- TRUE
kimeneti_nev <- "magyarorszag_terkep"

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(adat)) {
  adat <- tibble::tibble(
    varmegye = c(
      "Budapest", "Pest", "Győr-Moson-Sopron", "Fejér", "Komárom-Esztergom",
      "Vas", "Veszprém", "Zala", "Csongrád-Csanád", "Hajdú-Bihar",
      "Baranya", "Bács-Kiskun", "Tolna", "Somogy", "Heves",
      "Jász-Nagykun-Szolnok", "Békés", "Borsod-Abaúj-Zemplén", "Nógrád", "Szabolcs-Szatmár-Bereg"
    ),
    ber_ezer_ft = c(742, 610, 635, 595, 588, 560, 542, 518, 535, 520, 505, 515, 510, 492, 525, 495, 470, 488, 458, 465)
  )
}

# === 3. TÉRKÉP GEOMETRIA BETÖLTÉSE / CACHE-ELÉSE ===
if (!dir.exists("adatok")) dir.create("adatok", recursive = TRUE, showWarnings = FALSE)

tolts_nuts_terkepet <- function(szint_szam) {
  cache_fajl <- file.path("adatok", paste0("hu_nuts", szint_szam, ".rds"))
  if (file.exists(cache_fajl)) {
    message("Térkép betöltve offline cache-ből: ", cache_fajl)
    return(readRDS(cache_fajl))
  }
  if (!requireNamespace("giscoR", quietly = TRUE)) {
    stop("Nincs offline térkép cache (", cache_fajl, ") és a `giscoR` csomag sincs telepítve!")
  }
  message("Magyarország NUTS", szint_szam, " térkép letöltése és mentése offline használatra...")
  shp <- giscoR::gisco_get_nuts(country = "HU", nuts_level = szint_szam, year = "2021", resolution = "03")
  saveRDS(shp, cache_fajl)
  message("Elmentve ide (ezután internet nélkül is működik!): ", cache_fajl)
  shp
}

if (!is.null(sajat_shp_utvonal)) {
  terkep_sf <- sf::st_read(sajat_shp_utvonal, quiet = TRUE)
} else {
  szint_szam <- ifelse(toupper(teruleti_szint) == "NUTS2", 2, 3)
  terkep_sf <- tolts_nuts_terkepet(szint_szam)
  # Mindkét szint előtöltése előkészülethez, ha van net:
  if (szint_szam == 3 && !file.exists("adatok/hu_nuts2.rds")) {
    try(tolts_nuts_terkepet(2), silent = TRUE)
  }
}

# === 4. NÉV-NORMALIZÁLÁS ÉS PÁROSÍTÁS ===
normalizal_nev <- function(x) {
  s <- tolower(stringi::stri_trans_general(stringr::str_squish(as.character(x)), "Latin-ASCII"))
  s <- stringr::str_remove_all(s, "\\b(varmegye|megye|fovaros|regio)\\b")
  s <- stringr::str_squish(s)
  dplyr::case_when(
    s == "csongrad" ~ "csongrad-csanad",
    s == "borsod"   ~ "borsod-abauj-zemplen",
    TRUE ~ s
  )
}

terkep_sf <- terkep_sf |>
  dplyr::mutate(
    .sf_kulcs_nev = normalizal_nev(NAME_LATN),
    .sf_kulcs_kod = tolower(stringr::str_squish(as.character(.data[[terkep_kulcs_oszlop]])))
  )

adat_kulcs <- adat |>
  dplyr::mutate(.adat_kulcs = normalizal_nev(.data[[adat_kulcs_oszlop]]))

# Próbálunk először névre, ha kevés találat van, akkor kódra (NUTS_ID) illeszteni
join_nev <- dplyr::left_join(terkep_sf, adat_kulcs, by = c(".sf_kulcs_nev" = ".adat_kulcs"))
join_kod <- dplyr::left_join(terkep_sf, adat_kulcs, by = c(".sf_kulcs_kod" = ".adat_kulcs"))

terkep_adat <- if (sum(!is.na(join_kod[[ertek_oszlop]])) > sum(!is.na(join_nev[[ertek_oszlop]]))) {
  join_kod
} else {
  join_nev
}

# === 5. TÉRKÉP RAJZOLÁSA ===
centroidok <- sf::st_point_on_surface(terkep_adat) |>
  dplyr::mutate(
    X = sf::st_coordinates(geometry)[, 1],
    Y = sf::st_coordinates(geometry)[, 2],
    .cimke = paste0(NAME_LATN, "\n", round(.data[[ertek_oszlop]], 1))
  )

if (diszkret_kategoriak) {
  terkep_adat <- terkep_adat |>
    dplyr::mutate(.kat_ertek = ggplot2::cut_number(.data[[ertek_oszlop]], n = 4))
  p <- ggplot2::ggplot(terkep_adat) +
    ggplot2::geom_sf(ggplot2::aes(fill = .kat_ertek), color = "white", linewidth = 0.5) +
    ggplot2::scale_fill_brewer(palette = "YlGnBu", name = legenda_cim, na.value = "#E5E7EB")
} else {
  p <- ggplot2::ggplot(terkep_adat) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data[[ertek_oszlop]]), color = "white", linewidth = 0.5) +
    ggplot2::scale_fill_gradient(low = "#DBEAFE", high = "#003366", name = legenda_cim, na.value = "#E5E7EB")
}

if (mutass_cimkeket && requireNamespace("ggrepel", quietly = TRUE)) {
  p <- p + ggrepel::geom_label_repel(
    data = centroidok,
    ggplot2::aes(x = X, y = Y, label = .cimke),
    size = 2.7, fontface = "bold",
    fill = scales::alpha("white", 0.78), label.size = 0,
    max.overlaps = 30, box.padding = 0.25
  )
}

p <- p +
  ggplot2::labs(title = abra_cim, subtitle = abra_alcim, caption = forras_felirat) +
  ggplot2::theme_void(base_size = 12) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold", size = 15, color = "#111827", margin = ggplot2::margin(b = 4)),
    plot.subtitle = ggplot2::element_text(size = 11, color = "#4B5563", margin = ggplot2::margin(b = 8)),
    plot.caption = ggplot2::element_text(face = "italic", size = 9.5, color = "#6B7280", hjust = 1),
    legend.position = "right",
    plot.background = ggplot2::element_rect(fill = "white", color = NA),
    plot.margin = ggplot2::margin(10, 12, 10, 12)
  )

print(p)
if (mentes_fajlba && exists("mentes_abra")) {
  mentes_abra(p, kimeneti_nev, meret = "teljes_dia")
}
