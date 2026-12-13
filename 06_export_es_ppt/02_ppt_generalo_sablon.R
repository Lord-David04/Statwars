# ==============================================================================
# 02_ppt_generalo_sablon.R
# Cél: Komplett 16:9-es KSH StatWars PowerPoint (.pptx) generálása egyenesen R-ből!
#      Az ábráid, KPI-számaid, szövegeid és `flextable` táblázataid automatikusan
#      egységes, tiszta 8 diás vázba kerülnek.
#      Extrák: Ha az `rvg` csomag telepítve van, a ggplot ábrák SZERKESZTHETŐ
#              vektorgrafikaként is bekerülhetnek PowerPointba!
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(officer)
  library(flextable)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
kimeneti_ppt <- "output/ppt/statwars_prezentacio.pptx"
hasznalj_vektor_abrakat <- TRUE      # TRUE = rvg::dml() szerkeszthető vektor (ha telepítve van)

ppt_tartalom <- list(
  # --- 1. Dia: Címdia ---
  focim = "Regionális bérkülönbségek és felzárkózási mintázatok Magyarországon",
  alcim = "KSH StatWars Döntő — Adatvezérelt elemzés és szakpolitikai javaslatok",
  csapat_es_datum = "Csapatnév | 2026.",

  # --- 2. Dia: Vezetői összefoglaló (3 KPI + Fő üzenet) ---
  d2_cim = "Vezetői összefoglaló: A centrum–periféria olló lassan szűkül",
  kpi_1_szam = "+14,2%",  kpi_1_szoveg = "Reálbér-növekedés (2019–2024)",
  kpi_2_szam = "1,62x",   kpi_2_szoveg = "Budapest / Észak-Alföld bérkülönbség",
  kpi_3_szam = "R² = 0,84", kpi_3_szoveg = "A felsőfokú végzettség és tőke magyarázóereje",
  d2_osszegzes = c(
    "A főváros és Nyugat-Dunántúl tartós bérelőnye strukturális (iparszerkezet, képzettség).",
    "2021 után a felzárkózó vármegyékben gyorsabb nominális növekedés látható.",
    "Célzott képzési és beruházás-ösztönző csomaggal a különbség 5 éven belül mérsékelhető."
  ),

  # --- 3. Dia: Adatforrás és módszertan ---
  d3_cim = "Adatforrások, tisztítás és elemzési keretrendszer",
  d3_bal_cim = "Adatok és előkészítés",
  d3_bal_pontok = c(
    "Forrás: KSH vármegyei és idősoros mutatók (2016–2024)",
    "Hiányzó adatok (NA): MICE PMM imputálás + érzékenységi kontroll",
    "Kiugró értékek: IQR és robusztus MAD diagnosztika",
    "Inflációs korrekció: 2018 = 100 bázisú reálértékek"
  ),
  d3_jobb_cim = "Statisztikai módszertan",
  d3_jobb_pontok = c(
    "Leíró elemzés és egyenlőtlenség (Gini, S80/S20)",
    "Csoport-összehasonlítás (Welch ANOVA / Kruskal-Wallis)",
    "Többváltozós OLS (HC3 robusztus SE) és Panel FE modell",
    "K-means szegmentálás a régiók típusba sorolásához"
  ),

  # --- 4. Dia: Fő ábra + 3 kulcsmegállapítás ---
  d4_cim = "A bérelőny földrajzi koncentrációja továbbra is erős",
  d4_pontok = c(
    "Budapest átlagkeresete 52%-kal haladja meg a sereghajtó vármegyéket.",
    "Az északnyugati ipari tengely (Győr-M.-S., Komárom-E., Fejér) külön klasztert alkot.",
    "A foglalkoztatottság bővülése önmagában nem zárta be a béroppát."
  ),

  # --- 5. Dia: Két ábra egymás mellett ---
  d5_cim = "Időbeli dinamika és szerkezeti összefüggések",
  d5_bal_felirat = "Idősoros felzárkózási pálya",
  d5_jobb_felirat = "Képzettség és átlagkereset kapcsolata",

  # --- 6. Dia: Statisztikai eredménytábla ---
  d6_cim = "Regressziós és összehasonlító eredmények",
  d6_megjegyzes = "Megjegyzés: HC3 heteroszkedaszticitás-robusztus standard hibák zárójelben.",

  # --- 7. Dia: Következtetések és javaslatok ---
  d7_cim = "Következtetések és megvalósítható javaslatok",
  d7_pontok = c(
    "1. Célzott szakképzési és átképzési támogatás az Észak-Alföld és Észak-Mo. járásaiban.",
    "2. Magasabb hozzáadott értékű K+F beruházások ösztönzése a vidéki egyetemi központokban.",
    "3. Mobilitási és lakhatási programok a munkaerőhiányos dinamikus térségek összekapcsolására."
  ),

  # --- 8. Dia: Záró dia ---
  d8_cim = "Köszönjük a figyelmet!",
  d8_alcim = "Kérdések és válaszok | Függelék elérhető"
)

# === 2. MINTA ÁBRÁK ÉS TÁBLA (VERSENYEN CSERÉLD SAJÁT OBJEKTUMOKRA / PNG-KRE!) ===
# Ha már van elmentett PNG fájlod (pl. "output/abrak/magyarorszag_terkep.png"),
# add meg az útvonalát, vagy hagyd NULL-on, és akkor a lenti ggplot objektumot használja:
fo_abra_png  <- NULL
bal_abra_png <- NULL
jobb_abra_png <- NULL

# Beépített demo ábrák és tábla (hogy azonnal lefusson és tesztelhető legyen):
tema_ppt <- if (exists("theme_statwars")) theme_statwars(alap_betumeret = 11) else ggplot2::theme_minimal()

demo_fo_abra <- ggplot2::ggplot(
  tibble::tibble(
    regio = stats::reorder(c("Budapest", "Győr-M.-S.", "Pest", "Fejér", "Csongrád", "Borsod", "Nógrád"),
                           c(742, 635, 610, 595, 535, 488, 458)),
    ber = c(742, 635, 610, 595, 535, 488, 458)
  ),
  ggplot2::aes(x = regio, y = ber, fill = ber > 600)
) +
  ggplot2::geom_col(width = 0.65, show.legend = FALSE) +
  ggplot2::geom_text(ggplot2::aes(label = ber), hjust = -0.2, fontface = "bold", size = 3.5) +
  ggplot2::scale_fill_manual(values = c("FALSE" = "#9CA3AF", "TRUE" = "#003366")) +
  ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.14))) +
  ggplot2::coord_flip() +
  ggplot2::labs(title = "Bruttó átlagkereset (ezer Ft)", x = NULL, y = NULL, caption = "Forrás: KSH") +
  tema_ppt

demo_bal_abra <- ggplot2::ggplot(
  tibble::tibble(ev = rep(2019:2024, 2),
                 regio = rep(c("Budapest", "Észak-Alföld"), each = 6),
                 idx = c(100, 108, 118, 134, 152, 168, 100, 109, 121, 139, 159, 177)),
  ggplot2::aes(x = ev, y = idx, color = regio)
) +
  ggplot2::geom_line(linewidth = 1.2) + ggplot2::geom_point(size = 2.8) +
  ggplot2::scale_color_manual(values = c("Budapest" = "#003366", "Észak-Alföld" = "#D95F02")) +
  ggplot2::labs(title = "Bázisindex (2019 = 100)", x = NULL, y = "Index", color = NULL) +
  tema_ppt

demo_jobb_abra <- ggplot2::ggplot(
  tibble::tibble(dip = c(42, 29, 25, 23, 26, 19, 17), ber = c(742, 610, 635, 595, 535, 488, 458)),
  ggplot2::aes(x = dip, y = ber)
) +
  ggplot2::geom_smooth(method = "lm", formula = y ~ x, color = "#003366", fill = "#DBEAFE") +
  ggplot2::geom_point(color = "#D95F02", size = 3.2) +
  ggplot2::labs(title = "Diplomások (%) vs. Átlagbér", x = "Diplomások (%)", y = "Ezer Ft") +
  tema_ppt

demo_tabla_df <- tibble::tibble(
  Változó = c("Felsőfokú végzettség (%)", "Tőkeberuházás (Mrd Ft)", "Budapest dummy", "Megfigyelések (N)", "Korrigált R²"),
  Becslés = c("+14,8***", "+1,35**", "+98,4***", "160", "0,84"),
  `Robusztus SE` = c("(2,1)", "(0,48)", "(18,5)", "-", "-"),
  `p-érték` = c("< 0,001", "0,006", "< 0,001", "-", "-")
)

# === 3. OFFICER SEGÉDFÜGGVÉNYEK (16:9 WIDESCREEN: 13.333 × 7.5 INCH) ===
mappa <- dirname(kimeneti_ppt)
if (!dir.exists(mappa)) dir.create(mappa, recursive = TRUE, showWarnings = FALSE)

ppt <- officer::read_pptx()
# Widescreen elrendezés méreteinek ellenőrzése (alapesetben 13.333 x 7.5 in)
dia_sz <- officer::slide_size(ppt)$width
dia_m  <- officer::slide_size(ppt)$height

st_cim <- officer::fp_text(font.size = 24, bold = TRUE, color = "#003366", font.family = "Calibri")
st_alcim <- officer::fp_text(font.size = 15, color = "#4B5563", font.family = "Calibri")
st_fej <- officer::fp_text(font.size = 16, bold = TRUE, color = "#003366", font.family = "Calibri")
st_szoveg <- officer::fp_text(font.size = 14, color = "#1F2937", font.family = "Calibri")
st_kpi_szam <- officer::fp_text(font.size = 34, bold = TRUE, color = "#003366", font.family = "Calibri")
st_kpi_cim <- officer::fp_text(font.size = 12, color = "#4B5563", font.family = "Calibri")
st_lablec <- officer::fp_text(font.size = 10, italic = TRUE, color = "#6B7280", font.family = "Calibri")

teglalap <- function(szin) officer::fp_par(text.align = "center")

hozzaad_szovegdoboz <- function(p_obj, szoveg_vec, fp_txt, left, top, width, height, igazitas = "left", felsorolas = FALSE) {
  bl <- if (length(szoveg_vec) == 1 && !felsorolas) {
    officer::fpar(officer::ftext(szoveg_vec, prop = fp_txt), fp_p = officer::fp_par(text.align = igazitas))
  } else {
    do.call(officer::block_list, lapply(szoveg_vec, function(s) {
      sor <- if (felsorolas) paste0("•  ", s) else s
      officer::fpar(officer::ftext(sor, prop = fp_txt), fp_p = officer::fp_par(text.align = igazitas, padding.bottom = 6))
    }))
  }
  officer::ph_with(p_obj, value = bl, location = officer::ph_location(left = left, top = top, width = width, height = height))
}

hozzaad_szines_sav <- function(p_obj, fill_szin, left, top, width, height) {
  # Egycellás flextable háttérkártyaként (megbízható minden officer verzióban)
  kartya <- flextable::flextable(data.frame(x = " ")) |>
    flextable::delete_part(part = "header") |>
    flextable::bg(bg = fill_szin, part = "body") |>
    flextable::border_remove() |>
    flextable::width(width = width) |>
    flextable::height(height = height)
  officer::ph_with(p_obj, value = kartya, location = officer::ph_location(left = left, top = top, width = width, height = height))
}

hozzaad_abrat <- function(p_obj, gg_obj, png_ut, left, top, width, height) {
  if (!is.null(png_ut) && file.exists(png_ut)) {
    return(officer::ph_with(p_obj, value = officer::external_img(png_ut, width = width, height = height),
                            location = officer::ph_location(left = left, top = top, width = width, height = height)))
  }
  if (hasznalj_vektor_abrakat && requireNamespace("rvg", quietly = TRUE)) {
    return(officer::ph_with(p_obj, value = rvg::dml(ggobj = gg_obj),
                            location = officer::ph_location(left = left, top = top, width = width, height = height)))
  }
  tmp_png <- tempfile(fileext = ".png")
  ggplot2::ggsave(tmp_png, plot = gg_obj, width = width, height = height, units = "in", dpi = 300, bg = "white")
  officer::ph_with(p_obj, value = officer::external_img(tmp_png, width = width, height = height),
                   location = officer::ph_location(left = left, top = top, width = width, height = height))
}

# === 4. DIÁK FELÉPÍTÉSE ===
# --- DIA 1: Címdia ---
ppt <- officer::add_slide(ppt, layout = "Blank", master = "Office Theme") |>
  hozzaad_szines_sav("#003366", left = 0, top = 0, width = 0.45, height = dia_m) |>
  hozzaad_szines_sav("#D95F02", left = 0.45, top = 0, width = 0.08, height = dia_m) |>
  hozzaad_szovegdoboz(ppt_tartalom$focim, officer::fp_text(font.size = 34, bold = TRUE, color = "#003366", font.family = "Calibri"),
                      left = 1.1, top = 2.0, width = 11.2, height = 1.8) |>
  hozzaad_szovegdoboz(ppt_tartalom$alcim, officer::fp_text(font.size = 18, color = "#4B5563", font.family = "Calibri"),
                      left = 1.1, top = 3.9, width = 11.0, height = 0.9) |>
  hozzaad_szovegdoboz(ppt_tartalom$csapat_es_datum, officer::fp_text(font.size = 14, bold = TRUE, color = "#6B7280", font.family = "Calibri"),
                      left = 1.1, top = 6.2, width = 8.0, height = 0.5)

# --- DIA 2: Vezetői összefoglaló (3 KPI + üzenetek) ---
ppt <- officer::add_slide(ppt, layout = "Blank", master = "Office Theme") |>
  hozzaad_szovegdoboz(ppt_tartalom$d2_cim, st_cim, left = 0.6, top = 0.4, width = 12.1, height = 0.7) |>
  hozzaad_szines_sav("#F3F6FA", left = 0.6, top = 1.4, width = 3.8, height = 1.9) |>
  hozzaad_szines_sav("#F3F6FA", left = 4.75, top = 1.4, width = 3.8, height = 1.9) |>
  hozzaad_szines_sav("#F3F6FA", left = 8.9, top = 1.4, width = 3.8, height = 1.9) |>
  hozzaad_szovegdoboz(ppt_tartalom$kpi_1_szam, st_kpi_szam, left = 0.7, top = 1.6, width = 3.6, height = 0.8, igazitas = "center") |>
  hozzaad_szovegdoboz(ppt_tartalom$kpi_1_szoveg, st_kpi_cim, left = 0.7, top = 2.45, width = 3.6, height = 0.7, igazitas = "center") |>
  hozzaad_szovegdoboz(ppt_tartalom$kpi_2_szam, st_kpi_szam, left = 4.85, top = 1.6, width = 3.6, height = 0.8, igazitas = "center") |>
  hozzaad_szovegdoboz(ppt_tartalom$kpi_2_szoveg, st_kpi_cim, left = 4.85, top = 2.45, width = 3.6, height = 0.7, igazitas = "center") |>
  hozzaad_szovegdoboz(ppt_tartalom$kpi_3_szam, st_kpi_szam, left = 9.0, top = 1.6, width = 3.6, height = 0.8, igazitas = "center") |>
  hozzaad_szovegdoboz(ppt_tartalom$kpi_3_szoveg, st_kpi_cim, left = 9.0, top = 2.45, width = 3.6, height = 0.7, igazitas = "center") |>
  hozzaad_szovegdoboz("Fő megállapítások:", st_fej, left = 0.6, top = 3.7, width = 12.1, height = 0.4) |>
  hozzaad_szovegdoboz(ppt_tartalom$d2_osszegzes, st_szoveg, left = 0.6, top = 4.2, width = 12.1, height = 2.6, felsorolas = TRUE)

# --- DIA 3: Adatforrás és módszertan (2 hasáb) ---
ppt <- officer::add_slide(ppt, layout = "Blank", master = "Office Theme") |>
  hozzaad_szovegdoboz(ppt_tartalom$d3_cim, st_cim, left = 0.6, top = 0.4, width = 12.1, height = 0.7) |>
  hozzaad_szines_sav("#F8FAFC", left = 0.6, top = 1.35, width = 5.85, height = 5.3) |>
  hozzaad_szines_sav("#F8FAFC", left = 6.85, top = 1.35, width = 5.85, height = 5.3) |>
  hozzaad_szovegdoboz(ppt_tartalom$d3_bal_cim, st_fej, left = 0.85, top = 1.55, width = 5.35, height = 0.5) |>
  hozzaad_szovegdoboz(ppt_tartalom$d3_bal_pontok, st_szoveg, left = 0.85, top = 2.2, width = 5.35, height = 4.2, felsorolas = TRUE) |>
  hozzaad_szovegdoboz(ppt_tartalom$d3_jobb_cim, st_fej, left = 7.1, top = 1.55, width = 5.35, height = 0.5) |>
  hozzaad_szovegdoboz(ppt_tartalom$d3_jobb_pontok, st_szoveg, left = 7.1, top = 2.2, width = 5.35, height = 4.2, felsorolas = TRUE)

# --- DIA 4: Fő ábra (bal 2/3) + Kulcspontok (jobb 1/3) ---
ppt <- officer::add_slide(ppt, layout = "Blank", master = "Office Theme") |>
  hozzaad_szovegdoboz(ppt_tartalom$d4_cim, st_cim, left = 0.6, top = 0.4, width = 12.1, height = 0.7) |>
  hozzaad_abrat(demo_fo_abra, fo_abra_png, left = 0.6, top = 1.35, width = 8.1, height = 5.5) |>
  hozzaad_szines_sav("#F3F6FA", left = 8.95, top = 1.35, width = 3.75, height = 5.5) |>
  hozzaad_szovegdoboz("Mit látunk az ábrán?", st_fej, left = 9.15, top = 1.55, width = 3.35, height = 0.5) |>
  hozzaad_szovegdoboz(ppt_tartalom$d4_pontok, st_szoveg, left = 9.15, top = 2.15, width = 3.35, height = 4.5, felsorolas = TRUE)

# --- DIA 5: Két ábra egymás mellett ---
ppt <- officer::add_slide(ppt, layout = "Blank", master = "Office Theme") |>
  hozzaad_szovegdoboz(ppt_tartalom$d5_cim, st_cim, left = 0.6, top = 0.4, width = 12.1, height = 0.7) |>
  hozzaad_szovegdoboz(ppt_tartalom$d5_bal_felirat, st_fej, left = 0.6, top = 1.25, width = 5.9, height = 0.4) |>
  hozzaad_abrat(demo_bal_abra, bal_abra_png, left = 0.6, top = 1.7, width = 5.9, height = 5.1) |>
  hozzaad_szovegdoboz(ppt_tartalom$d5_jobb_felirat, st_fej, left = 6.8, top = 1.25, width = 5.9, height = 0.4) |>
  hozzaad_abrat(demo_jobb_abra, jobb_abra_png, left = 6.8, top = 1.7, width = 5.9, height = 5.1)

# --- DIA 6: Statisztikai eredménytábla (flextable) ---
ft_ppt <- flextable::flextable(demo_tabla_df) |>
  flextable::theme_vanilla() |>
  flextable::bg(part = "header", bg = "#003366") |>
  flextable::color(part = "header", color = "white") |>
  flextable::bold(part = "header", bold = TRUE) |>
  flextable::fontsize(part = "all", size = 14) |>
  flextable::padding(padding = 8, part = "all") |>
  flextable::width(width = c(4.5, 2.5, 2.5, 2.5))

ppt <- officer::add_slide(ppt, layout = "Blank", master = "Office Theme") |>
  hozzaad_szovegdoboz(ppt_tartalom$d6_cim, st_cim, left = 0.6, top = 0.4, width = 12.1, height = 0.7) |>
  officer::ph_with(ft_ppt, location = officer::ph_location(left = 0.65, top = 1.6, width = 12.0, height = 4.2)) |>
  hozzaad_szovegdoboz(ppt_tartalom$d6_megjegyzes, st_lablec, left = 0.65, top = 6.3, width = 12.0, height = 0.5)

# --- DIA 7: Következtetések és javaslatok ---
ppt <- officer::add_slide(ppt, layout = "Blank", master = "Office Theme") |>
  hozzaad_szovegdoboz(ppt_tartalom$d7_cim, st_cim, left = 0.6, top = 0.4, width = 12.1, height = 0.7) |>
  hozzaad_szines_sav("#003366", left = 0.6, top = 1.4, width = 0.12, height = 5.2) |>
  hozzaad_szovegdoboz(ppt_tartalom$d7_pontok, officer::fp_text(font.size = 16, color = "#1F2937", font.family = "Calibri"),
                      left = 0.95, top = 1.5, width = 11.6, height = 5.0, felsorolas = FALSE)

# --- DIA 8: Záró dia ---
ppt <- officer::add_slide(ppt, layout = "Blank", master = "Office Theme") |>
  hozzaad_szines_sav("#003366", left = 0, top = 0, width = dia_sz, height = dia_m) |>
  hozzaad_szovegdoboz(ppt_tartalom$d8_cim, officer::fp_text(font.size = 40, bold = TRUE, color = "white", font.family = "Calibri"),
                      left = 1.0, top = 2.6, width = 11.3, height = 1.2, igazitas = "center") |>
  hozzaad_szovegdoboz(ppt_tartalom$d8_alcim, officer::fp_text(font.size = 18, color = "#D1D5DB", font.family = "Calibri"),
                      left = 1.0, top = 4.0, width = 11.3, height = 0.8, igazitas = "center")

print(ppt, target = kimeneti_ppt)
cat("\nPowerPoint prezentáció sikeresen legenerálva:", kimeneti_ppt, "\n")
