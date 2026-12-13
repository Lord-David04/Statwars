# ==============================================================================
# 01_stilus_es_segedfuggvenyek.R
# Cél: Egységes KSH / StatWars színpaletta, projektorbarát ggplot2 téma,
#      magyar szám- és százalékformázás, valamint gyors ábra- és táblamentő.
# Használat: Munkamenet elején elég egyszer lefuttatni:
#            source("00_setup/01_stilus_es_segedfuggvenyek.R")
# ==============================================================================

suppressPackageStartupMessages({
  library(ggplot2)
  library(scales)
})

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
alapertelmezett_forras <- "Forrás: KSH"
alapertelmezett_betutipus <- ""          # Üres = rendszer alapértelmezett sans-serif (biztosan működik)
alapertelmezett_betumeret <- 12
abra_kimeneti_mappa <- "output/abrak"
tabla_kimeneti_mappa <- "output/tablak"

# === 2. EGYSÉGES STATWARS SZÍNPALETTA ===
# KSH-ihletésű sötétkék + jól elkülönülő, színvak-barát kiegészítő színek
statwars_szinek <- list(
  sotetkek   = "#003366",
  turkiz     = "#008080",
  korall     = "#D95F02",
  arany      = "#E6AB02",
  lila       = "#7570B3",
  zold       = "#1B9E77",
  rozsaszín  = "#E7298A",
  palaszurke = "#636363",
  halvanyszurke = "#D9D9D9",
  piros      = "#C0392B",
  kek_vilagos = "#4E79A7"
)

statwars_paletta <- c(
  "#003366", # 1. Sötétkék (fő kiemelés)
  "#D95F02", # 2. Narancs-korall (kontraszt)
  "#008080", # 3. Türkiz
  "#E6AB02", # 4. Arany-okker
  "#7570B3", # 5. Lila
  "#1B9E77", # 6. Smaragdzöld
  "#E7298A", # 7. Magenta
  "#636363"  # 8. Semleges szürke
)

statwars_divergens <- c("#B2182B", "#F4A582", "#F7F7F7", "#92C5DE", "#003366")

scale_color_statwars <- function(...) {
  ggplot2::scale_color_manual(values = statwars_paletta, ...)
}

scale_fill_statwars <- function(...) {
  ggplot2::scale_fill_manual(values = statwars_paletta, ...)
}

# === 3. PROJEKTORBARÁT GGPLOT2 TÉMA ===
theme_statwars <- function(
    alap_betumeret = alapertelmezett_betumeret,
    racs = "y",
    legenda_pozicio = "top"
) {
  t <- ggplot2::theme_minimal(
    base_size = alap_betumeret,
    base_family = alapertelmezett_betutipus
  ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold",
        size = ggplot2::rel(1.25),
        color = "#111827",
        margin = ggplot2::margin(b = 4)
      ),
      plot.subtitle = ggplot2::element_text(
        size = ggplot2::rel(0.95),
        color = "#4B5563",
        margin = ggplot2::margin(b = 10)
      ),
      plot.caption = ggplot2::element_text(
        face = "italic",
        size = ggplot2::rel(0.8),
        color = "#6B7280",
        hjust = 1,
        margin = ggplot2::margin(t = 8)
      ),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      axis.title = ggplot2::element_text(
        face = "bold",
        size = ggplot2::rel(0.92),
        color = "#1F2937"
      ),
      axis.text = ggplot2::element_text(
        size = ggplot2::rel(0.88),
        color = "#374151"
      ),
      legend.position = legenda_pozicio,
      legend.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(0.88)),
      legend.text = ggplot2::element_text(size = ggplot2::rel(0.85)),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#E5E7EB", linewidth = 0.45),
      strip.text = ggplot2::element_text(
        face = "bold",
        size = ggplot2::rel(0.95),
        color = "#003366"
      ),
      strip.background = ggplot2::element_rect(fill = "#F3F4F6", color = NA),
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      plot.margin = ggplot2::margin(12, 14, 10, 12)
    )

  if (racs == "none") {
    t <- t + ggplot2::theme(panel.grid.major = ggplot2::element_blank())
  } else if (racs == "y") {
    t <- t + ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
  } else if (racs == "x") {
    t <- t + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  }
  t
}

# === 4. MAGYAR SZÁM- ÉS SZÁZALÉKFORMÁZÁS ===
fmt_szam <- function(x, tizedes = 1) {
  acc <- 10^(-tizedes)
  scales::number(
    x,
    accuracy = acc,
    big.mark = " ",
    decimal.mark = ","
  )
}

fmt_pct <- function(x, tizedes = 1, szoroz = TRUE) {
  acc <- 10^(-tizedes)
  skala <- if (szoroz) 100 else 1
  scales::percent(
    x,
    accuracy = acc,
    scale = skala,
    big.mark = " ",
    decimal.mark = ",",
    suffix = "%"
  )
}

fmt_ft <- function(x, tizedes = 0, egyseg = " Ft") {
  paste0(fmt_szam(x, tizedes = tizedes), egyseg)
}

scale_y_hu <- function(tizedes = 0, ...) {
  acc <- 10^(-tizedes)
  ggplot2::scale_y_continuous(
    labels = scales::label_number(accuracy = acc, big.mark = " ", decimal.mark = ","),
    ...
  )
}

scale_x_hu <- function(tizedes = 0, ...) {
  acc <- 10^(-tizedes)
  ggplot2::scale_x_continuous(
    labels = scales::label_number(accuracy = acc, big.mark = " ", decimal.mark = ","),
    ...
  )
}

scale_y_pct_hu <- function(tizedes = 1, szoroz = TRUE, ...) {
  acc <- 10^(-tizedes)
  skala <- if (szoroz) 100 else 1
  ggplot2::scale_y_continuous(
    labels = scales::label_percent(accuracy = acc, scale = skala, big.mark = " ", decimal.mark = ",", suffix = "%"),
    ...
  )
}

scale_x_pct_hu <- function(tizedes = 1, szoroz = TRUE, ...) {
  acc <- 10^(-tizedes)
  skala <- if (szoroz) 100 else 1
  ggplot2::scale_x_continuous(
    labels = scales::label_percent(accuracy = acc, scale = skala, big.mark = " ", decimal.mark = ",", suffix = "%"),
    ...
  )
}

# === 5. BIZTONSÁGOS FORMULA- SEGÉD (ÉKEZETES/SZÓKÖZÖS OSZLOPNEVEKHEZ) ===
bt <- function(x) {
  paste0("`", gsub("`", "", x), "`")
}

# === 6. ÁBRA ÉS TÁBLA MENTÉS (16:9 PPT MÉRETEKKEL) ===
mentes_abra <- function(
    plot,
    fajlnev,
    meret = "teljes_dia",
    mappa = abra_kimeneti_mappa,
    svg_is = FALSE,
    dpi = 300
) {
  if (!dir.exists(mappa)) dir.create(mappa, recursive = TRUE, showWarnings = FALSE)
  alap_nev <- tools::file_path_sans_ext(basename(fajlnev))

  meretek <- list(
    teljes_dia = c(w = 28, h = 15),
    fel_dia    = c(w = 14, h = 14),
    negyzet    = c(w = 16, h = 16),
    magas      = c(w = 18, h = 22),
    szeles     = c(w = 30, h = 12)
  )
  dim <- if (meret %in% names(meretek)) meretek[[meret]] else meretek[["teljes_dia"]]

  png_ut <- file.path(mappa, paste0(alap_nev, ".png"))
  ggplot2::ggsave(
    filename = png_ut,
    plot = plot,
    width = dim["w"],
    height = dim["h"],
    units = "cm",
    dpi = dpi,
    bg = "white"
  )
  message("Ábra elmentve: ", png_ut)

  if (isTRUE(svg_is)) {
    svg_ut <- file.path(mappa, paste0(alap_nev, ".svg"))
    ggplot2::ggsave(
      filename = svg_ut,
      plot = plot,
      width = dim["w"],
      height = dim["h"],
      units = "cm",
      bg = "white"
    )
    message("SVG elmentve: ", svg_ut)
  }
  invisible(png_ut)
}

mentes_tabla <- function(
    df,
    fajlnev,
    mappa = tabla_kimeneti_mappa,
    csv_is = TRUE
) {
  if (!dir.exists(mappa)) dir.create(mappa, recursive = TRUE, showWarnings = FALSE)
  alap_nev <- tools::file_path_sans_ext(basename(fajlnev))

  if (requireNamespace("writexl", quietly = TRUE)) {
    xlsx_ut <- file.path(mappa, paste0(alap_nev, ".xlsx"))
    writexl::write_xlsx(df, path = xlsx_ut)
    message("Excel tábla elmentve: ", xlsx_ut)
  }
  if (isTRUE(csv_is)) {
    csv_ut <- file.path(mappa, paste0(alap_nev, ".csv"))
    utils::write.csv2(df, file = csv_ut, row.names = FALSE, fileEncoding = "UTF-8")
    message("CSV tábla elmentve (UTF-8, pontosvesszős): ", csv_ut)
  }
  invisible(df)
}

message("StatWars stílus és segédfüggvények sikeresen betöltve.")
