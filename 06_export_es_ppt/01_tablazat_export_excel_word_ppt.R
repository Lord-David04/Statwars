# ==============================================================================
# 01_tablazat_export_excel_word_ppt.R
# Cél: Ne kelljen kézzel formázgatni a táblázatokat Excelben, Wordben vagy PPT-ben!
#      1) Többlapos, formázott Excel export (openxlsx: sötétkék fejléc,
#         fehér félkövér betű, rögzített fejléc, autofilter, automatikus oszlopszélesség)
#      2) Zsűri-kész `flextable` objektum (magyar tizedesvesszővel, sávos színezéssel),
#         amely menthető Wordbe (.docx), PPT-be (.pptx), vagy képfájlként (.png).
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
tablak_listaja <- NULL               # Pl.: list("Összesítő" = df1, "Regresszió" = df2)
fo_tabla <- NULL                     # Word/flextable exporthoz (ha NULL, az 1. elemet használja)

excel_fajlnev <- "output/tablak/formazott_eredmenyek.xlsx"
word_fajlnev  <- "output/tablak/formazott_tabla.docx"
tizedesek_szama <- 1

# === 2. MINTA ADAT ===
if (hasznalj_minta_adatot || is.null(tablak_listaja)) {
  minta_1 <- tibble::tibble(
    Régió = c("Budapest", "Nyugat-Dunántúl", "Közép-Dunántúl", "Dél-Alföld", "Észak-Magyarország"),
    `Átlagkereset (Ft)` = c(742150, 635400, 595200, 515300, 488900),
    `Foglalkoztatottság (%)` = c(77.8, 76.9, 75.4, 71.9, 68.2),
    `Változás (2019–2024)` = c(3.7, 3.4, 3.6, 4.7, 3.7)
  )
  minta_2 <- tibble::tibble(
    Mutató = c("R²", "Korrigált R²", "Megfigyelések (N)", "F-statisztika"),
    Érték = c(0.842, 0.831, 160, 72.4)
  )
  tablak_listaja <- list("Regionális_adatok" = minta_1, "Modell_mutatók" = minta_2)
}

if (is.null(fo_tabla)) fo_tabla <- tablak_listaja[[1]]

# === 3. FORMÁZOTT TÖBBLAPOS EXCEL EXPORT (openxlsx) ===
export_formazott_excel <- function(lista, utvonal) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    warning("Az openxlsx nincs telepítve, alap writexl mentés fut...")
    if (requireNamespace("writexl", quietly = TRUE)) writexl::write_xlsx(lista, utvonal)
    return(invisible(NULL))
  }
  mappa <- dirname(utvonal)
  if (!dir.exists(mappa)) dir.create(mappa, recursive = TRUE, showWarnings = FALSE)

  wb <- openxlsx::createWorkbook()
  fejlec_stilus <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 11, fontColour = "#FFFFFF",
    fgFill = "#003366", halign = "center", valign = "center",
    textDecoration = "bold", border = "Bottom", borderColour = "#002244"
  )
  torzs_stilus <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 10, valign = "center",
    border = "Bottom", borderColour = "#E5E7EB"
  )
  paros_sor_stilus <- openxlsx::createStyle(fgFill = "#F3F6FA")
  szam_stilus <- openxlsx::createStyle(numFmt = "#,##0.0")

  for (lap_nev in names(lista)) {
    df_lap <- as.data.frame(lista[[lap_nev]])
    rovid_nev <- substr(gsub("[\\[\\]\\*\\?/\\\\:]", "_", lap_nev), 1, 31)
    openxlsx::addWorksheet(wb, rovid_nev)
    openxlsx::writeData(wb, sheet = rovid_nev, x = df_lap, startRow = 1, startCol = 1)

    n_sor <- nrow(df_lap) + 1
    n_osz <- ncol(df_lap)

    openxlsx::addStyle(wb, rovid_nev, fejlec_stilus, rows = 1, cols = 1:n_osz, gridExpand = TRUE)
    openxlsx::setRowHeights(wb, rovid_nev, rows = 1, heights = 24)

    if (nrow(df_lap) > 0) {
      openxlsx::addStyle(wb, rovid_nev, torzs_stilus, rows = 2:n_sor, cols = 1:n_osz, gridExpand = TRUE)
      paros_sorok <- seq(3, n_sor, by = 2)
      if (length(paros_sorok) > 0) {
        openxlsx::addStyle(wb, rovid_nev, paros_sor_stilus, rows = paros_sorok, cols = 1:n_osz, gridExpand = TRUE, stack = TRUE)
      }
      num_oszlopok <- which(sapply(df_lap, is.numeric))
      if (length(num_oszlopok) > 0) {
        openxlsx::addStyle(wb, rovid_nev, szam_stilus, rows = 2:n_sor, cols = num_oszlopok, gridExpand = TRUE, stack = TRUE)
      }
    }

    openxlsx::freezePane(wb, rovid_nev, firstRow = TRUE)
    openxlsx::addFilter(wb, rovid_nev, rows = 1, cols = 1:n_osz)
    openxlsx::setColWidths(wb, rovid_nev, cols = 1:n_osz, widths = "auto")
  }

  openxlsx::saveWorkbook(wb, utvonal, overwrite = TRUE)
  message("Formázott Excel mentve: ", utvonal)
}

export_formazott_excel(tablak_listaja, excel_fajlnev)

# === 4. STATWARS FLEXTABLE KÉSZÍTŐ ÉS WORD EXPORT ===
keszit_statwars_tablat <- function(df, tizedes = 1, fejlec_szin = "#003366") {
  if (!requireNamespace("flextable", quietly = TRUE)) {
    stop("A formázott táblához telepítsd a `flextable` csomagot!")
  }
  ft <- flextable::flextable(df) |>
    flextable::colformat_double(digits = tizedes, big.mark = " ", decimal.mark = ",") |>
    flextable::colformat_int(big.mark = " ") |>
    flextable::theme_vanilla() |>
    flextable::bg(part = "header", bg = fejlec_szin) |>
    flextable::color(part = "header", color = "white") |>
    flextable::bold(part = "header", bold = TRUE) |>
    flextable::fontsize(part = "header", size = 11) |>
    flextable::fontsize(part = "body", size = 10) |>
    flextable::bg(i = seq(2, nrow(df), by = 2), part = "body", bg = "#F3F6FA") |>
    flextable::padding(padding = 5, part = "all") |>
    flextable::autofit()
  ft
}

if (requireNamespace("flextable", quietly = TRUE)) {
  ft_eredmeny <- keszit_statwars_tablat(fo_tabla, tizedes = tizedesek_szama)
  print(ft_eredmeny)

  if (requireNamespace("officer", quietly = TRUE)) {
    mappa <- dirname(word_fajlnev)
    if (!dir.exists(mappa)) dir.create(mappa, recursive = TRUE, showWarnings = FALSE)
    doc <- officer::read_docx() |>
      officer::body_add_par("StatWars Eredménytábla", style = "heading 1") |>
      flextable::body_add_flextable(ft_eredmeny)
    print(doc, target = word_fajlnev)
    message("Formázott Word tábla mentve: ", word_fajlnev)
  }
}
