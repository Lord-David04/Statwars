# ==============================================================================
# 00_csomag_telepito.R
# Cél: A StatWars döntőhöz szükséges R csomagok egyszeri telepítése és a
#      munkakönyvtárak (adatok/, output/) létrehozása.
# Mikor futtasd: OTTHON, internetkapcsolattal a verseny előtt!
# ==============================================================================

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
telepits_halado_csomagokat <- TRUE   # FALSE = csak az alap tidyverse/Excel csomagok
cran_tukor <- "https://cloud.r-project.org"

# === 2. CSOMAGLISTÁK ===
alap_csomagok <- c(
  "tidyverse", "readxl", "writexl", "openxlsx", "haven",
  "janitor", "skimr", "scales", "ggrepel", "patchwork",
  "lubridate", "stringi"
)

halado_csomagok <- c(
  # Hiányzó adatok és adattisztítás
  "naniar", "mice", "VIM",
  # Vizualizáció
  "ggridges", "RColorBrewer", "viridis",
  # Hipotézisvizsgálat és leíró statisztika
  "car", "rstatix", "DescTools", "Hmisc", "ineq",
  # Modellezés
  "lmtest", "sandwich", "broom", "modelsummary", "gtsummary",
  "pROC", "forecast", "tseries", "factoextra", "cluster", "plm", "zoo",
  # Térkép
  "sf", "giscoR",
  # Export és PPT
  "officer", "flextable", "rvg"
)

cel_csomagok <- if (telepits_halado_csomagokat) {
  c(alap_csomagok, halado_csomagok)
} else {
  alap_csomagok
}

# === 3. MUNKAKÖNYVTÁRAK LÉTREHOZÁSA ===
mappak <- c("adatok", "output", "output/abrak", "output/tablak", "output/ppt")
for (m in mappak) {
  if (!dir.exists(m)) {
    dir.create(m, recursive = TRUE, showWarnings = FALSE)
    message("Mappa létrehozva: ", m)
  }
}

# === 4. TELEPÍTÉS HIBATŰRŐ MÓDON ===
options(repos = c(CRAN = cran_tukor))
telepitett <- rownames(installed.packages())
hianyzo <- setdiff(cel_csomagok, telepitett)

if (length(hianyzo) == 0) {
  message("Minden csomag már telepítve van! (", length(cel_csomagok), " db)")
} else {
  message("Telepítendő csomagok (", length(hianyzo), " db): ", paste(hianyzo, collapse = ", "))
}

sikeres <- character(0)
sikertelen <- character(0)

for (pkg in hianyzo) {
  message("---> Telepítés: ", pkg)
  ok <- tryCatch({
    install.packages(pkg, dependencies = TRUE, quiet = FALSE)
    requireNamespace(pkg, quietly = TRUE)
  }, error = function(e) {
    message("HIBA (", pkg, "): ", conditionMessage(e))
    FALSE
  })
  if (isTRUE(ok)) {
    sikeres <- c(sikeres, pkg)
  } else {
    sikertelen <- c(sikertelen, pkg)
  }
}

# === 5. ÖSSZEFOGLALÓ ===
cat("\n================ TELEPÍTÉSI ÖSSZEFOGLALÓ ================\n")
cat("Összes ellenőrzött csomag:", length(cel_csomagok), "\n")
cat("Már korábban megvolt:", length(intersect(cel_csomagok, telepitett)), "\n")
cat("Most sikeresen telepítve:", length(sikeres), "\n")
if (length(sikertelen) > 0) {
  cat("SIKERTELEN csomagok:", paste(sikertelen, collapse = ", "), "\n")
  cat("Tipp: Próbáld meg őket külön újratelepíteni, vagy ellenőrizd az Rtools / rendszerkönyvtárakat.\n")
} else {
  cat("Minden csomag rendben betölthető!\n")
}
cat("==========================================================\n")
