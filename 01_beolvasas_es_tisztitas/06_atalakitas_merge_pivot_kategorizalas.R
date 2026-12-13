# ==============================================================================
# 06_atalakitas_merge_pivot_kategorizalas.R
# Cél: Három leggyakoribb tábla-átalakítási művelet egy helyen:
#      A) Széles (wide) <-> Hosszú (long) alakítás (pl. KSH év-oszlopok)
#      B) Biztonságos táblaösszefűzés (join) kulcs- és sorszám-diagnosztikával
#      C) Kategorizálás: egyedi korcsoportok, kvintilisek, ritka kategóriák összevonása
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
})

if (!exists("theme_statwars") && file.exists("00_setup/01_stilus_es_segedfuggvenyek.R")) {
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
}

# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
hasznalj_minta_adatot <- TRUE
muvelet <- "mind"                    # "pivot_hosszura", "pivot_szelesre", "join", "kategorizalas", "mind"

# --- A) Pivot beállítások ---
adat_pivot <- NULL
pivot_fix_oszlopok <- c("varmegye")
pivot_ertek_oszlopok <- c("2021", "2022", "2023", "2024") # Széles -> hosszúhoz
uj_nev_oszlop <- "ev"
uj_ertek_oszlop <- "lakossag_fo"

# --- B) Biztonságos Join beállítások ---
bal_tabla <- NULL
jobb_tabla <- NULL
join_kulcs <- c("varmegye")          # Eltérő oszlopneveknél: c("bal_nev" = "jobb_nev")
join_tipus <- "left"                 # "left", "inner", "full"

# --- C) Kategorizálás beállítások ---
adat_kat <- NULL
numerikus_bemenet <- "eletkor"
uj_korcsoport_oszlop <- "korcsoport"
vagas_hatarok <- c(-Inf, 17, 29, 49, 64, Inf)
vagas_cimkek  <- c("0-17 év", "18-29 év", "30-49 év", "50-64 év", "65+ év")
kvantilis_n <- 5                     # 5 = kvintilis, 10 = decilis

# === 2. MINTA ADATOK ===
if (hasznalj_minta_adatot) {
  adat_pivot <- tibble::tibble(
    varmegye = c("Budapest", "Pest", "Baranya"),
    `2021` = c(1723836, 1310000, 355000),
    `2022` = c(1685342, 1333533, 354022),
    `2023` = c(1686222, 1344100, 352500),
    `2024` = c(1688000, 1352000, 351000)
  )

  bal_tabla <- tibble::tibble(
    varmegye = c("Budapest", "Pest", "Baranya", "Ismeretlen"),
    ber_ft = c(685400, 560200, 465000, 410000)
  )
  jobb_tabla <- tibble::tibble(
    varmegye = c("Budapest", "Pest", "Baranya", "Zala"),
    regio = c("Budapest", "Pest", "Dél-Dunántúl", "Nyugat-Dunántúl")
  )

  set.seed(11)
  adat_kat <- tibble::tibble(
    szemely_id = 1:30,
    eletkor = sample(14:78, 30, replace = TRUE),
    jovedelem = round(rlnorm(30, 12.8, 0.4))
  )
}

# === 3A. WIDE <-> LONG ÁTALAKÍTÁS ===
if (muvelet %in% c("pivot_hosszura", "mind") && !is.null(adat_pivot)) {
  adat_hosszu <- adat_pivot |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(pivot_ertek_oszlopok),
      names_to = uj_nev_oszlop,
      values_to = uj_ertek_oszlop
    )
  # Ha az új név évszámokat tartalmaz, automatikusan számmá alakítjuk
  if (all(grepl("^\\d{4}$", adat_hosszu[[uj_nev_oszlop]]))) {
    adat_hosszu[[uj_nev_oszlop]] <- as.integer(adat_hosszu[[uj_nev_oszlop]])
  }
  cat("\n--- Wide -> Long eredmény (`adat_hosszu`) ---\n")
  print(head(adat_hosszu, 8))
}

if (muvelet == "pivot_szelesre" && exists("adat_hosszu")) {
  adat_szeles <- adat_hosszu |>
    tidyr::pivot_wider(
      names_from = dplyr::all_of(uj_nev_oszlop),
      values_from = dplyr::all_of(uj_ertek_oszlop)
    )
  cat("\n--- Long -> Wide eredmény (`adat_szeles`) ---\n")
  print(adat_szeles)
}

# === 3B. BIZTONSÁGOS JOIN DIAGNOSZTIKÁVAL ===
if (muvelet %in% c("join", "mind") && !is.null(bal_tabla) && !is.null(jobb_tabla)) {
  bal_kulcsok  <- if (is.null(names(join_kulcs))) join_kulcs else ifelse(names(join_kulcs) == "", join_kulcs, names(join_kulcs))
  jobb_kulcsok <- unname(join_kulcs)

  bal_dup  <- sum(duplicated(bal_tabla[, bal_kulcsok, drop = FALSE]))
  jobb_dup <- sum(duplicated(jobb_tabla[, jobb_kulcsok, drop = FALSE]))

  hiany_balrol  <- dplyr::anti_join(bal_tabla, jobb_tabla, by = join_kulcs)
  hiany_jobbrol <- dplyr::anti_join(jobb_tabla, bal_tabla, by = stats::setNames(bal_kulcsok, jobb_kulcsok))

  adat_osszekapcsolt <- switch(
    join_tipus,
    "left"  = dplyr::left_join(bal_tabla, jobb_tabla, by = join_kulcs),
    "inner" = dplyr::inner_join(bal_tabla, jobb_tabla, by = join_kulcs),
    "full"  = dplyr::full_join(bal_tabla, jobb_tabla, by = join_kulcs),
    stop("Érvénytelen `join_tipus`: ", join_tipus)
  )

  cat("\n================ JOIN DIAGNOSZTIKA ================\n")
  cat("Bal tábla sorai:", nrow(bal_tabla), "| Kulcs-duplikátumok:", bal_dup, "\n")
  cat("Jobb tábla sorai:", nrow(jobb_tabla), "| Kulcs-duplikátumok:", jobb_dup, "\n")
  cat("Eredmény sorai (`adat_osszekapcsolt`):", nrow(adat_osszekapcsolt), "\n")
  cat("Bal táblából nem illeszkedett:", nrow(hiany_balrol), "sor | Jobb táblából:", nrow(hiany_jobbrol), "sor\n")
  if (nrow(adat_osszekapcsolt) > nrow(bal_tabla) && join_tipus == "left") {
    warning("FIGYELEM: A left_join megnövelte a sorok számát (1:N kapcsolat vagy duplikált kulcs a jobb táblában)!")
  }
  if (nrow(hiany_balrol) > 0) {
    cat("Nem illeszkedő bal kulcsok (első 5):\n")
    print(head(hiany_balrol[, bal_kulcsok, drop = FALSE], 5))
  }
  cat("===================================================\n")
}

# === 3C. KATEGORIZÁLÁS ÉS KVINTILISEK ===
if (muvelet %in% c("kategorizalas", "mind") && !is.null(adat_kat)) {
  adat_kategorizalt <- adat_kat |>
    dplyr::mutate(
      "{uj_korcsoport_oszlop}" := cut(
        .data[[numerikus_bemenet]],
        breaks = vagas_hatarok,
        labels = vagas_cimkek,
        right = TRUE,
        include.lowest = TRUE
      ),
      kvintilis = factor(
        dplyr::ntile(.data[[numerikus_bemenet]], kvantilis_n),
        labels = paste0(1:kvantilis_n, ". ", ifelse(kvantilis_n == 5, "ötöd", "csoport"))
      )
    )
  cat("\n--- Kategorizálás eredménye (`adat_kategorizalt`) ---\n")
  print(dplyr::count(adat_kategorizalt, .data[[uj_korcsoport_oszlop]]))
}
