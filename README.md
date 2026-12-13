# KSH StatWars Döntő — Plug-and-Play R Kódtár és PPT Generátor

> **Részletes stratégia és csapat-munkafolyamat:** Olvasd el a [HASZNALATI_UTMUTATO_ES_STRATEGIA.md](HASZNALATI_UTMUTATO_ES_STRATEGIA.md) fájlt (4 aranyszabály, csapat-munkamegosztás, időbeosztás, 6 villám-recept és tipikus buktatók).

Ez a repó arra készült, hogy a **KSH StatWars döntőjén** ne az R-szintaxison, grafikonformázáson, hiányzó adatok kezelésén vagy táblázatformázáson menjen el a drága idő, hanem minden gyakori statisztikai és adatvizualizációs feladatra legyen egy **azonnal használható, felparaméterezhető sablon**.

Minden `.R` fájl ugyanazt a logikát követi:
1. A fájl legfelső blokkjában (`# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===`) csak a **dataframe nevét**, a **változóneveket (idézőjelben, stringként)** és pár kapcsolót kell átírnod.
2. Minden script rendelkezik egy `hasznalj_minta_adatot <- TRUE` kapcsolóval, így a döntő előtt **önállóan is kipróbálható**, a döntő napján pedig elég `FALSE`-ra állítani.
3. Minden ábra automatikusan egységes, projektorbarát KSH/StatWars stílust kap (`theme_statwars()`), és 16:9-es PPT-kompatibilis méretben menthető az `output/abrak/` mappába.

---

## 5 lépéses indítás a döntő napján

1. **Nyisd meg a projekt mappáját RStudióban** (`Session -> Set Working Directory -> To Source File Location` vagy nyiss belőle egy RStudio Projektet).
2. **Töltsd be az egységes stílust és segédfüggvényeket** egyszer a munkamenet elején:
   ```r
   source("00_setup/01_stilus_es_segedfuggvenyek.R")
   ```
3. **Olvasd be és profilozd az adatot**:
   - `01_beolvasas_es_tisztitas/01_adatbeolvasas_univerzalis.R`
   - `01_beolvasas_es_tisztitas/02_gyors_adatprofil_eda.R`
4. **Tisztítsd meg a problémás részeket** (hiányzó adatok, outlierek, KSH vármegye/dátum kódok, pivot/merge).
5. **Készíts ábrákat, teszteket, modelleket**, majd dobd össze az alapot a **PowerPoint generátorral** (`06_export_es_ppt/02_ppt_generalo_sablon.R`).

---

## Felkészülési teendők a döntő ELŐTT (otthon, internetkapcsolattal)

- [ ] Futtasd le egyszer a `00_setup/00_csomag_telepito.R` scriptet (minden szükséges CRAN csomagot telepít és létrehozza a mappákat).
- [ ] Futtasd le egyszer a `05_vizualizacio/06_magyarorszag_terkep.R` scriptet! Ez letölti és elmenti az `adatok/hu_nuts3.rds` és `adatok/hu_nuts2.rds` térképfájlokat, így **internet nélkül is** működni fog a vármegyei és régiós térkép a döntőn.
- [ ] Próbáld ki a `06_export_es_ppt/02_ppt_generalo_sablon.R` scriptet, és ellenőrizd a legenerált `.pptx` fájlt.

---

## Milyen feladathoz melyik fájlt nyisd meg? (Gyorskereső)

| Feladat | Script / Dokumentum |
|---|---|
| **Csomagok telepítése, mappák létrehozása** | [`00_setup/00_csomag_telepito.R`](00_setup/00_csomag_telepito.R) |
| **Egységes StatWars színek, téma, magyar számformátum, ábra/tábla mentő** | [`00_setup/01_stilus_es_segedfuggvenyek.R`](00_setup/01_stilus_es_segedfuggvenyek.R) |
| **CSV / Excel / SPSS / Stata / RDS beolvasás (akár több munkalap egyszerre)** | [`01_beolvasas_es_tisztitas/01_adatbeolvasas_univerzalis.R`](01_beolvasas_es_tisztitas/01_adatbeolvasas_univerzalis.R) |
| **Első ránézés, adatprofil, NA%, duplikátumok, alapstatisztikák Excelbe** | [`01_beolvasas_es_tisztitas/02_gyors_adatprofil_eda.R`](01_beolvasas_es_tisztitas/02_gyors_adatprofil_eda.R) |
| **Hiányzó adatok (NA elemzés, MCAR, törlés, átlag/medián/csoport, LOCF, interpoláció, kNN, MICE)** | [`01_beolvasas_es_tisztitas/03_hianyzo_adatok_kezelese.R`](01_beolvasas_es_tisztitas/03_hianyzo_adatok_kezelese.R) |
| **Kiugró értékek (IQR, Z-score, MAD észlelés + winsorizálás / törlés / log)** | [`01_beolvasas_es_tisztitas/04_kiugro_ertekek_outlierek.R`](01_beolvasas_es_tisztitas/04_kiugro_ertekek_outlierek.R) |
| **Szöveges számok ("12 345 Ft"), magyar dátumok, KSH vármegye/NUTS kódok párosítása** | [`01_beolvasas_es_tisztitas/05_adattisztitas_szoveg_datum_ksh_kodok.R`](01_beolvasas_es_tisztitas/05_adattisztitas_szoveg_datum_ksh_kodok.R) |
| **Wide <-> Long átalakítás, biztonságos join diagnosztikával, korcsoportok/kvintilisek** | [`01_beolvasas_es_tisztitas/06_atalakitas_merge_pivot_kategorizalas.R`](01_beolvasas_es_tisztitas/06_atalakitas_merge_pivot_kategorizalas.R) |
| **Leíró statisztika csoportonként és súlyozottan is** | [`02_leiro_statisztika/01_leiro_statisztika_es_csoportok.R`](02_leiro_statisztika/01_leiro_statisztika_es_csoportok.R) |
| **Kereszttábla, megoszlások, publikációs "Table 1"** | [`02_leiro_statisztika/02_kereszttabla_es_megoszlas.R`](02_leiro_statisztika/02_kereszttabla_es_megoszlas.R) |
| **Láncindex, bázisindex, CAGR, reálérték, Gini, Lorenz-görbe, HHI, S80/S20** | [`02_leiro_statisztika/03_viszonyszamok_indexek_egyenlotlenseg.R`](02_leiro_statisztika/03_viszonyszamok_indexek_egyenlotlenseg.R) |
| **2 vagy 3+ csoport összehasonlítása (t-próba, Wilcoxon, ANOVA, Kruskal + poszt-hoc + hatásméret)** | [`03_hipotezisvizsgalat/01_ket_es_tobbcsoport_tesztek.R`](03_hipotezisvizsgalat/01_ket_es_tobbcsoport_tesztek.R) |
| **Korrelációs hőtérkép (Pearson/Spearman), Khi-négyzet, Fisher, Cramér-V, reziduum hőtérkép** | [`03_hipotezisvizsgalat/02_korrelacio_es_kategorikus_tesztek.R`](03_hipotezisvizsgalat/02_korrelacio_es_kategorikus_tesztek.R) |
| **Lineáris regresszió (OLS), robusztus HC3 SE, VIF, diagnosztika, forest plot, táblázat** | [`04_modellezes/01_linearis_regresszio_es_diagnosztika.R`](04_modellezes/01_linearis_regresszio_es_diagnosztika.R) |
| **Logisztikus regresszió, Odds Ratio (OR), ROC-görbe, AUC, konfúziós mátrix** | [`04_modellezes/02_logisztikus_regresszio_es_roc.R`](04_modellezes/02_logisztikus_regresszio_es_roc.R) |
| **Idősor elemzés, STL dekompozíció, ADF, auto.arima vs ETS, előrejelzés fan chart** | [`04_modellezes/03_idosor_elemzes_es_elorejelzes.R`](04_modellezes/03_idosor_elemzes_es_elorejelzes.R) |
| **PCA (főkomponens-analízis), könyök/sziluett, K-means és hierarchikus klaszterezés** | [`04_modellezes/04_klaszterezes_es_pca.R`](04_modellezes/04_klaszterezes_es_pca.R) |
| **Panelregresszió (Pooled/FE/RE, Hausman, klaszterezett SE) és Diff-in-Diff (DiD)** | [`04_modellezes/05_panel_es_did_elemzes.R`](04_modellezes/05_panel_es_did_elemzes.R) |
| **Oszlop-, rangsor-, lollipop-, csoportosított és 100%-os halmozott ábrák** | [`05_vizualizacio/01_oszlop_es_rangsor_abrak.R`](05_vizualizacio/01_oszlop_es_rangsor_abrak.R) |
| **Többvonalas, bázisindex, small multiples és halmozott terület ábrák** | [`05_vizualizacio/02_vonal_es_idosor_abrak.R`](05_vizualizacio/02_vonal_es_idosor_abrak.R) |
| **Hisztogram + sűrűség, violin + boxplot, ridgeline eloszlás ábrák** | [`05_vizualizacio/03_eloszlas_abrak.R`](05_vizualizacio/03_eloszlas_abrak.R) |
| **Szórásdiagram trendvonallal (r, R², p) és buborékdiagram kvadránsokkal** | [`05_vizualizacio/04_kapcsolat_szoras_buborek.R`](05_vizualizacio/04_kapcsolat_szoras_buborek.R) |
| **Dumbbell (előtte-utána), Slopegraph (rangsorváltás) és Waterfall (vízesés) ábrák** | [`05_vizualizacio/05_valtozas_dumbbell_slope_waterfall.R`](05_vizualizacio/05_valtozas_dumbbell_slope_waterfall.R) |
| **Magyarország vármegyei (NUTS3) és régiós (NUTS2) térkép (offline cache-sel)** | [`05_vizualizacio/06_magyarorszag_terkep.R`](05_vizualizacio/06_magyarorszag_terkep.R) |
| **Demográfiai korfa (összehasonlító év körvonalával is)** | [`05_vizualizacio/07_korfa_demografia.R`](05_vizualizacio/07_korfa_demografia.R) |
| **Formázott Excel (multi-sheet) és Word/PPT-kész `flextable` export** | [`06_export_es_ppt/01_tablazat_export_excel_word_ppt.R`](06_export_es_ppt/01_tablazat_export_excel_word_ppt.R) |
| **Automatikus 8 diás StatWars 16:9 PowerPoint (PPT) generátor** | [`06_export_es_ppt/02_ppt_generalo_sablon.R`](06_export_es_ppt/02_ppt_generalo_sablon.R) |
| **Prezentációs sztoriív és zsűri tippek** | [`06_export_es_ppt/PPT_STRUKTURA_ES_ZSURITIPPEK.md`](06_export_es_ppt/PPT_STRUKTURA_ES_ZSURITIPPEK.md) |

---

## Feltöltés GitHubra (terminálból)

```bash
git init
git add .
git commit -m "StatWars donto R sablonok es PPT generator"
git branch -M main
git remote add origin https://github.com/FELHASZNALONEV/statwars-donto.git
git push -u origin main
```
