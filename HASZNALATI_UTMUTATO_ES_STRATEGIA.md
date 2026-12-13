# KSH StatWars Döntő — Használati Útmutató és Hatékonysági Stratégia

Ez az útmutató arra készült, hogy a **KSH StatWars döntőjén** ne csak kódjaitok legyenek, hanem egy olajozott, villámgyors munkafolyamatotok is, amivel a pepecselés helyett **az adatok mögötti sztorira, a statisztikai bizonyításra és az előadásra** koncentrálhattok.

---

## 1. A 4 aranyszabály (hogyan működnek a sablonok a gyakorlatban)

### 1.1 Fix munkakönyvtár és azonnali indulás
- Hozz létre a repó gyökerében egy **RStudio Projektet (`.Rproj`)**, és a döntőn mindig ennek a megnyitásával kezdj! Így a relatív útvonalak (`"00_setup/..."`, `"adatok/..."`, `"output/..."`) minden csapattag gépén pontosan ugyanúgy működnek.
- Minden R munkamenet első parancsa legyen:
  ```r
  source("00_setup/01_stilus_es_segedfuggvenyek.R")
  ```
  Ez betölti a közös StatWars színpalettát, a projektorbarát `theme_statwars()` témát, a magyar számformázókat (`fmt_szam()`, `fmt_pct()`) és a gyors ábra-/táblamentőket (`mentes_abra()`, `mentes_tabla()`).

### 1.2 Soha ne írd felül az eredeti sablonokat!
- A `01_...` – `06_...` mappákban lévő fájlok az **érinthetetlen alap-sablonok**.
- Ha a versenyen egy elemzést futtatsz, **mentsd le egy külön `munka/` mappába** (pl. `munka/01_sajat_beolvasas.R`, `munka/02_terkep_jovedelem.R`), vagy futtass le egy újabb másolatot, ha új ábra kell. Így ha bármi elromlik, az eredeti sablon 1 másodperc alatt újra rendelkezésre áll, és a nap végén is pontosan visszakövethető marad, melyik ábra milyen kódból született.

### 1.3 Csak az `1. BEÁLLÍTÁSOK` blokkot írd át!
Minden script legtetején találsz egy ilyen részt:
```r
# === 1. BEÁLLÍTÁSOK — CSAK EZT A BLOKKOT KELL ÁTÍRNOD! ===
```
- A változóneveket **mindig stringként (idézőjelben)** add meg, pl. `y_valtozo <- "brutto_kereset"`. A scriptek automatikusan kezelik az ékezetes vagy szóközös oszlopneveket is.
- A döntő napján **az első dolog**, amit átírsz egy megnyitott sablonban:
  ```r
  hasznalj_minta_adatot <- FALSE
  ```
  (Amíg ez `TRUE`-n marad, a script a beépített demo adaton fut le, hogy tesztelni tudd.)

### 1.4 "Egy igazságforrás": a közös `tiszta_adat.rds`
- Ne tisztítsa meg mindenki külön-külön ugyanazt az Excelt!
- Amint az adat-előkészítő végzett a beolvasással és tisztítással, mentse el a közös tiszta táblát:
  ```r
  saveRDS(tiszta_adat, "adatok/tiszta_adat.rds")
  ```
- Mindenki más a saját gépén csak ennyivel indul:
  ```r
  adat <- readRDS("adatok/tiszta_adat.rds")
  ```
  Így garantált, hogy minden grafikon, hipotézisvizsgálat és regresszió pontosan ugyanazokból a számokból és ugyanazzal az N-nel dolgozik (a zsűri azonnal kiszúrja, ha két dián eltér a minta elemszáma!).

---

## 2. Verseny ELŐTTI 30 perces felkészülés (otthon, internettel)

A döntő előtt **legalább 1-2 nappal** csináljátok végig ezt a csekklistát minden laptopon, amelyik ott lesz a versenyen:

1. **Csomagok telepítése:** Futtasd le a [`00_setup/00_csomag_telepito.R`](00_setup/00_csomag_telepito.R) fájlt. Ellenőrizd a konzol végén, hogy `SIKERTELEN csomagok` ne legyenek.
2. **Offline térkép cache elkészítése:** Futtasd le egyszer a [`05_vizualizacio/06_magyarorszag_terkep.R`](05_vizualizacio/06_magyarorszag_terkep.R) fájlt. Ellenőrizd, hogy létrejött-e az `adatok/hu_nuts3.rds` és az `adatok/hu_nuts2.rds`. Innentől **internet nélkül is** rajzol Magyarország-térképet.
3. **PPT generátor kipróbálása:** Futtasd le a [`06_export_es_ppt/02_ppt_generalo_sablon.R`](06_export_es_ppt/02_ppt_generalo_sablon.R) scriptet, és nyisd meg az `output/ppt/statwars_prezentacio.pptx` fájlt PowerPointban, hogy lásd, minden szöveg, KPI-kártya, ábra és táblázat szépen jelenik-e meg.
4. **GitHub szinkron:** Töltsd fel az egész repót GitHubra, és klónozzátok le minden csapattag laptopjára.
5. **15 perces mini főpróba:** Töltsetek le egy tetszőleges KSH STADAT táblát, és nézzétek meg stopperrel, mennyi idő alatt lesz belőle tiszta adat + 1 térkép + 1 regresszió + 1 PPT.

---

## 3. Csapat-munkamegosztás (hogyan dolgozzatok párhuzamosan 3–4 fővel)

A legnagyobb időnyereség az, ha nem egymásra vártok, hanem **szerepkörökre bontva, párhuzamosan** használjátok a mappákat:

| Szerepkör | Fő felelősség | Mely mappákból dolgozik? | Mit ad át a csapatnak? |
|---|---|---|---|
| **1. Adat-előkészítő ("Data Lead")** | Beolvasás, profilozás, NA/outlier döntés, KSH kódok, join/pivot | `01_beolvasas_es_tisztitas/` | `adatok/tiszta_adat.rds` + adatprofil + módszertani jegyzet (mit miért dobtunk/imputáltunk) |
| **2. Statisztikus / Modellező** | Leírók, indexek, egyenlőtlenség, hipotézispróbák, regresszió/klaszter/idősor | `02_leiro_statisztika/`, `03_hipotezisvizsgalat/`, `04_modellezes/` | Kulcs számok (p-érték, hatásméret, $R^2$, klaszterprofil), Excel/Word táblák, diagnosztikai ábrák a Függelékbe |
| **3. Vizualizáció & Sztori / PPT Felelős** | Fő sztorivázlat, zsűri-kész ábrák legyártása, 8 diás PPT összeállítása, előadáspróba | `05_vizualizacio/`, `06_export_es_ppt/` | Kész `.png` ábrák (`output/abrak/`), `statwars_prezentacio.pptx` |

**Tipp 3 fős csapatnál:** Az Adat-előkészítő az első fázis után átáll a Vizualizációra (térkép, rangsor, korfa/idősor), míg a 3. ember a Modellezés mellett viszi a Sztorit és a PPT-t.

---

## 4. Döntő napi menetrend (időgazdálkodás 4 fázisban)

### 1. Fázis (0–15% idő): Gyors feltérképezés és kérdésfeltevés
- Olvasd be a fájlokat (`01_beolvasas_es_tisztitas/01_adatbeolvasas_univerzalis.R`), és egyből futtasd le a `02_gyors_adatprofil_eda.R`-t.
- Nézzétek meg együtt 5 percben az `output/tablak/adatprofil.xlsx`-et: mekkora az adathalmaz, mennyi a hiányzó érték, milyen időszakok és területi egységek vannak?
- **Állítsatok fel 2-3 konkrét kutatási kérdést / hipotézist** még azelőtt, hogy bármit modelleznétek!

### 2. Fázis (15–40% idő): Tisztítás és "gyors győzelmek" (első ábrák)
- Kezeljétek a hiányzó adatokat (`03_hianyzo_adatok_kezelese.R`) és outliereket (`04_kiugro_ertekek_outlierek.R`), párosítsátok a KSH vármegye/dátum kódokat (`05_adattisztitas_szoveg_datum_ksh_kodok.R`), és mentsétek el az `adatok/tiszta_adat.rds`-t!
- Amíg a modellező már számolja a leírókat (`02_leiro_statisztika/01_...`, `03_viszonyszamok_indexek_egyenlotlenseg.R`), a vizualizációs felelős már generálja is az első 2-3 nagy ütőerejű áttekintő ábrát (`06_magyarorszag_terkep.R`, `01_oszlop_es_rangsor_abrak.R`, `02_vonal_es_idosor_abrak.R`).

### 3. Fázis (40–75% idő): Statisztikai bizonyítás és mélyelemzés
- Futtassátok le a célzott hipotézisvizsgálatokat (`03_hipotezisvizsgalat/01_...` és `02_...`) és válasszatok **1–2 olyan modellt** a `04_modellezes/` mappából, ami valóban választ ad a kérdésetekre (pl. OLS + HC3 robusztus SE, vagy K-means klaszterezés, vagy Panel FE / DiD, vagy Idősor előrejelzés).
- Ne az összes létező modellt futtassátok le egyszerre — a zsűri azt szereti, ha egy letisztult modellt **mélyen értetek és robusztussági próbával is alátámasztotok**.

### 4. Fázis (75–100% idő): PPT generálás, Action Title-ök és próbaelőadás
- Állítsátok be a [`06_export_es_ppt/02_ppt_generalo_sablon.R`](06_export_es_ppt/02_ppt_generalo_sablon.R) tetején a címeket, KPI-kat, ábra-útvonalakat és táblát, majd futtassátok le!
- Nyissátok meg a kész `.pptx`-et PowerPointban: finomhangoljátok a szövegeket és **Action Title-öket** a [`06_export_es_ppt/PPT_STRUKTURA_ES_ZSURITIPPEK.md`](06_export_es_ppt/PPT_STRUKTURA_ES_ZSURITIPPEK.md) alapján.
- **Az utolsó 15–20% idő szent és sérthetetlen:** tartsatok legalább 1-2 teljes, stopperrel mért próbaelőadást, és tegyetek be 2–3 tartalékdiát a Függelékbe (pl. NA előtte-utána ábra, regresszió diagnosztika / VIF, Könyök-görbe)!

---

## 5. 6 villám-recept a leggyakoribb helyzetekre

### Recept 1: "Koszos KSH Excel, több munkalappal és fejléc-szövegekkel"
1. Nyisd meg: `01_beolvasas_es_tisztitas/01_adatbeolvasas_univerzalis.R`
2. Állítsd be: `hasznalj_minta_adatot <- FALSE`, `fajl_utvonal <- "adatok/..."`, `skip_sorok <- 3` (ahány üres/címsor van a tábla felett), és ha minden lapot egybe akarsz fűzni: `munkalap <- "MIND"`.
3. Ha a számok szövegként jöttek be (`"12 345 Ft"`), futtasd rajtuk a `05_adattisztitas_szoveg_datum_ksh_kodok.R` `tisztit_szam()` függvényét.

### Recept 2: "Sok a hiányzó adat — töröljük vagy imputáljuk?"
1. Nyisd meg: `01_beolvasas_es_tisztitas/03_hianyzo_adatok_kezelese.R`
2. Futtasd le először `imputalas_modszer <- "mice"` (panel/idősornál `"interpolacio"` vagy `"locf"`) beállítással.
3. Nézd meg a kiírt **Little's MCAR tesztet** és az **előtte-utána sűrűségábrát**! Mentsd el a generált ábrát a PPT Függelékébe — ha a zsűri rákérdez az NA-kra, azonnal be tudjátok mutatni, hogy az imputálás nem torzította az eloszlást.

### Recept 3: "2 perc alatt látványos Magyarország vármegyetérkép"
1. Nyisd meg: `05_vizualizacio/06_magyarorszag_terkep.R`
2. Írd át: `hasznalj_minta_adatot <- FALSE`, `adat <- sajat_tablam`, `adat_kulcs_oszlop <- "megye"`, `ertek_oszlop <- "mutato"`.
3. Futtasd le! Nem kell aggódnod a `"Csongrád"` vs. `"Csongrád-Csanád"` vagy `"vármegye"` utótagok miatt, mert a script automatikusan normalizálja őket, és `ggrepel`-lel úgy rakja fel a feliratokat, hogy Budapest és Pest se lógjon egymásra.

### Recept 4: "Nem elég, hogy szemre más — bizonyítsuk be statisztikailag!"
1. Csoportok közti különbséghez: `03_hipotezisvizsgalat/01_ket_es_tobbcsoport_tesztek.R` -> automatikusan megmondja, hogy normális eloszlású-e (Welch ANOVA / t-próba) vagy nem-parametrikus (Kruskal-Wallis / Wilcoxon), és kiszámolja a **hatásméretet** (Cohen d, Eta²).
2. Többváltozós hatáshoz: `04_modellezes/01_linearis_regresszio_es_diagnosztika.R` -> rögtön ad **HC3 robusztus standard hibákat**, VIF-et, Forest Plotot (amit közvetlenül berakhatsz a diára!), és Word táblázatot.

### Recept 5: "Kategorizáljuk / tipizáljuk a vármegyéket vagy cégeket!"
1. Nyisd meg: `04_modellezes/04_klaszterezes_es_pca.R`
2. Add meg a `jellemzo_valtozok` listát, nézd meg a Könyök/Sziluett ábrán az optimális `k_klaszter`-t (pl. 3 vagy 4), majd futtasd újra azzal a `k_klaszter` értékkel.
3. Kapsz egy kész **PCA Biplotot** + egy **Z-score klaszterprofil ábrát** (ezzel pofonegyszerű elmagyarázni a zsűrinek, miért hívjátok az egyik csoportot pl. *"Dinamikus ipari térségeknek"*, a másikat *"Felzárkózó régióknak"*).

### Recept 6: "15 perc van a prezentáció leadásáig, rakjuk össze a PPT-t!"
1. Gyűjtsd ki az `output/abrak/` mappából a 3–4 legjobb `.png` ábrádat.
2. Nyisd meg a `06_export_es_ppt/02_ppt_generalo_sablon.R` fájlt, írd be a `ppt_tartalom` listába a szövegeket és a `fo_abra_png`, `bal_abra_png`, `jobb_abra_png` útvonalakat.
3. Futtasd le -> kapsz egy egységes, letisztult 8 diás `.pptx` fájlt, amiben már csak az utolsó vizuális finomításokat kell elvégezni PowerPointban.

---

## 6. Top 7 buktató, amit mindenképp kerülj el

1. **Bennmarad a `hasznalj_minta_adatot <- TRUE`!** Mindig ellenőrizd futtatás előtt, és nézd meg a konzolban a sorok számát (`nrow`), hogy biztosan a versenyadatot elemzed-e.
2. **Eltérő `working directory` a csapattagoknál:** Mindig `.Rproj`-ból dolgozzatok, ne `setwd("C:/Users/...")` beégetett útvonalakkal!
3. **Nominális vs. reálérték összekeverése idősorban:** Ha több év pénzügyi adatait (bér, árbevétel, GDP) hasonlítjátok össze, használjátok a `02_leiro_statisztika/03_viszonyszamok_indexek_egyenlotlenseg.R` inflációs korrekcióját! A zsűri imádja, ha reálértékben is megnézitek.
4. **Korreláció = okság csapda:** Sima keresztmetszeti regressziónál vagy korrelációnál mondjátok azt, hogy *"együttmozgás / magyarázóerő / szoros kapcsolat"*. Okságról csak akkor beszéljetek, ha panel FE vagy Difference-in-Differences (`04_modellezes/05_panel_es_did_elemzes.R`) és megfelelő azonosítás áll mögötte.
5. **Túlzsúfolt ábrák és apró tengelyfeliratok:** Ha egy ábrára rá kell hunyorogni a laptopodon, a projektoron olvashatatlan lesz. Használd a `theme_statwars()`-t, ha pedig sok kategória van, válts `"rangsor_vizszintes"` vagy `"small_multiples"` nézetre!
6. **Kódolási/tizedespont hiba CSV beolvasáskor:** Ha a magyar szövegben `?` vagy `Ã¡` jelenik meg, válts `kodolas <- "Windows-1250"`-re a `01_adatbeolvasas_univerzalis.R`-ben; ha a számok szövegként jönnek be, állítsd át a `tizedesjel`-et (`","` <-> `"."`).
7. **Az utolsó 10 percre hagyott prezentáció:** Inkább legyen 1 modellel kevesebb, de egy kristálytiszta, 3-szor elpróbált, jól felépített prezentációt adjatok elő!
