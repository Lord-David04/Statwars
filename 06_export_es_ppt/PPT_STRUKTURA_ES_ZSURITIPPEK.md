# KSH StatWars Döntő — Prezentációs Struktúra és Zsűri Tippek

Ez a rövid ellenőrzőlista segít, hogy az elkészült R elemzésekből és ábrákból gyorsan **ütős, meggyőző döntős előadás** szülessen.

---

## 1. Ideális diastruktúra (8–10 dia)

1. **Címdia**: Figyelemfelkeltő témacím + csapatnév + verseny.
2. **Vezetői összefoglaló (Executive Summary)**: 3 nagy KPI szám + 3 egymondatos fő tanulság. *A zsűri az első 1 percben itt érti meg, mire jutottatok!*
3. **Kutatási kérdés & Adatforrás**: Milyen adatból dolgoztatok, hogyan kezeltétek a hiányzó adatokat (NA) és az outliereket? *(Pontot ér, ha látszik a módszertani igényesség, de ne időzzetek itt túl sokat!)*
4. **Fő felfedezés #1 (Térkép / Rangsor)**: Hol van a legnagyobb különbség vagy probléma?
5. **Fő felfedezés #2 (Idősor / Változás)**: Javul vagy romlik a helyzet az időben?
6. **Okok és modell (Szórásdiagram / Regresszió / Klaszter)**: Mi magyarázza a jelenséget? Milyen statisztikai próbával/modellel igazoltátok?
7. **Javaslatok / Hatás**: Konkrét, megvalósítható szakpolitikai vagy üzleti lépések (kinek, mit, miért).
8. **Zárás + Tartalékdiák (Függelék)**: Diagnosztikai ábrák (VIF, ROC, reziduumok, robusztussági próbák) a Q&A kérdésekhez eltéve a végére!

---

## 2. "Action Title" szabály (a legfontosabb trükk)

- **Rossz diacím:** *"Átlagkeresetek vármegyénként 2024-ben"* (csak leírja a tengelyt).
- **Jó diacím:** *"Budapest bérelőnye 52%-os a sereghajtó vármegyékkel szemben"* (kimondja a fő állítást, az ábra pedig bizonyítja!).

---

## 3. Ábra-ellenőrzőlista a prezentáció előtt

- [ ] A betűméret a projektoron is olvasható hátulról is? *(A `theme_statwars()` alapból ezt állítja be.)*
- [ ] Nincsenek összeérő címkék? *(Használd a `ggrepel`-t, vagy csak a top/kiemelt pontokat címkézd!)*
- [ ] A tengelyeken magyar számformátum van (tizedesvessző, ezres szóköz) és egyértelmű mértékegység (`Ft`, `%`, `ezer fő`)?
- [ ] Minden ábra alján szerepel a forrás (`Forrás: KSH`)?
- [ ] A korrelációt nem keveritek az oksággal? *(Ha nincs DiD / panel / kísérlet, használjatok "összefüggés", "együttmozgás", "magyarázóerő" kifejezéseket!)*

---

## 4. Tipikus zsűrikérdések (és amire készülj a Függelékben)

1. *"Hogyan kezeltétek a hiányzó adatokat / kiugró értékeket, és változna-e a következtetés nélküle?"* -> Mutassátok meg az előtte-utána ellenőrzést (`03_hianyzo_adatok_kezelese.R`)!
2. *"Nem okoz-e torzítást a szelekció / kihagyott változó / infláció?"* -> Legyen reálérték (`03_viszonyszamok...R`) és robusztus SE / FE modell (`05_panel...R`).
3. *"Mekkora a hatás gyakorlati jelentősége, nem csak p < 0,05?"* -> Mindig mondjatok hatásméretet (Cohen d, R², százalékpontos eltérés)!
4. *"Miért pont ennyi klasztert választottatok?"* -> Legyen a függelékben a Könyök + Sziluett ábra (`04_klaszterezes_es_pca.R`).
