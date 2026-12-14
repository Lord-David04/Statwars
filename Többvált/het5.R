setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

#főkomponens ismétlés

library(psych)


#töltsük be a WCD adathalmazt

read.table("Wholesale customers data.csv",sep=",",header=TRUE) -> WCD
cor(WCD[3:8])

# számítsuk ki a korrelációs mátrix sajátértékeit

E <- eigen(cor(WCD[3:8]))
E

# az első és második főkomponens értékeket reprodukáljuk

z_WCD <- scale(WCD[3:8])

score1 <- as.matrix(z_WCD) %*% E$vector[,1]
score1

score2 <- as.matrix(z_WCD) %*% E$vector[,2]

# számoljuk ki a korrelációs együtthatót az eredeti változók között, és a főkomponensek között

cor(z_WCD[,1],score1)
cor(z_WCD[,2],score1)
cor(z_WCD[,3],score1)
cor(z_WCD[,4],score1)
cor(z_WCD[,5],score1)
cor(z_WCD[,6],score1)

# elsőre nem ismerünk rá, de meg tudjuk kapni ezt az értéket:

E$vector[,1]*sqrt(E$values[1])

# hasonlóképp a második főkomponens esetén

cor(z_WCD[,1],score2)
cor(z_WCD[,2],score2)
cor(z_WCD[,3],score2)
cor(z_WCD[,4],score2)
cor(z_WCD[,5],score2)
cor(z_WCD[,6],score2)
E$vector[,2]*sqrt(E$values[2])

# a főkomponensek értékei és a sajátvektorok értékének a megfelelő sajátvektor gyökével nyújtott értékét (loading matrix) meg tudjuk kapni a principal() függvény segítségével is

PCA <- principal(WCD[3:8],rotate="none",nfactor=2)

cor(score1, PCA$scores[,1])
cor(score2, PCA$scores[,2])

PCA$loadings

unclass(PCA$loadings)

# a loading mátrix segítségével megkaphatjuk a reprodukált korrelációs mátrixot

unclass(PCA$loadings) %*% t(unclass(PCA$loadings))

# ennek a mátrixnak a diagonálisában vannak a kommunalitások.

# az eredeti korrelációs mátrix és a reprodukált korrelációs mátrix különbsége a reziduális korrelációs mátrix

cor(WCD[3:8]) - unclass(PCA$loadings) %*% t(unclass(PCA$loadings))

#beépített függvény
prcomp(z_WCD)

residuals(PCA)

#eheti anyag

##A gyakorlat során az alábbi csomagokat fogjuk használni:
install.packages("haven")
library(haven)
install.packages("psych")
library(psych)
install.packages("EFAfactors")
library(EFAfactors)
install.packages("GPArotation")
library(GPArotation)
install.packages("ggcorrplot")
library(ggcorrplot)
install.packages("factoextra")
library(factoextra)
#--------------------------------------------------------------------------------

#Importáljuk az "osztalyzatok" adatbázist (mely SPSS adatfájlban van mentve)
#Ez 281 tanuló érdemjegyeit tartalmazza 13 tantárgyból 
osztalyzatok <- read_sav("osztalyzatok.sav")


#Csak emlékeztetőként, vizsgáljuk meg a változók korrelációs mátrixát
korr <- cor(osztalyzatok)
ggcorrplot(korr)

#Adatbázis szűrése (magatartás, szorgalom, testnevelés nem szükséges)
szurt <- osztalyzatok[ ,-c(1, 2, 13)]

#A faktorok számának meghatározásában segíthet a scree plot
scree(szurt)

#PAF futtatása az EFAfactors package factor.analysis függvényével a korábbi 2 faktorral
#Most mögöttes látens változókat feltételezünk -> Pl: ha valaki humán beállítottságú, akkor jó lesz irodalomból és nyelvtanból
#Eddig fordított logika
PAF_osztalyzatok <- factor.analysis(szurt, nfact = 2)

PAF_osztalyzatok

#A loadingok, a sajátértékek és a kommunalitások jelennek meg a függvény outputjaként
#Néhány negatív sajátérték is megjelenik -> problémát jelenthet, ha sok faktort tartunk meg (negatív variancia adott faktorhoz)
#vagy ha az első néhány faktor a variancia "több mint egészét magyarázza meg" (Heywood case)


#Nézzük meg ugyanezt a psych package fa függvényével
PAF_osztalyzatok2 <- fa(szurt, nfactors = 2, rotate = "none", fm="pa")

PAF_osztalyzatok2

#szűrés nélkül
PAF_osztalyzatok3 <- fa(osztalyzatok, nfactors = 2, rotate = "none", fm="pa")

PAF_osztalyzatok3

#Az fm a factor method argumentum: az előadáson is említett módszerek ugyanezzel a függvénnyel alkalmazhatók

#Az alapvető eredmények ugyanazok
#Itt rengeteg outputunk van, néhány a legfontosabbak közül:
PAF_osztalyzatok2$loadings
PAF_osztalyzatok2$communality
PAF_osztalyzatok2$uniquenesses
PAF_osztalyzatok2$complexity

#A 0-hoz közeli loadingokat defaultként nem mutatja a függvény (így könnyebb az értelmezés)
#A küszöböt, amitől nem mutatjuk a loadingok értékét, az alábbi módon tudjuk módosítani:
print(PAF_osztalyzatok2$loadings, cut = 0)
print(PAF_osztalyzatok2$loadings, cut = 0.25)


#Mi változik, ha használunk forgatást?
PAF_forgatott <- fa(szurt, nfactors = 2, fm="pa")

PAF_forgatott

#Az output bővült egy faktorok közötti korrelációs mátrixszal
#Oblimin forgatás az alapbeállítás, ami nem ortogonális, ezért korreláló faktorokat kaptunk
#Néhány esetben könnyebb lehet így az értelmezés, de általában hasznos a korrelálatlanság
#Nézzük meg a már ismert Varimax rotálást is
PAF_forgatott2 <- fa(szurt, nfactors = 2, rotate = "varimax", fm="pa")

PAF_forgatott2

#A loadingokat külön is vizsgáljuk meg
PAF_forgatott2$loadings

#Mit kapunk, ha a kis értékeket eltüntetjük?
print(PAF_forgatott2$loadings, cut = 0.4)

#Így nagyon jól értelmezhetőek a faktorok: humán beállítottság és reál beállítottság
#A nyelv és a földrajz eredmény mindkettőhöz közepesen kötődik
#Az önmagában egy érdekes kérdés, hogy a küszöböt milyen esetben hol érdemes meghúzni, és
#mit jelent az, hogy egy loading "kicsi"

#Hasonlítsuk össze az eredményeket a főkomponens-elemzés esetével
PCA <- principal(szurt, nfactors=2, rotate="none")

PCA

#Itt a komponens mátrixot látjuk, ami bizonyos szempontból összehasonlítható a faktorelemzés loadingjaival
#Azonban az elemzés logikája más, alapvetően alacsonyabb korrelációkat és magyarázott varianciát kell kapnunk PAF esetén, mint PCA-val
#A főkomponens-elemzés eredménye nem jobb vagy rosszabb, hanem más feltevéseken alapul

#A loadingokat külön is nézzük meg
PCA$loadings

#Mit kapunk, ha a kis értékeket eltüntetjük?
print(PCA$loadings, cut = 0.3)

#A forgatás jóval egyértelműbbé tette az értelmezést

#Nézzük meg az eredményt akkor is, ha három faktort tartunk meg, ami a scree plot alapján érdekes lehet
PAF_osztalyzatok_3faktor <- fa(szurt, nfactors = 3, rotate = "none", fm="pa")

PAF_osztalyzatok_3faktor

#A harmadik faktorral korreláló változók komplexitása erősen megnőtt, a magyarázott összvariancia már nem nő túl sokat
#Az értelmezés itt már jóval nehezebb

#Használjunk forgatást ebben az esetben is
PAF_osztalyzatok_3faktor_forgatott <- fa(szurt, nfactors = 3, rotate = "varimax", fm="pa")

PAF_osztalyzatok_3faktor_forgatott

#A forgatás miatt a harmadik főkomponens magyarázza a variancia legnagyobb részét
#Az átlagos komplexitás megnőtt, viszont a faktorok jól értelmezhetőek:
#a történelem-földrajz alkot egy faktort, a  reál tárgyak egy másikat, és a magyar tárgyak a harmadikat


#Még látványosabb ez, ha eltüntetjük a 0-hoz közeli loadingokat
PAF_osztalyzatok_3faktor_forgatott$loadings

print(PAF_osztalyzatok_3faktor_forgatott$loadings,cut=0.5)

#Most is készíthetünk biplotot (a klaszterek beépítése az ábrába itt kicsivel nehezebb, ezért ezzel nem foglalkozunk)
biPlot(PAF_osztalyzatok2)

#A forgatott eset
biPlot(PAF_forgatott2)

#Érdemes-e faktorelemzést végezni?
#A már ismert KMO teszt
KMO(korr)

#0,5-ös küszöb fölötti értékeket látunk

#És a Bartlett-teszt eredménye
cortest.bartlett(korr, 281)

#A tesztet elutasítjuk, az adatok nem függetlenek

#------------------------------------------------------------------------------------
#Importáljuk a yields adatbázist
#Ez magyar állampapírok hozamait tartalmazza 1999 és 2019 között különböző lejáratokra
yields <- read.csv("yields.csv")

hozam <- yields[ ,-1]

#Először, emlékeztetőként, itt is vizsgáljuk meg a korrelációkat
korr_hozam <- cor(yields[ ,-1])
ggcorrplot(korr_hozam)

#Nagyon erősek a korrelációk az összes változó között

#Nézzük meg itt is a scree plotot
scree(hozam)

#A főkomponens és faktor sajátértékek szinte végig egybeesnek

#Bár az első faktor magyarázza az információ nagy részét, most is, mint korábban, 3 faktort kérünk
#Megint, a logika fordított, mint a PCA esetében volt
PAF_hozam <- factor.analysis(hozam, nfact = 3)

PAF_hozam

#Megint látunk negatív sajátértékeket

#Ugyanez a psych package fa függvényével
PAF_hozam2 <- fa(hozam, nfactors = 3, rotate = "none", fm="pa")

PAF_hozam2

#Itt figyelmeztető üzenetet kapunk, ami a másik függvénynél nem jelent meg:
#úgynevezett "ultra-Heywood case-t" láthatunk, a hibavariancia becslése néhány esetben negatív

#Megoldja-e a gondot, ha csak 1 faktort kérünk?
PAF_hozam3 <- fa(hozam, nfactors = 1, rotate = "none", fm="pa")

PAF_hozam3

#Már nincsenek negatív hibavariancia becsléseink


#Érdemes-e faktorelemzést végezni?
#A már ismert KMO teszt
KMO(korr_hozam)

#0,5-ös küszöb fölötti értékeket látunk

#És a Bartlett-teszt eredménye
cortest.bartlett(korr_hozam, 4439)

#A tesztet elutasítjuk, az adatok nem függetlenek

#-----------------------------------------------------
#Nézzük meg az eredményeket egy "minta adatbázison" is
#Személyiségtípusok vizsgálata, 25 kérdésre adott választ 2800 személy
data(bfi)
data("bfi.dictionary")

#Faktorelemzés varimax forgatással 5 faktort feltételezve
f5 <- fa(bfi[1:25],5, rotate = "varimax", fm = "pa")

f5
#A megmagyarázott összvariancia nem túl magas, bár 25 változóból származó információk 40%-át tartjuk meg 5 változóval

#Nézzük meg a loadingokat részletesebben
f5$loadings

print(f5$loadings,cu=0.35)
print(f5$loadings,cu=0.4)

#Ezek az eredmények viszont nagyon jól értelmezhetőek
#A pozitív és negatív előjelek is megfelelőek, ha a kérdések "mögé nézünk"
#---------------------------------------------------------------------------------
#Véletlenül generált független adatsor esetén végzett faktorelemzés

set.seed(1000)
vel.data <- matrix(rnorm(1000),ncol=10)

#Nézzük meg itt a scree plotot
scree(vel.data)

#Látható, hogy a sajátértékek alacsonyak, és találunk közöttük negatív értékeket

#Nézzük az eredményeket két faktorra
fa(vel.data,nfactors=2,rotate="none", fm ="pa")

#A korrelációs mátrix ebben az esetben
korr_vel <- cor(vel.data)
ggcorrplot(korr_vel)

#Nézzük meg, hogy ez esetben mit mutat a KMO (MSA) statisztika
KMO(korr_vel)

#A korábbiaknál jóval kisebb értékeket kapunk, bár a 0,5-ös ökölszabálynak összességében épp a határán vagyunk

#Nézzük meg a Bartlett tesztet is
cortest.bartlett(korr_vel, n = 100)

#A nullhipotézist elfogadjuk, az adatok függetlenek (és normális eloszlásúak)

#-----------------------------------------------------
  
read.table("unemp_EU.txt", header=TRUE) -> Unemp
cor(Unemp[-(1:2)])

#sajátérték felbontás
eigen(cor(Unemp[-(1:2)]))

principal(Unemp[-(1:2)], nfactor=5, rotate="none")

principal(Unemp[-(1:2)], nfactor=5, rotate="varimax")

rownames(Unemp) <- Unemp$Country
#blablabla