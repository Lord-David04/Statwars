setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

install.packages("dtw")
library(dtw)
install.packages("cluster")
library(cluster)
install.packages("DescTools")
library(DescTools)
#----------------------------------------------------------

#Hierarchikus klaszterezés akkor értelmezhető jól, ha egyértelműen beazonosíthatóak a megfigyelések.
#A munkanélküliségi adatok országokra vonatkoznak, így itt átlátható mennyiségű megfigyelés van, amihez vannak címkék is

read.table("unemp_EU.txt",header=TRUE) -> Unemp

Unemp$MeanUnemp <- rowMeans(Unemp[, -(1:2)], na.rm = TRUE)

Unemp$T1991 <- (Unemp$X1991 / Unemp$MeanUnemp) -1
Unemp$T1992 <- (Unemp$X1992 / Unemp$MeanUnemp) -1
Unemp$T1993 <- (Unemp$X1993 / Unemp$MeanUnemp) -1
Unemp$T1994 <- (Unemp$X1994 / Unemp$MeanUnemp) -1
Unemp$T1995 <- (Unemp$X1995 / Unemp$MeanUnemp) -1
Unemp$T1996 <- (Unemp$X1996 / Unemp$MeanUnemp) -1
Unemp$T1997 <- (Unemp$X1997 / Unemp$MeanUnemp) -1
Unemp$T1998 <- (Unemp$X1998 / Unemp$MeanUnemp) -1
Unemp$T1999 <- (Unemp$X1999 / Unemp$MeanUnemp) -1
Unemp$T2000 <- (Unemp$X2000 / Unemp$MeanUnemp) -1
Unemp$T2001 <- (Unemp$X2001 / Unemp$MeanUnemp) -1
Unemp$T2002 <- (Unemp$X2002 / Unemp$MeanUnemp) -1
Unemp$T2003 <- (Unemp$X2003 / Unemp$MeanUnemp) -1
Unemp$T2004 <- (Unemp$X2004 / Unemp$MeanUnemp) -1
Unemp$T2005 <- (Unemp$X2005 / Unemp$MeanUnemp) -1
Unemp$T2006 <- (Unemp$X2006 / Unemp$MeanUnemp) -1
Unemp$T2007 <- (Unemp$X2007 / Unemp$MeanUnemp) -1
Unemp$T2008 <- (Unemp$X2008 / Unemp$MeanUnemp) -1
Unemp$T2009 <- (Unemp$X2009 / Unemp$MeanUnemp) -1
Unemp$T2010 <- (Unemp$X2010 / Unemp$MeanUnemp) -1
Unemp$T2011 <- (Unemp$X2011 / Unemp$MeanUnemp) -1
Unemp$T2012 <- (Unemp$X2012 / Unemp$MeanUnemp) -1
Unemp$T2013 <- (Unemp$X2013 / Unemp$MeanUnemp) -1
Unemp$T2014 <- (Unemp$X2014 / Unemp$MeanUnemp) -1
Unemp$T2015 <- (Unemp$X2015 / Unemp$MeanUnemp) -1
Unemp$T2016 <- (Unemp$X2016 / Unemp$MeanUnemp) -1
Unemp$T2017 <- (Unemp$X2017 / Unemp$MeanUnemp) -1
Unemp$T2018 <- (Unemp$X2018 / Unemp$MeanUnemp) -1
Unemp$T2019 <- (Unemp$X2019 / Unemp$MeanUnemp) -1
Unemp$T2020 <- (Unemp$X2020 / Unemp$MeanUnemp) -1
Unemp$T2021 <- (Unemp$X2021 / Unemp$MeanUnemp) -1
Unemp$T2022 <- (Unemp$X2022 / Unemp$MeanUnemp) -1
Unemp$T2023 <- (Unemp$X2023 / Unemp$MeanUnemp) -1
Unemp$T2024 <- (Unemp$X2024 / Unemp$MeanUnemp) -1
Unemp$T2025 <- (Unemp$X2025 / Unemp$MeanUnemp) -1

#Az alapcsomagok között megtalálható a hclust() függvény, aminek segítségével tudunk hierarchikus klaszterelemzést készíteni.
#A hclust() függvény nem közvetlenül az adatokkal dolgozik, hanem a távolságmátrixszal. Először ezt kell elkészítenünk a dist() függvénnyel


dist(Unemp[,39:73]) -> D_unemp_l2 # default opció az euklideszi távolság

D_unemp_l2

class(D_unemp_l2)

#Látható, hogy az objektum típusa "dist". Ez nem egy klasszikus mátrix.
#Mivel a távolságmátrix szimmetrikus, ezért csak az alsó háromszögmátrixot adja meg. A diagonális oszlopban 0-k vannak ezt is felesleges tárolni
#Az R "dist" objektumot nem is mátrixként kezeli, hanem vektorként

length(D_unemp_l2) 
D_unemp_l2[1]
D_unemp_l2[2]
D_unemp_l2[100]

cor(D_unemp_l2,1:351) #Ennek a korrelációs együtthatónak sok értelme nincs, de szintaktikailag helyes

#Térjünk rá a hierarchikus klaszterelemzésre

hclust(D_unemp_l2) -> HC_Unempl_compl #A legtávolabbi szomszéd elv (complete linkage) a default opció

HC_Unempl_compl

# A klaszterelemzés lefutott, de sokat nem tudunk meg az outputból. A summary() függvény sem sokat segít

summary(HC_Unempl_compl)

#A legfontosabb információ az összevonódási sorrend. Ezt tartalmazza a hclust() objektum

HC_Unempl_compl$merge

#A negatív számok egyelemű klasztereket jelentenek. A pozitív szám pedig arra utal, hogy melyik korábbi lépésben keletkezett klasztereket vonjuk össze
#Az első lépésben a 2-es és a 11-es megfigyelés kerül közös klaszterbe. A második lépésben a 17-es és 19-es. A harmadik lépésben a 20-as és a 24-es.
#A negyedik lépésben  a 16-os megfigyelés csatlakozik ahhoz a klaszterhez, ami az első lépésben jött létre. Tehát a 2-es, 11-es, és 16-os pont közös klaszterbe kerül.

#Az összevonódások szintjét is ki tudjuk nyerni az R objektumból

HC_Unempl_compl$height

#Nyilván, egy ábra sokat segít.

plot(HC_Unempl_compl)

#Egy kis formázás jól jön. Egyrészt jó lenne, ha a vonalak a 0 szinttől indulnának. Ehhez a hang=-1 opciót kell használni.

plot(HC_Unempl_compl, hang=-1)

#Másrészt pont azt mondtuk, hogy szeretnénk a megfigyeléseket beazonosítani, tehát ne számok, hanem az országok nevei legyenek az ábrán.
#Ezt többféleképpen is meg tudjuk tenni. A plot() függvény esetén meg tudunk adni sorcímkéket.

plot(HC_Unempl_compl, hang=-1, labels=Unemp$Country)

#De ennél egyszerűbb, ha magánál a data frame-nél beállítjuk az országokat sorneveknek, és akkor ez öröklődik a dist objektumnál is és a plot() függvénynél is.

rownames(Unemp) <- Unemp$Country

dist(Unemp[,39:73]) -> D_unemp_l2

D_unemp_l2

hclust(D_unemp_l2) -> HC_Unempl_compl

plot(HC_Unempl_compl, hang=-1)

#Mielőtt rátérnénk az elemzésre, nézzük meg először, hogy hanyadik lépésben melyik országok vonódnak össze.
#Ehhez a hclust objektum height értékeit át kell írni

HC_Unempl_compl -> HC_Unempl_compl_step

HC_Unempl_compl_step$height <- seq_along(HC_Unempl_compl$height)

plot(HC_Unempl_compl_step, hang=-1)

#Első lépésben Belgium és Franciaország vonódik össze, ők a 2-es és 11-es megfigyelés.
#A dendrogramon nem az eredeti sorrendben szerepelnek az országok, mert akkor keresztben mennének a vonalak.
#De leellenőrizhetjük, hogy ők tényleg a 2-es és 11-es megfigyelés:

Unemp$Country[c(2,11)]

#Ha szükségünk van rá, a hclust objektumból kinyerhető, hogy a dendrogramon milyen sorrendben szerepelnek az országok

HC_Unempl_compl_step$order

#Tehát a dendrogramon a negyedik ország (Ciprus) lesz legelöl, utána a 12. ország (Görögország)

#Térjünk vissza a dendrogramra. A második lépésben Litvánia és Lettország egyesül (17-es és 19-es megfigyelés),
#utána Málta és Románia, és a negyedik lépésben Olaszország csatlakozik Belgium és Franciaország kettőséhez.

#De sokkal fontosabb, hogy milyen távolságszinten csatlakoznak, mint, hogy hanyadik lépésben. Térjünk vissza ehhez a dendrogramhoz

plot(HC_Unempl_compl, hang=-1)

#A baloldali 4 ország (Ciprus, Görögország, Luxemburg, Portugália) kmeans algoritmus esetén is külön klaszert alkottak,
#A dendrogram alapján ők azért elég jól elkülönülnek a többi országtól. A balti országok is először egymással kerülnek
#közös kalszterbe, a többitől nem különülnek el olyan szinten, mint az előző négyes 

#Nézzük meg a többi módszerrel is a dendrogramokat:

hclust(D_unemp_l2,method="complete") -> HC_Unempl_compl # ez ugyanaz, mint eddig

plot(HC_Unempl_compl, hang=-1)

hclust(D_unemp_l2,method="single") -> HC_Unempl_sing

plot(HC_Unempl_sing, hang=-1)

hclust(D_unemp_l2,method="average") -> HC_Unempl_aver

plot(HC_Unempl_aver, hang=-1)

hclust(D_unemp_l2,method="mcquitty") -> HC_Unempl_mcq

plot(HC_Unempl_mcq, hang=-1)

hclust(D_unemp_l2,method="ward.D2") -> HC_Unempl_ward2

#A Ward módszernek két implementációja is van. A ward.d2 módszerhez nem négyzetes távolságok kellenek, a ward.D
#távolsághoz viszont négyzetes távolságok

plot(HC_Unempl_ward2, hang=-1)


hclust(D_unemp_l2^2,method="ward.D") -> HC_Unempl_ward

plot(HC_Unempl_ward, hang=-1)

#Az összevonódások sorrendje megegyezik, de a távolságszintek különböznek

HC_Unempl_ward2$height^2
HC_Unempl_ward$height


#A centroid és median módszerekhez is négyzetes euklideszi távolságot használunk

hclust(D_unemp_l2^2,method="centroid") -> HC_Unempl_cent

plot(HC_Unempl_cent, hang=-1)

#Látható az inverzió; az összevonódások szintje nem monoton növekvő sorozat

hclust(D_unemp_l2^2,method="median") -> HC_Unempl_med

plot(HC_Unempl_med, hang=-1)

#Ha akarunk dolgozhatunk akár az l1 normával is, de ekkor kérdéses, hogy a centroid, medián és Ward módszernek pontosan mi a tartalma

#Érdekességként megnézzük ezeket is, de nem dolgozunk velük majd tovább, nem mentjük el őket külön R objektumban

plot(hclust(dist(Unemp[,39:73],method="manhattan"),method="single"),hang=-1)
plot(hclust(dist(Unemp[,39:73],method="manhattan"),method="complete"),hang=-1)
plot(hclust(dist(Unemp[,39:73],method="manhattan"),method="average"),hang=-1)

#Nagyon látványos különbség nincs az előzőekhez képest.

#De a DTW távolságokat is tudjuk használni.


Dist_Unemp_DTW <- matrix(0, 27, 27)

for (i in 1:26) {
  for (j in (i + 1):27) {
    Dist_Unemp_DTW[i,j] <- dtw(t(Unemp[i,39:73]),t(Unemp[j,39:73]),dist.method = "Manhattan",step.pattern = symmetric2)$distance
    Dist_Unemp_DTW[j,i] <- Dist_Unemp_DTW[i,j]
  }}

rownames(Dist_Unemp_DTW) <- Unemp$Country

plot(hclust(as.dist(Dist_Unemp_DTW),method="single"),hang=-1)
plot(hclust(as.dist(Dist_Unemp_DTW),method="complete"),hang=-1)
plot(hclust(as.dist(Dist_Unemp_DTW),method="average"),hang=-1)


#------------------------------------------------------------------------------------
#Nézzük az elektromos áram termelését

read.table("Electricity_EU_2024.txt",header=TRUE) -> Electricity

dist(t(Electricity)) -> D_elec_l2

plot(hclust(D_elec_l2,method="single"),hang=-1)
plot(hclust(D_elec_l2,method="complete"),hang=-1)
plot(hclust(D_elec_l2,method="average"),hang=-1)
plot(hclust(D_elec_l2,method="ward.D2"),hang=-1)

#Az eredmények értelmezéséhez segít, ha emlékeztetjük magunkat, milyen eredményt kaptunk kmeans algoritmussal

kmeans(t(Electricity),4,nstart=100)

#A hierarchikus klaszterelemzéssel nem feltétlenül keletkeznek klaszterek, de ha kifejezetten ez a célunk ezt is meg tudjuk tenni
#Egyszerűen elvágjuk valahol keresztbe a diagramot. Ezt a cutree() függvénnyel tudjuk megtenni.
#Két lehetőségünk is van. Vagy a klaszterek számát adjuk meg vagy a dendrogram szintjét.

hclust(D_elec_l2,method="ward.D2") -> HC_Elect_Ward2

cutree(HC_Elect_Ward2,4)

table(cutree(HC_Elect_Ward2,4), kmeans(t(Electricity),4,nstart=100)$cluster)

cutree(HC_Elect_Ward2,h=0.95)

plot(HC_Elect_Ward2,hang=-1)

#A következő lépés a kophenetikus távolág számítása.
#Ezt a cophenetic() függvénnyel tudjuk megtenni.

cophenetic(HC_Elect_Ward2)
class(cophenetic(HC_Elect_Ward2))

#Most már ki tudjuk számolni a kophenetikus távolságot:

cor(D_elec_l2,cophenetic(HC_Elect_Ward2))

#A kophenetikus eltérésnégyzet-összeget is ki tudjuk könnyen számolni (bár önmagában nem sokat mond)

sum((D_elec_l2-cophenetic(HC_Elect_Ward2))^2)

#Gamma mutató kiszámítása

lower_triangle_indeces <- which(lower.tri(as.matrix(D_elec_l2)), arr.ind = TRUE)

pairs_Eucl <- as.matrix(D_elec_l2)[lower_triangle_indeces]
pairs_coph <- as.matrix(cophenetic(HC_Elect_Ward2))[lower_triangle_indeces]

GoodmanKruskalGamma(pairs_Eucl,pairs_coph)

#Az agglomerációs koefficienst is ki tudnánk számolni, de ezt a cluster csomagban megtalálható agnes() függvény megadja
#Az agnes() függvény lényegében ugyanazt tudja mint a hclust() függvény, ráadásul minden módszer nincs is implementálva benne.

agnes(D_elec_l2,method="ward")

agnes(D_elec_l2,method="ward")$ac

agnes(D_elec_l2,method="single")$ac

#Utolsó lépésben nézzük mi történik, ha a változókat szeretnénk klaszterezni. Ehhez először a korrelációs mátrixot kell elkészíteni:

cor(t(Electricity)) -> cor_Elect
cor_Elect

#Először a sqrt(1-cor) távolságmértéket használjuk

sqrt(1-cor_Elect)

plot(hclust(as.dist(sqrt(1-cor_Elect)),method="single"),hang=-1)

#Viszonylag nagy távolságszinten vonódnak össze a változók. Kicsit segít, ha eltekintünk a gyökvonástól.

plot(hclust(as.dist(1-cor_Elect),method="single"),hang=-1)

#Nézzük meg a többi módszert is:

plot(hclust(as.dist(sqrt(1-cor_Elect)),method="complete"),hang=-1)
plot(hclust(as.dist(1-cor_Elect),method="complete"),hang=-1)

plot(hclust(as.dist(sqrt(1-cor_Elect)),method="average"),hang=-1)
plot(hclust(as.dist(1-cor_Elect),method="average"),hang=-1)

#Nézzük mit kapunk, ha a korrelációs együttható abszolút értékével dolgozunk:

plot(hclust(as.dist(sqrt(1-abs(cor_Elect))),method="average"),hang=-1)
plot(hclust(as.dist(1-abs(cor_Elect)),method="average"),hang=-1)