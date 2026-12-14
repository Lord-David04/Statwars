setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

##A gyakorlat során az alábbi csomagokat fogjuk használni:
install.packages("haven")
library(haven)
install.packages("ggcorrplot")
library(ggcorrplot)
install.packages("dplyr")
library(dplyr)
install.packages("factoextra")
library(factoextra)
install.packages("psych")
library(psych)
#--------------------------------------------------------------------------------

#Importáljuk az "osztalyzatok" adatbázist (mely SPSS adatfájlban van mentve)
#Ez 281 tanuló érdemjegyeit tartalmazza 13 tantárgyból 
osztalyzatok <- read_sav("osztalyzatok.sav")

#1. Első lépésként vizsgáljuk meg a változók korrelációs mátrixát!
#Vannak-e erős korrelációk az adatok között, érdemes lehet-e főkomponens-elemzést végezni?
#Van-e olyan változó, ami csak gyengén korrelál a többivel? Érdemes lehet-e kihagyni ezt az elemzésből?

korr <- cor(osztalyzatok)
korr
ggcorrplot(korr)

#2. Készítsünk főkomponens-elemzést a valódi tantárgyi jegyekre vonatkozóan (magatartás, szorgalom és testnevelés kihagyásával)

#Adatbázis szűrése
szurt <- osztalyzatok[ ,-c(1, 2, 13)]

#Előbb "kézzel" megvizsgáljuk az eredményeket
korr <- cor(szurt)
sajat <- eigen(korr)
sajat$values

#Ellenőrizhetjük a sajátértékek összegét. Mennyi kell legyen ennek az értéke? Miért?
sum(sajat$values)

#A sajátvektorok pedig az alábbiak
sajat$vectors

#Főkomponens-elemzés függvény segítségével
PCA <- prcomp(szurt, scale=TRUE) #A scale argument adja meg, hogy standardizáljuk-e a változóinkat, azaz korrelációs vagy kovarianca mátrixszal dolgozunk
summary(PCA)

#3. Hány főkomponenst tartanánk meg a Kaiser-kritérium alapján? Miért?
#Ezek együtt az információ mekkora részét hordozzák (a változók varianciájának mekkora részét magyarázzák)?

#4. Hogyan tudnánk értelmezni a megtartott főkomponenseket?

#Mentsük el őket az adatbázisunkba
osztalyzatok <- cbind(osztalyzatok,  PCA$x[ ,1:2])
osztalyzatok

#És kérjük le a főkomponens-elemzéshez tartozó objektumból a loadingokat
PCA$rotation

#5. Ábrázoljuk a tanulókat és klasztereiket pontdiagramon a két legfontosabb főkomponens terében

#Hány klaszterre van szükségünk?
fviz_nbclust(scale(szurt), FUNcluster=kmeans, method="gap_stat", nstart=100, iter.max=100)

#kmeans módszer alkalmazása
kkozep <- kmeans(scale(szurt), centers=4, nstart=100, iter.max=100)
kkozep

#A kapott klaszterazonosítókat elmentjük factor változóként
osztalyzatok$csoport <- as.factor(kkozep$cluster)
levels(osztalyzatok$csoport) <- c("rossz tanuló",  "reálos", "jó tanuló", "humános")

#Az, hogy valóban ez-e a klaszterek sorrendje függ a véletlentől (seed megadásával lehet reprodukálható eredményt kapni)
#De a négy klaszter tartalma ugyanez. Módosítsuk megfelelően az elnevezéseket!

#Készítsünk egy biplot ábrát, és értelmezzük az eredményeket
fviz_pca(PCA, habillage=osztalyzatok$csoport)

#Az első főkomponenst érdemes lenne -1-gyel megszorozni a jobb értelmezhetőség érdekében

#Főkomponens-elemzés másik függvénnyel is futtatható
PCA2 <- princomp(szurt, cor=TRUE)
summary(PCA2)

#Ez a függvény más mögöttes módszert használ, a cor paraméterrel adható meg, hogy korrelációs vagy kovarianca mátrixot használunk
#alapvetően a prcomp függvény módszere a preferált (bár az eredmények -1-gyel való szorzástól eltekintve itt ugyanazok)

#Nézzük meg itt is a loadingokat
PCA2$loadings

#És a biplotot is
fviz_pca(PCA2, habillage=osztalyzatok$csoport)


#Egy harmadik megoldás a psych csomag principal függvénye

#Ez valamivel több információt ad, könnyebb vele a szokásos statisztikákat megkapni
#Defaultként csak 1 főkomponenst tart meg, az nfactors argumentum megadásával kérhetünk többet is
#Alapbeállításként varimax forgatást használ, ha ezt nem szeretnénk, akkor azt külön meg kell adnunk

PCA3 <- principal(szurt, nfactors=2, rotate="none")

PCA3


#Látható, hogy a főkomponenshez tartozó értékek nem egyeznek meg
#Ez azért van, mert ez a függvény nem a sajátvektorokat írja ki, hanem a komponens mátrixot

#Ennek elemei korrelációs együtthatók az eredeti változók és a főkomponensek között


#A főkomponens-elemzés megfelelőségét vizsgálhatjuk a KMO (MSA) statisztikákkal (0,5 fölötti értékeket várunk ökölszabályként)
KMO(korr)



#Nézzük meg az eredményt Varimax forgatással is
PCA3_forgatas <- principal(szurt, nfactors=2)

PCA3_forgatas

#Milyen eltérést látunk az eddigiekhez képest?

#------------------------------------------------------------------------------

#Importáljuk a yields adatbázist
#Ez magyar állampapírok hozamait tartalmazza 1999 és 2019 között különböző lejáratokra
yields <- read.csv("yields.csv")


#1. Végezzünk főkomponens-elemzést 3 főkomponenst megtartva

#Először itt is vizsgáljuk meg a korrelációkat
korr_hozam <- cor(yields[ ,-1])
ggcorrplot(korr_hozam)

#Látható, hogy nagyon erős korreláció van az összes változó között (mint ahogy azt várnánk)

#Most is megnézhetjük kézzel a sajátértékeket
sajat_hozam <- eigen(korr_hozam)
sajat_hozam$values

#Ellenőrizhetjük ezek összegét is
sum(sajat_hozam$values)

#Nézzük meg a prcomp függvény eredményét
PCA_yields <- prcomp(yields[,-1], scale=TRUE)
summary(PCA_yields)

#2. Az információ mekkora részét sikerül 3 főkomponenssel megtartani?
#A Kaiser-kritérium alapján hány főkomponenst tartanánk meg?

#3. Értelmezzük a három főkomponensünket a loadingok segítségével
PCA_yields$rotation


#A principal függvény eredményét is vizsgáljuk meg
PCA_yields2 <- principal(yields[,-1],nfactors=3,rotate="none")

PCA_yields2

#4. Ábrázoljuk a főkomponensek időbeli alakulását

#Ehhez összefűzzük az adatokat és a komponenseket
yields <- cbind(yields, PCA_yields$x[ ,1:3])

#Az ábrán az első főkomponens -1-szeresét szerepeltetjük (ami a valódi szintet mutatja)
ggplot(yields)+geom_line(aes(x=as.Date(Date), y=-PC1, col=I("blue")))+geom_line(aes(x=as.Date(Date), y=PC2, col=I("red")))+ geom_line(aes(x=as.Date(Date), y=PC3, col=I("green")))


#Itt is megnézhetjük a KMO (MSA) statisztikákat
KMO(korr_hozam)

#---------------------------------------------------

#Véletlenül generált független adatsor esetén végzett főkomponens-elemzés
#Ezt most végezzük a principal függvény segítségével

set.seed(1000)
vel.data <- matrix(rnorm(1000),ncol=10)

principal(vel.data,nfactors=10,rotate="none")

#A véletlen ingadozás miatt vannak 1 fölötti sajátértékek

korr_vel <- cor(vel.data)

#Nézzük meg, hogy ez esetben mit mutat a KMO (MSA) statisztika
KMO(korr_vel)

#A korábbiaknál jóval kisebb értékeket kapunk, bár a 0,5-ös ökölszabálynak összességében épp a határán vagyunk