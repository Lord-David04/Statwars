setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

#szükséges csomagok
library(cluster)
library(clusterSim)
library(flexclust)
library(aricode)

#adatok importálása
url <- "https://archive.ics.uci.edu/ml/machine-learning-databases/wine/wine.data"
Wine <- read.csv(url, header = FALSE)
#oszlopok neveit megadjuk
colnames(Wine) <- c("Class", "Alcohol", "Malic_acid", "Ash", "Alcalinity_of_ash",
                    "Magnesium", "Total_phenols", "Flavanoids", "Nonflavanoid_phenols",
                    "Proanthocyanins", "Color_intensity", "Hue", "OD280/OD315_of_diluted_wines", "Proline")
#3 fajta bort tartalmaz az adatbázis, az első sorban van, hogy az adott
#bor melyik típushoz tartozik
#most empirikusan is igazoljuk, hogy a három klaszter a legjobb

#csak a magyarázó változókat tartjuk meg
wine_data <- Wine[, 2:14]
#sztenderdizálás (különböző mértékegységek miatt)
z_Wine <- as.data.frame(scale(wine_data))

#kmeans algoritmus 2-10 klaszterre
kmeans(z_Wine, 2, nstart=100) -> KM2_zWine
kmeans(z_Wine, 3, nstart=100) -> KM3_zWine
kmeans(z_Wine, 4, nstart=100) -> KM4_zWine
kmeans(z_Wine, 5, nstart=100) -> KM5_zWine
kmeans(z_Wine, 6, nstart=100) -> KM6_zWine
kmeans(z_Wine, 7, nstart=100) -> KM7_zWine
kmeans(z_Wine, 8, nstart=100) -> KM8_zWine
kmeans(z_Wine, 9, nstart=100) -> KM9_zWine
kmeans(z_Wine, 10, nstart=100) -> KM10_zWine

#könyökpont módszer
BSS <- 2:10

BSS[1] <- KM2_zWine$betweenss
BSS[2] <- KM3_zWine$betweenss
BSS[3] <- KM4_zWine$betweenss
BSS[4] <- KM5_zWine$betweenss
BSS[5] <- KM6_zWine$betweenss
BSS[6] <- KM7_zWine$betweenss
BSS[7] <- KM8_zWine$betweenss
BSS[8] <- KM9_zWine$betweenss
BSS[9] <- KM10_zWine$betweenss

png("bss.png", width=800, height = 400)
plot(2:10, BSS, type="b", main="Könyökpont módszer", xlab="Klaszterek száma")
dev.off()
#3 klaszternél megtörik a vonal, ez egy jól beazonosítható töréspont

#gap statistic
clusGap(z_Wine, FUN=kmeans, K.max=10, B=100, nstart=100) -> Gap_st_zWine

png("gap.png", width=800, height = 400)
plot(Gap_st_zWine, main="Gap statisztika")
dev.off()
#ez a módszer is 3 klasztert javasol

#Calinski-Harabasz index
index.G1(z_Wine, KM2_zWine$cluster)
index.G1(z_Wine, KM3_zWine$cluster)
index.G1(z_Wine, KM4_zWine$cluster)
index.G1(z_Wine, KM5_zWine$cluster)
index.G1(z_Wine, KM6_zWine$cluster)
index.G1(z_Wine, KM7_zWine$cluster)
index.G1(z_Wine, KM8_zWine$cluster)
index.G1(z_Wine, KM9_zWine$cluster)
index.G1(z_Wine, KM10_zWine$cluster)
#itt a legnagyobb értéket kell nézni, ez 3 klaszternél van: 70,94

#Davies-Bouldin index
index.DB(z_Wine, KM2_zWine$cluster)
index.DB(z_Wine, KM3_zWine$cluster)
index.DB(z_Wine, KM4_zWine$cluster)
index.DB(z_Wine, KM5_zWine$cluster)
index.DB(z_Wine, KM6_zWine$cluster)
index.DB(z_Wine, KM7_zWine$cluster)
index.DB(z_Wine, KM8_zWine$cluster)
index.DB(z_Wine, KM9_zWine$cluster)
index.DB(z_Wine, KM10_zWine$cluster)
#ennél az indexnél a 3 klaszter a legkisebb (1,47), tehát ezt javasolja

#átlagos sziluett érték
mean(silhouette(KM2_zWine$cluster, dist(z_Wine))[,3])
mean(silhouette(KM3_zWine$cluster, dist(z_Wine))[,3])
mean(silhouette(KM4_zWine$cluster, dist(z_Wine))[,3])
mean(silhouette(KM5_zWine$cluster, dist(z_Wine))[,3])
mean(silhouette(KM6_zWine$cluster, dist(z_Wine))[,3])
mean(silhouette(KM7_zWine$cluster, dist(z_Wine))[,3])
mean(silhouette(KM8_zWine$cluster, dist(z_Wine))[,3])
mean(silhouette(KM9_zWine$cluster, dist(z_Wine))[,3])
mean(silhouette(KM10_zWine$cluster, dist(z_Wine))[,3])
#itt is a legnagyobb számít, 3 klasztert javasol ez a módszer is

#mindegyik módszer alapján 3 klasztert érdemes csinálni
png("silhouette.png", width=800, height = 500)
plot(silhouette(KM3_zWine$cluster, dist(z_Wine)), col=c("red", "blue", "orange"), main="Sziluett ábra (k=3)")
dev.off()
#sziluett ábra alapján jó választás volt a 3, jól elkülönülnek a klaszterek

#további vizualizáció
#scatterplot
plot(z_Wine[, c("Alcohol", "Flavanoids", "Color_intensity")],
     col = c("red", "blue", "orange")[KM3_zWine$cluster])
#boxplotok különböző magyarázó változók alapján
boxplot(Wine$Alcohol ~ as.factor(KM3_zWine$cluster), main="Alcohol", col=c("red", "blue", "orange"))
boxplot(Wine$Flavanoids ~ as.factor(KM3_zWine$cluster), main="Flavanoids", col=c("red", "blue", "orange"))
boxplot(Wine$Color_intensity ~ as.factor(KM3_zWine$cluster), main="Color Intensity", col=c("red", "blue", "orange"))

#összehasonlítás az eredeti osztályokkal
table(Wine$Class, KM3_zWine$cluster)
#csak 6 bor van, amit rossz típusba soroltunk a 178-ból
#ez elég jó eredménynek tűnik, nézzünk rá tesztet is
chisq.test(table(Wine$Class, KM3_zWine$cluster))
chisq.test(table(Wine$Class, KM3_zWine$cluster))$statistic -> chisquare
#a borok eredeti fajtái és a klaszterbesorolás összefüggnek
#elvetjük a függetlenséget

#Cramer-féle V mutató
sqrt(chisquare / (nrow(Wine) * 2))
#0,95-ös értéket kaptunk, azaz erős az összefüggés a valós fajtákkal

#ARI és AMI mutatók
ARI(Wine$Class, KM3_zWine$cluster)
AMI(Wine$Class, KM3_zWine$cluster)
#90 és 87%-os értékek, ez megerősíti, hogy jó munkát végeztünk a klaszterezéssel