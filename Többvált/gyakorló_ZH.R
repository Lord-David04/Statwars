setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

library(cluster)
library(flexclust)
library(clusterSim)
set.seed(2024)
waterpolo2024 <- read.csv2("waterpolo2024.csv")

#1. feladat
waterpolo2024 <- na.omit(waterpolo2024)

z_adat <- scale(waterpolo2024[,6:11])

kmeans(z_adat, 4, nstart=100) -> KM4
KM4
KM4$size
KM4$centers

#2. feladat
KM4[KM4$cluster==1]$betweenss
#TSS=BSS+WSS
KM4$withinss
round(min(KM4$withinss),2)

#3. feladat
D_h <- dist(z_adat)
HC1 <- hclust(D_h, method="complete")
plot(HC1)
HC1$merge

#4. feladat
HC1$height

#5. feladat
s_adat <- scale(waterpolo2024[,2:4])
kmeans(s_adat, 4, nstart=100) -> KM4_s
KM4_s
KM4_s$centers
