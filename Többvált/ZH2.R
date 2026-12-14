setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

#csomagok
library(haven)
library(ggcorrplot)
library(dplyr)
library(factoextra)
library(psych)
library(EFAfactors)
library(GPArotation)

#Balaton beolvasás
Balaton <- read.csv2("Balaton.csv")
szurt <- Balaton[,-1]
z_adat <- scale(szurt)
rownames(szurt) <- Balaton$település

#1.
korr <- cor(szurt)
sajat <- eigen(korr)
sajat$values
#4.78

#2.
kmo <- KMO(korr)
kmo
kmo$MSAi
which.max(kmo$MSAi)
#iskola

#3.
PCA <- principal(szurt, nfactors=2, rotate="none")
unclass(PCA$loadings)
#színház

#4.
PCA$scores
which.max(PCA$scores[,1])
which.min(PCA$scores[,1])
#Siófok, min: Balatonrendes

#5.
PCA2 <- principal(szurt, nfactors=1, rotate="none")
PAF <- fa(szurt, nfactors=1, rotate="none", fm="pa")
PAF$communality / PCA2$communality
which.max(PAF$communality / PCA2$communality)
PCA2$communality
PAF$communality
#lakos
0.9524473/0.9303538
0.9474176/0.9270262