setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

install.packages("cluster")
library(cluster)
install.packages("flexclust")
library(flexclust)
install.packages("dtw")
library(dtw)
install.packages("lpSolve")
library(lpSolve)

data(ruspini)
str(ruspini)
plot(ruspini$x,ruspini$y)

?kmeans

set.seed(10)
#ha a véletlen magot beállítjuk, ugyanaz az eredmény
kmeans(ruspini,4)
kmeans(ruspini,4) -> KM4_ruspini

KM4_ruspini$cluster

plot(ruspini,col=c("red","blue","pink","orange")[KM4_ruspini$cluster])

kmeans(ruspini,4,nstart=100) -> KM4_ruspini
plot(ruspini,col=c("red","blue","pink","orange")[KM4_ruspini$cluster])
#különböznek a színek, globális optimum

#megadjuk a kezdőpontokat
kmeans(ruspini,ruspini[1:4,]) -> KM4_ruspini
plot(ruspini,col=c("red","blue","pink","orange")[KM4_ruspini$cluster]) 
#ez lokális optimum

read.table("Wholesale customers data.csv",sep=",",header=TRUE) -> WCD
#szórások
sd(WCD$Fresh)
sd(WCD$Milk)
sd(WCD$Grocery)
sd(WCD$Frozen)
sd(WCD$Detergents_Paper)
sd(WCD$Delicassen)

#sztenderdizálás nélkül
kmeans(WCD[,3:8],centers=3,nstart=100) -> KM3_WCD
?kmeans

KM3_WCD
KM3_WCD$centers[1:3]

table(KM3_WCD$cluster,WCD$Channel)
prop.table(table(KM3_WCD$cluster,WCD$Channel),2)
#minek hány százaléka hanyas klaszterben van
prop.table(table(KM3_WCD$cluster,WCD$Region),2)

#boxplotok
boxplot(WCD$Fresh~KM3_WCD$cluster)

boxplot(WCD$Milk~KM3_WCD$cluster)

boxplot(WCD$Grocery~KM3_WCD$cluster)

boxplot(WCD$Frozen~KM3_WCD$cluster)

boxplot(WCD$Detergents_Paper~KM3_WCD$cluster)

boxplot(WCD$Delicassen~KM3_WCD$cluster)

#asszociáció (függetlenségvizsgálat)
chisq.test(table(KM3_WCD$cluster,WCD$Channel))

#sztenderdizált adatok
WCD -> z_WCD

z_WCD$Fresh <- scale(WCD$Fresh)
z_WCD$Milk <- scale(WCD$Milk)
z_WCD$Grocery <- scale(WCD$Grocery)
z_WCD$Frozen <- scale(WCD$Frozen)
z_WCD$Detergents_Paper <- scale(WCD$Detergents_Paper)
z_WCD$Delicassen <- scale(WCD$Delicassen)

#átlag, szórás
mean(z_WCD$Fresh)
sd(z_WCD$Fresh)

kmeans(z_WCD[,3:8],3,nstart=100) -> KM3_zWCD
KM3_zWCD

#4 klaszter
kmeans(z_WCD[,3:8],4,nstart=100) -> KM4_zWCD

KM4_zWCD

#mégegyszer a wcd adatbázis
r_WCD <- WCD

WCD$Sum <- WCD$Fresh + WCD$Milk + WCD$Grocery + WCD$Frozen + WCD$Detergents_Paper + WCD$Delicassen

r_WCD$Fresh <-  WCD$Fresh / WCD$Sum
r_WCD$Milk <-  WCD$Milk / WCD$Sum
r_WCD$Grocery <-  WCD$Grocery / WCD$Sum
r_WCD$Frozen <-  WCD$Frozen / WCD$Sum
r_WCD$Detergents_Paper <-  WCD$Detergents_Paper / WCD$Sum
r_WCD$Delicassen <-  WCD$Delicassen / WCD$Sum

kmeans(r_WCD[,3:8],3,nstart=100) -> KM3_rWCD

KM3_rWCD

#szórások
sd(r_WCD$Fresh)
sd(r_WCD$Delicassen)

#4 klaszter
kmeans(r_WCD[,3:8],4,nstart=100) -> KM4_rWCD

KM4_rWCD

table(r_WCD$Channel,KM4_rWCD$cluster)

prop.table(table(r_WCD$Channel,KM4_rWCD$cluster),2)

read.table("Success_factors.txt",header=TRUE) -> SF
str(SF)

kmeans(SF[,6:19],2,nstart=100) -> KM2_SF

KM2_SF

#szórás
sd(SF$Success_Marketing)
sd(SF$Success_IT)

kmeans(SF[,6:19],3,nstart=100) -> KM3_SF

KM3_SF

kmeans(SF[,6:19],4,nstart=100) -> KM4_SF

KM4_SF

#transzformáljuk
SF$MeanSF <- rowMeans(SF[,6:19])

SF$Trans_Marketing <- (SF$Success_Marketing / SF$MeanSF) - 1
SF$Trans_Res_Dev <- (SF$Success_Res_Dev / SF$MeanSF) - 1
SF$Trans_Production <- (SF$Success_Production / SF$MeanSF) - 1
SF$Trans_Sales <- (SF$Success_Sales / SF$MeanSF) - 1
SF$Trans_Procurement <- (SF$Success_Procurement / SF$MeanSF) - 1
SF$Trans_Accounting <- (SF$Success_Accounting / SF$MeanSF) - 1
SF$Trans_Conrtolling <- (SF$Success_Conrtolling / SF$MeanSF) - 1
SF$Trans_Finance  <- (SF$Success_Finance  / SF$MeanSF) - 1
SF$Trans_HR <- (SF$Success_HR / SF$MeanSF) - 1
SF$Trans_Logistics <- (SF$Success_Logistics / SF$MeanSF) - 1
SF$Trans_Qual_Man <- (SF$Success_Qual_Man / SF$MeanSF) - 1
SF$Trans_Enviromental <- (SF$Success_Enviromental / SF$MeanSF) - 1
SF$Trans_CSR <- (SF$Success_CSR / SF$MeanSF) - 1
SF$Trans_IT <- (SF$Success_IT / SF$MeanSF) - 1

kmeans(SF[,21:34],3,nstart=100) -> KM3_SF_Trans

KM3_SF_Trans

kmeans(SF[,21:34],4,nstart=100) -> KM4_SF_Trans

KM4_SF_Trans

table(SF$Sector,KM4_SF_Trans$cluster)

prop.table(table(SF$Sector,KM4_SF_Trans$cluster),2)

#összevonom a többit
c("Other","Other","Other","Manufacturing","Retail","Other","Other")[as.numeric(as.factor(SF$Sector))] -> SF$Sector2

table(SF$Sector2,KM4_SF_Trans$cluster)

prop.table(table(SF$Sector2,KM4_SF_Trans$cluster),2)

#Eus adatbázis
read.table("Electricity_EU_2024.txt",header=TRUE) -> Electricity

str(Electricity)

t(Electricity)

kmeans(t(Electricity),3,nstart=100) -> KM3_Electricity

KM3_Electricity

kmeans(t(Electricity),4,nstart=100) -> KM4_Electricity

KM4_Electricity

kmeans(t(Electricity),5,nstart=100) -> KM5_Electricity

KM5_Electricity

#más csomagok
?kcca()
kcca(t(Electricity),5)

KM5_Electricity$centers

kcca(t(Electricity),KM5_Electricity$centers) -> KM5_Electricity_kcca
KM5_Electricity_kcca

#bwplot, egy nagy ábra

kcca(t(Electricity),KM5_Electricity$centers,save.data = TRUE) -> KM5_Electricity_kcca
KM5_Electricity_kcca

bwplot(KM5_Electricity_kcca)

#munkanélküliségi adatok
read.table("unemp_EU.txt",header=TRUE) -> Unemp

mat <- as.matrix(Unemp[, -(1:2)])
years <- 1991:2025

matplot(x = years,y = t(mat),type = "l", col = rainbow(nrow(mat)))

#átalakítás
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

kmeans(Unemp[,39:73],4,nstart=4) -> KM4_Unemp

KM4_Unemp

#plot
mat <- as.matrix(KM4_Unemp$center)

matplot(x = years,y = t(mat),type = "l", col = rainbow(nrow(mat)))
#válság előtt átlag alatti munkanélküliség, utána nőtt
cbind(KM4_Unemp$cluster,Unemp$Country)