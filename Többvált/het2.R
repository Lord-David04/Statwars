setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

# A gyakorlat során az alábbi csomagokat fogjuk használni:
install.packages("cluster")
library(cluster)
install.packages("flexclust")
library(flexclust)
install.packages("clusterSim")
library(clusterSim)
install.packages("dtw")
library(dtw)
install.packages("lpSolve")
library(lpSolve)
install.packages("aricode")
library(aricode)

#előző hétről
read.table("Electricity_EU_2024.txt",header=TRUE) -> Electricity
kmeans(t(Electricity),5,nstart=100) -> KM5_Electricity

KM5_Electricity

kcca(t(Electricity),KM5_Electricity$centers,save.data = TRUE) -> KM5_Electricity_kcca

#bwplot
bwplot(KM5_Electricity_kcca)

#munkanélküliség
read.table("unemp_EU.txt",header=TRUE) -> Unemp

mat <- as.matrix(Unemp[, -(1:2)])
years <- 1991:2025

matplot(x = years,y = t(mat),type = "l", col = rainbow(nrow(mat)))
legend("topright",legend = Unemp$Country,col = rainbow(nrow(mat)),lty = 1,lwd = 2,cex = 0.7)

#ráta átlaga
Unemp$MeanUnemp <- rowMeans(Unemp[, -(1:2)], na.rm = TRUE)

#transzformálás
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

#ábrázolás
mat <- as.matrix(KM4_Unemp$center)

matplot(x = years,y = t(mat),type = "l", col = rainbow(nrow(mat)))

as.matrix(dist(Unemp[,39:73],method="manhattan")) -> Dist_Unemp_manh # távolságmátrix: az abszolút eltérések összege (manhattan)

#DTW módszer
as.matrix(Unemp[1:2,1])

dtw(t(Unemp[1,39:73]),t(Unemp[2,39:73]),dist.method = "Manhattan",step.pattern = symmetric2)

dtw(t(Unemp[1,39:73]),t(Unemp[2,39:73]),dist.method = "Manhattan",step.pattern = symmetric2)$distance
#6,07 ez a dwt távolság

mat <- as.matrix(Unemp[1:2,39:73])

windows()
matplot(x = years,y = t(mat),type = "l", col = rainbow(nrow(mat)))


alignment <- dtw(t(Unemp[1,39:73]),t(Unemp[2,39:73]),dist.method = "Manhattan",step.pattern = symmetric2)

windows()
plot(alignment, type = "alignment")

#indexek: mihez mit rendel
cbind(alignment$index1,alignment$index2)

#távolságmátrix, kiszámoljuk a különbözőségi mértéket
Dist_Unemp_DTW <- matrix(0, 27, 27)

for (i in 1:26) {
  for (j in (i + 1):27) {
    Dist_Unemp_DTW[i,j] <- dtw(t(Unemp[i,39:73]),t(Unemp[j,39:73]),dist.method = "Manhattan",step.pattern = symmetric2)$distance
    Dist_Unemp_DTW[j,i] <- Dist_Unemp_DTW[i,j]
  }}

Dist_Unemp_DTW

#hol lesz a legkisebb
ratio_min <- c(1,0,0) # az első szám a csökkenés mértéke, a második és harmadik a sor és oszlopindex
for (i in 1:26) {
  for (j in (i + 1):27) {
    if (Dist_Unemp_DTW[i,j] / Dist_Unemp_manh[i,j] < ratio_min[1] ){
      Dist_Unemp_DTW[i,j] / Dist_Unemp_manh[i,j] -> ratio_min[1]
      ratio_min[2] <- i
      ratio_min[3] <- j
    }
  }}

ratio_min

Unemp$Country

Unemp[c(6,12),1]

mat <- as.matrix(Unemp[c(6,12),39:73])

matplot(x = years,y = t(mat),type = "l", col = rainbow(nrow(mat)))

#kmedian módszer
#kmedian függvény
Kmedian <- function(M,kl_num){
  gennum = sqrt(length(M))
  colnum = gennum*(gennum+1)
  rownum = nrow=gennum*(gennum+1)+1
  
  LP_obj <- c(as.vector(M),sign(1:gennum)-1)
  
  
  LP_constr_mat <- matrix(sign(1:colnum*rownum)-1,nrow=rownum,ncol=colnum)
  
  for (i in 1:gennum)
  {
    for (j in 1:gennum)
    {
      LP_constr_mat[i,(i-1)*gennum+j]=1
      LP_constr_mat[gennum+(i-1)*gennum+j,(i-1)*gennum+j]=1
      LP_constr_mat[gennum+(i-1)*gennum+j,gennum*gennum+j]=-1
    }
    LP_constr_mat[rownum,gennum*gennum+i]=1
  }
  
  LP_b <- c(sign(1:gennum),sign(1:(gennum*gennum))-1,kl_num)
  LP_rel <-  c("=","<=")[c(sign(1:gennum),sign(1:(gennum*gennum))+1,1)]
  
  LP_int <- ((gennum*gennum)+1):(gennum*(gennum+1))
  
  lp("min",LP_obj,LP_constr_mat,LP_rel,LP_b,transpose.constraints = TRUE,LP_int,presolve=0, compute.sens=0,LP_int) -> KMED
  
  as.integer(round(KMED$solution,0)) -> KMED_sol
  
  KMED_kl <- 1:gennum
  
  for (i in 1:gennum)
  {
    for (j in 1:gennum)
    {
      if (KMED_sol[(i-1)*gennum+j]==1)
      {
        KMED_kl[i] <- j
      }
    }
  }
  
  
  return(KMED_kl)
}


Kmedian_OV <- function(M,kl_num){
  gennum = sqrt(length(M))
  colnum = gennum*(gennum+1)
  rownum = nrow=gennum*(gennum+1)+1
  
  LP_obj <- c(as.vector(M),sign(1:gennum)-1)
  
  
  LP_constr_mat <- matrix(sign(1:colnum*rownum)-1,nrow=rownum,ncol=colnum)
  
  for (i in 1:gennum)
  {
    for (j in 1:gennum)
    {
      LP_constr_mat[i,(i-1)*gennum+j]=1
      LP_constr_mat[gennum+(i-1)*gennum+j,(i-1)*gennum+j]=1
      LP_constr_mat[gennum+(i-1)*gennum+j,gennum*gennum+j]=-1
    }
    LP_constr_mat[rownum,gennum*gennum+i]=1
  }
  
  LP_b <- c(sign(1:gennum),sign(1:(gennum*gennum))-1,kl_num)
  LP_rel <-  c("=","<=")[c(sign(1:gennum),sign(1:(gennum*gennum))+1,1)]
  
  LP_int <- ((gennum*gennum)+1):(gennum*(gennum+1))
  
  lp("min",LP_obj,LP_constr_mat,LP_rel,LP_b,transpose.constraints = TRUE,LP_int,presolve=0, compute.sens=0,LP_int) -> KMED
  
  return(KMED$objval)
}

#hogy használjuk
c(1,2,5,10,20) -> x
#távolságmátrix
dist(x)
as.matrix(dist(x)) -> Dist_x
Kmedian(Dist_x,3)

#finally kmedian
Kmedian(Dist_Unemp_DTW,4)

Kmedian(Dist_Unemp_DTW,4) -> KMED_Unemp_4

table(KMED_Unemp_4)

Unemp[c(11,12,19,26),1]

mat <- as.matrix(Unemp[c(11,12,19,26),39:73])

matplot(x = years,y = t(mat),type = "l", col = rainbow(nrow(mat)))

table(KMED_Unemp_4,KM4_Unemp$cluster)

#heurisztikus algoritmus kmedianra
pam(as.dist(Dist_Unemp_DTW),4,nstart=100) 

pam(as.dist(Dist_Unemp_DTW),4,nstart=100)$clustering -> PAM4_Unempl

table(KMED_Unemp_4,PAM4_Unempl) #ugyanazt a megoldást kaptuk

pam(as.dist(Dist_Unemp_DTW),4,nstart=100)$id.med





#MOST jön a 2. heti anyag...........

#Kezdjünk most is ruspini adatállománnyal


data(ruspini)

kmeans(ruspini,4,nstart=1000) -> KM4_ruspini

KM4_ruspini

# (between_SS / total_SS =  94.7 %) A klaszterek, mint kategória változók a variancia 94,7 %-t magyarázzák. Valós adatok esetén ilyen azért ritkán van
# Nézzük meg változónként is. A legegyszerűbb ha regressziót futtatunk, csak nem felejtsük el a klaszterek számát átállítani kategóri változónak 

summary(lm(ruspini$x~as.factor(KM4_ruspini$cluster)))
summary(lm(ruspini$y~as.factor(KM4_ruspini$cluster)))

#Megnézhetjük boxplot ábrán is:

boxplot(ruspini$x~as.factor(KM4_ruspini$cluster))

boxplot(ruspini$y~as.factor(KM4_ruspini$cluster))

# A sziluett ábra:

silhouette(KM4_ruspini$cluster,dist(ruspini))

plot(silhouette(KM4_ruspini$cluster,dist(ruspini)))

# Ha akarjuk a klasztereket jelölhetjük színnel is:

plot(silhouette(KM4_ruspini$cluster,dist(ruspini)),col=c("red","blue","orange","pink"))

# Nézzük meg a sziluett ábrát több klaszterszám esetén is:

kmeans(ruspini,2,nstart=1000) -> KM2_ruspini

KM2_ruspini

plot(silhouette(KM2_ruspini$cluster,dist(ruspini)),col=c("red","blue"))

kmeans(ruspini,3,nstart=1000) -> KM3_ruspini

KM3_ruspini

plot(silhouette(KM3_ruspini$cluster,dist(ruspini)),col=c("red","blue","orange"))

kmeans(ruspini,5,nstart=1000) -> KM5_ruspini

KM5_ruspini

plot(silhouette(KM5_ruspini$cluster,dist(ruspini)),col=c("red","blue","orange","pink","darkgreen"))

kmeans(ruspini,6,nstart=1000) -> KM6_ruspini

KM6_ruspini

plot(silhouette(KM6_ruspini$cluster,dist(ruspini)),col=c("red","blue","orange","pink","darkgreen","brown"))

# Ezzel meg is érkeztünk ahhoz a kérdéshez, hogy hány klaszter lenne megfelelő válaztás
# A sziluett értékeket is segítségül tudjuk hívni, de előtte nézzünk más módszereket is

# A sztenderd módszer az ún. könyökpont módszer. Ehhez szükségünk a betweenss értékre minden klaszterszám esetén
# Megjegyzés: az előadás diákon a BSS/TSS értékeket ábrázoltuk, de mivel a TSS rögzített, ezért ez csak egy konstans szorzó, ami a görbe alakját nem változtatja meg

BSS <- 2:10

for (kl_i in 2:10){
  kmeans(ruspini,kl_i,nstart=1000)$betweenss -> BSS[kl_i-1]
}

plot(2:10,BSS,type="b")

# Most jól beazonosítható a töréspont, de nem mindig az

# A gap statistic egy kicsit haladóbb módszertan

clusGap(ruspini,FUN=kmeans,K.max=10,B=100,nstart=100) -> Gap_st_ruspini

plot(Gap_st_ruspini)

# Most is egyértelműen 4 klasztert javasol a módszer

# Nézzük a Calinski–Harabasz (CH) indexet:
#clustersim package

index.G1(ruspini, KM2_ruspini$cluster)
index.G1(ruspini, KM3_ruspini$cluster)
index.G1(ruspini, KM4_ruspini$cluster)
index.G1(ruspini, KM5_ruspini$cluster)
index.G1(ruspini, KM6_ruspini$cluster)

# A legnagyobb értéket kell keresni, ez egyértelműen 4

# Davies–Bouldin index

index.DB(ruspini, KM2_ruspini$cluster)
index.DB(ruspini, KM3_ruspini$cluster)
index.DB(ruspini, KM4_ruspini$cluster)
index.DB(ruspini, KM5_ruspini$cluster)
index.DB(ruspini, KM6_ruspini$cluster)

# Kisebb érték jobb, 4-t választjuk

# Nézhetjük a pontok átlagos sziluett értékét is

mean(silhouette(KM2_ruspini$cluster,dist(ruspini))[,3])
mean(silhouette(KM3_ruspini$cluster,dist(ruspini))[,3])
mean(silhouette(KM4_ruspini$cluster,dist(ruspini))[,3])
mean(silhouette(KM5_ruspini$cluster,dist(ruspini))[,3])
mean(silhouette(KM6_ruspini$cluster,dist(ruspini))[,3])

# 4-es klaszterszám esetén maximális
# Összességében elmondhatjuk, hogy az összes módszer a 4 klaszterszámot javasolta, ami megnyugtató
# Mint látni fogjuk, valós adatok esetén nem jellemző, hogy a klaszterek ilyen jól elkülönülnek, így a klaszterszám sem lesz egyértelmű


read.table("Wholesale customers data.csv",sep=",",header=TRUE) -> WCD

kmeans(WCD[,3:8],3,nstart=100) -> KM3_WCD

summary(lm(WCD$Fresh~as.factor(KM3_WCD$cluster)))
summary(lm(WCD$Milk~as.factor(KM3_WCD$cluster)))
summary(lm(WCD$Grocery~as.factor(KM3_WCD$cluster)))
summary(lm(WCD$Frozen~as.factor(KM3_WCD$cluster)))
summary(lm(WCD$Detergents_Paper~as.factor(KM3_WCD$cluster)))
summary(lm(WCD$Delicassen~as.factor(KM3_WCD$cluster)))

# A fresh változó esetén a legnagyobb az érték, a Frozen és a Delicassen változók esetén pedig nagyon alacsony

boxplot(WCD$Fresh~as.factor(KM3_WCD$cluster))
boxplot(WCD$Frozen~as.factor(KM3_WCD$cluster))

# Nézzük meg a sziluett ábrát is

plot(silhouette(KM3_WCD$cluster,dist(WCD[,3:8])),col=c("red","blue","orange"))

# A legnagyobb elemszámú klaszter viszonylag jól elkülönüla többitől, a kisebbek kevésbé.
# Nézzük meg összhangban van-e ez a DB indexszel

index.DB(WCD[,3:8], KM3_WCD$cluster)

# Az S értékek (ami a disoron T-vel van jelölve) a legnagyobb klaszterre a legkisebbek (klaszteren belül itt a legkisebb a szóródás). A r értékek esetén ez nem köszön vissza, mert párba kell tenni valamelyik másik klaszterral, ahol nagyok a kalszteren belüli szórások

# Nézzük meg mit látunk 4 klaszter esetén

kmeans(WCD[,3:8],4,nstart=100) -> KM4_WCD

summary(lm(WCD$Fresh~as.factor(KM4_WCD$cluster)))
summary(lm(WCD$Milk~as.factor(KM4_WCD$cluster)))
summary(lm(WCD$Grocery~as.factor(KM4_WCD$cluster)))
summary(lm(WCD$Frozen~as.factor(KM4_WCD$cluster)))
summary(lm(WCD$Detergents_Paper~as.factor(KM4_WCD$cluster)))
summary(lm(WCD$Delicassen~as.factor(KM4_WCD$cluster)))

# Most a Grocery változó esetén a legnagyobb az R négyzet mutató értéke; Frozen és Delicassen váltoók esetén most is kicsi

plot(silhouette(KM4_WCD$cluster,dist(WCD[,3:8])),col=c("red","blue","orange","pink"))
index.DB(WCD[,3:8], KM4_WCD$cluster)

# Nem kaptunk jobban elkülönülő csoportokat

# Nézzük meg milyen klaszterszámot javasolnak a módszereink!

BSS <- 2:10

for (kl_i in 2:10){
  kmeans(WCD[,3:8],kl_i,nstart=1000)$betweenss -> BSS[kl_i-1]
}

plot(2:10,BSS,type="b")

# Egyértelmű töréspontot nem sikerül beazonosítani, talán a 3-es és az 5-ös értékeknél van valamiféle törés
# Ha törés nincs is, azért 2-ről 3-ra történő elmozdulásnál intenzív a növekedés (legalább 3 klasztert azért érdemes)

clusGap(WCD[,3:8],FUN=kmeans,K.max=10,B=100,nstart=100) -> Gap_st_WCD

plot(Gap_st_WCD)
plot(Gap_st_WCD,ylim=c(0,1.6))

# Nem egyértelmű  a klaszterszám. Nagy ugrás van 2-ről 3-ra, 4-rő 5-re és 6-ról 7-re is

# Nézzük a Calinski–Harabasz (CH) indexet:

kmeans(WCD[,3:8],2,nstart=100) -> KM2_WCD
kmeans(WCD[,3:8],5,nstart=100) -> KM5_WCD
kmeans(WCD[,3:8],6,nstart=100) -> KM6_WCD
kmeans(WCD[,3:8],7,nstart=100) -> KM7_WCD
kmeans(WCD[,3:8],8,nstart=100) -> KM8_WCD
kmeans(WCD[,3:8],9,nstart=100) -> KM9_WCD
kmeans(WCD[,3:8],10,nstart=100) -> KM10_WCD

index.G1(WCD[,3:8], KM2_WCD$cluster)
index.G1(WCD[,3:8], KM3_WCD$cluster)
index.G1(WCD[,3:8], KM4_WCD$cluster)
index.G1(WCD[,3:8], KM5_WCD$cluster)
index.G1(WCD[,3:8], KM6_WCD$cluster)
index.G1(WCD[,3:8], KM7_WCD$cluster)
index.G1(WCD[,3:8], KM8_WCD$cluster)
index.G1(WCD[,3:8], KM9_WCD$cluster)
index.G1(WCD[,3:8], KM10_WCD$cluster)

# 2-ről 3-ra növekedés esetén egyértelmű a javulás, 4-5-re is, utána már nem

# Davies–Bouldin index

index.DB(WCD[,3:8], KM2_WCD$cluster)
index.DB(WCD[,3:8], KM3_WCD$cluster)
index.DB(WCD[,3:8], KM4_WCD$cluster)
index.DB(WCD[,3:8], KM5_WCD$cluster)
index.DB(WCD[,3:8], KM6_WCD$cluster)
index.DB(WCD[,3:8], KM7_WCD$cluster)
index.DB(WCD[,3:8], KM8_WCD$cluster)
index.DB(WCD[,3:8], KM9_WCD$cluster)
index.DB(WCD[,3:8], KM10_WCD$cluster)

# 2-ről 3-ra egyértelmű  a javulás, 4-5-re nem annyira markáns, globális minimum 8 klaszternél van

# Sziluett értékek

mean(silhouette(KM2_WCD$cluster,dist(WCD[,3:8]))[,3])
mean(silhouette(KM3_WCD$cluster,dist(WCD[,3:8]))[,3])
mean(silhouette(KM4_WCD$cluster,dist(WCD[,3:8]))[,3])
mean(silhouette(KM5_WCD$cluster,dist(WCD[,3:8]))[,3])
mean(silhouette(KM6_WCD$cluster,dist(WCD[,3:8]))[,3])
mean(silhouette(KM7_WCD$cluster,dist(WCD[,3:8]))[,3])
mean(silhouette(KM8_WCD$cluster,dist(WCD[,3:8]))[,3])
mean(silhouette(KM9_WCD$cluster,dist(WCD[,3:8]))[,3])
mean(silhouette(KM10_WCD$cluster,dist(WCD[,3:8]))[,3])

# Most 2 klaszter a javaslat, de 3 esetén azért nem lényeges a különbség

# Ismételjük meg az elemzéseket sztenderizált változók használatával

WCD -> z_WCD

z_WCD$Fresh <- scale(WCD$Fresh)
z_WCD$Milk <- scale(WCD$Milk)
z_WCD$Grocery <- scale(WCD$Grocery)
z_WCD$Frozen <- scale(WCD$Frozen)
z_WCD$Detergents_Paper <- scale(WCD$Detergents_Paper)
z_WCD$Delicassen <- scale(WCD$Delicassen)

kmeans(z_WCD[,3:8],2,nstart=100) -> KM2_zWCD
kmeans(z_WCD[,3:8],3,nstart=100) -> KM3_zWCD
kmeans(z_WCD[,3:8],4,nstart=100) -> KM4_zWCD
kmeans(z_WCD[,3:8],5,nstart=100) -> KM5_zWCD
kmeans(z_WCD[,3:8],6,nstart=100) -> KM6_zWCD
kmeans(z_WCD[,3:8],7,nstart=100) -> KM7_zWCD
kmeans(z_WCD[,3:8],8,nstart=100) -> KM8_zWCD
kmeans(z_WCD[,3:8],9,nstart=100) -> KM9_zWCD
kmeans(z_WCD[,3:8],10,nstart=100) -> KM10_zWCD

BSS[1] <- KM2_zWCD$betweenss
BSS[2] <- KM3_zWCD$betweenss
BSS[3] <- KM4_zWCD$betweenss
BSS[4] <- KM5_zWCD$betweenss
BSS[5] <- KM6_zWCD$betweenss
BSS[6] <- KM7_zWCD$betweenss
BSS[7] <- KM8_zWCD$betweenss
BSS[8] <- KM9_zWCD$betweenss
BSS[9] <- KM10_zWCD$betweenss

plot(2:10,BSS,type="b")

clusGap(z_WCD[,3:8],FUN=kmeans,K.max=10,B=100,nstart=100) -> Gap_st_zWCD

plot(Gap_st_zWCD)
plot(Gap_st_WCD,ylim=c(0,1.6))

index.G1(z_WCD[,3:8], KM2_zWCD$cluster)
index.G1(z_WCD[,3:8], KM3_zWCD$cluster)
index.G1(z_WCD[,3:8], KM4_zWCD$cluster)
index.G1(z_WCD[,3:8], KM5_zWCD$cluster)
index.G1(z_WCD[,3:8], KM6_zWCD$cluster)
index.G1(z_WCD[,3:8], KM7_zWCD$cluster)
index.G1(z_WCD[,3:8], KM8_zWCD$cluster)
index.G1(z_WCD[,3:8], KM9_zWCD$cluster)
index.G1(z_WCD[,3:8], KM10_zWCD$cluster)

index.DB(z_WCD[,3:8], KM2_zWCD$cluster)
index.DB(z_WCD[,3:8], KM3_zWCD$cluster)
index.DB(z_WCD[,3:8], KM4_zWCD$cluster)
index.DB(z_WCD[,3:8], KM5_zWCD$cluster)
index.DB(z_WCD[,3:8], KM6_zWCD$cluster)
index.DB(z_WCD[,3:8], KM7_zWCD$cluster)
index.DB(z_WCD[,3:8], KM8_zWCD$cluster)
index.DB(z_WCD[,3:8], KM9_zWCD$cluster)
index.DB(z_WCD[,3:8], KM10_zWCD$cluster)

mean(silhouette(KM2_zWCD$cluster,dist(z_WCD[,3:8]))[,3])
mean(silhouette(KM3_zWCD$cluster,dist(z_WCD[,3:8]))[,3])
mean(silhouette(KM4_zWCD$cluster,dist(z_WCD[,3:8]))[,3])
mean(silhouette(KM5_zWCD$cluster,dist(z_WCD[,3:8]))[,3])
mean(silhouette(KM6_zWCD$cluster,dist(z_WCD[,3:8]))[,3])
mean(silhouette(KM7_zWCD$cluster,dist(z_WCD[,3:8]))[,3])
mean(silhouette(KM8_zWCD$cluster,dist(z_WCD[,3:8]))[,3])
mean(silhouette(KM9_zWCD$cluster,dist(z_WCD[,3:8]))[,3])
mean(silhouette(KM10_zWCD$cluster,dist(z_WCD[,3:8]))[,3])

# A sztenderdizálás bizonyos pontokon jelentős eltéréseket mutat a módszereknél, más tekintetben viszont hasonlóak az eredmények. Nem egyértelműen beazonosítható a klaszterszám, de azért az egyértelműen kijelenthető, hogy 2-nél nagyobb klaszterszám a javasolt

# Ismételjük meg úgy is az elemzést, hogy a hogy az arányokkal dolgozunk.

r_WCD <- WCD

WCD$Sum <- WCD$Fresh + WCD$Milk + WCD$Grocery + WCD$Frozen + WCD$Detergents_Paper + WCD$Delicassen

r_WCD$Fresh <-  WCD$Fresh / WCD$Sum
r_WCD$Milk <-  WCD$Milk / WCD$Sum
r_WCD$Grocery <-  WCD$Grocery / WCD$Sum
r_WCD$Frozen <-  WCD$Frozen / WCD$Sum
r_WCD$Detergents_Paper <-  WCD$Detergents_Paper / WCD$Sum
r_WCD$Delicassen <-  WCD$Delicassen / WCD$Sum

kmeans(r_WCD[,3:8],2,nstart=100) -> KM2_rWCD
kmeans(r_WCD[,3:8],3,nstart=100) -> KM3_rWCD
kmeans(r_WCD[,3:8],4,nstart=100) -> KM4_rWCD
kmeans(r_WCD[,3:8],5,nstart=100) -> KM5_rWCD
kmeans(r_WCD[,3:8],6,nstart=100) -> KM6_rWCD
kmeans(r_WCD[,3:8],7,nstart=100) -> KM7_rWCD
kmeans(r_WCD[,3:8],8,nstart=100) -> KM8_rWCD
kmeans(r_WCD[,3:8],9,nstart=100) -> KM9_rWCD
kmeans(r_WCD[,3:8],10,nstart=100) -> KM10_rWCD

BSS[1] <- KM2_rWCD$betweenss
BSS[2] <- KM3_rWCD$betweenss
BSS[3] <- KM4_rWCD$betweenss
BSS[4] <- KM5_rWCD$betweenss
BSS[5] <- KM6_rWCD$betweenss
BSS[6] <- KM7_rWCD$betweenss
BSS[7] <- KM8_rWCD$betweenss
BSS[8] <- KM9_rWCD$betweenss
BSS[9] <- KM10_rWCD$betweenss

plot(2:10,BSS,type="b")

clusGap(r_WCD[,3:8],FUN=kmeans,K.max=10,B=100,nstart=100) -> Gap_st_rWCD

plot(Gap_st_rWCD)
plot(Gap_st_rWCD,ylim=c(0,1))

index.G1(r_WCD[,3:8], KM2_rWCD$cluster)
index.G1(r_WCD[,3:8], KM3_rWCD$cluster)
index.G1(r_WCD[,3:8], KM4_rWCD$cluster)
index.G1(r_WCD[,3:8], KM5_rWCD$cluster)
index.G1(r_WCD[,3:8], KM6_rWCD$cluster)
index.G1(r_WCD[,3:8], KM7_rWCD$cluster)
index.G1(r_WCD[,3:8], KM8_rWCD$cluster)
index.G1(r_WCD[,3:8], KM9_rWCD$cluster)
index.G1(r_WCD[,3:8], KM10_rWCD$cluster)

index.DB(r_WCD[,3:8], KM2_rWCD$cluster)
index.DB(r_WCD[,3:8], KM3_rWCD$cluster)
index.DB(r_WCD[,3:8], KM4_rWCD$cluster)
index.DB(r_WCD[,3:8], KM5_rWCD$cluster)
index.DB(r_WCD[,3:8], KM6_rWCD$cluster)
index.DB(r_WCD[,3:8], KM7_rWCD$cluster)
index.DB(r_WCD[,3:8], KM8_rWCD$cluster)
index.DB(r_WCD[,3:8], KM9_rWCD$cluster)
index.DB(r_WCD[,3:8], KM10_rWCD$cluster)

mean(silhouette(KM2_rWCD$cluster,dist(r_WCD[,3:8]))[,3])
mean(silhouette(KM3_rWCD$cluster,dist(r_WCD[,3:8]))[,3])
mean(silhouette(KM4_rWCD$cluster,dist(r_WCD[,3:8]))[,3])
mean(silhouette(KM5_rWCD$cluster,dist(r_WCD[,3:8]))[,3])
mean(silhouette(KM6_rWCD$cluster,dist(r_WCD[,3:8]))[,3])
mean(silhouette(KM7_rWCD$cluster,dist(r_WCD[,3:8]))[,3])
mean(silhouette(KM8_rWCD$cluster,dist(r_WCD[,3:8]))[,3])
mean(silhouette(KM9_rWCD$cluster,dist(r_WCD[,3:8]))[,3])
mean(silhouette(KM10_rWCD$cluster,dist(r_WCD[,3:8]))[,3])

# Ha lehet mondani, még a korábbiaknál is ellentmondásosabbak az eredmények

# Megnézhetjük azt is, hogy a kapott klaszterek hogyan viszonyulnak a Channel és Region változókhoz

table(WCD$Channel,KM2_rWCD$cluster)
chisq.test(table(WCD$Channel,KM2_rWCD$cluster))

# A függetlenség nullhipotézisének elvetése nem is annyira érdekes számunkra, mint az asszociáció szorosságának mérése

# Ebben az esetben a Cramer-féle V mutatószám:

sqrt(93.716/(length(KM2_rWCD$cluster)*1))

chisq.test(table(WCD$Channel,KM3_rWCD$cluster))
chisq.test(table(WCD$Channel,KM4_rWCD$cluster))
chisq.test(table(WCD$Channel,KM5_rWCD$cluster))
chisq.test(table(WCD$Channel,KM6_rWCD$cluster))
chisq.test(table(WCD$Channel,KM7_rWCD$cluster))
chisq.test(table(WCD$Channel,KM8_rWCD$cluster))
chisq.test(table(WCD$Channel,KM9_rWCD$cluster))
chisq.test(table(WCD$Channel,KM10_rWCD$cluster))


sqrt(129.38/(length(KM3_rWCD$cluster)*1))
sqrt(147.3/(length(KM4_rWCD$cluster)*1))
sqrt(172.8/(length(KM5_rWCD$cluster)*1))
sqrt(169.28/(length(KM6_rWCD$cluster)*1))
sqrt(156.46/(length(KM7_rWCD$cluster)*1))
sqrt(168.22/(length(KM8_rWCD$cluster)*1))
sqrt(184.85/(length(KM9_rWCD$cluster)*1))
sqrt(178.23/(length(KM10_rWCD$cluster)*1))

# Nagyon lényeges eltéréseke nem látunk, ha mechanikusan nézzük, 9-es klaszterszámnál a legerősebb az asszociáció


# Térjünk át a munkanélküliségi adatokra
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

kmeans(Unemp[,39:73],4,nstart=4) -> KM4_Unemp

KM4_Unemp



Dist_Unemp_DTW <- matrix(0, 27, 27)

for (i in 1:26) {
  for (j in (i + 1):27) {
    Dist_Unemp_DTW[i,j] <- dtw(t(Unemp[i,39:73]),t(Unemp[j,39:73]),dist.method = "Manhattan",step.pattern = symmetric2)$distance
    Dist_Unemp_DTW[j,i] <- Dist_Unemp_DTW[i,j]
  }}

# A megfelelő klaszterszám megtalálására használt mutatók közül melyik alkalmazható DTW 'távolságok'esetén?

# Könyökpont módszerrel nincs gond. Nyilván nem a belső eltérésnégyzet összegeket kell ábrázolni, hanem a célfüggvény értékeket
# Kiszámolhatjuk akár 1 klaszter esetére is
# A célfüggvényérték a csoporton belüli szórásnégyzetnek felel meg, ami csökken

OV <- 1:10

for (kl_i in 1:10){
  Kmedian_OV(Dist_Unemp_DTW,kl_i) -> OV[kl_i]
}

plot(OV,type="b")

# A gap statisztikát lehetne módosítani, hogy alkalmas legyen DTW távolságok számítására, de átalakítás nélkül félrevezető lenne a használata

# A CH index erősen kötődik a szórásnégyzethez, nem alkalmas DTW távolságok esetén. A DB index is eltérésnégyzetekkel számol. Itt is elképzelhető lenne megfelelő átalakítás, de átalakítás nélkül félrevezető a használat

# A sziluett indexet tudjuk számítani, ez nem kötődik az euklídeszi távolsághoz

Kmedian(Dist_Unemp_DTW,2) -> KMED_Unemp_2
Kmedian(Dist_Unemp_DTW,3) -> KMED_Unemp_3
Kmedian(Dist_Unemp_DTW,4) -> KMED_Unemp_4
Kmedian(Dist_Unemp_DTW,5) -> KMED_Unemp_5
Kmedian(Dist_Unemp_DTW,6) -> KMED_Unemp_6
Kmedian(Dist_Unemp_DTW,7) -> KMED_Unemp_7
Kmedian(Dist_Unemp_DTW,8) -> KMED_Unemp_8
Kmedian(Dist_Unemp_DTW,9) -> KMED_Unemp_9
Kmedian(Dist_Unemp_DTW,10) -> KMED_Unemp_10

mean(silhouette(KMED_Unemp_2,Dist_Unemp_DTW)[,3])
mean(silhouette(KMED_Unemp_3,Dist_Unemp_DTW)[,3])
mean(silhouette(KMED_Unemp_4,Dist_Unemp_DTW)[,3])
mean(silhouette(KMED_Unemp_5,Dist_Unemp_DTW)[,3])
mean(silhouette(KMED_Unemp_6,Dist_Unemp_DTW)[,3])
mean(silhouette(KMED_Unemp_7,Dist_Unemp_DTW)[,3])
mean(silhouette(KMED_Unemp_8,Dist_Unemp_DTW)[,3])
mean(silhouette(KMED_Unemp_9,Dist_Unemp_DTW)[,3])
mean(silhouette(KMED_Unemp_10,Dist_Unemp_DTW)[,3])

# Végezetül nézzük meg klaszterelemzés eredényira használt mutatószámokat!
# flexclust csomagban van randIndex() függvény, ami az ARI mutatószámot számolja ki

randIndex(KM3_rWCD$cluster,KM4_rWCD$cluster)
randIndex(KM4_rWCD$cluster,KM5_rWCD$cluster)

# Nagyfokú egyezést látunk

randIndex(KM4_Unemp$cluster,KMED_Unemp_4)

# most nem láunk nagyfokú egyezést, de azért azt sem mondhatjuk, hogy a kétféle eredmény teljesen független egymástól

# AMI mutató implementálás nincs a szokásos klaszterelemzési csomagokban, de az aricode csomagban elérhető

AMI(KM3_rWCD$cluster,KM4_rWCD$cluster)
AMI(KM4_rWCD$cluster,KM5_rWCD$cluster)
AMI(KM4_Unemp$cluster,KMED_Unemp_4)

# Nagyjából hasonló kép rajzolódik ki, mint az ARI mutató esetén
# Az aricode csomagban egyébként van ARI() függvény is

ARI(KM3_rWCD$cluster,KM4_rWCD$cluster)
ARI(KM4_rWCD$cluster,KM5_rWCD$cluster)
ARI(KM4_Unemp$cluster,KMED_Unemp_4)

# ugyanazokat az értékeket kaptuk, mint a randIndex() függvény esetén