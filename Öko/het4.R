setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko")

#importálás
bp <- read.csv2("BP_Lakas.csv")
summary(bp)

#dobjuk ki a -1 emeleten lévő ingatlanokat
bp <- bp[bp$Emelet>=0,]

#leíró stat az eredményváltozóra
psych::describe(bp$KinArMFt)
#jobbra elnyúló, extrém módon csúcsos az eloszlás
#vannak jelentős outlierek

#kidobjuk őket?
boxplot(bp$KinArMFt)

#listázni szeretnénk a 130 m feletti ingatlanokat
#az áron felül látni akarjuk a területet, szobaszámot, fürdőszobaszámot,
#kerületet
bp[bp$KinArMFt>130, c("KinArMFt", "Terulet", "Szoba", "Furdoszoba", "Kerulet")]
#ezeket ki kell dobni, ezek budai villák
#nem lehet a pesti kis lakásokkal együtt modellezni
#teljesen más jellemzőik vannak
bp <- bp[bp$KinArMFt<130,]

#kétváltozós regresszió
?lm
modell1 <- lm(KinArMFt~Terulet, data=bp)
modell1
#y=-4,67+0,405*x+e
#Béta0: illeszkedést segítő paraméter
#Béta1: ha a lakás területe egy négyzetméterrel nagyobb, akkor
#várhatóan/átlagosan a kínálati ár 405 ezer forinttal
#magasabb ceteris paribus (minden más változatlansága mellett)
#x és y mértékegysége, átlagos/várható hatás, ceteris paribus: zh
#Béta: parciális regressziós együttható
#x szerinti parciális derivált pontosan a Béta paraméter

#mi bajunk a kétváltozós becsléssel?
#1 kihagyott változó okozta torzítás van a modellben,
#a becsült Béta nem feltétlenül torzítatlan
#2 ennek következménye, hogy sérül a szigorú exogenitás
#3 két változóra megállapítani bármilyen oksági kapcsolatot
#szinte lehetetlen
#itt jön a képbe a confounding fogalma

summary(modell1)
#parciális t-próba - változók szeparált tesztelése
#terület változó tesztelése
#H0: B(ter)=0 - nem szignifikáns
#H1: B(ter)!=0 - szignifikáns
#t-próba=koefficiens/hozzá tartozó standard hiba
install.packages("lmtest")
library(lmtest)
coeftest(modell1)
t_proba <- coeftest(modell1)[2,1]/coeftest(modell1)[2,2]
#szabadságfok: n-k-1=1402-1-1
p_ertek <- 2*(1-pt(t_proba, 1402-1-1))
p_ertek
#minden szokásos szignifikanciaszint mellett H0-t elvetjük
#a terület szignifikásan magyarázza az árat

#Nézzük meg a magyarázó erőt
summary(modell1)$r.squared
#a terület változó 70,5%-ban magyarázza a kínálati ár
#varianciájának alakulását

#Modell egészének tesztelése
#Globális F-próba
#H0: B(ter)=0 - nem releváns a modell
#H1: B(ter)!=0 - releváns a modell
#speciális eset, mert csak 1 magyarázó változó van

Rnegyzet <- summary(modell1)$r.squared
k <- 1 #magyarázó változók (x) száma
n_k_1 <- nrow(bp)-1-1

Fproba <- Rnegyzet/k/((1-Rnegyzet)/n_k_1)
#kizárólag jobboldali próba
p_ertekF <- 1-pf(Fproba, k,  n_k_1)
#p-érték szinte 0, tehát H0-t elvetjük, releváns a modell

#Nézzünk meg egy érdekességet
t_proba^2
#kétváltozós esetben a t-próba négyzete pontosan
#a globális F-próba lesz
#a két próba p-értéke teljesen megegyezik

#R-négyzet számítás
#Érdekességek
#kétváltozós esetben a korreláció négyzete a determinációs együttható lesz
cor(bp$KinArMFt,bp$Terulet)^2

#a valós és becsült y közötti korreláció négyzete is
#a determinációs együtthatót adja
cor(bp$KinArMFt, modell1$fitted.values)^2