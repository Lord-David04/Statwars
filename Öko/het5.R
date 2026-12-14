setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko")

install.packages("readxl")
library(readxl)

path <- read_excel("Path.xlsx")

#Háromváltozós regresszió
modell1 <- lm(Price~Area+Age, data=path)
summary(modell1)

install.packages("lmtest")
library(lmtest)
coeftest(modell1)
#5%-os szignifikanciaszinten a terület szignifikáns lesz és a kor is

#X1 útelemzése
#közvetlen hatások kimentése (2 különböző módon)
By1 <- modell1$coefficients[2]
By2 <- coeftest(modell1)[3, 1]

#közvetett hatások kiszámítása
modell2 <- lm(Age~Area, data=path)
summary(modell2)
B21 <- modell2$coefficients[2]

teljesx1 <- By1+B21*By2
teljesx1
modell3 <- lm(Price~Area, data=path)
summary(modell3)
#Béta torzított, mert kihagytam a kort (kihagyott változó okozta torzítás)
#szigorú exogenitás sérül (zh)
#endogén a becslés
#a kor szignifikáns magyarázó változó, ezt kihagytuk innen,
#ebből következik a kihagyott változó okozta torzítás
#azt is láttuk, hogy a kor és terület korrelálnak
#a kor kihagyásával a hatása ment a hibatagba, így a hibatag is
#korrelálni fog a magyarázó változóval, tehát sérül a szigorú exogenitás

#otthoni gyakorlás

###Többváltozós lineáris regresszió
lakas <- read.csv2("BP_Lakas.csv")
lakas <- lakas[lakas$Emelet>=0,]
lakas <- lakas[lakas$KinArMFt<130,]

#kétváltozós regresszió
alapmodell <- lm(KinArMFt~Terulet, data=lakas)
summary(alapmodell)

#új modell építése
#vegyük fel a szobaszámot, fürdőszobák számát, terasz területét
modell_uj <- lm(KinArMFt~Terulet+Szoba+Terasz+Furdoszoba, data=lakas)
summary(modell_uj)

#korrigált R-négyzet
summary(alapmodell)$adj.r.squared
summary(modell_uj)$adj.r.squared
#új modell a jobb

#Akaike
AIC(alapmodell)
AIC(modell_uj)
#új modell a jobb (itt minden különbség szignifikáns)

#Schwarz
BIC(alapmodell)
BIC(modell_uj)
#új modell a jobb

#ezt meg lehet nézni egyben is
install.packages("broom")
broom::glance(alapmodell)
broom::glance(modell_uj)

#Wald F próba - nested modellszelekció
#R: alapmodell
#UR: modell_uj
#q=3
#H0: B(szoba)=B(terasz)=B(furdoszoba)=0
#H1: legalább egy nem nulla (legalább egy szignifikáns)
anova(alapmodell, modell_uj)
#H0-t elvetjük, legalább az egyik változó felvehető a modellbe
R2UR <- summary(modell_uj)$r.squared
R2R <- summary(alapmodell)$r.squared
waldfproba <- (R2UR^2-R2R^2)/3/((1-R2UR^2)/(1402-4-1))
p_ertek <- pf(waldfproba, 3, 1402-4-1)
