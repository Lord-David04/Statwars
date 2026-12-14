setwd("C:/Users/csiko/Egyetem/5. félév/Panel")

paneladat <- read.csv("wagepan.csv")

length(unique(paneladat$id)) #545 munkavállaló = N
unique(paneladat$year) #T = 8 db év

#N*T
8*545 == nrow(paneladat) #igaz --> kiegyensúlyozott panel(adat)

#Y = lwage (órabér logaritmusa)
#X = {rassz(black, hisp), tapasztalat(exper), munkaóra(hours),
#        házas-e(married), oktatásév(educ), szakszervezet(union)}

#Lin. Regressziós modell:
#Y = B0 + XB + e

#Y --> N*T x 1 mátrix (oszlopvektor)
#X --> N*T x 7 mátrix

#B0 --> skalár
#B --> 7 x 1 vektor
#e --> N*T x 1 vektor

#egy sorra "lebontva"
#Y_it = B0 + X_it*B + e_it

#X_it --> 1 x 7 mátrix (7 dim sorvektor)
#Y_it és e_it skalárok

#B-k becslése: OLS --> pooled (ömlesztett) OLS
#össze ömlesztem a keresztmetszeti és idősoros adatot

pooled_ols <- lm(lwage~black+hisp+exper+hours+married+educ+union,
                 data=paneladat)
summary(pooled_ols)
#F próbához tartozó p-érték kicsi, van olyan változó, aminek nem 0 a bétája
#eh-k értelmezése
exp(pooled_ols$coefficients)
(exp(pooled_ols$coefficients)-1)*100
#ezek a százalékos változások

#OLS modellfeltételek mellett érvényesek
#modellfeltételek teljesülnek --> Best Linear Unbiased Estimator (BLUE) lesz az OLS
#Unbiased: a hiba véletlenszerű, nem szisztematikus
#Best: véletlenszerű hiba átlagos nagysága (standard hiba) a lehető legkisebb,
#azaz a becslés hatásos

#Unbiased:
#1) Exogenitás (e_it hibatag nem függhet a magyarázó változóktól)
#2) Helyes modellspecifikáció (minden releváns magyarázó változó a modellben van
#                              jó függvényformával)
#3) nagy elemszám --> elemszám >= 5* becsült paraméterek (B-k) száma

#Best:
#4) homoszkedaszticitás (a hibaingadozás nagysága (e_it hibatag szórása) nem függ semmitől)
#5) multikollinearitás hiánya (magyarázó változók erősen korrelálnak)
#6) autokorrelálatlanság (e_it hibatag nem korrelálhat "korábbi önmagával")

#panel adatstruktúra miatt ezek nagy valséggel nem igazak

#van "időhatás" --> változóknak van időbeli trendje és/vagy autokorrelációja
#--> kinyírja 6)-ot és 4)-et is
#van "egyedhatás" --> a megfigyeléseknek van időben állandó tulajdonsága, ami
#nem szerepel a modellben --> kinyírja 4)-et és 1)-et is kivonja a forgalomból

#vizualizációk fixhatásokra (idő + egyedhatások egyben)

#egyedhatás --> két egyedben az Y minden t-ben ugyanúgy különbözik
library(ggplot2)

#id = 126 vs 7784 lwage
ggplot(data=paneladat[paneladat$id %in% c(126,7784),],
       aes(x=year, y=lwage, fill=as.factor(id)))+
  geom_bar(stat="identity", position="dodge")

#időhatás

#v1 --> időbeli trend

ggplot(paneladat, aes(x=as.factor(year), y=lwage, fill=as.factor(year))) + geom_boxplot()
#a vizsgált időszakban nőttek a bérek

#v2 --> strukturális törés: egy X kapcsolata Y-nal megváltozik időben

ggplot(paneladat, aes(x=hours, y=lwage, color=as.factor(year)))+
  geom_point()+geom_smooth(method=lm)

#Difference in Differences becslés