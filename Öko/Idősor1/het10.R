setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

#Box Jenkins modellezés alapjai
#BJ modellezés:
#1. lépés: vizsgáld meg, hogy stacioner-e a folyamat
#Ha igen, örülsz. Ha nem, akkor stacionerré kell tenni
#Alapszabály: kizárólag stacioner, stabil idősorokra építünk modelleket
#2. lépés: a stacioner folyamatra ARMA(p,q) modellt építesz
#3. lépés: kiválasztjuk a legjobb modellt, aminek a maradéktagja
#NWN folyamat
#4. lépés: előrejelzés

#fejtsük ki a stacionaritás vizsgálatát
#Alapvetően 3 lehetőség merül fel itt:
#a) stacioner a folyamat
#b) TSP: trendstacioner a folyamat - van benne valamilyen
#determinisztikus trend vagy akár szezonalitás, de ha ezt
#eltávolítjuk, akkor a maradék rész már stacioner lesz
#Építesz egy determinisztikus modellt, kimented a maradéktagot,
#ha az stacioner, akkor az eredeti folyamat trendstacioner
#itt elképzelhető, hogy a maradék részre még tudunk sztochasztikus
#ARMA modellt is illeszteni
#c) DSP: differenciastacioner folyamat
#semmilyen determinisztikus dolog nem segít, egységgyök a folyamat
#ekkor nekünk kell stabilizálni, ennek az eszköze a differenciaképzés
#Magyarul nem az egy főre jutó GDP-re építjük a modellt,
#hanem annak a változására
#d_y(t) - differenciázott idősor
#d_y(t)=y(t)-y(t-1)
#ide kapcsolódik az ARIMA modell közepe
#I(d) rész pontosan ezt hivatott leírni
#itt azt vizsgáljuk, hogy hányszor kell venni az idősor differenciáját,
#hogy stacioner folyamatot kapjunk
#I(0) - nulladrendben integrált a folyamat, tehát stacioner
#I(1) - elsőrendben integrált a folyamat, egyszer kell differenciázni
#az idősort, hogy stacionerré tegyük

#vizsgáljuk meg az idősort
adat <- read.csv("BJ_5.csv")

#nézzük meg az idősort
plot.ts(adat$Y)
#ez ránézésre nem stabil idősor
#a várható érték biztosan függ az időtől
#a varianciája meg így nem megállapítható, egyértelműen biztos nem
#lehet benn determinisztikus trend
#periodikus az adat, tehát van benne szezonhatás is

#zh: determinisztikus trend, dummy szezont tudni kell

#Ha építünk egy det modellt szezonális dummy változókkal,
#akkor meg kell vizsgálnunk a maradéktagot
#Ha a maradék stacioner, akkor az Y maga trendstacioner
#Ha a maradék nem stacioner, akkor ott megállunk, mert ebben az esetben
#nincs determinisztikus rész, az csak a látszat volt,
#szigorúan sztochasztikus a folyamat, és jön a differencia az eredeti
#idősorra
#ez alól a szezonális hatás lehet kivétel

#építsünk modellt - kvadratikus trend+szezon dummy
detmodell <- lm(Y~t+sq_t+dq1+dq2+dq3, data=adat)
summary(detmodell)
#minden durván szignifikáns
#eddig biztató a dolog
#nézzük meg
maradek <- resid(detmodell)
plot.ts(maradek)
#0 körül ingadozik: tartósan nem marad a várható értéke (0) alat vagy felett
#onnan vennénk észre, hogy probléma van a stacionaritással
#ha az idősor a 0 érték körül bolyongana
#az egységgyök folyamatra egy másik elnevezés a véletlen bolyongás
#(random walk)

#vizsgáljuk meg a stacionaritást teszt segítségével
#ADF - Augmented Dickey-Fuller teszt
#segédregresszión alapszik
#AR(k) struktúrára felírható, valamint kontrollváltozókat
#is fel tudunk venni, például lineáris trend, szezonális dummy
#H0: egységgyök a folyamat
#H1: stacioner/stabil a folyamat
#baloldali próba, az explozív folyamatokról nem tudunk mondani semmit,
#bár ezek elég ritkák
library(tseries)
adf.test(adat$Y)
#az eredeti idősor esetén 28% a p-érték, tehát nem stacioner a folyamat

#meggyúrtuk egy kicsit a determinisztikus tagokkal, megnézzük
#a tesztet maradékra is
#H0: egységgyök
#H1: trendstacioner az eredeti folyamat
adf.test(maradek)
#a maximális késleltetésből kiindulva végül a specifikáció a 7-es
#késleltetésre lett felírva
#ebben az esetben a p-érték 1% alatti, tehát H0-t elvetjük
#a maradék maga stacioner, az eredeti folyamat trendstacioner

#DE, nem jelenti azt, hogy a maradék részben nincs még információ
#elképzelhető, hogy erre még tudunk ARMA modellt illeszteni
library(lmtest)
bgtest(maradek~1, order=8)
#negyedéves adat hosszú idősor (40 megfigyelés: 10 év felett) - 8 késleltetés
#H0-t el kell vetni, tehát maradt autokorreláció

#ellenőrzés a stacionaritásra
acf(adat$Y)
#ez mutatja erősen, hogy gond van, nem cseng le
#még a szezonhatás is durván kijön az ACF alapján, minden 4.
#érték kiugró

#nézzük meg a maradékra a korrelogramot
acf(maradek)
#1-2 kósza kilógó érték van, de abban maradunk, hogy 1 késleltetés után
#letörik - MA(1) modellt jelez
pacf(maradek)
#2 késleltetés után letörik, tehát maximum AR(2) folyamatot jelez

#Lehetséges modellek: AR(1), AR(2), MA(1), ARMA(1,1), ARMA(2,1)
ar2 <- arima(maradek, order=c(2,0,0))
ar2
bgtest(resid(ar2)~1, order=8)
#8 késleltetésig nincs autokorreláció, tehát WN a maradék
ar1 <- arima(maradek, order=c(1,0,0))
bgtest(resid(ar1)~1, order=8)
#ez nem jó, kiesett
ma1 <- arima(maradek, order=c(0,0,1))
bgtest(resid(ma1)~1, order=8)
#ez viszont jó, marad
#és így a vegyes modellek is jók
arma11 <- arima(maradek, order=c(1,0,1))
arma21 <- arima(maradek, order=c(2,0,1))

#megnézzük a normalitást is
lapply(list(resid(ar2), resid(ma1), resid(arma11), resid(arma21)), jarque.bera.test)
#az összes modell maradéktagja normális eloszlásúnak tekinthető
#zh-ban célszerűbb egybe így

#kiválasztjuk a legjobban illeszkedő modellt
AIC(ar2, ma1, arma11, arma21)
BIC(ar2, ma1, arma11, arma21)
#AIC szerint AR(2), BIC szerint AR(2) vagy MA(1)

#legyen most AR(2)
round(coef(detmodell),4)
#y(t)=8,338+0,055*t-0,0001*t^2-5,367*dq1-2,949*dq2-3,233*dq3+v(t)
#v: nű
#ahol v(t)=0,0005+0,515*v(t-1)-0,224*v(t-2)+u(t), ahol u(t)~NWN
ar2

#no de, ezt kétlépésben becsültük meg, viszont lehetőség van arra is, hogy
#megbecsüljük egyben a modellt
#fogjuk az ARMA modellt, majd a determinisztikus tagokat belerakjuk az ARMA
#függvénybe exogén változókként
#ez lesz az ARMAX modell

#ARIMAX modell
modell_egyben <- arima(adat$Y, order=c(2,0,0),
                       xreg=adat[,c("t","sq_t","dq1","dq2","dq3")])
modell_egyben
#Y(t)=8,34+0,054*t-0,0001*t^2-5,368*dq1-2,947*dq2-3,231*dq3+0,515*y(t-1)-0,224*y(t-2)+u(t)
#ahol u(t)~NWN