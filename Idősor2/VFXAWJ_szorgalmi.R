setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2")

adat <- read.csv("BJ_10.csv")
plot.ts(adat$Y)
#biztos, hogy nem stacioner az idősor

library(tseries)
adf.test(adat$Y)
#egységgyök
kpss.test(adat$Y)
#egységgyök
#a két tesztet érdemes együtt használni, mert ellenkező hipotézispárt
#alkalmazunk - elsőfajú és másodfajú hiba kontroll

adat$diff <- c(NA, diff(adat$Y))
plot.ts(adat$diff)
#ez így nagyon nem néz ki jól
#nem állandó a varianciája
adf.test(adat$diff[2:400])
#szerinte stacioner
kpss.test(adat$diff[2:400])
#ez is elhiszi
#de szerencsére sokat látott, szakértő szemünkkel mi észrevettük, hogy ez
#nincs jól, mert nagyon nem stacioner a varianciája miatt
#ez abból fakad, hogy ilyen geometriai jellegű a folyamat, exponenciálisan
#növekvő szakaszok vannak benne
#tehát először az exponenciális jelleget kell kezelni, majd utána az egységgyököt
#magát
#ez lesz a logdifferencia képzés
adat$logdiff <- c(NA, diff(log(adat$Y)))
plot.ts(adat$logdiff)
#ez így már szép, lehet használni

#itt kezdődik a szorgalmi
#megnézzük a stacionaritást
adf.test(adat$logdiff[2:400])
#azt mondja, hogy stacioner
kpss.test(adat$logdiff[2:400])
#ez is

#autokorreláció tesztelése
library(lmtest)
bgtest(adat$logdiff[2:400]~1, order=8)
#p-érték szinte 0, tehát 8 késleltetésig van autokorreláció
#azaz van információ a folyamatban, amit meg tudunk magyarázni
#tehát ARMA modelleket építünk

acf(adat$logdiff[2:400])
#az acf 1 késleltetés után letörik
#MA(1) lehet
pacf(adat$logdiff[2:400])
#a pacf is letörik 1 késleltetés után
#AR(1) lehet

#lehetséges modellek: AR(1), MA(1), ARMA(1,1)

#AR(1)
ar1 <- arima(adat$logdiff[2:400], order=c(1,0,0))
bgtest(resid(ar1)~1, order=8)
#34,74% a p-érték, itt nincs autokorreláció 8 késleltetésig

#MA(1)
ma1 <- arima(adat$logdiff[2:400], order=c(0,0,1))
bgtest(resid(ma1)~1, order=8)
#80,98% a p-érték, itt is WN a maradék

#ARMA(1,1)
arma11 <- arima(adat$logdiff[2:400], order=c(1,0,1))
bgtest(resid(arma11)~1, order=8)
#92,78% a p-érték, itt sincs autokorreláció 8 kéleltetésig

#normalitást megnézzük
lapply(list(resid(ar1), resid(ma1), resid(arma11)), jarque.bera.test)
#10% körüliek a p-értékek, a maradéktag mindenhol NWN
#azaz mindegyik alkalmas előrejelzésre

#kiválasztjuk a legjobban illeszkedő modellt az információs kritériumok segítségével
AIC(ar1, ma1, arma11)
BIC(ar1, ma1, arma11)
#MA(1)-et mondja mindkettő, ez lesz a végső modell
ma1

#egyenlet
#Y(t)=0,001+0,286*u(t-1)+u(t), ahol u(t)~NWN

#előrejelzés 5 időszakra
elorejelzes <- predict(ma1, n.ahead=5)
adat_ts <- ts(adat$logdiff, start=c(2000, 1), frequency=4)
ts.plot(ts(adat$logdiff[2:400]), elorejelzes$pred, lty=c(1,3), col=c(5,2))
elorejelzes$pred
ma1$coef[2]
#a 2. időszaktól kezdve az átlagot kapjuk
#az MA(1) modell esetében ez teljesen logikus
#csak az 1. előrejelzett időszakra kapunk más eredményt

#előrejelzés az eredeti idősorra
library(forecast)
adat_ts <- ts(adat$Y, frequency=4, start=c(1900, 1))
modell_auto <- Arima(adat_ts, order=c(0,1,1), include.drift=TRUE, lambda=0)
#5 időszakos előrejelzés
elorejelzes_eredeti <- forecast(modell_auto, h=5)
print(elorejelzes_eredeti)
#itt a pontbecslés mellett konfidenciaintervallumot is kapunk az előrejelzésre
#ábra
plot(elorejelzes_eredeti, main="ARIMA(0,1,1) Előrejelzés az eredeti adatokon", 
     ylab="Eredeti érték", xlab="Év")