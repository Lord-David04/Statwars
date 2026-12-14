setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2")

#előző hét
BJ <- read.csv("BJ_6.csv")
BJ$diff <- c(NA, diff(BJ$Y))
library(tseries)
adf.test(BJ$diff[2:400])
#stacioner
acf(BJ$diff[2:400])
#ACF miatt nem tűnik stacionernek
#nem cseng le

#folytatás
#KPSS teszt
#H0: stacioner a folyamat
#H1: egységgyök
kpss.test(BJ$diff[2:400])
#10% feletti p-értékünk van, tehát nem tudjuk elvetni a nullhipotézist

#a teszteken átmegy a folyamat, az ACF nem cseng le,
#fogalmunk sincs milyen modell kell
#probléma: szezonalitás
#kiszűrjük a szezonális hatásokat
#itt szerencsénk van, mert időben állandónak tűnnek a szezonális kilengések
#tehát akár mi is tudjuk kezelni valamilyen szezonális modellel
#lehet szimplán dummy változókkal is
#ha nem vagyunk ilyen szerencsések, akkor vannak mindenféle szezonális
#kiigazító módszerek: X12 Arima/X13 Arima

#illetve: ha lehetőségünk van rá, akkor alapból szezonálisan kiigazított
#adatokkal dolgozzunk
#Amit még tanulunk: SARIMA modellek - szezonális ARIMA modellek

#Az ARMA előtt kezeljük a szezonális hatásokat
model1 <- lm(diff~dq1+dq2+dq3, data=BJ[2:400,])
summary(model1)
#okénak tűnik

#hogyan tudjuk megnézni, hogy kezeltük-e a problémát?
#kimentjük a maradéktagot, és azzal fogunk tovább dolgozni,
#ha megfelelőnek ítéljük
maradek <- resid(model1)
plot.ts(maradek)
#periodikusság eltűnt az idősorból
#ami maradt, az teljesen jónak tűnik, várható értéke és varianciája
#időfüggetlennek tűnik
adf.test(maradek)
#stacioner
kpss.test(maradek)
#stacioner

#Van egy stacioner idősorunk, nézzük meg, hogy kell-e ARMA modellezni
#a kérdés, hogy van-e autokorreláció
#megnézhetjük az ACF és PACF értékeit
#illetve tanultunk statisztikai teszteket is ezekre
#Ljung-Box teszt, Breusch-Godfrey teszt
library(lmtest)
bgtest(maradek~1, order=8)
#H0: 8 késleltetésig nincs autokorreláció
#H1: van autokorreláció
#p-érték szinte 0, tehát H0-t elvetjük, van autokorreláció

#ARMA modellek becslése
acf(maradek)
#9., 10. és 12., 13. kilóg, de nagyon messze van, nyilván nem hat a maira
#vannak benne csúnya szakaszok, de a realitásoktól nagyon messze,
#így maradjunk abban, hogy 1 késleltetés után letörik
#(nem felejtjük el, hogy az ACF 0 késleltetésből indul)
#tehát MA(1) lehet
pacf(maradek)
#10. környékén vannak csúnyaságok, ami nem reális, nem modellezhető
#ARMA modellel
#így 2 késleltetés után törik le, tehát maximum AR(2) lehet

#Lehetséges modellek: AR(1), AR(2), MA(1), ARMA(1,1), ARMA(2,1)

#AR(2)
ar2 <- arima(maradek, order=c(2,0,0))
bgtest(resid(ar2)~1, order=8)
#8 késleltetésig fehérzaj a maradék, használhatjuk

#AR(1)
ar1 <- arima(maradek, order=c(1,0,0))
bgtest(resid(ar1)~1, order=8)
#1,3% a p-érték, dobjuk ki, ezt nem tartjuk meg

#MA(1)
ma1 <- arima(maradek, order=c(0,0,1))
bgtest(resid(ma1)~1, order=8)
#60% a p-érték, teljesen jó
#innen nem kell nézni az autokorrelációt a vegyes modellekben
#mert az MA(1) önmagában megfelelő, ezt nem tudjuk elrontani azzal,
#ha az AR tagokat hozzárakjuk

arma11 <- arima(maradek, order=c(1,0,1))
arma21 <- arima(maradek, order=c(2,0,1))

#4 modell maradéktagja is fehérzajnak tekinthető
#legjobb illeszkedésűt kiválasztjuk AIC vagy BIC alapján
AIC(ar2, ma1, arma11, arma21)
#AR(2)-t mondja
BIC(ar2, ma1, arma11, arma21)
#AR(2) és MA(1) nagyon hasonló

#legyen AR(2) a végső modell

#írjuk fel az egyenletet
summary(model1)
ar2
#d_Y(t)=3,23-8,716*dq1-0,898*dq2-3,332*dq3+v(t), ahol
#v(t)=-0,001+0,526*v(t-1)-0,214*v(t-2)+u(t), ahol u(t)~WN

#van egy olyan modell, amit úgy hívnak, hogy ARIMAX
#az ARIMA modellbe felvehetünk exogén magyarázó változókat is
#tehát szezonális dummyk bekerülhetnek az arima modellbe, így
#egyben is megbecsülhető a folyamat

egyben <- arima(BJ$Y, order=c(2,1,0), xreg=BJ[,4:6])
#maga az Y elsőrendben integrált folyamat, tehát I(1)
#magyarul a függvényen belül is tudjuk kezelni az egységgyök problémát
#mert az I(1) folyamatok egy differenciaképzéssel stacionerré tehetők
#ARIMA(p,d,q)
egyben
#differenciaképzés esetén (függvényen belül), akkor az arima
#függvény nem becsül konstanst a modellbe

#mi meg szeretnénk konstanst a modellbe
#a forecast package Arima függvényét használjuk
library(forecast)
vegso_modell <- Arima(BJ$Y, order=c(2,1,0),
                      xreg=as.matrix(BJ[,4:6]), include.constant=T)
vegso_modell
#d_Y(t)=-0,07+0,526*d_Y(t-1)-0,214*d_Y(t-2)-5,483*dq1-3,142*dq2-3,236*dq3+u(t), ahol u(t)~WN

#BJ10
adat <- read.csv("BJ_10.csv")
plot.ts(adat$Y)
#biztos, hogy nem stacioner az idősor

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
#szorgalmi feladat 1 pontért: otthoni modellezés, előrejelzés 5 időszakra