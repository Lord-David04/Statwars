setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2")

#SARIMA folyt
data("AirPassengers")
ap <- AirPassengers
ap12 <- diff(ap, 12)
ap12diff <- diff(ap12)
#sima AR(1), sima MA(1), illetve ARMA(1,1) modellek lehetségesek

#Szorgalmi feladat: 2 pontos feladat: 1 pontért írjatok egy legalább
#féloldalas összefoglalót a HEGY-tesztről
#másik 1 pontért erre a feladatra rakjátok rá R-ben a tesztet
#az eredeti idősorra és az általunk stacionernek tartottra

#AR(1) modell
#SARIMA(1,1,0)(0,1,0)'12
modell1 <- arima(ap, order=c(1,1,0), seasonal=list(order=c(0,1,0), period=12))
modell1
#maradéktagot vizsgálni kell
library(lmtest)
bgtest(resid(modell1)~1, order=13)
#periódusok száma+1 a késleltetés
#nincs autokorreláció 13 késleltetésig

#MA(1) modell
#SARIMA(0,1,1)(0,1,0)'12
modell2 <- arima(ap, order=c(0,1,1), seasonal=list(order=c(0,1,0), period=12))
modell2
bgtest(resid(modell2)~1, order=13)
#nincs autokorreláció 13 késleltetésig
#ARMA(1,1) maradéktagja is fehérzaj
#SARIMA(1,1,1)(0,1,0)'12
modell3 <- arima(ap, order=c(1,1,1), seasonal=list(order=c(0,1,0), period=12))
modell3
bgtest(resid(modell3)~1, order=13)

#semmi különbség nincs innen a modellválasztásban
AIC(modell1, modell2, modell3)
BIC(modell1, modell2, modell3)
#AR(1), MA(1) nagyon közel vannak
#AR(1)-et választjuk, könnyebb interpretálni

#auto arima
library(forecast)
gep <- auto.arima(ap, ic='bic', trace=T)
gep


#ARCH-GARCH
#nem kellenek a tulajdonságok zh-ra, csak a modell felírása