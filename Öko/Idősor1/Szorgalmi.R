setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

#adat beolvasása
data <- read.csv("ARMA.csv")

#v6 folyamat
v6 <- ts(data$v6)
plot(v6)
#fix átlag körül ingadozik, nagyjából fix varianciával
#gyengén stacionernek tűnik ebből

#korrelogramot megnézzük
par(mfrow=c(2,1))
acf(v6, main="ACF")
pacf(v6, main="PACF")
dev.off()
#ACF 2 késleltetés után letörik - MA(2)-re utal
#PACF oszcillálva lecseng - MA folyamatra utal

#modellépítés
modell1 <- arima(v6, order=c(0,0,2))
modell1
library(lmtest)
coeftest(modell1)
#egyértelműen szignifikáns a paraméter

#a maradéknak NWN-nek kell lennie az előrejelzéshez
#először megnézzük, hogy fehérzaj-e
bgtest(resid(modell1)~1, order=10)
#p-érték 94%
#H0-t nem tudjuk elvetni, nincs autokorreláció 10 késleltetésig

#normalitást is ellenőrizzük qqplot segítségével
qqnorm(resid(modell1))
qqline(resid(modell1))
#normálisnak tűnik ránézésre, széleken tér el
#t-eloszlás jellegű
library(tseries)
jarque.bera.test(resid(modell1))
#H0: normális eloszlású
#p-érték 58%, H0-t nem tudjuk elvetni, teljesül a normalitás a maradéktagra
#maradéktag NWN, tehát alkalmas előrejelzésre

#In-sample előrejelzés
library(forecast)
plot(v6, col="dodgerblue3")
lines(fitted(modell1), col="red")
#nagy az átfedés, az előrejelzés (in-sample) mérsékli a szélsőséges kilengéseket
#ez logikus, mert normális eloszlást feltételezünk, de a valódi eloszlás
#inkább t-eloszlás (vastagfarkú)

#Out-of-sample előrejelzés
elorejelzes <- predict(modell1, n.ahead=10)
ts.plot(v6, elorejelzes$pred, lty=c(1,3), col=c(5,2))
elorejelzes$pred
#gyorsan konvergál az átlaghoz az előrejelzés