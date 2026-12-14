setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

data <- read.csv("ARMA.csv")

#v2 megnézzük
v2 <- ts(data$v2)
plot(v2)
#gyengén stacionernek tűnik
#ez jó nekünk, mert ekkor építhető rá modell

#megnézzük a korrelogramot
par(mfrow=c(2,1))
acf(v2, main="ACF")
pacf(v2, main="PACF")
dev.off()
#ACF oszcillálva lecseng, PACF pedig 1 késleltetés után letörik
#AR(1) modellel van dolgunk
#negatív paraméterű a folyamat, ezt az ACF-ből látjuk

#megépítjük a modellt
modell1 <- arima(v2, order=c(1,0,0))
modell1
library(lmtest)
coeftest(modell1)
#Maximum Likelihood a becslés, ezért van z-próba
#z-próbák vannak, egyértelműen szignifikáns a paraméter
#y(t)=1,75-0,668*y(t-1)+u(t)
#nekünk meg kell vizsgálni az u(t)-t
#a maradék legyen NWN
#fehérzaj: torzítatlan lesz a becslés, teljesül a szigorú exogenitás
#ezért jelezhetünk előre a modellel
bgtest(resid(modell1)~1, order=10)
#p-érték 18%
#H0: phi1=phi2=...=phi10=0 (10 késleltetésig fehérzajnak tekinthető)
#H0-t nem tudjuk elvetni, nincs autokorreláció 10 késleltetésig

#megnézzük a qqplotot
qqnorm(resid(modell1))
qqline(resid(modell1))
#ránázásre normálisnak tűnik
#széleken egy picit elhajlik, ez hajaz a t-eloszlásra
#ez is 0-ra szimmetrikus, együtt tudunk élni vele
#később bizonyos modellekben meg is engedjük a t-eloszlást
library(tseries)
jarque.bera.test(resid(modell1))
#H0: normális az eloszlás
#p-érték 37%, tehát a maradéktag NWN, így előrejelzésre alkalmas a modell

#Előrejelzések:
#statikus előrejelzés: csak valós adatokat használunk fel
#dinamikus: becsült adatokból jelzünk előre
#vegyes: amíg van valós adat, addig statikus, amikor elfogy átváltunk
#dinamikusba

#in-sample előrejelzés: mintán belül vizsgáljuk az illeszkedést
#out-of-sample előrejelzés: mintán kívül jelzünk előre

#In-sample előrejelzés:
install.packages("forecast")
library(forecast)
plot(v2, col="dodgerblue3")
lines(fitted(modell1), col="red")
#mutatók: MSE, RMSE, APE, MAPE, ezekkel lehet illeszkedést nézni

#Out-of-sample előrejelzés
elorejelzes <- predict(modell1, n.ahead=10)
ts.plot(v2, elorejelzes$pred, lty=c(1,3), col=c(5,2))
elorejelzes$pred
#az eredeti modellben itt az arima fv a várható értéket becsüli
#a konstans értékeként, tehát itt nem a delta értéket becsli,
#amit a levezetéseinkben használtunk, hanem alapól az AR(1) várható értéket
#az előrejelzés nagyon gyorsan konvergál a várható értékhez (1,75)
#ez azt is jelenti, hogy kizárólag rövid távú előrejelzésre használjuk
#ezeket a modelleket

#############v5 folyamat
v5 <- ts(data$v5)
plot(v5)
#gyengén stacioner
par(mfrow=c(2,1))
acf(v5, main="ACF")
pacf(v5, main="PACF")
dev.off()
#ACF 1 késleltetés után letörik - MA(1) lehet, PACF elég csúnya
#nehéz eldönteni, hogy lecseng vagy egyáltalán mit csinál
#nem tudunk mást, mint próbálkozni, szóval elmegyünk AR(3)-ig
#a Parszimónia elve, KISS elv és a józan eszünk alapján se megyünk
#ARMA(3,3) fölé, így most elmegyünk a falig az AR esetén
#Lehetséges modellek: AR(1), AR(2), AR(3), MA(1),
#ARMA(1,1), ARMA(2,1), ARMA(3,1)

#logikai alapon mindig a legnagyobb késleltetéssel kezdünk
#tehát most az AR(3)
#mert ha ez nem jó, akkor az AR(2) és AR(1) se jó, amelyekben
#kevesebb magyarázó változó van
ar3 <- arima(v5, order=c(3,0,0))
bgtest(resid(ar3)~1, order=10)
#1% alattia p-érték, így egyszerre 3 modellt is kidobunk
#AR(1-3) nem lehet

#MA(1)
#ha ez jó, akkor önmagában fehérzaj maradékot produkál
#tehát a vegyes modellek is jók, mert a plusz magyarázó
#változókkal nem tudom elrontani a maradékot
ma1 <- arima(v5, order=c(0,0,1))
bgtest(resid(ma1)~1, order=10)
#ez fehérzaj
jarque.bera.test(resid(ma1))
#tehát NWN, alkalmas előrejelzésre, ahogy a vegyes modellek is

arma11 <- arima(v5, order=c(1,0,1))
arma21 <- arima(v5, order=c(2,0,1))
arma31 <- arima(v5, order=c(3,0,1))

#a 4 modell közül valamilyen IC alapján kiválasztjuk azt, ami a legjobban
#illeszkedik
AIC(ma1, arma11, arma21, arma31)
#ma1 modellt javaosolja
BIC(ma1, arma11, arma21, arma31)
#ez is ma1-t javasolja

#így utólag okosak vagyunk, a PACF csúnyán, de lecsengett
ma1
#y(t)=3,02-0,678*u(t-1)+u(t), ahol u(t)~NWN