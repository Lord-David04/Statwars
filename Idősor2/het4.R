setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2")

#SARIMA modell
#airpassengers adatot olvassuk be
data("AirPassengers")
ap <- AirPassengers
#alapból ts objektum
#1949-től 1961-ig vannak benne adatok, havi adat

#nézzük meg
plot(ap)
#ránézésre lineáris trend multiplikatív szezonalitással
dekomp_ap <- decompose(ap, type="multiplicative")
plot(dekomp_ap)
#maradék nem néz ki jól

t <- 1:144
model_trend <- lm(dekomp_ap$trend~t)
pred <- predict.lm(model_trend, newdata=data.frame(t))
#centráltnak nézett ki a mozgóátlag, rövidül az eleje, vége
plot(dekomp_ap$trend[7:138]~t[7:138], type="l")
lines(pred, col="red")
#biztos hogy nem trendstacioner, hanem bolyong a trend körül
#az ötlet jó volt, hogy lin+multi, egy baj van vele, hogy
#az idősor nem determinisztikus

acf(ap)
#tényleg nem stacioner

#differenciaképzés
apdiff <- diff(ap)
plot(apdiff)
#egyrészt benne van a szezonalitás, másrészt meg nő a varianciája
acf(apdiff)
#ott a periodikusság, pont egy évnél van a legnagyobb kilógás,
#tehát szezonális egységgyök lehet itt

#akkor kezdjünk a szezonális differenciával
ap12 <- diff(ap, 12)
#y(t)-y(t-12)
plot(ap12)
#mindent az előző év azonos időszakához viszonyítottunk, így
#eltűnt a szezonalitás (már nem látványos)
#viszont még mindig egységgyök a folyamat

#kell egy sima differencia is
ap12diff <- diff(ap12)
plot(ap12diff)
#ez így egészen korrekt
acf(ap12diff)
#1 késleltetés után letörik
pacf(ap12diff)
#1 késleltetés után letörik
#sima AR(1), sima MA(1), illetve ARMA(1,1) modellek lehetségesek