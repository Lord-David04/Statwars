setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

#AR(1) folyamat
#y(t)=delta+phi*y(t-1)+u(t), elvárjuk, hogy u(t)~NWN

phi <- 0.71

#ARIMA(p,d,q)
#AR(p), I(d), MA(q)
#a d=0, ha stacioner a folyamat, nulladrendben integrált a folyamat
#ekkor ARMA(p,q) folyamatról beszélünk, és megjegyezzük, hogy ARMA
#folyamat kizárólag stacioner folyamatokra illeszthető
#generálunk egy AR(1) folyamatot
set.seed(123)
AR1 <- arima.sim(list(ar=phi), n=500)
#egyből ts objektum lesz, nem kell alakítani
plot(AR1)
#0 körül ingadozik, állandó, időfüggetlen a várható érték
#konstans sávban szóródnak a megfigyelések, tehát
#a variacia is időfüggetlen
#ez alapján feltételezzük, hogy gyengén stacioner

#fehérzaj-e a folyamat?
#kizárólag elsőrendű autokorreláció tesztelése: Durbin-Watson
#magasabb rendű: Ljung-Box és Breusch-Godfrey
#Ljung-Boxot inkább ne használjuk
#D-W H0: 2 környezetében nincs elsőrendű autokorreláció
#0 és 4 közé esik
library(lmtest)
bgtest(AR1~1, order=10)
#H0: 10 késleltetésig nincs autokorreláció
#H1: van
#p-érték szinte 0, tehát van autokorreláció

#van egy stacioner folyamat, ami nem fehérzaj
#jelentés: van információ a folyamatban, amit meg tudunk magyarázni
#tehát építünk ARMA modelleket
#maradéktag normális eloszlású: szimmetrikusan hibázik

#megnézzük a korrelogramot
library(lmtest)
?dwtest