setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

phi <- 0.71

#ARIMA(p,d,q)
#részek: AR(p), I(d), MA(q)
#AR: y késleltetett értékei kerülnek be magyarázó változóként
#MA: u késleltetett értékei kerülnek be magyarázó változóként
#I: integráltság foka, d: hányszor kell differenciálni az idősort, hogy
#stacioner folyamatot kapjunk
#I(0) folyamat: nulladrendben integrált
#nem kell differenciálni, mert eleve stacioner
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
#maradéktagra legyen futtatva, ne a modellre
#H0: 10 késleltetésig nincs autokorreláció
#H1: van
#p-érték szinte 0, tehát van autokorreláció

#van egy stacioner folyamat, ami nem fehérzaj
#jelentés: van információ a folyamatban, amit meg tudunk magyarázni
#tehát építünk ARMA modelleket
#maradéktag normális eloszlású: szimmetrikusan hibázik

#megnézzük a korrelogramot

#folytatjuk az előzőt

#Autokorreláció függvény (ACF)
acf(AR1, main="ACF")
#0-ás késleltetéssel indul, ezt ne vegyük figyelembe
#úgy tűnik, hogy szépen fokozatosan lecseng, pár késleltetés után
#nullának tekinthető
#Parciális autokorreláció függvény
#adott 2 időpontot veszi figyelembe, összes többi hatását kiszűri
pacf(AR1, main="PACF")
#ez 1-től indul szerencsére
#95%-os konfidenciaintervallum a 0 értéken: 20-ból 1 véletlenszerűen kilóghat
#az intervallumból
#1 késleltetés után letörik
#pozitív paraméterű stacioner AR(1) folyamatra utal
#ez a tankönyvi definíciója a folyamatnak

#első ARIMA modellünk
modell1 <- arima(AR1, order=c(1,0,0))
#order: késleltetés rendje, itt határozzuk meg a modellspecifikációt
summary(modell1)
#ide nem summary kell
modell1
#y(t)=0,061+0,646*y(t-1)+u(t)
#3 szigma intervallumot nézünk, az is nagyon messze lesz a 0-tól
#leosztjuk a becsült phí értéket a standard hibával, ez nagyon magas érték
library(lmtest)
coeftest(modell1)
#19 a próbafüggvény értéke, szinte 0 a p-érték
#modell Maximum Likelihood-dal lett becsülve
#abszolút hatásos, nem tudunk olyan becslőfüggvényt létrehozni, ami kisebb
#varianciával becsülne
#z-próbával tesztel, ez is utal arra, hogy a becslőfüggvény nem OLS lesz,
#hanem ML
#szignifikáns az AR paraméter (phí)
#alkalmas-e a modell előrejelzésre?
#A maradéktag legyen normális eloszlású fehérzaj
#u(t)~NWN
bgtest(resid(modell1)~1, order=10)
#maradéktagot teszteljük, nem a modellt
#pénzügyi idősoroknál általában 10 késleltetést használunk
#H0: 10 késleltetésig nincs autokorreláció
#97% a p-érték, H0-t nem tudjuk elvetni
#10 késleltetésig fehérzaj folyamatnak tekinthető

#vizsgáljuk meg a normalitást
#qqplot
#kvantilis-kvantilis ábra
#megvizsgáljuk, hogy a maradék eloszlása hogyan illik a normális eloszlás
#elméleti értékeire
qqnorm(resid(modell1))
qqline(resid(modell1))
#a maradék ábrája szépen rásimul az elméleti egyenesre

#Jarque-Bera
install.packages("tseries")
library(tseries)
jarque.bera.test(resid(modell1))
#H0: normális eloszlás
#p-érték 67%, tehát H0-t nem tudjuk elvetni
#így a maradéktag normális eloszlású fehérzaj folyamat
#előrejelzésre alkalmas az idősor