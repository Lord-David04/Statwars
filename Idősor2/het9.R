setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2")

#VAR előző
sved <- read.csv("Sweden_data.csv")
sved_ts <- ts(sved, start=c(1969), frequency=1)
plot.ts(sved_ts[,2:3])
diff_sved <- diff(sved_ts[,2:3], lag=1, diff=1)
plot.ts(diff_sved)
library(vars)
szelekcio <- VARselect(diff_sved)
szelekcio

#VAR folytatás
varmodell <- VAR(diff_sved, p=1, type="const")
#VAR modelleket szezonálisan szűrt vagy kiigazított idősorokra rakjuk rá
#eredményváltozóból ki lehet szűrni dummyval, de magyarázó változókban
#benne marad a szezonális hatás

#késleltetési struktúrák megválasztása:
#havi munkanélküliség és infláció
#szezonálisan elfelejtettük szűrni
#ekkor a szezonalitás miatt 12-13-as késleltetés lesz reális
#mi a probléma?
#két endogén változó van, mennyi paraméter lesz endogén egyenletenként?
#egyenletenként 25 paraméter (2*12+konstans)
#sajnos ez még nem minden
#a késleltetési struktúra miatt még pluszban 12 időszakkal rövidül
#az idősor is, oda nem tudunk becsülni
#paraméterszám+veszteség=37 időszak, ekkor vagyunk nullán
#legalább 11-12 évnyi havi adat kell, hogy az elégséges szintet elérjük
#itt tényleg törekszünk a takarékos modellekre
#összefoglaló var tanulmányból kell ábra (de a tanulmányban sok a hiba)
#együttes autokorrelációs fv
#stabilitás: karakterisztikus polinommal
#lütkepohl+kirchgässner

summary(varmodell)
#mintaelemszám csak 45 (késleltetés és differencia miatt 2 időszakot elbuktunk)

#Modell output értelmezése:
#Roots of the characteristic polynomial - stabilitási feltétel
#karakterisztikus polinom gyökeit vizsgáljuk, egységkörön belül kell
#lennie az összes gyöknek, hogy megfeleljünk a stabilitási feltételnek
#egységgyök problémát szeretnénk elkerülni az instabilitás, meg a
#hamis regresszió miatt
#0.95 fölött már húzzuk a szemöldökünket

#előrejelezhetőségi feltételek vizsgálata
#a maradéknak külön-külön és együtt is fehérzajnak kell lennie
modell_res <- as.data.frame(resid(varmodell))
library(lmtest)
lapply(modell_res, function(x){bgtest(x~1, order=5)})
#5 késleltetésig nincs autokorreláció egyikben sem
#egyes késleltetési struktúrával sem hibáztunk akkor, mert
#a maradéktagok fehérzajok 5 késleltetésig

#együttes teszt a reziduális autokorrelációra
#Portmanteau
portmanteau <- serial.test(varmodell, lags.pt=5, type="PT.asymptotic")
#50-től lesz nagyminta, ez már lehet az
portmanteau
#7% a p-érték, alfa=5% mellett nincs autokorreláció

#tehát összességében stabil a modell, bár a normalitást nem néztük meg
#de lehet használni előrejelzésre

#illetve akkor nyilván az eredményeit is tudjuk értelmezni, plusz
#a hasznos adalékokat is meg tudjuk nézni

#Egyenletek vizsgálata
#a munkanélküliség csak önmagát magyarázza
#az infláció esetén 10%-on szignifikáns tényező
#a munkanélküliség és az infláció késleltetett értéke is

#És ha már a szignifikáns változók felmerültek, akkor a VAR struktúra
#lehetőséget biztosít az úgynevezett Granger okság tesztelésére
#Granger okság: az egyik változó késleltetett értékei szignifikánsan
#magyarázzák a másik változó szintben mért értékét (t-beli értéket)
#H0: B(x(t-1))=B(x(t-2))=...=B(x(t-p))=0
#H1: legalább az egyik nem 0 (Granger okság)
#csak nevében okság
#Wald F teszt
#itt speciális eset van, mert 1 késleltetést tesztelünk
#tehát az F=t^2, és a p-értékek megegyeznek (levezetés cheat sheetre)
#2 változós VAR modellben lehet használni a causality függvényt
granger1 <- causality(varmodell, cause="Unemploymentrate")
granger1$Granger
#10%-on a munkanélküliség Granger okozza az inflációt

#IVF: impulzusválasz-függvény
#sokkolni fogjuk az egyik változót, és megnézzük, hogy ez a sokk
#hogyan cseng le az adott változóban, illetve a többi endogén változóban
#Cholesky dekompozíción alapszik, sokkot nézünk, így a hibatagból indulunk ki
#ez az egész sorrendfüggő lesz, magyarul függ attól, hogy milyen sorrendben
#lépnek be a változók a modellbe (melyik változó hanyadik oszlopban van)

#sokkoljuk meg a munkanélküliséget
ivf1 <- irf(varmodell, impulse = "Unemploymentrate", n.ahead = 10,
            boot = TRUE, ci = 0.95)
ivf1
plot(ivf1)
#negatívan hat, de nem szignifikáns (nem csengenek le a hatások -> ergodicitás miatt)
#az infláció esetén a hatás negatív, de a 95%-os bootstrap intervallum
#miatt látjuk, hogy nem szignifikáns
#az IVF stabil modell esetén gyorsan lecseng, 4-5 időszak után
#legalább az intervallum tartalmazza a 0-át
#ha nem, akkor kérdéses a stabilitás

#FEVD: Előrejelzési hiba variancia dekompozíció
#egyik változó ismerete mennyivel csökkenti a hibavarianciát
#magyarázó erő jellegű vizsgálat, relatív hibacsökkenés
#szintén sorrendfüggő
vardekomp <- fevd(varmodell, n.ahead = 10)
vardekomp



#####Canada makro adat (Többváltozós VAR modellezés)
data("Canada")
plot.ts(Canada)
?Canada
#termelékenység, foglalkoztatás, munkanélküliség és 
#reálbér adatok negyedéves bontásban

#nem stacionerek

#furcsa megoldást alkalmazunk, vesszük az idősorok
#4-es differenciáját
#d_y(t)=y(t)-y(t-4)
#emiatt elbukunk 4 megfigyelést, viszont minden adat
#az előző év azonos időszakához lesz viszonyítva
diff_canada <- as.data.frame(lapply(Canada, diff, lag=4))
library(tseries)
lapply(diff_canada, adf.test)
plot.ts(diff_canada)
#jók lesznek

#Késleltetési struktúra
var_lag <- VARselect(diff_canada)
var_lag$selection
#negyedéves adat van
#4-es késleltetést választjuk

var_canada <- VAR(diff_canada, p=4, type="const")
summary(var_canada)
roots(var_canada)

#megnézzük a maradéktagot
var_maradek <- as.data.frame(resid(var_canada))

#BG teszt
lapply(var_maradek, function(x)bgtest(x~1, order =8 ))
#nem igazán jók
#Portmanteau se jó
#stabil a modell, de előrejelzésre nem alkalmas

#Gyakorlati haszon miatt megnézünk 1-2 dolgot
#A foglalkoztatás Granger oka-e a munkanélküliségnek?
#itt a causality függvény nem működik
#Wald F tesztet nézünk általános módon
install.packages("aod")
library(aod)
wald.test(b=coef(var_canada$varresult$U),
          Sigma=vcov(var_canada$varresult$U),
          Terms = c(1,5,9,13))
#H0: a foglalkoztatás Granger értelemben nem okozza a munkanélküliséget
#p-érték 1% alatt van, tehát H0-t elvetjük, 
#a foglalkoztatás Granger értelemben okozza a munkanélküliséget

#Megnézzük a sorrendfüggőséget a változók között
#csinálunk egy új dataframe-t, megcseréljük a változók sorrendjét
order_diff_canada <- as.data.frame(cbind(diff_canada[,3:4],diff_canada[,1:2]))
order_var_canada <- VAR(order_diff_canada, p=4, type="const")                                   

#nézzük meg, hogy mi függ a változók sorrendjétől
plot(irf(var_canada, impulse="e", n.ahead = 10))
plot(irf(order_var_canada, impulse="e", n.ahead = 10))
#megváltoztattuk a változók sorrendjét, és ugyanarra a sokkra
#eltérő hatásokat kaptunk az ivf-ek esetén
#Régen: meghatároztunk egy exogenitási sorrendet, a leginkább
#exogén változót rakták az első helyre, ezt éri legnagyobb valószínű-
#séggel valamilyen sokk (exogén)
plot(irf(var_canada, impulse="e", n.ahead = 10, ortho = FALSE))
plot(irf(order_var_canada, impulse="e", n.ahead = 10, ortho = FALSE))

#FEVD is le lehet így kérni
install.packages("frequencyConnectedness")
library(frequencyConnectedness)
fevd_can1 <- genFEVD(var_canada, n.ahead=10)
fevd_can2 <- genFEVD(order_var_canada, n.ahead=10)
#matematika megértéséhez szükséges a Cholesky-dekompozíció ismerete