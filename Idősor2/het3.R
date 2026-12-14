setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2")

#kettő dolgot nézünk meg
#Rheinmetal
#EURUSD

install.packages("quantmod")
library(quantmod)

#euro
euro <- getSymbols("EURUSD=X", from="2020-01-01", to="2026-09-30",
                   auto.assign=FALSE)

fegyver <- getSymbols("RHM.DE", from="2020-01-01", to="2026-09-30",
                      auto.assign=FALSE)

#Kezdjünk az euroval
euro2 <- euro$`EURUSD=X.Close`
#nézzük meg
plot(euro2)
#ez biztos hogy nem stacioner
summary(euro2)
#1 az árfolyam: euro-dollár paritás
#nem igazán szerencsés, ha szakadások vannak az idősorban

#adatpótlást csinálhatunk, és a legkisebb kárt talán azzal okozzuk,
#ha lineárisan interpoláljuk az adatokat

#megkeressük, hogy hol hiányoznak az adatok
euro_na <- euro2[is.na(euro2)]
euro_na_datum <- index(euro_na)
euro2[euro_na_datum]

#lineáris interpoláció
euro2 <- na.approx(euro2)
summary(euro2)
euro2[euro_na_datum]

#ezzel lehet otthon játszani, modellezni otthon gyakorlásként

#Fegyvergyártó cég adatainak elemzése
rm <- fegyver$RHM.DE.Close

#nézzük meg
plot(rm)
#hát ez bizony nem stacioner
#exponenciális jellegű ugrások vannak az idősorban
#valahogy kezelni kell, mielőtt modellt építünk rá

#teszteljük a stacionaritást
#a) alap teszt
library(tseries)
adf.test(rm)
#H0: egységgyök
#p-érték 78%
#nem stacioner
tseries::kpss.test(rm)
#H0: stacioner
#1% alatti p-érték, tehát nem stacioner

#b) praktikus teszt
install.packages("aTSA")
library(aTSA)
aTSA::adf.test(rm)
#mind a három verzió esetén 1-hez közeli p-értékünk van
#egységgyök a folyamat
aTSA::kpss.test(rm)
#ez a teszt rossz
#rosszul írták meg a függvényt
#nem használjuk ezt a függvényt, szinte minden esetben
#10% feletti p-értéket ad

#plusz szorgalmi emailben: mi a rossz ebben a függvényben

#c) tudományos megoldás
install.packages("urca")
library(urca)
summary(ur.df(rm, type="trend", lags=10, selectlags="BIC"))
#teszt statisztika -1,59
#ADF teszt baloldali
#Alsó kritikus értéke van
#tau3 sorban ezeket találjuk 1-5-10%-os alfa mellett
#elfogadási tartományba esik a teszt értéke, tehát H0-t nem tudjuk elvetni
#-3,41 a határ, ennél nagyobb a teszt statisztika értéke

summary(ur.kpss(rm, type="tau"))
#jobboldali próba
#kritikus tartományba esik, H0-t elvetjük, nem stacioner

#Tegyük stacionerré az idősort
#azt egyértelműen kizárhatjuk, hogy ez az idősor TSP lenne
#nincs olyan determinisztikus trend a világon, ami erre ráillene
#Differencia stacioner

#vegyük a differenciáját az idősornak
d_rm <- diff(rm)
d_rm <- diff(rm)[-1]
plot(d_rm)
#ez nem jó megoldás
aTSA::adf.test(d_rm)
#nem ette meg az ADF, szerinte se stacioner
tseries::adf.test(d_rm)
#tseries-es szerint ez stacioner, dehát nem az

#nem működik a sima differenciázás
#az exponenciális jellegű ugrások azt okozzák, hogy nem lesz
#időfüggetlen a differencia esetén a variancia
#az exponenciális jelleget kezeljük a logaritmussal, majd vesszük
#a differenciát
plot(log(rm))
#kisimította a nagy ugrásokat
ld_rm <- diff(log(rm))[-1]
plot(ld_rm)
#ez sokkal kezelhetőbb, vannak kiugrások, outlierek, ezeket biztosan
#sokkok okozzák

#ez stacioner, most nem teszteljük

#nézzük meg az ACF és PACF ábrákat
acf(ld_rm)
#1 késleltetés után letörik (eltekintve 1-2 későbbi minimálisan
#kilógó értéktől) - MA(1)
pacf(ld_rm)
#1 késleltetés után letörik (eltekintve 1-2 későbbi minimálisan
#kilógó értéktől) - AR(1)
#Lehetséges: AR(1), MA(1), ARMA(1,1)
#összetettebb modellekhez érdemes az Arima függvényt használni
#a forecast package-ből
library(forecast)
#függvényen belül fogunk differenciálni
#létrehozzuk simán a logaritmust
l_rm <- log(rm)
ar1 <- Arima(l_rm, order=c(1,1,0), include.constant=TRUE)
ar1
#ld_Y(t)=0,0013 +0,1147*ld_Y(t-1)+u(t), ahol u(t)~WN
library(lmtest)
bgtest(resid(ar1)~1, order=10)
#30%-os p-érték, tehát 10 késleltetésig nincs autokorreláció
jarque.bera.test(resid(ar1))
qqnorm(resid(ar1))
qqline(resid(ar1))
#nem normális eloszlású
#inkább hajaz a t-eloszlásra
hist(resid(ar1), breaks=20)
#kicsit csúcsosnak tűnik
install.packages("psych")
psych::describe(resid(ar1))
#szimmetrikus, de extrém módon csúcsos a maradéktag
#de megtartjuk azért

ma1 <- Arima(l_rm, order=c(0,1,1), include.constant=TRUE)
ma1
#ld_Y(t)=0,0013+0,111*u(t-1)+u(t), ahol u(t)~WN
bgtest(resid(ma1)~1, order=10)
#ez is jó
jarque.bera.test(resid(ma1))
#ez se normális eloszlású

arma11 <- Arima(l_rm, order=c(1,1,1), include.constant=TRUE)
arma11
#ld_Y(t)=0.0013+0,1523*ld_Y(t-1)-0,0381*u(t-1)+u(t), ahol u(t)~WN
jarque.bera.test(resid(arma11))
#ez se normális eloszlású

#kiválasztjuk a 3 közül a legjobbat
AIC(ar1, ma1, arma11)
BIC(ar1, ma1, arma11)
#AR(1) a legjobb modell

#mit dobna a gép erre az idősorra?
gep <- auto.arima(l_rm, ic="bic", trace=T)
?auto.arima
#itt nem dobott akkora hülyeséget, de ha jönnek a problémák a
#maradékkal, akkor ágyúval lő a verébre, célzás nélkül

#csináljunk előrejelzést
#statikus-dinamikus
#statikus előrejelzés: csak valós adatokat használ
#dinamikus előrejelzés viszont becsült adatokból dolgozik
#ideális: amíg van valós, addig statikus, utána dinamikus

library(forecast)
elorejelzes <- forecast::forecast(ar1, h=10)
elorejelzes
#logaritmus előrejelzése, mert a függvényen belül
#vettük a differenciát
#a logdiffre futtatjuk az Arima függvényt, akkor a logdiffet jelzi előre

#visszaszámoljuk szintre (ilyen lesz zh-ban)
elorejelzes$x <- exp(elorejelzes$x)
elorejelzes$mean <- exp(elorejelzes$mean)
elorejelzes$lower <- exp(elorejelzes$lower)
elorejelzes$upper <- exp(elorejelzes$upper)
elorejelzes
#előrejelzések értékelése: hibaalapú mutatóval (MSE, RMSE, MAE, APE, MAPE)

T <- length(rm)
plot(elorejelzes, xlim=c(T-100, T+10), ylim=c(800, 1300))
#ez is mutatja, hogy 1-2 időszakra nézzzük meg csak az előrejelzést

#nézegettünk ilyen késleltetési operátorokat, illetve azokkal
#bizonyításokat a stacionaritásra
#feltétel az volt, hogy a késleltetési operátor gyökeinek
#abszolút értéke 1-nél nagyobb kell, hogy legyen
#y(t-1)=L*y(t), y(t-2)=L^2*y(t)
abs(polyroot(c(1,-ar1$model$phi)))
#stabilitási feltétel, sokszor ezekre, a késleltetési operátor
#gyökeire modulus értékekként hivatkoznak

#egyáltalán alkalmas-e az ARIMA modell az árfolyam modellezésére
#vagyis a loghozam modellezésére
#logdiff=loghozam
#Ln(Pt)-ln(P(t-1))=Ln(Pt/P(t-1))
#mikor nem alkalmas?
#ha heteroszkedasztikus a maradéktag, itt úgy hivatkozunk a problémára, hogy
#klasztereződik a volatilitás
#sokkok környezetében megnő a volatilitás, és viszonylag tartósan fenn is marad
#(10-20 nap)
plot(ld_rm)
#ARCH hatás vizsgálata(jövő heti anyag)
install.packages("FinTS")
library(FinTS)

ArchTest(ld_rm, lags=12)
#H0: nincs ARCH hatás
#p-érték szinte 0, H0-t elvetjük, van ARCH-hatás
#Ez azt jelenti, hogy az ARIMA várható érték egyenlete
#önmagában nem elégséges ahhoz, hogy modellezük az idősort
#mert a varianciában is gondok vannak, arra is kellene egy
#egyenlet, ez lesz az ARCH-GARCH modellezés