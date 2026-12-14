setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2")

#VAR: rövid távú igazodások
#VECM: hosszú távú pályához való igazodás

deviza <- read.csv("deviza.csv")
deviza <- ts(deviza[,2:3], start=c(1990,01,01), frequency=365)
plot.ts(deviza)
#német márka és osztrák schilling
#egyértelmű együttmozgás van a két idősor között
#gyakorlatban az egyik jegybank másolta a másikat

#egyértelműen nem stacionerek

#mi történik akkor, ha regresszáljuk a két idősort?
#a) semmi
#b) hamis regresszió
#c) kointegráltak

#Engle-Granger kointegrációs teszt
#ezt két változóra lehet megnézni
#1-2. stacionaritás vizsgálata
#fontos, hogy azonos rendben integrált idősoraink legyenek
#csak így vizsgálhatjuk a jelenséget
#stacionerre vizsgálni nincs értelme
#3. kointegráló regresszió felírása, amivel megképezzük
#a két változó közötti lineáris kombinációt
#utolsó lépésben megnézzük, hogy a két változó lineáris kombinációja
#stacioner folyamatot eredményez-e
#ha igen, akkor a két változó kointegrált
#ha nem, akkor hamis regresszióról beszélünk

#1-2. lépés szemre nem stacionerek, de egyébként
#a differenciájuk igen, tehát mind a kettő folyamat I(1)
#lineáris kombináció regresszióval
ols_model <- lm(ATS~DEM, data=deviza)
summary(ols_model)
#Béta1: 0,142 és erősen szignifikáns
#empirikus átváltás vagy árfolyam a két pénznem között

#hogy viselkedik a hibatag?
plot.ts(resid(ols_model))
library(tseries)
adf.test(resid(ols_model))
kpss.test(resid(ols_model))
#az ábra alapján a közepe nem olyan biztató,
#de mind a kettő teszt azt mondja, hogy stacioner

#Ennek örülünk?
#van két elsőrendben integrált folyamat, amelyek
#lineáris kombinációja stacioner folyamatot eredményezett,
#tehát a két folyamat kointegrált

#Johansen pdf kell zh-ra
#Johansen becslési logika
#mire alapszanak és hogy működnek a tesztek tudni kell
#konkrét teszt képletet nem

library(urca)
johansen_teszt <- ca.jo(deviza, type="trace")
summary(johansen_teszt)
#r=0-tól indulunk
#jobboldali a próba
#H0: r=0
#H1: r>0
#próbafüggvény értéke 706.12
#erősen kritikus tartomány
#H0-t elvetjük
#H0: r<=1
#H0T: r=1
#H1: r>1
#0.18 a teszt statisztika
#elfogadási tartomány (nem tudjuk elvetni H0-t)
#-0.142 a gamma 1 (kointegráló vektor)
#ez kettőnél több változóra nem igaz
#azoknál nem kapjuk vissza a kointegráló vektort
#több változó esetén ott állunk meg, ahol először
#nem tudjuk elvetni a nullhipotézist
#konklúzió: ez is azt mondja, hogy 1 kointegráló vektorunk van

#mivel itt létezik egy kointegráló vektor, így a VAR modell
#nem elégséges
#mert nem csak rövid távú együttmozgás van a változók között
#hanem hosszú távú igazodás is
#a VAR struktúrát kiegészítjük error correction változókkal
#ugyanúgy differenciákra felírjuk a modellt, csak bevesszük
#ezeket a változókat is
#akkor kell egy rövid távú késleltetési struktúra
devizadiff <- diff(deviza, differences=1, lag=1)
plot.ts(devizadiff)
library(vars)
VARselect(devizadiff)
#mind 10-es késleltetést mond, tehát mi lefuttatjuk 1-es késleltetéssel
#valószínűleg van benne egy kis ARCH hatás is
install.packages("tsDyn")
library(tsDyn)
vecmodell <- VECM(deviza, lag=1, r=1, include = "const", estim = "ML")
summary(vecmodell)
#error correction: kointegráló regresszió maradéktagja
#szorgalmi
#differenciára van felírva a modell, nekünk kell késleltetni
#EC írja le a hibakorrekciót, hosszú távú ingazodást a két idősor között
#csak az ATS esetén lesz szignifikáns, itt van igazodás
#egységnyi elmozdulás esetén 0,69 egységet azonnal ledolgoz
#1/0,69=1,45 - másfél nap alatt végbemegy az igazodás a két idősor között
#többváltozó esetén ilyen megállapításokat (ki kihez közelít) nem lehet tenni
#itt is működik: Granger okság, IVF (itt nem konvergál 0-hoz általában, 
#új egyensúlyi pályára állt át), FEVD (viszont nem működik a függvény csak úgy,
#vec2var függvénnyel át lehet alakítani a vecm outputot var output formára
#és arra mehet)

#nézzük meg a Johansen tesztet több idősorra
kotveny <- read.csv("benchmark.csv")
kotvenyts  <- ts(kotveny[,2:8], start=c(2002,01,03), frequency=250)
ts.plot(kotvenyts)

#elsőrendben integráltak?
tsdiff <- diff(kotvenyts, differences = 1)
ts.plot(tsdiff)
#elsőrendben integráltnak tűnik

#Johansen teszt
teszt2 <- ca.jo(kotvenyts, type="eigen", ecdet="const", spec="longrun")
summary(teszt2)
#jobboldali próba
#0 kointegráló vektortól indulunk
#Annyi kointegráló vektorunk lesz, ahol először elfogadjuk
#a nullhipotézist
#először 5-nél nem lehet elvetni H0-t
#tehát 5 kointegráló vektor van a 7 idősor között
#vecm-et r=5-tel kell futtatni

library(vars)
VARselect(tsdiff, lag.max = 10)
#BIC alapján 1-et választunk
#az AIC és FPE a klasztereződő volatilitás miatt lehet
#ilyen hosszú

library(tsDyn)
model1 <- VECM(kotvenyts, lag=1, r=5, include = "const",
               estim = "ML")
summary(model1)

#IVF
plot(irf(model1, impulse = "Yield_M3", n.ahead = 10,
         ortho = F))
#FEVD
library(frequencyConnectedness)
genFEVD(model1)
genFEVD(vec2var(teszt2, r=5))