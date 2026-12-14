setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

library(readxl)
FB <- read_excel("FacebookMobilityData.xlsx")
FB$Date <- as.Date(FB$Date)

#lerövidítjük
FB <- FB[FB$Date>="2020-03-20",]
FB$t <- 1:nrow(FB)
plot.ts(FB$FacebookMobility)

#múlt héten csináltunk egy trendtöréses modellt
#de szubjektív módon adtuk meg a töréseket
#Hogyan lehet megtalálni ezeket?
#Strukturális törések vizsgálata Chow teszttel történik
#Ez egy Wald F próba
install.packages("strucchange")
library(strucchange)
toresek <- breakpoints(FB$FacebookMobility~1)
#üres modell: csak konstanst tartalmaz

#hány darab törést talált?
length(toresek$breakpoints)
#ez kapásból talált 5 törést
#ezt szezonálisan szűrt idősorokra érdemes rakni
#megnézzük, hogy ezek hol vannak
FB$Date[toresek$breakpoints[1]]
#korlátozások
FB$Date[toresek$breakpoints[2]]
FB$Date[toresek$breakpoints[3]]
#iskolakezdés
FB$Date[toresek$breakpoints[4]]
#2.hullám
FB$Date[toresek$breakpoints[5]]
#nagy mozgások kezdete

#kézzel ne törögessük ennyi felé az idősort
#ha ennyi törés van benne, akkor inkább simítani kell
#az idősort a trendillesztés helyett

#STL módszertan
#STL: Seasonal and Trend Decomposition using LOESS
#LOESS: locally estimated scatterplot smoothing
#egy megfigyelés adott százalékú környezetében minimalizálja a hibát
#így illeszt egy simított "trendet" az idősorra

#ezeket akkor érdemes használni, ha sok törés van az idősorban
loessmodell <- loess(FacebookMobility~t, data=FB, span=0.4)
#span általában 40%, de bármi lehet
library(ggplot2)
ggplot(FB, aes(x=Date))+
  geom_line(aes(y=FacebookMobility, color="valós"))+
  geom_line(aes(y=loessmodell$fitted, color="LOESS"))+
  theme_minimal()
#kisimította a töréseket, néhol furcsa illeszkedést produkált
#a nagy töréseket, pl ünnepek, ez is elkeni, nem tud reagálni rá

#ha a span paraméterrel játszunk, akkor a simítás mértékét tudjuk
#fokozni vagy csökkenteni
loessmodell2 <- loess(FacebookMobility~t, data=FB, span=0.9)
ggplot(FB, aes(x=Date))+
  geom_line(aes(y=FacebookMobility, color="valós"))+
  geom_line(aes(y=loessmodell2$fitted, color="LOESS"))+
  theme_minimal()
#itt már annyira nem fogja meg jól a nagy töréseket, eséseket az
#idősorban, nem simítja ki olyan szépen

#NDVI adatbázis vizsgálata
NDVI  <- read_excel("NDVI.xlsx")
NDVI$Date <- as.Date(NDVI$Date)

#olyan módszereket nézünk, amelyeknek nem elég a dátum
#igénylik, hogy az adatsor time series objektumként legyen
#itt az R környezetben
#két lehetőség is van
#ts függvény - egyszerűbb
#xts formátum - főleg pénzügyes idősorokra szokták alkalmazni
#bármelyiket használhatjuk, csak legyen jó

#vegetációs index értékei, havi bontásban 1992 márciusától
NDVI_TS <- ts(NDVI$NDVI, start=c(1992,3), frequency = 12)
plot(NDVI_TS)
#trend nem nagyon van benne
#szezonalitást látunk, vannak periodikus mintázatok az idősorban
#viszont nem állandó a szezonalitás
#azt érezzük, hogy eddigi tudásunk nem elégséges
#az idősor modellezésére, és ezt jól érezzük

#nézzük meg, hogyan nem működik az additív és multiplikatív modell
#idősor dekompozíciója: felbontható a valós adat trend, szezon
#és véletlen komponensre
add_dekomp <- decompose(NDVI_TS, type="additive")
plot(add_dekomp)
add_dekomp$seasonal #bármit ki lehet innen menteni
#Valós=Trend+szezon+véletlen
#viszont látjuk, hogy ez nem jó, állandó szezonhatást, szezonális
#eltéréseket számol, a miénk változik, ennek hatására gyönyörűen
#ott maradt a szezonalitás a maradéktagban

#Multiplikatív
#Valós=Trend*szezon*véletlen
multi_dekomp <- decompose(NDVI_TS, type="multiplicative")
plot(multi_dekomp)
#valamivel jobb, de azért még mindig ott van a szezonalitás
#a maradéktagban
#ez se jó

#jön a csoda: STL
#ez viszont képes lesz arra, hogy változó szezonális hatásokat becsüljön
#az idősorban
#ez gördülő ablakos (rolling window) technikát alkalmaz
#úgy becsli a szezonális hatást, hogy a periódusok egy részét
#vizsgálja, fix ablakméret mellett, majd továbbgörgeti ezt
#az ablakot
STL_dekomp <- stl(NDVI_TS, s.window=7)
#7 évből szedi ki az aktuális hónap értékeit, úgy becsüli
#meg a szezonhatást, majd szépen viszi tovább az ablakot
#páratlan számot rakjunk rá, annak van közepe
plot(STL_dekomp)
#a szezonalitás valóban változik, próbálja az eredeti isődorban
#megtalálható kilengéseket követni
#a véletlen változó sokkal szebb lett, nincs erős szezonális
#mintázat benne
#ezzel is tudunk szezonálisan kiigazítani
#additív az STL (maradéktag 0 körül szóródik->additív, 1 körül->multiplikatív)
kiigazitas <- NDVI_TS-STL_dekomp$time.series[,"seasonal"]
plot(kiigazitas)

#Simító és szűrő eljárások
#Német GDP adatok
Germany <- read_excel("GDP_Germany.xlsx")
install.packages("zoo")
library(zoo)
#egyszerű mozgóátlag - 4 tagú
#itt a tagszám meghatározására nincs praktika, mert ez
#éves adat
#negyedéves - 4 tagú
#havi - 12 tagú
#szezonalitás miatt az éven belüli adatoknál a periódusok
#számát érdemes használni, hogy teljes évet fedjünk le a számolásnál
Germany$MA4 <- rollmean(Germany$gdp_per_capita,
                        k=4, fill=NA, align="right")