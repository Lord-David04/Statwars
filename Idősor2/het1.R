setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2")

BJ <- read.csv("BJ_6.csv")
#negyedéves idősor

#nézzük meg az idősort
plot.ts(BJ$Y)
#szezonalitás van benne
#ez az idősor nem stacioner
#nagyon úgy tűnik, hogy bolyong
#Lehet-e trendstacioner ez az idősor?
#ha felismerünk egy trendet az idősorban, akkor a tőle vett
#eltérések már stacioner folyamatot eredményeznek
#erőszak módszerrel rákényszeríthetnénk egy köbös trendet,
#de mielőtt ezt megtennénk, még a gondolatát is elfelejtjük

#Akkor viszont legyen Box-Jenkins modellezés
#1: stacionaritás tesztelése
#ha nem stacioner, akkor stacionerré tesszük
#TSP (trendstacioner), DSP (differenciastacioner)
#2: ARMA modellépítés
#3: előrejelzésre alkalmas modell kiválasztása
#4: előrejelzés

#tegyük stacionerré az idősort
#ez csak DSP folyamat lehet
#tehát diffeernciaképzéssel fogjuk stacionerré tenni
#d_Y(t)=Y(t)-Y(t-1)
BJ$diff <- c(NA, diff(BJ$Y))
#nézzünk rá a differenciára
plot.ts(BJ$diff)
#a hallgatóság szerint jobban néz ki a dolog

#le is teszteljük
#kell egy egységgyök teszt
#ADF teszt
library(tseries)
adf.test(BJ$diff[2:400])
#H0: egységgyök a folyamat
#H1: stabil/stacioner az idősor
#H0-t elvetjük, stacionernek mondja az idősort
acf(BJ$diff[2:400])
#ACF erősen árnyalja a stacionaritást az idősor esetén