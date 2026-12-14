setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

#PS4 adat beolvasása
library(readxl)
adat <- read_excel("Titanic_PS4.xlsx", sheet="PS4")
str(adat)
#dátum formátuma valami POSIXct formátum
#mi jobban szeretjük az egyszerű dátum formátumokat
adat$Date <- as.Date(adat$Date)

#nézzük meg az idősort
library(ggplot2)
ggplot(adat, aes(x=Date, y=Google_PS4))+
  geom_line()+theme_minimal()
#a Google keresések száma a PS4 kifejezésre
#negyedéves bontásban
#az utolsó negyedévben megugrik a PS4 keresések száma
#karácsony miatt
#emelkedő trend, de 2016 novemberében kiadták
#a PS4 Pro-t
#additív modellnek tűnik, egyedül az a pici
#törés zavaró

#eddigi tudásunk alapján hogyan modelleznénk ezt az
#idősort regresszió segítségével?
#kell egy trend, ez jó eséllyel lineáris
#igazából más nem nagyon illeszkedne rá
adat$t <- 1:nrow(adat)
#megnézzük mit tud
modell1 <- lm(Google_PS4~t, data=adat)
summary(modell1)
#minden szignifikáns
#no de, mi kell még?
#le kellene írni a szezonalitást
#regressziós tudáskészletünkből kiindulva akár
#csinálhatnánk egy dummy változós modellt
#hiszen a negyedév lehet kategória változó
#és akkor felvennénk faktorváltozóként a regresszióba
adat$negyedev <- quarters(adat$Date)
adat$negyedev <- as.factor(adat$negyedev)
#ebben a változóban a Q1 a referencia, mi átrakjuk Q4-re
adat$negyedev <- relevel(adat$negyedev, ref="Q4")

#építünk egy dummy szezon modellt
dummy_szezon <- lm(Google_PS4~t+negyedev, data=adat)
summary(dummy_szezon)
#Béta1: ~16
#ért: a google keresések száma a PS4 kifejezésre
#a vizsgált időszakban negyedévente átlagosan
#16 darabbal nőtt lineáris trend szerint
#1. negyedéves dummy: Az első negyedévekben a keresések
#száma a 4. negyedévekhez képest átlagosan 157
#darabbal alacsonyabb
#Szomorúak vagyunk??
#Igen. Mert nem felel meg a modell az additív modellezési
#keretnek, és a szezonális hatások nem a szezonális eltéréseket adják
#szezonális eltérés a trendtől méri az átlagos eltérést, a dummy
#változó viszont egy adott referenciakategóriához viszonyít

#két lehetőség van
#a) fogjuk a képleteket, és kiszámítjuk őket
#b) a kategória változóra alkalmazunk egy másik
#kódolást, a dummy kódolás helyett kontraszt kódolni
#fogjuk a negyedév változót

#Az a)-val kezdünk
#kétlépéses megoldás lesz
#megbecsüljük a trendet, majd kiszámoljuk a nyers
#szezonális eltéréseket
#Fogunk-e korrigálni?
#nem, mert lineáris és additív a modell, tehát
#definíció szerint nincs szükség korrekcióra

#első lépés: trend becslése
trend <- lm(Google_PS4~t, data=adat)
#megképezzük a trendtől vett eltéréseket minden időszakra
adat$trendszurt <- adat$Google_PS4-trend$fitted.values
#segédtáblában kiszámoljuk a negyedévekre a nyers
#szezonális eltéréseket
szezonalis_elteres <- aggregate(trendszurt~negyedev, data=adat, FUN=mean)
szezonalis_elteres
#a negyedik negyedévekben a keresések száma átlagosan 123 darabbal nagyobb
#mint a trend szerinti érték

#összepattintjuk az eredeti adatot és a szezonális eltéréseket
colnames(szezonalis_elteres) <- c("negyedev", "nyers_szezonalis_elteres")
adat2 <- merge(adat, szezonalis_elteres[, c("negyedev", "nyers_szezonalis_elteres")],
               by="negyedev", all.x=TRUE)
#negyedev szerint lerendezte, de a dátum szerint kellene
adat2 <- adat2[order(adat2$Date),]

#nézzük meg a szezonálisan kiigazított értékeket
adat2$szezon_kiig <- adat2$Google_PS4-adat2$nyers_szezonalis_elteres

#nézzük meg
ggplot(adat2, aes(x=Date, y=szezon_kiig))+geom_line()+theme_minimal()
#nagy, felismerhető szezonális mintázatok nem maradtak benne
#de érdemes megjegyezni, hogy az idősor végét nem tudtuk jól leírni
#a decemberi szezonhatást nem tudtuk rendesen kiszűrni az utolsó évben