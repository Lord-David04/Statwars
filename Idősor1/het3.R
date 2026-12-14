setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

#HDTV beolvasás
library(readxl)
hd <- read_excel("HDTV_Google.xlsx")
#havi adatok, Google trends adat, HDTV kifejezés keresésének havi volumene
str(hd)
hd$Date <- as.Date(hd$Date)

#megnézzük az idősort
library(ggplot2)
ggplot(hd, aes(x=Date, y=HDTV_Google))+geom_line()+theme_minimal()
#van benne szezonális ingadozás
#csökkenő trendet látunk

#Mi történik, ha rosszul választunk modellezési megközelítést?
#havi dummy változók+lineáris
hd$t <- 1:nrow(hd)
hd$honapok <- months(hd$Date)
hd$honapok <- as.factor(hd$honapok)
hd$honapok <- relevel(hd$honapok, ref="december")
rosszmodell <- lm(HDTV_Google~t+honapok, data=hd)
summary(rosszmodell)
#nem additív a modell -> dummykat használunk
#a modelldiagnosztika szemben áll a modell elnevezésével
#90%+ a magyarázó erő, szinte minden szignifikáns
#igazából csak az output alapján ezt a modellt jónak is
#minősíthetnénk
ggplot(hd, aes(x=Date))+
  geom_line(aes(y=HDTV_Google, color="Keresések száma"))+
  geom_line(aes(y=rosszmodell$fitted.values, color="Becslés"))+
  theme_minimal()
#annyira mégse jó
#csökkenést leírja a mi trendünk, de az üteme nem megfelelő
#vagy inkább a jellege, ami inkább exponenciálisnak tűnik
#szezonhatásokat biztosan nem írtuk le jól, mert mi állandó
#kilengéseket becsültünk, de a trend csökkenésével a szezonális
#kilengések is csökkenek
#vagyis multiplikatív jellegű a modell
#hibatagot is megvizsgáljuk
ggplot(hd, aes(x=Date, y=rosszmodell$residuals))+geom_line()+
  theme_minimal()
#mit várnánk egy hibatagtól?
#nulla várható értékű és állandó szórású legyen
#a hibatag nulla körül ingadozik homoszkedasztikus jelleggel
#ez borzalmasan néz ki, nem nulla körül ingadozik, nem állandó
#a szórása, és bőven maradt benne szezonhatás
#ez használhatatlan bármilyen idősoros célra, főként előrejelzésre

#A technikai kérdés az, hogyan lehetne exponenciális trendet
#és multiplikatív szezonhatást becsülni egyszerre?
#ez egy spec eset, általánosan nem alkalmazható
#a kulcs: log-lin struktúrában kell becsülni a modellt
#Yt=B0*B1^t*B2^január*B3^február*....
#ln(Yt)=ln(B0)+t*ln(B1)+január*ln(B2)+...
#multiplikatív jellegű lesz a szezonalitás, de nem a klasszikus
#szezonindex értelmezést kapjuk, mert a Béták nem a trendtől vett
#százalékos eltérést mutatják, hanem a referenciától (december)
multi_modell <- lm(log(HDTV_Google)~t+honapok, data=hd)
summary(multi_modell)
exp(multi_modell$coefficients)
#t paraméterének értelmezése: havonta átlagosan a keresések volumene
#1,8%-kal csökkent a vizsgált időszakban exponenciális trend szerint
#április: áprilisben a keresések volumene átlagosan 31,2%-kal
#alacsonyabb a decemberi keresésekhez képest
ggplot(hd, aes(x=Date))+
  geom_line(aes(y=HDTV_Google, color="Keresések száma"))+
  geom_line(aes(y=exp(multi_modell$fitted.values), color="Becslés"))+
  theme_minimal()
#sokkal jobb az illeszkedés
ggplot(hd, aes(x=Date, y=exp(multi_modell$residuals)))+geom_line()+
  theme_minimal()
#Ennél azért sokkal jobbat vártunk, még mindig maradt benne szezonalitás
#illetve főként az idősor elején lehetne jobb a trend illeszkedése
#Konklúzió: valószínüleg determinisztikus modellekkel nem lehet
#jól leírni ezt az idősort
#zárjuk is ezt le

#########Facebook példa##########
#mobilitási index
#covid alatt felosztották az országot 600*600 méteres négyzetekre
#a facebook meg megszámolta, hogy egy nap hány ilyen négyzetet érintünk

FB <- read_excel("FacebookMobilityData.xlsx")
#ez már egy index, 2020 februárjának egy átlagos napjához
#viszonyítjuk az adott nap mobilitását
ggplot(FB, aes(x=Date, y=FacebookMobility))+geom_line()+theme_minimal()+
  geom_hline(yintercept = 0, color="red", size=1)

#lerövidítjuk a vizsgálati időszakot
FB$Date <- as.Date(FB$Date)
FB2 <- FB[FB$Date>="2020-3-20"&
            FB$Date<="2020-12-31",]
ggplot(FB2, aes(x=Date, y=FacebookMobility))+geom_line()+theme_minimal()+
  geom_hline(yintercept = 0, color="red", size=1)
#kvadratikusnak tűnik a trend
#napi szezonalitás van benne

#illeszteni fogunk egy kvadratikus trendet
#Yt=B0+B1*t+N2*t^2+ut
FB2$t <- 1:nrow(FB2)

kvadratikus <- lm(FacebookMobility~t+I(t^2), data=FB2)
summary(kvadratikus)
ggplot(FB2, aes(x=Date))+
  geom_line(aes(y=FacebookMobility, color="valós"))+
  geom_line(aes(y=kvadratikus$fitted.values, color="trend"))+
  theme_minimal()