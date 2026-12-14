setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

#Csomag beolvasás
library(readxl)
csomag <- read_excel("Csomag.xlsx")
str(csomag)

#megnézzük az idősort
library(ggplot2)
ggplot(csomag, aes(x=Year, y=Csomag))+geom_line()+theme_minimal()
#nem láthatók szezonális ingadozások (éves értékek)
#növekvő trend
#exponenciálisnak tűnik

#exponenciális trendet illesztünk
#log-lin struktúrában
csomag$t <- 1:nrow(csomag)
exptrend <- lm(log(Csomag)~t, data=csomag)
summary(exptrend)
#e-adra emeljük a paramétereket
exp(exptrend$coefficients)
#A vizsgált időszakban a kiskereskedelmi forgalom 26,6%-kal nőtt
#exponenciális trend szerint
ggplot(csomag, aes(x=Year))+
  geom_line(aes(y=Csomag, color="Csomag forgalom"), size=1)+
  geom_line(aes(y=exp(exptrend$fitted.values), color="Exponenciális trend"), size=1)+
  theme_minimal()
#ránézésre jónak tűnik, 2017 után tér el a becslés a valóságtól

#megvizsgáljuk a hibatagot
ggplot(csomag, aes(x=Year, y=exptrend$residuals))+geom_line()+theme_minimal()
#ez nem tűnik annyira jónak, mert nem állandó a variancia

#megnézzük a lineáris trendet is
lintrend <- lm(Csomag~t, data=csomag)
summary(lintrend)
#illeszkedés
ggplot(csomag, aes(x=Year))+
  geom_line(aes(y=Csomag, color="Csomag forgalom"), size=1)+
  geom_line(aes(y=lintrend$fitted.values, color="Lineáris trend"), size=1)+
  theme_minimal()
#ez egyáltalán nem illeszkedik

#korrigált reziduális szórás alapján összehasonlítjuk a két trendet
#hibatagok kimentése
csomag$lin_hiba <- lintrend$residuals
csomag$exp_hiba <- csomag$Csomag/exp(exptrend$fitted.values)

nevezo <- nrow(csomag)-1-1
se_lin <- sqrt(sum(csomag$lin_hiba^2)/nevezo)
se_exp <- sqrt(sum((csomag$Csomag-exp(exptrend$fitted.values))^2)/nevezo)
#lineáris: 235289
#exponenciális: 113047
#exponenciális trend jobban illeszkedik

#előrejelzést készítünk 2022-24-re
n <- nrow(csomag)
jovo_trend <- data.frame(Year = c(csomag$Year,
  (max(csomag$Year)+1):(max(csomag$Year)+3)),t=1:(n + 3))
jovo_trend$Trend <- exp(predict(exptrend, newdata = jovo_trend))
#vizualizáció
ggplot(csomag, aes(x=Year))+
  geom_line(aes(y=Csomag, color="Csomag forgalom"), size=1)+
  geom_line(data=jovo_trend, aes(x = Year, y = Trend, color = "Exponenciális trend"), 
            size = 1)
#KSH adatok 2022-24 kiskereskedelmi forgalomra csomagküldő és internet esetén:
#2022: 1 448 476, 2023: 1 508 593, 2024: 1 607 274
#Exponenciális trenddel becsült adatok
#2022: 1 268 768, 2023: 1 606 542, 2024: 2 034 238
#2022-ben alulbecsültük a valódi adatokat, majd 23-ban és 24-ben felülbecsültük
#A trendet nagyjából exponenciális, viszont a 2017-es évtől elkezd eltérni
#ettől az idősor és ezután kisebb mértékű növekedést tapasztalhatunk.
#Ezért történt az, hogy az exponenciális trend elszáll, míg a valódi forgalom
#tovább növekszik, de már nem akkora mértékben, mint korábban.
#Az exponenciális növekedést a forgalomban okozhatta a digitalizáció, valamint
#az, hogy az emberek gyakrabban kezdtek el házhoz rendelni termékeket.
#Erre a Covid is rátett, amikor mindenki otthon maradt és megugrott
#az ilyen szolgáltatások forgalma.