setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1")

#gáz árának elemzése
install.packages("readxl")
library(readxl)
gaz <- read_excel("GazAr.xlsx")

#először a szemünkkel elemezzük az idősort
install.packages("ggplot2")
library(ggplot2)

ggplot(gaz, aes(x=Ev, y=GazAr))+geom_line()+theme_minimal()

#inkább exponenciális jellegűnek tűnik
#azért vagyuk itt, hogy leteszteljük

#építünk egy lineáris és egy exponenciális modellt
#kell egy t változó
gaz$t <- 1:nrow(gaz)
lintrend <- lm(GazAr~t, data=gaz)
summary(lintrend)
#Y(t)=9,409+9,018*t+e(t)
#Béta0: a gáz köbméterenkénti ára 1999-ben
#9,409 Ft lineáris trend szerint
#Béta1: a vizsgált időszakban a gáz köbméterenkénti ára
#évente átlagosan 9,018 Ft-tal nőtt lineáris trend szerint

#nézzük meg, hogyan illeszkedik a trend
ggplot(gaz, aes(x=Ev))+
  geom_line(aes(y=GazAr, color="Gáz ára"), size=1)+
  geom_line(aes(y=lintrend$fitted.values, color="Lineáris trend"), size=1)+
  theme_minimal()
#nem túl jól illeszkedik az egyenes

#vizsgáljuk meg a hibatagot is
ggplot(gaz, aes(x=Ev, y=lintrend$residuals))+geom_line()+theme_minimal()
#egy hibataggal szemben komoly elvárásaink vannak
#ez biztosan nem úgy néz ki, ahogy álmaink hibatagja kinézne
#egyértelműen az látszik, hogy nem megfelelő a függvényforma

#Exponenciális trend
#Y(t)=B0*B1^t*u(t)
#logaritmussal linearizáljuk
#modellspecifikáció: log-lin
exptrend <- lm(log(GazAr)~t, data=gaz)
summary(exptrend)
#e-adra kell emelni a paramétereket
exp(exptrend$coefficients)
#Y(t)_kalap=25,56*1,143^t
#Béta1: a vizsgált időszakban a gáz köbméterenkénti ára évente átlagosan
#14,3%-kal nőtt exponenciális trend szerint
ggplot(gaz, aes(x=Ev))+
  geom_line(aes(y=GazAr, color="Gáz ára"), size=1)+
  geom_line(aes(y=lintrend$fitted.values, color="Lineáris trend"), size=1)+
  geom_line(aes(y=exp(exptrend$fitted.values), color="Exponenciális trend"), size=1)+
  theme_minimal()
#ránézésre jobb az exponenciális trend, de ez természetesen nem megfelelő válasz
#megnézzük statisztikai mutatószámokkal
#FONTOs: itt korrigált R-négyzet, AIC, BIC nem használható
#hiba vizsgálata - SSE, Se^2 vagy Se (vagy korrelációs index -gyök(1-SSE/SST))

#mentsük ki a hibatagokat
gaz$lin_hiba <- lintrend$residuals
gaz$exp_hiba <- exp(exptrend$residuals)
gaz$exp_hiba2 <- gaz$GazAr/exp(exptrend$fitted.values)

#Számítsuk ki a korrigált reziduális szórást
#szabadságfokokkal van korrigálva
nevezo <- nrow(gaz)-1-1
se_lin <- sqrt(sum(gaz$lin_hiba^2)/nevezo)
se_exp <- sqrt(sum((gaz$GazAr-exp(exptrend$fitted.values))^2)/nevezo)
#lineáris: 10,62
#exponenciális: 6,3
#értelmezés: exponenciális trend becslése esetén a valós és becsült
#gáz árak átlagosan 6,3 Ft-tal térnek el egymástól
#exponenciális becslés pontosabb, ez a jobban illeszkedő trend