setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko")

#import
szakag <- read.csv("SzakagRed.csv")

#építünk az ágazati adatbázisra egy termelési függvényt
#eredményváltozó az üzleti eredmény
modell1 <- lm(UzlEred~NyerVall+VesztVall+Letszam+BefEszk+
                ForgEszk+SajToke+HLejKot+RLejKot+HSorKot+
                AnyagRaf+SzemRaf+ECsLeir, data=szakag)
summary(modell1)
#alfa=5%
#nem szignifikáns: nyereséges vállalat, veszteséges vállalat,
#befektetett eszköz, saját tőke, hátrasorolt kötelezettség,
#személyi ráfordítás

#Kihagyhatjuk-e együtt a nem szignifikáns változókat?
#Wald F próba
modell2 <- lm(UzlEred~Letszam+ForgEszk+HLejKot+RLejKot+
                AnyagRaf+ECsLeir, data=szakag)
#hasonlítsuk össze a két modellt
#modelldiagnosztikai, modellszelekciós mutatók: korrigált R-négyzet
#Akaike, Schwarz
install.packages("broom")
broom::glance(modell1) #unrestricted
broom::glance(modell2) #restricted
#minden mutató szerint a modell1 a jobb, amiben a nem szignifikáns
#változók vannak
#meg lehet nézni, hogy az egyes magyarázó változók mennyivel
#járulnak hozzá az SSR értékéhez
anova(modell1)
#azért változó fontosságot ne akarjunk ebből megállapítani, de arra jó,
#hogy nagyságrendeket lássunk a magyarázó változók között

#Kitekintés: a változó fontosság egyébként könnyen meghatározható
#standardizálni kell a változókat (levonjuk az átlagot, majd leosztunk a szórással)
#a standardizált változók összehasonlíthatók, minden változó esetén
#0 a várható érték, 1 a szórás
#így, ha a standardizált változókra futtatunk regressziót, akkor az absz.
#értékben legnagyobb Béta paraméterrel rendelkező változó lesz a legfontosabb

#nézzük meg a Wald F próbát is
#H0: B(vesztvall)=...=0 (zh-ba le kell írni a nullhipotézist lapra)
library(lmtest)
waldtest(modell1, modell2, test = "F")
#p-érték szinte 0, tehát nem lehet együttesen kihagyni a változókat
#a modellből, legalább egynek szignifikáns magyarázó ereje van

#más út kell, ilyenkor jön a modellezői kreativitás
#megpróbálunk esetleg összevonni változókat, hogy ne legyenek redundáns
#hatások, változók
#két dolgot is meg lehetne így oldani:
#1. nem nyereséges és veszteséges vállalatokkal dolgozok, hanem csak
#a vállalatok száma lesz ott
#2. Kötelezettség=hosszú+rövid+hátrasorolt
modell3 <- lm(UzlEred~VallSzam+Letszam+BefEszk+
                ForgEszk+SajToke+Kotelez+
                AnyagRaf+SzemRaf+ECsLeir, data=szakag)
summary(modell3)
#ez nem nested modellszelekció, nem használjuk a Wald F és LM Khinégyzet
#próbákat
broom::glance(modell1)
broom::glance(modell3)
#A korrigált R-négyzet szinte megegyezik, az Akaike megegyezik
#egyedül a Schwarz foglal állást, a modell3 mellett
#Logikai alapon a modell3 életszerűbb, a mutatók alapján meg közel azonosak,
#BIC preferálja a modell3-at
#a modell3-at választjuk

#tudjuk-e javítani a modell3-at
summary(modell3)
#van 2 nem szignifikáns változó, nézzük meg, hogy elhagyhatjuk-e őket
modell4 <- lm(UzlEred~VallSzam+Letszam+ForgEszk+SajToke+Kotelez+
                AnyagRaf+ECsLeir, data=szakag)
waldtest(modell3, modell4, test = "F")
#H0: B(BefEszk)=B(SzemRaf)=0
#H1: legalább az egyik Béta nem 0
#p-érték 20%, H0-t nem tudjuk elvetni
#együttesen elhagyhatók a változók a modellből

#gyorsan kiszámoljuk kézzel is
R2UR <- summary(modell3)$r.squared
R2R <- summary(modell4)$r.squared
q <- 2 #megkötések száma
n <-  nrow(szakag)
pur <- 9+1 #p=k+1

(R2UR-R2R)/q/((1-R2UR)/(n-pur))

#a modell4-hez hozzá akarom adni a befektetett eszközöket, személyi ráfordítást
#LM Khinégyzetet akarok most itt számolni
#reziduális segédregressziót alkalmaz
#restricted modell hibatagjára felír egy regressziót, amibe beveszi a modell
#magyarázó változóit, meg az újakat
rezidualis_sr <- lm(modell4$residuals~VallSzam+Letszam+BefEszk+
                      ForgEszk+SajToke+Kotelez+
                      AnyagRaf+SzemRaf+ECsLeir, data=szakag)
summary(rezidualis_sr)
#a befektetett eszköz és a személyi ráfordítás nem tudja magyarázni
#a restricted modellnek a hibatagját
#ez is sugallja, hogy felesleges lenne felvenni őket
LMteszt <- n*summary(rezidualis_sr)$r.squared
p_ertek <- 1-pchisq(LMteszt, 2)
p_ertek
#H0-t nem tudjuk elvetni, tehát egyik változót sem érdemes felvenni a
#modellbe

#Lineáris restrikciók tesztelése
install.packages("car")
#modell3-4 összevetése
#H0: B(BefEszk)=B(SzemRaf)=0
car::linearHypothesis(modell3, c("BefEszk", "SzemRaf"), c(0, 0))
#így is megcsinálja a Wald F próbát

#Nyereséges és veszteséges változók összevonhatók-e?
#a paramétereik megegyeznek
car::linearHypothesis(modell1, c("NyerVall=VesztVall"))
#H0: a két változó paramétere megegyezik
#p-érték 95,25%, tehát H0-t nem tudjuk elvetni
#összevonható a két változó

#teszteljétek le, hogy a kötelezettségek összevonhatók-e
car::linearHypothesis(modell1, c("HLejKot=RLejKot", "RLejKot=HSorKot"))
#Itt nem tudjuk elfogadni H0-t, mert 4,3% a p-érték
#nem egyezik meg a 3 kategória paramétere

confint(modell1)
#a hátra sorolt kötelezettség a problémás,  ugye az nem szignifikáns
#a másik 2 viszont az

#Bérek modellezése Wooldridge példán keresztül
library(readxl)
berek <- read_excel("wage1.xls")

#vannak kategória változók
#a regresszióban szerepeltetés okán átalakítjuk őket faktor változókká
berek[,5:7] <- lapply(berek[,5:7], as.factor)

#béregyenlet
modell1 <- lm(wage~educ+exper+tenure+nonwhite+female+married,
              data=berek)
summary(modell1)
cor(berek$exper, berek$tenure) #nem feltétlenül emiatt nem szign. a tapasztalat
#nonwhite kategóriában nem csak a szegények vannak
#nem házas: hajadon, elvált, özvegy (ezeket is külön kéne szedni)
#confounding (motiváció, munkabírás a házasságnál): mögöttes változók miatt
#keresel többet

#mi a baj a tapasztalattal?
library(ggplot2)
ggplot(berek, aes(y=wage, x=exper))+geom_point()+theme_minimal()+
  geom_smooth(method="lm")
#nem lineáris a tapasztalat hatása
#inkább kvadratikus hatás
ggplot(berek, aes(y=wage, x=exper))+geom_point()+theme_minimal()+
  geom_smooth(method="loess") #kisimítjuk a "trendet"
#rossz függvényforma miatt nem volt szignifikáns a tapasztalat

#meg tudjuk nézni, hogy férfiak és nők között eltér-e a bérek
#növekedési üteme
#interakció: female*exper változó kell
modell2 <- lm(wage~educ+exper+tenure+nonwhite+female+married+female*exper,
   data=berek)
summary(modell2)
#a female dummy és az interakció segítségével a nagyon heterogén
#béreket két homogénebb csoportra fel tudtuk bontani
#a két csoportra a dummy által különböző tengelymetszetet, az interakció
#által a tapasztalatra különböző meredekséget becsültünk

#tapasztalat marginális hatása - parciális derivált
#0.05023-0.05531*female
#Férfi
0.05023-0.05531*0
#Nő
0.05023-0.05531*1
