setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko")

#wage adatbázis
library(readxl)
berek <- read_excel("wage1.xls")

#faktorrá alakítás
berek[,5:7] <- lapply(berek[,5:7], as.factor)

#modellépítés
#alap
modell1 <- lm(wage~educ+exper+tenure+nonwhite+female+married, data=berek)
summary(modell1)
#tapasztalat nem szignifikáns, amit nem hiszünk el
#egyrészt kvadratikus a hatás, másrészt lehet bérdiszkrimináció
#férfiak és nők között
#kell kvadratikus tag, illetve interakció a female és exper változók között
modell2 <-lm(wage~educ+exper+tenure+nonwhite+female+married+
               female*exper+I(exper^2), data=berek)
summary(modell2)

#Wald F teszt
anova(modell1, modell2)
#H0: két új változó bétája 0
#p-érték szinte 0, H0-t elvetjük, legalább az egyiket fel lehet venni
#de amúgy mind a kettő szignifikáns
broom::glance(modell1)
broom::glance(modell2)
#a második jobb minden kritérium alapján

#Mi lesz a tapasztalat hatása?
#tapasztalat szerinti parciális derivált
library(lmtest)
summary(modell2)
coeftest(modell2)[3,1]+2*coeftest(modell2)[8,1]*exper+coeftest(modell2)[9,1]*female

#mi a tapasztalat hatása egy 5 éve dolgozó nő, valamint egy 5 éve dolgozó
coeftest(modell2)[3,1]+2*coeftest(modell2)[8,1]*5+coeftest(modell2)[9,1]*1
#egy 5 éve dolgozó nő esetén plusz egy év tapasztalat várhatóan 14 centtel magasabb
#órabért eredményez ceteris paribus
coeftest(modell2)[3,1]+2*coeftest(modell2)[8,1]*5+coeftest(modell2)[9,1]*0
#férfinál ez 0.1948975
#20 éve
coeftest(modell2)[3,1]+2*coeftest(modell2)[8,1]*20+coeftest(modell2)[9,1]*1
#0.01402127
coeftest(modell2)[3,1]+2*coeftest(modell2)[8,1]*20+coeftest(modell2)[9,1]*0
#0.07141216

#beépített függvény
install.packages("margins")
library(margins)

head(dydx(berek, modell2, "exper"))
#head csak az első 6 megfigyelésre számolja ki
#data helyére is tudunk tetszőleges data framet definiálni,
#ezt tetszőleges munkavállalóra ki lehet számolni

#eredményváltozó vizsgálata
library(ggplot2)
ggplot(berek, aes(x=wage))+geom_histogram()
#eléggé jobbra elnyúló
ggplot(berek, aes(x=log(wage)))+geom_histogram()
#közelebb kerültünk a szimmetrikus eloszláshoz
#az eredményváltozót érdemes logaritmálni
#becsülünk egy log-lin modellt