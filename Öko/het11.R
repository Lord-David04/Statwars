setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko")

#legutübbi folytatása
csod <- read.csv("Csod.csv")
csod <- csod[,2:8]

csod$csod <- as.factor(csod$csod)

#modell
logit <- glm(csod~.,data=csod, family = binomial(link = "logit"))
summary(logit)

exp(logit$coefficients[3])
#itt nem %-ot, hanem %pontot nézünk

#1-esek mintabeli aránya: feltétel nélküli valószínűség

#logit: pontbecslés a regresszióból (odds=e^logit)

#szaturált (tökéletes modell): legjobb

#Mai nagy kérdés: Mi legyen a cut value?

#predict függvénynél type=response nagyon fontos

#Elkészítünk kézzel egy klasszifikációt
#0.5-ös cut value
csod$becsult <- ifelse(csod$predicted>0.5,1,0)
klasszifikacio <- table(csod$csod, csod$becsult)
klasszifikacio
#a sorokban a valós értékek vannak, az oszlopokban becsült értékek
#az egyes jelent csődöt, nem vagyunk boldogok
#helyes klasszifikációk aránya
n <- 1968
(klasszifikacio[1,1]+klasszifikacio[2,2])/n
#a helyes klasszifikációk aránya 97,3%
#ennek ellenére ez nem jó
#az 1-esek között a helyes klasszifikáció aránya 50%, ez a baj
TP <- klasszifikacio[2,2]
TN <- klasszifikacio[1,1]
FP <- klasszifikacio[1,2]
FN <- klasszifikacio[2,1]

#helyes klasszifikációk aránya - accuracy
acc <- (TP+TN)/n
acc
#szenzitivitás
TPR <- TP/(TP+FN)
TPR
#na ennek nem örülünk annyira, hogy ilyen alacsony
#specificitás
TNR <- TN/(TN+FP)
TNR

#ezek csak egymás rovására javíthatók, ha az egyesek találati arányát
#javítani fogjuk, akkor egy idő után a nullások találati aránya romlik

#a cut value változtatással igazából csak ezeken az arányokon tudunk váltotatni
#ha a modellen akarunk javítani, akkor mindenképp új, releváns
#változókat kell behozni a modellbe

#Youden-szabály
#A specificitás és a szenzitivitás összege legyen maximális
library(pROC)
Youden <- coords(ROCcurve, "best", ret="threshold", best.method="youden")
Youden
#4,34% a cut value

#egy másik módszer: bal felső sarok (closest to top left)
balfelso <- coords(ROCcurve, "best", ret="threshold", best.method="closest.topleft")
balfelso
#ugyanaz

#klasszifikációs mátrix emellett cut value mellett
csod$becsult2 <- ifelse(csod$predicted>balfelso[1,1],1,0)
klasszifikacio2 <- table(csod$csod, csod$becsult2)
klasszifikacio2

TP2 <- klasszifikacio2[2,2]
TN2 <- klasszifikacio2[1,1]
FP2 <- klasszifikacio2[1,2]
FN2 <- klasszifikacio2[2,1]

#szenzitivitás
TPR2 <- TP2/(TP2+FN2)
TPR2
#ez nőtt

#specificitás
TNR2 <- TN2/(TN2+FP2)
TNR2
#ez csökkent párhuzamosan

#logisztikus regresszió illeszkedése
#Globális F próbához hasonló teszt
#szignifikánsan különbözik-e a modellünk a nullmodelltől?
#-2*logL értékeken alapszik
#lemérjük, hogy szignifikáns távolságra vagyunk-e a nullmodelltől
pfgv <- summary(logit)$null.deviance-summary(logit)$deviance
#Khinégyzet próbafüggvény értéke ez lesz: 404.2488
#szabadságfok: paraméterek száma-1
df <- length(logit$coefficients)-1
df
#kizárólag jobboldali próbák
p_ertek <- 1-pchisq(pfgv, df)
p_ertek
#szinte 0 a p-érték
#H0: nem különbözik szignifikánsak a modell a nullmodelltől
#ezt elvetjük, tehát a mi modellünk jobb becslést biztosít
#mint a nullmodell
#ezt láttuk a McFadden R-négyzetből,a ROC-görbéből

#megkerülhetjük a dolgot
nullmodell <- glm(csod~1, family=binomial (link="logit"), data=csod)

anova(nullmodell, logit)
#így sokkal gyorsabb

#Multinomiális logisztikus regresszió
#Stack Overflow
library(readxl)
informatikusok <- read_excel("StackOverflowHungary2020.xlsx")
str(informatikusok)
#faktorrá alakítás
informatikusok[,5:9] <- lapply(informatikusok[,5:9], as.factor)
#munkával való elégedettséget szeretnénk megvizsgálni
levels(informatikusok$JobSat)
#ordinális skálán mért kategóriaváltozó
#két lehetőség is van: multinomiális logisztikus regresszió
#ordinális logisztikus regresszió

#multinomiális logisztikus regresszió
#a referenciakategóriához képest minden más kategóriára
#lefuttat egy bináris logisztikus regressziót
#itt 4 modellt becsül a referenciához képest

#átrakjuk az elégedetlenre a referenciát
informatikusok$JobSat <- relevel(informatikusok$JobSat, ref="Very dissatisfied")

install.packages("nnet")
library(nnet)

multinom_modell <- multinom(JobSat~Age+YearsCodePro+
                              MonthlyHuf, data=informatikusok)
summary(multinom_modell)
#1 sor 1 bináris logisztikus regresszió

#értelmezés ugyanaz, mint a logitnál
#a referencia a nagyon elégedetlen kategória
exp(coef(multinom_modell))
#utsó sor: tapasztalat kategóriában 9,7%-al nagyobb az esélye, hogy elégedett lesz
#mint hogy elégedetlen

#szignifikánsak-e a változók
library(lmtest)
#LR (Likelihood Ratio) teszt
#hasonlóan működik, mint az illeszkedésvizsgálat a logit végén (nullmodellhez hasonlítás)
lrtest(multinom_modell, "Age")
#H0: kor hatása 0
#p-érték 27%
#tehát nem szignifikáns a kor
#klasszifikáció ugyanúgy
#de ez nem lesz zh-ban