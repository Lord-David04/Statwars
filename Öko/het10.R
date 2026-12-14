setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko")

#importáljuk az adatot
csod <- read.csv("Csod.csv")
csod <- csod[,2:8]

#az eredményváltozónk a csőd lesz (igen/nem)
#faktorrá kell alakítani
csod$csod <- as.factor(csod$csod)

#logisztikus regresszió
logit <- glm(csod~., data=csod, family = binomial(link = "logit"))
summary(logit)
#z próba, mert st norm eloszlást feltételezünk
#saját tőke arány paraméter értelmezése
exp(logit$coefficients[3])
#ha a saját tőke aránya 1%-ponttal magasabb, akkor várhatóan 4,52%-kal
#alacsonyabb a csődbemenés esélye
#itt oddsokat vizsgálunk, nem valószínűséget
#Null deviance: a üres modell -2*loglikelihood értéke 825,51
#üres modell: csak egy konstanst adunk be, 1-esek mintabeli arányát kapjuk
#tökéletes modellnél ez 0
#Residual deviance: mi modellünk -2*loglikelihood értéke 421,26
#Számoljuk ki az üres modellre mi ezt az értéket (null deviance)
#-2*[n1*ln(p1)+n0*ln(p0)]
table(csod$csod)
n1 <- table(csod$csod)[2]
n0 <- table(csod$csod)[1]
n <- nrow(csod)
p1 <- n1/n
p0 <- n0/n
nullmodell <- -2*(n1*log(p1)+n0*log(p0))
nullmodell
summary(logit)$null.deviance
#örülünk

#klasszikus R-négyzet nincs
#Pszeudo vagy McFadden R-négyzet
#van a nullmodell és a szaturált modell, arra vagyunk kíváncsiak
#hogy az aktuális modellünk hol helyezkedik el a kettő között
McFadden <- (summary(logit)$null.deviance-summary(logit)$deviance)/summary(logit)$null.deviance
McFadden
#nagyjából félúton vagyunk a tökéletes és az üres modell között

#kell pár csomag
install.packages("MASS")
library(MASS)
install.packages("pROC")
library(pROC)
install.packages("DescTools")
library(DescTools)

#McFadden R-négyzet
PseudoR2(logit, "McFadden")
#mi is ennyit kaptunk

#ROC görbe
ROC <- roc(csod$csod, logit$fitted.values)
ROCcurve <- plot(ROC, col="green", main="Csőd modell ROC görbe",
                 xlim=c(1,0), ylim=c(0,1), type="l")
#azért 1-től 0-ig, mert a specificitás az 1-szenzitivitás
#y tengely: TRR - True positive rate; szenzitivitás
#x tengelyen hivatalosan az FPR - False positive rate
#mi használtunk egy maci cselt, 1-től indítottuk az x tengelyt, onnan
#ment 0-ig, így az 1-FPR került rá, ami pedig a specificitás

#elég messze vagyunk a random klasszifikációtól, tehát van klasszifikációs ereje
#a modellnek
#erre tudunk képezni egy mutatót is, ez pedig az AUC
#a görbe alatti terület
#ennek az ajánlások szerint 0,8 fölött kell lennie, hogy sikeresnek
#ítéljük a klasszifikációt
#(akkor se leszünk szomorúak, ha 0,9 fölött van)
auc(ROC)
#ez egészen jó klasszifikáció

#csináljuk meg kézzel a feltételes valószínűségek számítását
#ML becsléssel megkapjuk a Béta paramétereket
#kiszámoljuk a logit értéket, ami a Béták és az X-ek lineáris kombinációja
#ez a pontbecslés
csod$logit <- predict(logit, data=csod)
#ilyen lehet esettanulmányban (nekünk kell kézzel kiszámolni)

#kiszámoljuk ebből az odds-ok értékét
#logit=ln(odds)
#odds=e^logit
csod$odds <- exp(csod$logit)

#feltételes valószínűség
#Px=odds/(1+odds)
csod$feltval <- csod$odds/(1+csod$odds)

#beépített függvénnyel
csod$predicted <- predict(logit, data=csod, type="response")