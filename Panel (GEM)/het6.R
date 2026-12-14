setwd("C:/Users/csiko/Egyetem/5. félév/Panel")

paneladatok <- read.csv("wagepan.csv")

#Korábbi béregyenlet, 1 késleltetéses dinamikus panelmodellel, egylépcsős becslés

library(plm)
library(lmtest)
egylep_gmm <- pgmm(lwage~lag(lwage,1)+exper+hours+married+union | lag(lwage, 2:99),
                  data=paneladatok,
                  index=c("id", "year"),
                  effect="individual",
                  transformation='d',
                  model="onestep")
?pgmm
#black és hisp és educ miatt szinguláris mátrixot kapunk (időben állandó magy változók)
#plm nem lepődött meg ezen, csak nem használta fel szimplán
summary(egylep_gmm)

#Wald teszt az együtthatókra, ez a klasszikus F-próba álruhában
#H0: minden együttható = 0 a sokaságban --> minden szok szinten elvethető H0

#Reziduális autokorrel teszt: idioszinkratikus autokorrel epsilon_it-re
#a bérek logaritmusa elsőrendben minden szok szinten autokorrelált, de másodrendben
#1%-on már nem --> 1%-on már megkockáztatható, hogy Arellano-Bond féle
#instrumentumok "jók"

#Sargan teszt: instrumentumok számát vizsgálja
#H0: instrumentumok száma megfelelő (nem túlparaméterezett a modell)
#H1: túl sok instrumentumunk van (túlparaméterezett a modell)
#minden szok szignifikanciaszinten H1

#Kalapáljunk: csökkentsük az instrumentumok számát + kétlépcsős becslés

ketlep_gmm <- pgmm(lwage~lag(lwage,1)+exper+hours+married+union | lag(lwage, 2:3),
                   data=paneladatok,
                   index=c("id", "year"),
                   effect="individual",
                   transformation='d',
                   model="twosteps")
summary(ketlep_gmm)

coeftest(ketlep_gmm, vcov. = vcovHC(ketlep_gmm, method="arellano"))