setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

library(mctest)
library(quantreg)

Balaton <- read.csv2("Balaton.csv")

#1.
modell <- lm(vend_ej~lakos+lakas+szinhaz, data=Balaton)
eigprop(modell)
#58.67

#2.
#lakos

#3.
rq_mod <- rq(vend_ej~lakos+lakas+szinhaz, data=Balaton, tau=0.5)
summary(rq_mod)
#-48.14

#4.
rq_mod2 <- rq(vend_ej~lakos+lakas+szinhaz, data=Balaton, tau=0.9)
summary(rq_mod2)$coefficient
#-74.40

#5.
summary(rq_mod2, se="rank")
#197.44