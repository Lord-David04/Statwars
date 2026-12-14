setwd("C:/Users/csiko/Egyetem/5. félév/Többvált")

library(readxl)
library(mctest)
library(haven)
library(psych)
library(ggcorrplot)
library(pls)
library(Metrics)
library(quantreg)
FAT <- read_excel("FAT_Data.xlsx")

#1.
modell1 <- lm(Fat~.,data=FAT)
summary(modell1)
#0.749
#4 változó szignifikáns

#2.
which.max(abs(residuals(modell1)))
#224-es megfigyelésnél
#10.2573

#3.
diag_ind <- imcdiag(modell1)
diag_ind
#Weight változó
#33.7869
#10-est meghaladja: 5 változó
#5-öst meghaladja: 6 változó

#4.
vd <- eigprop(modell1)
max(vd$ci)
#328.2372
omcdiag(modell1)$odiags
vd$pi
which(vd$pi[which.max(vd$ci),-1]>0.5)
#Weight és Hip

#5.
PCA_adat <- principal(FAT[,2:15], nfactors=2, rotate="none")
FAT$PC1 <- PCA_adat$scores[,1]
FAT$PC2 <- PCA_adat$scores[,2]
PCR_modell <- lm(Fat~PC1+PC2, data=FAT)
summary(PCR_modell)
#0.5736
#4.9697

#6.
rq_modell <- rq(Fat~.-PC1-PC2, data=FAT, tau=0.5)
sum(abs(residuals(rq_modell)<=10^-7))
#135 megfigyelésé
sum(residuals(rq_modell)>0)
#132
sum(residuals(rq_modell)<0)
#120

#7.
sum(abs(residuals(rq_modell)))
#789.8275
rq_modell$rho
#394.9138

#8.
diff_pred <- abs(predict(modell1)-predict(rq_modell))
diff_pred
which.max(diff_pred)
#39. mefigyelés
max(diff_pred)
#4.5296

#9.
X_akt <- FAT[,-1]
