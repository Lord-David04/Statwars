setwd("C:/Users/csiko/Egyetem/5. félév/Panel")

rota_fekvo <- readxl::read_excel("ROTA_PANEL.xlsx", sheet="MASODIK_SZURES_FEKVO")

#magyar megyék 2015-2020 között
#ROTA vírus: fekvőbetegek száma 0-3 éves kor között --> ESET_03_EV_FEKVO
#--> célváltozó (Y)

#Magyarázóváltozók: OLTAS_03_EV_ARANY --> 2018-2020 + GDP/fő
#2017-től visszafelé itt nincsenek adatok

#0) pooled Poisson regresszió

#Esetszám = Y --> diszkrét változó, felső korlát: népesség (binomiális eloszlás)
#Mégis Poisson (lambda) eloszlással modellezük: feltesszük, hogy
#a népesség "elég nagy"

#Y ~ Poi(lambda_it)

#log(lambda_it) = B0 + B1*oltas + B2*GDP

pooled_Poi <- glm(ESET_03EV_FEKVO ~ OLTAS_03EV_ARANY + GDP_FO, data=rota_fekvo,
                  family=poisson(link="log"))
summary(pooled_Poi)

#log(lambda_it) = 3.7 - 0.0155*oltas + 0.00004*GDP
exp(pooled_Poi$coefficients)
#változatlan GDP mellett a +1%-nyi átoltott az átlagos esetszámot 2%-kal csökkenti

rota_szurt <- rota_fekvo[rota_fekvo$IDOSZAK>=2018,]

pooled_Poi <- glm(ESET_03EV_FEKVO ~ OLTAS_03EV_ARANY + GDP_FO, data=rota_szurt,
                  family=poisson(link="log"))
summary(pooled_Poi)

#együtthatóbecslés: maximum likelihood
#a megfigyelt minta milyen regressziós paraméterek (együtthatók) mellett
#a legvalószínűbb egy FAE mintavétel esetén

#likelihood fv. = az adott paraméterek mellett milyen valószínű a megfigyelt minta
parameterek <- pooled_Poi$coefficients

#az adott paraméterek mellett milyen valószínű az 1. megfigyelés
rota_szurt$ESET_03EV_FEKVO[1]

lambda_1 <- predict(pooled_Poi, newdata=rota_szurt[1,], type="response")
lambda_1
vsz_1 <- dpois(x = rota_szurt$ESET_03EV_FEKVO[1],
               lambda = lambda_1)
vsz_1

osszes_vsz <- dpois(x = rota_szurt$ESET_03EV_FEKVO,
                    lambda = predict(pooled_Poi,
                                     newdata=rota_szurt,
                                     type="response"))
osszes_vsz

likelihood_ertek <- prod(osszes_vsz)
likelihood_ertek

log_likelihood <- sum(log(osszes_vsz))
log_likelihood
#--> maximum likelihood: ebben a regresszióban ezeken az adatokon
#ez a legnagyobb log-valószínűség, amit el lehet érni

#IC-k --> -(log-likelihood) + f(p) --> min

#offset --> olyan változó a regresszióban, aminek nincs együtthatója
#pl.: log(népesség)

#log(lambda_it) = B0 + B1*oltas + B2*GDP + log(népesség)
#log(lambda_it/népesség) = B0 + B1*oltas + B2*GDP

pooled_Poi <- glm(ESET_03EV_FEKVO ~ OLTAS_03EV_ARANY + GDP_FO + as.factor(IDOSZAK),
                  data=rota_szurt,
                  family=poisson(link="log"), offset = log(NEPESSEG_03EV))
summary(pooled_Poi)

exp(pooled_Poi$coefficients)