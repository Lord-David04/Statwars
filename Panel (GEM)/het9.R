setwd("C:/Users/csiko/Egyetem/5. félév/Panel")

#előző folytatása
pooled_Poi_v2 <- glm(ESET_03EV_FEKVO ~ OLTAS_03EV_ARANY + as.factor(IDOSZAK),
                  data=rota_szurt,
                  family=poisson(link="log"), offset = log(NEPESSEG_03EV))

pooled_Poi_v3 <- glm(ESET_03EV_FEKVO ~ OLTAS_03EV_ARANY + as.factor(IDOSZAK) +
                     OLTAS_03EV_ARANY*as.factor(IDOSZAK),
                     data=rota_szurt,
                     family=poisson(link="log"), offset = log(NEPESSEG_03EV))

pooled_Poi_v4 <- glm(ESET_03EV_FEKVO ~ OLTAS_03EV_ARANY + GDP_FO + as.factor(IDOSZAK) +
                       OLTAS_03EV_ARANY*as.factor(IDOSZAK),
                     data=rota_szurt,
                     family=poisson(link="log"), offset = log(NEPESSEG_03EV))

AIC(pooled_Poi, pooled_Poi_v2, pooled_Poi_v3, pooled_Poi_v4)
#pooled_Poi_v3
BIC(pooled_Poi, pooled_Poi_v2, pooled_Poi_v3, pooled_Poi_v4)
#ez is a v3-at mondja

summary(pooled_Poi_v3)

#együtthatók szignifikanciáját felülvizsgáljuk Bootstrap-pel
#hagyományos Bootstrap: sok-sok FAE minta az eredeti táblából azonos elemszámmal
#no way: az időpontok (t-k) nem függetlenek egymástól --> blokk Bootstrap

#1 blokk = 1 megye (keresztmetszeti dimenziója a panelnek) --> ezekből bootstrap
#egy almintába kiválasztottam 1 megyét, akkor hozom az összes évét

blokk_mintageneralo <- function(adatok, megye_id) {
  
  vizsgalt_megyek <- unique(unlist(adatok[,megye_id]))
  kivalasztott_megyek <- sample(vizsgalt_megyek, size = length(vizsgalt_megyek), replace = TRUE)
  
  bs_minta <- do.call(rbind, lapply(kivalasztott_megyek, function(megye) adatok[adatok[,megye_id]==megye,]))
  return(bs_minta)
}

teszt_minta <- blokk_mintageneralo(rota_szurt, "TERULET_LAKHELY")
str(teszt_minta)

str(rota_szurt$TERULET_LAKHELY)
str(rota_szurt[,"TERULET_LAKHELY"])
str(unlist(rota_szurt[,"TERULET_LAKHELY"]))

#Ha kiválasztottuk Somogy-megyét, akkor ott az összes év annyiszor, ahányszor ki lett választva
teszt_minta[teszt_minta$TERULET_LAKHELY=="Somogy megye",]

#függvény, ami a Poisson regresszió együtthatóit visszaadja
poi_reg <- function(adatok) {
  coef(glm(ESET_03EV_FEKVO ~ OLTAS_03EV_ARANY + as.factor(IDOSZAK) +
             OLTAS_03EV_ARANY*as.factor(IDOSZAK),
           data=rota_szurt,
           family=poisson(link="log"), offset = log(NEPESSEG_03EV)))
}

library(boot)

boot_eredmeny <- boot(data = rota_szurt,
                      statistic = poi_reg,
                      R = 1000,
                      sim = "parametric",
                      ran.gen = blokk_mintageneralo,
                      mle = "TERULET_LAKHELY")

colnames(boot_eredmeny$t) <- names(boot_eredmeny$t0)

boot_eredmeny$t

#Konfidencia intervallumok, pl. 99%-os megbízhatóság
boot.ci(boot_eredmeny, conf = 0.99, type = "perc", index = 2)
temp_ci <- boot.ci(boot_eredmeny, conf = 0.99, type = "perc", index = 5)
temp_ci$percent[,4:5]

#Minden konfidencia intervallum 1 táblába
konf_intervallumok <- do.call(rbind, lapply(1:6,
                      function(aktualis_index) boot.ci(boot_eredmeny, conf = 0.99,
                                                       type = "perc",
                                                       index = aktualis_index)$percent[,4:5]))
rownames(konf_intervallumok) <- names(boot_eredmeny$t0)
konf_intervallumok