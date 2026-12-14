setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1/Házi")

#Eurostat adatsor letöltése
install.packages("eurostat")
library(eurostat)
install.packages("knitr")
library(knitr)
toc <- get_eurostat_toc()
kable(tail(toc))
kable(head(search_eurostat("greenhouse gases")))
search_results <- search_eurostat("Air emissions accounts for greenhouse gases by NACE Rev. 2 activity - quarterly data",
                                  type = "dataset")
id <- search_results$code[1]
print(id)
gases <- get_eurostat(id="env_ac_aigg_q", 
                      filters = list(geo="AT", s_adj="NSA", nace_r2="TOTAL_HH",
                                     unit="T_HAB", airpol="GHG"),
                      time_format = "raw", stringsAsFactors = TRUE)
gases$time <- as.character(gases$time)
gases_data <- gases[gases$time >= "2015-Q1", ]
gases_data <- gases_data[, c("time", "values")]
#időformátum átalakítása
idosor_szoveg <- as.character(gases_data$time)
library("stringr")
idosor_szoveg <- str_replace_all(negyedev,
                            c("-Q1"="-01-01",
                              "-Q2"="-04-01",
                              "-Q3"="-07-01",
                              "-Q4"="-10-01"))
#az str_replace_all függvény megírásához használtam AI-t
gases_data$time <- as.Date(idosor_szoveg)

#Idősor ábra
library(ggplot2)
png("kibocsatas.png", width = 800, height = 600)
ggplot(gases_data, aes(x=time, y=values))+geom_line(color="black", size=1)+
  labs(
    x="Év",
    y="Kibocsátás mértéke (tonna/fő)",
  )+theme_minimal()+theme(
      axis.title = element_text(size = 16))              
dev.off()
#láthatunk benne egy csökkenő trendet, illetve szezonalitást is
#negyedéves adatok, ezért negyedéves a szezonalitás
#2020 környékén látható egy strukturális törés is, ezután változik
#a szezonalitás mértéke és a trend is egyértelműbben csökkenő lesz
#a szezonalitás additívnak tűnik, a vizsgált időszakban 4. és 1. negyedévben
#jellemzően magasabb az üvegházhatású gátok kibocsátása Ausztriában,
#mint a 2. és 3. negyedévekben

#STL dekompozíció
#megnézzük, hogyan lehet az idősort komponenseire bontani
#time series objektummá alakítjuk az idősort
gases_data_TS <- ts(gases_data$values, frequency = 4)
plot(gases_data_TS)
STL_dekomp <- stl(gases_data_TS, s.window=7)
png("stl.png", width = 800, height = 600)
plot(STL_dekomp, col = "black", lwd = 2)
dev.off()

#Modellezés
#a trend lineárisnak tűnik
#az 1. modellben lineáris trend és additív szezonalitás lesz
gases_data$t <- 1:nrow(gases_data)
gases_data$negyedev <- quarters(gases_data$time)
gases_data$negyedev <- as.factor(gases_data$negyedev)
#additív szezonalitásnál kontrasztkódolás kell
contrasts(gases_data$negyedev)
kontrasztmatrix <- contr.sum(4)
rownames(kontrasztmatrix) <- rownames(contrasts(gases_data$negyedev))
colnames(kontrasztmatrix) <- c("Q1", "Q2", "Q3")
kontrasztmatrix
contrasts(gases_data$negyedev) <- kontrasztmatrix
contrasts(gases_data$negyedev)
#első modell
modell1 <- lm(values~t+negyedev, data=gases_data)
summary(modell1)
round(modell1$coefficients,5)
#próbáljunk ki egy kvadratikus trendet
modell2 <- lm(values~t+I(t^2)+negyedev, data=gases_data)
summary(modell2)
round(modell2$coefficients,5)
#csinálunk egy modellt strukturális töréssel
#felbontjuk 2 szakaszra az idősort kézzel
gases_data$szakasz <- "1. szakasz"
gases_data$szakasz[gases_data$time>="2020-04-01"] <- "2. szakasz"
gases_data$szakasz <- as.factor(gases_data$szakasz)
#megnézzük beépített függvénnyel a töréspontokat
library(strucchange)
toresek <- breakpoints(gases_data$values~1)
length(toresek$breakpoints)
gases_data$time[toresek$breakpoints[1]]
#2020 Q1-et adja így, ez az első szakasz utolsó megfigyelése
#tehát a 2. szakasz első megfigyelése 2020 Q2
#korábban is ezt gondoltuk
#megcsináljuk a modellt, a t és szakasz közti interakcióval
modell3 <- lm(values~t+szakasz+t*szakasz+negyedev, data=gases_data)
summary(modell3)
round(modell3$coefficients,5)
#végső modell együtthatóinak kimentése
library(stargazer)
stargazer(modell3,
          type = "html",
          title = "Végső modell regressziós együtthatói",
          digits = 3,
          out = "végső_modell.html")
#modellek illeszkedése grafikusan
png("specifikacio.png", width = 800, height = 600)
ggplot(gases_data, aes(x=time))+
  geom_line(aes(y=values, color="Eredeti idősor"), size=1)+
  geom_line(aes(y=modell1$fitted.values, color="Lineáris trend"), size=1, linetype="dashed")+
  geom_line(aes(y=modell2$fitted.values, color="Kvadratikus trend"), size=1, linetype="dashed")+
  geom_line(aes(y=modell3$fitted.values, color="Trendtörés"), size=1)+
  scale_color_manual(values = c(
    "Eredeti idősor" = "black",
    "Lineáris trend" = "red2",
    "Kvadratikus trend" = "dodgerblue3",
    "Trendtörés" = "forestgreen"))+
  labs(
    x = "Év",
    y = "Kibocsátás (tonna/fő)",
    color = "Modell")+
  theme_minimal()+
  theme(
    axis.title = element_text(size=16),
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 14))
dev.off()

#Modellszelekció
#SSE-hibák négyzetösszege
sse_modell1 <- sum(modell1$residuals^2)
sse_modell2 <- sum(modell2$residuals^2)
sse_modell3 <- sum(modell3$residuals^2)
#Se^2-korrigált reziduális szórásnégyzet és Se-korrigált reziduális szórás
nevezo1 <- nrow(gases_data)-4-1
se2_modell1 <- sse_modell1/nevezo1
se_modell1 <- sqrt(se2_modell1)
nevezo2 <- nrow(gases_data)-5-1
se2_modell2 <- sse_modell2/nevezo2
se_modell2 <- sqrt(se2_modell2)
nevezo3 <- nrow(gases_data)-6-1
se2_modell3 <- sse_modell3/nevezo3
se_modell3 <- sqrt(se2_modell3)

#Maradéktag vizsgálata
#ábrázolás
png("reziduum.png", width = 600, height = 400)
ggplot(gases_data, aes(x=time, y=modell3$residuals))+
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", size=1)+
  geom_line(color="black", size=0.8)+
  labs(
    x = "Év",
    y = "Reziduum (tonna/fő)")+
  theme_minimal()+
  theme(axis.title = element_text(size = 12))
dev.off()
#Breusch-Godfrey teszttel megnézzük, hogy fehérzaj-e
library(lmtest)
bgtest(modell3, order=4)
#4 késleltetésig nézzük, mert negyedéves adatok
#p-érték 56,25%, tehát 4 késleltetésig nincs autokorreláció
#a maradéktag fehérzaj folyamatnak tekinthető, ezért a modell
#minden mintázatot megfog az idősorból