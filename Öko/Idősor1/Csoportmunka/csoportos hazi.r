setwd("C:/Users/csiko/Egyetem/4. félév/Idősor1/Csoportmunka")
install.packages("eurostat")
library(eurostat)
install.packages("dplyr")
library(dplyr)
gdp_FI = get_eurostat("namq_10_gdp", filters = list(geo = "FI", na_item = "B1GQ", s_adj = "NSA", unit  = "CLV20_MEUR"), time_format = "date") %>% filter (time >= as.Date("1995-01-01")) %>%arrange(time)
gdp_FI = gdp_FI[,c("time", "values")]

#eredeti idősor
library(ggplot2)
png("finn_gdp.png", width = 800, height = 600)
ggplot(data = gdp_FI, aes(x = time, y = values))+
  geom_line(color = "dodgerblue3", linewidth = 1.2)+       
  labs(
    title = "Finn GDP Alakulása (1995 Q1 - 2025 Q4)",   
    subtitle = "Logdifferenciálás előtti nyers adatok", 
    x = "Év",                                        
    y = "GDP (Millió euró)")+
  theme_minimal()+
  theme(plot.title = element_text(face = "bold", size = 16),
        plot.subtitle = element_text(size = 12),
        axis.text = element_text(size = 10),
        axis.title = element_text(size = 12))
dev.off()

# Finn GDP logdifferencia előállítása
#logaritmizálás
gdp_FI$ln_gdp <- log(gdp_FI$values)
#differenciálás
gdp_FI$logdiff_gdp <- c(NA, diff(gdp_FI$ln_gdp))
#NA értékeket kiszűrjük
gdp_FI_logdiff <- na.omit(gdp_FI)

str(gdp_FI_logdiff)
#már Date formátumban van a dátum

#leíró statisztika
library(psych)
psych::describe(gdp_FI_logdiff$logdiff_gdp)

#ábra
library(ggplot2)
png("logdiff_gdp.png", width = 800, height = 600)
ggplot(data = gdp_FI_logdiff, aes(x = time, y = logdiff_gdp))+
  geom_hline(yintercept = 0, color = "black", linewidth = 0.8)+
  geom_line(color = "steelblue", linewidth = 0.8)+
  labs(
    title = "Finn GDP logdifferenciált értékei",   
    x = "Év",                                        
    y = "Logdifferenciált GDP")+
  theme_minimal()+
  theme(plot.title = element_text(face = "bold", size = 16),
        plot.subtitle = element_text(size = 12),
        axis.text = element_text(size = 10),
        axis.title = element_text(size = 12))
dev.off()
#láthatunk benne szezonalitást, trend nem nagyon látszik
#van néhány kiugró érték, 2008-as válság miatt például

#Box-Jenkins modellezés szerint járunk el
#megnézzük, hogy stacioner-e a folyamat
#ADF teszttel vizsgáljuk meg a stacionaritást
library(tseries)
gdp_FI <- na.omit(gdp_FI)
adf.test(gdp_FI$values)
#eredeti idősor nem stacioner
adf.test(gdp_FI_logdiff$logdiff_gdp)
#H0: egységgyök
#p-érték kisebb mint 1%, tehát H0-t el lehet vetni
#stacioner a folyamat
#viszont maradt még benne szezonalitás, kiugró érték
#tehát sztochasztikus modell esetén nem lesz fehérzaj a maradék!
#ezért először építeni kell egy determinisztikus modellt

#építünk egy determinisztikus modellt
#szezonális dummykat csinálunk először
gdp_FI_logdiff$t <- 1:nrow(gdp_FI_logdiff)
gdp_FI_logdiff$negyedev <- quarters(gdp_FI_logdiff$time)
gdp_FI_logdiff$q1_dummy <- ifelse(gdp_FI_logdiff$negyedev == "Q1", 1, 0)
gdp_FI_logdiff$q2_dummy <- ifelse(gdp_FI_logdiff$negyedev == "Q2", 1, 0)
gdp_FI_logdiff$q3_dummy <- ifelse(gdp_FI_logdiff$negyedev == "Q3", 1, 0)
#Q1-et választjuk referenciakategóriának, mert a Q1-es értékek
#jelentősen eltérnek a többitől negatívan
#jön a modell
modell1 <- lm(logdiff_gdp~t+q1_dummy+q2_dummy+q3_dummy, data=gdp_FI_logdiff)
summary(modell1)
#trend nem fog kelleni nekünk, mert ránézésre nincs benne
#és nem is szignifikáns
modell2 <- lm(logdiff_gdp~q1_dummy+q2_dummy+q3_dummy, data=gdp_FI_logdiff)
summary(modell2)
#Q2 nem szignifikáns, mert Q4-hez hasonló értékeket vesz fel
#2009 1. negyedévében van egy jelentős kiugrás negatív irányban
#ez a 2008-as pénzügyi válság következménye
#ezt egy dummy változóval magyarázzuk a determinisztikus modellben
gdp_FI_logdiff$neg_dummy <- ifelse(gdp_FI_logdiff$time == as.Date("2009-01-01"), 1, 0)
modell3 <- lm(logdiff_gdp~q1_dummy+q2_dummy+q3_dummy+neg_dummy, data=gdp_FI_logdiff)
summary(modell3)
#ez is szignifikáns, maradhat a modellben
#megnézzük a maradékát
png("maradek3.png", width = 600, height = 400)
ggplot(gdp_FI_logdiff, aes(x = time, y = resid(modell3)))+
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", size=1)+
  geom_line(color="black", size=0.8)+
  labs(
    title = "Modell 3 maradéktagja",
    x = "Év",
    y = "Reziduum")+
  theme_minimal()+
  theme(plot.title = element_text(face = "bold", size = 16),
        axis.title = element_text(size = 12))
dev.off()
#nagyjából 0 körül ingadozik, állandó szórással, de van egy kis probléma
#a 100. megfigyelés környékén (2020-2021), ez a COVID-nak tudható be
#készítünk egy modellt covid dummyval
gdp_FI_logdiff$covid1_dummy <- ifelse(gdp_FI_logdiff$time == as.Date("2020-04-01"), 1, 0)
gdp_FI_logdiff$covid2_dummy <- ifelse(gdp_FI_logdiff$time == as.Date("2020-07-01"), 1, 0)
#fehérzaj-e a maradéktag?
modell4 = lm(logdiff_gdp~q1_dummy+q2_dummy+q3_dummy+neg_dummy+covid1_dummy+covid2_dummy, data = gdp_FI_logdiff)
summary(modell4)
maradek = resid(modell4)
#megnézzük az ábrát
png("maradek4.png", width = 600, height = 400)
ggplot(gdp_FI_logdiff, aes(x = time, y = resid(modell4)))+
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", size=1)+
  geom_line(color="black", size=0.8)+
  labs(
    title = "Modell 4 maradéktagja",
    x = "Év",
    y = "Reziduum")+
  theme_minimal()+
  theme(plot.title = element_text(face = "bold", size = 16),
        axis.title = element_text(size = 12))
dev.off()
#ez már stacionernek tűnik
adf.test(maradek)
#maradéktag stacioner az adf teszt szerint, tehát építhetünk rá
#ARMA modelleket
#fehérzaj-e a maradéktag?
library(lmtest)
bgtest(maradek~1, order=8)
#H0-t elvetjük
#8 késleltetésig van autokorreláció
#maradt még információ a maradéktagban
#nézzünk ARMA modelleket a maradéktagra, majd Akaike, Schwarz
#segítségével hasonlítsuk össze a kapott ARMA modelleket

#stacioner folyamatra ARMA(p,q) modellt építünk
#nézzük meg a maradékra a korrelogramot
png("korrelogram.png", width = 600, height = 400)
par(mfrow=c(2,1))
acf(maradek, main="ACF")
pacf(maradek, main="PACF")
dev.off()
#ez alapján semmit nem tudunk megállapítani

#megnézzük az összes lehetséges ARMA specifikációt ARMA(3,3)-ig
library(lmtest)
library(tseries)
#létrehozunk egy üres data framet, ide kerülnek majd a specifikációk,
#a Breusch-Godfrey tesztek és a Jarque-Berra tesztek p-értékei
eredmenyek <- data.frame(
  Modell = character(),
  BG_p_ertek = numeric(),
  JB_p_ertek = numeric())
#listában definiáljuk a specifikációkat
specifikaciok <- list(
  "AR(1)" = c(1, 0, 0),
  "AR(2)" = c(2, 0, 0),
  "AR(3)" = c(3, 0, 0),
  "MA(1)" = c(0, 0, 1),
  "MA(2)" = c(0, 0, 2),
  "MA(3)" = c(0, 0, 3),
  "ARMA(1,1)" = c(1, 0, 1),
  "ARMA(1,2)" = c(1, 0, 2),
  "ARMA(1,3)" = c(1, 0, 3),
  "ARMA(2,1)" = c(2, 0, 1),
  "ARMA(2,2)" = c(2, 0, 2),
  "ARMA(2,3)" = c(2, 0, 3),
  "ARMA(3,1)" = c(3, 0, 1),
  "ARMA(3,2)" = c(3, 0, 2),
  "ARMA(3,3)" = c(3, 0, 3))
#csinálunk egy for ciklust
for (nev in names(specifikaciok)) {
  
  rend <- specifikaciok[[nev]]
  
  #modell becslése és maradéktagot kimentése
  modell <- arima(maradek, order = rend)
  maradektagok <- resid(modell)
  
  #tesztek lefuttatása
  bg_teszt <- bgtest(maradektagok ~ 1, order = 8)
  jb_teszt <- jarque.bera.test(maradektagok)
  
  #készítünk mindig egy új data frame sort
  kiserlet <- data.frame(
    Modell = nev,
    BG_p_ertek = round(bg_teszt$p.value, 4),
    JB_p_ertek = round(jb_teszt$p.value, 4))
  
  #hozzáadjuk ezt a táblázathoz
  eredmenyek <- rbind(eredmenyek, kiserlet)}
#táblázat megjelenítése
print(eredmenyek)
#kimentjük az eredményeket
library(stargazer)
stargazer(eredmenyek, 
          type = "html",
          summary = FALSE,
          rownames = FALSE,
          title = "ARMA Modellek Diagnosztikai Tesztjei",
          digits = 4,
          out = "arma_tesztek.html")
#ez alapján az ARMA(2,2) és ARMA(3,3) maradéktagja NWN (normális eloszlású fehérzaj)
arma22 <- arima(maradek, order=c(2,0,2))
arma33 <- arima(maradek, order=c(3,0,3))
#ezek közül Akaike és Schwarz kritérium alapján választunk
AIC(arma22, arma33) #Akaike ARMA(2,2)-nél -728,72; ARMA(3,3)-nál -724,23
BIC(arma22, arma33) #Schwartz ARMA(2,2)-nél -711,85; ARMA(3,3)-nál -701,73
#ARMA(2,2)-t mondja az Akaike és a Shchwarz is
#ezt választjuk, most már lehet előrejelezni

#ARMAX modell, egy lépésben
#time series objektummá alakítjuk a logdifferenciázott gdp-t
gdp_ts <- ts(gdp_FI_logdiff$logdiff_gdp, 
             start = c(1995, 2),
             frequency = 4)
multbeli_matrix <- as.matrix(gdp_FI_logdiff[, c("q1_dummy", "q2_dummy", "q3_dummy", 
                                                "neg_dummy", "covid1_dummy", "covid2_dummy")])
armax22 <- Arima(gdp_ts, order=c(2,0,2),
        xreg=multbeli_matrix)
#kimentjük a végső modell paramétereit
library(stargazer)
stargazer(armax22,
          type = "html",
          title = "ARMAX modell regressziós együtthatói",
          digits = 3,
          out = "armax_modell.html")

#előrejelzés
#In-sample előrejelzés
library(forecast)
gdp_FI_logdiff$becsult_gdp <- as.numeric(fitted(armax22))
#megcsináljuk az ábrát
library(ggplot2)
png("insample.png", width = 800, height = 600)
ggplot(data = gdp_FI_logdiff, aes(x = time))+
  geom_line(aes(y = logdiff_gdp, color = "Tényleges adat"), linewidth = 1)+
  geom_line(aes(y = becsult_gdp, color = "ARMAX becslés"), linewidth = 0.8)+
  scale_color_manual(
    name = "Jelmagyarázat:",
    values = c("Tényleges adat" = "dodgerblue3", "ARMAX becslés" = "red"),
    breaks = c("Tényleges adat", "ARMAX becslés"))+
  labs(
    title = "In-sample előrejelzés (Tényleges vs. Becsült)",
    subtitle = "Az ARMAX(2,2) modell illeszkedése az eredeti logdifferenciált adatokra",
    x = "ÉV",
    y = "Logdifferencia")+
  theme_minimal()+
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 12))
dev.off()

#Out-of-sample előrejelzés
#megadjuk, hogy a következő 4 időpontban milyen értékeket vesznek fel a dummyk
jovobeli_dummyk <- data.frame(
  q1_dummy     = c(1, 0, 0, 0), # 1. lépés lesz Q1
  q2_dummy     = c(0, 1, 0, 0), # 2. lépés lesz Q2
  q3_dummy     = c(0, 0, 1, 0), # 3. lépés lesz Q3
  neg_dummy    = rep(0, 4),     # Reméljük nem lesz negatív sokk a jövőben
  covid1_dummy = rep(0, 4),     # Nincs Covid
  covid2_dummy = rep(0, 4))     # Nincs Covid
jovobeli_matrix <- as.matrix(jovobeli_dummyk)
#megcsináljuk az előrejelzést
elorejelzes <- predict(armax22, n.ahead = 4, newxreg = jovobeli_matrix)
#jövőbeli dátumok generálása
utolso_datum <- max(gdp_FI_logdiff$time)
utolso_ertek <- tail(gdp_FI_logdiff$logdiff_gdp, 1)
jovo_datumok <- seq(from = utolso_datum, by = "3 months", length.out = 5)[-1]
#data frame-be betesszük a dátumokat és előrejelzett értékeket
pred_df <- data.frame(
  time = jovo_datumok,
  ertek = as.numeric(elorejelzes$pred))
#összekötjük a múltat és a jövőt
atvezeto_sor <- data.frame(time = utolso_datum, ertek = utolso_ertek)
pred_df <- rbind(atvezeto_sor, pred_df)
#megcsináljuk az ábrát
library(ggplot2)
png("outofsample.png", width = 800, height = 600)
ggplot(data = gdp_FI_logdiff, aes(x = time))+
  geom_line(aes(y = logdiff_gdp, color = "Tényleges múlt"), linewidth = 1)+
  geom_line(data = pred_df, aes(y = ertek, color = "Előrejelzés (4 negyedév)"), linewidth = 1.2)+
  scale_color_manual(
    name = "Jelmagyarázat:",
    values = c("Tényleges múlt" = "dodgerblue3", "Előrejelzés (4 negyedév)" = "red"),
    breaks = c("Tényleges múlt", "Előrejelzés (4 negyedév)"))+
  labs(
    title = "Out-of-sample előrejelzés (ARMAX 2,2)",
    subtitle = "A következő 4 negyedév pontbecslése",
    x = "Év",
    y = "Logdifferencia")+
  theme_minimal()+
  theme(plot.title = element_text(face = "bold", size = 16),
        plot.subtitle = element_text(size = 12),
        axis.text = element_text(size = 10),
        axis.title = element_text(size = 12))
dev.off()