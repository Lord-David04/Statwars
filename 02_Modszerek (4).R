# ÓRAI KÓDMINTÁK | Mit nézzek meg? Merre menjek tovább?
# RStudio: Ctrl + F a módszer nevére, majd a szükséges sorokat másold ki.
# Az A/B/C ágak közül válassz. A modell név mindig az éppen vizsgált becslést jelöli.
# data = saját tábla | data$Y = egy oszlop | X1, X2 = magyarázók | G, H = csoportok
# A képletekben Y ~ X1 + X2 mellé data=data kerül. A rendek, határok és dátumok példák.
# 1 Alapok | 2 Kapcsolatok | 3 OLS | 4 Logit | 5 Trend | 6 ARMA | 7 ARMAX | 8 VAR/VECM

# 1. ADATOK ÉS EGY VÁLTOZÓ ------------------------------------------------
# Beolvasás: válassz egy sort.
data <- read.csv2("adat.csv")
data <- read.csv("adat.csv")
library(readxl)
data <- read_excel("adat.xlsx")

# Milyen típusúak az oszlopok? Van hiány vagy feltűnő érték?
str(data)
summary(data)
sum(is.na(data$Y))
library(psych)
describe(data$Y)
hist(data$Y)
boxplot(data$Y)

# Ha a feladat normalitást kér
shapiro.test(data$Y)

# Ha egy megadott átlaghoz viszonyítasz, válassz irányt.
t.test(data$Y, mu=100, alternative="two.sided")
t.test(data$Y, mu=100, alternative="greater")
t.test(data$Y, mu=100, alternative="less")

# 2. KAPCSOLAT | milyen típusú a két változó? ------------------------------
# A | Két kategória: kereszttábla -> kapcsolat -> erősség
kereszt <- table(data$G, data$H)
prop.table(kereszt, 1)
chisq.test(kereszt)
library(questionr)
cramer.v(kereszt)

# B | Szám és kategória: csoportátlagok -> két vagy több csoport?
data$G <- as.factor(data$G)
aggregate(Y ~ G, data=data, FUN=mean)
# Két független csoport
t.test(Y ~ G, data=data, var.equal=FALSE, alternative="two.sided")
# Több csoport, azonos varianciák mellett
summary(aov(Y ~ G, data=data))

# C | Két szám: együttmozgás -> más változók kiszűrése
cor(data$Y, data$X1)
library(corrplot)
corrplot(cor(data[,c("Y","X1","X2")]))
library(ppcor)
round(pcor(data[,c("Y","X1","X2")])$estimate, 3)

# 3. FOLYTONOS Y | LINEÁRIS REGRESSZIÓ ------------------------------------
# 3.1 Alapmodell -> együtthatók, p-értékek, F, korrigált R-négyzet
modell <- lm(Y ~ X1 + X2, data=data)
summary(modell)
confint(modell)

# 3.2 Sok az átfedés az X-ek között? 5 felett nézd meg, 10 felett különösen.
library(car)
vif(modell)

# Ha több X ugyanazt méri, szóba jöhet a főkomponens-elemzés.
# Először nézd meg a magyarázott varianciát. Y ne legyen a bemenetben.
pc <- prcomp(data[,c("X1","X2")], center=TRUE, scale=TRUE)
summary(pc)
pc$rotation
data$PC <- pc$x[,1]
modell_pc <- lm(Y ~ PC, data=data)

# 3.3 Megfelelő a függvényforma? Kis p esetén vizsgáld meg a következő ágakat.
library(lmtest)
resettest(modell, power=2:3)

# A | Görbület -> négyzetes tag
bovitett <- lm(Y ~ X1 + I(X1^2) + X2, data=data)
# B | Csoportonként eltérő meredekség -> interakció
bovitett <- lm(Y ~ X1 + X2 + G + G*X1, data=data)
# C | Logaritmikus formák, csak pozitív értékeket logaritmizálj
loglin <- lm(log(Y) ~ X1 + X2, data=data)
linlog <- lm(Y ~ log(X1) + X2, data=data)
loglog <- lm(log(Y) ~ log(X1) + log(X2), data=data)
# D | Reciprok, ha X1 nem nulla
recip <- lm(Y ~ I(1/X1), data=data)

# 3.4 Azonos sorok és azonos Y mellett: megéri a bővítés?
# Wald csak egymásba ágyazott modellekre. Kisebb AIC/BIC kedvezőbb.
library(lmtest)
waldtest(modell, bovitett, test="F")
AIC(modell, bovitett)
BIC(modell, bovitett)
# Ha két együttható egyenlősége a kérdés
car::linearHypothesis(modell, "X1 = X2")

# 3.5 A választott modellt írd a modell helyére. Változik a hibák szórása?
library(lmtest)
bptest(modell)
library(skedastic)
white(modell, interactions=FALSE)
# Ha igen -> robusztus standard hibák
library(car)
coeftest(modell, vcov.=hccm(modell))

# 4. KATEGÓRIÁS Y | LOGIT -------------------------------------------------
# A | Y = 0/1 -> esélyhányados -> valószínűség -> besorolás
modell <- glm(Y ~ X1 + X2, data=data, family=binomial(link="logit"))
summary(modell)
exp(modell$coefficients)
library(DescTools)
PseudoR2(modell, "McFadden")
data$prob <- predict(modell, type="response")
data$becsles <- data$prob > 0.5
table(data$Y, data$becsles)

# Ha a küszöböt is választani kell -> ROC, AUC, Youden
library(pROC)
gorbe <- roc(data$Y, data$prob)
plot(gorbe)
auc(gorbe)
coords(gorbe, "best", ret="threshold", best.method="youden")

# B | Több rendezetlen kategória -> referencia -> változók együttes szerepe
library(nnet)
data$Y <- relevel(as.factor(data$Y), ref="A")
modell <- multinom(Y ~ X1 + X2, data=data)
exp(coef(modell))
library(lmtest)
lrtest(modell, "X1")

# 5. IDŐSOR | TREND, SZEZONALITÁS, SIMÍTÁS ---------------------------------
# Időrend, egyenletes időközök. A hiányzó dátumokat ne ugord át.
plot.ts(data$Y)
data$t <- 1:nrow(data)

# A | Determinisztikus trend: egyenes, görbült vagy exponenciális?
trend <- lm(Y ~ t, data=data)
trend <- lm(Y ~ t + I(t^2), data=data)
trend <- lm(log(Y) ~ t, data=data)
summary(trend)

# B | Negyedéves ismétlődés -> szezonális dummy a trend mellé
data$negyedev <- as.factor(quarters(as.Date(data$datum)))
modell <- lm(Y ~ t + negyedev, data=data)
summary(modell)
plot.ts(resid(modell))
# Ha a maradékban még látszik időbeli szerkezet -> 7. ARMAX.

# C | Felbontás havi példán. Negyedéves adatoknál frequency=4.
y <- ts(data$Y, start=c(2020,1), frequency=12)
plot(decompose(y, type="additive"))        # közel állandó kilengés
plot(decompose(y, type="multiplicative"))  # szinttel arányos, pozitív sor
plot(stl(y, s.window=7))                   # változó szezonalitás

# D | Ha simítás vagy töréspont a feladat
library(zoo)
data$MA4 <- rollmean(data$Y, k=4, fill=NA, align="right")
library(mFilter)
hp <- hpfilter(data$Y, freq=100, type="lambda")  # éves példa
library(strucchange)
tores <- breakpoints(data$Y ~ 1)
summary(tores)

# 5E. TREND- ÉS SZEZONSZŰRÉS | teljes órai STL-példa ------------------------
# 1. Időrendben, hiány nélkül, több mint két teljes periódussal.
# Havi: frequency=12. Negyedéves: frequency=4. Állítsd át a kezdő időpontot.
y <- ts(data$Y, start=c(2020,1), frequency=12)

# 2. Additív felbontás: Y = trend + szezonhatás + maradék
felbontas <- stl(y, s.window=7)
plot(felbontas)
data$trend <- felbontas$time.series[,"trend"]
data$szezon <- felbontas$time.series[,"seasonal"]

# 3. Trend kiszűrése -> szezonhatás + maradék
data$trendszurt <- y - data$trend

# 4. A trendtől ÉS a szezonalitástól megtisztított sor -> maradék
data$mindketto_szurt <- data$trendszurt - data$szezon
plot.ts(data$mindketto_szurt)
# Ha ezt modellezed tovább, a 6.1-ben erre a sorra ellenőrizd a stacionaritást.

# 5. Ha csak szezonszűrt adatot kérnek, az EREDETI sorból indulj -> trend + maradék
data$szezonszurt <- y - data$szezon
plot.ts(data$szezonszurt)
data$szezonszurt

# 6. EGY IDŐSOR | ARMA / ARIMA ---------------------------------------------
# 6.1 Először a SZINTET vizsgáld.
plot.ts(data$Y)
library(tseries)
adf.test(data$Y)
kpss.test(data$Y)

# A | ADF p < 0,05 és KPSS p >= 0,05 -> stacionárius lehet. Ugorj 6.2-re.
z <- data$Y

# B | Látható trend vagy ellentmondó eredmény -> trend mellett vizsgáld.
library(urca)
summary(ur.df(data$Y, type="trend", lags=10, selectlags="BIC"))
summary(ur.kpss(data$Y, type="tau"))
# Ha trendstacionárius -> trend leválasztása. A maradékot vizsgáld 6.2-ben.
data$t <- 1:nrow(data)
trend <- lm(Y ~ t, data=data)
z <- resid(trend)

# C | Egységgyök gyanúja -> első differencia, majd ellenőrizd újra.
z <- diff(data$Y)
# Pozitív sor százalékos változásához alternatíva: z <- diff(log(data$Y))
plot.ts(z)
tseries::adf.test(z)
tseries::kpss.test(z)
# Ha továbbra sem stacionárius, előbb nézd meg a trendet, szezont és töréseket.

# 6.2 Csak a kiválasztott stacionárius z sorral folytasd.
library(lmtest)
bgtest(z ~ 1, order=8)  # szintben ugyanez: bgtest(data$Y ~ 1, order=8)
acf(z)
pacf(z)
# Ha nincs érdemi autokorreláció, ne erőltesd az ARMA-tagokat.

# 6.3 Melyik rendet próbáld? A minták alapján válassz jelölteket.
ar2 <- arima(z, order=c(2,0,0))     # PACF 2 után levág
ma1 <- arima(z, order=c(0,0,1))     # ACF 1 után levág
arma11 <- arima(z, order=c(1,0,1))  # mindkettő lecseng
AIC(ar2, ma1, arma11)
BIC(ar2, ma1, arma11)
modell <- arma11  # ide írd a kiválasztott jelöltet

# Ha z szint vagy trendmaradék, ugorj 6.4-re.
# Ha z = diff(Y), az ARMA(1,1) megfelelője szinten ARIMA(1,1,1).
# Ezt az ágat válaszd, ha az eredeti szintet akarod előre jelezni.
# d=1 mellé az eredeti Y kell, különben kétszer differenciálsz.
library(forecast)
modell <- Arima(data$Y, order=c(1,1,1), include.constant=TRUE)  # drifttel

# 6.4 A választott modell jó? Maradt autokorreláció -> vissza 6.3-hoz.
library(lmtest)
coeftest(modell)
bgtest(resid(modell) ~ 1, order=8)
acf(resid(modell))
qqnorm(resid(modell))
qqline(resid(modell))
library(tseries)
jarque.bera.test(resid(modell))
# Ha ingadozik a volatilitás -> ARCH-hatás a maradékokon
library(FinTS)
ArchTest(resid(modell), lags=12)

# 6.5 Előrejelzés a becsült sor skáláján. Differencia esetén változást kapsz.
elore <- predict(modell, n.ahead=10)
elore$pred
# A forecast csomaggal alternatívaként
library(forecast)
plot(forecast(modell, h=10))

# 7. KÜLSŐ MAGYARÁZÓK | ARMAX ---------------------------------------------
# Azonos időszakokra vonatkozó numerikus X-ekkel dolgozz.
# 7.1 Előbb regresszió, utána a maradék vizsgálata.
detmodell <- lm(Y ~ X1 + X2, data=data)
maradek <- resid(detmodell)
plot.ts(maradek)
tseries::adf.test(maradek)
tseries::kpss.test(maradek)
library(lmtest)
bgtest(maradek ~ 1, order=8)

# 7.2 Ha stacionárius, de autokorrelált -> 6.2–6.3, z helyére maradek kerül.
# Ha például AR(2) adódik, becsüld együtt az eredeti Y-t és az X-eket.
modell <- arima(data$Y, order=c(2,0,0), xreg=as.matrix(data[,c("X1","X2")]))
coeftest(modell)
bgtest(resid(modell) ~ 1, order=8)

# 8. TÖBB IDŐSOR | VAR VAGY VECM -------------------------------------------
# 8.1 Mindkét sorra külön végezd el a 6.1-et. Két sor példája:
Z <- ts(data[,c("Y","X1")], frequency=4)
plot.ts(Z)

# A | Mindkettő stacionárius -> VAR szintben, ugorj 8.2-re.
W <- Z

# B | Mindkettő I(1) -> Johansen SZINTBEN. K a szint-VAR rendje.
library(urca)
jo <- ca.jo(Z, type="trace", ecdet="const", K=2)
summary(jo)
# Ha r=0 -> VAR a differenciákon. Ha r=1 -> ugorj 8.3-ra.
W <- diff(Z)

# 8.2 VAR -> késleltetés -> stabilitás -> maradékok -> Granger
library(vars)
VARselect(W)
modell <- VAR(W, p=2, type="const")  # 2 helyére a választott rend
summary(modell)
roots(modell)  # minden modulus 1 alatt legyen
serial.test(modell, lags.pt=5, type="PT.asymptotic")
# Ha maradt soros korreláció, vizsgáld felül a rendet.
causality(modell, cause="X1")$Granger
# Ha VAR-t választottál, ugorj 8.4-re.

# 8.3 VECM csak kointegráció esetén, az eredeti szintekből
# K=2 szintbeli késleltetés -> 1 differenciált késleltetés. Rang itt 1.
library(tsDyn)
vecmodell <- VECM(Z, lag=1, r=1, include="const", estim="ML")
summary(vecmodell)
library(vars)
modell <- vec2var(jo, r=1)

# 8.4 Egy sokk hatása -> impulzusválasz. Varianciafelbontás -> FEVD.
# Ortogonalizált sokkoknál a változók sorrendje számít.
library(vars)
plot(irf(modell, impulse="X1", n.ahead=10))
fevd(modell, n.ahead=10)
