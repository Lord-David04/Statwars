# PRÓBÁK | Ctrl + Enter a kijelölt blokkon. A fájl példatár, ne futtasd egyben.
# data a saját táblád. Y, X1, X2 numerikus, G és H csoport, D bináris (0/1).
# p < 0,05 esetén elvetjük H0-t, egyébként nem vetjük el. Ez nem igazolja H0-t.
# Az idősort időrendben, egyenletes időközökkel, hiányok nélkül add meg.
# A csomaglista csak ellenőrzés. Telepítéshez internet és jogosultság kell.
csomagok <- c("tseries","lmtest","sandwich","car","skedastic","FinTS","vars","urca","nnet")
hianyzik <- setdiff(csomagok, rownames(installed.packages()))
print(hianyzik)
# if (length(hianyzik)) install.packages(hianyzik)

# Shapiro–Wilk | 3–5000 érvényes megfigyelés
# H0: Y normális eloszlású.
# H1: Y eloszlása eltér a normálistól.
library(stats)
shapiro.test(data$Y)

# Khi-négyzet függetlenségvizsgálat | ellenőrizd a várt gyakoriságokat
# H0: G és H függetlenek.
# H1: G és H között van kapcsolat.
library(stats)
kereszt <- chisq.test(table(data$G,data$H))
kereszt
kereszt$expected

# Egyutas ANOVA
# H0: Az összes csoportátlag azonos.
# H1: Legalább két csoport átlaga különbözik.
library(stats)
summary(aov(Y ~ factor(G), data=data))

# 1. KERESZTMETSZETI ÖKONOMETRIA --------------------------------------------

# 1.0 | OLS-modell a következő próbákhoz
library(stats)
modell <- lm(Y ~ X1 + X2, data = data)

# 1.1 | Jarque–Bera – a regressziós hibák normalitása
# H0: A hibák normális eloszlásúak.
# H1: A hibák eloszlása eltér a normálistól ferdeségben vagy csúcsosságban.
library(tseries)
jarque.bera.test(residuals(modell))

# 1.2 | Jarque–Bera – ha magának az Y változónak az eloszlása a kérdés
# H0: Y normális eloszlású.
# H1: Y ferdesége vagy csúcsossága eltér a normális eloszlásétól.
library(tseries)
jarque.bera.test(na.omit(data$Y))

# 1.3 | Breusch–Pagan – heteroszkedaszticitás, studentizált változat
# H0: A feltételes hibavariancia állandó (homoszkedaszticitás).
# H1: A hibavariancia összefügg legalább egy vizsgált magyarázó változóval.
library(lmtest)
bptest(modell, studentize = TRUE)

# 1.4 | Egyedi t-próbák – minden együtthatóra külön
# H0: Az adott béta = 0.
# H1: Az adott béta eltér nullától.
library(lmtest)
coeftest(modell)

# 1.5 | Egyedi próbák HC3 robusztus standard hibával, független megfigyeléseknél
# H0: Az adott béta = 0.
# H1: Az adott béta eltér nullától.
library(sandwich)
library(lmtest)
coeftest(modell, vcov. = vcovHC(modell, type = "HC3"))

# 1.6 | F-próba – a magyarázó változók együttes szignifikanciája
# H0: Az összes meredekségi együttható nulla.
# H1: Legalább egy meredekségi együttható eltér nullától.
# A hagyományos F-próba p-értéke a kimenet utolsó sorában van.
library(stats)
summary(modell)


# 1.8 | Multikollinearitás – diagnosztikai mutatók, nincs H0, H1 vagy p-érték
# Egy szabadságfokú X-eknél VIF >= 5 vagy tolerancia <= 0,20 esetén ellenőrizd
# az átfedést. VIF >= 10 vagy tolerancia <= 0,10 erősebb figyelmeztetés.
library(car)
v <- vif(modell)
if (is.matrix(v)) print(v) else print(cbind(VIF = v, tolerancia = 1/v))

# 1.9 | White-próba a tanórai négyzetes változatban
# H0: A feltételes hibavariancia állandó.
# H1: A variancia függ valamely X-től vagy négyzetétől.
library(skedastic)
white(modell, interactions=FALSE)

# 1.10 | Wald-próba egymásba ágyazott modellekre, azonos sorokon
# H0: A bővítés összes új együtthatója nulla.
# H1: Legalább egy új együttható eltér nullától.
library(lmtest)
szuk <- lm(Y ~ X1, data=model.frame(modell))
waldtest(szuk, modell, test="F")
# Ugyanerre a klasszikus részleges F-próba: anova(szuk, modell)

# 1.11 | Lineáris korlátozás
# H0: X1 és X2 együtthatója azonos.
# H1: A két együttható különbözik.
library(car)
linearHypothesis(modell, "X1 = X2")

# 1.12 | Likelihood-arány próba bináris logitnál
# H0: Az X2-höz tartozó együttható nulla.
# H1: Az X2-höz tartozó együttható nem nulla.
library(lmtest)
minta <- na.omit(data[c("D","X1","X2")])
lrtest(glm(D~X1, binomial(), data=minta), glm(D~X1+X2, binomial(), data=minta))

# 1.13 | Multinomiális logit, G legalább három kategóriával
# H0: Az X2-höz tartozó összes együttható nulla.
# H1: Legalább egy kategóriában eltér nullától.
library(nnet)
minta <- na.omit(data[c("G","X1","X2")])
anova(multinom(factor(G)~X1, data=minta, trace=FALSE),
      multinom(factor(G)~X1+X2, data=minta, trace=FALSE), test="Chisq")

# 2. IDŐSOROS ÖKONOMETRIA ----------------------------------------------------
# data$Y időrendben, azonos időközönként, hiányzó értékek nélkül szerepeljen.
# Ha az arma_tseries.R eredményét használod, a következő sorral veheted át:
# data <- data.frame(Y = eredmeny$sorok$szint)

# 2.1 | ADF – egységgyök, konstanssal és lineáris trenddel
# H0: Y egységgyököt tartalmaz.
# H1: Y stacionárius lehet determinisztikus trend körül.
library(tseries)
adf.test(data$Y, alternative = "stationary")

# 2.2 | KPSS – szintstacionaritás
# H0: Y állandó átlag körül stacionárius.
# H1: Y nem szintstacionárius.
library(tseries)
kpss.test(data$Y, null = "Level")

# 2.3 | KPSS – trendstacionaritás
# H0: Y determinisztikus lineáris trend körül stacionárius.
# H1: Y nem trendstacionárius.
library(tseries)
kpss.test(data$Y, null = "Trend")

# 2.4 | ADF – első differencia
# H0: Az első differencia egységgyököt tartalmaz.
# H1: Az első differencia stacionárius lehet determinisztikus trend körül.
library(tseries)
adf.test(diff(data$Y), alternative = "stationary")

# 2.5 | KPSS – első differencia
# H0: Az első differencia szintstacionárius.
# H1: Az első differencia nem szintstacionárius.
library(tseries)
kpss.test(diff(data$Y), null = "Level")

# 2.6 | Ljung–Box – stacionárius sor autokorrelációja
# H0: Az első 10 autokorreláció mind nulla.
# H1: Közülük legalább egy eltér nullától.
# Ha az első differencia stacionárius, használj diff(data$Y)-t.
library(stats)
Box.test(data$Y, lag = 10, type = "Ljung-Box")

# 2.7 | ARMA/ARIMA becslése a következő próbákhoz – a rendek csak példák
# d = 0 stacionárius szintnél, d = 1 ha egyszer kell differenciálni.
library(stats)
p <- 1
d <- 0
q <- 1
idosor_modell <- arima(data$Y, order = c(p, d, q))

# 2.8 | AR- és MA-együtthatók egyedi, közelítő z-próbái
# H0: Az adott együttható nulla.
# H1: Az adott együttható eltér nullától.
library(lmtest)
coeftest(idosor_modell, df = Inf)

# 2.9 | Ljung–Box – maradt-e autokorreláció a modell után?
# H0: A maradékok első 10 autokorrelációja mind nulla.
# H1: Legalább egy eltér nullától.
# Nem szezonális modellnél lag > p + q kell. A 10 csak példa.
library(stats)
Box.test(residuals(idosor_modell), lag = 10, type = "Ljung-Box", fitdf = p + q)

# 2.10 | Jarque–Bera – az idősormodell innovációinak normalitása
# H0: Az innovációk normális eloszlásúak.
# H1: A ferdeség vagy a csúcsosság eltér a normális eloszlásétól.
library(tseries)
jarque.bera.test(residuals(idosor_modell))

# 2.11 | Engle ARCH-LM – előbb ellenőrizd a maradékok autokorrelációját
# H0: Nincs ARCH-hatás az első 5 késleltetésen.
# H1: Legalább egy késleltetett maradéknégyzet együtthatója nem nulla.
# A függvény maga négyzetre emeli a maradékokat.
library(FinTS)
ArchTest(residuals(idosor_modell), lags = 5)

# 2.12 | Breusch–Godfrey – időrendben becsült regresszió
# H0: A hibákban nincs autokorreláció az első 8 késleltetésen.
# H1: Legalább egy késleltetés együtthatója nem nulla.
library(lmtest)
bgtest(resid(modell) ~ 1, order=8, data=data)

# 3. TÖBBVÁLTOZÓS IDŐSOROK ------------------------------------------------
# 3.1 | Johansen-féle nyompróba | I(1) sorok SZINTBEN, K a szint-VAR rendje
# H0: A kointegrációs rang legfeljebb r.
# H1: A rang nagyobb r-nél.
# r=0-tól indulj. A kritikus értéknél nagyobb tesztérték esetén elveted H0-t.
library(urca)
jo <- ca.jo(as.matrix(data[c("Y","X1")]), type="trace", ecdet="const", K=2)
summary(jo)
# type="eigen" esetén a max. sajátérték-próba H0: rang r, H1: rang r+1.

# 3.2 | Stabil VAR, stacionárius változókkal. A 2 csak példa.
library(vars)
# Ha már van varmodell objektumod, hagyd ki a következő sort.
varmodell <- VAR(as.matrix(data[c("Y","X1")]), p=2, type="const")

# Portmanteau-próba a teljes rendszerre
# H0: A reziduumvektorok között 1–10 késleltetésen nincs soros korreláció.
# H1: Legalább egy vizsgált késleltetésen van.
library(vars)
serial.test(varmodell, lags.pt=10, type="PT.asymptotic")

# Granger-próba | az irány X1 -> Y, ez előrejelző kapcsolat
# H0: X1 múltbeli értékei nem javítják Y lineáris előrejelzését Y múltja mellett.
# H1: X1 legalább egy késleltetése többletinformációt ad.
library(vars)
causality(varmodell, cause="X1")$Granger
