setwd("C:/Users/csiko/Egyetem/5. félév/Idősor2")

#Hamis regresszió
#tipikus forrása: egységgyökökre felírt regresszió

#generálunk 2 idősort
set.seed(12)
#X(t)=X(t-1)+u(t), ahol u(t)~WN(0, sigma^2)
#X(t)=szum(uj)
rw1 <- c(cumsum(rnorm(500)))
plot.ts(rw1)
set.seed(16)
rw2 <- c(cumsum(rnorm(500)))
plot.ts(rw2)

#semmi közük nincs egymáshoz, random generáltuk őket
#Mit várunk, mi történik hogy építünk egy regressziós modellt
#Multivariate modell lesz - két külön idősor
#elméletileg nem kellene látnunk szignifikáns hatást
modell1 <- lm(rw1~rw2)
summary(modell1)
#5%-on szignifikáns hatást látunk
#Ilyenkor a kérdés az, hogy ez valós kapcsolat-e a változók
#között?

#Két egységgyök folyamat regressziója:
#a) semmi nem történik
#b) hamis regresszió
#c) valós összefüggés van
#d) kointegráció

#Releváns tesztelési lehetőség, ha stacionerré tesszük őket
#és megnézzük, hogy a 2 változó között fennmarad-e a kapcsolat
#ha igen, akkor valóban kapcsolatban állnak
#ha nem, akkor hamis regresszióról beszélünk, ami az okoz
#hogy mind a kettőben egységgyök van és ezeknek az együttmozgását látjuk
#de maguk az idősorok nincsenek kapcsolatban

#vegyük a differenciákat
d_rw1 <- diff(rw1)[-1]
d_rw2 <- diff(rw2)[-1]
df <- as.data.frame(cbind(d_rw1, d_rw2))
plot.ts(df)
#a differenciával itt fehérzaj folyamatokat hoztunk létre
#szóval itt el kell tűnnie a kapcsolatnak
modell2 <- lm(d_rw1~d_rw2)
summary(modell2)
#itt valóban eltűnt a kapcsolat
#a két egységgyök között látunk egy hamis regressziót, ami el is tűnik
#ha stacionerré tesszük a folyamatokat

#az egységgyökökre felírt modellben jelezheti a hamis regressziót
#a Durbin-Watson teszt
#Bevett jelenség, hogy hamis regresszió esetén a nagyon erős
#elsőrendű pozitív autokorreláció figyelhető meg
#szinte 0 a Durbin-Watson értéke, és általában kisebb
#a modell R-négyzete, népi megfigyelés, nem szabály

#VAR modell
#Vektor Autoregresszív modell
#Több eredményváltozóra felírjuk ugyanazt az AR késleltetési struktúrát
#Kétféle változót is megkülönböztetünk ebben a modellben
#Endogén változó: a modellen belül határozódik meg, szerves
#része a rendszernek
#Exogén változó: felhasználjuk mint magyarázó változó, de csak
#egy irányú összefüggést feltételezünk, tehát ő hat a modell
#változóira, de a modell változói nem hatnak rá
#ahány endogén változónk van, annyi darab endogén egyenletet
#becsül a modell
#pl.: infláció, kamat, árfolyam, stb.
#exogén pl.: német infláció

#olvassuk be a svéd adatot
sved <- read.csv("Sweden_data.csv")
#mukanélküliség és infláció kapcsolata a svédeknél
#elmélet: a munkanélküliség csökkentése rövid távon
#inflációt generál
#ma már ellaposodott a görbe több kutatás szerint
sved_ts <- ts(sved, start=c(1969), frequency=1)
plot.ts(sved_ts[,2:3])
#lehet kapcsolat köztük, ellentétes mozgást látunk
#nem stacionerek az idősorok
#ha így futtatjuk a modellt, akkor fennáll a hamis regresszió veszélye
#differencia okoz valami veszteséget?
#praktikusan elveszítünk egy megfigyelést
#"elveszítjük a szintet" - elvesznek a hosszú távú hatások az idősorban
#csak a változásokat látjuk, azt modellezzük
#az ökonometriában mindennek ára van
#vegyük a differenciákat
diff_sved <- diff(sved_ts[,2:3], lag=1, diff=1)
plot.ts(diff_sved)
#ránézésre rendben vannak
#ADF szerint a munkanélküliség nem stac
#KPSS szerint mind a kettő az
#megyünk ezzel tovább

#építünk erre a két endogén változóra egy
#VAR(p) modellt
#p: késleltetési struktúra
install.packages("vars")
library(vars)
#éves adatnál nehéz bármilyen szabályt követni
#a késleltetések száma esetén
#lag selection alkalmazása információs kritériumokra alapozva
szelekcio <- VARselect(diff_sved)
szelekcio
#minden kritérium kettes késleltetést javasol
#éppen ezért 1-es késleltetéssel építjük meg a modellt
#a 2 év ebben a kérdésben túl hosszú, leginkább itt éven
#belül megtörténik az igazodás, illetve a legtöbb hatás
#le is cseng
#modelldiagnosztika úgyis feltárja, ha a döntésünk rossz

#modell
varmodell <- VAR(diff_sved, p=1, type="const")
summary(varmodell)