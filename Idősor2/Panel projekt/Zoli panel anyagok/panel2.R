setwd("")

wages <- read.csv("wagepan.csv")
#kiegyensúlyozott a panel struktúra?
unique(wages$year)
#8 év 
length(unique(wages$id))
#545 elemű a keresztmetszet
#ez pont 4360, tehát kiegyensúlyozott

#becsüljünk meg egy Pooled OLS modellt
ols <- lm(lwage~black+hisp+exper+hours+married+union+
            educ, data=wages)
summary(ols)
#ez egy log-lin modell
exp(ols$coefficients)
#ha a tapasztalat szintje egy évvel nagyobb, akkor várhatóan
#5,4%-kal magasabb a bér cp

#ha már szóba jöttek az egyedhatások, illetve az időbeli
#hatások, akkor vizsgáljuk meg őket
#kezdjünk az időhatással
install.packages("ggplot2")
library(ggplot2)
ggplot(wages, aes(x=as.factor(year), y=lwage, fill = as.factor(year)))+
  geom_boxplot()+theme_minimal()
#van benne időhatás, az idővel a boxplotban használt indikátorok értékei
#növekednek

#munkaórák és bérek kapcsolata
ggplot(wages, aes(x=hours, y=lwage, color = as.factor(year)))+
  geom_point()+theme_minimal()+geom_smooth(method = lm)
#különböző tengelymetszeteket látunk, van időbeli (fix) hatás
#különböző meredekségeket is látunk, tehát akár érdemes lenne az idővel
#interakciókat is felvenni
#itt a pooled struktúrában lehet az idő dummy változókkal, velük interakciókkal
#mindenféle mókát művelni
ols_ido <- lm(lwage~black+hisp+exper+hours+married+union+
               educ+as.factor(year), data=wages)
summary(ols_ido)
#idő dummy változókkal az általános bérdinamika éves változása leírható
ols_tores <- lm(lwage~black+hisp+exper+hours+married+union+
                educ+as.factor(year)+as.factor(year)*hours, data=wages)
summary(ols_tores)

#van-e strukturális törés az évek esetén?
#Chow-teszt - Wald F próbán alapszik
anova(ols_ido, ols_tores)
#H0: interakciók bétái 0-val egyenlők
#p-érték szinte 0, tehát H0-t elvetjük
#eltérő meredekségeket látunk

#beépítettük az időshatást a modellbe
#Kérdés: az egyedhatás is beépíthető a modellbe?
#fix hatások, vagy egyedhatások
#persze, ha felveszünk 544 darab dummy változót a modellbe
#nem tesszük meg természetesen

#Hogyan lehet akkor megoldani?
#1) fix hatású becslés within transzformációval vagy
#2) random hatású becslés, kompizit maradéktaggal
#elbúcsúzunk az OLS becsléstől

#Miért kell a pooled OLS-t és a fix hatású becslést F teszttel összevetni?
#keresztmetszetben van-e törés, tehát egy tengelymetszetünk van,
#vagy szükség van az alpha_i egyedhatásokra
#ha nincs szükség ezekre, akkor pooled becslést használunk, 
#különben fix hatású becslést

install.packages("plm")
library(plm)
#fix hatású modell - within
fix_modell <- plm(lwage~black+hisp+exper+hours+married+union+
                    educ, data=wages, 
                  index=c("id", "year"),
                  model = "within")
summary(fix_modell)
#szegény etnikumok eltűntek a modellből
#az etnikum időben nem változik, így a within transzformáció során
#kiesik a becslésből

#Jobb-e ez a modell, mint a pooled OLS?
#Wald F próbával össze lehet vetni a két modellt
pFtest(fix_modell, ols)
#H0: nincs egyedhatás
#p-érték szinte 0, tehát van egyedhatás
#ebben az esetben a pooled ols modell biztosan endogén becslést
#eredményez, sérül a szigorú exogenitás, kell a within transzformáció
#hogy kezelni tudjuk ezt a jelenséget

#fix hatás marad játékban, a pooled biztos nem lesz jó

#2) random hatású becslés
#mi van akkor, ha van olyan időben állandó változó, ami mégis fontos 
#lenne, vagy szimplán csak meg szeretnénk nézni
#itt erősen gondolunk az etnikumra

#modell becslése
random_modell <- plm(lwage~black+hisp+exper+hours+married+union+
                       educ, data=wages, 
                     index=c("id", "year"),
                     model = "random")
#itt az a feltételezés, hogy az egyedhatás létezik, viszont az a 
#kompozit hibatag része
#lambda paraméter segítségével végrehajtjuk a kvázi within transzformációt
#lambda=1-gyök(szigma^2/(szigma^2+T*szigma_i^2))
#szigma^2(e):az egyes i egyedek belső varianciája (within)
#szigma_i^2: egyedek közötti külső variancia (between)
#lambda=0 - sima OLS
#lambda=1 - fix hatású becslés
#a random így a kettő között helyezkedik el
summary(random_modell)
#itt megtalálhatók az időben állandó változók, mert kvázi
#transzformáció nem szűri őket

#a kérdés az, hogy az eredeti felvetésünk jó-e?
#corr(X_it, u_it)=0 a hibatag nem korrelál a magyarázó változókkal
#Hausman-teszt
phtest(fix_modell,random_modell)
#H0: a random becslés adekvát (jó)
#p-érték szinte nulla, tehát nem megfelelő a random becslés
#korrelál a hibatag a magyarázó változókkal
#ebben az esetben viszont a fix hatású becslést kell használni

#viszont van jó hír is, mert a fix hatású becslés is elbírja, ha 
#odarakjuk az időhatást is
fix_modell_ido <- plm(lwage~black+hisp+exper+hours+married+union+
                    educ+as.factor(year), data=wages, 
                  index=c("id", "year"),
                  model = "within")
summary(fix_modell_ido)
install.packages("gplots")
gplots::plotmeans(lwage~year, data=wages)
#otthon lehet csinálni valami szép konfidencia intervallumos ábrát

#Mit ellenőrizzünk még le a SLM feltételek közül?
#heteroszkedaszticitás
#keresztmetszetben azt feltételezzük, hogy a forrása lehet 
#az adatok jellege (bővülő lehetőségek halmaza), vagy még inkább
#a rossz becslés vagy rossz függvényforma
#panelek esetén ez cifrább, mert egyedekre és időpontokra is külön-külön
#tudunk rosszul becsülni
#panel Breusch-Pagan teszt
library(lmtest)
bptest(fix_modell_ido)
#H0: homoszkedaszticitás
#ezt elvetjük, tehát ezt kezelni kell
#át kell majd térni legalább robusztus standard hibákra

#Autokorreláció vzisgálata
#reziduális autokorreláció
#maradékok késleltetett értékei közötti korreláció
#elvárás: nincs autokorreláció, tehát a maradéktag fehérzaj
#panel Breusch-Godfrey teszt
pbgtest(fix_modell_ido, order=2)
#8 év van, tehát nem lövünk hosszú késleltetésre
#H0: nincs autokorreláció
#p-érték alapján H0-t elvetjük, tehát van

#a modellünk több sebből is vérzik
#a standard hibák és tesztek teljesen megbízhatatlanok a modellben
#Arellano-féle robusztus standard hibákat alkalmazunk
#korrigálja a heteroszkedaszticitást és az autokorrelációt is
coeftest(fix_modell_ido, vcov. = vcovHC(fix_modell_ido, method = "arellano"))
#robusztus standard hibákkal a két probléma tüneti kezelése megtörtént 

#ha van autokorreláció, akkor felvetődik a kérdés, hogy megfelelő-e
#a statikus panel modellek választása
#a következő adásban folytatjuk...