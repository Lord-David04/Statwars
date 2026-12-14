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
