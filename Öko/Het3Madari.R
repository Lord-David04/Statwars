setwd("S:/Bevoko2025")

#adatok beolvasása
library(readxl)
haz <- read_excel("Practice.xlsx")
#100 millió feletti ingatlanokat kidobtuk
haz <- haz[haz$Price<100000,]

#asszociáció
haz$Condition <- as.factor(haz$Condition)

kereszt <- table(haz$Town, haz$Condition)
chisq.test(kereszt)
#Függetlenségvizsgálat
#H0: függetlenek
#H1: van kapcsolat
#szinte 0 a p-érték, tehát H0-t elvetjük, az ingatlanok
#állapota nem független a településtől

#számolunk egy Cramert
install.packages("questionr")
library(questionr)

cramer.v(kereszt)
#közepesen szoros

#Varianciaanalízis
#SST=SSK+SSB
#Teljes var=Külső var+Belső var

#táblázatot készítünk erre
stat_tabla <- aggregate(Price~Condition, data=haz, FUN = mean)
stat_tabla
stat_tabla$gyak <- table(haz$Condition)
stat_tabla$sd <- aggregate(Price~Condition, data=haz, FUN = sd)[,2]
stat_tabla

SSB <- sum((stat_tabla$gyak-1)*stat_tabla$sd^2)
SSK <- sum(stat_tabla$gyak*(stat_tabla$Price-mean(haz$Price))^2)
SST <- SSK+SSB
sd(haz$Price)^2*(nrow(haz)-1) #VAR=SST/(n-1)

F_proba <- SSK/(5-1)/(SSB/(nrow(haz)-5))
summary(aov(Price~Condition, data=haz))
p_ertek <- 1-pf(F_proba, 4, 143)

#H0-t elvetjük, az állapot szignifikánsan befolyásolja az árat

#Varianciahányados, H^2
SSK/SST
#A ház állapota 19,87%-ban magyarázza az ingatlanok árának varianciáját

#Mennyiségi ismérvek kapcsolata
#Kovariancia, korreláció
#később regresszió

##Kovariancia
round(cov(haz[,c(2,3,5)]),2)
#pozitív számokat látunk, tehát minden változó között pozitív
#irányú együttmozgást mérünk

#Korreláció
round(cor(haz[,c(2,3,5)]),2)

#lehet adatvizualizálni
#korrelációs hőtérkép
install.packages("corrplot")
library(corrplot)
corrplot(cor(haz[,c(2,3,5)]), method="color")
?corrplot

############adatvizualizáció###########
install.packages("ggplot2")
library(ggplot2)

#Boxplot
ggplot(data=haz, mapping=aes(y=Price))+
  geom_boxplot()+
  theme_minimal()

ggplot(data=haz, mapping=aes(y=Price))+
  geom_boxplot()+
  theme_minimal()+
  labs(title="Ingatlanok árának doboz ábrája",
       y="Ár (ezer Ft)",
       tag = "1. ábra",
       caption = "Forrás: BCE Statisztika Tanszék")
#tudományos számformátum átállítása
install.packages("scales")
library(scales)
ggplot(data=haz, mapping=aes(y=Price))+
  geom_boxplot()+
  theme_minimal()+
  labs(title="Ingatlanok árának doboz ábrája",
       y="Ár (ezer Ft)",
       tag = "1. ábra",
       caption = "Forrás: BCE Statisztika Tanszék")+
  scale_y_continuous(labels = ,)

#átállítjuk
ggplot(data=haz, mapping=aes(y=Price))+
  geom_boxplot()+
  theme_minimal()+
  labs(title="Ingatlanok árának doboz ábrája",
       y="Ár (ezer Ft)",
       tag = "1. ábra",
       caption = "Forrás: BCE Statisztika Tanszék")+
  scale_y_continuous(labels = ,)+
  theme(text = element_text(family = "serif"))

#mentsük ki ezt az ábrát
png("boxplot.png", width = 900, height = 600)
ggplot(data=haz, mapping=aes(y=Price))+
  geom_boxplot()+
  theme_minimal()+
  labs(title="Ingatlanok árának doboz ábrája",
       y="Ár (ezer Ft)",
       tag = "1. ábra",
       caption = "Forrás: BCE Statisztika Tanszék")+
  scale_y_continuous(labels = ,)+
  theme(text = element_text(family = "serif"))
dev.off()

#állapot kategóriák szerint
abra1 <- ggplot(data=haz, mapping=aes(y=Price, x=Condition))+
  geom_boxplot()+
  theme_minimal()+
  labs(title="Ár doboz ábrája állapot szerint",
       y="Ár (ezer Ft)",
       tag = "1. ábra",
       caption = "Forrás: BCE Statisztika Tanszék")+
  scale_y_continuous(labels = ,)+
  theme(text = element_text(family = "serif"))+
  stat_summary(fun= mean, geom = "point", shape=23, size=1)

#osztott oszlop
abra2 <- ggplot(haz, aes(Town))+
  geom_bar(aes(fill=Condition))+
  theme_minimal()+
  labs(fill="Ház állapota")+
  labs(title="Állapot kategóriák megoszlása városonként")+
  theme(text = element_text(family = "serif"))

#Hisztogram
ggplot(haz, aes(x=Price))+
  geom_histogram()+
  theme_minimal()

ggplot(haz, aes(x=Price))+
  geom_histogram(color="black", fill="wheat2")+
  theme_minimal()
#rárakom az átlagot
ggplot(haz, aes(x=Price))+
  geom_histogram(color="black",
                 fill="wheat2")+
  theme_minimal()+
  geom_vline(aes(xintercept = mean(Price)), color="dodgerblue4",
             linetype="dashed", size=1)
#gyakorisági görbe hozzáadása
abra3 <- ggplot(haz, aes(x=Price))+
  geom_histogram(aes(y=..density..),color="black", fill="wheat2")+
  theme_minimal()+
  geom_vline(aes(xintercept = mean(Price)), color="dodgerblue4",
             linetype="dashed", size=1)+
  geom_density(alpha=0.2, fill="darkolivegreen3")+
  labs(title="Ár hisztogramja gyakorisági görbével")+
  theme(text = element_text(family = "serif"))+
  scale_y_continuous(labels=,)

#normális eloszlás kerül rá a gyakorisági görbe helyett
abra4 <- ggplot(haz, aes(x=Price))+
  geom_histogram(aes(y=after_stat(density)),color="black", fill="wheat2")+
  theme_minimal()+
  geom_vline(aes(xintercept = mean(Price)), color="dodgerblue4",
             linetype="dashed", size=1)+
  labs(title="Ár hisztogramja gyakorisági görbével")+
  theme(text = element_text(family = "serif"))+
  scale_y_continuous(labels=,)+
  stat_function(fun=dnorm, args=list(mean=mean(haz$Price),
                                               sd=sd(haz$Price)))
#látszik, hogy balra ferde és csúcsos

#összetett ábra
install.packages("ggpubr")
library(ggpubr)
kombinalt <- ggarrange(abra1, abra2, abra3, abra4, ncol=2, nrow=2)
kombinalt

#áttekintő ábra a mennyiségi ismérvekről
install.packages("GGally")
library(GGally)
ggpairs(haz[,c(2,3,5)])+scale_x_continuous(labels=,)+
  scale_y_continuous(labels=,)


#Kétváltozós regresszió
#y=B0+B1*x+e
#terület és ár
ggplot(haz, aes(x=Size, y=Price))+geom_point()

#rá lehet rakni a lineáris egyenest (vagy bármi mást)
ggplot(haz, aes(x=Size, y=Price))+geom_point()+
  geom_smooth(method = "lm")

#lefuttatjuk az első regressziót R-ben
modell1 <- lm(Price~Size, data=haz)
summary(modell1)
#Y_kalap=9529,99+131,48*terület
#B0: tengelymetszet - illeszkedést segítő paraméter
#B1: meredekség - ha az ingatlan területe egy négyzetméterrel nagyobb,
#akkor várhatóan az ingatlan kínálati ára 131,48 ezer forinttal
#magasabb ceteris paribus
