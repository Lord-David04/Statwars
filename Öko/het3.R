#sulis gépen working directory
setwd("S:/BevÖko")

#otthoni gépen
setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko")

#adatok beolvasása
library(readxl)
haz=read_excel("Practice.xlsx")
#100 millió feletti ingatlanokat kidobtuk
haz=haz[haz$Price<100000,]

#asszociáció
haz$Condition = as.factor(haz$Condition)

kereszt = table(haz$Town, haz$Condition) #ok - sorokba, okozat az oszlopokba
chisq.test(kereszt)
#függetlenségvizsgálat
#H0: függetlenek
#H1: van kapcsolat
#khinégyzet távolságot mér a függetlenség feltételezése melletti gyakoriságtól
#szinte 0 a p érték, tehát H0-t elvetjük
#az ingatlanok állapota nem független a településtől
#nem oksági kapcsolat, mögöttes változó van benne

#számolunk egy Cramert
install.packages("questionr")
library(questionr)

cramer.v(kereszt)
#közepesen szoros a kapcsolat

#varianciaanalízis (vegyes kapcsolaton alapszik)
#SST=SSK+SSB
#teljes=külső+belső
#táblázatot készítünk erre
stat_tabla = aggregate(Price~Condition, data = haz, FUN = mean)
stat_tabla
stat_tabla$gyak = table(haz$Condition)
stat_tabla$sd = aggregate(Price~Condition, data=haz, FUN=sd)[, 2]
#sd=sj a füzetbe írtakból
stat_tabla

SSB = sum((stat_tabla$gyak-1)*stat_tabla$sd^2)
SSK = sum(stat_tabla$gyak*(stat_tabla$Price-mean(haz$Price))^2)
SST = SSK + SSB
sd(haz$Price)^2*(nrow(haz)-1)
#VAR=SST/(n-1)

F_proba = SSK/(5-1)/(SSB/(nrow(haz)-5))
summary(aov(Price~Condition, data=haz))
p_ertek = 1-pf(F_proba, 4, 143)
#jobboldali próba, mert balról kumulál az eloszlásfv
#H0-t elvetjük, az állapot szignifikánsan befolyásolja az árat

#varianciahányados, H^2
SSK/SST
#a ház állapota 19,87%-ban magyarázza az ingatlanok varianciáját

#mennyiségi ismérvek kapcsolata
#kovariancia, korreláció
#később regresszió

##kovariancia
round(cov(haz[, c(2, 3, 5)]), 2)
#pozitív számokat látunk, tehát minden változó között pozitív irányú
#együttmozgást mérünk

##korreláció
round(cor(haz[, c(2, 3, 5)]), 2)
#lehet vizualizálni korrelációs hőtérképpel
install.packages("corrplot")
library(corrplot)
corrplot(cor(haz[, c(2, 3, 5)]), method = "color")


##########adatvizualizáció##########
install.packages("ggplot2")
library(ggplot2)

#Boxplot
ggplot(data=haz, mapping = aes(y=Price))+
  geom_boxplot()+
  theme_minimal()

ggplot(data=haz, mapping=aes(y=Price))+
  geom_boxplot()+
  theme_minimal()+
  labs(title="Ingatlanok árának dobozábrája",
       y = "Ár (ezer forintban)",
       tag = "1. ábra",
       caption = "Forrás: BCE Statisztika Tanszék")

#tudományos számformátum átállítása
install.packages("scales")
library(scales)

ggplot(data=haz, mapping=aes(y=Price))+
  geom_boxplot()+
  theme_minimal()+
  labs(title="Ingatlanok árának dobozábrája",
       y = "Ár (ezer forintban)",
       tag = "1. ábra",
       caption = "Forrás: BCE Statisztika Tanszék")+
  scale_y_continuous(labels = comma)

ggplot(data=haz, mapping=aes(y=Price))+
  geom_boxplot()+
  theme_minimal()+
  labs(title="Ingatlanok árának dobozábrája",
       y = "Ár (ezer forintban)",
       tag = "1. ábra",
       caption = "Forrás: BCE Statisztika Tanszék")+
  scale_y_continuous(labels = comma)+
  theme(text = element_text(family = "serif"))

#mentsük ki
png("boxplot.png", width = 900, height = 600)
ggplot(data=haz, mapping=aes(y=Price))+
  geom_boxplot()+
  theme_minimal()+
  labs(title="Ingatlanok árának dobozábrája",
       y = "Ár (ezer forintban)",
       tag = "1. ábra",
       caption = "Forrás: BCE Statisztika Tanszék")+
  scale_y_continuous(labels = comma)+
  theme(text = element_text(family = "serif"))
dev.off()

#állapot kategórák szerint
abra1 = ggplot(data=haz, mapping=aes(y=Price))+
  geom_boxplot()+
  theme_minimal()+
  labs(title="Ingatlanok árának dobozábrája",
       y = "Ár (ezer forintban)",
       tag = "1. ábra",
       caption = "Forrás: BCE Statisztika Tanszék")+
  scale_y_continuous(labels = comma)+
  theme(text = element_text(family = "serif"))+
  stat_summary(fun.y = mean, geom = "point", shape = 23, size = 1)

#osztott oszlopdiagram
abra2 = ggplot(haz, aes(Town))+
  geom_bar(aes(fill = Condition))+
  theme_minimal()+
  labs(fill = "Ház állapota")+
  labs(title = "Állapot kategóriáinak megoszlása városonként")+
  theme(text = element_text(family = "serif"))

#Hisztogram
ggplot(haz, aes(x=Price))+
  geom_histogram()+
  theme_minimal()

ggplot(haz, aes(x=Price))+
  geom_histogram(color = "black", fill = "lavender")+
  theme_minimal()

#rárakom az átlagot
ggplot(haz, aes(x=Price))+
  geom_histogram(color = "black", fill = "lavender")+
  theme_minimal()+
  geom_vline(aes(xintercept = mean(Price)), color = "dodgerblue4",
             linetype="dashed", linewidth=1)

#gyakorisági görbe hozzáadása
abra3 = ggplot(haz, aes(x=Price))+
  geom_histogram(color = "black", fill = "lavender")+
  theme_minimal()+
  geom_vline(aes(xintercept = mean(Price)), color = "dodgerblue4",
             linetype="dashed", linewidth=1)+
  geom_density(alpha = 0.2, fill="darkolivegreen2")+
  labs(title = "Ár hisztogramja gyakorisági görbével")+
  theme(text = element_text(family = "serif"))+
  scale_y_continuous(labels=comma)

#normális eloszlás kerül rá a gyakorisági görbe helyett
abra4 = ggplot(haz, aes(x=Price))+
  geom_histogram(aes(y=..density..), color = "black", fill = "lavender")+
  theme_minimal()+
  geom_vline(aes(xintercept = mean(Price)), color = "dodgerblue4",
             linetype="dashed", linewidth=1)+
  labs(title = "Ár hisztogramja gyakorisági görbével")+
  theme(text = element_text(family = "serif"))+
  scale_y_continuous(labels=comma)+
  stat_function(fun=dnorm, args=list(mean=mean(haz$Price),
                                     sd=sd(haz$Price)))

#összetett ábra
install.packages("ggpubr")
library(ggpubr)
kombinalt = ggarrange(abra1, abra2, abra3, abra4, ncol=2, nrow=2)

#áttekintő ábra a mennyiségi ismérvekről
install.packages("GGally")
library(GGally)
ggpairs(haz[, c(2, 3, 5)])+scale_x_continuous(labels=comma)+
  scale_y_continuous(labels=comma)


##########Kétváltozós regresszió##########
#y=B0+B1*X+e
#terület és ár
#x magyarázó változó, y eredményváltozó
ggplot(haz, aes(x=Size, y=Price))+geom_point()
#pozitív irányú a korreláció

#rá lehet rakni lineáris egyenest (vagy bármi mást)
ggplot(haz, aes(x=Size, y=Price))+geom_point()+
  geom_smooth(method="lm")
#lm: linear model

#lefuttatjuk az első regressziót R-ben
modell1 <- lm(Price~Size, date=haz)
summary(modell1)
#y kalap=9529,99+131,48*terület (nem kell hibatag, mert csak becslünk
#és a hiba a becslés és az igazi különbsége)
#B0: tengelymetszet - illeszkedést segítő paraméter [0 m^2 területű ingatlan nincs]
#B1: meredekség - ha az ingatlan területe 1 m^2-el nagyobb, akkor várhatóan
#az ingatlan kínálati ára 131,48 ezer Ft-al magasabb minden más változatlnsága mellett
#(megadja, hogy x egységnyi változása mekkora változást idéz elő y-ban (ceteris paribus)+nem tud nőni az ingatlan, fontos a magasabb szó)
