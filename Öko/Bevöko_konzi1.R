setwd("C:/Users/csiko/Egyetem/Konzultációk/Öko1 2026-27 ősz")
###adatvizualizáció###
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