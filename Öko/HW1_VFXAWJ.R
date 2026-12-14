setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko")

#import
library(readxl)
diesel <- read_excel("Diesel.xlsx")

#faktor változók
diesel$brand <- as.factor(diesel$brand)
diesel$origin <- as.factor(diesel$origin)
diesel$seller_type <- as.factor(diesel$seller_type)
diesel$fuel_type <- as.factor(diesel$fuel_type)
diesel$transmission_type <- as.factor(diesel$transmission_type)

summary(diesel)
#fuel_type változóban csak 1 kategória van, ebben van minden autó, azaz
#kidobhatjuk ezt a változót, nem mutat semmit (mindegyik dieseles)
diesel <- diesel[, -6]

boxplot(diesel$selling_price)
#a boxploton látszik, hogy rengeteg adat van, ami nagyobb, mint a
#felső kvartilis
#az outlier szabály alapján minden adatot ki kellene szűrnünk, ahol
#az ár nagyobb, mint 1825000
#de rengeteg ilyen van, ezek a luxusautók,
#tehát nem szűrhetjük ki mind
#a maximum ár (11000000) még így is jelentősen eltér a többitől,
#ezt kivehetjük
diesel <- diesel[diesel$selling_price<10000000,]
diesel <- diesel[diesel$km_driven<800000,]
#nem reális, hogy egy személygépkocsi 800000 km-nél többet
#tesz meg, ezért ezeket outlierként kiveszem az adatok közül

summary(diesel)
#részletesebb leíró stat az eredményváltozóra
psych::describe(diesel$selling_price)
#jobbra elnyúló az eloszlás
#extrém módon csúcsos
#extrém mértékben szóródnak az adatok
#vannak adatok nagyon magas árral, de ezek nem outlierek

#részletesebb leíró stat a numerikus magyarázó változókra
psych::describe(diesel$vehicle_age)
#enyhén balra ferde, jobbra elnyúló
#sokkal kevésbé csúcsos, mint a vele azonos szórású normális eloszlás
boxplot(diesel$vehicle_age)
#van néhány nagyon idős autó, de nem sok

psych::describe(diesel$km_driven)
#jobbra elnyúló
#rendkívüli módon csúcsos, szinte minden adat a mediánhoz tömörül
#a szórás is nagy mértékű
boxplot(diesel$km_driven)
#vannak kiugró adatok

psych::describe(diesel$mileage)
#enyhén balra elnyúló
#kurtosis negatív, tehát szinte egyáltalán nem csúcsos
boxplot(diesel$mileage)
#nincsenek kiugró értékek

psych::describe(diesel$engine)
#enyhén jobbra elnyúló
#enyhén csúcsos
#nagy a szórás is
boxplot(diesel$engine)
#van néhány kiugró adat, ezeknél nagy a motor-lökettérfogat

psych::describe(diesel$seats)
#jobbra elnyúló
#csúcsossága kisebb, mint az azonos szórású normális eloszlásé
#alig szóródnak az adatok
boxplot(diesel$seats)
#a maximum távol van a többi adattól

#korrelációs hőtérkép a mennyiségi ismérvekről
library(corrplot)
png("corrplot.png", width = 500, height = 500)
corrplot(cor(diesel[,c(3,4,7,8,9,10)]), method="number", title="\n\nKorrelációs hőtérkép")
dev.off()

#az ár hisztogramja normális eloszlással és az átlaggal
library(ggplot2)
png("histogram_price.png", width = 800, height = 600)
ggplot(diesel, aes(x=selling_price))+
  geom_histogram(aes(y=after_stat(density)),color="black", fill="aquamarine2")+
  theme_minimal()+
  geom_vline(aes(xintercept = mean(selling_price)), color="darkorange3",
             linetype="dashed", size=1)+
  labs(title="Eladási ár hisztogramja a normális eloszlással")+
  theme(text = element_text(family = "serif"))+
  scale_y_continuous(labels=,)+
  stat_function(fun=dnorm, args=list(mean=mean(diesel$selling_price),
                                     sd=sd(diesel$selling_price)))
dev.off()

#engine változó boxplotja transmission_type szerint
png("boxplot_engine.png", width = 900, height = 600)
ggplot(data=diesel, mapping=aes(y=engine, x=transmission_type))+
  geom_boxplot()+
  theme_minimal()+
  labs(title="Motortérfogat doboz ábrája váltótípus szerint",
       y="Motortérfogat (cm³)")+
  scale_y_continuous(labels = ,)+
  theme(text = element_text(family = "serif"))+
  stat_summary(fun= mean, geom = "point", shape=23, size=1)
dev.off()

#jármű életkora és ára pontdiagram
png("scatterplot.png", width = 800, height = 600)
ggplot(diesel, aes(x=vehicle_age, y=selling_price))+geom_point()+
  labs(title="Eladási ár és jármű életkora pontábrája")+
  geom_smooth(method = "lm")
dev.off()

#regressziós modellt építünk
#eredményváltozó a selling_price
modell1 <- lm(selling_price~vehicle_age+km_driven+mileage+
                engine+seats, data=diesel)
summary(modell1)

#átalakítjuk a transmission_typeot dummy változóvá
#az automata lesz az 1-es, a manuális a 0-ás
diesel$transmission_dummy <- as.numeric(diesel$transmission_type == "Manual")

#bővítjük a modellt a dummy változóval
modell2 <- lm(selling_price~vehicle_age+km_driven+mileage+
                engine+seats+transmission_dummy, data=diesel)
summary(modell2)

#modellszelekció
broom::glance(modell1)
broom::glance(modell2)
#korrigált R^2 nagyobb a modell2-nél, Akaike és Schwarz kisebb
#tehát minden mutató szerint a modell2 a jobb

#Wald F-próbát is megnézzük (ez most a parciális t-próba)
#H0: B(transmission_dummy)=0
library(lmtest)
waldtest(modell2, modell1, test = "F")
#p-érték szinte 0, tehát kell a modellbe a transmission_dummy

#interakciós modellt készítünk
#az engine-t befolyásolja, hogy automata vagy manuális váltós az autó
#jellemzően az automata váltósoknak nagyobb a motorja
modell3 <- lm(selling_price~vehicle_age+km_driven+mileage+
                seats+engine*transmission_dummy, data=diesel)
summary(modell3)

broom::glance(modell2)
broom::glance(modell3)
#a modell3-nál korrigált R-négyzet nagyobb, Akaike és Schwarz kisebb,
#tehát ez a jobb modell

#Wald F-próbát is megnézzük (ez most a parciális t-próba)
#H0: B(engine*transmission_dummy)=0
waldtest(modell3, modell2, test = "F")
#p-érték szinte 0, tehát kell a modellbe az interakciós tag

#seller_type változónál meghatározzuk a referenciakategóriát
diesel$seller_type <- relevel(diesel$seller_type, ref="Individual")

#tovább bővítjük a modellt egy újabb interakciós taggal
modell4 <- lm(selling_price~seller_type*vehicle_age+km_driven+mileage+
               seats+engine*transmission_dummy, data=diesel)
summary(modell4)

broom::glance(modell3)
broom::glance(modell4)
#mindhárom mutató szerint a modell4 a jobb

#Wald F-próba
#H0: B(engine*transmission_dummy)=0
waldtest(modell4, modell3, test = "F")
#p-érték szinte 0, tehát kell a modellbe az interakciós tag

#béta együtthatók kimentése
install.packages("stargazer")
library(stargazer)
stargazer(modell4,
          type = "text",
          title = "Végső modell regressziós együtthatói",
          digits = 3,
          out = "végső_modell.html")