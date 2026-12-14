setwd("C:/Users/csiko/Documents/Egyetem/3. félév/Öko/2. HF")

#import
library(readxl)
dec <- read_excel("December.xlsx")

#a dátum változót kivehetjük, mert mindegyik megfigyelés decemberi
dec <- dec[,-14]

#faktorrá alakítás
dec[,c(1,11:13)] <- lapply(dec[,c(1,11:13)], as.factor)
summary(dec)

#outlierszűrés
summary(dec$Tavolsag_vasarcsarnok)
boxplot(dec$ar_ezerft)
#néhány érték eltér a többitől felfelé, de ezek nem jelentősek
#nem kell kiszűrni adatokat ez alapján

#adatvizualizáció
#leíró statisztikák
summary(dec)
library(psych)
describe(dec[,c(2,10,14:17)])

#ár hisztogramja
library(ggplot2)
png("histogram_price.png", width = 600, height = 400)
ggplot(dec, aes(x=ar_ezerft))+
  geom_histogram(aes(y=after_stat(density)),color="black", fill="coral")+
  theme_minimal()+
  geom_vline(aes(xintercept = mean(ar_ezerft)), color="deepskyblue4",
             linetype="dashed", size=1)+
  labs(title="Airbnb ár hisztogramja a normális eloszlással")+
  theme(text = element_text(family = "serif"))+
  scale_y_continuous(labels=,)+
  stat_function(fun=dnorm, args=list(mean=mean(dec$ar_ezerft),
                                     sd=sd(dec$ar_ezerft)))
dev.off()
#eredményváltozó eloszlása nem normális, ezzel foglalkozni kell majd

#korrelációs hőtérkép
library(corrplot)
png("corrplot.png", width = 400, height = 400)
corrplot(cor(dec[,c(2:10,14:17)]), method="color",
         col = COL2('RdBu', 200), title="\n\nKorrelációs hőtérkép")
dev.off()
#a rating változók között erős pozitív kapcsolat van,
#emiatt lehet multikollinearitás

#alap modell
modell1 <- lm(ar_ezerft~.,data=dec)
summary(modell1)
#egyelőre nem sok változó szignifikáns

#Heteroszkedaszticitás vizsgálata
#vizuálisan
dec$becsulty <- modell1$fitted.values
dec$hibatag <- modell1$residuals
library(ggplot2)
ggplot(dec, aes(x=becsulty, y=hibatag))+geom_point()+theme_minimal()
#ebből kiindulva nem tudunk biztosat mondani

#white teszt-tel
install.packages("skedastic")
library(skedastic)
white_teszt_negyzetes <- white(modell1, interactions = FALSE)
white_teszt_negyzetes
#H0: homoszkedasztikus
#p-érték 0.36, tehát H0-t nem tudjuk elvetni, a hibatag homoszkedasztikus
#nincs heteroszkedaszticitás

#Nemlineáris hatások kezelése
#eredményváltozó eloszlása nem normális
ggplot(dec, aes(x=ar_ezerft))+geom_histogram()+theme_minimal()
#az ár hisztogramja balra ferde, jobbra elnyúló
ggplot(dec, aes(x=log(ar_ezerft)))+geom_histogram()+theme_minimal()
#ez már sokkal közelebb van a szimmetrikushoz

#logmodellt építünk
modell2 <- lm(log(ar_ezerft)~.-becsulty-hibatag, data=dec)
summary(modell2)

#Multikollinearitás vizsgálata
library(car)
round(vif(modell2), 3)
#mindegyik rating változó estében a vif mutató jóval nagyobb, mint 10
#nagyon nagy mértékű a multikollinearitás

#korrelációs hőtérkép alapján is láttuk a multikollinearitást
#a rating változók között nagyon magas pozitív korreláció van

#főkomponenselemzés
fokomponens <- prcomp(dec[,3:9], center=T, scale=T)
fokomponens$rotation
summary(fokomponens)
#1 főkomponens kell (5 rating), ebben 58,8% a megőrzött variancia
dec <- cbind(dec, fokomponens$x[,1])

#csináljunk egy új modellt a látens változóval
modell3 <- lm(log(ar_ezerft)~Letszam+Szuperhost+ertekelesekszama+
                Studiolakas+Kilatas+Ingyenlemond+Tavolsag_bazilika+
                Tavolsag_vasarcsarnok+Tavolsag_palyaudvar+
                fokomponens$x[,1],data=dec)
summary(modell3)
round(vif(modell3), 3)
#megoldottuk a multikollinearitást
#de az eredeti változók információtartalmának elvesztettük 10%-át
#kisebb magyarázóerő és rosszabb illeszkedés
#a főkomponens nem szignifikáns

#Nemlineáris hatások kezelése
#létszám kvadratikus hatása?
library(ggplot2)
ggplot(dec, aes (x=Letszam, y=log(ar_ezerft)))+geom_point()+theme_minimal()
#ez nem lineáris, tölcsérszerűen összecsukódik
#beletesszük a modellbe a létszám négyzetét

modell4 <- lm(log(ar_ezerft)~Letszam+I(Letszam^2)+Szuperhost+ertekelesekszama+
                           Studiolakas+Kilatas+Ingyenlemond+Tavolsag_bazilika+
                           Tavolsag_vasarcsarnok+Tavolsag_palyaudvar+
                           fokomponens$x[,1],data=dec)
summary(modell4)
#szignifikáns lett a kvadratikus tag

#nem szignifikáns változókat elhagyjuk
modell5 <- lm(log(ar_ezerft)~Letszam+I(Letszam^2)+Szuperhost+
                Ingyenlemond+Tavolsag_bazilika+
                Tavolsag_vasarcsarnok+Tavolsag_palyaudvar+
                fokomponens$x[,1],data=dec)
summary(modell5)

#fokomponens nem szignifikáns, ezt elhagyjuk
modell6 <- lm(log(ar_ezerft)~Letszam+I(Letszam^2)+Szuperhost+
                Ingyenlemond+Tavolsag_bazilika+
                Tavolsag_vasarcsarnok+Tavolsag_palyaudvar,data=dec)
summary(modell6)

#a Tavolsag_vasarcsarnok 5%-on nem szignifikáns, ezt kivesszük
modell7 <- lm(log(ar_ezerft)~Letszam+I(Letszam^2)+Szuperhost+
                Ingyenlemond+Tavolsag_bazilika+Tavolsag_palyaudvar,data=dec)
summary(modell7)

#modellszelekció
broom::glance(modell3)
broom::glance(modell4)
broom::glance(modell5)
broom::glance(modell6)
broom::glance(modell7)
anova(modell3, modell6)
#a modell4-nél minden mutató (Korrigált R^2, Akaike, Schwarz) alapján jobb a modell5
#a modell6 minden mutató alapján jobb, mint a modell5
#a wald F-próba alapján együttesen elhagyhatók azok a változók, amik a modell3-ban szerepelnek,
#de a modell6-ban már nem
#a modell 7 a Schwarz alapján jobb, mint a modell6,
#de a többi mutató a modell6-ot preferálja
#ezért a modell6 lesz a végső modell

#értelmezés
library(lmtest)
exp(coeftest(modell6)[c(2:8),1])

#végső modell béta együtthatóinak kimentése
install.packages("stargazer")
library(stargazer)
stargazer(modell6,
          type = "html",
          title = "Végső modell regressziós együtthatói",
          digits = 3,
          out = "végső_modell.html")