setwd("S:/BevÖko")

#excel beolvasó package
install.packages("readxl")
library(readxl)

audi <- read_excel("Audi.xlsx")
str(audi)

#változók factorrá alakítása
audi$Condition <- as.factor(audi$Condition)
audi$Fuel <- as.factor(audi$Fuel)
audi$Type <- as.factor(audi$Type)

#Életkor oszlopot berakjuk
audi$Eletkor <- 2023-audi$Year

summary(audi$Price)
boxplot(audi$Price)
#a boxplot ábra alapján nincsenek outlierek, mert sok megfigyelés esik
#a harmadik kvartilisen túlra

#kategória változók alapján kidobunk minden olyan megfigyelést, ahol nincs
#legalább 30 megfigyelés
sum(audi$Fuel=="Benzin")
sum(audi$Fuel=="Dízel")
#Fuel alapján 796 benzines és 2173 dízeles autó van

sum(audi$Condition=="Kitűnő") #802
sum(audi$Condition=="Normál") #1113
sum(audi$Condition=="Megkímélt") #736
sum(audi$Condition=="Újszerű") #226
sum(audi$Condition=="Sérülésmentes") #92
#Condition alapján sincs olyan megfigyelés, ahol 30-nál kevesebb autó van

sum(audi$Type=="Ferdehátú") #735
sum(audi$Type=="Kombi") #1151
sum(audi$Type=="Sedan") #736
sum(audi$Type=="SUV") #320
#Type alapján sem kell kivennünk semmit

modell1 <- lm(Price~Year, data=audi)
summary(modell1)
#y=-1209000000+604340x+e
#Béta0: illeszkedést segítő paraméter
#Béta1: ha az autó egy évvel később készült, akkor átlagosan az ár
#604340 Ft-tal magasabb

#parciális t-próba
#H0: B1=0
#H1: B1!=0
#szabadságfok: 2967
#p-érték 2e-16, tehát a nullhipotézist minden szokásos szignifikancia-
#szint mellett elvetjük
#az év szignifikánsan magyarázza az árat
#R^2=0,7053 azaz az év 70,5%-ban magyarázza az árat

modell2 <- lm(Price~HP, data=audi)
summary(modell2)
#y=-1659352+41523x+e
#Béta0: illeszkedést segítő paraméter
#Béta1: ha az autó lóereje eggyel nagyobb, akkor átlagosan az ár
#41523 Ft-tal magasabb

#parciális t-próba
#H0: B1=0
#H1: B1!=0
#szabadságfok: 2967
#p-érték 2e-16, tehát a nullhipotézist minden szokásos szignifikancia-
#szint mellett elvetjük
#a lóerő szignifikánsan magyarázza az árat
#R^2=0,2147, azaz a lóerő 21,5%-ban magyarázza az árat

#Az R^2=SSR/SST értéke az év esetén magasabb, mint a lóerő esetén
#Tehát az év jobban magyarázza az árat a lóerőnél

modell3 <- lm(Price~Drivenkm, data=audi)
summary(modell3)
#y=12051028-30,36x+e
#Béta0: illeszkedést segítő paraméter
#Béta1: ha az autó által megtett km-ek száma eggyel nagyobb, akkor átlagosan
#az ár 30 Ft-tal alacsonyabb

#parciális t-próba
#H0: B1=0
#H1: B1!=0
#szabadságfok: 2967
#p-érték 2e-16, tehát a nullhipotézist minden szokásos szignifikancia-
#szint mellett elvetjük
#a megtett km szignifikánsan magyarázza az árat
#R^2=0.4911, azaz a megtett km 49,1%-ban magyarázza az árat

modell4 <- lm(Price~Boot, data=audi)
summary(modell4)
#y=-1271971+14440x+e
#Béta0: illeszkedést segítő paraméter
#Béta1: ha az autó csomagtere egy egységgel nagyobb, akkor átlagosan
#az ár 14440 Ft-tal magasabb

#parciális t-próba
#H0: B1=0
#H1: B1!=0
#szabadságfok: 2967
#p-érték 2e-16, tehát a nullhipotézist minden szokásos szignifikancia-
#szint mellett elvetjük
#a megtett km szignifikánsan magyarázza az árat
#R^2=0.06032, azaz a megtett km 6%-ban magyarázza az árat

#ez nagyon kicsi érték
#Összefoglalva R^2 alapján
#az év magyarázza legjobban az árat, ezután jön a megtett km, 
#majd a lóerő, végül pedig a csomagtér nagysága